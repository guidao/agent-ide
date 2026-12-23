;;; agent-ide-tab-line.el --- Rex-inspired tab-line session switcher -*- lexical-binding: t; -*-

;;; Commentary:

;; Window-local tab-line for Agent IDE session buffers.
;; Renders rounded SVG pill tabs on graphic displays (with a clean flat
;; text fallback on terminals), showing live session status indicators,
;; hover previews, close buttons, and quick keyboard/mouse switching.

;;; Code:

(require 'cl-lib)
(require 'face-remap)
(require 'seq)
(require 'subr-x)
(require 'agent-ide-core)
(require 'agent-ide-renderer)

(declare-function agent-ide--start-session "agent-ide-session" (&optional directory backend))
(declare-function agent-ide-new-session "agent-ide-session" (&optional directory backend))
(declare-function agent-ide--read-backend "agent-ide-session" (&optional prompt))

(defgroup agent-ide-tab-line nil
  "Tab-line session bar for Agent IDE."
  :group 'agent-ide
  :prefix "agent-ide-tab-line-")

(defvar agent-ide-tab-line--generation 0
  "Monotonic counter incremented whenever session tab state changes.")

(defvar-local agent-ide-tab-line--face-cookies nil
  "Face-remap cookies installed for the Agent IDE tab line.")

(defcustom agent-ide-tab-line-enable t
  "When non-nil, show the Agent IDE tab line in session buffers."
  :type 'boolean
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line--apply-all-buffers)
           (agent-ide-tab-line--apply-all-buffers)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-style 'pill
  "Visual style for the Agent IDE tab line.
`pill' renders crisp rounded SVG pill tabs on graphic displays (falling
back to `flat' when SVG images are unavailable).  `flat' renders compact
flat text tabs."
  :type '(choice (const :tag "Rounded SVG pills (Rex style)" pill)
                 (const :tag "Minimal flat text" flat))
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh-faces)
           (agent-ide-tab-line-refresh-faces)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-max-title-width 22
  "Maximum display width for a single tab title before truncation."
  :type 'integer
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh)
           (agent-ide-tab-line-refresh)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-min-title-width 10
  "Minimum display width a tab title may shrink to before scrolling."
  :type 'integer
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh)
           (agent-ide-tab-line-refresh)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-show-close-button t
  "Where to display the close (`×') button on session tabs.
When t, show on all tabs; when `selected', show only on the active tab;
when nil, hide close buttons."
  :type '(choice (const :tag "All tabs" t)
                 (const :tag "Selected tab only" selected)
                 (const :tag "Hidden" nil))
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh)
           (agent-ide-tab-line-refresh)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-show-new-button t
  "When non-nil, show a `+' button to create a new session."
  :type 'boolean
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh)
           (agent-ide-tab-line-refresh)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-show-numbers nil
  "When non-nil, prefix tabs with 1-based index numbers."
  :type 'boolean
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh)
           (agent-ide-tab-line-refresh)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-confirm-close t
  "When non-nil, ask for confirmation before closing a session from a tab."
  :type 'boolean
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-cycle t
  "When non-nil, next/previous tab commands wrap around the ends."
  :type 'boolean
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-accent-color nil
  "Optional accent color for the active tab highlight.
When nil, derive automatically from the current theme."
  :type '(choice (const :tag "Auto from theme" nil)
                 (color :tag "Color"))
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh-faces)
           (agent-ide-tab-line-refresh-faces)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-vertical-padding 5
  "Vertical padding in pixels for the flat tab line on graphic displays."
  :type 'integer
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh-faces)
           (agent-ide-tab-line-refresh-faces)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-pill-height 26
  "Height in pixels of each rounded pill tab in `pill' style."
  :type 'integer
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh)
           (agent-ide-tab-line-refresh)))
  :group 'agent-ide-tab-line)

(defcustom agent-ide-tab-line-pill-radius 7
  "Corner radius in pixels of rounded pill tabs in `pill' style."
  :type 'integer
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-tab-line-refresh)
           (agent-ide-tab-line-refresh)))
  :group 'agent-ide-tab-line)

;;; Faces

(defface agent-ide-tab-line-bar
  '((t :inherit default :height 0.95 :box nil :underline nil :overline nil))
  "Base face for the Agent IDE tab-line bar."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-tab-current
  '((t :inherit agent-ide-tab-line-bar :weight semi-bold))
  "Face for the active session tab."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-tab-inactive
  '((t :inherit agent-ide-tab-line-bar :weight normal))
  "Face for inactive session tabs."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-tab-hover
  '((t :inherit agent-ide-tab-line-bar :weight normal))
  "Face for hovered session tabs."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-separator
  '((t :inherit agent-ide-tab-line-bar :weight light))
  "Face for subtle vertical dividers between inactive flat tabs."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-close
  '((t :inherit shadow))
  "Foreground face for the tab close button."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-close-current-hover
  '((t :inherit (error agent-ide-tab-line-tab-current)))
  "Face for hovering the close button on the active tab."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-close-inactive-hover
  '((t :inherit (error agent-ide-tab-line-tab-hover)))
  "Face for hovering the close button on an inactive tab."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-new
  '((t :inherit agent-ide-tab-line-tab-inactive))
  "Face for the new-session `+' button."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-new-hover
  '((t :inherit agent-ide-tab-line-tab-hover))
  "Face for hovering the new-session `+' button."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-scroll
  '((t :inherit agent-ide-tab-line-tab-inactive))
  "Face for tab-line overflow scroll buttons."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-status-idle
  '((t :inherit shadow))
  "Foreground face for idle status indicators."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-status-running
  '((t :inherit success))
  "Foreground face for running/working status indicators."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-status-ask
  '((t :inherit warning))
  "Foreground face for sessions awaiting user response."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-status-failed
  '((t :inherit error))
  "Foreground face for failed sessions."
  :group 'agent-ide-tab-line)

(defface agent-ide-tab-line-status-pending
  '((t :inherit font-lock-constant-face))
  "Foreground face for starting/resuming sessions."
  :group 'agent-ide-tab-line)

(defun agent-ide-tab-line--use-svg-pills-p ()
  "Return non-nil when SVG rounded pill rendering should be used."
  (and (eq agent-ide-tab-line-style 'pill)
       (display-graphic-p)
       (image-type-available-p 'svg)))

(defun agent-ide-tab-line--background-luma (color)
  "Return normalized brightness [0.0..1.0] for COLOR."
  (pcase-let ((`(,r ,g ,b) (or (color-values color) '(0 0 0))))
    (/ (+ r g b) (* 3.0 65535.0))))

(defun agent-ide-tab-line--face-fg-hex (face fallback)
  "Resolve FACE's foreground as a hex color string, or FALLBACK."
  (let ((color (face-foreground face nil t)))
    (if (agent-ide-renderer--color-defined-p color)
        (pcase-let ((`(,r ,g ,b) (color-values color)))
          (format "#%02x%02x%02x"
                  (round (/ r 257.0))
                  (round (/ g 257.0))
                  (round (/ b 257.0))))
      fallback)))

(defun agent-ide-tab-line--accent-color (dark-p)
  "Return the active tab accent color for DARK-P themes."
  (or (and (stringp agent-ide-tab-line-accent-color)
           (agent-ide-renderer--color-defined-p agent-ide-tab-line-accent-color)
           agent-ide-tab-line-accent-color)
      (let ((kw-fg (face-foreground 'font-lock-keyword-face nil t)))
        (when (agent-ide-renderer--color-defined-p kw-fg)
          (agent-ide-tab-line--face-fg-hex 'font-lock-keyword-face nil)))
      (if dark-p "#61AFEF" "#2563EB")))

(defun agent-ide-tab-line--palette ()
  "Compute theme-adaptive colors for the Agent IDE tab line."
  (let* ((bg (agent-ide-renderer--default-background-color))
         (fg (agent-ide-renderer--default-foreground-color))
         (header-bg (face-background 'header-line nil t))
         (has-header-bg (and (agent-ide-renderer--color-defined-p header-bg)
                             (not (equal (color-values header-bg)
                                         (color-values bg)))))
         (dark-p (agent-ide-renderer--theme-dark-p))
         (luma (agent-ide-tab-line--background-luma bg))
         ;; Harmonize bar background with `header-line' when it defines a
         ;; distinct toolbar chrome; otherwise carve a clean recessed trough.
         (bar-bg (cond
                  (has-header-bg header-bg)
                  ((and dark-p (< luma 0.08))
                   (agent-ide-renderer--blend-colors bg fg 0.05))
                  (dark-p
                   (agent-ide-renderer--blend-colors bg "#000000" 0.24))
                  (t
                   (agent-ide-renderer--blend-colors bg fg 0.07))))
         ;; Elevated pill surface for active tab.
         (active-bg (cond
                     ((and dark-p (< luma 0.08))
                      (agent-ide-renderer--blend-colors bg fg 0.14))
                     (dark-p
                      (agent-ide-renderer--blend-colors bg fg 0.07))
                     (t
                      (agent-ide-renderer--blend-colors bg "#ffffff" 0.85))))
         ;; Subtle recessed ghost pill fill for inactive tabs.
         (inactive-pill-bg
          (if dark-p
              (agent-ide-renderer--blend-colors bar-bg fg 0.05)
            (agent-ide-renderer--blend-colors bar-bg fg 0.035)))
         (hover-bg (agent-ide-renderer--blend-colors
                    bar-bg fg (if dark-p 0.10 0.07)))
         (active-border (agent-ide-renderer--blend-colors
                         active-bg fg (if dark-p 0.22 0.19)))
         (inactive-border (agent-ide-renderer--blend-colors
                           bar-bg fg (if dark-p 0.08 0.06)))
         (muted-fg (agent-ide-renderer--blend-colors
                    fg bar-bg (if dark-p 0.42 0.35)))
         (sep-fg (agent-ide-renderer--blend-colors
                  bar-bg fg (if dark-p 0.18 0.16)))
         (close-active-fg (agent-ide-renderer--blend-colors
                           fg active-bg (if dark-p 0.48 0.45)))
         (close-inactive-fg (agent-ide-renderer--blend-colors
                             fg bar-bg (if dark-p 0.56 0.55)))
         (accent (agent-ide-tab-line--accent-color dark-p)))
    (list :dark-p dark-p
          :bar-bg bar-bg
          :active-bg active-bg
          :inactive-pill-bg inactive-pill-bg
          :hover-bg hover-bg
          :active-border active-border
          :inactive-border inactive-border
          :fg fg
          :muted-fg muted-fg
          :sep-fg sep-fg
          :close-active-fg close-active-fg
          :close-inactive-fg close-inactive-fg
          :accent accent)))

(defun agent-ide-tab-line--box (color)
  "Return a flat padding `:box' specification using COLOR."
  (let ((vpad (max 1 (or agent-ide-tab-line-vertical-padding 5))))
    `(:line-width (1 . ,vpad) :color ,color)))

(defun agent-ide-tab-line-refresh-faces (&rest _)
  "Refresh tab-line faces to match the current Emacs theme."
  (let* ((p (agent-ide-tab-line--palette))
         (pill-p (eq agent-ide-tab-line-style 'pill))
         (bar-bg (plist-get p :bar-bg))
         (active-bg (plist-get p :active-bg))
         (hover-bg (plist-get p :hover-bg))
         (fg (plist-get p :fg))
         (muted-fg (plist-get p :muted-fg))
         (sep-fg (plist-get p :sep-fg))
         (close-fg (plist-get p :close-inactive-fg))
         (accent (plist-get p :accent))
         (bar-box (if pill-p nil (agent-ide-tab-line--box bar-bg)))
         (active-box (if pill-p nil (agent-ide-tab-line--box active-bg)))
         (hover-box (if pill-p nil (agent-ide-tab-line--box hover-bg))))
    (face-spec-set
     'agent-ide-tab-line-bar
     `((((type graphic))
        :inherit default
        :height ,(if pill-p 1.0 0.95)
        :weight normal
        :slant normal
        :background ,bar-bg
        :foreground ,muted-fg
        :box ,bar-box
        :underline nil
        :overline nil)
       (t
        :inherit default
        :weight normal
        :slant normal
        :background ,bar-bg
        :foreground ,muted-fg
        :box nil
        :underline nil
        :overline nil)))
    (face-spec-set
     'agent-ide-tab-line-tab-current
     `((((type graphic))
        :inherit agent-ide-tab-line-bar
        :background ,active-bg
        :foreground ,fg
        :weight semi-bold
        :box ,active-box
        :underline ,(if pill-p nil `(:color ,accent :style line :position t)))
       (t
        :inherit agent-ide-tab-line-bar
        :background ,active-bg
        :foreground ,fg
        :weight bold
        :box nil
        :underline t)))
    (face-spec-set
     'agent-ide-tab-line-tab-inactive
     `((((type graphic))
        :inherit agent-ide-tab-line-bar
        :background ,bar-bg
        :foreground ,muted-fg
        :weight normal
        :box ,bar-box
        :underline nil)
       (t
        :inherit agent-ide-tab-line-bar
        :background ,bar-bg
        :foreground ,muted-fg
        :weight normal
        :box nil
        :underline nil)))
    (face-spec-set
     'agent-ide-tab-line-tab-hover
     `((((type graphic))
        :inherit agent-ide-tab-line-bar
        :background ,hover-bg
        :foreground ,fg
        :weight normal
        :box ,hover-box
        :underline nil)
       (t
        :inherit agent-ide-tab-line-bar
        :background ,hover-bg
        :foreground ,fg
        :box nil
        :underline nil)))
    (face-spec-set
     'agent-ide-tab-line-separator
     `((((type graphic))
        :inherit agent-ide-tab-line-bar
        :background ,bar-bg
        :foreground ,sep-fg
        :weight light
        :box ,bar-box
        :underline nil)
       (t
        :inherit agent-ide-tab-line-bar
        :background ,bar-bg
        :foreground ,sep-fg
        :box nil
        :underline nil)))
    (face-spec-set
     'agent-ide-tab-line-close
     `((t :foreground ,close-fg :weight normal)))
    (face-spec-set
     'agent-ide-tab-line-close-current-hover
     `((((type graphic))
        :inherit (error agent-ide-tab-line-tab-current)
        :background ,active-bg
        :box ,active-box
        :underline ,(if pill-p nil `(:color ,accent :style line :position t)))
       (t
        :inherit (error agent-ide-tab-line-tab-current))))
    (face-spec-set
     'agent-ide-tab-line-close-inactive-hover
     `((((type graphic))
        :inherit (error agent-ide-tab-line-tab-hover)
        :background ,hover-bg
        :box ,hover-box
        :underline nil)
       (t
        :inherit (error agent-ide-tab-line-tab-hover))))
    (face-spec-set
     'agent-ide-tab-line-new
     `((t :inherit agent-ide-tab-line-tab-inactive)))
    (face-spec-set
     'agent-ide-tab-line-new-hover
     `((t :inherit agent-ide-tab-line-tab-hover)))
    (face-spec-set
     'agent-ide-tab-line-scroll
     `((t :inherit agent-ide-tab-line-tab-inactive))))
  (agent-ide-tab-line-refresh))

(add-hook 'enable-theme-functions #'agent-ide-tab-line-refresh-faces)

;;; Session State Helpers

(defun agent-ide-tab-line--ordered-sessions ()
  "Return live sessions in creation order (oldest left, newest right)."
  (agent-ide--cleanup-dead-sessions)
  (or (reverse agent-ide--sessions)
      (when-let* ((current (agent-ide--session-for-buffer)))
        (when (agent-ide--session-live-p current)
          (list current)))))

(defun agent-ide-tab-line--buffer-index (session)
  "Return numeric buffer suffix index for SESSION, or nil."
  (when-let* ((buffer (agent-ide-session-buffer session))
              ((buffer-live-p buffer))
              (name (buffer-name buffer)))
    (when (string-match "<\\([0-9]+\\)>\\'" name)
      (string-to-number (match-string 1 name)))))

(defun agent-ide-tab-line--pending-permission-p (session)
  "Return non-nil when SESSION awaits permission approval or elicitation."
  (let ((found (when-let* ((forms (agent-ide--session-metadata-get
                                   session :elicitations)))
                 (> (hash-table-count forms) 0))))
    (unless found
      (maphash
       (lambda (_key record)
         (when (and (plist-get record :permission)
                    (plist-get record :pending))
           (setq found t)))
       (agent-ide-renderer-active-tools session)))
    found))

(defun agent-ide-tab-line--permission-title (session)
  "Return the pending permission title for SESSION, or nil."
  (let ((title nil))
    (maphash
     (lambda (_key record)
       (when (and (null title)
                  (plist-get record :permission)
                  (plist-get record :pending))
         (setq title (or (plist-get record :title) "approval"))))
     (agent-ide-renderer-active-tools session))
    (or title
        (when-let* ((forms (agent-ide--session-metadata-get
                            session :elicitations))
                    ((> (hash-table-count forms) 0)))
          "question"))))

(defun agent-ide-tab-line--active-tool-title (session)
  "Return title of SESSION's latest active tool call, or nil."
  (let ((active nil)
        (best-pos -1))
    (maphash
     (lambda (_key record)
       (unless (plist-get record :permission)
         (let* ((status (downcase (or (plist-get record :status) "")))
                (title (plist-get record :title))
                (end (plist-get record :end))
                (pos (and (markerp end) (marker-position end))))
           (when (and title
                      (member status '("pending" "in_progress" "in-progress"
                                       "running")))
             (when (or (null active)
                       (and pos (> pos best-pos)))
               (setq active title
                     best-pos (or pos best-pos)))))))
     (agent-ide-renderer-active-tools session))
    active))

(defun agent-ide-tab-line--display-status (session)
  "Return normalized display status for SESSION."
  (if (agent-ide-tab-line--pending-permission-p session)
      "ask"
    (downcase (or (agent-ide-session-status session) "unknown"))))

(defun agent-ide-tab-line--status-glyph-and-face (status)
  "Return (GLYPH . FACE) for normalized STATUS."
  (pcase status
    ((or "running" "working")
     (cons "●" 'agent-ide-tab-line-status-running))
    ("ask"
     (cons "●" 'agent-ide-tab-line-status-ask))
    ("failed"
     (cons "●" 'agent-ide-tab-line-status-failed))
    ((or "starting" "initializing" "creating-session" "forking" "resuming" "interrupting")
     (cons "●" 'agent-ide-tab-line-status-pending))
    (_
     (cons "○" 'agent-ide-tab-line-status-idle))))

(defun agent-ide-tab-line--status-svg-spec (status dark-p)
  "Return plist (:color HEX :filled BOOL :halo BOOL) for STATUS."
  (pcase status
    ((or "running" "working")
     (list :color (agent-ide-tab-line--face-fg-hex
                   'success (if dark-p "#4ade80" "#16a34a"))
           :filled t :halo t))
    ("ask"
     (list :color (agent-ide-tab-line--face-fg-hex
                   'warning (if dark-p "#fbbf24" "#d97706"))
           :filled t :halo t))
    ("failed"
     (list :color (agent-ide-tab-line--face-fg-hex
                   'error (if dark-p "#f87171" "#dc2626"))
           :filled t :halo t))
    ((or "starting" "initializing" "creating-session" "forking" "resuming" "interrupting")
     (list :color (agent-ide-tab-line--face-fg-hex
                   'font-lock-constant-face (if dark-p "#60a5fa" "#2563eb"))
           :filled t :halo t))
    (_
     (list :color (agent-ide-tab-line--face-fg-hex
                   'shadow (if dark-p "#8b949e" "#8c9a9b"))
           :filled nil :halo nil))))

(defun agent-ide-tab-line--session-label (session)
  "Return raw display title for SESSION."
  (let ((label (or (agent-ide--session-title session)
                   (agent-ide--directory-name (agent-ide-session-directory session))))
        (backend (agent-ide--session-backend session)))
    (if backend
        (format "%s · %s" backend label)
      label)))

(defun agent-ide-tab-line--escape-percent (text)
  "Escape `%' characters in TEXT for mode-line/tab-line rendering."
  (string-replace "%" "%%" text))

(defun agent-ide-tab-line--xml-escape (text)
  "Escape XML special characters in TEXT for SVG embedding."
  (let ((s text))
    (setq s (string-replace "&" "&amp;" s))
    (setq s (string-replace "<" "&lt;" s))
    (setq s (string-replace ">" "&gt;" s))
    (setq s (string-replace "\"" "&quot;" s))
    (setq s (string-replace "'" "&#39;" s))
    s))

(defun agent-ide-tab-line--truncate (text max-width)
  "Truncate TEXT to MAX-WIDTH columns using an ellipsis."
  (if (<= (string-width text) max-width)
      text
    (let ((ellipsis (if (display-graphic-p) "…" "..")))
      (truncate-string-to-width text max-width nil nil ellipsis))))

(defun agent-ide-tab-line--tooltip (session status)
  "Build multi-line hover preview text for SESSION with STATUS."
  (let* ((title (agent-ide-tab-line--session-label session))
         (status-label (if (equal status "ask") "awaiting your response" status))
         (backend (agent-ide--session-backend session))
         (model (agent-ide-renderer--model-label session))
         (usage (or (agent-ide--session-metadata-get session :context-usage)
                    (agent-ide-session-usage session)))
         (context (when-let* ((label (agent-ide-renderer--context-label usage)))
                    (substring-no-properties label)))
         (dir (when-let* ((d (agent-ide-session-directory session)))
                (abbreviate-file-name d)))
         (activity (cond
                    ((equal status "ask")
                     (when-let* ((perm (agent-ide-tab-line--permission-title session)))
                       (format "Waiting: %s" perm)))
                    (t
                     (when-let* ((tool (agent-ide-tab-line--active-tool-title session)))
                       (format "Tool: %s" tool)))))
         (lines (list (format "%s  [%s]" title status-label))))
    (when backend
      (push (format "Backend: %s" backend) lines))
    (when model
      (push (format "Model: %s" model) lines))
    (when context
      (push (format "Context: %s" context) lines))
    (when dir
      (push (format "Dir: %s" dir) lines))
    (when activity
      (push activity lines))
    (string-join (nreverse lines) "\n")))

;;; Mouse Event & Keymaps

(defun agent-ide-tab-line--event-start (event)
  "Return the start position info for mouse EVENT, or nil."
  (when (consp event)
    (event-start event)))

(defun agent-ide-tab-line--event-window (event)
  "Return the window targeted by mouse EVENT, or the selected window."
  (or (when-let* ((posn (agent-ide-tab-line--event-start event)))
        (posn-window posn))
      (selected-window)))

(defun agent-ide-tab-line--event-session (event)
  "Return the `agent-ide-session' stored on the clicked tab-line string."
  (when-let* ((posn (agent-ide-tab-line--event-start event))
              (str-pos (posn-string posn))
              (str (car str-pos)))
    (or (when (and (integerp (cdr str-pos))
                   (>= (cdr str-pos) 0)
                   (< (cdr str-pos) (length str)))
          (get-text-property (cdr str-pos) 'agent-ide-session str))
        (and (> (length str) 0)
             (get-text-property 0 'agent-ide-session str)))))

(defvar agent-ide-tab-line-tab-map
  (let ((map (make-sparse-keymap)))
    (define-key map [tab-line down-mouse-1] #'agent-ide-tab-line-click-select)
    (define-key map [tab-line mouse-2] #'agent-ide-tab-line-click-close)
    map)
  "Keymap attached to each session tab.")

(defvar agent-ide-tab-line-close-map
  (let ((map (make-sparse-keymap)))
    (define-key map [tab-line down-mouse-1] #'ignore)
    (define-key map [tab-line mouse-1] #'agent-ide-tab-line-click-close)
    (define-key map [tab-line mouse-2] #'agent-ide-tab-line-click-close)
    map)
  "Keymap attached to each tab's close button.")

(defvar agent-ide-tab-line-new-map
  (let ((map (make-sparse-keymap)))
    (define-key map [tab-line down-mouse-1] #'ignore)
    (define-key map [tab-line mouse-1] #'agent-ide-tab-line-click-new)
    map)
  "Keymap attached to the `+' new session button.")

(defvar agent-ide-tab-line-scroll-left-map
  (let ((map (make-sparse-keymap)))
    (define-key map [tab-line down-mouse-1] #'agent-ide-tab-line-scroll-left)
    map)
  "Keymap attached to the left overflow scroll button.")

(defvar agent-ide-tab-line-scroll-right-map
  (let ((map (make-sparse-keymap)))
    (define-key map [tab-line down-mouse-1] #'agent-ide-tab-line-scroll-right)
    map)
  "Keymap attached to the right overflow scroll button.")

;;; Tab Switching & Lifecycle Actions

(defun agent-ide-tab-line--show-session-in-window (session &optional window)
  "Display SESSION buffer in WINDOW (defaults to selected window)."
  (unless (agent-ide--session-live-p session)
    (agent-ide--cleanup-dead-sessions)
    (user-error "Session is no longer live"))
  (let ((win (or window (selected-window)))
        (buf (agent-ide-session-buffer session)))
    (when (window-live-p win)
      (set-window-buffer win buf)
      (select-window win))
    (agent-ide-tab-line-refresh)))

(defun agent-ide-tab-line-click-select (event)
  "Switch the clicked window to the session tab under mouse EVENT."
  (interactive "e")
  (when-let* ((session (agent-ide-tab-line--event-session event)))
    (agent-ide-tab-line--show-session-in-window
     session (agent-ide-tab-line--event-window event))))

(defun agent-ide-tab-line--close-session (session &optional window)
  "Close SESSION, switching WINDOW to an adjacent session if needed."
  (unless (agent-ide--session-live-p session)
    (agent-ide--cleanup-dead-sessions)
    (agent-ide-tab-line-refresh)
    (user-error "Session is no longer live"))
  (let* ((win (or window (selected-window)))
         (sessions (agent-ide-tab-line--ordered-sessions))
         (idx (seq-position sessions session))
         (buf (agent-ide-session-buffer session))
         (showing-p (and (window-live-p win)
                         (eq (window-buffer win) buf)))
         (label (agent-ide-tab-line--session-label session))
         (fallback (when (and showing-p idx (> (length sessions) 1))
                     (or (nth (1+ idx) sessions)
                         (and (> idx 0) (nth (1- idx) sessions))))))
    (when (or (not agent-ide-tab-line-confirm-close)
              (y-or-n-p (format "Close session %s? " label)))
      (when (and fallback (agent-ide--session-live-p fallback) (window-live-p win))
        (set-window-buffer win (agent-ide-session-buffer fallback)))
      (when (buffer-live-p buf)
        (kill-buffer buf))
      (agent-ide-tab-line-refresh))))

(defun agent-ide-tab-line-click-close (event)
  "Close the session tab clicked by mouse EVENT."
  (interactive "e")
  (when-let* ((session (agent-ide-tab-line--event-session event)))
    (agent-ide-tab-line--close-session
     session (agent-ide-tab-line--event-window event))))

(defun agent-ide-tab-line-click-new (event)
  "Create a new Agent IDE session from the clicked window."
  (interactive "e")
  (let ((win (agent-ide-tab-line--event-window event)))
    (when (window-live-p win)
      (select-window win))
    (let ((dir (or (when-let* ((s (agent-ide--session-for-buffer)))
                     (agent-ide-session-directory s))
                   default-directory)))
      (agent-ide--start-session dir (agent-ide--read-backend "Agent backend")))))

(defun agent-ide-tab-line-scroll-left (event)
  "Scroll the clicked window's tab line one tab to the left."
  (interactive "e")
  (let* ((win (agent-ide-tab-line--event-window event))
         (offset (or (window-parameter win 'agent-ide-tab-line-offset) 0)))
    (set-window-parameter win 'agent-ide-tab-line-offset (max 0 (1- offset)))
    (set-window-parameter win 'agent-ide-tab-line-manual-scroll t)
    (agent-ide-tab-line-refresh)))

(defun agent-ide-tab-line-scroll-right (event)
  "Scroll the clicked window's tab line one tab to the right."
  (interactive "e")
  (let* ((win (agent-ide-tab-line--event-window event))
         (sessions (agent-ide-tab-line--ordered-sessions))
         (offset (or (window-parameter win 'agent-ide-tab-line-offset) 0))
         (max-offset (max 0 (1- (length sessions)))))
    (set-window-parameter win 'agent-ide-tab-line-offset
                          (min max-offset (1+ offset)))
    (set-window-parameter win 'agent-ide-tab-line-manual-scroll t)
    (agent-ide-tab-line-refresh)))

;;; Interactive Keyboard Commands

(defun agent-ide-tab-line--step (delta)
  "Switch the current window's session tab by DELTA steps."
  (let* ((sessions (agent-ide-tab-line--ordered-sessions))
         (count (length sessions))
         (current (agent-ide--current-session))
         (idx (and current (seq-position sessions current))))
    (when (zerop count)
      (user-error "No live Agent IDE sessions"))
    (if (= count 1)
        (message "Only one Agent IDE session open")
      (let* ((raw (+ (or idx 0) delta))
             (next-idx (if agent-ide-tab-line-cycle
                           (mod raw count)
                         (max 0 (min (1- count) raw)))))
        (set-window-parameter nil 'agent-ide-tab-line-manual-scroll nil)
        (agent-ide-tab-line--show-session-in-window (nth next-idx sessions))))))

;;;###autoload
(defun agent-ide-tab-line-next (&optional count)
  "Switch to the next Agent IDE session tab (COUNT steps right)."
  (interactive "p")
  (agent-ide-tab-line--step (or count 1)))

;;;###autoload
(defun agent-ide-tab-line-previous (&optional count)
  "Switch to the previous Agent IDE session tab (COUNT steps left)."
  (interactive "p")
  (agent-ide-tab-line--step (- (or count 1))))

;;;###autoload
(defun agent-ide-tab-line-select-index (index)
  "Switch to the 1-based INDEX session tab."
  (interactive "p")
  (let* ((sessions (agent-ide-tab-line--ordered-sessions))
         (target (and (> index 0) (nth (1- index) sessions))))
    (unless target
      (user-error "No Agent IDE tab %d" index))
    (set-window-parameter nil 'agent-ide-tab-line-manual-scroll nil)
    (agent-ide-tab-line--show-session-in-window target)))

;;;###autoload
(defun agent-ide-tab-line-jump-attention ()
  "Jump to the next session awaiting user input (`ask') or `failed'."
  (interactive)
  (let* ((sessions (agent-ide-tab-line--ordered-sessions))
         (current (agent-ide--current-session))
         (idx (or (and current (seq-position sessions current)) -1))
         (ordered (append (nthcdr (1+ idx) sessions)
                          (seq-take sessions (max 0 (1+ idx)))))
         (target (seq-find
                  (lambda (s)
                    (and (not (eq s current))
                         (member (agent-ide-tab-line--display-status s)
                                 '("ask" "failed"))))
                  ordered)))
    (unless target
      (user-error "No other Agent IDE session needs attention"))
    (set-window-parameter nil 'agent-ide-tab-line-manual-scroll nil)
    (agent-ide-tab-line--show-session-in-window target)))

;;;###autoload
(defun agent-ide-tab-line-close-current ()
  "Close the current Agent IDE session tab."
  (interactive)
  (let ((session (or (agent-ide--current-session)
                     (user-error "No Agent IDE session in this buffer"))))
    (agent-ide-tab-line--close-session session (selected-window))))

;;;###autoload
(defun agent-ide-tab-line-toggle ()
  "Toggle the Agent IDE tab line on or off."
  (interactive)
  (setq agent-ide-tab-line-enable (not agent-ide-tab-line-enable))
  (agent-ide-tab-line--apply-all-buffers)
  (message "Agent IDE tab line %s"
           (if agent-ide-tab-line-enable "enabled" "disabled")))

;;; Shared Layout Helpers

(defun agent-ide-tab-line--show-close-p (selected-p)
  "Return non-nil if close button should be shown for tab with SELECTED-P."
  (pcase agent-ide-tab-line-show-close-button
    ('selected selected-p)
    ('nil nil)
    (_ t)))

(defun agent-ide-tab-line--tab-display-text (session index max-title)
  "Return truncated display text (number + title + buffer index) for SESSION."
  (let* ((label (agent-ide-tab-line--session-label session))
         (short (agent-ide-tab-line--truncate label max-title))
         (buf-index (agent-ide-tab-line--buffer-index session))
         (suffix (if buf-index (format " <%d>" buf-index) ""))
         (num (if agent-ide-tab-line-show-numbers (format "%d " index) "")))
    (concat num short suffix)))

(defun agent-ide-tab-line--tab-column-width (session index selected-p max-title)
  "Return approximate column width for SESSION's rendered tab."
  (let* ((text (agent-ide-tab-line--tab-display-text session index max-title))
         (close-w (if (agent-ide-tab-line--show-close-p selected-p) 3 1)))
    (+ 2 ;; leading padding
       2 ;; icon + space
       (string-width text)
       close-w)))

(defun agent-ide-tab-line--choose-title-width (sessions current-session avail-cols)
  "Choose a per-tab title width for SESSIONS to fit AVAIL-COLS when possible."
  (let* ((max-w (max 4 agent-ide-tab-line-max-title-width))
         (min-w (min max-w (max 4 agent-ide-tab-line-min-title-width)))
         (width max-w)
         (total (lambda (w)
                  (let ((sum 0) (i 1))
                    (dolist (s sessions sum)
                      (setq sum (+ sum
                                   (agent-ide-tab-line--tab-column-width
                                    s i (eq s current-session) w)
                                   1))
                      (setq i (1+ i)))))))
    (while (and (> width min-w)
                (> (funcall total width) avail-cols))
      (setq width (1- width)))
    width))

(defun agent-ide-tab-line--visible-range (sessions current-session avail-cols title-w)
  "Return (START . END) slice of SESSIONS fitting AVAIL-COLS.
START is inclusive, END is exclusive."
  (let* ((count (length sessions))
         (widths (cl-loop for s in sessions
                          for i from 1
                          collect (1+ (agent-ide-tab-line--tab-column-width
                                       s i (eq s current-session) title-w))))
         (total (apply #'+ widths)))
    (if (<= total avail-cols)
        (progn
          (set-window-parameter nil 'agent-ide-tab-line-offset 0)
          (set-window-parameter nil 'agent-ide-tab-line-manual-scroll nil)
          (cons 0 count))
      (let* ((budget (max 12 (- avail-cols 6))) ;; room for `‹' and `›'
             (cur-idx (or (seq-position sessions current-session) 0))
             (manual (window-parameter nil 'agent-ide-tab-line-manual-scroll))
             (start (max 0 (min (1- count)
                                (or (window-parameter nil 'agent-ide-tab-line-offset) 0))))
             (fit-end (lambda (s)
                        (let ((used 0) (e s))
                          (while (and (< e count)
                                      (or (= e s)
                                          (<= (+ used (nth e widths)) budget)))
                            (setq used (+ used (nth e widths))
                                  e (1+ e)))
                          e)))
             (end (funcall fit-end start)))
        (unless manual
          (when (< cur-idx start)
            (setq start cur-idx
                  end (funcall fit-end start)))
          (while (and (>= cur-idx end) (< start cur-idx))
            (setq start (1+ start)
                  end (funcall fit-end start))))
        (set-window-parameter nil 'agent-ide-tab-line-offset start)
        (cons start end)))))

;;; SVG Rounded Pill Renderer (Rex Style)

(defun agent-ide-tab-line--svg-font-family ()
  "Return a clean font-family stack for SVG tab text."
  (let ((family (face-attribute 'default :family nil t)))
    (if (and (stringp family) (not (string-empty-p family)))
        (format "%s, -apple-system, BlinkMacSystemFont, sans-serif"
                (agent-ide-tab-line--xml-escape family))
      "-apple-system, BlinkMacSystemFont, sans-serif")))

(defun agent-ide-tab-line--svg-font-size ()
  "Return UI tab font size in pixels scaled cleanly from the frame font."
  (let* ((pt (face-attribute 'default :height nil t))
         (px (if (integerp pt) (* (/ pt 10.0) 0.76) 13.0)))
    (max 11.5 (min 15.0 px))))

(defun agent-ide-tab-line--measure-svg-text (text)
  "Estimate pixel width of TEXT rendered at the tab SVG font size."
  (let ((ratio (/ (agent-ide-tab-line--svg-font-size)
                  (max 12.0 (if (integerp (face-attribute 'default :height nil t))
                                (/ (face-attribute 'default :height nil t) 10.0)
                              16.0)))))
    (if (and (display-graphic-p) (fboundp 'string-pixel-width))
        (max 16 (ceiling (string-pixel-width
                          (propertize text 'face (list :height ratio)))))
      (max 16 (* (string-width text) 8)))))

(defun agent-ide-tab-line--svg-status-dot (status dark-p cx cy)
  "Return SVG markup for the status indicator dot at (CX, CY)."
  (let* ((spec (agent-ide-tab-line--status-svg-spec status dark-p))
         (color (plist-get spec :color))
         (filled (plist-get spec :filled))
         (halo (plist-get spec :halo)))
    (concat
     (when halo
       (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"5.8\" fill=\"%s\" fill-opacity=\"%s\"/>"
               cx cy color (if dark-p "0.24" "0.18")))
     (if filled
         (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"3.3\" fill=\"%s\"/>"
                 cx cy color)
       (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"3.0\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.35\"/>"
               cx cy color)))))

(defun agent-ide-tab-line--svg-pill-body (text status selected-p show-close palette)
  "Build SVG markup for a pill tab body (left-rounded or full pill).
TEXT is the unescaped tab label.  When SHOW-CLOSE is non-nil, the right
edge stays flat to join seamlessly with the close-button cap."
  (let* ((dark-p (plist-get palette :dark-p))
         (pill-h (max 22 agent-ide-tab-line-pill-height))
         (svg-h (+ pill-h 4))
         (top 1.5)
         (bot (+ top pill-h))
         (cy (+ top (/ pill-h 2.0)))
         (r (min (max 4 agent-ide-tab-line-pill-radius) (/ pill-h 2.0)))
         (text-w (ceiling (* 1.05 (agent-ide-tab-line--measure-svg-text text))))
         (dot-x 13.5)
         (text-x 23.5)
         (right-pad (if show-close 8 14))
         (w (max (+ (round text-x) text-w right-pad)
                 (if show-close 56 72)))
         (fill (if selected-p
                   (plist-get palette :active-bg)
                 (plist-get palette :inactive-pill-bg)))
         (border (if selected-p
                     (plist-get palette :active-border)
                   (plist-get palette :inactive-border)))
         (fg (if selected-p
                 (plist-get palette :fg)
               (plist-get palette :muted-fg)))
         (weight (if selected-p "600" "400"))
         (font-size (agent-ide-tab-line--svg-font-size))
         (font-family (agent-ide-tab-line--svg-font-family))
         (escaped (agent-ide-tab-line--xml-escape text))
         (shadow-op (if dark-p "0.28" "0.08"))
         (bg-shape
          (if show-close
              (concat
               (when selected-p
                 (format "<path d=\"M %.1f,%.1f H %d V %.1f H %.1f A %.1f,%.1f 0 0 1 0.5,%.1f V %.1f A %.1f,%.1f 0 0 1 %.1f,%.1f Z\" fill=\"#000000\" fill-opacity=\"%s\"/>"
                         (+ 0.5 r) (+ top 1.0) w (+ bot 1.0)
                         (+ 0.5 r) r r (- (+ bot 1.0) r)
                         (+ top 1.0 r) r r (+ 0.5 r) (+ top 1.0)
                         shadow-op))
               (format "<path d=\"M %.1f,%.1f H %d V %.1f H %.1f A %.1f,%.1f 0 0 1 0.5,%.1f V %.1f A %.1f,%.1f 0 0 1 %.1f,%.1f Z\" fill=\"%s\"/>"
                       (+ 0.5 r) top w bot
                       (+ 0.5 r) r r (- bot r)
                       (+ top r) r r (+ 0.5 r) top
                       fill)
               (format "<path d=\"M %d,%.1f H %.1f A %.1f,%.1f 0 0 0 0.5,%.1f V %.1f A %.1f,%.1f 0 0 0 %.1f,%.1f H %d\" fill=\"none\" stroke=\"%s\" stroke-width=\"1\"/>"
                       w top (+ 0.5 r) r r (+ top r)
                       (- bot r) r r (+ 0.5 r) bot w
                       border))
            (concat
             (when selected-p
               (format "<rect x=\"0.5\" y=\"%.1f\" width=\"%d\" height=\"%d\" rx=\"%.1f\" fill=\"#000000\" fill-opacity=\"%s\"/>"
                       (+ top 1.0) (1- w) pill-h r shadow-op))
             (format "<rect x=\"0.5\" y=\"%.1f\" width=\"%d\" height=\"%d\" rx=\"%.1f\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
                     top (1- w) pill-h r fill border)))))
    (format
     (concat "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
             "%s"
             "%s"
             "<text x=\"%.1f\" y=\"%.1f\" dy=\"0.35em\" font-family=\"%s\" font-size=\"%.1f\" font-weight=\"%s\" fill=\"%s\">%s</text>"
             "</svg>")
     w svg-h w svg-h
     bg-shape
     (agent-ide-tab-line--svg-status-dot status dark-p dot-x cy)
     text-x cy font-family font-size weight fg escaped)))

(defun agent-ide-tab-line--svg-pill-close (selected-p palette)
  "Build SVG markup for the right rounded close-button cap of a pill tab."
  (let* ((dark-p (plist-get palette :dark-p))
         (pill-h (max 22 agent-ide-tab-line-pill-height))
         (svg-h (+ pill-h 4))
         (top 1.5)
         (bot (+ top pill-h))
         (cy (+ top (/ pill-h 2.0)))
         (r (min (max 4 agent-ide-tab-line-pill-radius) (/ pill-h 2.0)))
         (w 22)
         (cx 10.0)
         (fill (if selected-p
                   (plist-get palette :active-bg)
                 (plist-get palette :inactive-pill-bg)))
         (border (if selected-p
                     (plist-get palette :active-border)
                   (plist-get palette :inactive-border)))
         (close-fg (if selected-p
                       (plist-get palette :close-active-fg)
                     (plist-get palette :close-inactive-fg)))
         (shadow-op (if dark-p "0.28" "0.08"))
         (rx-edge (- w 0.5)))
    (format
     (concat "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
             "%s"
             "<path d=\"M 0,%.1f H %.1f A %.1f,%.1f 0 0 1 %.1f,%.1f V %.1f A %.1f,%.1f 0 0 1 %.1f,%.1f H 0 Z\" fill=\"%s\"/>"
             "<path d=\"M 0,%.1f H %.1f A %.1f,%.1f 0 0 1 %.1f,%.1f V %.1f A %.1f,%.1f 0 0 1 %.1f,%.1f H 0\" fill=\"none\" stroke=\"%s\" stroke-width=\"1\"/>"
             "<path d=\"M %.1f,%.1f L %.1f,%.1f M %.1f,%.1f L %.1f,%.1f\" stroke=\"%s\" stroke-width=\"1.35\" stroke-linecap=\"round\"/>"
             "</svg>")
     w svg-h w svg-h
     (if selected-p
         (format "<path d=\"M 0,%.1f H %.1f A %.1f,%.1f 0 0 1 %.1f,%.1f V %.1f A %.1f,%.1f 0 0 1 %.1f,%.1f H 0 Z\" fill=\"#000000\" fill-opacity=\"%s\"/>"
                 (+ top 1.0) (- rx-edge r) r r rx-edge (+ top 1.0 r)
                 (- (+ bot 1.0) r) r r (- rx-edge r) (+ bot 1.0) shadow-op)
       "")
     top (- rx-edge r) r r rx-edge (+ top r) (- bot r) r r (- rx-edge r) bot fill
     top (- rx-edge r) r r rx-edge (+ top r) (- bot r) r r (- rx-edge r) bot border
     (- cx 2.8) (- cy 2.8) (+ cx 2.8) (+ cy 2.8)
     (+ cx 2.8) (- cy 2.8) (- cx 2.8) (+ cy 2.8)
     close-fg)))

(defun agent-ide-tab-line--svg-icon-button (kind palette)
  "Build SVG markup for a compact rounded icon button of KIND.
KIND is one of `new', `left', or `right'."
  (let* ((pill-h (max 22 agent-ide-tab-line-pill-height))
         (svg-h (+ pill-h 4))
         (top 1.5)
         (cy (+ top (/ pill-h 2.0)))
         (r (min (max 4 agent-ide-tab-line-pill-radius) (/ pill-h 2.0)))
         (w (if (eq kind 'new) pill-h 22))
         (cx (/ w 2.0))
         (fg (plist-get palette :muted-fg))
         (icon
          (pcase kind
            ('new
             (format "<path d=\"M %.1f,%.1f V %.1f M %.1f,%.1f H %.1f\" stroke=\"%s\" stroke-width=\"1.6\" stroke-linecap=\"round\"/>"
                     cx (- cy 4.5) (+ cy 4.5)
                     (- cx 4.5) cy (+ cx 4.5) fg))
            ('left
             (format "<path d=\"M %.1f,%.1f L %.1f,%.1f L %.1f,%.1f\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.6\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"
                     (+ cx 2.0) (- cy 4.2) (- cx 2.2) cy (+ cx 2.0) (+ cy 4.2) fg))
            ('right
             (format "<path d=\"M %.1f,%.1f L %.1f,%.1f L %.1f,%.1f\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.6\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"
                     (- cx 2.0) (- cy 4.2) (+ cx 2.2) cy (- cx 2.0) (+ cy 4.2) fg)))))
    (format
     (concat "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
             "<rect x=\"0.5\" y=\"%.1f\" width=\"%d\" height=\"%d\" rx=\"%.1f\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
             "%s"
             "</svg>")
     w svg-h w svg-h
     top (1- w) pill-h r
     (plist-get palette :inactive-pill-bg)
     (plist-get palette :inactive-border)
     icon)))

(defun agent-ide-tab-line--svg-image (svg)
  "Create an inline Emacs SVG image spec from SVG markup."
  (create-image svg 'svg t :ascent 'center :margin '(0 . 3)))

(defun agent-ide-tab-line--pill-gap (pixels)
  "Return a bar-colored horizontal spacer of PIXELS width."
  (propertize " "
              'face 'agent-ide-tab-line-bar
              'display `(space :width (,pixels))))

(defun agent-ide-tab-line--format-pill-tab (session index selected-p title-w palette)
  "Return list of propertized SVG pill segments for SESSION."
  (let* ((status (agent-ide-tab-line--display-status session))
         (text (agent-ide-tab-line--tab-display-text session index title-w))
         (label (agent-ide-tab-line--session-label session))
         (tooltip (agent-ide-tab-line--tooltip session status))
         (show-close (agent-ide-tab-line--show-close-p selected-p))
         (body-svg (agent-ide-tab-line--svg-pill-body
                    text status selected-p show-close palette))
         (body (propertize
                " "
                'display (agent-ide-tab-line--svg-image body-svg)
                'face 'agent-ide-tab-line-bar
                'pointer 'hand
                'keymap agent-ide-tab-line-tab-map
                'help-echo tooltip
                'agent-ide-session session
                'agent-ide-tab-selected selected-p
                'agent-ide-tab-text text)))
    (if show-close
        (let* ((close-svg (agent-ide-tab-line--svg-pill-close
                           selected-p palette))
               (close (propertize
                       " "
                       'display (agent-ide-tab-line--svg-image close-svg)
                       'face 'agent-ide-tab-line-bar
                       'pointer 'hand
                       'keymap agent-ide-tab-line-close-map
                       'help-echo (format "Close session %s" label)
                       'agent-ide-session session)))
          (list body close))
      (list body))))

;;; Flat Text Renderer (Fallback / Flat Style)

(defun agent-ide-tab-line--format-flat-tab (session index selected-p title-w)
  "Return list of propertized flat text segments for SESSION."
  (let* ((status (agent-ide-tab-line--display-status session))
         (glyph-face (agent-ide-tab-line--status-glyph-and-face status))
         (glyph (car glyph-face))
         (status-face (cdr glyph-face))
         (tab-face (if selected-p
                       'agent-ide-tab-line-tab-current
                     'agent-ide-tab-line-tab-inactive))
         (hover-face (if selected-p
                         'agent-ide-tab-line-tab-current
                       'agent-ide-tab-line-tab-hover))
         (label (agent-ide-tab-line--session-label session))
         (short (agent-ide-tab-line--escape-percent
                 (agent-ide-tab-line--truncate label title-w)))
         (buf-index (agent-ide-tab-line--buffer-index session))
         (suffix (if buf-index (format " <%d>" buf-index) ""))
         (num (if agent-ide-tab-line-show-numbers (format "%d " index) ""))
         (tooltip (agent-ide-tab-line--tooltip session status))
         (show-close (agent-ide-tab-line--show-close-p selected-p))
         (body (concat "  " num glyph " " short suffix (if show-close " " "  "))))
    (add-text-properties
     0 (length body)
     (list 'face tab-face
           'mouse-face hover-face
           'keymap agent-ide-tab-line-tab-map
           'help-echo tooltip
           'agent-ide-session session
           'agent-ide-tab-selected selected-p)
     body)
    (let ((glyph-start (+ 2 (length num))))
      (add-face-text-property glyph-start (+ glyph-start (length glyph))
                              status-face nil body))
    (if show-close
        (let* ((close-hover (if selected-p
                                'agent-ide-tab-line-close-current-hover
                              'agent-ide-tab-line-close-inactive-hover))
               (close (propertize
                       "× "
                       'face (list 'agent-ide-tab-line-close tab-face)
                       'mouse-face close-hover
                       'keymap agent-ide-tab-line-close-map
                       'help-echo (format "Close session %s" label)
                       'agent-ide-session session)))
          (list body close))
      (list body))))

(defun agent-ide-tab-line--separator ()
  "Return a subtle flat vertical separator between inactive flat tabs."
  (propertize "│" 'face 'agent-ide-tab-line-separator))

(defun agent-ide-tab-line--new-button (&optional pill-p palette)
  "Return the `+' new-session button (SVG pill when PILL-P, else text)."
  (if pill-p
      (propertize " "
                  'display (agent-ide-tab-line--svg-image
                            (agent-ide-tab-line--svg-icon-button 'new palette))
                  'face 'agent-ide-tab-line-bar
                  'pointer 'hand
                  'keymap agent-ide-tab-line-new-map
                  'help-echo "New Agent IDE session")
    (propertize " + "
                'face 'agent-ide-tab-line-new
                'mouse-face 'agent-ide-tab-line-new-hover
                'keymap agent-ide-tab-line-new-map
                'help-echo "New Agent IDE session")))

(defun agent-ide-tab-line--scroll-button (direction &optional pill-p palette)
  "Return a scroll button for DIRECTION (`left' or `right')."
  (let ((map (if (eq direction 'left)
                 agent-ide-tab-line-scroll-left-map
               agent-ide-tab-line-scroll-right-map))
        (tip (if (eq direction 'left) "Scroll tabs left" "Scroll tabs right")))
    (if pill-p
        (propertize " "
                    'display (agent-ide-tab-line--svg-image
                              (agent-ide-tab-line--svg-icon-button
                               direction palette))
                    'face 'agent-ide-tab-line-bar
                    'pointer 'hand
                    'keymap map
                    'help-echo tip)
      (propertize (if (eq direction 'left) " ‹ " " › ")
                  'face 'agent-ide-tab-line-scroll
                  'mouse-face 'agent-ide-tab-line-tab-hover
                  'keymap map
                  'help-echo tip))))

(defun agent-ide-tab-line--render ()
  "Build the tab-line format list for the current window."
  (let* ((sessions (agent-ide-tab-line--ordered-sessions))
         (current (agent-ide--session-for-buffer))
         (pill-p (agent-ide-tab-line--use-svg-pills-p))
         (palette (when pill-p (agent-ide-tab-line--palette)))
         (win-cols (max 20 (or (window-body-width) 80)))
         (avail-cols (max 16 (- win-cols
                                (if agent-ide-tab-line-show-new-button 5 2))))
         (title-w (agent-ide-tab-line--choose-title-width
                   sessions current avail-cols))
         (range (agent-ide-tab-line--visible-range
                 sessions current avail-cols title-w))
         (start (car range))
         (end (cdr range))
         (count (length sessions))
         (parts nil))
    (when pill-p
      (push (agent-ide-tab-line--pill-gap 8) parts))
    (when (> start 0)
      (push (agent-ide-tab-line--scroll-button 'left pill-p palette) parts)
      (when pill-p
        (push (agent-ide-tab-line--pill-gap 6) parts)))
    (cl-loop for i from start below end
             for session = (nth i sessions)
             for selected-p = (eq session current)
             for prev-selected-p = (and (> i start)
                                        (eq (nth (1- i) sessions) current))
             do
             (when (> i start)
               (if pill-p
                   (push (agent-ide-tab-line--pill-gap 6) parts)
                 (when (and (not selected-p) (not prev-selected-p))
                   (push (agent-ide-tab-line--separator) parts))))
             (dolist (piece (if pill-p
                                (agent-ide-tab-line--format-pill-tab
                                 session (1+ i) selected-p title-w palette)
                              (agent-ide-tab-line--format-flat-tab
                               session (1+ i) selected-p title-w)))
               (push piece parts)))
    (when (< end count)
      (when pill-p
        (push (agent-ide-tab-line--pill-gap 6) parts))
      (push (agent-ide-tab-line--scroll-button 'right pill-p palette) parts))
    (when agent-ide-tab-line-show-new-button
      (when pill-p
        (push (agent-ide-tab-line--pill-gap 6) parts))
      (push (agent-ide-tab-line--new-button pill-p palette) parts))
    (nreverse parts)))

(defun agent-ide-tab-line--format ()
  "Return cached or freshly rendered tab-line format for the current window."
  (when agent-ide-tab-line-enable
    (let* ((win (selected-window))
           (make-key
            (lambda ()
              (list agent-ide-tab-line--generation
                    (agent-ide--session-for-buffer)
                    (window-body-width win)
                    (window-parameter win 'agent-ide-tab-line-offset)
                    agent-ide-tab-line-style
                    (display-graphic-p))))
           (key (funcall make-key))
           (cache (window-parameter win 'agent-ide-tab-line-cache)))
      (if (and cache (equal (car cache) key))
          (cdr cache)
        (let ((rendered (agent-ide-tab-line--render)))
          (set-window-parameter win 'agent-ide-tab-line-cache
                                (cons (funcall make-key) rendered))
          rendered)))))

;;; Buffer Setup & Lifecycle Hooks

(defun agent-ide-tab-line--clear-face-remaps ()
  "Remove buffer-local tab-line face remappings."
  (dolist (cookie agent-ide-tab-line--face-cookies)
    (ignore-errors
      (face-remap-remove-relative cookie)))
  (setq-local agent-ide-tab-line--face-cookies nil))

(defun agent-ide-tab-line--install-face-remaps ()
  "Remap built-in `tab-line' faces buffer-locally to our bar face."
  (agent-ide-tab-line--clear-face-remaps)
  (let ((cookies nil))
    (dolist (face '(tab-line tab-line-active tab-line-inactive))
      (when (facep face)
        (push (face-remap-add-relative face 'agent-ide-tab-line-bar) cookies)))
    (setq-local agent-ide-tab-line--face-cookies cookies)))

(defun agent-ide-tab-line-setup-buffer ()
  "Configure or remove the Agent IDE tab line in the current buffer."
  (if agent-ide-tab-line-enable
      (progn
        (agent-ide-tab-line--install-face-remaps)
        (setq-local tab-line-format '(:eval (agent-ide-tab-line--format))))
    (agent-ide-tab-line--clear-face-remaps)
    (setq-local tab-line-format nil)))

(defun agent-ide-tab-line-refresh ()
  "Invalidate cached tab lines and trigger redisplay."
  (cl-incf agent-ide-tab-line--generation)
  (force-mode-line-update t))

(defun agent-ide-tab-line--apply-all-buffers ()
  "Apply current `agent-ide-tab-line-enable' state to all live session buffers."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (derived-mode-p 'agent-ide-session-mode)
          (agent-ide-tab-line-setup-buffer)))))
  (agent-ide-tab-line-refresh))

(defun agent-ide-tab-line-on-session-created (&optional _session)
  "React to a newly created Agent IDE session."
  (agent-ide-tab-line-refresh))

(defun agent-ide-tab-line-on-sessions-changed ()
  "React to Agent IDE session list or status changes."
  (agent-ide-tab-line-refresh))

;; Initialize theme-aware faces and apply to any already-open session buffers
;; (important for hot-reloading).
(agent-ide-tab-line-refresh-faces)
(agent-ide-tab-line--apply-all-buffers)

(provide 'agent-ide-tab-line)

;;; agent-ide-tab-line.el ends here
