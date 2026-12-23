;;; agent-ide-mode-line.el --- Global mode-line summary indicator -*- lexical-binding: t; -*-

;;; Commentary:

;; Global mode-line indicator showing the aggregated status across all
;; live Agent IDE sessions.  If any session awaits user approval or a
;; structured question, the indicator highlights the approval state.
;; Renders a compact theme-aware rounded SVG pill badge on graphic
;; displays (with a crisp styled text fallback on terminals).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-ide-core)
(require 'agent-ide-renderer)

(declare-function agent-ide-switch-buffer "agent-ide-session" ())
(declare-function agent-ide--display-buffer "agent-ide-session" (buffer))
(declare-function agent-ide-sidebar "agent-ide-sidebar" ())
(declare-function agent-ide-sidebar--display-session "agent-ide-sidebar" (session))

(defgroup agent-ide-mode-line nil
  "Global mode-line status indicator for Agent IDE."
  :group 'agent-ide
  :prefix "agent-ide-mode-line-")

(defvar agent-ide-mode-line--cache-key nil
  "Cache key for the last rendered mode-line indicator.")

(defvar agent-ide-mode-line--cache-value nil
  "Cached rendered mode-line indicator string.")

(defconst agent-ide-mode-line--global-entry
  '(agent-ide-mode-line-enable (:eval (agent-ide-mode-line--format)))
  "Entry installed in `global-mode-string'.")

(defcustom agent-ide-mode-line-enable t
  "When non-nil, display the aggregated Agent IDE status in the mode line."
  :type 'boolean
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-mode-line--sync-global-mode-string)
           (agent-ide-mode-line--sync-global-mode-string)))
  :group 'agent-ide-mode-line)

(defcustom agent-ide-mode-line-style 'pill
  "Visual style for the Agent IDE mode-line indicator.
`pill' renders a crisp rounded SVG capsule badge on graphic displays
\(falling back to `flat' when SVG images are unavailable).
`flat' renders compact styled text."
  :type '(choice (const :tag "Rounded SVG pill" pill)
                 (const :tag "Minimal flat text" flat))
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-mode-line-refresh)
           (agent-ide-mode-line-refresh)))
  :group 'agent-ide-mode-line)

(defcustom agent-ide-mode-line-hide-when-empty t
  "When non-nil, hide the mode-line indicator if no Agent IDE session is open."
  :type 'boolean
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-mode-line-refresh)
           (agent-ide-mode-line-refresh)))
  :group 'agent-ide-mode-line)

(defcustom agent-ide-mode-line-pill-height 18
  "Height in pixels of the rounded SVG pill badge in `pill' style."
  :type 'integer
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-mode-line-refresh)
           (agent-ide-mode-line-refresh)))
  :group 'agent-ide-mode-line)

(defcustom agent-ide-mode-line-prefix "Agent"
  "Short prefix shown inside the mode-line indicator."
  :type 'string
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-mode-line-refresh)
           (agent-ide-mode-line-refresh)))
  :group 'agent-ide-mode-line)

(defcustom agent-ide-mode-line-labels
  '((ask . "Approve")
    (running . "Running")
    (pending . "Starting")
    (failed . "Error")
    (idle . "Idle"))
  "Alist mapping aggregated Agent IDE states to display labels."
  :type '(alist :key-type (choice (const :tag "Needs approval / input" ask)
                                  (const :tag "Running" running)
                                  (const :tag "Starting / resuming" pending)
                                  (const :tag "Failed / disconnected" failed)
                                  (const :tag "Idle" idle))
                :value-type string)
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-mode-line-refresh)
           (agent-ide-mode-line-refresh)))
  :group 'agent-ide-mode-line)

;;; Faces (used in flat mode and as theme color anchors)

(defface agent-ide-mode-line-ask
  '((t :inherit warning :weight semi-bold))
  "Face for the mode-line indicator when any session awaits approval."
  :group 'agent-ide-mode-line)

(defface agent-ide-mode-line-running
  '((t :inherit success :weight semi-bold))
  "Face for the mode-line indicator when sessions are running."
  :group 'agent-ide-mode-line)

(defface agent-ide-mode-line-pending
  '((t :inherit font-lock-constant-face :weight semi-bold))
  "Face for the mode-line indicator when sessions are starting or resuming."
  :group 'agent-ide-mode-line)

(defface agent-ide-mode-line-failed
  '((t :inherit error :weight semi-bold))
  "Face for the mode-line indicator when sessions have failed or disconnected."
  :group 'agent-ide-mode-line)

(defface agent-ide-mode-line-idle
  '((t :inherit shadow :weight normal))
  "Face for the mode-line indicator when all sessions are idle."
  :group 'agent-ide-mode-line)

;;; Session State Inspection & Aggregation

(defun agent-ide-mode-line--pending-approval-p (session)
  "Return non-nil when SESSION has an unanswered approval or question."
  (let ((found (when-let* ((forms (agent-ide--session-metadata-get
                                   session :elicitations)))
                 (> (hash-table-count forms) 0))))
    (unless found
      (when-let* ((tools (agent-ide-renderer-active-tools session)))
        (maphash
         (lambda (_key record)
           (when (and (plist-get record :permission)
                      (plist-get record :pending))
             (setq found t)))
         tools)))
    found))

(defun agent-ide-mode-line--pending-detail (session)
  "Return the title of SESSION's pending approval or question, or nil."
  (let ((title nil))
    (when-let* ((tools (agent-ide-renderer-active-tools session)))
      (maphash
       (lambda (_key record)
         (when (and (null title)
                    (plist-get record :permission)
                    (plist-get record :pending))
           (setq title (or (plist-get record :title) "approval"))))
       tools))
    (or title
        (when-let* ((forms (agent-ide--session-metadata-get
                            session :elicitations)))
          (when (> (hash-table-count forms) 0)
            "question")))))

(defun agent-ide-mode-line--active-tool (session)
  "Return title of SESSION's latest in-progress tool call, or nil."
  (let ((active nil)
        (best-pos -1))
    (when-let* ((tools (agent-ide-renderer-active-tools session)))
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
       tools))
    active))

(defun agent-ide-mode-line--session-state (session)
  "Return classified state symbol for SESSION.
One of `ask', `running', `pending', `failed', or `idle'."
  (if (agent-ide-mode-line--pending-approval-p session)
      'ask
    (pcase (downcase (or (agent-ide-session-status session) "idle"))
      ((or "running" "working") 'running)
      ((or "starting" "initializing" "creating-session" "forking" "resuming" "interrupting")
       'pending)
      ((or "failed" "disconnected") 'failed)
      (_ 'idle))))

(defun agent-ide-mode-line--state-priority (state)
  "Return numeric sort priority for STATE (smaller is higher priority)."
  (pcase state
    ('ask 0)
    ('running 1)
    ('pending 2)
    ('failed 3)
    (_ 4)))

(defun agent-ide-mode-line--summary ()
  "Compute aggregated status summary across all live Agent IDE sessions.
Return a plist with keys `:state', `:total', `:ask', `:running',
`:pending', `:failed', `:idle', and `:sessions' (list of (SESSION . STATE)
ordered by priority)."
  (let ((live (cl-remove-if-not #'agent-ide--session-live-p agent-ide--sessions))
        (ask 0) (running 0) (pending 0) (failed 0) (idle 0)
        (items nil))
    (dolist (session (reverse live))
      (let ((st (agent-ide-mode-line--session-state session)))
        (pcase st
          ('ask (cl-incf ask))
          ('running (cl-incf running))
          ('pending (cl-incf pending))
          ('failed (cl-incf failed))
          (_ (cl-incf idle)))
        (push (cons session st) items)))
    (setq items (cl-stable-sort (nreverse items)
                                (lambda (a b)
                                  (< (agent-ide-mode-line--state-priority (cdr a))
                                     (agent-ide-mode-line--state-priority (cdr b))))))
    (let* ((total (length items))
           (state (cond
                   ((zerop total) nil)
                   ((> ask 0) 'ask)
                   ((> running 0) 'running)
                   ((> pending 0) 'pending)
                   ((> failed 0) 'failed)
                   (t 'idle))))
      (list :state state
            :total total
            :ask ask
            :running running
            :pending pending
            :failed failed
            :idle idle
            :sessions items))))

;;; Text & Tooltip Formatting

(defun agent-ide-mode-line--label (state)
  "Return display label string for aggregated STATE."
  (or (alist-get state agent-ide-mode-line-labels)
      (pcase state
        ('ask "Approve")
        ('running "Running")
        ('pending "Starting")
        ('failed "Error")
        (_ "Idle"))))

(defun agent-ide-mode-line--pill-text (summary)
  "Build compact display text for SUMMARY."
  (let* ((state (plist-get summary :state))
         (total (plist-get summary :total))
         (prefix (if (and (stringp agent-ide-mode-line-prefix)
                          (not (string-empty-p agent-ide-mode-line-prefix)))
                     agent-ide-mode-line-prefix
                   nil))
         (count (pcase state
                  ('ask (plist-get summary :ask))
                  ('running (plist-get summary :running))
                  ('pending (plist-get summary :pending))
                  ('failed (plist-get summary :failed))
                  (_ total))))
    (cond
     ((null state)
      (or prefix "Agent"))
     ((eq state 'idle)
      (let ((base (or prefix (agent-ide-mode-line--label 'idle))))
        (if (> total 1)
            (format "%s %d" base total)
          base)))
     (t
      (let* ((word (agent-ide-mode-line--label state))
             (label (if (> count 1)
                        (format "%s %d" word count)
                      word)))
        (if prefix
            (format "%s · %s" prefix label)
          label))))))

(defun agent-ide-mode-line--session-name (session)
  "Return concise human-readable name for SESSION."
  (let ((label (or (agent-ide--session-title session)
                   (agent-ide--directory-name (agent-ide-session-directory session))))
        (backend (agent-ide--session-backend session)))
    (if backend
        (format "%s · %s" backend label)
      label)))

(defun agent-ide-mode-line--shorten (text max-width)
  "Shorten single-line TEXT to MAX-WIDTH columns with an ellipsis."
  (let ((clean (string-trim (replace-regexp-in-string "[[:space:]\n\r\t]+" " "
                                                      (format "%s" (or text ""))))))
    (if (<= (string-width clean) max-width)
        clean
      (truncate-string-to-width clean max-width nil nil "…"))))

(defun agent-ide-mode-line--tooltip (summary)
  "Build multi-line hover tooltip string for SUMMARY."
  (let* ((state (plist-get summary :state))
         (total (plist-get summary :total))
         (ask (plist-get summary :ask))
         (running (plist-get summary :running))
         (pending (plist-get summary :pending))
         (failed (plist-get summary :failed))
         (items (plist-get summary :sessions)))
    (if (zerop total)
        "Agent IDE: no open sessions"
      (let* ((counts
              (delq nil
                    (list (format "%d session%s" total (if (= total 1) "" "s"))
                          (when (> ask 0) (format "%d awaiting approval" ask))
                          (when (> running 0) (format "%d running" running))
                          (when (> pending 0) (format "%d starting" pending))
                          (when (> failed 0) (format "%d error" failed)))))
             (header (format "Agent IDE (%s)" (string-join counts " · ")))
             (lines (list header)))
        (dolist (item items)
          (let* ((session (car item))
                 (st (cdr item))
                 (glyph (if (eq st 'idle) "○" "●"))
                 (name (agent-ide-mode-line--session-name session))
                 (detail
                  (pcase st
                    ('ask
                     (if-let* ((d (agent-ide-mode-line--pending-detail session)))
                         (format "awaiting approval: %s"
                                 (agent-ide-mode-line--shorten d 48))
                       "awaiting approval"))
                    ('running
                     (if-let* ((tool (agent-ide-mode-line--active-tool session)))
                         (format "running (%s)"
                                 (agent-ide-mode-line--shorten tool 48))
                       "running"))
                    ('pending (or (agent-ide-session-status session) "starting"))
                    ('failed (or (agent-ide-session-status session) "failed"))
                    (_ "idle"))))
            (push (format "%s %s — %s" glyph name detail) lines)))
        (push (pcase state
                ('ask "Click: jump to session awaiting approval  |  Right-click: sidebar")
                ('failed "Click: jump to errored session  |  Right-click: sidebar")
                ('running "Click: jump to running session  |  Right-click: sidebar")
                (_ "Click: open session  |  Right-click: sidebar"))
              lines)
        (string-join (nreverse lines) "\n")))))

;;; Color & SVG Pill Rendering

(defun agent-ide-mode-line--use-svg-p ()
  "Return non-nil when SVG rounded pill rendering should be used."
  (and (eq agent-ide-mode-line-style 'pill)
       (display-graphic-p)
       (image-type-available-p 'svg)))

(defun agent-ide-mode-line--color-hex (color fallback)
  "Convert Emacs COLOR to a `#rrggbb' hex string, or FALLBACK."
  (if (agent-ide-renderer--color-defined-p color)
      (pcase-let ((`(,r ,g ,b) (color-values color)))
        (format "#%02x%02x%02x" (ash r -8) (ash g -8) (ash b -8)))
    fallback))

(defun agent-ide-mode-line--face-fg-hex (face fallback)
  "Resolve FACE's foreground color as `#rrggbb', or FALLBACK."
  (agent-ide-mode-line--color-hex (face-foreground face nil t) fallback))

(defun agent-ide-mode-line--dark-p (bg-hex)
  "Return non-nil when BG-HEX is a dark background."
  (pcase-let ((`(,r ,g ,b) (or (color-values bg-hex) '(0 0 0))))
    (< (/ (+ r g b) (* 3.0 65535.0)) 0.5)))

(defun agent-ide-mode-line--state-colors (state)
  "Return plist (:accent :fill :border :fg :filled :halo) for STATE."
  (let* ((def-bg (agent-ide-mode-line--color-hex
                  (face-background 'default nil t) "#1e2028"))
         (ml-bg (agent-ide-mode-line--color-hex
                 (or (and (agent-ide-renderer--color-defined-p
                           (face-background 'mode-line nil t))
                          (face-background 'mode-line nil t))
                     def-bg)
                 def-bg))
         (dark-p (agent-ide-mode-line--dark-p def-bg))
         ;; Use default background as pill base so the badge pops cleanly
         ;; even on brightly tinted mode-lines.
         (surface-bg (if dark-p
                         (agent-ide-renderer--blend-colors def-bg "#ffffff" 0.04)
                       def-bg))
         (def-fg (agent-ide-mode-line--face-fg-hex
                  'default (if dark-p "#e5e7eb" "#1f2937")))
         (accent (pcase state
                   ('ask (agent-ide-mode-line--face-fg-hex
                          'warning (if dark-p "#fbbf24" "#d97706")))
                   ('running (agent-ide-mode-line--face-fg-hex
                              'success (if dark-p "#4ade80" "#16a34a")))
                   ('pending (agent-ide-mode-line--face-fg-hex
                              'font-lock-constant-face
                              (if dark-p "#60a5fa" "#2563eb")))
                   ('failed (agent-ide-mode-line--face-fg-hex
                             'error (if dark-p "#f87171" "#dc2626")))
                   (_ (agent-ide-mode-line--face-fg-hex
                       'shadow (if dark-p "#9ca3af" "#6b7280")))))
         (fill-mix (pcase state
                     ('ask (if dark-p 0.24 0.16))
                     ('failed (if dark-p 0.22 0.14))
                     ('running (if dark-p 0.17 0.10))
                     ('pending (if dark-p 0.17 0.10))
                     (_ (if dark-p 0.08 0.05))))
         (border-mix (pcase state
                       ('ask (if dark-p 0.62 0.52))
                       ('failed (if dark-p 0.54 0.45))
                       ('running (if dark-p 0.45 0.38))
                       ('pending (if dark-p 0.45 0.38))
                       (_ (if dark-p 0.28 0.24))))
         (fill (agent-ide-renderer--blend-colors surface-bg accent fill-mix))
         (border (agent-ide-renderer--blend-colors surface-bg accent border-mix))
         (fg (pcase state
               ('ask (agent-ide-renderer--blend-colors accent def-fg (if dark-p 0.12 0.15)))
               ('failed (agent-ide-renderer--blend-colors accent def-fg (if dark-p 0.10 0.15)))
               ('running (agent-ide-renderer--blend-colors accent def-fg (if dark-p 0.16 0.22)))
               ('pending (agent-ide-renderer--blend-colors accent def-fg (if dark-p 0.16 0.22)))
               (_ (agent-ide-renderer--blend-colors def-fg surface-bg (if dark-p 0.32 0.30))))))
    (list :dark-p dark-p
          :ml-bg ml-bg
          :surface-bg surface-bg
          :accent accent
          :fill fill
          :border border
          :fg fg
          :filled (not (memq state '(idle nil)))
          :halo (memq state '(ask running pending failed)))))

(defun agent-ide-mode-line--xml-escape (text)
  "Escape XML special characters in TEXT for SVG embedding."
  (let ((s text))
    (setq s (string-replace "&" "&amp;" s))
    (setq s (string-replace "<" "&lt;" s))
    (setq s (string-replace ">" "&gt;" s))
    (setq s (string-replace "\"" "&quot;" s))
    (setq s (string-replace "'" "&#39;" s))
    s))

(defun agent-ide-mode-line--svg-font-family ()
  "Return an XML-safe font-family stack derived from Emacs's mode-line face."
  (let ((family (or (and (stringp (face-attribute 'mode-line :family nil t))
                         (face-attribute 'mode-line :family nil t))
                    (and (stringp (face-attribute 'default :family nil t))
                         (face-attribute 'default :family nil t)))))
    (if (and family (not (string-empty-p family)))
        (format "%s, -apple-system, BlinkMacSystemFont, sans-serif"
                (agent-ide-mode-line--xml-escape family))
      "-apple-system, BlinkMacSystemFont, sans-serif")))

(defun agent-ide-mode-line--svg-font-size (pill-h)
  "Return crisp SVG font size in pixels for PILL-H."
  (max 10.0 (min 12.5 (* pill-h 0.62))))

(defun agent-ide-mode-line--measure-svg-text (text font-size)
  "Estimate pixel width of TEXT rendered at FONT-SIZE."
  (let* ((default-h (if (integerp (face-attribute 'default :height nil t))
                        (/ (face-attribute 'default :height nil t) 10.0)
                      14.0))
         (ratio (/ font-size (max 10.0 default-h))))
    (if (and (display-graphic-p) (fboundp 'string-pixel-width))
        (max 14 (ceiling (string-pixel-width
                          (propertize text 'face (list :height ratio)))))
      (max 14 (* (string-width text) 7)))))

(defun agent-ide-mode-line--svg-pill (text state colors)
  "Return SVG markup for a compact rounded status pill with TEXT and STATE."
  (let* ((dark-p (plist-get colors :dark-p))
         (accent (plist-get colors :accent))
         (fill (plist-get colors :fill))
         (border (plist-get colors :border))
         (fg (plist-get colors :fg))
         (filled (plist-get colors :filled))
         (halo (plist-get colors :halo))
         (pill-h (max 15 (or agent-ide-mode-line-pill-height 18)))
         (svg-h (+ pill-h 2))
         (top 1.0)
         (cy (+ top (/ pill-h 2.0)))
         (r (/ pill-h 2.0))
         (font-size (agent-ide-mode-line--svg-font-size pill-h))
         (font-family (agent-ide-mode-line--svg-font-family))
         (text-w (ceiling (* 1.12 (agent-ide-mode-line--measure-svg-text text font-size))))
         (dot-x (+ 2.5 (* r 0.85)))
         (text-x (+ dot-x 8.5))
         (right-pad (+ 3.5 (* r 0.85)))
         (w (max (ceiling (+ text-x text-w right-pad)) 48))
         (weight (if (memq state '(ask failed running)) "600" "500"))
         (escaped (agent-ide-mode-line--xml-escape text))
         (dot-svg
          (concat
           (when halo
             (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"%.1f\" fill=\"%s\" fill-opacity=\"%s\"/>"
                     dot-x cy (if (eq state 'ask) 5.2 4.6) accent
                     (if (eq state 'ask)
                         (if dark-p "0.32" "0.24")
                       (if dark-p "0.22" "0.16"))))
           (if filled
               (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"2.8\" fill=\"%s\"/>"
                       dot-x cy accent)
             (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"2.6\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.25\"/>"
                     dot-x cy accent)))))
    (format
     (concat "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
             "<rect x=\"0.5\" y=\"%.1f\" width=\"%.1f\" height=\"%d\" rx=\"%.1f\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
             "%s"
             "<text x=\"%.1f\" y=\"%.1f\" dy=\"0.35em\" font-family=\"%s\" font-size=\"%.1f\" font-weight=\"%s\" fill=\"%s\">%s</text>"
             "</svg>")
     w svg-h w svg-h
     top (- w 1.0) pill-h r fill border
     dot-svg
     text-x cy font-family font-size weight fg escaped)))

(defun agent-ide-mode-line--flat-face (state)
  "Return face symbol for STATE in flat mode."
  (pcase state
    ('ask 'agent-ide-mode-line-ask)
    ('running 'agent-ide-mode-line-running)
    ('pending 'agent-ide-mode-line-pending)
    ('failed 'agent-ide-mode-line-failed)
    (_ 'agent-ide-mode-line-idle)))

;;; Interactive Actions

(defun agent-ide-mode-line--display-session (session)
  "Show SESSION buffer in an appropriate window."
  (let ((buf (agent-ide-session-buffer session)))
    (unless (buffer-live-p buf)
      (user-error "Session buffer is no longer live"))
    (cond
     ((fboundp 'agent-ide-sidebar--display-session)
      (agent-ide-sidebar--display-session session))
     ((fboundp 'agent-ide--display-buffer)
      (agent-ide--display-buffer buf))
     (t
      (pop-to-buffer buf)))))

;;;###autoload
(defun agent-ide-mode-line-jump ()
  "Jump to the highest-priority Agent IDE session.
Prioritizes sessions awaiting approval or questions, then errors, then
running sessions, cycling through matching sessions on repeated calls."
  (interactive)
  (let* ((summary (agent-ide-mode-line--summary))
         (state (plist-get summary :state))
         (items (plist-get summary :sessions))
         (current (agent-ide--current-session)))
    (unless items
      (user-error "No open Agent IDE sessions"))
    (let* ((matching (mapcar #'car
                             (seq-filter (lambda (item) (eq (cdr item) state))
                                         items)))
           (idx (and current (seq-position matching current)))
           (target (cond
                    ((and idx (> (length matching) 1))
                     (nth (mod (1+ idx) (length matching)) matching))
                    (matching (car matching))
                    (t (caar items)))))
      (agent-ide-mode-line--display-session target))))

(defun agent-ide-mode-line-click (event)
  "Handle left-click EVENT on the mode-line indicator."
  (interactive "e")
  (when-let* ((win (posn-window (event-start event))))
    (when (window-live-p win)
      (select-window win)))
  (agent-ide-mode-line-jump))

(defun agent-ide-mode-line-right-click (event)
  "Handle right-click EVENT on the mode-line indicator."
  (interactive "e")
  (when-let* ((win (posn-window (event-start event))))
    (when (window-live-p win)
      (select-window win)))
  (if (fboundp 'agent-ide-sidebar)
      (agent-ide-sidebar)
    (agent-ide-switch-buffer)))

(defvar agent-ide-mode-line--keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'agent-ide-mode-line-click)
    (define-key map [mode-line mouse-3] #'agent-ide-mode-line-right-click)
    map)
  "Keymap attached to the Agent IDE mode-line indicator.")

;;; Rendering & Cache

(defun agent-ide-mode-line--render (summary)
  "Render SUMMARY into a mode-line display string, or empty string."
  (let ((state (plist-get summary :state)))
    (if (and (null state) agent-ide-mode-line-hide-when-empty)
        ""
      (let* ((text (agent-ide-mode-line--pill-text summary))
             (tooltip (agent-ide-mode-line--tooltip summary))
             (props (list 'help-echo tooltip
                          'mouse-face 'mode-line-highlight
                          'local-map agent-ide-mode-line--keymap))
             (badge
              (if (agent-ide-mode-line--use-svg-p)
                  (let* ((colors (agent-ide-mode-line--state-colors state))
                         (svg (agent-ide-mode-line--svg-pill text state colors))
                         (img (create-image svg 'svg t :ascent 'center)))
                    (apply #'propertize (concat " " text " ")
                           'display img props))
                (let* ((glyph (if (memq state '(idle nil)) "○" "●"))
                       (escaped (string-replace "%" "%%" (format "%s %s" glyph text))))
                  (apply #'propertize escaped
                         'face (agent-ide-mode-line--flat-face state)
                         props)))))
        (concat " " badge " ")))))

(defun agent-ide-mode-line--format ()
  "Return the cached mode-line string for the current Agent IDE state."
  (let* ((summary (agent-ide-mode-line--summary))
         (svg-p (agent-ide-mode-line--use-svg-p))
         (colors (when svg-p
                   (agent-ide-mode-line--state-colors (plist-get summary :state))))
         (key (list (plist-get summary :state)
                    (plist-get summary :total)
                    (plist-get summary :ask)
                    (plist-get summary :running)
                    (plist-get summary :pending)
                    (plist-get summary :failed)
                    (plist-get summary :idle)
                    agent-ide-mode-line-style
                    agent-ide-mode-line-hide-when-empty
                    agent-ide-mode-line-pill-height
                    agent-ide-mode-line-prefix
                    agent-ide-mode-line-labels
                    svg-p
                    colors
                    ;; Include live session details so tooltip stays fresh.
                    (mapcar (lambda (item)
                              (let ((s (car item)))
                                (list (agent-ide--session-backend s)
                                      (agent-ide--session-title s)
                                      (agent-ide-session-directory s)
                                      (cdr item)
                                      (when (eq (cdr item) 'ask)
                                        (agent-ide-mode-line--pending-detail s))
                                      (when (eq (cdr item) 'running)
                                        (agent-ide-mode-line--active-tool s)))))
                            (plist-get summary :sessions)))))
    (unless (equal key agent-ide-mode-line--cache-key)
      (setq agent-ide-mode-line--cache-key key
            agent-ide-mode-line--cache-value
            (agent-ide-mode-line--render summary)))
    agent-ide-mode-line--cache-value))

;;; Lifecycle & Registration

(defun agent-ide-mode-line--invalidate ()
  "Clear the mode-line render cache."
  (setq agent-ide-mode-line--cache-key nil
        agent-ide-mode-line--cache-value nil))

(defun agent-ide-mode-line-refresh (&rest _)
  "Invalidate cache and redraw all mode lines."
  (agent-ide-mode-line--invalidate)
  (force-mode-line-update t))

(defun agent-ide-mode-line-on-sessions-changed ()
  "React to Agent IDE session state changes."
  (when agent-ide-mode-line-enable
    (agent-ide-mode-line-refresh)))

(defun agent-ide-mode-line--sync-global-mode-string ()
  "Install or remove the Agent IDE indicator in `global-mode-string'."
  (unless (listp global-mode-string)
    (setq global-mode-string (if global-mode-string (list global-mode-string) nil)))
  (if agent-ide-mode-line-enable
      (unless (member agent-ide-mode-line--global-entry global-mode-string)
        (setq global-mode-string
              (append global-mode-string (list agent-ide-mode-line--global-entry))))
    (setq global-mode-string
          (delete agent-ide-mode-line--global-entry global-mode-string)))
  (agent-ide-mode-line-refresh))

;;;###autoload
(defun agent-ide-mode-line-toggle ()
  "Toggle the Agent IDE global mode-line indicator."
  (interactive)
  (setq agent-ide-mode-line-enable (not agent-ide-mode-line-enable))
  (agent-ide-mode-line--sync-global-mode-string)
  (message "Agent IDE mode-line indicator %s"
           (if agent-ide-mode-line-enable "enabled" "disabled")))

(add-hook 'enable-theme-functions #'agent-ide-mode-line-refresh)
(agent-ide-mode-line--sync-global-mode-string)

(provide 'agent-ide-mode-line)

;;; agent-ide-mode-line.el ends here
