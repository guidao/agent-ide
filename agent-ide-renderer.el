;;; agent-ide-renderer.el --- Transcript buffer rendering -*- lexical-binding: t; -*-

;;; Commentary:

;; Low-level transcript rendering helpers for agent-ide.

;;; Code:

(require 'browse-url)
(require 'button)
(require 'cl-lib)
(require 'color)
(require 'image)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'thingatpt)
(require 'url-parse)
(require 'agent-ide-core)
(require 'agent-ide-config)
(require 'agent-ide-latex)
(require 'agent-ide-media)
(require 'agent-ide-stream)
(require 'agent-ide-table)

(defconst agent-ide-renderer--directory
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory containing Agent IDE renderer assets.")

(defface agent-ide-header-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face used for Agent IDE session headers."
  :group 'agent-ide)

(defface agent-ide-header-model-face
  '((t :inherit bold :foreground "#61AFEF"))
  "Face for model name in the header line."
  :group 'agent-ide)

(defface agent-ide-header-icon-face
  '((t :inherit agent-ide-header-model-face :weight bold))
  "Face for the text fallback of the animated Agent IDE header icon."
  :group 'agent-ide)

(defface agent-ide-header-dir-face
  '((t :inherit shadow))
  "Face for project directory in the header line."
  :group 'agent-ide)

(defface agent-ide-header-context-face
  '((t :inherit font-lock-doc-face))
  "Face for context usage in the header line."
  :group 'agent-ide)

(defface agent-ide-header-separator-face
  '((t :inherit shadow :slant normal :weight light))
  "Face for dot separators in the header line."
  :group 'agent-ide)

(defface agent-ide-prompt-placeholder-face
  '((t :inherit shadow :slant italic))
  "Face used for Agent IDE prompt placeholder text."
  :group 'agent-ide)

(defface agent-ide-user-prompt-face
  '((t :inherit default :extend t))
  "Face used for editable and submitted Agent IDE prompts."
  :group 'agent-ide)

(defface agent-ide-prompt-face
  '((t :inherit (agent-ide-prompt-placeholder-face agent-ide-user-prompt-face)))
  "Face used for Agent IDE prompt prefixes."
  :group 'agent-ide)

(defface agent-ide-input-box-face
  '((t :inherit default :extend t))
  "Face used for Agent IDE input area."
  :group 'agent-ide)

(defface agent-ide-muted-face
  '((t :inherit shadow))
  "Face used for muted Agent IDE text."
  :group 'agent-ide)

(defun agent-ide-renderer--muted-foreground ()
  "Return a dimmed foreground color for muted text."
  (let* ((fg (agent-ide-renderer--default-foreground-color))
         (bg (agent-ide-renderer--default-background-color)))
    (agent-ide-renderer--blend-colors fg bg
      (if (agent-ide-renderer--theme-dark-p) 0.45 0.38))))

(defun agent-ide-renderer--blend-colors (color1 color2 amount)
  "Blend COLOR1 toward COLOR2 by AMOUNT (0=color1, 1=color2)."
  (pcase-let ((`(,r1 ,g1 ,b1) (color-values color1))
              (`(,r2 ,g2 ,b2) (color-values color2)))
    (format "#%02x%02x%02x"
            (round (/ (+ (* (- 1 amount) r1) (* amount r2)) 257.0))
            (round (/ (+ (* (- 1 amount) g1) (* amount g2)) 257.0))
            (round (/ (+ (* (- 1 amount) b1) (* amount b2)) 257.0)))))

(defface agent-ide-tool-face
  '((t :inherit font-lock-doc-face))
  "Face used for tool-call headings."
  :group 'agent-ide)

(defface agent-ide-card-face
  '((t :extend t))
  "Subtle card surface face for execution timeline blocks."
  :group 'agent-ide)

(defface agent-ide-card-output-face
  '((t :inherit agent-ide-card-face :extend t))
  "Surface face for expanded tool output inside cards."
  :group 'agent-ide)

(defface agent-ide-approval-card-face
  '((t :extend t))
  "Warm tinted surface face for pending approval cards."
  :group 'agent-ide)

(defface agent-ide-activity-bar-face
  '((t :inherit default :extend t))
  "Default-background surface face for the live execution activity line."
  :group 'agent-ide)

(defface agent-ide-spacer-face
  '((t :height 0.55 :extend t))
  "Default-background spacer face separating overlays from the input box."
  :group 'agent-ide)

(defface agent-ide-card-title-face
  '((t :weight semi-bold))
  "Face for execution card headings."
  :group 'agent-ide)

(defface agent-ide-card-meta-face
  '((t :inherit shadow))
  "Face for muted metadata, tree guides, and durations inside execution cards."
  :group 'agent-ide)

(defface agent-ide-card-action-face
  '((t :inherit font-lock-keyword-face :weight normal))
  "Face for compact inline action chips ([expand], [open diff]) inside cards."
  :group 'agent-ide)

(defface agent-ide-card-bar-running-face
  '((t :inherit warning :weight bold))
  "Face for left accent bar and status indicator on running execution cards."
  :group 'agent-ide)

(defface agent-ide-card-bar-done-face
  '((t :inherit success :weight semi-bold))
  "Face for left accent bar and status indicator on completed execution cards."
  :group 'agent-ide)

(defface agent-ide-card-bar-error-face
  '((t :inherit error :weight bold))
  "Face for left accent bar and status indicator on failed execution cards."
  :group 'agent-ide)

(defface agent-ide-card-bar-muted-face
  '((t :inherit shadow))
  "Face for left accent bar and status indicator on neutral/thinking cards."
  :group 'agent-ide)

(defface agent-ide-card-stripe-running-face
  '((t :inherit warning :inverse-video t))
  "Background stripe face for seamless left bar on running cards."
  :group 'agent-ide)

(defface agent-ide-card-stripe-done-face
  '((t :inherit success :inverse-video t))
  "Background stripe face for seamless left bar on completed cards."
  :group 'agent-ide)

(defface agent-ide-card-stripe-error-face
  '((t :inherit error :inverse-video t))
  "Background stripe face for seamless left bar on failed cards."
  :group 'agent-ide)

(defface agent-ide-card-stripe-muted-face
  '((t :inherit shadow :inverse-video t))
  "Background stripe face for seamless left bar on neutral/thinking cards."
  :group 'agent-ide)

(defface agent-ide-diff-stat-added-face
  '((t :inherit success :weight semi-bold))
  "Face for added line counts (+N) in compact diff summaries."
  :group 'agent-ide)

(defface agent-ide-diff-stat-removed-face
  '((t :inherit error :weight semi-bold))
  "Face for removed line counts (-M) in compact diff summaries."
  :group 'agent-ide)

(defface agent-ide-plan-done-face
  '((t :inherit shadow))
  "Face for completed items in a Plan card."
  :group 'agent-ide)

(defface agent-ide-plan-active-face
  '((t :weight semi-bold))
  "Face for in-progress items in a Plan card."
  :group 'agent-ide)

(defface agent-ide-plan-pending-face
  '((t :inherit shadow))
  "Face for pending items in a Plan card."
  :group 'agent-ide)

(defface agent-ide-code-block-face
  '((t :extend t))
  "Subtle card surface face for fenced Markdown code blocks."
  :group 'agent-ide)

(defface agent-ide-code-header-face
  '((t :extend t))
  "Header bar face for fenced Markdown code blocks."
  :group 'agent-ide)

(defface agent-ide-code-lang-face
  '((t :height 0.88))
  "Face for language labels in Markdown code block headers."
  :group 'agent-ide)

(defface agent-ide-inline-code-face
  '((t :inherit font-lock-keyword-face))
  "Subtle pill face for Markdown inline code spans."
  :group 'agent-ide)

(defface agent-ide-heading-1-face
  '((t :inherit agent-ide-header-face))
  "Face for level-1 Markdown headings."
  :group 'agent-ide)

(defface agent-ide-heading-2-face
  '((t :inherit agent-ide-header-face))
  "Face for level-2 Markdown headings."
  :group 'agent-ide)

(defface agent-ide-heading-3-face
  '((t :inherit agent-ide-header-face))
  "Face for level-3 Markdown headings."
  :group 'agent-ide)

(defface agent-ide-blockquote-face
  '((t :inherit shadow :slant italic))
  "Face for Markdown blockquote lines."
  :group 'agent-ide)

(defface agent-ide-hrule-face
  '((t :inherit shadow :underline t :height 0.45 :extend t))
  "Face for Markdown horizontal rules."
  :group 'agent-ide)

(defface agent-ide-strikethrough-face
  '((t :inherit shadow :strike-through t))
  "Face for Markdown strikethrough spans."
  :group 'agent-ide)

(defface agent-ide-approval-header-face
  '((t :inherit font-lock-warning-face :weight bold))
  "Face used for inline approval request headers."
  :group 'agent-ide)

(defface agent-ide-approval-label-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face used for inline approval field labels."
  :group 'agent-ide)

(defface agent-ide-diff-header-face
  '((t :inherit font-lock-keyword-face))
  "Face used for diff header lines."
  :group 'agent-ide)

(defface agent-ide-diff-hunk-face
  '((t :inherit font-lock-function-name-face))
  "Face used for diff hunk header lines."
  :group 'agent-ide)

(defface agent-ide-diff-added-face
  '((t :inherit diff-added))
  "Face used for added diff lines."
  :group 'agent-ide)

(defface agent-ide-diff-removed-face
  '((t :inherit diff-removed))
  "Face used for removed diff lines."
  :group 'agent-ide)

(defface agent-ide-diff-context-face
  '((t))
  "Face used for context diff lines."
  :group 'agent-ide)

(defvar agent-ide-action-button-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map button-map)
    map)
  "Keymap for Agent IDE action buttons.")

(defvar agent-ide-fold-button-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map button-map)
    (define-key map (kbd "RET") #'agent-ide-renderer-toggle-fold-at-point)
    (define-key map (kbd "<return>") #'agent-ide-renderer-toggle-fold-at-point)
    map)
  "Keymap for foldable Agent IDE block headings.")

(defvar agent-ide-expand-button-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map button-map)
    (define-key map (kbd "RET") #'agent-ide-renderer-toggle-expand-at-point)
    (define-key map (kbd "<return>") #'agent-ide-renderer-toggle-expand-at-point)
    map)
  "Keymap for inline expand buttons.")

(defvar agent-ide-prompt-placeholder-text "Tell Agent what to do..."
  "Placeholder text shown in an empty idle Agent IDE prompt.")

(defvar agent-ide-running-placeholder-text "Working..."
  "Placeholder text shown while the agent is working.")

(defvar agent-ide-queue-placeholder-text "Queue a follow-up (C-c RET queue · C-c M-RET steer)..."
  "Placeholder text shown while busy when the live activity bar is enabled.")

(defvar agent-ide-placeholder-ellipsis-animation-interval 0.5
  "Seconds between animated trailing ellipsis frames in busy prompt help.
When nil or zero, busy prompt help displays its text unchanged.")

(defvar agent-ide-activity-bar-enable t
  "When non-nil, display a live execution activity bar above the prompt while busy.")

(defvar agent-ide-activity-bar-interval 0.15
  "Seconds between spinner frames in the live execution activity bar.
Set to nil or zero to keep the activity bar stationary.")

(defvar agent-ide-auto-collapse-tools t
  "When non-nil, auto-collapse completed tool runs once a reply starts or ends.")

(defvar agent-ide-auto-collapse-tools-min-count 1
  "Minimum number of tool calls in a contiguous run before auto-collapsing.")

(defvar agent-ide-renderer--activity-frame 0
  "Current spinner frame index for live execution activity bars.")

(defvar agent-ide-renderer--activity-timer nil
  "Shared timer advancing live execution activity bars for visible sessions.")

(defconst agent-ide-renderer--spinner-frames
  ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"]
  "Unicode braille spinner frames for the live activity bar.")

(defconst agent-ide-renderer--ascii-spinner-frames
  ["-" "\\" "|" "/"]
  "ASCII fallback spinner frames for terminals without braille glyphs.")

(defvar agent-ide-show-header-line nil
  "When non-nil, display the session info header line in session buffers.")

(defvar agent-ide-header-icon-animation-interval 0.18
  "Seconds between rotations of the Agent IDE icon in the session header.
When nil or zero, the icon is displayed without animation.")

(defvar agent-ide-renderer--header-icon-frame 0
  "Current rotation frame for the Emacs session header icon.")

(defvar agent-ide-renderer--header-icon-timer nil
  "Shared timer used to animate Agent IDE icons in session headers.")

(defvar agent-ide-renderer--header-icon-images nil
  "Cached image specifications for Agent IDE icon rotation frames.")

(defvar agent-ide-renderer--status-icon-cache (make-hash-table :test 'equal)
  "Cache of thin SVG status icon images keyed by (KIND COLOR).")


(defvar agent-ide-status-placeholder-text-alist
  '(("interrupting" . "Interrupting...")
    ("creating-session" . "Creating session...")
    ("forking" . "Forking session...")
    ("resuming" . "Restoring session...")
    ("disconnected" . "Disconnected — C-c C-z to resume")
    ("initializing" . "Initializing..."))
  "Alist mapping Agent IDE statuses to prompt placeholder text.")

(defconst agent-ide-renderer--input-background-mix-light 0.05
  "Amount to blend light-theme input background toward foreground.")

(defconst agent-ide-renderer--input-background-mix-dark 0.12
  "Amount to blend dark-theme input background toward foreground.")

(defmacro agent-ide-renderer--writable (&rest body)
  "Run BODY with read-only text temporarily writable."
  (declare (indent 0) (debug t))
  `(let ((inhibit-read-only t))
     ,@body))

(defun agent-ide-renderer--color-defined-p (color)
  "Return non-nil when COLOR is a defined color."
  (and (stringp color)
       (not (member color '("unspecified-fg" "unspecified-bg")))
       (ignore-errors
         (color-values color))))

(defun agent-ide-renderer--default-background-color ()
  "Return the current default background color, or a safe fallback."
  (let ((background (face-background 'default nil t)))
    (if (agent-ide-renderer--color-defined-p background)
        background
      "#000000")))

(defun agent-ide-renderer--default-foreground-color ()
  "Return the current default foreground color, or a safe fallback."
  (let ((foreground (face-foreground 'default nil t)))
    (if (agent-ide-renderer--color-defined-p foreground)
        foreground
      "#ffffff")))

(defun agent-ide-renderer--theme-dark-p ()
  "Return non-nil when the current default background is dark."
  (pcase-let ((`(,red ,green ,blue)
               (color-values
                (agent-ide-renderer--default-background-color))))
    (< (/ (+ red green blue) 3.0) (/ 65535.0 2))))

(defun agent-ide-renderer--blend-default-colors (amount)
  "Blend the default background toward the default foreground by AMOUNT."
  (let ((background (agent-ide-renderer--default-background-color))
        (foreground (agent-ide-renderer--default-foreground-color)))
    (pcase-let ((`(,fg-red ,fg-green ,fg-blue) (color-values foreground))
                (`(,bg-red ,bg-green ,bg-blue) (color-values background)))
      (format "#%02x%02x%02x"
              (round (/ (+ (* amount fg-red)
                           (* (- 1 amount) bg-red))
                        257.0))
              (round (/ (+ (* amount fg-green)
                           (* (- 1 amount) bg-green))
                        257.0))
              (round (/ (+ (* amount fg-blue)
                           (* (- 1 amount) bg-blue))
                        257.0))))))

(defun agent-ide-renderer--input-box-face-spec ()
  "Return a theme-aware face spec for `agent-ide-input-box-face'."
  `((t :inherit default
       :background ,(agent-ide-renderer--blend-default-colors
                     (if (agent-ide-renderer--theme-dark-p)
                         agent-ide-renderer--input-background-mix-dark
                       agent-ide-renderer--input-background-mix-light))
       :box nil
       :underline nil
       :overline nil
       :extend t)))

(defun agent-ide-renderer--face-fg-color (face fallback)
  "Return defined foreground color of FACE, or FALLBACK."
  (let ((fg (face-foreground face nil t)))
    (if (agent-ide-renderer--color-defined-p fg) fg fallback)))

(defun agent-ide-renderer-refresh-faces ()
  "Refresh concrete faces used by Agent IDE."
  (let* ((dark-p (agent-ide-renderer--theme-dark-p))
         (bg (agent-ide-renderer--default-background-color))
         (fg (agent-ide-renderer--default-foreground-color))
         (card-bg (agent-ide-renderer--blend-colors bg fg (if dark-p 0.055 0.032)))
         (code-header-bg (agent-ide-renderer--blend-colors bg fg (if dark-p 0.085 0.052)))
         (chip-bg (agent-ide-renderer--blend-colors bg fg (if dark-p 0.11 0.068)))
         (inline-code-bg (agent-ide-renderer--blend-colors bg fg (if dark-p 0.10 0.055)))
         (warn-fg (agent-ide-renderer--face-fg-color 'warning (if dark-p "#e5c07b" "#b45309")))
         (succ-fg (agent-ide-renderer--face-fg-color 'success (if dark-p "#98c379" "#15803d")))
         (err-fg (agent-ide-renderer--face-fg-color 'error (if dark-p "#e06c75" "#b91c1c")))
         (accent-fg (agent-ide-renderer--face-fg-color 'font-lock-keyword-face (if dark-p "#61afef" "#2563eb")))
         (meta-fg (agent-ide-renderer--blend-colors fg bg (if dark-p 0.44 0.40)))
         (approval-bg (agent-ide-renderer--blend-colors bg warn-fg (if dark-p 0.11 0.07)))
         (done-bar-fg (agent-ide-renderer--blend-colors succ-fg bg (if dark-p 0.14 0.12)))
         (muted-bar-fg (agent-ide-renderer--blend-colors fg bg (if dark-p 0.58 0.54)))
         (stripe-running (agent-ide-renderer--blend-colors warn-fg card-bg (if dark-p 0.22 0.25)))
         (stripe-done (agent-ide-renderer--blend-colors succ-fg card-bg (if dark-p 0.32 0.34)))
         (stripe-error (agent-ide-renderer--blend-colors err-fg card-bg (if dark-p 0.22 0.25)))
         (stripe-muted (agent-ide-renderer--blend-colors fg card-bg (if dark-p 0.72 0.68))))
    (clrhash agent-ide-renderer--status-icon-cache)
    (face-spec-set 'agent-ide-input-box-face
                   (agent-ide-renderer--input-box-face-spec))
    (face-spec-set 'agent-ide-user-prompt-face
                   '((t :inherit agent-ide-input-box-face :extend t)))
    (face-spec-set 'agent-ide-card-face
                   `((t :inherit nil :background ,card-bg :extend t)))
    (face-spec-set 'agent-ide-card-output-face
                   `((t :inherit nil :background ,card-bg :extend t)))
    (face-spec-set 'agent-ide-approval-card-face
                   `((t :inherit nil :background ,approval-bg :extend t)))
    (face-spec-set 'agent-ide-activity-bar-face
                   `((t :inherit nil :background ,bg :extend t)))
    (face-spec-set 'agent-ide-spacer-face
                   `((t :inherit nil :background ,bg :foreground ,bg :height 0.55 :extend t)))
    (face-spec-set 'agent-ide-card-title-face
                   `((t :inherit nil :foreground ,fg :background unspecified :weight normal)))
    (face-spec-set 'agent-ide-card-meta-face
                   `((t :inherit nil :foreground ,meta-fg :background unspecified)))
    (face-spec-set 'agent-ide-card-action-face
                   `((t :inherit nil :foreground ,accent-fg :background ,chip-bg :underline nil)))
    (face-spec-set 'agent-ide-card-bar-running-face
                   `((t :inherit nil :foreground ,warn-fg :background unspecified :weight unspecified)))
    (face-spec-set 'agent-ide-card-bar-done-face
                   `((t :inherit nil :foreground ,done-bar-fg :background unspecified :weight unspecified)))
    (face-spec-set 'agent-ide-card-bar-error-face
                   `((t :inherit nil :foreground ,err-fg :background unspecified :weight unspecified)))
    (face-spec-set 'agent-ide-card-bar-muted-face
                   `((t :inherit nil :foreground ,muted-bar-fg :background unspecified :weight unspecified)))
    (face-spec-set 'agent-ide-card-stripe-running-face
                   `((t :inherit nil :background ,stripe-running :inverse-video nil)))
    (face-spec-set 'agent-ide-card-stripe-done-face
                   `((t :inherit nil :background ,stripe-done :inverse-video nil)))
    (face-spec-set 'agent-ide-card-stripe-error-face
                   `((t :inherit nil :background ,stripe-error :inverse-video nil)))
    (face-spec-set 'agent-ide-card-stripe-muted-face
                   `((t :inherit nil :background ,stripe-muted :inverse-video nil)))
    (face-spec-set 'agent-ide-diff-stat-added-face
                   `((t :inherit nil :foreground ,succ-fg :background unspecified :weight semi-bold)))
    (face-spec-set 'agent-ide-diff-stat-removed-face
                   `((t :inherit nil :foreground ,err-fg :background unspecified :weight semi-bold)))
    (face-spec-set 'agent-ide-diff-context-face
                   `((t :inherit nil :foreground ,fg :background unspecified)))
    (face-spec-set 'agent-ide-plan-done-face
                   `((t :inherit nil :foreground ,meta-fg :background unspecified)))
    (face-spec-set 'agent-ide-plan-active-face
                   `((t :inherit nil :foreground ,fg :background unspecified :weight semi-bold)))
    (face-spec-set 'agent-ide-plan-pending-face
                   `((t :inherit nil :foreground ,meta-fg :background unspecified)))
    (face-spec-set 'agent-ide-code-block-face
                   `((t :inherit nil :background ,card-bg :extend t)))
    (face-spec-set 'agent-ide-code-header-face
                   `((t :inherit nil :background ,code-header-bg :extend t)))
    (face-spec-set 'agent-ide-code-lang-face
                   `((t :inherit nil :foreground ,meta-fg :background unspecified :height 0.88)))
    (face-spec-set 'agent-ide-inline-code-face
                   `((t :inherit nil :foreground ,accent-fg :background ,inline-code-bg)))
    (face-spec-set 'agent-ide-blockquote-face
                   `((t :inherit nil :foreground ,meta-fg :background unspecified :slant italic)))
    (face-spec-set 'agent-ide-hrule-face
                   `((t :inherit nil :foreground ,stripe-muted :background unspecified
                        :underline (:color ,stripe-muted) :height 0.45 :extend t)))
    (face-spec-set 'agent-ide-strikethrough-face
                   `((t :inherit nil :foreground ,meta-fg :background unspecified :strike-through t)))))

(agent-ide-renderer-refresh-faces)

(defun agent-ide-renderer-refresh-all-theme (&rest _)
  "Refresh all Agent IDE faces and session inputs after theme change."
  (agent-ide-renderer-refresh-faces)
  (dolist (session agent-ide--sessions)
    (agent-ide-renderer-refresh-session-input session)
    (agent-ide-renderer-refresh-activity-bar session t)
    (agent-ide-renderer--refresh-tool-groups session)))

(add-hook 'enable-theme-functions #'agent-ide-renderer-refresh-all-theme)

(defun agent-ide-renderer-refresh-session-input (session)
  "Refresh SESSION active input face and overlay."
  (when (agent-ide-renderer-input-active-p session)
    (with-current-buffer (agent-ide-session-buffer session)
      (agent-ide-renderer--writable
        (let ((display-start (agent-ide--session-metadata-get
                              session :input-display-start-marker))
              (input-start (agent-ide-session-input-start-marker session))
              (overlay (agent-ide-session-input-overlay session)))
          (agent-ide-renderer-refresh-faces)
          (when (and (markerp display-start)
                     (eq (marker-buffer display-start) (current-buffer)))
            (add-text-properties (marker-position display-start)
                                 (point-max)
                                 '(face agent-ide-user-prompt-face)))
          (when (and (overlayp overlay)
                     (markerp input-start)
                     (eq (marker-buffer input-start) (current-buffer)))
            (move-overlay overlay
                          (marker-position input-start)
                          (point-max)
                          (current-buffer))
            (overlay-put overlay 'face 'agent-ide-user-prompt-face)))))))

(defun agent-ide-renderer--freeze-region (start end)
  "Make region START to END read-only."
  (when (< start end)
    (remove-text-properties start end
                            '(read-only nil
                              rear-nonsticky nil
                              front-sticky nil))
    (add-text-properties
     start end
     '(read-only t
       rear-nonsticky (read-only)
       front-sticky (read-only)))))

(defun agent-ide-renderer--insert-read-only (text &rest properties)
  "Insert TEXT and make it read-only, applying PROPERTIES."
  (let ((start (point)))
    (insert text)
    (when properties
      (add-text-properties start (point) properties))
    (agent-ide-renderer--freeze-region start (point))))

(defun agent-ide-renderer--insert-input-padding (text)
  "Insert read-only input padding TEXT without sticky read-only boundaries."
  (let ((start (point)))
    (insert text)
    (add-text-properties start (point)
                         '(face agent-ide-user-prompt-face
                           read-only t))))

(defun agent-ide-renderer-style-input-region (session &optional start end)
  "Apply prompt face to SESSION editable input between START and END."
  (when (agent-ide-renderer-input-active-p session)
    (let* ((input-start (agent-ide-session-input-start-marker session))
           (input-end (agent-ide-session-input-end-marker session))
           (region-start (max (or start (marker-position input-start))
                              (marker-position input-start)))
           (region-end (min (or end (marker-position input-end))
                            (marker-position input-end))))
      (when (< region-start region-end)
        (add-text-properties region-start region-end
                             '(face agent-ide-user-prompt-face))))))

(defun agent-ide-renderer-make-input-editable (session &optional start end)
  "Remove read-only properties from SESSION editable input between START and END."
  (when (agent-ide-renderer-input-active-p session)
    (let* ((input-start (agent-ide-session-input-start-marker session))
           (input-end (agent-ide-session-input-end-marker session))
           (region-start (max (or start (marker-position input-start))
                              (marker-position input-start)))
           (region-end (min (or end (marker-position input-end))
                            (marker-position input-end))))
      (when (< region-start region-end)
        (remove-text-properties region-start region-end
                                '(read-only nil
                                  rear-nonsticky nil
                                  front-sticky nil))))))

(defun agent-ide-renderer--insert-position (session)
  "Return the transcript insertion position for SESSION."
  (let ((marker (or (agent-ide--session-metadata-get
                     session :active-input-boundary-marker)
                    (agent-ide--session-metadata-get
                     session :input-display-start-marker)
                    (agent-ide-session-input-prompt-start-marker session))))
    (if (and (markerp marker)
             (marker-buffer marker))
        (marker-position marker)
      (point-max))))

(defvar agent-ide-renderer--preserve-transcript-window-follow-anchor t
  "When non-nil, transcript window restoration may keep following the anchor.")

(defun agent-ide-renderer--input-end-position (session)
  "Return SESSION active editable input end position."
  (or (and (agent-ide-session-input-end-marker session)
           (marker-position (agent-ide-session-input-end-marker session)))
      (point-max)))

(defun agent-ide-renderer--input-point-marker (session)
  "Return a marker preserving point when it is inside SESSION's input."
  (let ((buffer (agent-ide-session-buffer session))
        (prompt-start (agent-ide-session-input-prompt-start-marker session))
        (input-end (agent-ide-renderer--input-end-position session)))
    (when (and (buffer-live-p buffer)
               (eq (current-buffer) buffer)
               (agent-ide-renderer-input-active-p session)
               (markerp prompt-start)
               (eq (marker-buffer prompt-start) buffer)
               input-end
               (or (and (>= (point) (marker-position prompt-start))
                        (<= (point) input-end))
                   (= (point) (point-max))))
      (copy-marker (min (point) input-end)))))

(defun agent-ide-renderer--restore-input-point-marker (marker)
  "Restore point to MARKER and clear it."
  (when (markerp marker)
    (when (marker-buffer marker)
      (goto-char marker))
    (set-marker marker nil)))

(defun agent-ide-renderer--sync-following-window-points (session)
  "Sync following windows to SESSION buffer point."
  (let ((buffer (agent-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((anchor (agent-ide-renderer--transcript-tail-point-position session)))
          (dolist (window (get-buffer-window-list buffer nil t))
            (when (and (window-live-p window)
                       (agent-ide-renderer--transcript-window-follows-anchor-p
                        window anchor))
              (set-window-point window (point)))))))))

(defun agent-ide-renderer--transcript-tail-point-position (session)
  "Return the point position to use when following the transcript tail."
  (if (agent-ide-renderer-input-active-p session)
      (agent-ide-renderer--input-end-position session)
    (point-max)))

(defun agent-ide-renderer--input-edit-point-position (session point-pos)
  "Return POINT-POS when it is an active input edit position.
When point is at the active input end, return nil so transcript tail following
can keep using the current tail position."
  (when (agent-ide-renderer-input-active-p session)
    (let ((input-start (agent-ide-session-input-start-marker session))
          (input-end (agent-ide-renderer--input-end-position session)))
      (when (and (markerp input-start)
                 (eq (marker-buffer input-start) (current-buffer))
                 (>= point-pos (marker-position input-start))
                 (< point-pos input-end))
        point-pos))))

(defun agent-ide-renderer--transcript-window-follows-anchor-p (window anchor-pos)
  "Return non-nil when WINDOW is already following transcript ANCHOR-POS."
  (let ((buffer-end (point-max))
        (window-point-pos (window-point window))
        (window-start-pos (window-start window)))
    (and (window-live-p window)
         (eq (window-buffer window) (current-buffer))
         (or (>= window-point-pos anchor-pos)
             ;; Computing a stale window end can lay out the whole viewport.
             ;; A cursor already at the tail needs no layout query at all.
             (let ((window-end-pos (window-end window t)))
               (or (>= window-end-pos anchor-pos)
                   (and (>= window-end-pos buffer-end)
                        (> window-point-pos window-start-pos))))))))

(defun agent-ide-renderer--capture-transcript-window-positions (session anchor-pos)
  "Capture current-buffer window positions relative to transcript ANCHOR-POS."
  (mapcar
   (lambda (window)
     (list :window window
           :follow-anchor
           (and agent-ide-renderer--preserve-transcript-window-follow-anchor
                (agent-ide-renderer--transcript-window-follows-anchor-p
                 window anchor-pos))
           :start-marker (copy-marker (window-start window))
           :point-marker (copy-marker (window-point window))))
   (get-buffer-window-list (agent-ide-session-buffer session) nil t)))

(defun agent-ide-renderer--restore-transcript-window-positions (session states)
  "Restore transcript window positions recorded in STATES."
  (let ((tail-pos (agent-ide-renderer--transcript-tail-point-position session)))
    (dolist (state states)
      (let ((window (plist-get state :window))
            (follow-anchor (plist-get state :follow-anchor))
            (start-marker (plist-get state :start-marker))
            (point-marker (plist-get state :point-marker)))
        (unwind-protect
            (when (and (window-live-p window)
                       (eq (window-buffer window) (agent-ide-session-buffer session))
                       (markerp point-marker)
                       (marker-buffer point-marker))
              (let ((point-pos (marker-position point-marker)))
                (if follow-anchor
                    (set-window-point
                     window
                     (or (agent-ide-renderer--input-edit-point-position
                          session point-pos)
                         tail-pos))
                  (when (and (markerp start-marker)
                             (marker-buffer start-marker))
                    (set-window-start window (marker-position start-marker) t))
                  (let ((input-end (and (agent-ide-renderer-input-active-p session)
                                        (agent-ide-renderer--input-end-position session))))
                    (set-window-point
                     window
                     (if (and input-end (> point-pos input-end))
                         input-end
                       point-pos))))))
          (when (markerp start-marker)
            (set-marker start-marker nil))
          (when (markerp point-marker)
            (set-marker point-marker nil)))))))

(defmacro agent-ide-renderer--maybe-save-transcript-position (session anchor &rest body)
  "Run BODY while preserving non-following transcript windows around ANCHOR."
  (declare (indent 2) (debug (form body)))
  `(let ((window-states
          (with-current-buffer (agent-ide-session-buffer ,session)
            (agent-ide-renderer--capture-transcript-window-positions
             ,session ,anchor))))
     (unwind-protect
         (progn ,@body)
       (with-current-buffer (agent-ide-session-buffer ,session)
         (agent-ide-renderer--restore-transcript-window-positions
          ,session window-states)))))

(defun agent-ide-renderer--with-insertion-point (session thunk)
  "Call THUNK at SESSION transcript insertion point.
Preserve the active input edit point and transcript window positions."
  (with-current-buffer (agent-ide-session-buffer session)
    (let* ((pos (agent-ide-renderer--insert-position session))
           (restore-point (agent-ide-renderer--input-point-marker session)))
      (agent-ide-renderer--maybe-save-transcript-position session pos
        (agent-ide-renderer--writable
          (goto-char pos)
          (funcall thunk))
        ;; The surrounding window restoration already moves following windows.
        (agent-ide-renderer--restore-input-point-marker restore-point)))))

(defun agent-ide-renderer-follow-input (session)
  "Move following windows for SESSION to the active input prompt."
  (when-let* ((buffer (agent-ide-session-buffer session))
              ((buffer-live-p buffer))
              (tail (with-current-buffer buffer
                      (agent-ide-renderer--transcript-tail-point-position session))))
    (with-current-buffer buffer
      (unless (agent-ide-renderer--input-edit-point-position session (point))
        (goto-char tail)))
    (dolist (window (get-buffer-window-list buffer nil t))
      (when (and (window-live-p window)
                 (not (with-current-buffer buffer
                        (agent-ide-renderer--input-edit-point-position
                         session (window-point window))))
                 (agent-ide-renderer--transcript-window-follows-anchor-p
                  window tail))
        (set-window-point window tail)))))

(defun agent-ide-renderer--status-kind (status)
  "Normalize tool STATUS string into a semantic card kind symbol."
  (pcase (downcase (or status ""))
    ((or "pending" "in_progress" "in-progress" "running" "working") 'running)
    ((or "completed" "done" "succeeded" "success" "ok") 'done)
    ((or "failed" "error") 'error)
    ((or "cancelled" "canceled" "disconnected") 'muted)
    (_ 'neutral)))

(defun agent-ide-renderer--terminal-status-p (status)
  "Return non-nil when STATUS represents a finished tool execution."
  (memq (agent-ide-renderer--status-kind status) '(done error muted)))

(defun agent-ide-renderer--format-duration (seconds)
  "Return compact human-readable duration string for SECONDS, or nil."
  (when (and (numberp seconds) (>= seconds 0.05))
    (cond
     ((< seconds 10.0) (format "%.1fs" seconds))
     ((< seconds 60.0) (format "%ds" (round seconds)))
     (t (let ((whole (round seconds)))
          (format "%dm%02ds" (/ whole 60) (mod whole 60)))))))

(defun agent-ide-renderer--card-bar-face (kind)
  "Return left-bar face symbol for card KIND."
  (pcase kind
    ('running 'agent-ide-card-bar-running-face)
    ('done 'agent-ide-card-bar-done-face)
    ('error 'agent-ide-card-bar-error-face)
    (_ 'agent-ide-card-bar-muted-face)))

(defun agent-ide-renderer--card-stripe-face (kind)
  "Return background stripe face symbol for seamless left bar of KIND."
  (pcase kind
    ('running 'agent-ide-card-stripe-running-face)
    ('done 'agent-ide-card-stripe-done-face)
    ('error 'agent-ide-card-stripe-error-face)
    (_ 'agent-ide-card-stripe-muted-face)))

(defun agent-ide-renderer--card-bar (kind &optional surface-face)
  "Return propertized `line-prefix' left accent bar for KIND.
On graphic displays, uses a delicate 2px background-colored space so the
vertical rail connects continuously across lines regardless of font metrics."
  (let ((bg-face (or surface-face 'agent-ide-card-face)))
    (if (display-graphic-p)
        (concat (propertize " " 'display '(space :width (2))
                            'face (agent-ide-renderer--card-stripe-face kind))
                (propertize " " 'display '(space :width (8))
                            'face bg-face))
      (concat (propertize "|"
                          'face (list (agent-ide-renderer--card-bar-face kind) bg-face))
              (propertize " " 'face bg-face)))))

(defun agent-ide-renderer--card-wrap-prefix (kind &optional surface-face)
  "Return propertized `wrap-prefix' left accent bar for KIND."
  (let ((bg-face (or surface-face 'agent-ide-card-face)))
    (if (display-graphic-p)
        (concat (propertize " " 'display '(space :width (2))
                            'face (agent-ide-renderer--card-stripe-face kind))
                (propertize " " 'display '(space :width (20))
                            'face bg-face))
      (concat (propertize "|"
                          'face (list (agent-ide-renderer--card-bar-face kind) bg-face))
              (propertize "   " 'face bg-face)))))

(defun agent-ide-renderer--color-hex (color fallback)
  "Convert Emacs COLOR to `#rrggbb' hex string, or FALLBACK."
  (if (agent-ide-renderer--color-defined-p color)
      (pcase-let ((`(,r ,g ,b) (color-values color)))
        (format "#%02x%02x%02x" (ash r -8) (ash g -8) (ash b -8)))
    fallback))

(defun agent-ide-renderer--status-svg (kind color)
  "Return cached delicate SVG image for status icon KIND in hex COLOR."
  (let ((key (cons kind color)))
    (or (gethash key agent-ide-renderer--status-icon-cache)
        (let* ((body
                (pcase kind
                  ('done
                   (format "<path d=\"M2.2 5.9 L4.5 8.2 L8.9 3.1\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.25\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"
                           color))
                  ('error
                   (format "<path d=\"M3.0 3.0 L8.0 8.0 M8.0 3.0 L3.0 8.0\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.25\" stroke-linecap=\"round\"/>"
                           color))
                  ('running
                   (format "<circle cx=\"5.5\" cy=\"5.5\" r=\"3.2\" fill=\"%s\" fill-opacity=\"0.18\"/><circle cx=\"5.5\" cy=\"5.5\" r=\"1.6\" fill=\"%s\"/>"
                           color color))
                  ('muted
                   (format "<circle cx=\"5.5\" cy=\"5.5\" r=\"2.1\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.1\"/>"
                           color))
                  ('chevron-right
                   (format "<path d=\"M3.8 2.6 L7.2 5.5 L3.8 8.4\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.2\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"
                           color))
                  ('chevron-down
                   (format "<path d=\"M2.6 3.9 L5.5 7.3 L8.4 3.9\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.2\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"
                           color))
                  (_
                   (format "<circle cx=\"5.5\" cy=\"5.5\" r=\"1.5\" fill=\"%s\"/>"
                           color))))
               (svg (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"11\" height=\"11\" viewBox=\"0 0 11 11\">%s</svg>"
                            body))
               (img (create-image svg 'svg t :ascent 'center)))
          (puthash key img agent-ide-renderer--status-icon-cache)
          img))))

(defun agent-ide-renderer--status-icon-spec (kind)
  "Return (SVG-KIND FALLBACK-CHAR FACE) for card status KIND."
  (pcase kind
    ('running (list 'running "●" 'agent-ide-card-bar-running-face))
    ('done (list 'done "✓" 'agent-ide-card-bar-done-face))
    ('error (list 'error "✗" 'agent-ide-card-bar-error-face))
    ('muted (list 'muted "⊘" 'agent-ide-card-bar-muted-face))
    (_ (list 'neutral "◆" 'agent-ide-card-bar-muted-face))))

(defun agent-ide-renderer--apply-button-heading
    (button svg-kind icon-face rest-string fallback-display)
  "Apply heading display to BUTTON using a top-level SVG icon on GUI Emacs.
Emacs does not render nested image `display' properties inside a string
`display', so on GUI Emacs we put the SVG image directly on the leading
`*' character and REST-STRING on the remainder of the button."
  (when (and button (button-start button) (button-end button))
    (let ((bstart (button-start button))
          (bend (button-end button)))
      (if (and (display-graphic-p)
               (image-type-available-p 'svg)
               (> (- bend bstart) 1))
          (let ((color (agent-ide-renderer--color-hex
                        (face-foreground icon-face nil t) "#888888")))
            (remove-text-properties bstart bend '(display nil))
            (put-text-property bstart (1+ bstart) 'display
                               (agent-ide-renderer--status-svg svg-kind color))
            (put-text-property bstart (1+ bstart) 'face
                               (list icon-face 'agent-ide-card-face))
            (put-text-property (1+ bstart) bend 'display rest-string))
        (button-put button 'display fallback-display)))))

(defun agent-ide-renderer--tool-heading-rest (title status &optional duration collapsed)
  "Return styled heading text (without leading icon) for a tool card."
  (let* ((kind (agent-ide-renderer--status-kind status))
         (display-title (or title "Tool call"))
         (display-title (if (and (eq kind 'running)
                                 (string= display-title "Ran command"))
                            "Running command"
                          display-title))
         (dur-str (agent-ide-renderer--format-duration duration))
         (suffix (cond
                  ((eq kind 'running)
                   (propertize "  running…" 'face 'agent-ide-card-bar-running-face))
                  (dur-str
                   (propertize (format "  %s" dur-str) 'face 'agent-ide-card-meta-face))
                  (t "")))
         (chevron (if collapsed
                      (propertize " ▸" 'face 'agent-ide-card-meta-face)
                    ""))
         (str (concat " "
                      (propertize display-title 'face 'agent-ide-card-title-face)
                      suffix chevron)))
    (add-face-text-property 0 (length str) 'agent-ide-card-face 'append str)
    str))

(defun agent-ide-renderer--apply-tool-heading (button title status &optional duration collapsed)
  "Apply compact card heading display to tool BUTTON."
  (pcase-let* ((kind (agent-ide-renderer--status-kind status))
               (`(,svg-kind ,_fallback ,icon-face)
                (agent-ide-renderer--status-icon-spec kind))
               (rest (agent-ide-renderer--tool-heading-rest
                      title status duration collapsed))
               (full (agent-ide-renderer--tool-heading-display
                      title status duration collapsed)))
    (agent-ide-renderer--apply-button-heading
     button svg-kind icon-face rest full)))

(defun agent-ide-renderer--thinking-heading-rest (streaming-p &optional duration line-count)
  "Return styled Thinking heading text (without leading icon)."
  (let ((str
         (if streaming-p
             (concat " " (propertize "Thinking…" 'face 'agent-ide-card-meta-face))
           (let* ((dur-str (agent-ide-renderer--format-duration duration))
                  (lines-str (when (and (integerp line-count) (> line-count 0))
                               (format "%d %s" line-count (if (= line-count 1) "line" "lines"))))
                  (parts (delq nil (list dur-str lines-str)))
                  (meta (when parts
                          (propertize (concat " · " (string-join parts " · "))
                                      'face 'agent-ide-card-meta-face))))
             (concat " "
                     (propertize "Thinking" 'face 'agent-ide-card-meta-face)
                     (or meta ""))))))
    (add-face-text-property 0 (length str) 'agent-ide-card-face 'append str)
    str))

(defun agent-ide-renderer--apply-thinking-heading
    (button streaming-p collapsed &optional duration line-count)
  "Apply compact card heading display to Thinking BUTTON."
  (let ((svg-kind (cond (streaming-p 'running)
                        (collapsed 'chevron-right)
                        (t 'chevron-down)))
        (icon-face (if streaming-p
                       'agent-ide-card-bar-running-face
                     'agent-ide-card-bar-muted-face))
        (rest (agent-ide-renderer--thinking-heading-rest
               streaming-p duration line-count))
        (full (agent-ide-renderer--thinking-heading-display
               streaming-p collapsed duration line-count)))
    (agent-ide-renderer--apply-button-heading
     button svg-kind icon-face rest full)))

(defun agent-ide-renderer--status-icon (kind fallback face)
  "Return propertized status icon string for KIND with FALLBACK text and FACE.
Uses a crisp 12x12 hairline SVG on graphic displays, falling back to
FALLBACK text on terminals or batch Emacs."
  (if (and (display-graphic-p) (image-type-available-p 'svg))
      (let ((color (agent-ide-renderer--color-hex
                    (face-foreground face nil t) "#888888")))
        (propertize fallback
                    'face face
                    'display (agent-ide-renderer--status-svg kind color)))
    (propertize fallback 'face face)))

(defun agent-ide-renderer-refresh-cards ()
  "Reapply seamless card left-bar prefixes and headings in live session buffers."
  (interactive)
  (dolist (session agent-ide--sessions)
    (when (agent-ide--session-live-p session)
      (with-current-buffer (agent-ide-session-buffer session)
        (agent-ide-renderer--writable
          (let ((pos (point-min))
                (limit (point-max)))
            (while (< pos limit)
              (let ((next (or (next-single-property-change pos 'agent-ide-card nil limit)
                              limit)))
                (when (get-text-property pos 'agent-ide-card)
                  (let ((p pos))
                    (while (< p next)
                      (let* ((seg-end (min next
                                           (or (next-single-property-change p 'agent-ide-card-kind nil next) next)
                                           (or (next-single-property-change p 'face nil next) next)))
                             (kind (or (get-text-property p 'agent-ide-card-kind) 'neutral))
                             (faces (get-text-property p 'face))
                             (surface
                              (if (or (eq faces 'agent-ide-approval-card-face)
                                      (and (listp faces) (memq 'agent-ide-approval-card-face faces)))
                                  'agent-ide-approval-card-face
                                'agent-ide-card-face)))
                        (put-text-property p seg-end 'line-prefix
                                           (agent-ide-renderer--card-bar kind surface))
                        (put-text-property p seg-end 'wrap-prefix
                                           (agent-ide-renderer--card-wrap-prefix kind surface))
                        (setq p seg-end)))))
                (setq pos next))))
          (let ((pos (point-min))
                (limit (point-max)))
            (while (< pos limit)
              (when-let* ((button (button-at pos)))
                (let* ((overlay (get-text-property pos 'agent-ide-fold-overlay))
                       (collapsed (and (overlayp overlay) (overlay-get overlay 'invisible))))
                  (cond
                   ((button-get button 'agent-ide-tool-card)
                    (let ((meta (button-get button 'agent-ide-tool-meta)))
                      (agent-ide-renderer--apply-tool-heading
                       button
                       (plist-get meta :title)
                       (plist-get meta :status)
                       (plist-get meta :duration)
                       collapsed)
                      (when (and (overlayp overlay) (overlay-buffer overlay))
                        (agent-ide-renderer--style-card-body
                         (overlay-start overlay) (overlay-end overlay)))))
                   ((button-get button 'agent-ide-thinking-block)
                    (let ((meta (button-get button 'agent-ide-thinking-meta)))
                      (agent-ide-renderer--apply-thinking-heading
                       button
                       (plist-get meta :streaming)
                       collapsed
                       (plist-get meta :duration)
                       (plist-get meta :line-count)))))))
              (setq pos (or (next-single-property-change pos 'button nil limit)
                            limit))))
          (let ((pos (point-min))
                (limit (point-max))
                (header-prefix (agent-ide-renderer--code-bar 'agent-ide-code-header-face))
                (body-prefix (agent-ide-renderer--code-bar 'agent-ide-code-block-face))
                (bq-prefix (agent-ide-renderer--blockquote-prefix)))
            (while (< pos limit)
              (let ((next (or (next-single-property-change pos 'agent-ide-code-block nil limit)
                              limit)))
                (when (get-text-property pos 'agent-ide-code-block)
                  (let ((p pos))
                    (while (< p next)
                      (let* ((seg-end (min next
                                           (or (next-single-property-change p 'agent-ide-code-header nil next)
                                               next)))
                             (prefix (if (get-text-property p 'agent-ide-code-header)
                                         header-prefix
                                       body-prefix)))
                        (put-text-property p seg-end 'line-prefix prefix)
                        (put-text-property p seg-end 'wrap-prefix prefix)
                        (setq p seg-end)))))
                (setq pos next)))
            (setq pos (point-min))
            (while (< pos limit)
              (let ((next (or (next-single-property-change pos 'agent-ide-blockquote nil limit)
                              limit)))
                (when (get-text-property pos 'agent-ide-blockquote)
                  (put-text-property pos next 'line-prefix bq-prefix)
                  (put-text-property pos next 'wrap-prefix bq-prefix))
                (setq pos next)))))))))

(defun agent-ide-renderer--apply-card-style (start end kind &optional surface-face)
  "Apply compact card styling for KIND across START..END."
  (when (< start end)
    (let ((bg-face (or surface-face 'agent-ide-card-face)))
      (add-face-text-property start end bg-face 'append)
      (add-text-properties
       start end
       (list 'line-prefix (agent-ide-renderer--card-bar kind bg-face)
             'wrap-prefix (agent-ide-renderer--card-wrap-prefix kind bg-face)
             'agent-ide-card t
             'agent-ide-card-kind kind)))))

(defun agent-ide-renderer--preceded-by-card-p ()
  "Return non-nil when point immediately follows another execution card."
  (let ((pos (1- (point))))
    (while (and (>= pos (point-min))
                (eq (char-after pos) ?\n))
      (setq pos (1- pos)))
    (and (>= pos (point-min))
         (get-text-property pos 'agent-ide-card)
         ;; Only stack tightly if there is at most one trailing newline.
         (<= (- (point) pos) 2))))

(defun agent-ide-renderer--tool-heading-display (title status &optional duration collapsed)
  "Return compact card heading display string for TITLE and STATUS.
Optional DURATION and COLLAPSED format elapsed time and fold state."
  (let* ((kind (agent-ide-renderer--status-kind status))
         (display-title (or title "Tool call"))
         (display-title (if (and (eq kind 'running)
                                 (string= display-title "Ran command"))
                            "Running command"
                          display-title))
         (icon (pcase kind
                 ('running (agent-ide-renderer--status-icon
                            'running "●" 'agent-ide-card-bar-running-face))
                 ('done (agent-ide-renderer--status-icon
                         'done "✓" 'agent-ide-card-bar-done-face))
                 ('error (agent-ide-renderer--status-icon
                          'error "✗" 'agent-ide-card-bar-error-face))
                 ('muted (agent-ide-renderer--status-icon
                          'muted "⊘" 'agent-ide-card-bar-muted-face))
                 (_ (agent-ide-renderer--status-icon
                     'neutral "◆" 'agent-ide-card-bar-muted-face))))
         (dur-str (agent-ide-renderer--format-duration duration))
         (suffix (cond
                  ((eq kind 'running)
                   (propertize "  running…" 'face 'agent-ide-card-bar-running-face))
                  (dur-str
                   (propertize (format "  %s" dur-str) 'face 'agent-ide-card-meta-face))
                  (t "")))
         (chevron (if collapsed
                      (concat " " (agent-ide-renderer--status-icon
                                   'chevron-right "▸" 'agent-ide-card-meta-face))
                    ""))
         (str (concat icon " "
                      (propertize display-title 'face 'agent-ide-card-title-face)
                      suffix chevron)))
    (add-face-text-property 0 (length str) 'agent-ide-card-face 'append str)
    str))

(defun agent-ide-renderer--thinking-heading-display (streaming-p collapsed &optional duration line-count)
  "Return compact card heading display string for a Thinking block."
  (let ((str
         (if streaming-p
             (concat (agent-ide-renderer--status-icon
                      'running "●" 'agent-ide-card-bar-running-face)
                     " "
                     (propertize "Thinking…" 'face 'agent-ide-card-meta-face))
           (let* ((arrow (agent-ide-renderer--status-icon
                          (if collapsed 'chevron-right 'chevron-down)
                          (if collapsed "▸" "▾")
                          'agent-ide-card-bar-muted-face))
                  (dur-str (agent-ide-renderer--format-duration duration))
                  (lines-str (when (and (integerp line-count) (> line-count 0))
                               (format "%d %s" line-count (if (= line-count 1) "line" "lines"))))
                  (parts (delq nil (list dur-str lines-str)))
                  (meta (when parts
                          (propertize (concat " · " (string-join parts " · "))
                                      'face 'agent-ide-card-meta-face))))
             (concat arrow " "
                     (propertize "Thinking" 'face 'agent-ide-card-meta-face)
                     (or meta ""))))))
    (add-face-text-property 0 (length str) 'agent-ide-card-face 'append str)
    str))

(defun agent-ide-renderer-toggle-fold-at-point (&optional button)
  "Toggle the foldable block at point or BUTTON."
  (interactive)
  (let* ((pos (if button (button-start button) (point)))
         (overlay (get-text-property pos 'agent-ide-fold-overlay)))
    (unless (overlayp overlay)
      (user-error "No foldable block here"))
    (let* ((hidden (overlay-get overlay 'invisible))
           (now-collapsed (not hidden)))
      (overlay-put overlay 'invisible now-collapsed)
      (when-let* ((button (get-text-property pos 'agent-ide-fold-button))
                  (label (button-get button 'agent-ide-label)))
        (let ((inhibit-read-only t))
          (cond
           ((button-get button 'agent-ide-thinking-block)
            (let ((meta (button-get button 'agent-ide-thinking-meta)))
              (agent-ide-renderer--apply-thinking-heading
               button
               (plist-get meta :streaming)
               now-collapsed
               (plist-get meta :duration)
               (plist-get meta :line-count))))
           ((button-get button 'agent-ide-tool-card)
            (let ((meta (button-get button 'agent-ide-tool-meta)))
              (agent-ide-renderer--apply-tool-heading
               button
               (plist-get meta :title)
               (plist-get meta :status)
               (plist-get meta :duration)
               now-collapsed)))
           (t
            (button-put button 'display
                        (if (button-get button 'agent-ide-codex-style)
                            label
                          (format "%s %s"
                                  (if now-collapsed "▸" "▾")
                                  label))))))))))

(defun agent-ide-renderer-toggle-expand-at-point (&optional button)
  "Toggle inline expandable output at point or BUTTON."
  (interactive)
  (let* ((button (or button (button-at (point))))
         (start-marker (and button (button-get button 'agent-ide-expanded-start)))
         (end-marker (and button (button-get button 'agent-ide-expanded-end)))
         (expanded (and (markerp start-marker)
                        (markerp end-marker)
                        (marker-buffer start-marker)
                        (marker-buffer end-marker)))
         (output (and button (button-get button 'agent-ide-expanded-output)))
         (mode (and button (button-get button 'agent-ide-expanded-mode))))
    (unless button
      (user-error "No expand button here"))
    (let ((inhibit-read-only t))
      (if expanded
          (let ((start (marker-position start-marker))
                (end (marker-position end-marker)))
            (goto-char start)
            (delete-region start end)
            (set-marker start-marker nil)
            (set-marker end-marker nil)
            (button-put button 'display
                        (or (button-get button 'agent-ide-expand-label)
                            "[expand]")))
        (unless (and (stringp output)
                     (not (string-empty-p (string-trim output))))
          (user-error "No output to expand"))
        (let ((card-kind (get-text-property (button-start button) 'agent-ide-card-kind))
              (in-card (get-text-property (button-start button) 'agent-ide-card)))
          (save-excursion
            (goto-char (button-end button))
            (end-of-line)
            (let ((start (point)))
              (insert "\n")
              (let ((content-start (point)))
                (agent-ide-renderer--insert-expanded-output output mode)
                (when (and (> (point) content-start)
                           (eq (char-before) ?\n))
                  (delete-char -1))
                (when in-card
                  (agent-ide-renderer--apply-card-style
                   start content-start (or card-kind 'neutral)
                   'agent-ide-card-face)
                  (agent-ide-renderer--apply-card-style
                   content-start (point) (or card-kind 'neutral)
                   'agent-ide-card-output-face)))
              (agent-ide-renderer--freeze-region start (point))
              (button-put button 'agent-ide-expanded-start
                          (copy-marker start nil))
              (button-put button 'agent-ide-expanded-end
                          (copy-marker (point) nil))
              (button-put button 'display "[collapse]"))))))))

(defun agent-ide-renderer--expanded-output-ranges-in-region (start end)
  "Return expanded output ranges referenced by buttons in START..END."
  (let ((pos start)
        ranges)
    (while (< pos end)
      (when-let* ((button (button-at pos))
                  (start-marker (button-get button 'agent-ide-expanded-start))
                  (end-marker (button-get button 'agent-ide-expanded-end))
                  ((markerp start-marker))
                  ((markerp end-marker))
                  ((marker-buffer start-marker))
                  ((marker-buffer end-marker)))
        (push (cons (marker-position start-marker)
                    (marker-position end-marker))
              ranges)
        (button-put button 'agent-ide-expanded-start nil)
        (button-put button 'agent-ide-expanded-end nil)
        (set-marker start-marker nil)
        (set-marker end-marker nil))
      (setq pos (or (next-single-property-change pos 'button nil end)
                    end))
      (when (< pos end)
        (setq pos (1+ pos))))
    ranges))

(defun agent-ide-renderer--delete-expanded-output-in-region (start end)
  "Delete expanded output referenced by inline buttons in START..END."
  (dolist (range (sort (agent-ide-renderer--expanded-output-ranges-in-region
                        start end)
                       (lambda (a b) (> (car a) (car b)))))
    (delete-region (car range) (cdr range))))

(defun agent-ide-renderer--delete-fold-overlays (start end)
  "Release fold overlays owned by headings in START..END before replacement."
  (let ((pos start))
    (while (< pos end)
      (when-let* ((overlay (get-text-property pos 'agent-ide-fold-overlay)))
        (delete-overlay overlay))
      (setq pos (next-single-property-change pos 'agent-ide-fold-overlay nil end)))))

;;; Collapsible tool groups

(defvar agent-ide-tool-group-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'agent-ide-renderer--mouse-toggle-tool-group)
    (define-key map [mouse-2] #'agent-ide-renderer--mouse-toggle-tool-group)
    (define-key map (kbd "RET") #'agent-ide-toggle-tool-group)
    (define-key map (kbd "<return>") #'agent-ide-toggle-tool-group)
    (define-key map (kbd "TAB") #'agent-ide-toggle-tool-group)
    map)
  "Keymap for collapsible tool group headers and collapsed bodies.")

;; Keep existing keymap updated on hot-reload.
(define-key agent-ide-tool-group-map [mouse-1] #'agent-ide-renderer--mouse-toggle-tool-group)
(define-key agent-ide-tool-group-map [mouse-2] #'agent-ide-renderer--mouse-toggle-tool-group)
(define-key agent-ide-tool-group-map (kbd "RET") #'agent-ide-toggle-tool-group)
(define-key agent-ide-tool-group-map (kbd "<return>") #'agent-ide-toggle-tool-group)
(define-key agent-ide-tool-group-map (kbd "TAB") #'agent-ide-toggle-tool-group)

(defun agent-ide-renderer--tool-group-diff-count (record)
  "Return number of file changes represented by tool RECORD."
  (let ((title (or (plist-get record :title) ""))
        (body (or (plist-get record :body) "")))
    (cond
     ((string-match "\\`Prepared \\([0-9]+\\) file " title)
      (string-to-number (match-string 1 title)))
     ((string-match-p "\\[open diff\\]" body) 1)
     (t 0))))

(defun agent-ide-renderer--tool-group-summary-parts (session keys)
  "Compute summary plist for tool KEYS in SESSION."
  (let ((steps 0)
        (files 0)
        (failed 0)
        (first-title nil)
        (earliest nil)
        (latest nil))
    (dolist (key keys)
      (when-let* ((rec (agent-ide-renderer--tool-record session key)))
        (setq steps (1+ steps))
        (unless first-title
          (setq first-title (plist-get rec :title)))
        (setq files (+ files (agent-ide-renderer--tool-group-diff-count rec)))
        (when (eq (agent-ide-renderer--status-kind (plist-get rec :status)) 'error)
          (setq failed (1+ failed)))
        (when-let* ((s (plist-get rec :started-at)) ((numberp s)))
          (setq earliest (if earliest (min earliest s) s)))
        (when-let* ((f (plist-get rec :finished-at)) ((numberp f)))
          (setq latest (if latest (max latest f) f)))))
    (list :steps steps
          :files files
          :failed failed
          :first-title first-title
          :duration (when (and earliest latest (> latest earliest))
                      (- latest earliest)))))

(defun agent-ide-renderer--tool-group-header-string (session group collapsed)
  "Build clickable `before-string' header for tool GROUP in SESSION."
  (let* ((keys (plist-get group :keys))
         (info (agent-ide-renderer--tool-group-summary-parts session keys))
         (steps (plist-get info :steps))
         (files (plist-get info :files))
         (failed (plist-get info :failed))
         (first-title (plist-get info :first-title))
         (duration (plist-get info :duration))
         (chevron (agent-ide-renderer--status-icon
                   (if collapsed 'chevron-right 'chevron-down)
                   (if collapsed "▸" "▾")
                   'agent-ide-card-bar-muted-face))
         (step-label (if (= steps 1) "1 step" (format "%d steps" steps)))
         (parts
          (delq nil
                (list
                 (propertize step-label 'face 'agent-ide-card-meta-face)
                 (when (and (= steps 1) (stringp first-title)
                            (not (string-empty-p first-title))
                            (zerop files))
                   (propertize (truncate-string-to-width first-title 48 nil nil "…")
                               'face 'agent-ide-card-meta-face))
                 (when (> files 0)
                   (propertize (format "%d file %s" files (if (= files 1) "change" "changes"))
                               'face 'agent-ide-card-meta-face))
                 (when (> failed 0)
                   (propertize (format "%d failed" failed)
                               'face 'agent-ide-card-bar-error-face))
                 (when-let* ((dur-str (and duration
                                           (agent-ide-renderer--format-duration duration))))
                   (propertize dur-str 'face 'agent-ide-card-meta-face)))))
         (sep (propertize " · " 'face 'agent-ide-card-meta-face))
         (toggle-hint (unless collapsed
                        (propertize "  [hide]" 'face 'agent-ide-card-meta-face)))
         (line (concat chevron " " (string-join parts sep) (or toggle-hint "") "\n"))
         (body-ov (plist-get group :body-overlay))
         (map (make-sparse-keymap))
         (handler (lambda (&optional _event)
                    (interactive)
                    (agent-ide-renderer--set-tool-group-collapsed
                     session group (not (plist-get group :collapsed))))))
    (define-key map [mouse-1] handler)
    (define-key map [mouse-2] handler)
    (define-key map (kbd "RET") handler)
    (define-key map (kbd "<return>") handler)
    (define-key map (kbd "TAB") handler)
    (add-text-properties
     0 (1- (length line))
     (list 'keymap map
           'mouse-face 'highlight
           'pointer 'hand
           'follow-link t
           'agent-ide-tool-group-body-overlay body-ov
           'help-echo (if collapsed
                          "Click or press RET to expand tool steps"
                        "Click to collapse tool steps"))
     line)
    line))

(defun agent-ide-renderer--set-tool-group-collapsed (session group collapsed)
  "Set tool GROUP in SESSION to COLLAPSED (t or nil)."
  (let ((header-ov (plist-get group :header-overlay))
        (body-ov (plist-get group :body-overlay)))
    (when (and (overlayp header-ov) (overlay-buffer header-ov)
               (overlayp body-ov) (overlay-buffer body-ov))
      (plist-put group :collapsed collapsed)
      (overlay-put body-ov 'invisible (and collapsed t))
      ;; Only attach group keymap to body while collapsed so inner buttons
      ;; ([expand], [open diff], [copy], fold) remain unshadowed when expanded.
      (overlay-put body-ov 'keymap (when collapsed agent-ide-tool-group-map))
      (overlay-put header-ov 'before-string
                   (agent-ide-renderer--tool-group-header-string
                    session group collapsed)))))

(defun agent-ide-renderer--refresh-tool-groups (session)
  "Refresh all tool group header overlays in SESSION after theme changes."
  (when (and (agent-ide-session-p session)
             (buffer-live-p (agent-ide-session-buffer session)))
    (with-current-buffer (agent-ide-session-buffer session)
      (let (alive)
        (dolist (group (agent-ide--session-metadata-get session :tool-groups))
          (let ((header-ov (plist-get group :header-overlay))
                (body-ov (plist-get group :body-overlay)))
            (when (and (overlayp header-ov) (overlay-buffer header-ov)
                       (overlayp body-ov) (overlay-buffer body-ov))
              (overlay-put header-ov 'before-string
                           (agent-ide-renderer--tool-group-header-string
                            session group (plist-get group :collapsed)))
              (push group alive))))
        (agent-ide--session-metadata-put session :tool-groups (nreverse alive))))))

(defun agent-ide-renderer--record-tool-group-span (session start end &optional tool-key)
  "Extend SESSION's active contiguous tool group to cover START..END.
When TOOL-KEY is non-nil (and not a plan/commands card), add it to the group."
  (when (and (agent-ide-session-p session)
             (not (member tool-key '("plan" "available-commands"))))
    (let* ((group (agent-ide--session-metadata-get session :active-tool-group))
           (content-start (if (and (< start end) (eq (char-after start) ?\n))
                              (1+ start)
                            start)))
      (unless (and group
                   (markerp (plist-get group :start))
                   (marker-buffer (plist-get group :start)))
        (setq group (list :start (copy-marker content-start nil)
                          :end (copy-marker end nil)
                          :keys nil))
        (agent-ide--session-metadata-put session :active-tool-group group))
      (when (< content-start (marker-position (plist-get group :start)))
        (set-marker (plist-get group :start) content-start))
      (when (> end (marker-position (plist-get group :end)))
        (set-marker (plist-get group :end) end))
      (when (and tool-key (not (member tool-key (plist-get group :keys))))
        (plist-put group :keys (append (plist-get group :keys) (list tool-key)))))))

(defun agent-ide-renderer--clear-active-tool-group (session)
  "Discard SESSION's active uncollapsed tool group tracker without collapsing."
  (when-let* ((group (agent-ide--session-metadata-get session :active-tool-group)))
    (when (markerp (plist-get group :start))
      (set-marker (plist-get group :start) nil))
    (when (markerp (plist-get group :end))
      (set-marker (plist-get group :end) nil))
    (agent-ide--session-metadata-put session :active-tool-group nil)))

(defun agent-ide-renderer--tool-group-ready-p (session keys)
  "Return non-nil when all tool records for KEYS in SESSION can be collapsed."
  (and (>= (length keys) (max 1 (or agent-ide-auto-collapse-tools-min-count 1)))
       (cl-every
        (lambda (key)
          (let ((rec (agent-ide-renderer--tool-record session key)))
            (or (null rec)
                (and (not (plist-get rec :pending))
                     (not (member (downcase (or (plist-get rec :status) ""))
                                  '("running" "in_progress" "in-progress"
                                    "pending" "working")))))))
        keys)))

(defun agent-ide-renderer-finalize-tool-group (session &optional force)
  "Collapse SESSION's active tool group when auto-collapse is enabled.
When FORCE is non-nil, collapse even if a tool lacked a terminal status
\(for example, when the turn itself has finished and returned to idle)."
  (when (and (agent-ide-session-p session)
             (buffer-live-p (agent-ide-session-buffer session)))
    (when-let* ((active (agent-ide--session-metadata-get session :active-tool-group)))
      (let* ((start-m (plist-get active :start))
             (end-m (plist-get active :end))
             (keys (plist-get active :keys))
             (start (and (markerp start-m) (marker-buffer start-m)
                         (marker-position start-m)))
             (end (and (markerp end-m) (marker-buffer end-m)
                       (marker-position end-m))))
        ;; Reconcile end against live tool records in case the last tool grew
        ;; during an update (for example, auto-expanding a diff).
        (dolist (key keys)
          (when-let* ((rec (agent-ide-renderer--tool-record session key))
                      (rm (plist-get rec :end))
                      ((markerp rm))
                      ((marker-buffer rm)))
            (setq end (if end (max end (marker-position rm)) (marker-position rm)))))
        (when (and agent-ide-auto-collapse-tools
                   start end (< start end)
                   (>= (length keys)
                       (max 1 (or agent-ide-auto-collapse-tools-min-count 1)))
                   (or force
                       (agent-ide-renderer--tool-group-ready-p session keys)))
          (with-current-buffer (agent-ide-session-buffer session)
            ;; Keep `rear-advance' nil so the subsequent Assistant heading and
            ;; streamed reply inserted at `end' are never swallowed by `body-ov'.
            (let* ((body-ov (make-overlay start end (current-buffer) nil nil))
                   (header-ov (make-overlay start start (current-buffer) nil nil))
                   (group (list :header-overlay header-ov
                                :body-overlay body-ov
                                :keys (copy-sequence keys)
                                :collapsed t)))
              (overlay-put body-ov 'agent-ide-tool-group group)
              (overlay-put body-ov 'evaporate t)
              (overlay-put header-ov 'agent-ide-tool-group-header group)
              (overlay-put header-ov 'priority 5)
              (agent-ide-renderer--set-tool-group-collapsed session group t)
              (agent-ide--session-metadata-put
               session :tool-groups
               (cons group (agent-ide--session-metadata-get session :tool-groups)))))))
      (agent-ide-renderer--clear-active-tool-group session))))

(defun agent-ide-renderer--tool-group-at (pos)
  "Return tool group plist covering POS, or nil."
  (or (cl-some (lambda (ov)
                 (or (overlay-get ov 'agent-ide-tool-group)
                     (overlay-get ov 'agent-ide-tool-group-header)))
               (overlays-at pos))
      (when (> pos (point-min))
        (cl-some (lambda (ov)
                   (or (overlay-get ov 'agent-ide-tool-group)
                       (overlay-get ov 'agent-ide-tool-group-header)))
                 (overlays-at (1- pos))))))

(defun agent-ide-renderer--mouse-toggle-tool-group (event)
  "Toggle tool group clicked in mouse EVENT."
  (interactive "e")
  (when-let* ((win (posn-window (event-start event)))
              (pos (agent-ide-renderer--event-point event)))
    (with-selected-window win
      (agent-ide-toggle-tool-group pos))))

;;;###autoload
(defun agent-ide-toggle-tool-group (&optional pos)
  "Toggle the collapsed tool group at POS (or point)."
  (interactive)
  (let* ((session (or (agent-ide--session-for-buffer)
                      (user-error "No Agent IDE session")))
         (group (agent-ide-renderer--tool-group-at (or pos (point)))))
    (unless group
      (user-error "No tool group at point"))
    (agent-ide-renderer--set-tool-group-collapsed
     session group (not (plist-get group :collapsed)))))

;;;###autoload
(defun agent-ide-toggle-all-tool-groups ()
  "Toggle all tool groups in the current Agent IDE session buffer.
Collapses all groups if any are currently expanded; otherwise expands all."
  (interactive)
  (let* ((session (or (agent-ide--session-for-buffer)
                      (user-error "No Agent IDE session")))
         (groups (cl-remove-if-not
                  (lambda (g)
                    (let ((ov (plist-get g :body-overlay)))
                      (and (overlayp ov) (overlay-buffer ov))))
                  (agent-ide--session-metadata-get session :tool-groups))))
    (unless groups
      (user-error "No tool groups in this session"))
    (let ((target-collapsed (cl-some (lambda (g) (not (plist-get g :collapsed)))
                                     groups)))
      (dolist (group groups)
        (agent-ide-renderer--set-tool-group-collapsed
         session group target-collapsed))
      (message "%s %d tool %s"
               (if target-collapsed "Collapsed" "Expanded")
               (length groups)
               (if (= (length groups) 1) "group" "groups")))))

(defun agent-ide-renderer--diff-line-face (line)
  "Return the face to use for diff LINE."
  (cond
   ((string-prefix-p "@@" line) 'agent-ide-diff-hunk-face)
   ((or (string-prefix-p "diff --git" line)
        (string-prefix-p "--- " line)
        (string-prefix-p "+++ " line)
        (string-prefix-p "index " line))
    'agent-ide-diff-header-face)
   ((string-prefix-p "+" line) 'agent-ide-diff-added-face)
   ((string-prefix-p "-" line) 'agent-ide-diff-removed-face)
   (t 'agent-ide-diff-context-face)))

(defun agent-ide-renderer--insert-diff-output (output)
  "Insert OUTPUT with lightweight diff highlighting."
  (dolist (line (split-string (string-trim-right output) "\n"))
    (let ((start (point)))
      (insert line)
      (add-text-properties start (point)
                           (list 'face (agent-ide-renderer--diff-line-face
                                        line)))
      (insert "\n"))))

(defun agent-ide-renderer--insert-expanded-output (output &optional mode)
  "Insert expandable OUTPUT, using MODE-specific rendering when available."
  (let ((body-start (point)))
    (if (eq mode 'diff-mode)
        (agent-ide-renderer--insert-diff-output output)
      (insert (string-trim-right output))
      (agent-ide-renderer-render-markdown-region body-start (point)))))

(defun agent-ide-renderer--language-mode (language)
  "Return a major mode for fenced code LANGUAGE."
  (pcase (downcase (or language ""))
    ((or "elisp" "emacs-lisp" "emacs-lisp-mode") 'emacs-lisp-mode)
    ((or "lisp" "common-lisp") 'lisp-mode)
    ((or "sh" "shell" "bash" "zsh") 'sh-mode)
    ((or "python" "py") 'python-mode)
    ((or "js" "javascript") 'js-mode)
    ((or "ts" "typescript") (if (fboundp 'typescript-ts-mode)
                                'typescript-ts-mode
                              'js-mode))
    ((or "json") 'json-mode)
    ((or "css") 'css-mode)
    ((or "html") 'html-mode)
    ((or "yaml" "yml") 'yaml-mode)
    ((or "go") 'go-mode)
    ((or "rust" "rs") 'rust-mode)
    ((or "diff" "patch") 'diff-mode)
    (_ nil)))

(defun agent-ide-renderer--apply-fontified-text (start end text)
  "Copy fontified TEXT properties into START..END."
  (let ((pos start)
        next)
    (while (< pos end)
      (setq next (or (next-single-property-change
                      (- pos start) 'face text (length text))
                     (next-single-property-change
                      (- pos start) 'font-lock-face text (length text))))
      (let ((face (or (get-text-property (- pos start) 'face text)
                      (get-text-property (- pos start) 'font-lock-face text))))
        (when face
          (put-text-property pos
                             (min end (+ start next))
                             'face face)))
      (setq pos (min end (+ start next))))))

(defun agent-ide-renderer--fontify-elisp-fallback (start end)
  "Add lightweight Lisp call highlighting in START..END.
`emacs-lisp-mode' does not fontify ordinary function calls such as
`alist-get', so add a transcript-friendly fallback for fenced snippets."
  (save-excursion
    (goto-char start)
    (while (re-search-forward
            "(\\s-*\\([[:alpha:]_+*/<>=!?-][[:alnum:]_+*/<>=!?-]*\\)"
            end
            t)
      (unless (get-text-property (match-beginning 1) 'face)
        (put-text-property (match-beginning 1)
                           (match-end 1)
                           'face
                           'font-lock-function-name-face)))
    (goto-char start)
    (while (re-search-forward
            "'\\([[:alpha:]_+*/<>=!?-][[:alnum:]_+*/<>=!?-]*\\)"
            end
            t)
      (unless (get-text-property (match-beginning 1) 'face)
        (put-text-property (match-beginning 1)
                           (match-end 1)
                           'face
                           'font-lock-constant-face)))))

(defun agent-ide-renderer--code-block-bounds-at (&optional pos)
  "Return (START END LANGUAGE) for the fenced code block at POS (or point)."
  (let ((p (or pos (point))))
    (cond
     ((get-text-property p 'agent-ide-markdown-code-content)
      (let* ((start (if (and (> p (point-min))
                             (get-text-property (1- p) 'agent-ide-markdown-code-content))
                        (or (previous-single-property-change
                             p 'agent-ide-markdown-code-content)
                            (point-min))
                      p))
             (end (or (next-single-property-change
                       p 'agent-ide-markdown-code-content)
                      (point-max)))
             (lang (or (get-text-property start 'agent-ide-code-language) "")))
        (list start end lang)))
     ((get-text-property p 'agent-ide-code-header)
      (let* ((lang (or (get-text-property p 'agent-ide-code-language) ""))
             (header-end (or (next-single-property-change p 'agent-ide-code-header)
                             (point-max))))
        (if (and (< header-end (point-max))
                 (get-text-property header-end 'agent-ide-markdown-code-content))
            (let ((code-end (or (next-single-property-change
                                 header-end 'agent-ide-markdown-code-content)
                                (point-max))))
              (list header-end code-end lang))
          (list header-end header-end lang))))
     (t nil))))

(defun agent-ide-renderer--event-point (event)
  "Return buffer position clicked in mouse EVENT, or nil."
  (when (and event (listp event) (posnp (event-start event)))
    (posn-point (event-start event))))

;;;###autoload
(defun agent-ide-copy-code-block (&optional pos)
  "Copy the fenced code block at POS (or point) to the kill ring."
  (interactive)
  (let ((bounds (agent-ide-renderer--code-block-bounds-at pos)))
    (unless bounds
      (user-error "No code block at point"))
    (pcase-let ((`(,start ,end ,lang) bounds))
      (let ((code (string-trim-right (buffer-substring-no-properties start end) "\n")))
        (kill-new code)
        (message "Copied %s code block (%d chars)"
                 (if (string-empty-p lang) "plain" lang)
                 (length code))))))

(defun agent-ide-renderer--mouse-copy-code-block (event)
  "Copy the fenced code block clicked in EVENT."
  (interactive "e")
  (when-let* ((win (posn-window (event-start event)))
              (pos (agent-ide-renderer--event-point event)))
    (with-selected-window win
      (agent-ide-copy-code-block pos))))

;;;###autoload
(defun agent-ide-open-code-block (&optional pos)
  "Open the fenced code block at POS (or point) in a dedicated buffer."
  (interactive)
  (let ((bounds (agent-ide-renderer--code-block-bounds-at pos)))
    (unless bounds
      (user-error "No code block at point"))
    (pcase-let* ((`(,start ,end ,lang) bounds)
                 (code (buffer-substring-no-properties start end))
                 (mode (agent-ide-renderer--language-mode lang))
                 (buf-name (if (string-empty-p lang)
                               "*agent-ide code*"
                             (format "*agent-ide code (%s)*" lang)))
                 (buf (get-buffer-create buf-name)))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert code)
          (goto-char (point-min)))
        (when (and mode (fboundp mode))
          (ignore-errors (funcall mode))))
      (pop-to-buffer buf))))

(defun agent-ide-renderer--mouse-open-code-block (event)
  "Open the fenced code block clicked in EVENT."
  (interactive "e")
  (when-let* ((win (posn-window (event-start event)))
              (pos (agent-ide-renderer--event-point event)))
    (with-selected-window win
      (agent-ide-open-code-block pos))))

(defvar agent-ide-code-copy-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'agent-ide-renderer--mouse-copy-code-block)
    (define-key map [mouse-2] #'agent-ide-renderer--mouse-copy-code-block)
    (define-key map (kbd "RET") #'agent-ide-copy-code-block)
    (define-key map (kbd "<return>") #'agent-ide-copy-code-block)
    map)
  "Keymap for `[copy]' action in Markdown code block headers.")

(defvar agent-ide-code-open-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'agent-ide-renderer--mouse-open-code-block)
    (define-key map [mouse-2] #'agent-ide-renderer--mouse-open-code-block)
    (define-key map (kbd "RET") #'agent-ide-open-code-block)
    (define-key map (kbd "<return>") #'agent-ide-open-code-block)
    map)
  "Keymap for `[open]' action in Markdown code block headers.")

;; Ensure hot-reloads update existing keymaps shared by already-rendered blocks.
(define-key agent-ide-code-copy-map [mouse-2] #'agent-ide-renderer--mouse-copy-code-block)
(define-key agent-ide-code-open-map [mouse-2] #'agent-ide-renderer--mouse-open-code-block)

(defun agent-ide-renderer--code-bar (&optional surface-face)
  "Return seamless muted left rail `line-prefix' for code blocks."
  (agent-ide-renderer--card-bar 'muted (or surface-face 'agent-ide-code-block-face)))

(defun agent-ide-renderer--code-wrap-prefix (&optional surface-face)
  "Return seamless muted left rail `wrap-prefix' for code blocks."
  (agent-ide-renderer--card-bar 'muted (or surface-face 'agent-ide-code-block-face)))

(defun agent-ide-renderer-fontify-code-fences (start end)
  "Render complete Markdown code fences in START..END.
Opening fence lines become a compact header strip showing the language
label and clickable `[copy]' / `[open]' actions; closing fences are
hidden via `display', while code bodies get syntax highlighting,
`agent-ide-code-block-face', and a subtle left rail without mutating
source text."
  (save-excursion
    (goto-char start)
    (while (re-search-forward "^[ \t]*\\(```\\)\\([[:alnum:]_+.-]*\\)[ \t]*\n" end t)
      (let* ((fence-start (match-beginning 0))
             (ticks-start (match-beginning 1))
             (ticks-end (match-end 1))
             (language (match-string-no-properties 2))
             (lang-label (if (string-empty-p language) "code" language))
             (code-start (point))
             (fence-nl (1- code-start))
             (mode (agent-ide-renderer--language-mode language)))
        (when (re-search-forward "^[ \t]*```[ \t]*$" end t)
          (let* ((closing-start (match-beginning 0))
                 (closing-end (min (if (eq (char-after (match-end 0)) ?\n)
                                       (1+ (match-end 0))
                                     (match-end 0))
                                   end))
                 (code-end closing-start)
                 (header-prefix (agent-ide-renderer--code-bar 'agent-ide-code-header-face))
                 (body-prefix (agent-ide-renderer--code-bar 'agent-ide-code-block-face))
                 (lang-disp (concat (propertize lang-label
                                                'face '(agent-ide-code-lang-face
                                                        agent-ide-code-header-face))
                                    (propertize "  " 'face 'agent-ide-code-header-face)))
                 (copy-disp (propertize "[copy]"
                                        'face '(agent-ide-code-lang-face
                                                agent-ide-code-header-face)))
                 (open-disp (concat (propertize " " 'face 'agent-ide-code-header-face)
                                    (propertize "[open]"
                                                'face '(agent-ide-code-lang-face
                                                        agent-ide-code-header-face))))
                 (refontified nil))
            (when (< fence-start ticks-start)
              (add-text-properties fence-start ticks-start
                                   '(display "" agent-ide-markdown t)))
            (add-text-properties
             ticks-start (1+ ticks-start)
             (list 'display lang-disp
                   'face 'agent-ide-code-header-face))
            (add-text-properties
             (1+ ticks-start) (+ ticks-start 2)
             (list 'display copy-disp
                   'face 'agent-ide-code-header-face
                   'keymap agent-ide-code-copy-map
                   'mouse-face 'highlight
                   'follow-link t
                   'help-echo "Copy code block to kill ring"))
            (add-text-properties
             (+ ticks-start 2) ticks-end
             (list 'display open-disp
                   'face 'agent-ide-code-header-face
                   'keymap agent-ide-code-open-map
                   'mouse-face 'highlight
                   'follow-link t
                   'help-echo "Open code block in dedicated buffer"))
            (when (< ticks-end fence-nl)
              (add-text-properties ticks-end fence-nl
                                   '(display "" face agent-ide-code-header-face)))
            (add-text-properties fence-nl code-start
                                 '(face agent-ide-code-header-face))
            (add-text-properties
             fence-start code-start
             (list 'agent-ide-markdown t
                   'agent-ide-code-header t
                   'agent-ide-code-block t
                   'agent-ide-code-language language
                   'line-prefix header-prefix
                   'wrap-prefix header-prefix))
            (when (and mode (fboundp mode) (< code-start code-end))
              (let* ((code (buffer-substring-no-properties code-start code-end))
                     (signature (list mode code custom-enabled-themes
                                      (and (boundp 'face-remapping-alist)
                                           face-remapping-alist)))
                     (target-buffer (current-buffer)))
                (unless (equal signature
                               (get-text-property fence-start 'agent-ide-code-cache))
                  (setq refontified t)
                  (with-temp-buffer
                    (insert code)
                    ;; Highlighting a snippet must not start users' mode hooks
                    ;; (LSP, linters, etc.) in a throwaway buffer.
                    (delay-mode-hooks (funcall mode))
                    (font-lock-mode 1)
                    (font-lock-ensure (point-min) (point-max))
                    (let ((fontified (buffer-string)))
                      (with-current-buffer target-buffer
                        (remove-text-properties code-start code-end '(face nil))
                        (agent-ide-renderer--apply-fontified-text
                         code-start code-end fontified)
                        (when (memq mode '(emacs-lisp-mode lisp-mode))
                          (agent-ide-renderer--fontify-elisp-fallback code-start code-end)))))
                  (put-text-property fence-start (1+ fence-start)
                                     'agent-ide-code-cache signature))))
            (when (< code-start code-end)
              (when (or refontified
                        (text-property-not-all code-start code-end 'agent-ide-code-styled t))
                (add-face-text-property code-start code-end 'fixed-pitch 'append)
                (add-face-text-property code-start code-end 'agent-ide-code-block-face 'append))
              (add-text-properties
               code-start code-end
               (list 'agent-ide-markdown t
                     'agent-ide-markdown-code-content t
                     'agent-ide-code-block t
                     'agent-ide-code-styled t
                     'agent-ide-code-language language
                     'line-prefix body-prefix
                     'wrap-prefix body-prefix)))
            (add-text-properties
             closing-start closing-end
             '(display "" agent-ide-markdown t))
            (goto-char closing-end)))))))

(defun agent-ide-renderer--markdown-code-content-p (start end)
  "Return non-nil when START..END overlaps code, code header, hrule, or math."
  (or (text-property-not-all start end 'agent-ide-markdown-code-content nil)
      (text-property-not-all start end 'agent-ide-code-header nil)
      (text-property-not-all start end 'agent-ide-hrule nil)
      (text-property-not-all start end 'agent-ide-media nil)
      (text-property-not-all start end 'agent-ide-latex nil)))

(defun agent-ide-renderer--render-markdown-inline-pattern
    (start end pattern face &optional delimiter-groups)
  "Render inline Markdown PATTERN in START..END using FACE.
DELIMITER-GROUPS is a list of match groups to hide."
  (save-excursion
    (goto-char start)
    (while (re-search-forward pattern end t)
      (let ((content-start (match-beginning 2))
            (content-end (match-end 2)))
        (unless (or (not content-start)
                    (agent-ide-renderer--markdown-code-content-p
                     (match-beginning 0)
                     (match-end 0)))
          (add-face-text-property content-start content-end face 'append)
          (add-text-properties content-start content-end
                               '(agent-ide-markdown t))
          (dolist (group delimiter-groups)
            (when (match-beginning group)
              (add-text-properties (match-beginning group)
                                   (match-end group)
                                   '(display ""
                                             agent-ide-markdown t)))))))))

(defun agent-ide-renderer--render-markdown-inline-code (start end)
  "Render Markdown inline code in START..END."
  (agent-ide-renderer--render-markdown-inline-pattern
   start end "\\(`\\)\\([^`\n]+\\)\\(`\\)" 'agent-ide-inline-code-face '(1 3)))

(defun agent-ide-renderer--render-markdown-emphasis (start end)
  "Render simple Markdown emphasis and strikethrough in START..END."
  (agent-ide-renderer--render-markdown-inline-pattern
   start end "\\(\\*\\*\\)\\([^*\n][^*\n]*?\\)\\(\\*\\*\\)" 'bold '(1 3))
  (agent-ide-renderer--render-markdown-inline-pattern
   start end "\\(__\\)\\([^_\n][^_\n]*?\\)\\(__\\)" 'bold '(1 3))
  (agent-ide-renderer--render-markdown-inline-pattern
   start end "\\(~~\\)\\([^~\n][^~\n]*?\\)\\(~~\\)"
   'agent-ide-strikethrough-face '(1 3))
  (agent-ide-renderer--render-markdown-inline-pattern
   start end "\\(^\\|[^[:word:]_]\\)\\(\\*\\)\\([^*\n][^*\n]*?\\)\\(\\*\\)"
   'italic '(2 4))
  (agent-ide-renderer--render-markdown-inline-pattern
   start end "\\(^\\|[^[:word:]_]\\)\\(_\\)\\([^_\n][^_\n]*?\\)\\(_\\)\\($\\|[^[:word:]_]\\)"
   'italic '(2 4)))

(defun agent-ide-renderer--heading-face-for-level (level)
  "Return heading face symbol for Markdown heading LEVEL (1..6)."
  (pcase level
    (1 'agent-ide-heading-1-face)
    (2 'agent-ide-heading-2-face)
    (3 'agent-ide-heading-3-face)
    (_ 'agent-ide-header-face)))

(defun agent-ide-renderer--render-markdown-headings (start end)
  "Render Markdown headings in START..END with level-based hierarchy."
  (save-excursion
    (goto-char start)
    (while (re-search-forward "^\\(\\(#\\{1,6\\}\\)[ \t]+\\)\\(.+\\)$" end t)
      (unless (agent-ide-renderer--markdown-code-content-p
               (match-beginning 0)
               (match-end 0))
        (let* ((level (- (match-end 2) (match-beginning 2)))
               (face (agent-ide-renderer--heading-face-for-level level)))
          (add-text-properties (match-beginning 1)
                               (match-end 1)
                               '(display "" agent-ide-markdown t))
          (add-face-text-property (match-beginning 3)
                                  (match-end 3)
                                  face
                                  'append)
          (add-text-properties (match-beginning 3)
                               (match-end 3)
                               '(agent-ide-markdown t)))))))

(defun agent-ide-renderer--blockquote-prefix ()
  "Return `line-prefix' / `wrap-prefix' for Markdown blockquotes."
  (if (display-graphic-p)
      (concat (propertize " " 'display '(space :width (2))
                          'face 'agent-ide-card-stripe-muted-face)
              (propertize " " 'display '(space :width (8))
                          'face 'default))
    (concat (propertize "│" 'face 'agent-ide-card-bar-muted-face)
            " ")))

(defun agent-ide-renderer--render-markdown-blockquotes (start end)
  "Render Markdown blockquote lines (`> ...') in START..END."
  (save-excursion
    (goto-char start)
    (let ((prefix (agent-ide-renderer--blockquote-prefix)))
      (while (re-search-forward "^\\([ \t]*> ?\\)\\(.*\\)$" end t)
        (let ((line-start (match-beginning 0))
              (line-end (match-end 0))
              (content-start (match-beginning 2))
              (content-end (match-end 2)))
          (unless (or (agent-ide-renderer--markdown-code-content-p line-start line-end)
                      (get-text-property line-start 'agent-ide-card))
            (add-text-properties (match-beginning 1)
                                 (match-end 1)
                                 '(display "" agent-ide-markdown t))
            (when (< content-start content-end)
              (add-face-text-property content-start content-end
                                      'agent-ide-blockquote-face 'append))
            (add-text-properties line-start (min (1+ line-end) end)
                                 (list 'line-prefix prefix
                                       'wrap-prefix prefix
                                       'agent-ide-blockquote t
                                       'agent-ide-markdown t))))))))

(defun agent-ide-renderer--render-markdown-hrules (start end)
  "Render Markdown horizontal rules (`---', `***', `___') in START..END."
  (save-excursion
    (goto-char start)
    (let ((rule-disp (if (display-graphic-p)
                         '(space :align-to (- right 1))
                       (make-string 36 ?─))))
      (while (re-search-forward
              "^[ \t]*\\(?:\\(?:-[ \t]*\\)\\{3,\\}\\|\\(?:\\*[ \t]*\\)\\{3,\\}\\|\\(?:_[ \t]*\\)\\{3,\\}\\)$"
              end t)
        (let ((line-start (match-beginning 0))
              (line-end (match-end 0)))
          (unless (or (agent-ide-renderer--markdown-code-content-p line-start line-end)
                      (get-text-property line-start 'agent-ide-card))
            (add-text-properties line-start line-end
                                 (list 'display rule-disp
                                       'face 'agent-ide-hrule-face
                                       'agent-ide-hrule t
                                       'agent-ide-markdown t))))))))

(defun agent-ide-renderer--render-markdown-task-lists (start end)
  "Render Markdown task list checkboxes (`- [x]' / `- [ ]') in START..END."
  (save-excursion
    (goto-char start)
    (while (re-search-forward "^\\([ \t]*\\)\\([-*+] \\)\\(\\[\\([ xX]\\)\\]\\) " end t)
      (let* ((line-start (match-beginning 0))
             (line-end (line-end-position))
             (checked-p (not (string= (match-string-no-properties 4) " ")))
             (icon-face (if checked-p
                            'agent-ide-card-bar-done-face
                          'agent-ide-card-bar-muted-face))
             (svg-kind (if checked-p 'done 'muted))
             (fallback (if checked-p "✓" "○")))
        (unless (or (agent-ide-renderer--markdown-code-content-p line-start line-end)
                    (get-text-property line-start 'agent-ide-card))
          (add-text-properties (match-beginning 2)
                               (match-end 2)
                               '(display "" agent-ide-markdown t))
          (if (and (display-graphic-p) (image-type-available-p 'svg))
              (let ((color (agent-ide-renderer--color-hex
                            (face-foreground icon-face nil t) "#888888")))
                (add-text-properties
                 (match-beginning 3) (match-end 3)
                 (list 'display (agent-ide-renderer--status-svg svg-kind color)
                       'face icon-face
                       'agent-ide-markdown t)))
            (add-text-properties
             (match-beginning 3) (match-end 3)
             (list 'display fallback
                   'face icon-face
                   'agent-ide-markdown t)))
          (when (and checked-p (< (match-end 0) line-end))
            (add-face-text-property (match-end 0) line-end
                                    'agent-ide-plan-done-face 'append)
            (add-text-properties (match-end 0) line-end
                                 '(agent-ide-markdown t))))))))

(defun agent-ide-renderer--file-location (path)
  "Return (FILE LINE COLUMN) for PATH, with optional :LINE[:COLUMN].
Line and column numbers are one-based.  Ignore query and fragment suffixes."
  (let ((file (car (split-string path "[?#]")))
        line column)
    (when (and file
               (string-match
                "\\`\\(.+?\\):\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\'" file))
      (setq line (string-to-number (match-string 2 file))
            column (when (match-string 3 file)
                     (string-to-number (match-string 3 file)))
            file (match-string 1 file)))
    (list file line column)))

(defun agent-ide-renderer-open-url (url)
  "Open full URL in a browser, or a local path at optional :LINE[:COLUMN]."
  (if (url-fullness (url-generic-parse-url url))
      (browse-url url)
    ;; Use the original path: URL parsing treats `foo.rs:64' as a scheme.
    (pcase-let ((`(,file ,line ,column)
                 (agent-ide-renderer--file-location url)))
      (when (and file (> (length file) 0))
        (find-file file)
        (when line
          (widen)
          (goto-char (point-min))
          (forward-line (max 0 (1- line)))
          (when column
            (move-to-column (max 0 (1- column)))))))))

(defun agent-ide-renderer-follow-url-button (button)
  "Follow URL stored on BUTTON."
  (when-let* ((url (button-get button 'agent-ide-url)))
    (agent-ide-renderer-open-url url)))

(defun agent-ide-renderer--make-url-button (start end url)
  "Make text in START..END a button that opens URL."
  (make-text-button start end
                    'follow-link t
                    'keymap agent-ide-action-button-map
                    'face 'link
                    'action #'agent-ide-renderer-follow-url-button
                    'agent-ide-url url
                    'help-echo url
                    'agent-ide-markdown t))

(defun agent-ide-renderer--render-markdown-links (start end)
  "Render simple Markdown links in START..END."
  (save-excursion
    (goto-char start)
    (while (re-search-forward "\\(\\[\\)\\([^]\n]+\\)\\(\\](\\)\\([^) \n]+\\)\\()\\)" end t)
      (unless (agent-ide-renderer--markdown-code-content-p
               (match-beginning 0)
               (match-end 0))
        (let ((url (match-string-no-properties 4)))
          (add-text-properties (match-beginning 1)
                               (match-end 1)
                               '(display "" agent-ide-markdown t))
          (add-text-properties (match-beginning 3)
                               (match-end 3)
                               '(display "" agent-ide-markdown t))
          (add-text-properties (match-beginning 4)
                               (match-end 5)
                               '(display "" agent-ide-markdown t))
          (agent-ide-renderer--make-url-button
           (match-beginning 2)
           (match-end 2)
           url))))))

(defun agent-ide-renderer--render-bare-urls (start end)
  "Render bare URLs in START..END as followable buttons."
  (let ((regexp (or (bound-and-true-p browse-url-button-regexp)
                    (bound-and-true-p thing-at-point-url-regexp))))
    (when regexp
      (save-excursion
        (goto-char start)
        (while (re-search-forward regexp end t)
          (let ((url-start (match-beginning 0))
                (url-end (match-end 0))
                (url (match-string-no-properties 0)))
            (unless (or (button-at url-start)
                        (get-text-property url-start 'display)
                        (agent-ide-renderer--markdown-code-content-p
                         url-start url-end))
              (agent-ide-renderer--make-url-button url-start url-end url))))))))

(defun agent-ide-renderer--render-command-lines (start end)
  "Apply `agent-ide-muted-face' to shell-command lines in START..END.
Lines matching the Codex tool-body pattern `  $ ...' get muted."
  (save-excursion
    (goto-char start)
    (while (re-search-forward "^  \\$ " end t)
      (unless (agent-ide-renderer--markdown-code-content-p
               (line-beginning-position)
               (line-end-position))
        (let ((line-start (line-beginning-position))
              (line-end (line-end-position)))
          (add-text-properties line-start line-end
                               '(face agent-ide-muted-face
                                 agent-ide-markdown t)))))))

(defun agent-ide-renderer-render-markdown-region (start end)
  "Apply lightweight Markdown rendering in START..END.
Tables use cached character-width layouts without changing source text."
  (when (< start end)
    (let ((end-marker (copy-marker end t))
          (formulas (agent-ide-latex-prepare start end)))
      (agent-ide-renderer-fontify-code-fences start (marker-position end-marker))
      (agent-ide-renderer--render-markdown-headings start (marker-position end-marker))
      (agent-ide-renderer--render-markdown-hrules start (marker-position end-marker))
      (agent-ide-renderer--render-markdown-blockquotes start (marker-position end-marker))
      (agent-ide-renderer--render-markdown-task-lists start (marker-position end-marker))
      (agent-ide-renderer--render-command-lines start (marker-position end-marker))
      (agent-ide-renderer--render-markdown-links start (marker-position end-marker))
      (agent-ide-renderer--render-bare-urls start (marker-position end-marker))
      (agent-ide-renderer--render-markdown-inline-code start (marker-position end-marker))
      (agent-ide-renderer--render-markdown-emphasis start (marker-position end-marker))
      (agent-ide-latex-render formulas)
      (agent-ide-media-render start (marker-position end-marker))
      (agent-ide-table-render start (marker-position end-marker))
      (set-marker end-marker nil))))

(cl-defun agent-ide-renderer--insert-foldable-block
    (title body &key status collapsed face key card-kind thinking)
  "Insert a foldable block with TITLE and BODY.
STATUS is optional display status.  COLLAPSED controls initial visibility.
FACE is used for the heading.  KEY is only stored as metadata.
CARD-KIND styles the block as a compact execution card; THINKING renders
a Thinking block heading with collapse chevron and live status."
  (let* ((label (string-trim
                 (concat (when status (format "[%s] " status))
                         (or title "Block"))))
         (heading-start nil)
         (kind (or card-kind (agent-ide-renderer--status-kind status)))
         button
         body-start
         body-end
         overlay)
    (unless (agent-ide-renderer--preceded-by-card-p)
      (insert "\n"))
    (setq heading-start (point))
    (setq label (format "* %s" label))
    (setq button
          (insert-text-button
           label
           'follow-link t
           'keymap agent-ide-fold-button-map
           'face (or face 'agent-ide-card-title-face)
           'agent-ide-label label
           'agent-ide-codex-style t
           'agent-ide-key key
           'action #'agent-ide-renderer-toggle-fold-at-point))
    (cond
     (thinking
      (button-put button 'agent-ide-thinking-block t)
      (button-put button 'agent-ide-thinking-meta (list :streaming t))
      (agent-ide-renderer--apply-thinking-heading button t collapsed))
     (t
      (button-put button 'agent-ide-tool-card t)
      (button-put button 'agent-ide-tool-meta
                  (list :title (or title "Block") :status status :duration nil))
      (agent-ide-renderer--apply-tool-heading
       button (or title "Block") status nil collapsed)))
    (insert "\n")
    (setq body-start (point))
    (when (and body (not (string-empty-p (string-trim body))))
      (let ((body-text-start (point)))
        (insert (string-trim-right body))
        (agent-ide-renderer-render-markdown-region body-text-start (point)))
      (insert "\n"))
    (setq body-end (point))
    (agent-ide-renderer--apply-card-style heading-start body-end kind)
    ;; Keep the fold overlay bounded to this block.  Streaming code explicitly
    ;; moves the overlay as chunks arrive; normal tool blocks must not absorb
    ;; later permission/results inserted at the same boundary.
    (setq overlay (make-overlay body-start body-end nil nil nil))
    (overlay-put overlay 'invisible collapsed)
    (put-text-property heading-start body-start
                       'agent-ide-fold-overlay overlay)
    (put-text-property heading-start body-start
                       'agent-ide-fold-button button)
    (agent-ide-renderer--freeze-region heading-start (point))
    (list :button button :overlay overlay :block-start heading-start
          :body-start body-start :body-end body-end)))

(defun agent-ide-renderer--insert-expand-button (output &optional mode expand-now label)
  "Insert an inline expand button for OUTPUT.
Optional LABEL sets its collapsed display text (default \"[expand]\")."
  (let* ((display-label (or label "[expand]"))
         (button (insert-text-button
                  "[expand]"
                  'follow-link t
                  'keymap agent-ide-expand-button-map
                  'face 'agent-ide-card-action-face
                  'display display-label
                  'agent-ide-expand-label display-label
                  'agent-ide-expanded-output output
                  'agent-ide-expanded-mode mode
                  'action #'agent-ide-renderer-toggle-expand-at-point)))
    (when expand-now
      (agent-ide-renderer-toggle-expand-at-point button))
    button))

(defun agent-ide-renderer-open-expanded-output-at-point (&optional button)
  "Open expandable output from BUTTON in a dedicated buffer."
  (interactive)
  (let* ((button (or button (button-at (point))))
         (output (and button (button-get button 'agent-ide-expanded-output)))
         (mode (and button (button-get button 'agent-ide-expanded-mode)))
         (buffer-name (or (and button
                               (button-get button 'agent-ide-expanded-buffer-name))
                          "*agent-ide-output*")))
    (unless button
      (user-error "No output button here"))
    (unless (and (stringp output)
                 (not (string-empty-p (string-trim output))))
      (user-error "No output to open"))
    (let* ((source-dir (or (when-let* ((session (agent-ide--session-for-buffer)))
                             (agent-ide-session-directory session))
                           default-directory))
           (buffer (get-buffer-create buffer-name)))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (string-trim-right output))
          (insert "\n"))
        (when (and mode (fboundp mode))
          (funcall mode))
        (when source-dir
          (setq-local default-directory source-dir))
        (setq buffer-read-only t)
        (goto-char (point-min)))
      (pop-to-buffer buffer))))

(defun agent-ide-renderer--insert-open-output-button (output &optional mode buffer-name)
  "Insert an inline button that opens OUTPUT using MODE in BUFFER-NAME."
  (insert-text-button
   "[open diff]"
   'follow-link t
   'keymap agent-ide-action-button-map
   'face 'agent-ide-card-action-face
   'agent-ide-expanded-output output
   'agent-ide-expanded-mode mode
   'agent-ide-expanded-buffer-name buffer-name
   'action #'agent-ide-renderer-open-expanded-output-at-point))

(defun agent-ide-renderer--style-card-body (start end)
  "Apply refined metadata and diff-stat faces inside tool card body START..END."
  (when (< start end)
    (add-face-text-property start end 'agent-ide-card-meta-face 'append)
    (save-excursion
      (goto-char start)
      (while (re-search-forward "(\\([+][0-9]+\\)/\\(-[0-9]+\\)" end t)
        (add-face-text-property (match-beginning 1) (match-end 1)
                                'agent-ide-diff-stat-added-face)
        (add-face-text-property (match-beginning 2) (match-end 2)
                                'agent-ide-diff-stat-removed-face)))))

(defun agent-ide-renderer--insert-codex-tool-body
    (body expanded-output &optional auto-expand)
  "Insert Codex-like BODY and attach expand button for EXPANDED-OUTPUT.
Return the button to auto-expand when AUTO-EXPAND is non-nil."
  (let ((body-start (point))
        (has-output (and (stringp expanded-output)
                         (not (string-empty-p (string-trim expanded-output)))))
        auto-expand-button)
    (if (and has-output
             (stringp body)
             (string-match "\\[\\(?:expand\\|open diff\\)\\]" body))
        (let ((cursor 0))
          (while (string-match "\\[\\(expand\\|open diff\\)\\]" body cursor)
            (insert (substring body cursor (match-beginning 0)))
            (pcase (match-string 1 body)
              ("expand"
               (let ((button
                      (agent-ide-renderer--insert-expand-button
                       expanded-output
                       (and (string-match-p "\\[open diff\\]" body)
                            'diff-mode))))
                 (unless auto-expand-button
                   (setq auto-expand-button
                         (and auto-expand
                              (string-match-p "\\[open diff\\]" body)
                              button)))))
              ("open diff"
               (agent-ide-renderer--insert-open-output-button
                expanded-output 'diff-mode "*agent-ide-diff*")))
            (setq cursor (match-end 0)))
          (insert (substring body cursor)))
      (insert body))
    (agent-ide-renderer-render-markdown-region body-start (point))
    (agent-ide-renderer--style-card-body body-start (point))
    auto-expand-button))

(defun agent-ide-renderer--output-chip-label (output)
  "Return compact line-count chip label for inline heading expand button."
  (if (and (stringp output) (not (string-empty-p (string-trim output))))
      (let ((lines (1+ (cl-count ?\n (string-trim-right output "\n")))))
        (format "[%d %s]" lines (if (= lines 1) "line" "lines")))
    "[expand]"))

(defun agent-ide-renderer--insert-codex-tool-block
    (title body &optional key collapsed expanded-output auto-expand status duration)
  "Insert a compact card-timeline tool block with TITLE and BODY.
KEY is stored as metadata on the title line.  COLLAPSED controls body
visibility.  STATUS and DURATION render the semantic icon, accent bar,
and elapsed time."
  (let ((heading-start nil)
        (kind (agent-ide-renderer--status-kind status))
        (has-body (and (stringp body) (not (string-empty-p (string-trim body)))))
        button
        auto-expand-button
        body-start
        body-end
        overlay)
    (unless (agent-ide-renderer--preceded-by-card-p)
      (insert "\n"))
    (setq heading-start (point))
    (setq button
          (insert-text-button
           (format "* %s" (or title "Tool call"))
           'follow-link t
           'keymap agent-ide-fold-button-map
           'face 'agent-ide-card-title-face
           'agent-ide-label (format "* %s" (or title "Tool call"))
           'agent-ide-codex-style t
           'agent-ide-tool-card t
           'agent-ide-tool-meta (list :title (or title "Tool call")
                                      :status status
                                      :duration duration)
           'agent-ide-key key
           'action #'agent-ide-renderer-toggle-fold-at-point))
    (agent-ide-renderer--apply-tool-heading
     button (or title "Tool call") status duration collapsed)
    (when (and (not has-body)
               (stringp expanded-output)
               (not (string-empty-p (string-trim expanded-output))))
      (insert "  ")
      (agent-ide-renderer--insert-expand-button
       expanded-output nil nil
       (agent-ide-renderer--output-chip-label expanded-output)))
    (insert "\n")
    (setq body-start (point))
    (when has-body
      (setq auto-expand-button
            (agent-ide-renderer--insert-codex-tool-body
             (string-trim-right body)
             expanded-output
             auto-expand))
      (insert "\n"))
    (setq body-end (point))
    (agent-ide-renderer--apply-card-style heading-start body-end kind)
    (when auto-expand-button
      (agent-ide-renderer-toggle-expand-at-point auto-expand-button)
      (when-let* ((exp-end (button-get auto-expand-button 'agent-ide-expanded-end))
                  ((markerp exp-end))
                  ((marker-buffer exp-end)))
        (let ((after-exp (if (and (< (marker-position exp-end) (point-max))
                                  (eq (char-after (marker-position exp-end)) ?\n))
                             (1+ (marker-position exp-end))
                           (marker-position exp-end))))
          (setq body-end (max body-end after-exp))
          (goto-char body-end))))
    (setq overlay (make-overlay body-start body-end nil nil nil))
    (overlay-put overlay 'invisible collapsed)
    (put-text-property heading-start body-start
                       'agent-ide-fold-overlay overlay)
    (put-text-property heading-start body-start
                       'agent-ide-fold-button button)
    (agent-ide-renderer--freeze-region heading-start (point))))

(defun agent-ide-renderer--compact-number (value)
  "Format numeric VALUE compactly."
  (cond
   ((not (numberp value)) nil)
   ((>= value 1000000)
    (format "%.1fM" (/ value 1000000.0)))
   ((>= value 1000)
    (format "%.1fk" (/ value 1000.0)))
   (t
    (number-to-string value))))

(defun agent-ide-renderer--map-elt-any (map keys)
  "Return the first non-nil value in MAP for KEYS."
  (catch 'value
    (dolist (key keys)
      (let ((value (ignore-errors
                     (map-elt map key))))
        (when value
          (throw 'value value))))
    nil))

(defun agent-ide-renderer--models-list (models)
  "Return the concrete model list from MODELS."
  (or (and (listp models)
           (agent-ide-renderer--map-elt-any
            models '(availableModels models data)))
      models))

(defun agent-ide-renderer--model-id (model)
  "Return MODEL identifier, when known."
  (when (listp model)
    (agent-ide-renderer--map-elt-any model '(modelId id model))))

(defun agent-ide-renderer--model-display-name (model)
  "Return display label for MODEL, when known."
  (cond
   ((stringp model) model)
   ((listp model)
    (agent-ide-renderer--map-elt-any
     model '(name title label model id modelId)))))

(defun agent-ide-renderer--model-label (session)
  "Return the model name from current config, falling back to legacy metadata."
  (if-let* ((option (agent-ide-config-category session "model")))
      (map-elt option 'currentValue)
    (agent-ide-renderer--legacy-model-label session)))

(defun agent-ide-renderer--legacy-model-label (session)
  "Return a model label for SESSION, when known."
  (let* ((models-response (agent-ide-session-models session))
         (current-model-id (and (listp models-response)
                                (agent-ide-renderer--map-elt-any
                                 models-response
                                 '(currentModelId current_model_id))))
         (models (agent-ide-renderer--models-list models-response))
         (model (cond
                 (current-model-id
                  (cond
                   ((vectorp models)
                    (seq-find
                     (lambda (entry)
                       (equal (agent-ide-renderer--model-id entry)
                              current-model-id))
                     models))
                   ((listp models)
                    (seq-find
                     (lambda (entry)
                       (equal (agent-ide-renderer--model-id entry)
                              current-model-id))
                     models))))
                 ((vectorp models)
                  (seq-find
                   (lambda (entry)
                     (or (ignore-errors (map-elt entry 'selected))
                         (ignore-errors (map-elt entry 'default))
                         (ignore-errors (map-elt entry 'isDefault))
                         (equal (ignore-errors (map-elt entry 'modelId))
                                "default")
                         (equal (ignore-errors (map-elt entry 'id))
                                "default")))
                   models))
                 ((listp models)
                  (or (seq-find
                       (lambda (entry)
                         (and (listp entry)
                              (or (ignore-errors (map-elt entry 'selected))
                                  (ignore-errors (map-elt entry 'default))
                                  (ignore-errors (map-elt entry 'isDefault))
                                  (equal (ignore-errors (map-elt entry 'modelId))
                                         "default")
                                  (equal (ignore-errors (map-elt entry 'id))
                                         "default"))))
                      models)
                      (car models))))))
    (cond
     ((and current-model-id model)
      (or (agent-ide-renderer--model-display-name model)
          current-model-id))
     (current-model-id current-model-id)
     (model
      (agent-ide-renderer--model-display-name model))
     ((and (vectorp models) (> (length models) 0))
      (let ((first (aref models 0)))
        (agent-ide-renderer--model-display-name first))))))

(defun agent-ide-renderer--model-completion-alist (models)
  "Return a completion alist from MODELS.
Each entry is a cons of (display . model-id)."
  (let ((entries nil)
        (seen (make-hash-table :test 'equal)))
    (cl-flet ((add (id display)
                (when (and id (not (gethash id seen)))
                  (puthash id t seen)
                  (push (cons (or display id) id) entries))))
      (cond
       ((vectorp models)
        (seq-do (lambda (entry)
                  (add (agent-ide-renderer--model-id entry)
                       (agent-ide-renderer--model-display-name entry)))
                models))
       ((listp models)
        (dolist (entry models)
          (add (agent-ide-renderer--model-id entry)
               (agent-ide-renderer--model-display-name entry))))))
    (nreverse entries)))

(defun agent-ide-renderer--usage-total (usage)
  "Return total token usage block from USAGE."
  (or (map-elt usage 'total)
      (map-elt usage 'totalUsage)
      usage))

(defun agent-ide-renderer--usage-last (usage)
  "Return last turn token usage block from USAGE."
  (or (map-elt usage 'last)
      (map-elt usage 'lastUsage)
      (map-elt usage 'turn)
      (map-elt usage 'turnUsage)
      usage))

(defun agent-ide-renderer--token-total (usage-block)
  "Return total token count from USAGE-BLOCK."
  (agent-ide-renderer--map-elt-any
   usage-block '(totalTokens total tokens inputOutputTokens)))

(defun agent-ide-renderer--input-tokens (usage-block)
  "Return input token count from USAGE-BLOCK."
  (agent-ide-renderer--map-elt-any
   usage-block '(inputTokens input promptTokens prompt)))

(defun agent-ide-renderer--output-tokens (usage-block)
  "Return output token count from USAGE-BLOCK."
  (agent-ide-renderer--map-elt-any
   usage-block '(outputTokens output completionTokens completion)))

(defun agent-ide-renderer--context-used (usage)
  "Return tokens currently in context from USAGE.
Prefers ACP `usage_update' fields (`used'), then legacy total-token blocks."
  (or (agent-ide-renderer--map-elt-any usage '(used))
      (let ((total (agent-ide-renderer--usage-total usage)))
        (and total (agent-ide-renderer--token-total total)))))

(defun agent-ide-renderer--context-window (usage)
  "Return context window size from USAGE.
Prefers ACP `usage_update' `size', then legacy context-window fields."
  (agent-ide-renderer--map-elt-any
   usage '(size modelContextWindow contextWindow maxContextTokens maxInputTokens)))

(defun agent-ide-renderer--context-label (usage)
  "Return remaining context percentage for USAGE, if its size is known."
  (when usage
    (let ((used (agent-ide-renderer--context-used usage))
          (window (agent-ide-renderer--context-window usage)))
      (when (and (numberp used) (>= used 0)
                 (numberp window) (> window 0))
        (propertize
         (format "context left: %.0f%%"
                 (* 100.0 (max 0.0 (- 1.0 (/ (float used) window)))))
         'help-echo (format "%s / %s tokens remaining"
                            (agent-ide-renderer--compact-number (max 0 (- window used)))
                            (agent-ide-renderer--compact-number window)))))))

(defun agent-ide-renderer--last-usage-label (usage)
  "Return last turn token usage label for USAGE."
  (when usage
    (let* ((last (agent-ide-renderer--usage-last usage))
           (input (and last (agent-ide-renderer--input-tokens last)))
           (output (and last (agent-ide-renderer--output-tokens last)))
           (total (and last (agent-ide-renderer--token-total last))))
      (cond
       ((or input output)
        (format "Last: in %s out %s"
                (or (agent-ide-renderer--compact-number input) "?")
                (or (agent-ide-renderer--compact-number output) "?")))
       (total
        (format "Last: %s"
                (agent-ide-renderer--compact-number total)))))))

(defun agent-ide-renderer--header-summary (session)
  "Return header summary text for SESSION."
  (let* ((backend (agent-ide--session-backend session))
         (model-label (agent-ide-renderer--model-label session))
         (usage (or (agent-ide--session-metadata-get session :context-usage)
                    (agent-ide-session-usage session)))
         (context-str
          (agent-ide-renderer--context-label usage))
         (dir (abbreviate-file-name
               (or (agent-ide-session-directory session)
                   default-directory)))
         (sep (propertize " · " 'face 'agent-ide-header-separator-face))
         (parts nil))
    (when backend
      (push (propertize backend 'face 'agent-ide-header-model-face) parts))
    (when model-label
      (push (propertize model-label 'face 'agent-ide-header-model-face) parts))
    (when dir
      (push (propertize dir 'face 'agent-ide-header-dir-face) parts))
    (when context-str
      (push (propertize context-str 'face 'agent-ide-header-context-face) parts))
    (if parts
        (string-join (nreverse parts) sep)
      (propertize "Agent" 'face 'agent-ide-header-model-face))))

(defun agent-ide-renderer--header-icon-file ()
  "Return the Agent IDE icon asset file, when available."
  (let ((file (expand-file-name
               "assets/agent-ide-icon.png"
               agent-ide-renderer--directory)))
    (and (file-readable-p file) file)))

(defun agent-ide-renderer--header-icon-image ()
  "Return the cached PNG specification for the current rotation frame."
  (when (and (display-images-p)
             (image-type-available-p 'png))
    (unless (and (vectorp agent-ide-renderer--header-icon-images)
                 (= (length agent-ide-renderer--header-icon-images) 4))
      (setq agent-ide-renderer--header-icon-images (make-vector 4 nil)))
    (let* ((index (mod agent-ide-renderer--header-icon-frame 4))
           (cached (aref agent-ide-renderer--header-icon-images index)))
      (or cached
          (when-let* ((file (agent-ide-renderer--header-icon-file)))
            (let ((image (create-image
                          file 'png nil
                          :height 16
                          :ascent 'center
                          :rotation (* index 90))))
              (aset agent-ide-renderer--header-icon-images index image)
              image))))))

(defun agent-ide-renderer--header-icon-string ()
  "Return the animated Agent IDE icon as a display string.
Use a compact text fallback in terminals and builds without PNG support."
  (if-let* ((image (agent-ide-renderer--header-icon-image)))
      (propertize " " 'display image 'help-echo "Agent IDE")
    (propertize "A" 'face 'agent-ide-header-icon-face 'help-echo "Agent IDE")))

(defun agent-ide-renderer--header-line-content (session)
  "Return the complete header line content for SESSION."
  (concat (agent-ide-renderer--header-icon-string)
          " "
          (agent-ide-renderer--header-summary session)))

(defun agent-ide-renderer--set-header-line (session &optional refresh-summary)
  "Set or clear SESSION's header line using the current icon animation frame."
  (when-let* ((buffer (agent-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (if agent-ide-show-header-line
            (progn
              (when (or refresh-summary
                        (not (agent-ide--session-metadata-get session :header-summary)))
                (agent-ide--session-metadata-put
                 session :header-summary (agent-ide-renderer--header-summary session)))
              (setq header-line-format
                    ;; Escape mode-line syntax while retaining faces and tooltips.
                    (replace-regexp-in-string
                     "%" (lambda (match) (concat match match))
                     (concat " " (agent-ide-renderer--header-icon-string) " "
                             (agent-ide--session-metadata-get session :header-summary))
                     t t)))
          (setq header-line-format nil))
        (force-mode-line-update)))))

(defun agent-ide-renderer--stop-header-icon-animation ()
  "Stop the shared session header icon animation timer."
  (when (timerp agent-ide-renderer--header-icon-timer)
    (cancel-timer agent-ide-renderer--header-icon-timer))
  (setq agent-ide-renderer--header-icon-timer nil))

(defun agent-ide-renderer--advance-header-icon ()
  "Advance the icon in visible session headers, stopping when all are hidden."
  (if (not agent-ide-show-header-line)
      (agent-ide-renderer--stop-header-icon-animation)
    (setq agent-ide-renderer--header-icon-frame
          (mod (1+ agent-ide-renderer--header-icon-frame) 4))
    (let ((has-live-session nil))
      (dolist (session agent-ide--sessions)
        (when (and (agent-ide--session-live-p session)
                   (get-buffer-window (agent-ide-session-buffer session) t))
          (setq has-live-session t)
          (agent-ide-renderer--set-header-line session)))
      (unless has-live-session
        (agent-ide-renderer--stop-header-icon-animation)))))

(defun agent-ide-renderer--ensure-header-icon-animation ()
  "Start the shared session header icon animation timer when appropriate."
  (if (and agent-ide-show-header-line
           (display-images-p)
           (seq-some (lambda (session)
                       (and (agent-ide--session-live-p session)
                            (get-buffer-window (agent-ide-session-buffer session) t)))
                     agent-ide--sessions)
           (numberp agent-ide-header-icon-animation-interval)
           (> agent-ide-header-icon-animation-interval 0))
      (unless (timerp agent-ide-renderer--header-icon-timer)
        (setq agent-ide-renderer--header-icon-timer
              (run-at-time agent-ide-header-icon-animation-interval
                           agent-ide-header-icon-animation-interval
                           #'agent-ide-renderer--advance-header-icon)))
    (agent-ide-renderer--stop-header-icon-animation)))

(defun agent-ide-renderer-refresh-all-headers ()
  "Apply `agent-ide-show-header-line' to all live session buffers."
  (dolist (session agent-ide--sessions)
    (when (agent-ide--session-live-p session)
      (agent-ide-renderer--set-header-line session t)))
  (agent-ide-renderer--ensure-header-icon-animation))

(add-hook 'window-configuration-change-hook
          #'agent-ide-renderer--ensure-header-icon-animation)

(defun agent-ide-renderer-update-header (session)
  "Update SESSION header line."
  (when-let* ((buffer (agent-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (agent-ide-renderer--set-header-line session t)
      (with-current-buffer buffer
        (agent-ide-renderer-refresh-placeholder session))
      (agent-ide-renderer--ensure-header-icon-animation)
      (agent-ide--notify-sessions-changed))))

(defun agent-ide-renderer-initialize-buffer (session)
  "Initialize SESSION transcript buffer."
  (with-current-buffer (agent-ide-session-buffer session)
    (agent-ide--session-metadata-put session :active-tool-group nil)
    (agent-ide--session-metadata-put session :tool-groups nil)
    (agent-ide-table-cleanup)
    (agent-ide-renderer--writable
      (erase-buffer)
      (let ((start (point)))
        (insert (format "Agent IDE\n%s\n\n"
                        (abbreviate-file-name
                         (agent-ide-session-directory session))))
        (add-text-properties start (point) '(face agent-ide-header-face))
        (agent-ide-renderer--freeze-region start (point))))
    (agent-ide-renderer-update-header session)))

(defun agent-ide-renderer-append-status (session text)
  "Append status TEXT to SESSION."
  (agent-ide-renderer--with-insertion-point
   session
   (lambda ()
     (agent-ide-renderer--insert-read-only
      (format "%s\n" text)
      'face 'agent-ide-muted-face))))

(defun agent-ide-renderer-append-error (session text)
  "Append error TEXT to SESSION."
  (agent-ide-renderer--with-insertion-point
   session
   (lambda ()
     (agent-ide-renderer--insert-read-only
      (format "\nError: %s\n" text)
      'face 'error))))

(defun agent-ide-renderer-create-prompt (session &optional separate-output-p)
  "Create a fresh editable prompt for SESSION."
  (with-current-buffer (agent-ide-session-buffer session)
    (agent-ide-renderer--writable
      (goto-char (point-max))
      (unless (bolp)
        (insert "\n"))
      (agent-ide--session-metadata-put
       session :active-input-boundary-marker nil)
      (let ((active-boundary nil)
            (display-start nil)
            (prompt-start nil))
        (when separate-output-p
          ;; Keep this fixed while creating the prompt.  After the prompt exists,
          ;; switch it to insertion-type t so tool/message chunks append in
          ;; arrival order above the active input box.
          (setq active-boundary (copy-marker (point) nil))
          (insert "\n"))
        (setq prompt-start (copy-marker (point) nil))
        (agent-ide-renderer--insert-read-only "> " 'face 'agent-ide-prompt-face)
        (let ((input-start (copy-marker (point) nil))
              (input-end-pos nil)
              (input-end nil))
          (setq input-end-pos (marker-position input-start))
          (agent-ide-renderer--insert-input-padding "\n\n")
          (setq input-end (copy-marker input-end-pos t))
          (setq display-start (copy-marker (marker-position prompt-start) nil))
          (goto-char prompt-start)
          (agent-ide-renderer--insert-input-padding "\n")
          (set-marker prompt-start (point))
          (goto-char (point-max))
          (when-let* ((old-overlay (agent-ide-session-input-overlay session)))
            (delete-overlay old-overlay))
          (setf (agent-ide-session-input-overlay session) nil)
          (agent-ide--session-metadata-put
           ;; Keep this marker before output inserted at the prompt boundary, so
           ;; streaming text never becomes part of the input padding block.
           session :input-display-start-marker (copy-marker display-start nil))
          (when active-boundary
            (set-marker-insertion-type active-boundary t)
            (agent-ide--session-metadata-put
             session :active-input-boundary-marker active-boundary))
          (setf (agent-ide-session-input-prompt-start-marker session)
                (copy-marker (marker-position prompt-start) t))
          (setf (agent-ide-session-input-start-marker session)
                ;; Keep the marker before text inserted at the prompt.
                (copy-marker (marker-position input-start) nil))
          (setf (agent-ide-session-input-end-marker session)
                input-end)
          (agent-ide-renderer-make-input-editable session)
          (agent-ide-renderer-style-input-region session)
          (let ((overlay (make-overlay (marker-position input-start)
                                       (point-max)
                                       (current-buffer)
                                       nil
                                       t)))
            (overlay-put overlay 'face 'agent-ide-user-prompt-face)
            (overlay-put overlay 'field 'agent-ide-active-input)
            (overlay-put overlay 'read-only nil)
            (setf (agent-ide-session-input-overlay session) overlay))
          (agent-ide-renderer-refresh-placeholder session)
          (when (fboundp 'agent-ide-attachment-refresh) (agent-ide-attachment-refresh session))
          (when (fboundp 'agent-ide-queue-refresh) (agent-ide-queue-refresh session))
          (agent-ide-renderer-refresh-activity-bar session)
          (goto-char input-end)
          (agent-ide-renderer-follow-input session))))))

(defun agent-ide-renderer--placeholder-text (session)
  "Return placeholder text for SESSION."
  (let ((status (downcase (or (agent-ide-session-status session) ""))))
    (or (alist-get status agent-ide-status-placeholder-text-alist nil nil #'string=)
        (if (member status '("running" "working"))
            (if agent-ide-activity-bar-enable
                agent-ide-queue-placeholder-text
              agent-ide-running-placeholder-text)
          agent-ide-prompt-placeholder-text))))

(defconst agent-ide-renderer--placeholder-ellipsis-frames
  '("." ".." "..." "")
  "Display frames for animated busy prompt placeholders.")

(defun agent-ide-renderer--placeholder-animation-enabled-p ()
  "Return non-nil when busy prompt placeholder animation is enabled."
  (and (numberp agent-ide-placeholder-ellipsis-animation-interval)
       (> agent-ide-placeholder-ellipsis-animation-interval 0)))

(defun agent-ide-renderer--placeholder-busy-p (session)
  "Return non-nil when SESSION placeholder represents active work."
  (member (downcase (or (agent-ide-session-status session) ""))
          '("running" "working")))

(defun agent-ide-renderer--placeholder-animated-text (session text)
  "Return TEXT with its trailing ellipsis frame applied for SESSION."
  (if-let* ((frame (and (agent-ide-renderer--placeholder-busy-p session)
                        (string-suffix-p "..." text)
                        (agent-ide--session-metadata-get
                         session :input-placeholder-ellipsis-frame))))
      (concat (substring text 0 -3)
              (nth (mod frame
                        (length agent-ide-renderer--placeholder-ellipsis-frames))
                   agent-ide-renderer--placeholder-ellipsis-frames))
    text))

(defun agent-ide-renderer--placeholder-display-string (session)
  "Return propertized placeholder display string for SESSION."
  (let ((text (propertize
               (agent-ide-renderer--placeholder-animated-text
                session
                (agent-ide-renderer--placeholder-text session))
               'face
               'agent-ide-prompt-placeholder-face)))
    (unless (string-empty-p text)
      (add-text-properties 0 1 '(cursor t) text))
    text))

(defun agent-ide-renderer--input-empty-p (session)
  "Return non-nil if SESSION prompt is empty."
  (with-current-buffer (agent-ide-session-buffer session)
    (let ((start (agent-ide-session-input-start-marker session))
          (end (agent-ide-session-input-end-marker session)))
      (or (not (and start end (marker-buffer start) (marker-buffer end)))
          (save-excursion
            (goto-char start)
            (skip-chars-forward " \t\n\r" end)
            (= (point) end))))))

(defun agent-ide-renderer--placeholder-visible-p (session)
  "Return non-nil when SESSION placeholder should be visible."
  (and (agent-ide-renderer-input-active-p session)
       (agent-ide-renderer--input-empty-p session)))

(defun agent-ide-renderer--placeholder-should-animate-p (session)
  "Return non-nil when SESSION visible placeholder should animate."
  (let ((buffer (agent-ide-session-buffer session)))
    (and (buffer-live-p buffer)
         (get-buffer-window-list buffer nil t)
         (not agent-ide-activity-bar-enable)
         (agent-ide-renderer--placeholder-animation-enabled-p)
         (agent-ide-renderer--placeholder-visible-p session)
         (agent-ide-renderer--placeholder-busy-p session)
         (string-suffix-p "..."
                          (agent-ide-renderer--placeholder-text session)))))

(defun agent-ide-renderer--stop-placeholder-animation (session)
  "Stop SESSION placeholder animation timer, if any."
  (when-let* ((timer (agent-ide--session-metadata-get
                      session :input-placeholder-animation-timer)))
    (when (timerp timer)
      (cancel-timer timer)))
  (agent-ide--session-metadata-put
   session :input-placeholder-animation-timer nil)
  (agent-ide--session-metadata-put
   session :input-placeholder-ellipsis-frame nil))

(defun agent-ide-renderer--advance-placeholder-animation (session)
  "Advance SESSION busy placeholder by one frame."
  (if (agent-ide-renderer--placeholder-should-animate-p session)
      (progn
        (agent-ide--session-metadata-put
         session
         :input-placeholder-ellipsis-frame
         (if-let* ((frame (agent-ide--session-metadata-get
                           session :input-placeholder-ellipsis-frame)))
             (mod (1+ frame)
                  (length agent-ide-renderer--placeholder-ellipsis-frames))
           0))
        (agent-ide-renderer-refresh-placeholder session))
    (agent-ide-renderer--stop-placeholder-animation session)))

(defun agent-ide-renderer--ensure-placeholder-animation (session)
  "Ensure SESSION has a live placeholder animation timer when needed."
  (if (agent-ide-renderer--placeholder-should-animate-p session)
      (unless (timerp (agent-ide--session-metadata-get
                       session :input-placeholder-animation-timer))
        (agent-ide--session-metadata-put
         session
         :input-placeholder-animation-timer
         (run-at-time
          agent-ide-placeholder-ellipsis-animation-interval
          agent-ide-placeholder-ellipsis-animation-interval
          #'agent-ide-renderer--advance-placeholder-animation
          session)))
    (agent-ide-renderer--stop-placeholder-animation session)))

(defun agent-ide-renderer--ensure-placeholder-overlay (session)
  "Ensure SESSION has a placeholder overlay at input start."
  (let* ((buffer (agent-ide-session-buffer session))
         (marker (agent-ide-session-input-start-marker session))
         (overlay (agent-ide--session-metadata-get session :input-placeholder-overlay)))
    (unless (and (overlayp overlay) (overlay-buffer overlay))
      (setq overlay nil))
    (when (and (buffer-live-p buffer)
               (markerp marker)
               (eq (marker-buffer marker) buffer)
               (not overlay))
      (setq overlay (make-overlay (marker-position marker)
                                  (marker-position marker)
                                  buffer nil t))
      (overlay-put overlay 'agent-ide-placeholder t)
      (agent-ide--session-metadata-put session :input-placeholder-overlay overlay))
    (when (and overlay
               (buffer-live-p buffer)
               (markerp marker)
               (eq (marker-buffer marker) buffer))
      (move-overlay overlay
                    (marker-position marker)
                    (marker-position marker)
                    buffer))
    overlay))

(defun agent-ide-renderer-refresh-placeholder (&optional session)
  "Refresh prompt placeholder for SESSION."
  (setq session (or session (agent-ide--session-for-buffer)))
  (when (and session (agent-ide-renderer-input-active-p session))
    (agent-ide-renderer--ensure-placeholder-animation session)
    (let ((overlay (agent-ide-renderer--ensure-placeholder-overlay session)))
      (when (overlayp overlay)
        (overlay-put
         overlay
         'after-string
         (and (agent-ide-renderer--placeholder-visible-p session)
              (agent-ide-renderer--placeholder-display-string session)))))))

;;; Live execution activity bar

(defun agent-ide-renderer--activity-busy-p (session)
  "Return non-nil when SESSION should show the live execution activity bar."
  (and agent-ide-activity-bar-enable
       (agent-ide--session-live-p session)
       (member (downcase (or (agent-ide-session-status session) ""))
               '("running" "working" "interrupting"
                 "initializing" "creating-session" "forking" "resuming"))))

(defun agent-ide-renderer--activity-spinner-glyph ()
  "Return the current spinner glyph for the live activity bar."
  (let* ((frames (if (and (display-graphic-p) (char-displayable-p ?⠋))
                     agent-ide-renderer--spinner-frames
                   agent-ide-renderer--ascii-spinner-frames)))
    (aref frames (mod agent-ide-renderer--activity-frame (length frames)))))

(defun agent-ide-renderer--activity-active-tool (session)
  "Return (TITLE . STARTED-AT) for SESSION's latest running tool, or nil."
  (let ((best nil)
        (best-pos -1))
    (maphash
     (lambda (_key record)
       (unless (plist-get record :permission)
         (when (eq (agent-ide-renderer--status-kind (plist-get record :status))
                   'running)
           (let* ((end (plist-get record :end))
                  (pos (and (markerp end) (marker-position end))))
             (when (or (null best) (and pos (> pos best-pos)))
               (setq best (cons (plist-get record :title)
                                (plist-get record :started-at))
                     best-pos (or pos best-pos)))))))
     (agent-ide-renderer-active-tools session))
    best))

(defun agent-ide-renderer--activity-pending-approval (session)
  "Return title of SESSION's newest pending approval or question, or nil."
  (or (when-let* ((perm (agent-ide-renderer-pending-permission session)))
        (or (plist-get (cdr perm) :title) "Approval required"))
      (when-let* ((forms (agent-ide--session-metadata-get session :elicitations))
                  ((> (hash-table-count forms) 0)))
        "Question awaiting answer")))

(defun agent-ide-renderer--activity-button (label face help fn)
  "Return a lightweight clickable control inside the activity line."
  (let ((map (make-sparse-keymap))
        (handler (lambda (&optional _event)
                   (interactive)
                   (funcall fn))))
    (define-key map [mouse-1] handler)
    (define-key map [mouse-2] handler)
    (propertize label
                'face face
                'mouse-face 'highlight
                'pointer 'hand
                'keymap map
                'follow-link t
                'help-echo help)))

(defun agent-ide-renderer--activity-separator ()
  "Return a subtle full-width horizontal hairline below the activity line."
  (concat (if (display-graphic-p)
              (propertize " "
                          'display '(space :align-to (- right 1))
                          'face 'agent-ide-hrule-face)
            (propertize (make-string 36 ?─) 'face 'agent-ide-card-meta-face))
          (propertize "\n" 'face '(:height 0.45))))

(defun agent-ide-renderer--activity-bar-string (session)
  "Format the minimal transparent live activity line for SESSION."
  (let* ((status (downcase (or (agent-ide-session-status session) "")))
         (approval (agent-ide-renderer--activity-pending-approval session))
         (active-tool (unless approval (agent-ide-renderer--activity-active-tool session)))
         (stream-kind (agent-ide-session-current-stream-kind session))
         (turn-start (agent-ide--session-metadata-get session :turn-start-time))
         (elapsed (when (numberp turn-start)
                    (agent-ide-renderer--format-duration
                     (max 0.1 (- (float-time) turn-start)))))
         (steps (or (agent-ide--session-metadata-get session :turn-tool-count) 0))
         (tone (cond
                ((or approval (equal status "interrupting")) 'ask)
                ((member status '("running" "working")) 'running)
                (t 'pending)))
         (spinner-face (pcase tone
                         ('ask 'agent-ide-card-bar-running-face)
                         ('running 'agent-ide-card-bar-done-face)
                         (_ 'font-lock-constant-face)))
         (spinner (propertize (agent-ide-renderer--activity-spinner-glyph)
                              'face spinner-face))
         (phase-text
          (cond
           (approval
            (let ((short (truncate-string-to-width approval 40 nil nil "…")))
              (format "Awaiting response · %s" short)))
           ((equal status "interrupting") "Interrupting…")
           ((equal status "initializing") "Initializing ACP…")
           ((equal status "creating-session") "Creating session…")
           ((equal status "forking") "Forking session…")
           ((equal status "resuming") "Restoring session…")
           (active-tool
            (let* ((raw-title (or (car active-tool) "Tool"))
                   (title (if (string= raw-title "Ran command") "Running command" raw-title))
                   (short (truncate-string-to-width title 44 nil nil "…")))
              (format "Running · %s" short)))
           ((eq stream-kind 'thought) "Thinking…")
           ((eq stream-kind 'message) "Writing…")
           (t "Working…")))
         (phase (propertize phase-text
                            'face (if (eq tone 'ask)
                                      'agent-ide-card-bar-running-face
                                    'agent-ide-card-meta-face)))
         (meta-parts
          (delq nil
                (list (when (> steps 0)
                        (format "%d %s" steps (if (= steps 1) "step" "steps")))
                      elapsed)))
         (meta (when meta-parts
                 (propertize (concat " · " (string-join meta-parts " · "))
                             'face 'agent-ide-card-meta-face)))
         (action
          (cond
           (approval
            (agent-ide-renderer--activity-button
             "[C-c C-a allow]"
             'agent-ide-card-bar-running-face
             "Approve pending permission (C-c C-a)"
             (lambda ()
               (when (buffer-live-p (agent-ide-session-buffer session))
                 (with-current-buffer (agent-ide-session-buffer session)
                   (when (fboundp 'agent-ide-approve-permission)
                     (call-interactively #'agent-ide-approve-permission)))))))
           ((member status '("running" "working"))
            (agent-ide-renderer--activity-button
             "[C-c C-c stop]"
             'agent-ide-card-meta-face
             "Interrupt active turn (C-c C-c)"
             (lambda ()
               (when (buffer-live-p (agent-ide-session-buffer session))
                 (with-current-buffer (agent-ide-session-buffer session)
                   (when (fboundp 'agent-ide-interrupt)
                     (call-interactively #'agent-ide-interrupt))))))))))
    (let ((result (concat spinner " " phase (or meta "")
                          (when action (concat "  " action))
                          "\n"
                          (agent-ide-renderer--activity-separator))))
      ;; Explicitly paint with default buffer background so the overlay's
      ;; `before-string' does not inherit `agent-ide-user-prompt-face' from
      ;; the input padding character at the anchor position.
      (add-face-text-property 0 (length result) 'agent-ide-activity-bar-face 'append result)
      result)))

(defun agent-ide-renderer-clear-activity-bar (session)
  "Delete SESSION's live execution activity bar overlay, if any."
  (when-let* ((overlay (agent-ide--session-metadata-get session :activity-overlay)))
    (when (overlayp overlay)
      (delete-overlay overlay))
    (agent-ide--session-metadata-put session :activity-overlay nil)))

(defun agent-ide-renderer--activity-animation-needed-p ()
  "Return non-nil when any visible session needs activity spinner animation."
  (and agent-ide-activity-bar-enable
       (numberp agent-ide-activity-bar-interval)
       (> agent-ide-activity-bar-interval 0)
       (cl-some (lambda (session)
                  (and (agent-ide-renderer--activity-busy-p session)
                       (get-buffer-window (agent-ide-session-buffer session) t)))
                agent-ide--sessions)))

(defun agent-ide-renderer--stop-activity-animation ()
  "Stop the shared live activity spinner timer."
  (when (timerp agent-ide-renderer--activity-timer)
    (cancel-timer agent-ide-renderer--activity-timer))
  (setq agent-ide-renderer--activity-timer nil))

(defun agent-ide-renderer--advance-activity-spinner ()
  "Advance live activity bar spinner for visible busy sessions."
  (if (not (agent-ide-renderer--activity-animation-needed-p))
      (agent-ide-renderer--stop-activity-animation)
    (setq agent-ide-renderer--activity-frame
          (1+ agent-ide-renderer--activity-frame))
    (dolist (session agent-ide--sessions)
      (when (and (agent-ide-renderer--activity-busy-p session)
                 (get-buffer-window (agent-ide-session-buffer session) t))
        (agent-ide-renderer-refresh-activity-bar session t)))))

(defun agent-ide-renderer--ensure-activity-animation ()
  "Start or stop the shared live activity bar timer as needed."
  (if (agent-ide-renderer--activity-animation-needed-p)
      (unless (timerp agent-ide-renderer--activity-timer)
        (setq agent-ide-renderer--activity-timer
              (run-at-time agent-ide-activity-bar-interval
                           agent-ide-activity-bar-interval
                           #'agent-ide-renderer--advance-activity-spinner)))
    (agent-ide-renderer--stop-activity-animation)))

(add-hook 'window-configuration-change-hook
          #'agent-ide-renderer--ensure-activity-animation)

(defun agent-ide-renderer-refresh-activity-bar (&optional session skip-timer)
  "Refresh SESSION's live execution activity bar above the editable prompt.
When SKIP-TIMER is non-nil, do not re-evaluate the shared spinner timer."
  (setq session (or session (agent-ide--session-for-buffer)))
  (when (and (agent-ide-session-p session)
             (buffer-live-p (agent-ide-session-buffer session)))
    (with-current-buffer (agent-ide-session-buffer session)
      (if (not (and (agent-ide-renderer--activity-busy-p session)
                    (agent-ide-renderer-input-active-p session)))
          (agent-ide-renderer-clear-activity-bar session)
        (let* ((anchor (or (agent-ide--session-metadata-get
                            session :input-display-start-marker)
                           (agent-ide-session-input-prompt-start-marker session)))
               (pos (and (markerp anchor) (marker-buffer anchor)
                         (marker-position anchor)))
               (overlay (agent-ide--session-metadata-get session :activity-overlay)))
          (when pos
            (if (and (overlayp overlay)
                     (eq (overlay-buffer overlay) (current-buffer)))
                (move-overlay overlay pos pos (current-buffer))
              (setq overlay (make-overlay pos pos (current-buffer) t nil))
              (overlay-put overlay 'agent-ide-activity t)
              (overlay-put overlay 'priority 10)
              (agent-ide--session-metadata-put session :activity-overlay overlay))
            (overlay-put overlay 'before-string
                         (agent-ide-renderer--activity-bar-string session))))))
    (unless skip-timer
      (agent-ide-renderer--ensure-activity-animation))))

(defun agent-ide-renderer-input-active-p (session)
  "Return non-nil when SESSION has an active prompt."
  (let ((buffer (agent-ide-session-buffer session))
        (overlay (agent-ide-session-input-overlay session))
        (start (agent-ide-session-input-start-marker session))
        (end (agent-ide-session-input-end-marker session)))
    (and (buffer-live-p buffer)
         (overlayp overlay)
         (eq (overlay-buffer overlay) buffer)
         (markerp start)
         (markerp end)
         (eq (marker-buffer start) buffer)
         (eq (marker-buffer end) buffer))))

(defun agent-ide-renderer-current-input (session &optional verbatim)
  "Return SESSION current prompt text.
When VERBATIM is non-nil, preserve trailing whitespace for draft restoration."
  (with-current-buffer (agent-ide-session-buffer session)
    (let ((start (agent-ide-session-input-start-marker session))
          (end (agent-ide-session-input-end-marker session)))
      (if (and (markerp start) (marker-buffer start)
               (markerp end) (marker-buffer end))
          (funcall (if verbatim #'identity #'string-trim-right)
           (buffer-substring-no-properties
            (marker-position start)
            (marker-position end)))
        ""))))

(defun agent-ide-renderer-replace-current-input (session text)
  "Replace SESSION editable prompt contents with TEXT."
  (with-current-buffer (agent-ide-session-buffer session)
    (when (agent-ide-renderer-input-active-p session)
      (let* ((input-start (agent-ide-session-input-start-marker session))
             (input-end (agent-ide-session-input-end-marker session))
             (start-pos (marker-position input-start))
             (end-pos (marker-position input-end)))
        (agent-ide-renderer--writable
          (agent-ide-renderer-make-input-editable session)
          (delete-region start-pos end-pos)
          (goto-char start-pos)
          (insert text)
          (set-marker input-end (point))
          (agent-ide-renderer-style-input-region session)
          (agent-ide-renderer-refresh-placeholder session))))))

(defun agent-ide-renderer-freeze-current-input (session)
  "Freeze SESSION current input region."
  (agent-ide-renderer-finalize-tool-group session t)
  (with-current-buffer (agent-ide-session-buffer session)
    (agent-ide-renderer--stop-placeholder-animation session)
    (when-let* ((placeholder (agent-ide--session-metadata-get
                              session :input-placeholder-overlay)))
      (delete-overlay placeholder)
      (agent-ide--session-metadata-put session :input-placeholder-overlay nil))
    (when (fboundp 'agent-ide-queue-clear-overlay)
      (agent-ide-queue-clear-overlay session))
    (agent-ide-renderer-clear-activity-bar session)
    (when-let* ((overlay (agent-ide-session-input-overlay session)))
      (delete-overlay overlay))
    (setf (agent-ide-session-input-overlay session) nil)
    (agent-ide--session-metadata-put session :active-input-boundary-marker nil)
    (agent-ide--session-metadata-put session :input-display-start-marker nil)
    (when-let* ((prompt-start (agent-ide-session-input-prompt-start-marker session)))
      (agent-ide-renderer--writable
        (agent-ide-renderer--freeze-region (marker-position prompt-start) (point-max))
        (goto-char (point-max))
        (insert "\n")))
    (setf (agent-ide-session-input-prompt-start-marker session) nil)
    (setf (agent-ide-session-input-start-marker session) nil)
    (setf (agent-ide-session-input-end-marker session) nil)))

(defun agent-ide-renderer--stream-title (kind)
  "Return display title for stream KIND."
  (pcase kind
    ('thought "Thinking")
    ('message "Assistant")
    ('user "User")
    (_ "Agent")))

(defun agent-ide-renderer-append-stream-chunk (session kind text)
  "Append streaming TEXT of KIND to SESSION."
  (unless (string-empty-p (or text ""))
    (agent-ide-renderer--with-insertion-point
     session
     (lambda ()
       (unless (and (eq (agent-ide-session-current-stream-kind session) kind)
                    (markerp (agent-ide-session-current-stream-marker session))
                    (marker-buffer (agent-ide-session-current-stream-marker session)))
         (agent-ide-renderer-reset-stream session)
         (when (memq kind '(message user))
           (agent-ide-renderer-finalize-tool-group session (eq kind 'user)))
         (let* ((title (agent-ide-renderer--stream-title kind))
                (fold (and (eq kind 'thought)
                           (agent-ide-renderer--insert-foldable-block
                            title "" :collapsed t
                            :face 'agent-ide-card-meta-face
                            :key "thinking"
                            :card-kind 'running
                            :thinking t)))
                (marker (copy-marker
                         (if fold
                             (plist-get fold :body-start)
                           (progn
                             (agent-ide-renderer--insert-read-only
                              (format "\n%s\n\n" title)
                              'face 'agent-ide-header-face)
                             (point)))
                         t)))
           (when fold
             (agent-ide--session-metadata-put
              session :current-stream-overlay (plist-get fold :overlay))
             (agent-ide--session-metadata-put
              session :current-thought-button (plist-get fold :button))
             (agent-ide--session-metadata-put
              session :current-thought-block-start
              (copy-marker (plist-get fold :block-start) nil))
             (agent-ide--session-metadata-put
              session :current-thought-started-at (float-time)))
           (agent-ide--session-metadata-put
            session :current-stream-start-marker (copy-marker marker nil))
           (setf (agent-ide-session-current-stream-kind session) kind)
           (setf (agent-ide-session-current-stream-marker session) marker)
           (agent-ide-renderer-refresh-activity-bar session)))
       (goto-char (marker-position (agent-ide-session-current-stream-marker session)))
       (let ((start (point)))
         (insert text)
         (when (eq kind 'thought)
           (add-text-properties start (point) '(face agent-ide-muted-face))
           (agent-ide-renderer--apply-card-style start (point) 'running))
         (unless (eq kind 'thought)
           (agent-ide-stream-queue
            (or (agent-ide--session-metadata-get session :stream-renderer)
                ;; Also adopt a reply already streaming when hot-reloaded.
                (agent-ide--session-metadata-put
                 session :stream-renderer
                 (agent-ide-stream-create
                  (agent-ide--session-metadata-get session :current-stream-start-marker)
                  #'agent-ide-renderer-render-markdown-region)))
            (point)))
         (when-let* ((overlay (and (eq kind 'thought)
                                   (agent-ide--session-metadata-get
                                    session :current-stream-overlay))))
           (move-overlay overlay
                         (overlay-start overlay)
                         (point)))
         (agent-ide-renderer--freeze-region start (point))
         (set-marker (agent-ide-session-current-stream-marker session) (point)))))))

(defun agent-ide-renderer--finalize-thought-stream (session)
  "Finalize active Thinking card heading and accent bar for SESSION."
  (when (eq (agent-ide-session-current-stream-kind session) 'thought)
    (let ((buffer (agent-ide-session-buffer session))
          (button (agent-ide--session-metadata-get session :current-thought-button))
          (overlay (agent-ide--session-metadata-get session :current-stream-overlay))
          (block-start (agent-ide--session-metadata-get session :current-thought-block-start))
          (started-at (agent-ide--session-metadata-get session :current-thought-started-at)))
      (when (and (buffer-live-p buffer) (overlayp overlay) (overlay-buffer overlay))
        (with-current-buffer buffer
          (agent-ide-renderer--writable
            (let* ((start (overlay-start overlay))
                   (end (overlay-end overlay))
                   (text (string-trim (buffer-substring-no-properties start end)))
                   (lines (if (string-empty-p text) 0
                            (1+ (cl-count ?\n text))))
                   (duration (when (numberp started-at)
                               (- (float-time) started-at)))
                   (collapsed (overlay-get overlay 'invisible))
                   (bstart (and (markerp block-start) (marker-buffer block-start)
                                (marker-position block-start))))
              (when (and bstart (< bstart end))
                (put-text-property bstart end 'line-prefix
                                   (agent-ide-renderer--card-bar 'muted))
                (put-text-property bstart end 'wrap-prefix
                                   (agent-ide-renderer--card-wrap-prefix 'muted))
                (put-text-property bstart end 'agent-ide-card-kind 'muted)
                (agent-ide-renderer--record-tool-group-span session bstart end))
              (when (and button (button-start button))
                (button-put button 'agent-ide-thinking-meta
                            (list :streaming nil :duration duration :line-count lines))
                (agent-ide-renderer--apply-thinking-heading
                 button nil collapsed duration lines))))))
      (when (markerp block-start)
        (set-marker block-start nil))
      (agent-ide--session-metadata-put session :current-thought-button nil)
      (agent-ide--session-metadata-put session :current-thought-block-start nil)
      (agent-ide--session-metadata-put session :current-thought-started-at nil))))

(defun agent-ide-renderer-reset-stream (session)
  "Flush pending Markdown and reset SESSION stream grouping."
  (agent-ide-renderer--finalize-thought-stream session)
  (when-let* ((state (agent-ide--session-metadata-get session :stream-renderer)))
    (unwind-protect
        (agent-ide-stream-flush state t)
      (agent-ide-stream-dispose state)
      (agent-ide--session-metadata-put session :stream-renderer nil)))
  (setf (agent-ide-session-current-stream-kind session) nil)
  (setf (agent-ide-session-current-stream-marker session) nil)
  (agent-ide--session-metadata-put session :current-stream-overlay nil)
  (agent-ide--session-metadata-put session :current-stream-start-marker nil))

(defun agent-ide-renderer-finish-stream (session)
  "Terminate SESSION current stream cleanly before the prompt."
  (when-let* ((state (agent-ide--session-metadata-get session :stream-renderer)))
    (agent-ide-stream-flush state t))
  (when-let* ((marker (or (agent-ide--session-metadata-get
                           session :active-input-boundary-marker)
                          (agent-ide--session-metadata-get
                           session :input-display-start-marker)
                          (agent-ide-session-input-prompt-start-marker session)))
              ((marker-buffer marker)))
    (with-current-buffer (agent-ide-session-buffer session)
      (save-excursion
        (agent-ide-renderer--writable
          (goto-char (marker-position marker))
          (unless (or (bobp)
                      (save-excursion
                        (backward-char 1)
                        (looking-at-p "\n")))
            (insert "\n")
            (agent-ide-renderer--freeze-region (1- (point)) (point))))))
    (agent-ide--session-metadata-put session :active-input-boundary-marker nil)))

(defun agent-ide-renderer--tool-record (session key)
  "Return SESSION tool record for KEY."
  (gethash key (agent-ide-session-tool-calls session)))

(defun agent-ide-renderer--put-tool-record (session key record)
  "Store SESSION tool RECORD under KEY."
  (puthash key record (agent-ide-session-tool-calls session))
  (when-let* ((index (agent-ide--session-metadata-get session :active-tools))
              ((eq (car index) (agent-ide-session-tool-calls session))))
    (if (agent-ide-renderer--active-tool-p record)
        (puthash key record (cdr index))
      (remhash key (cdr index)))))

(defun agent-ide-renderer--active-tool-p (record)
  "Return non-nil for a pending permission or unfinished tool RECORD."
  (if (plist-get record :permission)
      (plist-get record :pending)
    (member (downcase (or (plist-get record :status) ""))
            '("pending" "in_progress" "in-progress" "running"))))

(defun agent-ide-renderer-active-tools (session)
  "Return SESSION's small index of active tools and pending permissions.
Lazily adopt existing records after hot reload or history replacement."
  (let* ((records (agent-ide-session-tool-calls session))
         (index (agent-ide--session-metadata-get session :active-tools)))
    (unless (eq (car index) records)
      (setq index (cons records (make-hash-table :test 'equal)))
      (maphash (lambda (key record)
                 (when (agent-ide-renderer--active-tool-p record)
                   (puthash key record (cdr index)))) records)
      (agent-ide--session-metadata-put session :active-tools index))
    (cdr index)))

(defun agent-ide-renderer--permission-option-label (option)
  "Return a Codex-style label for permission OPTION."
  (let* ((option-id (agent-ide-renderer--permission-option-id option))
         (label (or (map-elt option 'name)
                    (map-elt option 'title)
                    option-id
                    "select"))
         (downcase-label (downcase (format "%s" label))))
    (cond
     ((or (string= downcase-label "allow")
          (equal option-id "allow"))
      "accept")
     ((or (string-match-p "always" downcase-label)
          (equal option-id "alwaysAllow"))
      label)
     ((or (string= downcase-label "reject")
          (equal option-id "reject"))
      "decline")
     (t label))))

(defun agent-ide-renderer--permission-option-id (option)
  "Return OPTION's response identifier."
  (or (map-elt option 'optionId)
      (map-elt option 'id)
      (map-elt option 'kind)))

(defun agent-ide-renderer-pending-permission (session)
  "Return SESSION's newest pending permission as (KEY . RECORD)."
  (let (latest-key latest-record latest-sequence)
    (maphash
     (lambda (key record)
       (when (and (plist-get record :permission)
                  (plist-get record :pending)
                  (or (not latest-record)
                      (> (or (plist-get record :permission-sequence) 0)
                         latest-sequence)))
         (setq latest-key key
               latest-record record
               latest-sequence
               (or (plist-get record :permission-sequence) 0))))
     (agent-ide-renderer-active-tools session))
    (when latest-record
      (cons latest-key latest-record))))

(defun agent-ide-renderer-respond-permission (session key option-id)
  "Respond to SESSION permission KEY with OPTION-ID.
When OPTION-ID is nil, cancel the request.  Reject repeated responses."
  (let* ((record (agent-ide-renderer--tool-record session key))
         (respond-fn (plist-get record :respond-fn)))
    (unless (and (plist-get record :permission)
                 (plist-get record :pending)
                 (functionp respond-fn))
      (user-error "Permission request is no longer pending"))
    ;; Mark it first so a fast repeated key press cannot answer twice.  Restore
    ;; pending state if sending the response fails.
    (setq record (plist-put record :pending nil))
    (agent-ide-renderer--put-tool-record session key record)
    (condition-case err
        (funcall respond-fn option-id)
      (error
       (setq record (plist-put record :pending t))
       (agent-ide-renderer--put-tool-record session key record)
       (signal (car err) (cdr err))))))

(defun agent-ide-renderer--insert-approval-label (label)
  "Insert approval LABEL."
  (insert (propertize label 'face 'agent-ide-approval-label-face)))

(defun agent-ide-renderer--update-tool-status-in-place (session record status duration)
  "Update RECORD's visual heading icon, duration, and left accent bar in-place.
Does not alter buffer characters, open expanded outputs, overlays, or point."
  (let ((buffer (agent-ide-session-buffer session))
        (start-m (plist-get record :start))
        (end-m (plist-get record :end)))
    (when (and (buffer-live-p buffer)
               (markerp start-m) (markerp end-m)
               (eq (marker-buffer start-m) buffer)
               (eq (marker-buffer end-m) buffer))
      (with-current-buffer buffer
        (let* ((start (marker-position start-m))
               (end (marker-position end-m))
               (kind (agent-ide-renderer--status-kind status))
               (heading-pos (or (next-single-property-change start 'agent-ide-fold-button nil end)
                                start))
               (button (or (get-text-property start 'agent-ide-fold-button)
                           (and (< heading-pos end)
                                (get-text-property heading-pos 'agent-ide-fold-button))))
               (overlay (or (get-text-property start 'agent-ide-fold-overlay)
                            (and (< heading-pos end)
                                 (get-text-property heading-pos 'agent-ide-fold-overlay))))
               (collapsed (and (overlayp overlay) (overlay-get overlay 'invisible)))
               (card-start (if (and (< start end) (eq (char-after start) ?\n))
                               (1+ start)
                             start)))
          (agent-ide-renderer--writable
            (when (< card-start end)
              (let ((pos card-start))
                (while (< pos end)
                  (let* ((next (or (next-single-property-change pos 'face nil end) end))
                         (faces (get-text-property pos 'face))
                         (is-output (or (eq faces 'agent-ide-card-output-face)
                                        (and (listp faces)
                                             (memq 'agent-ide-card-output-face faces))))
                         (surface (if is-output 'agent-ide-card-output-face 'agent-ide-card-face)))
                    (put-text-property pos next 'line-prefix
                                       (agent-ide-renderer--card-bar kind surface))
                    (put-text-property pos next 'wrap-prefix
                                       (agent-ide-renderer--card-wrap-prefix kind surface))
                    (put-text-property pos next 'agent-ide-card-kind kind)
                    (setq pos next)))))
            (when (and button (button-start button) (button-get button 'agent-ide-tool-card))
              (let ((title (or (plist-get record :title) "Tool call")))
                (button-put button 'agent-ide-tool-meta
                            (list :title title :status status :duration duration))
                (agent-ide-renderer--apply-tool-heading
                 button title status duration collapsed)))))))))

(defun agent-ide-renderer-update-tool
    (session key title body &optional status style expanded-output collapsed)
  "Insert or update SESSION tool KEY, preserving unchanged display state.
TITLE, BODY and STATUS describe the tool.  STYLE defaults to a compact tool
block; `foldable' includes status in its heading.  EXPANDED-OUTPUT supplies
button contents and COLLAPSED hides the compact body."
  (let* ((record (agent-ide-renderer--tool-record session key))
         (live (and record
                    (markerp (plist-get record :start))
                    (markerp (plist-get record :end))
                    (eq (marker-buffer (plist-get record :start))
                        (agent-ide-session-buffer session))
                    (eq (marker-buffer (plist-get record :end))
                        (agent-ide-session-buffer session))))
         (now (float-time))
         (started-at (or (and record (plist-get record :started-at)) now))
         (finished-at
          (cond
           ((and record (plist-get record :finished-at))
            (plist-get record :finished-at))
           ((and status (agent-ide-renderer--terminal-status-p status)
                 (not (agent-ide--session-metadata-get session :replaying)))
            now)))
         (duration (when (and started-at finished-at)
                     (max 0.0 (- finished-at started-at)))))
    (when record
      (setq title (or title (plist-get record :title))
            body (if (or (null body) (string-empty-p (string-trim body)))
                     (plist-get record :body) body)
            expanded-output (or expanded-output (plist-get record :expanded-output))
            collapsed (or collapsed (plist-get record :collapsed))
            style (or style (plist-get record :style)))
      (when (and expanded-output (stringp body)
                 (not (string-empty-p (string-trim body)))
                 (not (string-match-p "\\[expand\\]" body)))
        (setq body (concat (string-trim-right body) " [expand]"))))
    (setq style (or style 'tool) body (or body ""))
    (if (and live (not (plist-get record :permission))
             (equal title (plist-get record :title))
             (equal body (plist-get record :body))
             (equal expanded-output (plist-get record :expanded-output))
             (eq style (plist-get record :style))
             (equal collapsed (plist-get record :collapsed))
             (or (not (eq style 'foldable))
                 (equal status (plist-get record :status))))
        ;; Status-only update in compact cards: update icon, duration, and left
        ;; bar in-place without rebuilding or closing expanded output.
        (unless (equal status (plist-get record :status))
          (setq record (plist-put record :status status))
          (when finished-at
            (setq record (plist-put record :finished-at finished-at)))
          (agent-ide-renderer--put-tool-record session key record)
          (agent-ide-renderer--update-tool-status-in-place
           session record status duration)
          (agent-ide-renderer-refresh-activity-bar session)
          (agent-ide--touch-session session)
          (agent-ide--notify-sessions-changed))
      (agent-ide-renderer-reset-stream session)
      (unless (or live (member key '("plan" "available-commands"))
                  (and record (plist-get record :permission))
                  (agent-ide--session-metadata-get session :replaying))
        (agent-ide--session-metadata-put
         session :turn-tool-count
         (1+ (or (agent-ide--session-metadata-get session :turn-tool-count) 0))))
      (with-current-buffer (agent-ide-session-buffer session)
        (let* ((insert-pos (agent-ide-renderer--insert-position session))
               (restore-point (agent-ide-renderer--input-point-marker session)))
          (agent-ide-renderer--maybe-save-transcript-position session insert-pos
            (agent-ide-renderer--writable
              (if live
                  (progn
                    (goto-char (plist-get record :start))
                    (agent-ide-renderer--delete-fold-overlays
                     (plist-get record :start) (plist-get record :end))
                    (agent-ide-renderer--delete-expanded-output-in-region
                     (plist-get record :start) (plist-get record :end))
                    (delete-region (plist-get record :start) (plist-get record :end)))
                (goto-char insert-pos)
                (setq record (list :start (copy-marker (point))
                                   :end (copy-marker (point)))))
              (let ((start (point)))
                (if (eq style 'foldable)
                    (agent-ide-renderer--insert-foldable-block
                     (or title "Tool call") body :status status :collapsed t
                     :face 'agent-ide-card-title-face :key key)
                  (agent-ide-renderer--insert-codex-tool-block
                   title body key collapsed expanded-output
                   (and (stringp expanded-output)
                        (not (string-empty-p (string-trim expanded-output)))
                        (string-match-p "\\[open diff\\]" body))
                   status duration))
                (set-marker (plist-get record :start) start)
                (set-marker (plist-get record :end) (point))
                (dolist (pair (list (cons :title title) (cons :body body)
                                   (cons :status status) (cons :style style)
                                   (cons :expanded-output expanded-output)
                                   (cons :collapsed collapsed)
                                   (cons :started-at started-at)
                                   (cons :finished-at finished-at)))
                  (setq record (plist-put record (car pair) (cdr pair))))
                (when (plist-get record :permission)
                  (setq record (plist-put record :pending nil))
                  (setq record (plist-put record :options nil))
                  (setq record (plist-put record :respond-fn nil)))
                (agent-ide-renderer--put-tool-record session key record)
                (let ((active (agent-ide--session-metadata-get session :active-tool-group)))
                  (when (and (not (plist-get record :permission))
                             (or (not live)
                                 (and active (member key (plist-get active :keys)))))
                    (agent-ide-renderer--record-tool-group-span
                     session start (point) key)))))
            (agent-ide-renderer--restore-input-point-marker restore-point))
          (agent-ide-renderer-refresh-activity-bar session)
          (agent-ide--touch-session session)
          (agent-ide--notify-sessions-changed))))))

(defun agent-ide-renderer-insert-permission
    (session key title body options respond-fn)
  "Render a permission request in SESSION as a warm tinted approval card.
KEY identifies the block.  TITLE and BODY are text.  OPTIONS are ACP
permission options.  RESPOND-FN receives the chosen option id."
  (agent-ide-renderer-reset-stream session)
  (agent-ide-renderer--clear-active-tool-group session)
  (with-current-buffer (agent-ide-session-buffer session)
    (let* ((insert-pos (agent-ide-renderer--insert-position session))
           (restore-point (agent-ide-renderer--input-point-marker session))
           (record (agent-ide-renderer--tool-record session key))
           (permission-sequence
            (1+ (or (agent-ide--session-metadata-get
                     session :permission-sequence)
                    0))))
      (agent-ide--session-metadata-put
       session :permission-sequence permission-sequence)
      (agent-ide-renderer--maybe-save-transcript-position session insert-pos
        (agent-ide-renderer--writable
          (when (and record
                     (markerp (plist-get record :start))
                     (markerp (plist-get record :end))
                     (marker-buffer (plist-get record :start)))
            (delete-region (marker-position (plist-get record :start))
                           (marker-position (plist-get record :end))))
          (goto-char insert-pos)
          (let ((start (point))
                card-start)
            (insert "\n")
            (setq card-start (point))
            (insert (propertize "[Approval required]"
                                'face 'agent-ide-approval-header-face
                                'display (propertize "⚠ Approval required"
                                                     'face '(agent-ide-approval-header-face
                                                             agent-ide-approval-card-face))))
            (insert "\n")
            (when (and body (not (string-empty-p (string-trim body))))
              (let ((command (or title body)))
                (agent-ide-renderer--insert-approval-label
                 "Run the following command?")
                (insert "\n")
                (insert "    ")
                (insert (propertize command 'face 'agent-ide-card-title-face))
                (insert "\n")
                (unless (string= (string-trim body) (string-trim command))
                  (insert (propertize (string-trim-right body)
                                      'face 'agent-ide-card-meta-face))
                  (insert "\n"))))
            (dolist (option (append options nil))
              (let* ((option-id
                      (agent-ide-renderer--permission-option-id option))
                     (label (agent-ide-renderer--permission-option-label
                             option)))
                (insert-text-button
                 (format "[%s]" label)
                 'follow-link t
                 'face 'agent-ide-card-action-face
                 'keymap agent-ide-action-button-map
                 'action (lambda (_button)
                           (agent-ide-renderer-respond-permission
                            session key option-id)))
                (insert "  ")))
            (insert-text-button
             "[cancel]"
             'follow-link t
             'face 'agent-ide-card-action-face
             'keymap agent-ide-action-button-map
             'action (lambda (_button)
                       (agent-ide-renderer-respond-permission
                        session key nil)))
            (insert "\n")
            (insert (propertize "C-c C-a allow · C-u C-c C-a always · C-c C-d decline · C-c C-p options\n"
                                'face 'agent-ide-card-meta-face))
            (agent-ide-renderer--apply-card-style
             card-start (point) 'running 'agent-ide-approval-card-face)
            (agent-ide-renderer--freeze-region start (point))
            (agent-ide-renderer--put-tool-record
             session key (list :start (copy-marker start nil)
                               :end (copy-marker (point) nil)
                               :permission t
                               :pending t
                               :permission-sequence permission-sequence
                               :options (append options nil)
                               :respond-fn respond-fn
                               :title (or title "Approval"))))))
      (agent-ide-renderer--restore-input-point-marker restore-point)
      (agent-ide-renderer--sync-following-window-points session)
      (agent-ide-renderer-refresh-activity-bar session)
      (agent-ide--touch-session session)
      (agent-ide--notify-sessions-changed)
      (message
       (concat "Approval required: C-c C-a allow; "
               "C-u C-c C-a always; C-c C-d decline; C-c C-p options")))))

(provide 'agent-ide-renderer)

;;; agent-ide-renderer.el ends here
