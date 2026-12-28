;;; agent-ide-menu.el --- Transient dispatch menu for Agent IDE -*- lexical-binding: t; -*-

;;; Commentary:

;; Native Emacs `transient' command hub for Agent IDE sessions.
;; Displays live session status (backend, model, mode, context %, queue,
;; pending approvals/questions) and organizes all common actions in one
;; discoverable popup (`C-,` globally, or `C-c ?' in session buffers, or
;; `M-x agent-ide-menu').

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'subr-x)
(require 'transient)
(require 'agent-ide-core)
(require 'agent-ide-config)
(require 'agent-ide-renderer)
(require 'agent-ide-attachment)
(require 'agent-ide-queue)

(declare-function agent-ide "agent-ide-session" (&optional new-session))
(declare-function agent-ide-new-session "agent-ide-session" (&optional directory backend))
(declare-function agent-ide-resume "agent-ide-session" (&optional all-projects))
(declare-function agent-ide-fork "agent-ide-session" (&optional choose-directory))
(declare-function agent-ide-restart "agent-ide-session" (&optional choose-backend))
(declare-function agent-ide-reconnect "agent-ide-session" ())
(declare-function agent-ide-switch-buffer "agent-ide-session" ())
(declare-function agent-ide-switch-project "agent-ide-project" (directory &optional new-session))
(declare-function agent-ide-submit "agent-ide-session" (&optional steer))
(declare-function agent-ide-interrupt "agent-ide-session" ())
(declare-function agent-ide-set-model "agent-ide-session" (model-id))
(declare-function agent-ide-yank-region "agent-ide-session" ())
(declare-function agent-ide--find-session-for-buffer "agent-ide-session" ())
(declare-function agent-ide-protocol-supports-fork-p "agent-ide-protocol" (session))
(declare-function agent-ide-sidebar "agent-ide-sidebar" ())
(declare-function agent-ide-tab-line-jump-attention "agent-ide-tab-line" ())
(declare-function agent-ide-inline "agent-ide-inline" ())
(declare-function agent-ide-approve-permission "agent-ide-session-mode" (&optional always))
(declare-function agent-ide-decline-permission "agent-ide-session-mode" ())
(declare-function agent-ide-select-permission-option "agent-ide-session-mode" ())
(declare-function agent-ide-answer-question "agent-ide-elicitation" ())
(declare-function agent-ide-mode-line-toggle "agent-ide-mode-line" ())
(declare-function agent-ide-preview-latex "agent-ide-latex" ())
(declare-function agent-ide-preview-media "agent-ide-media" ())
(declare-function agent-ide-table-refresh "agent-ide-table" (&optional force))
(declare-function agent-ide-toggle-all-tool-groups "agent-ide-renderer" ())
(declare-function agent-ide-reload-all "agent-ide-hotload" ())

(defvar agent-ide-mode-line-enable)
(defvar agent-ide-show-header-line)
(defvar agent-ide-activity-bar-enable)

(defvar agent-ide-menu--bound-global-key nil
  "Global key sequence currently bound to `agent-ide-menu'.")

(defun agent-ide-menu--apply-global-key (key)
  "Bind KEY in `global-map' to `agent-ide-menu', removing any prior binding."
  (when (and (stringp agent-ide-menu--bound-global-key)
             (eq (lookup-key global-map (kbd agent-ide-menu--bound-global-key))
                 #'agent-ide-menu))
    (define-key global-map (kbd agent-ide-menu--bound-global-key) nil))
  (setq agent-ide-menu--bound-global-key nil)
  (when (and (stringp key) (not (string-empty-p key)))
    (define-key global-map (kbd key) #'agent-ide-menu)
    (setq agent-ide-menu--bound-global-key key)))

;;;###autoload
(defcustom agent-ide-menu-global-key "C-,"
  "Global keybinding for `agent-ide-menu' in `kbd' syntax.
Set to nil to disable the global binding (the menu remains bound to
`C-,' and `C-c ?' inside Agent IDE session buffers)."
  :type '(choice (string :tag "Key sequence (kbd syntax)")
                 (const :tag "Disabled" nil))
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-menu--apply-global-key)
           (agent-ide-menu--apply-global-key val)))
  :group 'agent-ide)

;;; Session inspection helpers

(defun agent-ide-menu--session ()
  "Return the active or project Agent IDE session, or nil."
  (let ((session (or (agent-ide--session-for-buffer)
                     (and (fboundp 'agent-ide--find-session-for-buffer)
                          (agent-ide--find-session-for-buffer)))))
    (when (agent-ide--session-live-p session)
      session)))

(defun agent-ide-menu--in-session-p ()
  "Return non-nil when the current buffer is an Agent IDE session."
  (not (null (agent-ide--session-for-buffer))))

(defun agent-ide-menu--has-session-p ()
  "Return non-nil when a live Agent IDE session is available."
  (not (null (agent-ide-menu--session))))

(defun agent-ide-menu--busy-p ()
  "Return non-nil when the target session has an active turn."
  (when-let* ((session (agent-ide-menu--session)))
    (agent-ide-queue-busy-p session)))

(defun agent-ide-menu--has-queue-p ()
  "Return non-nil when the target session has queued prompts."
  (when-let* ((session (agent-ide-menu--session)))
    (> (agent-ide-queue-count session) 0)))

(defun agent-ide-menu--has-permission-p ()
  "Return non-nil when the target session has a pending permission request."
  (when-let* ((session (agent-ide-menu--session)))
    (not (null (agent-ide-renderer-pending-permission session)))))

(defun agent-ide-menu--has-question-p ()
  "Return non-nil when the target session has a pending structured question."
  (when-let* ((session (agent-ide-menu--session)))
    (when-let* ((forms (agent-ide--session-metadata-get session :elicitations)))
      (> (hash-table-count forms) 0))))

(defun agent-ide-menu--can-reconnect-p ()
  "Return non-nil when the target session can be reconnected."
  (when-let* ((session (agent-ide-menu--session)))
    (and (agent-ide-session-acp-session-id session)
         (member (agent-ide-session-status session)
                 '(nil "idle" "disconnected" "failed")))))

(defun agent-ide-menu--can-fork-p ()
  "Return non-nil when the target session can be forked."
  (when-let* ((session (agent-ide-menu--session)))
    (and (agent-ide-session-acp-session-id session)
         (or (not (agent-ide-session-initialized session))
             (agent-ide-protocol-supports-fork-p session)))))

(defun agent-ide-menu--mode-label (session)
  "Return current mode label for SESSION, or nil."
  (when session
    (or (when-let* ((cfg (agent-ide-config-category session "mode")))
          (agent-ide-config-label cfg))
        (let ((modes (agent-ide-session-modes session)))
          (when (listp modes)
            (or (map-elt modes 'currentModeId)
                (map-elt modes 'current_mode_id)))))))

(defun agent-ide-menu--status-badge (session)
  "Return a propertized status label for SESSION."
  (cond
   ((agent-ide-menu--has-permission-p)
    (propertize "awaiting approval" 'face 'warning))
   ((agent-ide-menu--has-question-p)
    (propertize "awaiting answer" 'face 'warning))
   (t
    (let* ((raw (downcase (or (agent-ide-session-status session) "idle")))
           (face (pcase raw
                   ((or "running" "working") 'success)
                   ((or "failed" "disconnected") 'error)
                   ((or "starting" "initializing" "creating-session"
                        "resuming" "forking" "interrupting")
                    'font-lock-constant-face)
                   (_ 'shadow))))
      (propertize raw 'face face)))))

(defun agent-ide-menu--header ()
  "Build dynamic status header for `agent-ide-menu'."
  (agent-ide--cleanup-dead-sessions)
  (let ((session (agent-ide-menu--session))
        (total (length agent-ide--sessions))
        (sep (propertize " · " 'face 'shadow)))
    (if (not session)
        (concat (propertize "Agent IDE" 'face 'transient-heading)
                sep
                (propertize "No active session" 'face 'shadow))
      (let* ((title (or (agent-ide--session-title session)
                        (agent-ide--directory-name (agent-ide-session-directory session))))
             (backend (agent-ide--session-backend session))
             (model (agent-ide-renderer--model-label session))
             (mode (agent-ide-menu--mode-label session))
             (usage (or (agent-ide--session-metadata-get session :context-usage)
                        (agent-ide-session-usage session)))
             (context (agent-ide-renderer--context-label usage))
             (queued (agent-ide-queue-count session))
             (parts
              (delq nil
                    (list (propertize "Agent IDE" 'face 'transient-heading)
                          (when backend
                            (propertize backend 'face 'font-lock-constant-face))
                          (propertize title 'face 'bold)
                          (when model
                            (propertize model 'face 'agent-ide-header-model-face))
                          (when mode
                            (propertize mode 'face 'font-lock-type-face))
                          (agent-ide-menu--status-badge session)
                          (when context
                            (propertize context 'face 'agent-ide-header-context-face))
                          (when (> queued 0)
                            (propertize (format "%d queued" queued) 'face 'warning))
                          (when (> total 1)
                            (propertize (format "%d sessions" total) 'face 'shadow))))))
        (string-join parts sep)))))

;;; Dynamic item descriptions

(defun agent-ide-menu--toggle-tag (enabled)
  "Return a compact propertized [on]/[off] indicator for ENABLED."
  (if enabled
      (propertize "[on]" 'face 'success)
    (propertize "[off]" 'face 'shadow)))

(defun agent-ide-menu--desc-submit ()
  "Dynamic label for Submit / Enqueue."
  (if (agent-ide-menu--busy-p) "Enqueue prompt" "Submit prompt"))

(defun agent-ide-menu--desc-queue ()
  "Dynamic label for Manage queue."
  (let ((n (if-let* ((s (agent-ide-menu--session)))
               (agent-ide-queue-count s)
             0)))
    (if (> n 0)
        (format "Manage queue (%s)" (propertize (number-to-string n) 'face 'warning))
      "Manage queue")))

(defun agent-ide-menu--desc-approve ()
  "Dynamic label for Allow once."
  (if (agent-ide-menu--has-permission-p)
      (propertize "Allow once" 'face 'warning)
    "Allow once"))

(defun agent-ide-menu--desc-question ()
  "Dynamic label for Answer question."
  (if (agent-ide-menu--has-question-p)
      (propertize "Answer question" 'face 'warning)
    "Answer question"))

(defun agent-ide-menu--desc-model ()
  "Dynamic label for Model selector."
  (if-let* ((s (agent-ide-menu--session))
            (model (agent-ide-renderer--model-label s)))
      (format "Model (%s)" (propertize (truncate-string-to-width model 18 nil nil "…")
                                       'face 'agent-ide-header-model-face))
    "Model"))

(defun agent-ide-menu--desc-config ()
  "Dynamic label for Session config."
  (if-let* ((s (agent-ide-menu--session))
            (mode (agent-ide-menu--mode-label s)))
      (format "Config (%s)" (propertize mode 'face 'font-lock-constant-face))
    "Config"))

(defun agent-ide-menu--desc-mode-line ()
  "Dynamic label for Mode-line toggle."
  (format "Mode-line %s" (agent-ide-menu--toggle-tag
                          (bound-and-true-p agent-ide-mode-line-enable))))

(defun agent-ide-menu--desc-header-line ()
  "Dynamic label for Header-line toggle."
  (format "Header-line %s" (agent-ide-menu--toggle-tag
                            (bound-and-true-p agent-ide-show-header-line))))

(defun agent-ide-menu--desc-activity-bar ()
  "Dynamic label for Activity bar toggle."
  (format "Activity bar %s" (agent-ide-menu--toggle-tag
                             (bound-and-true-p agent-ide-activity-bar-enable))))

;;; Session-aware command wrappers (work from both session and project buffers)

(defmacro agent-ide-menu--with-session (&rest body)
  "Run BODY in the resolved live Agent IDE session buffer."
  (declare (indent 0) (debug t))
  `(let ((session (or (agent-ide-menu--session)
                      (user-error "No active Agent IDE session"))))
     (with-current-buffer (agent-ide-session-buffer session)
       ,@body)))

(defun agent-ide-menu-approve-once ()
  "Approve the newest pending permission request once."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-approve-permission nil)))

(defun agent-ide-menu-approve-always ()
  "Approve the newest pending permission request with always-allow."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-approve-permission t)))

(defun agent-ide-menu-decline ()
  "Decline the newest pending permission request."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-decline-permission)))

(defun agent-ide-menu-select-permission ()
  "Choose a response for the newest pending permission request."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-select-permission-option)))

(defun agent-ide-menu-answer-question ()
  "Open a pending structured question for review."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-answer-question)))

(defun agent-ide-menu-interrupt ()
  "Interrupt the active turn of the current or project session."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-interrupt)))

(defun agent-ide-menu-reconnect ()
  "Reconnect the current or project session."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-reconnect)))

(defun agent-ide-menu-restart ()
  "Restart the current or project session."
  (interactive)
  (agent-ide-menu--with-session
    (call-interactively #'agent-ide-restart)))

(defun agent-ide-menu-fork ()
  "Fork the current or project session into a new independent tab."
  (interactive)
  (agent-ide-menu--with-session
    (call-interactively #'agent-ide-fork)))

(defun agent-ide-menu-queue-manage ()
  "Manage queued prompts in the current or project session."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-queue-manage)))

(defun agent-ide-menu-queue-pop ()
  "Pop the last queued prompt back into the editable input box."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-queue-pop)))

(defun agent-ide-menu-queue-clear ()
  "Clear all queued prompts in the current or project session."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-queue-clear)))

(defun agent-ide-menu-toggle-header-line ()
  "Toggle `agent-ide-show-header-line' and refresh session headers."
  (interactive)
  (setq agent-ide-show-header-line (not (bound-and-true-p agent-ide-show-header-line)))
  (agent-ide-renderer-refresh-all-headers)
  (message "Agent IDE header line %s"
           (if agent-ide-show-header-line "enabled" "disabled")))

(defun agent-ide-menu-toggle-activity-bar ()
  "Toggle `agent-ide-activity-bar-enable' and refresh live sessions."
  (interactive)
  (setq agent-ide-activity-bar-enable
        (not (bound-and-true-p agent-ide-activity-bar-enable)))
  (dolist (session agent-ide--sessions)
    (when (agent-ide--session-live-p session)
      (agent-ide-renderer-refresh-activity-bar session)))
  (message "Agent IDE live activity bar %s"
           (if agent-ide-activity-bar-enable "enabled" "disabled")))

(defun agent-ide-menu-refresh-latex ()
  "Refresh LaTeX formula previews in the current or project session."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-preview-latex)))

(defun agent-ide-menu-refresh-media ()
  "Refresh inline media previews in the current or project session."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-preview-media)))

(defun agent-ide-menu-refresh-tables ()
  "Refresh rendered Markdown tables in the current or project session."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-table-refresh t)))

(defun agent-ide-menu-toggle-tool-groups ()
  "Collapse or expand all tool groups in the current or project session."
  (interactive)
  (agent-ide-menu--with-session
    (agent-ide-toggle-all-tool-groups)))

;;; Transient prefix definition

;;;###autoload (autoload 'agent-ide-menu "agent-ide-menu" nil t)
(transient-define-prefix agent-ide-menu ()
  "Quick command hub for Agent IDE."
  [:description agent-ide-menu--header
   ["Session"
    ("o" "Open / reuse" agent-ide)
    ("O" "Switch project" agent-ide-switch-project)
    ("n" "New session" agent-ide-new-session)
    ("F" "Fork session" agent-ide-menu-fork
     :inapt-if-not agent-ide-menu--can-fork-p)
    ("r" "Resume / history" agent-ide-resume)
    ("R" "Restart" agent-ide-menu-restart
     :inapt-if-not agent-ide-menu--has-session-p)
    ("c" "Reconnect" agent-ide-menu-reconnect
     :inapt-if-not agent-ide-menu--can-reconnect-p)
    ("b" "Switch buffer" agent-ide-switch-buffer
     :inapt-if-not agent-ide-menu--has-session-p)
    ("s" "Sidebar" agent-ide-sidebar)
    ("!" "Jump attention" agent-ide-tab-line-jump-attention
     :inapt-if-not agent-ide-menu--has-session-p)]
   ["Prompt & Queue"
    ("RET" agent-ide-submit
     :description agent-ide-menu--desc-submit
     :inapt-if-not agent-ide-menu--in-session-p)
    ("S" "Steer now" agent-ide-steer
     :inapt-if-not agent-ide-menu--in-session-p)
    ("k" "Interrupt" agent-ide-menu-interrupt
     :inapt-if-not agent-ide-menu--busy-p)
    ("q" agent-ide-menu-queue-manage
     :description agent-ide-menu--desc-queue
     :inapt-if-not agent-ide-menu--has-queue-p)
    ("p" "Pop queued" agent-ide-menu-queue-pop
     :inapt-if-not agent-ide-menu--has-queue-p)
    ("x" "Clear queue" agent-ide-menu-queue-clear
     :inapt-if-not agent-ide-menu--has-queue-p)
    ("y" "Yank region" agent-ide-yank-region)
    ("i" "Inline prompt" agent-ide-inline)
    ("f" "Attach image" agent-ide-attach-image
     :inapt-if-not agent-ide-menu--in-session-p)
    ("v" "Paste image" agent-ide-paste-image
     :inapt-if-not agent-ide-menu--in-session-p)]
   ["Control & View"
    ("a" agent-ide-menu-approve-once
     :description agent-ide-menu--desc-approve
     :inapt-if-not agent-ide-menu--has-permission-p)
    ("A" "Always allow" agent-ide-menu-approve-always
     :inapt-if-not agent-ide-menu--has-permission-p)
    ("d" "Decline" agent-ide-menu-decline
     :inapt-if-not agent-ide-menu--has-permission-p)
    ("P" "Pick option" agent-ide-menu-select-permission
     :inapt-if-not agent-ide-menu--has-permission-p)
    ("e" agent-ide-menu-answer-question
     :description agent-ide-menu--desc-question
     :inapt-if-not agent-ide-menu--has-question-p)
    ("m" agent-ide-set-model
     :description agent-ide-menu--desc-model
     :inapt-if-not agent-ide-menu--has-session-p)
    ("t" agent-ide-set-config
     :description agent-ide-menu--desc-config
     :inapt-if-not agent-ide-menu--has-session-p)
    ("M" agent-ide-mode-line-toggle
     :description agent-ide-menu--desc-mode-line)
    ("H" agent-ide-menu-toggle-header-line
     :description agent-ide-menu--desc-header-line)
    ("B" agent-ide-menu-toggle-activity-bar
     :description agent-ide-menu--desc-activity-bar)]]
  ["Refresh"
   :class transient-row
   ("L" "LaTeX" agent-ide-menu-refresh-latex
    :inapt-if-not agent-ide-menu--has-session-p)
   ("I" "Media" agent-ide-menu-refresh-media
    :inapt-if-not agent-ide-menu--has-session-p)
   ("T" "Tables" agent-ide-menu-refresh-tables
    :inapt-if-not agent-ide-menu--has-session-p)
   ("G" "Tool groups" agent-ide-menu-toggle-tool-groups
    :inapt-if-not agent-ide-menu--has-session-p)
   ("g" "Reload agent-ide" agent-ide-reload-all
    :if (lambda () (fboundp 'agent-ide-reload-all)))])

(agent-ide-menu--apply-global-key agent-ide-menu-global-key)

(provide 'agent-ide-menu)

;;; agent-ide-menu.el ends here
