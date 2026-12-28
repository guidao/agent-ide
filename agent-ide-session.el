;;; agent-ide-session.el --- Session creation and lifecycle -*- lexical-binding: t; -*-

;;; Commentary:

;; User commands and lifecycle management for Agent IDE sessions.

;;; Code:

(require 'acp)
(require 'cl-lib)
(require 'map)
(require 'subr-x)
(require 'agent-ide-core)
(require 'agent-ide-project)
(require 'agent-ide-history)
(require 'agent-ide-protocol)
(require 'agent-ide-renderer)
(require 'agent-ide-queue)
(require 'agent-ide-session-mode)
(require 'agent-ide-transcript)

(unless (boundp 'agent-ide-pre-submit-functions)
  (defvar agent-ide-pre-submit-functions nil))

(defvar agent-ide-command '("cursor-agent" "acp")
  "Command used to start the agent ACP backend.
The first element is the executable and the rest are arguments.")

(defvar agent-ide-backends nil
  "Named ACP backend configurations.
See `agent-ide-backends' in `agent-ide.el' for the format.")

(defvar agent-ide-default-backend nil
  "Default backend name from `agent-ide-backends'.")

(defvar agent-ide--last-backend nil
  "Name of the most recently chosen backend from `agent-ide-backends'.")

(defvar agent-ide-environment nil
  "Environment variables added when starting `agent-ide-command'.")

(defvar agent-ide-new-session-split nil
  "Window split direction for new sessions.
Allowed values are nil, `vertical', and `horizontal'.")

(defvar agent-ide-select-window-on-open t
  "Whether opening a Agent IDE buffer selects its window.")

(defvar agent-ide-yank-region-max-lines nil
  "Maximum lines included by `agent-ide-yank-region', or nil for no limit.")

(defun agent-ide--backend-name-string (name)
  "Normalize backend NAME (string or symbol) to a string."
  (cond
   ((stringp name) name)
   ((symbolp name) (symbol-name name))
   (t (user-error "Invalid backend name: %S" name))))

(defun agent-ide--backend-spec-plist (spec)
  "Convert backend SPEC (plist or command list) into a plist."
  (cond
   ((and (listp spec) (keywordp (car spec))) spec)
   ((and (listp spec) spec (cl-every #'stringp spec))
    (list :command spec))
   (t (user-error "Invalid backend specification: %S" spec))))

(defun agent-ide--normalize-backend (name spec)
  "Normalize backend NAME and SPEC into a resolved backend config plist."
  (let* ((name-str (agent-ide--backend-name-string name))
         (plist (agent-ide--backend-spec-plist spec))
         (command (plist-get plist :command)))
    (unless (and (listp command) command (cl-every #'stringp command))
      (user-error "Backend %s must define a non-empty :command list of strings" name-str))
    (append
     (list :backend name-str
           :command (copy-tree command)
           :environment (copy-tree (if (plist-member plist :environment)
                                       (plist-get plist :environment)
                                     agent-ide-environment))
           :mcp-servers (copy-tree (if (plist-member plist :mcp-servers)
                                       (plist-get plist :mcp-servers)
                                     agent-ide-mcp-servers)
                                   t))
     (when (plist-member plist :model)
       (list :model (plist-get plist :model)))
     (when (plist-member plist :default-config-options)
       (list :default-config-options
             (copy-tree (plist-get plist :default-config-options)))))))

(defun agent-ide--find-backend (name)
  "Return the resolved backend config for NAME in `agent-ide-backends'."
  (let* ((target (agent-ide--backend-name-string name))
         (entry (cl-find-if
                 (lambda (item)
                   (and (consp item)
                        (string= (agent-ide--backend-name-string (car item)) target)))
                 agent-ide-backends)))
    (unless entry
      (user-error "Unknown Agent IDE backend: %s" target))
    (agent-ide--normalize-backend (car entry) (cdr entry))))

(defun agent-ide--default-backend-config ()
  "Return the default resolved backend config.
Uses `agent-ide-backends' when non-nil, otherwise `agent-ide-command'."
  (if agent-ide-backends
      (if agent-ide-default-backend
          (agent-ide--find-backend agent-ide-default-backend)
        (agent-ide--normalize-backend (caar agent-ide-backends)
                                      (cdar agent-ide-backends)))
    (list :backend nil
          :command (copy-tree agent-ide-command)
          :environment (copy-tree agent-ide-environment)
          :mcp-servers (copy-tree agent-ide-mcp-servers t))))

(defun agent-ide--session-backend-config (session)
  "Return a resolved backend config plist extracted from SESSION metadata."
  (append
   (list :backend (agent-ide--session-backend session)
         :command (copy-tree (agent-ide--session-metadata-get session :command))
         :environment (copy-tree (agent-ide--session-metadata-get session :environment))
         :mcp-servers (copy-tree (agent-ide--session-metadata-get session :mcp-servers) t))
   (when (agent-ide--session-metadata-contains-p session :model)
     (list :model (agent-ide--session-metadata-get session :model)))
   (when (agent-ide--session-metadata-contains-p session :default-config-options)
     (list :default-config-options
           (copy-tree (agent-ide--session-metadata-get session :default-config-options))))))

(defun agent-ide--backend-command-summary (spec)
  "Return a display string summarizing the command in backend SPEC."
  (let* ((plist (ignore-errors (agent-ide--backend-spec-plist spec)))
         (command (plist-get plist :command)))
    (if (and (listp command) (cl-every #'stringp command))
        (string-join command " ")
      "")))

(defun agent-ide--read-backend (&optional prompt)
  "Prompt for a backend from `agent-ide-backends' when multiple are configured.
Return a resolved backend config plist.  When `agent-ide-backends' is
nil or has a single entry, return its resolved config without prompting."
  (cond
   ((null agent-ide-backends)
    (agent-ide--default-backend-config))
   ((null (cdr agent-ide-backends))
    (agent-ide--normalize-backend (caar agent-ide-backends)
                                  (cdar agent-ide-backends)))
   (t
    (let* ((rows (mapcar (lambda (entry)
                           (let ((name (agent-ide--backend-name-string (car entry))))
                             (cons name (agent-ide--backend-command-summary (cdr entry)))))
                         agent-ide-backends))
           (names (mapcar #'car rows))
           (max-width (apply #'max 0 (mapcar (lambda (n) (string-width n)) names)))
           (default (or (and agent-ide--last-backend
                             (member agent-ide--last-backend names)
                             agent-ide--last-backend)
                        (and agent-ide-default-backend
                             (let ((def (agent-ide--backend-name-string agent-ide-default-backend)))
                               (and (member def names) def)))
                        (car names)))
           (metadata
            `((category . agent-ide-backend)
              (display-sort-function . identity)
              (cycle-sort-function . identity)
              (annotation-function
               . ,(lambda (candidate)
                    (when-let* ((cmd (cdr (assoc candidate rows)))
                                ((not (string-empty-p cmd))))
                      (concat (make-string (+ 2 (max 0 (- max-width (string-width candidate)))) ?\s)
                              (propertize cmd 'face 'shadow)))))))
           (table (lambda (string predicate action)
                    (if (eq action 'metadata)
                        (cons 'metadata metadata)
                      (complete-with-action action names string predicate))))
           (choice (completing-read (format-prompt (or prompt "Agent backend") default)
                                    table nil t nil nil default)))
      (setq agent-ide--last-backend choice)
      (agent-ide--find-backend choice)))))

(defun agent-ide--resolve-backend (&optional backend prompt)
  "Resolve BACKEND into a normalized backend config plist.
BACKEND may be a resolved plist (containing `:command'), a backend name
string or symbol, t to prompt via `agent-ide--read-backend', or nil to
use the default backend configuration."
  (cond
   ((and (listp backend) (plist-member backend :command))
    backend)
   ((eq backend t)
    (agent-ide--read-backend prompt))
   ((or (stringp backend) (symbolp backend))
    (if backend
        (agent-ide--find-backend backend)
      (agent-ide--default-backend-config)))
   (t
    (user-error "Invalid backend: %S" backend))))

(defun agent-ide--make-client (session)
  "Create an ACP client for SESSION."
  (let ((command (or (agent-ide--session-metadata-get session :command)
                     agent-ide-command)))
    (unless command
      (error "`agent-ide-command' is empty"))
    (acp-make-client
     :context-buffer (agent-ide-session-buffer session)
     :command (car command)
     :command-params (cdr command)
     :environment-variables (agent-ide--session-metadata-get session :environment))))

(defun agent-ide--subscribe-client (session)
  "Subscribe SESSION to ACP client events."
  (let ((client (agent-ide-session-client session))
        (buffer (agent-ide-session-buffer session)))
    (acp-subscribe-to-notifications
     :client client
     :buffer buffer
     :on-notification (lambda (notification)
                        (when (eq client (agent-ide-session-client session))
                          (agent-ide-transcript-handle-notification
                           session notification))))
    (acp-subscribe-to-requests
     :client client
     :buffer buffer
     :on-request (lambda (request)
                   (when (eq client (agent-ide-session-client session))
                     (agent-ide-transcript-handle-request session request))))
    (acp-subscribe-to-errors
     :client client
     :buffer buffer
     :on-error (lambda (error)
                 (when (eq client (agent-ide-session-client session))
                   (agent-ide-transcript-handle-error session error))))))

(defun agent-ide--invalidate-connection (session)
  "Invalidate pending requests and old permission actions in SESSION."
  (agent-ide-elicitation-discard session)
  (when (fboundp 'agent-ide-queue-on-disconnect)
    (agent-ide-queue-on-disconnect session))
  (agent-ide--session-metadata-put
   session :connection-generation
   (1+ (or (agent-ide--session-metadata-get session :connection-generation) 0)))
  (setf (agent-ide-session-initialized session) nil
        (agent-ide-session-active-requests session) nil)
  (maphash
   (lambda (key record)
     (when (plist-get record :permission)
       (setq record (plist-put record :pending nil))
       (setq record (plist-put record :respond-fn nil)))
     (when (member (plist-get record :status) '("pending" "in_progress" "in-progress" "running"))
       (setq record (plist-put record :status "disconnected")))
     (agent-ide-renderer--put-tool-record session key record))
   (agent-ide-session-tool-calls session))
  (agent-ide-renderer-reset-stream session))

(defun agent-ide--watch-client (session)
  "Observe SESSION process exit without replacing ACP's own exit handling."
  (let* ((client (agent-ide-session-client session))
         (process (map-elt client :process)))
    (when (and (processp process) (not (process-get process 'agent-ide-watched)))
      (process-put process 'agent-ide-watched t)
      (let ((previous (process-sentinel process)))
        (set-process-sentinel
         process
         (lambda (proc event)
           (unwind-protect
               (when previous (funcall previous proc event))
             (when (and (memq (process-status proc) '(exit signal closed failed))
                        (eq client (agent-ide-session-client session))
                        (buffer-live-p (agent-ide-session-buffer session)))
               (agent-ide--invalidate-connection session)
               (agent-ide--restore-failed
                session `((message . ,(format "Agent disconnected: %s" (string-trim event)))))))))))))

(defun agent-ide--restore-failed (session error)
  "Leave SESSION available for retry after restoration or connection ERROR."
  (agent-ide--session-metadata-put session :restoring nil)
  (agent-ide--session-metadata-put session :loading-history nil)
  (agent-ide--session-metadata-put session :replay-notifications nil)
  (agent-ide--set-status session "disconnected")
  (agent-ide-renderer-update-header session)
  (agent-ide-renderer-append-error
   session (or (map-elt error 'message) (format "%S" error)))
  (unless (agent-ide-renderer-input-active-p session)
    (agent-ide-renderer-create-prompt session))
  (agent-ide-renderer--with-insertion-point
   session
   (lambda ()
     (dolist (action `(("Retry" . ,(lambda () (agent-ide--resume-session session)))
                       ("Choose session" . ,(lambda () (agent-ide-resume-history)))
                       ("New session" . ,(lambda ()
                                           (agent-ide--start-session
                                            (agent-ide-session-directory session)
                                            (if (> (length agent-ide-backends) 1)
                                                (agent-ide--read-backend "Agent backend")
                                              (agent-ide--session-backend-config session)))))))
       (let ((fn (cdr action)))
         (insert-text-button (car action) 'follow-link t
                             'action (lambda (_button) (funcall fn)))
         (insert "  ")))
     (insert "\n"))))

(defun agent-ide--display-buffer-action ()
  "Return a `display-buffer' action list for `agent-ide-new-session-split'."
  (pcase agent-ide-new-session-split
    ('vertical
     '((display-buffer-reuse-window
        display-buffer-in-side-window)
       (side . right)
       (window-width . 0.42)))
    ('horizontal
     '((display-buffer-reuse-window
        display-buffer-in-side-window)
       (side . bottom)
       (window-height . 0.35)))
    (_
     '((display-buffer-reuse-window
        display-buffer-same-window)))))

(defun agent-ide--display-buffer (buffer)
  "Display Agent IDE BUFFER."
  (let* ((action (agent-ide--display-buffer-action))
         (window (display-buffer buffer action)))
    (when (and window agent-ide-select-window-on-open)
      (select-window window))
    window))

(defun agent-ide--cleanup-session (session)
  "Stop and remove SESSION."
  (when (agent-ide-session-p session)
    (agent-ide-elicitation-discard session)
    (when-let* ((client (agent-ide-session-client session)))
      ;; Late callbacks from shutdown must not modify the buffer or metadata.
      (setf (agent-ide-session-client session) nil)
      (ignore-errors
        (acp-shutdown :client client)))
    (remhash session agent-ide--session-metadata)
    (setq agent-ide--sessions (delq session agent-ide--sessions))
    (unless agent-ide--sessions
      (agent-ide-renderer--stop-header-icon-animation)
      (when (fboundp 'agent-ide-renderer--stop-activity-animation)
        (agent-ide-renderer--stop-activity-animation)))
    (agent-ide--notify-sessions-changed)))

(defun agent-ide--handle-buffer-killed ()
  "Clean up session for the killed buffer."
  (when (agent-ide-session-p agent-ide--session)
    (agent-ide--cleanup-session agent-ide--session)))

(defun agent-ide--cleanup-all-sessions ()
  "Terminate all Agent IDE sessions."
  (dolist (session (copy-sequence agent-ide--sessions))
    (agent-ide--cleanup-session session)))

(add-hook 'kill-emacs-hook #'agent-ide--cleanup-all-sessions)

(defun agent-ide--create-session (&optional directory defer-client backend)
  "Create an Agent IDE session for DIRECTORY.
When DEFER-CLIENT is non-nil, restoration will create the ACP client later.
BACKEND may be a backend name from `agent-ide-backends', a resolved
backend config plist, t to prompt interactively, or nil to use the
default backend (or `agent-ide-command' when `agent-ide-backends' is nil)."
  (let* ((config (agent-ide--resolve-backend backend))
         (backend-name (plist-get config :backend))
         (working-dir (file-name-as-directory
                       (expand-file-name
                        (or directory (agent-ide--working-directory)))))
         (buffer (get-buffer-create
                  (agent-ide--session-buffer-name working-dir backend-name)))
         (session (agent-ide--make-session
                   :directory working-dir
                   :buffer buffer
                   :status "starting"
                   :created-at (agent-ide--timestamp-now)
                   :tool-calls (make-hash-table :test 'equal)
                   :prompt-history nil
                   :prompt-history-index nil)))
    (when (and (stringp backend-name) (not (string-empty-p backend-name)))
      (agent-ide--session-metadata-put session :backend backend-name))
    (agent-ide--session-metadata-put session :command (copy-tree (plist-get config :command)))
    (agent-ide--session-metadata-put session :environment (copy-tree (plist-get config :environment)))
    (agent-ide--session-metadata-put session :mcp-servers (copy-tree (plist-get config :mcp-servers) t))
    (when (plist-member config :model)
      (agent-ide--session-metadata-put session :model (plist-get config :model)))
    (when (plist-member config :default-config-options)
      (agent-ide--session-metadata-put
       session :default-config-options
       (copy-tree (plist-get config :default-config-options))))
    (with-current-buffer buffer
      (agent-ide-session-mode)
      (setq-local default-directory working-dir)
      (setq-local agent-ide--session session)
      (add-hook 'kill-buffer-hook #'agent-ide--handle-buffer-killed nil t)
      (agent-ide-renderer-initialize-buffer session))
    (unless defer-client
      (setf (agent-ide-session-client session)
            (agent-ide--make-client session))
      (agent-ide--subscribe-client session))
    (push session agent-ide--sessions)
    (agent-ide-project-record working-dir)
    (agent-ide--touch-session session)
    (agent-ide-renderer--ensure-header-icon-animation)
    (when (fboundp 'agent-ide-sidebar-on-session-created)
      (agent-ide-sidebar-on-session-created session))
    (when (fboundp 'agent-ide-tab-line-on-session-created)
      (agent-ide-tab-line-on-session-created session))
    (when (fboundp 'agent-ide-mode-line-on-sessions-changed)
      (agent-ide-mode-line-on-sessions-changed))
    session))

(defun agent-ide--start-session (&optional directory backend)
  "Start an Agent IDE session for DIRECTORY using BACKEND."
  (let ((session (agent-ide--create-session directory nil backend)))
    (agent-ide--display-buffer (agent-ide-session-buffer session))
    (agent-ide-protocol-initialize
     session
     (lambda ()
       (agent-ide-protocol-new-session session)))
    session))

;;;###autoload
(defun agent-ide-new-session (&optional directory backend)
  "Start a new Agent IDE session.
With prefix argument, prompt for DIRECTORY.
When multiple entries are configured in `agent-ide-backends', prompt
for BACKEND interactively unless BACKEND is provided."
  (interactive
   (list (when current-prefix-arg
           (read-directory-name "Agent IDE directory: "))
         (agent-ide--read-backend "Agent backend")))
  (agent-ide--start-session directory backend))

(defun agent-ide--sessions-in-directory (directory)
  "Return open sessions whose working directory is DIRECTORY."
  (agent-ide--cleanup-dead-sessions)
  (let ((root (file-name-as-directory (file-truename directory))))
    (cl-remove-if-not
     (lambda (session)
       (string= root (file-name-as-directory
                      (file-truename (agent-ide-session-directory session)))))
     agent-ide--sessions)))

(defun agent-ide--open-directory (directory &optional new-session interactive-p)
  "Open or reuse an Agent IDE session for DIRECTORY.
With NEW-SESSION non-nil, start a fresh session instead of reusing an
existing one.  When INTERACTIVE-P is non-nil, prompt for a backend when
multiple `agent-ide-backends' are configured."
  (let* ((dir (file-name-as-directory (expand-file-name directory)))
         (session (unless new-session
                    (car (agent-ide--sessions-in-directory dir)))))
    (agent-ide-project-record dir)
    (if session
        (agent-ide--display-buffer (agent-ide-session-buffer session))
      (agent-ide--start-session
       dir
       (when interactive-p
         (agent-ide--read-backend "Agent backend"))))))

;;;###autoload
(defun agent-ide (&optional new-session)
  "Open an Agent IDE session for the current project.
With prefix argument NEW-SESSION, start a fresh session instead of
reusing an existing one for the current project."
  (interactive "P")
  (agent-ide--open-directory (agent-ide--working-directory)
                             new-session
                             (called-interactively-p 'any)))

;;;###autoload
(defun agent-ide-switch-buffer ()
  "Select an open Agent IDE buffer using ordinary buffer completion.
Only live session buffers are offered, including disconnected sessions.
Default to the most recently visited other session; preserve all drafts."
  (interactive)
  (agent-ide--cleanup-dead-sessions)
  (let* ((session-buffers (mapcar #'agent-ide-session-buffer agent-ide--sessions))
         (buffers (cl-remove-if-not (lambda (buffer) (memq buffer session-buffers))
                                    (buffer-list)))
         (default (or (cl-find-if (lambda (buffer) (not (eq buffer (current-buffer))))
                                  buffers)
                      (car buffers))))
    (unless buffers
      (user-error "No open Agent IDE sessions"))
    (let* ((name (read-buffer
                  "Switch to agent buffer: " (buffer-name default) t
                  (lambda (candidate)
                    (memq (get-buffer (if (consp candidate) (cdr candidate) candidate))
                          buffers))))
           (buffer (get-buffer name))
           (agent-ide-select-window-on-open t)
           (agent-ide-new-session-split nil))
      (unless (and (buffer-live-p buffer) (memq buffer buffers))
        (user-error "Selected Agent IDE buffer is no longer available"))
      (agent-ide--display-buffer buffer))))

(defun agent-ide-freeze-user-prompt (session prompt)
  "Record PROMPT in SESSION history and freeze it as a submitted user line.
Creates a fresh editable prompt.  Does not send to the agent."
  (agent-ide-renderer-replace-current-input session prompt)
  (push prompt (agent-ide-session-prompt-history session))
  (setf (agent-ide-session-prompt-history-index session) nil)
  (agent-ide--session-metadata-put session :history-draft nil)
  (agent-ide-renderer-freeze-current-input session)
  (agent-ide-renderer-create-prompt session t))

(defun agent-ide--deliver-prompt-preserving-draft (session prompt &optional attachments)
  "Freeze PROMPT and send it with ATTACHMENTS while keeping any active draft."
  (agent-ide--assert-ready session)
  (when attachments (agent-ide-attachment-check session))
  (let* ((buffer (agent-ide-session-buffer session))
         (had-input (agent-ide-renderer-input-active-p session))
         (saved-draft (when had-input (agent-ide-renderer-current-input session t)))
         (saved-offset
          (when had-input
            (with-current-buffer buffer
              (let ((start (agent-ide-session-input-start-marker session))
                    (end (agent-ide-session-input-end-marker session)))
                (when (and (markerp start) (markerp end)
                           (marker-buffer start) (marker-buffer end)
                           (>= (point) (marker-position start))
                           (<= (point) (marker-position end)))
                  (- (point) (marker-position start)))))))
         (saved-attachments (agent-ide-attachment-list session))
         (saved-history-draft (agent-ide--session-metadata-get session :history-draft))
         (saved-history-index (agent-ide-session-prompt-history-index session)))
    (agent-ide--session-metadata-put session :attachments nil)
    (condition-case err
        (progn
          (agent-ide-freeze-user-prompt session prompt)
          (when (and saved-draft (not (string-empty-p saved-draft)))
            (agent-ide-renderer-replace-current-input session saved-draft)
            (when saved-offset
              (with-current-buffer buffer
                (let* ((start (marker-position (agent-ide-session-input-start-marker session)))
                       (end (marker-position (agent-ide-session-input-end-marker session))))
                  (goto-char (min end (+ start saved-offset)))))))
          (when saved-attachments
            (agent-ide--session-metadata-put session :attachments saved-attachments)
            (agent-ide-attachment-refresh session))
          (when saved-history-draft
            (agent-ide--session-metadata-put session :history-draft saved-history-draft)
            (setf (agent-ide-session-prompt-history-index session)
                  (and (integerp saved-history-index) (1+ saved-history-index))))
          (if attachments
              (progn
                (agent-ide-renderer-append-status
                 session (concat "Attached images: "
                                 (mapconcat (lambda (item) (plist-get item :name)) attachments ", ")))
                (agent-ide-protocol-send-prompt session prompt attachments))
            (agent-ide-protocol-send-prompt session prompt)))
      (error
       (when saved-attachments
         (agent-ide--session-metadata-put session :attachments saved-attachments)
         (agent-ide-attachment-refresh session))
       (signal (car err) (cdr err))))))

(defun agent-ide-deliver-prompt (session prompt &optional attachments)
  "Freeze PROMPT as a user line in SESSION and send it via ACP."
  (if (and (boundp 'agent-ide-queue--dispatching-item)
           agent-ide-queue--dispatching-item)
      (agent-ide--deliver-prompt-preserving-draft
       session prompt
       (or attachments (plist-get agent-ide-queue--dispatching-item :attachments)))
    (agent-ide--assert-ready session)
    (let ((attachments (or attachments (agent-ide-attachment-list session))))
      (when attachments (agent-ide-attachment-check session))
      (agent-ide--session-metadata-put session :attachments nil)
      (condition-case err
          (progn
            (agent-ide-freeze-user-prompt session prompt)
            (if attachments
                (progn
                  (agent-ide-renderer-append-status
                   session (concat "Attached images: "
                                   (mapconcat (lambda (item) (plist-get item :name)) attachments ", ")))
                  (agent-ide-protocol-send-prompt session prompt attachments))
              (agent-ide-protocol-send-prompt session prompt)))
        (error
         (agent-ide-attachment-restore session attachments)
         (signal (car err) (cdr err)))))))

;;;###autoload
(defun agent-ide-submit (&optional steer)
  "Submit the current Agent IDE prompt.
When the session is busy, enqueue the prompt to send automatically once
the active turn finishes.  With prefix argument STEER, interrupt the
active turn and send immediately."
  (interactive "P")
  (if steer
      (agent-ide-steer)
    (let* ((session (or (agent-ide--session-for-buffer)
                        (user-error "No Agent IDE session")))
           (prompt (agent-ide-renderer-current-input session))
           (attachments (agent-ide-attachment-list session)))
      (cond
       ((agent-ide-queue-busy-p session)
        (when (and (string-empty-p (string-trim prompt))
                   (not attachments))
          (user-error "Prompt is empty"))
        (when attachments
          (agent-ide-attachment-check session))
        (agent-ide--session-metadata-put session :attachments nil)
        (agent-ide-renderer-replace-current-input session "")
        (agent-ide-attachment-refresh session)
        (agent-ide-queue-enqueue session prompt attachments)
        (message "Prompt queued (%d pending; C-c M-RET to steer, C-c C-q to manage)"
                 (agent-ide-queue-count session)))
       (t
        (agent-ide--assert-ready session)
        (when (and (string-empty-p (string-trim prompt))
                   (not attachments))
          (user-error "Prompt is empty"))
        (unless (run-hook-with-args-until-success
                 'agent-ide-pre-submit-functions session prompt)
          (agent-ide-deliver-prompt session prompt)))))))

;;;###autoload
(defun agent-ide-interrupt ()
  "Interrupt the active Agent IDE turn."
  (interactive)
  (let ((session (or (agent-ide--session-for-buffer)
                     (user-error "No Agent IDE session"))))
    (agent-ide-protocol-cancel session)))

;;;###autoload
(defun agent-ide-restart (&optional choose-backend)
  "Restart the current Agent IDE session.
Preserve the session's backend configuration by default.  With prefix
argument CHOOSE-BACKEND, prompt to choose a backend from
`agent-ide-backends'."
  (interactive "P")
  (let* ((session (or (agent-ide--session-for-buffer)
                      (user-error "No Agent IDE session")))
         (directory (agent-ide-session-directory session))
         (buffer (agent-ide-session-buffer session))
         (backend (if choose-backend
                      (agent-ide--read-backend "Restart with backend")
                    (agent-ide--session-backend-config session))))
    (agent-ide--cleanup-session session)
    (when (buffer-live-p buffer)
      (kill-buffer buffer))
    (agent-ide--start-session directory backend)))

(defun agent-ide--resume-session (session &optional force)
  "Reconnect SESSION in its existing buffer, preserving the current draft.
With FORCE, reconnect even when the existing connection is idle."
  (unless (agent-ide-session-acp-session-id session)
    (user-error "This session has no saved ID; create a new session"))
  (when (member (agent-ide-session-status session)
                '("running" "interrupting" "initializing" "resuming" "creating-session" "forking"))
    (user-error "Session is %s" (agent-ide-session-status session)))
  (unless (file-directory-p (agent-ide-session-directory session))
    (user-error "Session directory no longer exists: %s"
                (agent-ide-session-directory session)))
  (agent-ide--display-buffer (agent-ide-session-buffer session))
  (if (and (not force) (equal (agent-ide-session-status session) "idle")
           (process-live-p (map-elt (agent-ide-session-client session) :process)))
      (message "Session is already connected")
    (let ((old-client (agent-ide-session-client session)))
      (setf (agent-ide-session-client session) nil)
      (when old-client (ignore-errors (acp-shutdown :client old-client))))
    (agent-ide--invalidate-connection session)
    (agent-ide--session-metadata-put session :restoring t)
    (agent-ide--session-metadata-put session :available-commands nil)
    (agent-ide--set-status session "resuming")
    (agent-ide-renderer-append-status session "Restoring session...")
    (unless (agent-ide-renderer-input-active-p session)
      (agent-ide-renderer-create-prompt session))
    (condition-case err
        (progn
          (setf (agent-ide-session-client session) (agent-ide--make-client session))
          (agent-ide--subscribe-client session)
          (agent-ide-protocol-initialize
           session (lambda () (agent-ide-protocol-restore-session session))))
      (error (agent-ide--restore-failed
              session `((message . ,(error-message-string err))))))))

;;;###autoload
(defun agent-ide-reconnect ()
  "Reconnect the current idle session to negotiate new client capabilities.
Keep the session ID, transcript and draft.  Never interrupt an active turn."
  (interactive)
  (agent-ide--resume-session
   (or (agent-ide--session-for-buffer) (user-error "No Agent IDE session")) t))

(defun agent-ide--session-current-config-options (session)
  "Return an alist of SESSION's current config option values."
  (let (entries seen)
    (dolist (opt (agent-ide-config-options session))
      (let* ((id (map-elt opt 'id))
             (val (map-elt opt 'currentValue))
             (bool-p (equal (map-elt opt 'type) "boolean")))
        (when (and (stringp id)
                   (or bool-p (stringp val)))
          (push (cons id (if bool-p (if (eq val t) t :false) val)) entries)
          (push id seen)
          (when-let* ((cat (map-elt opt 'category))
                      ((stringp cat)))
            (push cat seen)))))
    (unless (member "mode" seen)
      (when-let* ((modes (agent-ide-session-modes session))
                  ((listp modes))
                  (cur (or (map-elt modes 'currentModeId)
                           (map-elt modes 'current_mode_id)))
                  ((stringp cur)))
        (push (cons "mode" cur) entries)))
    (unless (member "model" seen)
      (when-let* ((models (agent-ide-session-models session))
                  ((listp models))
                  (cur (or (map-elt models 'currentModelId)
                           (map-elt models 'current_model_id)))
                  ((stringp cur)))
        (push (cons "model" cur) entries)))
    (nreverse entries)))

(defun agent-ide--fork-session (source &optional directory)
  "Fork SOURCE session into a new independent session buffer in DIRECTORY."
  (unless (agent-ide--session-live-p source)
    (user-error "No live Agent IDE session to fork"))
  (let ((source-id (agent-ide-session-acp-session-id source)))
    (unless (and (stringp source-id) (not (string-empty-p source-id)))
      (user-error "This session has no ID yet; wait until ready"))
    (when (and (agent-ide-session-initialized source)
               (not (agent-ide-protocol-supports-fork-p source)))
      (user-error "This backend does not support session/fork"))
    (let* ((target-dir (file-name-as-directory
                        (expand-file-name
                         (or directory (agent-ide-session-directory source)))))
           (_ (unless (file-directory-p target-dir)
                (user-error "Directory does not exist: %s" target-dir)))
           (config (agent-ide--session-backend-config source))
           (source-options (agent-ide--session-current-config-options source))
           (source-title (or (agent-ide--session-title source)
                             (buffer-name (agent-ide-session-buffer source))))
           (fork-title (if (string-suffix-p " (fork)" source-title)
                           source-title
                         (format "%s (fork)" source-title)))
           (forked (agent-ide--create-session target-dir nil config)))
      (agent-ide--session-metadata-put forked :title fork-title)
      (agent-ide--session-metadata-put forked :forked-from source-id)
      (when source-options
        (agent-ide--session-metadata-put
         forked :fork-source-config-options source-options))
      (setf (agent-ide-session-prompt-history forked)
            (copy-sequence (agent-ide-session-prompt-history source)))
      (agent-ide-renderer-update-header forked)
      (agent-ide--display-buffer (agent-ide-session-buffer forked))
      (agent-ide-protocol-initialize
       forked
       (lambda ()
         (agent-ide-protocol-fork-session forked source-id source-title)))
      forked)))

;;;###autoload
(defun agent-ide-fork (&optional choose-directory)
  "Fork the current (or current project's) Agent IDE session into a new tab.
The forked session starts with a copy of the conversation context up to
this point and runs independently.  With prefix argument CHOOSE-DIRECTORY,
prompt for a working directory (for example, a git worktree)."
  (interactive "P")
  (let* ((source (or (agent-ide--find-session-for-buffer)
                     (user-error "No Agent IDE session")))
         (directory (when choose-directory
                      (read-directory-name "Fork session directory: "
                                           (agent-ide-session-directory source)
                                           nil t))))
    (agent-ide--fork-session source directory)))

(defun agent-ide--resume-entry (entry)
  "Open or restore a backend session ENTRY with its discovery configuration."
  (agent-ide--cleanup-dead-sessions)
  (let* ((id (map-elt entry 'sessionId))
         (directory (file-name-as-directory (expand-file-name (map-elt entry 'cwd))))
         (command (map-elt entry 'command))
         (environment (map-elt entry 'environment))
         (mcp-servers (map-elt entry 'mcpServers))
         (backend-config
          (append (list :backend (map-elt entry 'backend)
                        :command command
                        :environment environment
                        :mcp-servers mcp-servers)
                  (when (map-contains-key entry 'model)
                    (list :model (map-elt entry 'model)))
                  (when (map-contains-key entry 'defaultConfigOptions)
                    (list :default-config-options (map-elt entry 'defaultConfigOptions)))))
         (existing
          (cl-find-if
           (lambda (session)
             (and (equal id (agent-ide-session-acp-session-id session))
                  (equal (file-truename directory)
                         (file-truename (agent-ide-session-directory session)))
                  (equal command
                         (agent-ide--session-metadata-get session :command))
                  (equal environment
                         (agent-ide--session-metadata-get session :environment))))
           agent-ide--sessions)))
    (unless command
      (user-error "Missing backend command for selected session"))
    (unless (file-directory-p directory)
      (user-error "Session directory no longer exists: %s" directory))
    (let ((session (or existing (agent-ide--create-session directory t backend-config))))
      (agent-ide--session-metadata-put session :title (map-elt entry 'title))
      (agent-ide--session-metadata-put session :updated-at (map-elt entry 'updatedAt))
      (agent-ide-renderer-update-header session)
      (unless existing
        (setf (agent-ide-session-acp-session-id session) id)
        (agent-ide--set-status session "disconnected"))
      (if (and existing
               (not (member (agent-ide-session-status existing) '("disconnected" "failed")))
               (process-live-p (map-elt (agent-ide-session-client existing) :process)))
          (agent-ide--display-buffer (agent-ide-session-buffer existing))
        (agent-ide--resume-session session))
      session)))

;;;###autoload
(defun agent-ide-resume-history (&optional all-projects directory source-session backend)
  "Choose backend history for DIRECTORY or this project, newest first.
A prefix uses ALL-PROJECTS.  Use SOURCE-SESSION's backend configuration,
or the current session's configuration.  Otherwise use BACKEND (prompting
interactively when multiple `agent-ide-backends' are configured), falling
back to `agent-ide-command'."
  (interactive "P")
  (let* ((source (or source-session (agent-ide--session-for-buffer)))
         (config (if source
                     (agent-ide--session-backend-config source)
                   (if backend
                       (agent-ide--resolve-backend backend)
                     (if (called-interactively-p 'any)
                         (agent-ide--read-backend "Resume from backend")
                       (agent-ide--default-backend-config)))))
         (command (copy-tree (plist-get config :command)))
         (environment (copy-tree (plist-get config :environment)))
         (mcp-servers (copy-tree (plist-get config :mcp-servers) t))
         (directory (unless all-projects
                      (or directory
                          (when source (agent-ide-session-directory source))
                          (agent-ide--working-directory))))
         (entries (progn
                    (message "Fetching agent sessions...")
                    (agent-ide-history-fetch command environment directory)))
         (candidates (agent-ide-history-candidates entries)))
    (unless candidates
      (user-error "No backend sessions%s"
                  (if directory " in this project; use C-u M-x agent-ide-resume for all projects" "")))
    (let* ((table (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action candidates string predicate))))
           (choice (completing-read "Resume session: " table nil t
                                    nil nil (caar candidates)))
           (entry (cdr (assoc choice candidates))))
      (unless entry (user-error "No session selected"))
      (agent-ide--resume-entry
       (append `((command . ,command)
                 (environment . ,environment)
                 (mcpServers . ,mcp-servers))
               (when-let* ((backend-name (plist-get config :backend)))
                 `((backend . ,backend-name)))
               (when (plist-member config :model)
                 `((model . ,(plist-get config :model))))
               (when (plist-member config :default-config-options)
                 `((defaultConfigOptions . ,(plist-get config :default-config-options))))
               entry)))))

;;;###autoload
(defun agent-ide-resume (&optional all-projects)
  "Resume this disconnected session, otherwise choose a backend session.
With a prefix argument, always choose from all projects."
  (interactive "P")
  (let ((session (agent-ide--session-for-buffer)))
    (if (and (not all-projects) session
             (member (agent-ide-session-status session) '("disconnected" "failed")))
        (agent-ide--resume-session session)
      (agent-ide-resume-history
       all-projects nil nil
       (when (and (not session) (> (length agent-ide-backends) 1))
         (agent-ide--read-backend "Resume from backend"))))))

;;; Region context

(defun agent-ide--get-region ()
  "Return an alist describing the active region, or nil.
Keys: :file, :line-start, :line-end, :content."
  (when (region-active-p)
    (let ((start (region-beginning))
          (end (region-end)))
      `((:file . ,(buffer-file-name))
        (:line-start . ,(line-number-at-pos start))
        (:line-end . ,(line-number-at-pos end))
        (:content . ,(buffer-substring-no-properties start end))))))

(defun agent-ide--format-region-context (region &optional cwd)
  "Format REGION alist as a context block.
Uses CWD to produce relative paths when possible."
  (let* ((file (map-elt region :file))
         (line-start (map-elt region :line-start))
         (line-end (map-elt region :line-end))
         (content (map-elt region :content))
         (max-lines (and (integerp agent-ide-yank-region-max-lines)
                         (> agent-ide-yank-region-max-lines 0)
                         agent-ide-yank-region-max-lines))
         (display-path (if (and cwd file (file-in-directory-p file cwd))
                           (file-relative-name file cwd)
                         (or file "<no-file>"))))
    (with-temp-buffer
      (insert content)
      (goto-char (point-min))
      (let ((lines nil)
            (current line-start))
        (while (<= current line-end)
          (let ((line-text (buffer-substring
                            (line-beginning-position)
                            (line-end-position))))
            (push (format "  %d: %s" current line-text) lines))
          (forward-line 1)
          (setq current (1+ current)))
        (setq lines (nreverse lines))
        ;; Trim leading empty lines
        (while (and lines (string-match-p "^  [0-9]+: *$" (car lines)))
          (setq lines (cdr lines)))
        ;; Trim trailing empty lines
        (setq lines (nreverse lines))
        (while (and lines (string-match-p "^  [0-9]+: *$" (car lines)))
          (setq lines (cdr lines)))
        (setq lines (nreverse lines))
        ;; Cap when `agent-ide-yank-region-max-lines' is configured
        (when (and max-lines (> (length lines) max-lines))
          (setq lines (append (seq-take lines max-lines)
                              (list "  ..."))))
        (concat display-path ":" (number-to-string line-start) "-"
                (number-to-string line-end) "\n\n"
                (string-join lines "\n"))))))

;;;###autoload
(defun agent-ide-set-model (model-id)
  "Switch the current Agent IDE session to MODEL-ID.
Interactively, choose from the available models reported by the agent."
  (interactive
   (list
    (let* ((session (or (agent-ide--find-session-for-buffer)
                        (user-error "No Agent IDE session")))
           (config (agent-ide-config-category session "model"))
           (candidates (if config (agent-ide-config-choices config)
                         (agent-ide-renderer--model-completion-alist
                          (agent-ide-renderer--models-list (agent-ide-session-models session))))))
      (unless candidates
        (user-error "No models available from agent"))
      (let ((choice (completing-read "Model: " candidates nil t)))
        (or (cdr (assoc choice candidates)) choice)))))
  (let ((session (or (agent-ide--find-session-for-buffer)
                     (user-error "No Agent IDE session"))))
    (if-let* ((config (agent-ide-config-category session "model")))
        (agent-ide-config-set session (map-elt config 'id) model-id)
      (agent-ide-protocol-set-model session model-id))))

(defun agent-ide--find-session-for-buffer ()
  "Find a agent-ide session matching the current buffer's project.
Falls back to the most recently created session."
  (or (agent-ide--session-for-buffer)
      (car (agent-ide--sessions-in-directory (agent-ide--working-directory)))
      (car agent-ide--sessions)))

(defun agent-ide--region-target-session ()
  "Select the session that should receive the current region."
  (or (agent-ide--session-for-buffer)
      (let* ((directory (agent-ide--working-directory))
             (sessions (agent-ide--sessions-in-directory directory)))
        (cond
         ((null sessions)
          (let ((backend (agent-ide--read-backend "Agent backend")))
            (unless (plist-get backend :command)
              (user-error "`agent-ide-command' is empty"))
            (agent-ide--start-session directory backend)))
         ((null (cdr sessions)) (car sessions))
         (t
          (let* ((choices
                  (mapcar (lambda (session)
                            (let ((name (buffer-name (agent-ide-session-buffer session)))
                                  (title (agent-ide--session-title session)))
                              (cons (if title (format "%s  %s" title name) name)
                                    session)))
                          sessions))
                 (choice (completing-read "Insert region in session: " choices nil t))
                 (session (cdr (assoc choice choices))))
            (unless (agent-ide--session-live-p session)
              (user-error "Selected session is no longer open"))
            session))))))

;;;###autoload
(defun agent-ide-yank-region ()
  "Insert the active region as file+line-number context into a agent-ide prompt.

When called from a agent-ide session buffer, inserts directly.
Otherwise use a session in the current project, choosing if several
are open.  If the project has no session, start one first."
  (interactive)
  (let ((region (agent-ide--get-region)))
    (unless region
      (user-error "No region selected"))
    (let* ((session (agent-ide--region-target-session))
           (text (agent-ide--format-region-context
                  region
                  (agent-ide-session-directory session)))
           (buffer (agent-ide-session-buffer session)))
      ;; Ensure the session is visible
      (unless (get-buffer-window buffer t)
        (agent-ide--display-buffer buffer))
      (with-current-buffer buffer
        (unless (agent-ide-renderer-input-active-p session)
          (agent-ide-renderer-create-prompt session t))
        (let ((inhibit-read-only t)
              (input-end (agent-ide-session-input-end-marker session)))
          (goto-char input-end)
          (unless (bolp)
            (insert "\n"))
          (insert text)
          (unless (bolp)
            (insert "\n"))
          (set-marker input-end (point))
          (agent-ide-renderer-make-input-editable session)
          (agent-ide-renderer-style-input-region session)
          (agent-ide-renderer-follow-input session))))))

(provide 'agent-ide-session)

;;; agent-ide-session.el ends here
