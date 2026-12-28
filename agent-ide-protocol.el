;;; agent-ide-protocol.el --- Agent Communication Protocol bridge -*- lexical-binding: t; -*-

;;; Commentary:

;; Thin wrappers around acp.el for Agent IDE sessions.

;;; Code:

(require 'acp)
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-ide-core)
(require 'agent-ide-renderer)
(require 'agent-ide-config)
(require 'agent-ide-attachment)
(require 'agent-ide-elicitation)

(declare-function agent-ide--watch-client "agent-ide-session" (session))
(declare-function agent-ide--restore-failed "agent-ide-session" (session error))
(declare-function agent-ide-transcript-replay "agent-ide-transcript" (session notifications))
(declare-function agent-ide-queue-on-turn-end "agent-ide-queue" (session response))
(declare-function agent-ide-queue-on-turn-failure "agent-ide-queue" (session error))

(defvar agent-ide-text-file-capabilities t
  "Whether Agent IDE advertises ACP text-file capabilities.")

(defvar agent-ide-mcp-servers []
  "ACP MCP servers passed to session creation and restoration.")

(defvar agent-ide-model nil
  "Default model ID applied after session creation.
See also `agent-ide-set-model' for interactive switching.")

(defvar agent-ide-prompt-response-functions nil
  "Hook run after a successful prompt response.
Called with (SESSION RESPONSE) after status is set to idle.")

(defvar agent-ide-prompt-failure-functions nil
  "Hook run after a failed prompt.
Called with (SESSION ERROR) after status is set to idle.")

(defvar agent-ide-client-info
  '((name . "agent-ide")
    (title . "Emacs Agent IDE")
    (version . "0.1.0"))
  "Client info sent in the ACP initialize request.")

(defun agent-ide-protocol--track-request (session request)
  "Track REQUEST as active for SESSION."
  (setf (agent-ide-session-active-requests session)
        (cons request (agent-ide-session-active-requests session))))

(defun agent-ide-protocol--untrack-request (session request)
  "Remove REQUEST from SESSION active requests."
  (setf (agent-ide-session-active-requests session)
        (cl-remove request
                   (agent-ide-session-active-requests session)
                   :test #'equal)))

(cl-defun agent-ide-protocol-send-request
    (session request &key on-success on-failure)
  "Send ACP REQUEST for SESSION."
  (agent-ide-protocol--track-request session request)
  (let* ((client (agent-ide-session-client session))
         (current-p (lambda ()
                      (and (eq client (agent-ide-session-client session))
                           (buffer-live-p (agent-ide-session-buffer session)))))
         (failure
          (lambda (error &optional _raw)
            (when (funcall current-p)
              (agent-ide-protocol--untrack-request session request)
              (if on-failure
                  (funcall on-failure error)
                (agent-ide-renderer-append-error
                 session (or (map-elt error 'message) (format "%S" error))))))))
    (condition-case err
        (with-current-buffer (agent-ide-session-buffer session)
          (acp-send-request
	   :client client
	   :request request
	   :buffer (agent-ide-session-buffer session)
	   :on-success (lambda (response)
			 (when (funcall current-p)
			   (agent-ide-protocol--untrack-request session request)
			   (when on-success
			     (funcall on-success response))))
	   :on-failure failure)
          (when (fboundp 'agent-ide--watch-client)
            (agent-ide--watch-client session)))
      (error (funcall failure `((message . ,(error-message-string err))))))))

(defun agent-ide-protocol-initialize-request ()
  "Build initialization with the capabilities actually implemented by Agent IDE."
  (let* ((request (acp-make-initialize-request
                   :protocol-version 1 :client-info agent-ide-client-info
                   :read-text-file-capability agent-ide-text-file-capabilities
                   :write-text-file-capability agent-ide-text-file-capabilities))
         (params (map-elt request :params))
         (caps (map-elt params 'clientCapabilities)))
    (setf (alist-get 'session caps)
          `((configOptions . ((boolean . ,(make-hash-table :test 'equal))))))
    (setf (alist-get 'elicitation caps)
          `((form . ,(make-hash-table :test 'equal))))
    (setf (alist-get 'clientCapabilities params) caps
          (alist-get :params request) params)
    request))

(defun agent-ide-protocol-initialize (session on-ready)
  "Initialize ACP client for SESSION, then call ON-READY."
  (agent-ide--set-status session "initializing")
  (agent-ide-renderer-update-header session)
  (agent-ide-renderer-append-status session "Initializing agent ACP...")
  (agent-ide-protocol-send-request
   session
   (agent-ide-protocol-initialize-request)
   :on-success (lambda (response)
                 (setf (agent-ide-session-initialized session) t)
                 (setf (agent-ide-session-capabilities session)
                       (or (map-elt response 'agentCapabilities) response))
                 (agent-ide--session-metadata-put session :agent-info (map-elt response 'agentInfo))
                 (agent-ide-renderer-append-status session "ACP initialized.")
                 (funcall on-ready))
   :on-failure (lambda (error)
                 (if (agent-ide--session-metadata-get session :restoring)
                     (agent-ide--restore-failed session error)
                   (agent-ide--set-status session "failed")
                   (agent-ide-renderer-update-header session)
                   (agent-ide-renderer-append-error
                    session
                    (or (map-elt error 'message)
			(format "%S" error)))))))

(defun agent-ide-protocol-set-mode (session mode-id &optional silent on-complete)
  "Send `session/set_mode' for SESSION with MODE-ID.
When SILENT is non-nil, suppress status and error messages.
When ON-COMPLETE is non-nil, call it after the request finishes."
  (if-let* ((config (agent-ide-config-category session "mode")))
      (if (and silent (not (agent-ide-config--resolve-value config mode-id)))
          (when on-complete (funcall on-complete))
        (agent-ide-config-set session (map-elt config 'id) mode-id silent on-complete))
    (agent-ide--assert-ready session)
    (agent-ide-protocol-send-request
     session
     `((:method . "session/set_mode")
       (:params . ((sessionId . ,(agent-ide-session-acp-session-id session))
                   (modeId . ,mode-id))))
     :on-success (lambda (_response)
                   (let ((modes (agent-ide-session-modes session)))
                     (when (listp modes)
                       (setf (agent-ide-session-modes session)
                             (cons (cons 'currentModeId mode-id)
                                   (cl-remove 'currentModeId modes
                                              :key #'car :test #'eq)))))
                   (agent-ide-renderer-update-header session)
                   (unless silent
                     (agent-ide-renderer-append-status
                      session
                      (format "Mode set: %s" mode-id)))
                   (when on-complete (funcall on-complete)))
     :on-failure (lambda (error)
                   (unless silent
                     (agent-ide-renderer-append-error
                      session
                      (or (map-elt error 'message)
                          (format "set_mode failed: %S" error))))
                   (when on-complete (funcall on-complete))))))

(defun agent-ide-protocol-set-model (session model-id &optional silent on-complete)
  "Send `session/set_model' for SESSION with MODEL-ID.
When SILENT is non-nil, suppress status and error messages.
When ON-COMPLETE is non-nil, call it after the request finishes."
  (if-let* ((config (agent-ide-config-category session "model")))
      (if (and silent (not (agent-ide-config--resolve-value config model-id)))
          (when on-complete (funcall on-complete))
        (agent-ide-config-set session (map-elt config 'id) model-id silent on-complete))
    (agent-ide--assert-ready session)
    (agent-ide-protocol-send-request
     session
     (acp-make-session-set-model-request
      :session-id (agent-ide-session-acp-session-id session)
      :model-id model-id)
     :on-success (lambda (_response)
                   ;; Update cached model id in session models data.
                   (let ((models (agent-ide-session-models session)))
                     (when (listp models)
                       (setf (agent-ide-session-models session)
                             (cons (cons 'currentModelId model-id)
                                   (cl-remove 'currentModelId models
                                              :key #'car :test #'eq)))))
                   (agent-ide-renderer-update-header session)
                   (unless silent
                     (agent-ide-renderer-append-status
                      session
                      (format "Model set: %s" model-id)))
                   (when on-complete (funcall on-complete)))
     :on-failure (lambda (error)
                   (unless silent
                     (agent-ide-renderer-append-error
                      session
                      (or (map-elt error 'message)
                          (format "set_model failed: %S" error))))
                   (when on-complete (funcall on-complete))))))

(defun agent-ide-protocol--merge-config-options (session preferred defaults)
  "Merge PREFERRED and DEFAULTS config option alists for SESSION.
PREFERRED entries take precedence over DEFAULTS targeting the same option."
  (let ((seen (make-hash-table :test 'equal))
        (result nil))
    (dolist (entries (list preferred defaults))
      (dolist (entry entries)
        (when (and (consp entry) (stringp (car entry)))
          (let* ((key (car entry))
                 (opt (agent-ide-config-find session key))
                 (canonical (or (and opt (map-elt opt 'id)) key)))
            (unless (gethash canonical seen)
              (puthash canonical t seen)
              (push entry result))))))
    (nreverse result)))

(defun agent-ide-protocol--apply-session-defaults (session &optional preferred)
  "Apply configured default model and config options to SESSION.
When PREFERRED is non-nil, its entries take precedence over configured
defaults (for example, carrying over a forked source session's settings)."
  (let* ((configured-defaults
          (if (agent-ide--session-metadata-contains-p session :default-config-options)
              (agent-ide--session-metadata-get session :default-config-options)
            agent-ide-default-config-options))
         (defaults (agent-ide-protocol--merge-config-options
                    session preferred configured-defaults))
         (model (if (agent-ide--session-metadata-contains-p session :model)
                    (agent-ide--session-metadata-get session :model)
                  agent-ide-model))
         (model-config (agent-ide-config-category session "model"))
         (model-overridden
          (or (assoc "model" defaults)
              (and model-config
                   (assoc (map-elt model-config 'id) defaults)))))
    (if (and model (not model-overridden))
        (agent-ide-protocol-set-model
         session model 'silent
         (when defaults
           (lambda ()
             (agent-ide-config-apply-defaults session defaults))))
      (when defaults
        (agent-ide-config-apply-defaults session defaults)))))

(defun agent-ide-protocol-new-session (session)
  "Create a new ACP session for SESSION."
  (agent-ide--set-status session "creating-session")
  (agent-ide-renderer-update-header session)
  (agent-ide-renderer-append-status session "Creating Agent session...")
  (agent-ide-protocol-send-request
   session
   (acp-make-session-new-request
    :cwd (agent-ide-session-directory session)
    :mcp-servers (or (agent-ide--session-metadata-get session :mcp-servers)
                     agent-ide-mcp-servers))
   :on-success (lambda (response)
                 (setf (agent-ide-session-acp-session-id session)
                       (map-elt response 'sessionId))
                 (setf (agent-ide-session-modes session)
                       (map-elt response 'modes))
                 (setf (agent-ide-session-models session)
                       (map-elt response 'models))
                 (agent-ide-config-update session (map-elt response 'configOptions))
                 (agent-ide--set-status session "idle")
                 (agent-ide-renderer-update-header session)
                 (agent-ide-renderer-append-status session "Ready.")
                 (unless (agent-ide-renderer-input-active-p session)
                   (agent-ide-renderer-create-prompt session))
                 ;; Apply default model and config options after session is ready.
                 (agent-ide-protocol--apply-session-defaults session))
   :on-failure (lambda (error)
                 (agent-ide--set-status session "failed")
                 (agent-ide-renderer-update-header session)
                 (agent-ide-renderer-append-error
                  session
                  (or (map-elt error 'message)
                      (format "%S" error))))))

(defun agent-ide-protocol-restore-session (session)
  "Restore SESSION using the capabilities of its initialized backend."
  (let* ((caps (agent-ide-session-capabilities session))
         ;; Empty JSON objects decode to nil in acp.el.  Test key presence.
         (resume (map-contains-key (map-elt caps 'sessionCapabilities) 'resume))
         (load-session (eq t (map-elt caps 'loadSession)))
         (has-transcript (agent-ide--session-metadata-get session :has-transcript))
         (method (cond ((and resume has-transcript) "session/resume")
                       (load-session "session/load")
                       (resume "session/resume"))))
    (if (not method)
        (agent-ide--restore-failed
         session '((message . "This backend supports neither resume nor load")))
      (agent-ide--set-status session "resuming")
      (agent-ide--session-metadata-put session :loading-history (equal method "session/load"))
      (agent-ide--session-metadata-put session :replay-notifications nil)
      (agent-ide-protocol-send-request
       session
       ;; Use the common request format also supported by older acp.el versions.
       `((:method . ,method)
         (:params . ((sessionId . ,(agent-ide-session-acp-session-id session))
                     (cwd . ,(directory-file-name (agent-ide-session-directory session)))
                     (mcpServers . ,(or (agent-ide--session-metadata-get session :mcp-servers)
					agent-ide-mcp-servers)))))
       :on-success
       (lambda (response)
         (let ((loading (agent-ide--session-metadata-get session :loading-history))
               (replay (nreverse (agent-ide--session-metadata-get session :replay-notifications))))
           (agent-ide--session-metadata-put session :loading-history nil)
           (agent-ide--session-metadata-put session :replay-notifications nil)
           (unwind-protect
               (when loading
                 (agent-ide-transcript-replay session replay))
             (agent-ide--session-metadata-put session :restoring nil)))
         (when (map-contains-key response 'configOptions)
           (agent-ide-config-update session (map-elt response 'configOptions)))
         (dolist (key '(modes models))
           (when (map-contains-key response key)
             (if (eq key 'modes)
                 (setf (agent-ide-session-modes session) (map-elt response key))
               (setf (agent-ide-session-models session) (map-elt response key)))))
         (agent-ide--set-status session "idle")
         (agent-ide-renderer-update-header session)
         (agent-ide-renderer-append-status
          session (if (and (equal method "session/resume") (not has-transcript))
                      "Session restored. Earlier messages are not loaded; you can continue chatting."
                    "Session restored."))
         (unless (agent-ide-renderer-input-active-p session)
           (agent-ide-renderer-create-prompt session)))
       :on-failure (lambda (error) (agent-ide--restore-failed session error))))))

(defun agent-ide-protocol-supports-fork-p (session)
  "Return non-nil when SESSION's initialized backend advertises `session/fork'."
  (let ((caps (agent-ide-session-capabilities session)))
    (and (listp caps)
         (or (map-contains-key (map-elt caps 'sessionCapabilities) 'fork)
             (map-contains-key (map-elt caps 'session_capabilities) 'fork)))))

(defun agent-ide-protocol-fork-session (session source-session-id &optional source-label)
  "Fork SOURCE-SESSION-ID into SESSION over ACP `session/fork'.
Optional SOURCE-LABEL is displayed in the initial status message."
  (if (not (agent-ide-protocol-supports-fork-p session))
      (progn
        (agent-ide--set-status session "failed")
        (agent-ide-renderer-update-header session)
        (agent-ide-renderer-append-error
         session "This backend does not advertise session/fork support"))
    (agent-ide--set-status session "forking")
    (agent-ide-renderer-update-header session)
    (agent-ide-renderer-append-status session "Forking Agent session...")
    (agent-ide-protocol-send-request
     session
     `((:method . "session/fork")
       (:params . ((sessionId . ,source-session-id)
                   (cwd . ,(directory-file-name (agent-ide-session-directory session)))
                   (mcpServers . ,(or (agent-ide--session-metadata-get session :mcp-servers)
                                      agent-ide-mcp-servers)))))
     :on-success
     (lambda (response)
       (let ((new-id (map-elt response 'sessionId)))
         (if (not (and (stringp new-id) (not (string-empty-p new-id))))
             (progn
               (agent-ide--set-status session "failed")
               (agent-ide-renderer-update-header session)
               (agent-ide-renderer-append-error
                session "Invalid session/fork response: missing sessionId"))
           (setf (agent-ide-session-acp-session-id session) new-id)
           (when (map-contains-key response 'configOptions)
             (agent-ide-config-update session (map-elt response 'configOptions)))
           (when (map-contains-key response 'modes)
             (setf (agent-ide-session-modes session) (map-elt response 'modes)))
           (when (map-contains-key response 'models)
             (setf (agent-ide-session-models session) (map-elt response 'models)))
           (when (map-contains-key response 'availableCommands)
             (agent-ide--session-metadata-put
              session :available-commands (map-elt response 'availableCommands)))
           (agent-ide--set-status session "idle")
           (agent-ide-renderer-update-header session)
           (agent-ide-renderer-append-status
            session
            (format "Forked from %s (%s). Conversation context is shared up to this point; ready."
                    (or source-label "session")
                    source-session-id))
           (unless (agent-ide-renderer-input-active-p session)
             (agent-ide-renderer-create-prompt session))
           ;; Preserve source session settings (e.g. mode/model) and fall back
           ;; to configured defaults when the backend resets them on fork.
           (let ((source-options
                  (agent-ide--session-metadata-get session :fork-source-config-options)))
             (agent-ide--session-metadata-put session :fork-source-config-options nil)
             (agent-ide-protocol--apply-session-defaults session source-options)))))
     :on-failure
     (lambda (error)
       (agent-ide--set-status session "failed")
       (agent-ide-renderer-update-header session)
       (agent-ide-renderer-append-error
        session
        (or (map-elt error 'message)
            (format "%S" error)))))))

(defun agent-ide-protocol--prompt-content (prompt &optional attachments)
  "Return text and image content blocks for PROMPT and ATTACHMENTS."
  (vconcat (unless (string-empty-p prompt)
             (list `((type . "text") (text . ,(substring-no-properties prompt)))))
           (mapcar (lambda (item) (plist-get item :content)) attachments)))

(defun agent-ide-protocol-send-prompt (session prompt &optional attachments)
  "Send PROMPT and optional image ATTACHMENTS to SESSION."
  (agent-ide--assert-ready session)
  (when attachments (agent-ide-attachment-check session))
  (agent-ide--session-metadata-put session :has-transcript t)
  (agent-ide--set-status session "running")
  (agent-ide-renderer-update-header session)
  (agent-ide-renderer-reset-stream session)
  (agent-ide-protocol-send-request
   session
   (acp-make-session-prompt-request
    :session-id (agent-ide-session-acp-session-id session)
    :prompt (agent-ide-protocol--prompt-content prompt attachments))
   :on-success (lambda (response)
                 (when-let* ((usage (map-elt response 'usage)))
                   (setf (agent-ide-session-usage session) usage))
                 (agent-ide-renderer-finish-stream session)
                 (agent-ide-renderer-reset-stream session)
                 (agent-ide--set-status session "idle")
                 (agent-ide-renderer-update-header session)
                 (agent-ide-renderer-follow-input session)
                 (when-let* ((stop-reason (map-elt response 'stopReason)))
                   (unless (string= stop-reason "end_turn")
                     (agent-ide-renderer-append-status
                      session
                      (format "Stopped: %s" stop-reason))))
                 (run-hook-with-args 'agent-ide-prompt-response-functions
                                     session response)
                 (when (fboundp 'agent-ide-queue-on-turn-end)
                   (agent-ide-queue-on-turn-end session response)))
   :on-failure (lambda (error)
                 (when attachments (agent-ide-attachment-restore session attachments))
                 (agent-ide-renderer-reset-stream session)
                 (agent-ide--set-status session "idle")
                 (agent-ide-renderer-update-header session)
                 (agent-ide-renderer-follow-input session)
                 (agent-ide-renderer-append-error
                  session
                  (or (map-elt error 'message)
                      (format "%S" error)))
                 (run-hook-with-args 'agent-ide-prompt-failure-functions
                                     session error)
                 (when (fboundp 'agent-ide-queue-on-turn-failure)
                   (agent-ide-queue-on-turn-failure session error)))))

(defun agent-ide-protocol-cancel-permissions (session &optional request-id)
  "Cancel SESSION's pending approvals, or only the one with REQUEST-ID."
  (let (keys failure)
    (maphash (lambda (key record)
               (when (and (plist-get record :permission) (plist-get record :pending)
                          (or (null request-id)
                              (equal request-id (plist-get record :request-id))))
                 (push key keys)))
             (agent-ide-renderer-active-tools session))
    (dolist (key keys)
      (condition-case err
          (agent-ide-renderer-respond-permission session key nil)
        (error (setq failure err))))
    (when failure (signal (car failure) (cdr failure)))))

(defun agent-ide-protocol-cancel-interactions (session &optional request-id)
  "Resolve pending user interactions for SESSION or REQUEST-ID."
  (let (failure)
    (dolist (fn '(agent-ide-protocol-cancel-permissions agent-ide-elicitation-cancel-all))
      (condition-case err (funcall fn session request-id)
        (error (setq failure err))))
    (when failure (signal (car failure) (cdr failure)))))

(defun agent-ide-protocol-cancel (session)
  "Cancel SESSION's pending prompt without trapping an idle session.
Repeated cancellation leaves the original request waiting for its response."
  (unless (agent-ide-session-acp-session-id session)
    (user-error "No active agent ACP session"))
  (cond
   ((equal (agent-ide-session-status session) "interrupting")
    (agent-ide-protocol-cancel-interactions session)
    (message "Interrupt already requested; waiting for the active turn"))
   ((not (and (equal (agent-ide-session-status session) "running")
              (seq-some (lambda (request)
                          (equal (map-elt request :method) "session/prompt"))
                        (agent-ide-session-active-requests session))))
    (user-error "No active turn to cancel"))
   (t
    (let ((client (agent-ide-session-client session)))
      ;; Set this before sending: a prompt response dispatched while sending
      ;; must be allowed to leave the session idle, rather than overwritten.
      (agent-ide--set-status session "interrupting")
      (condition-case err
          (acp-send-notification
           :client client
           :notification (acp-make-session-cancel-notification
                          :session-id (agent-ide-session-acp-session-id session)
                          :reason "User cancelled"))
        (error
         (when (and (eq client (agent-ide-session-client session))
                    (equal (agent-ide-session-status session) "interrupting"))
           (agent-ide--set-status session "running")
           (agent-ide-renderer-update-header session))
         (signal (car err) (cdr err)))))
    (agent-ide-renderer-update-header session)
    (agent-ide-protocol-cancel-interactions session)
    (agent-ide-renderer-append-status session "Interrupt requested."))))

(defun agent-ide-protocol-respond-permission (session request-id option-id)
  "Respond to SESSION permission REQUEST-ID with OPTION-ID.
When OPTION-ID is nil, cancel the request."
  (acp-send-response
   :client (agent-ide-session-client session)
   :response (acp-make-session-request-permission-response
              :request-id request-id
              :option-id option-id
              :cancelled (not option-id))))

(defun agent-ide-protocol--resolve-path (session path)
  "Resolve PATH relative to SESSION directory."
  (expand-file-name path (agent-ide-session-directory session)))

(defun agent-ide-protocol--extract-buffer-text (buffer line limit)
  "Extract text from BUFFER starting at LINE for LIMIT lines."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (save-excursion
        (goto-char (point-min))
        (when (and line (> line 1))
          (forward-line (1- line)))
        (let ((start (point)))
          (if limit
              (forward-line limit)
            (goto-char (point-max)))
          (buffer-substring-no-properties start (point)))))))

(defun agent-ide-protocol-handle-fs-read (session request)
  "Handle fs/read_text_file REQUEST for SESSION."
  (condition-case err
      (let* ((path (agent-ide-protocol--resolve-path
                    session
                    (agent-ide--get-in request '(params path))))
             (line (or (agent-ide--get-in request '(params line)) 1))
             (limit (agent-ide--get-in request '(params limit)))
             (buffer (find-buffer-visiting path))
             (content (if buffer
                          (agent-ide-protocol--extract-buffer-text buffer line limit)
                        (with-temp-buffer
                          (insert-file-contents path)
                          (agent-ide-protocol--extract-buffer-text
                           (current-buffer) line limit)))))
        (acp-send-response
         :client (agent-ide-session-client session)
         :response (acp-make-fs-read-text-file-response
                    :request-id (map-elt request 'id)
                    :content content)))
    (file-missing
     (acp-send-response
      :client (agent-ide-session-client session)
      :response (acp-make-fs-read-text-file-response
                 :request-id (map-elt request 'id)
                 :error (acp-make-error
                         :code -32002
                         :message "Resource not found"))))
    (error
     (acp-send-response
      :client (agent-ide-session-client session)
      :response (acp-make-fs-read-text-file-response
                 :request-id (map-elt request 'id)
                 :error (acp-make-error
                         :code -32603
                         :message (error-message-string err)))))))

(defun agent-ide-protocol-handle-fs-write (session request)
  "Handle fs/write_text_file REQUEST for SESSION."
  (condition-case err
      (let* ((path (agent-ide-protocol--resolve-path
                    session
                    (agent-ide--get-in request '(params path))))
             (content (or (agent-ide--get-in request '(params content)) ""))
             (dir (file-name-directory path))
             (buffer (find-buffer-visiting path)))
        (when (and dir (not (file-directory-p dir)))
          (make-directory dir t))
        (if buffer
            (with-temp-buffer
              (insert content)
              (let ((source (current-buffer)))
                (with-current-buffer buffer
                  (let ((inhibit-read-only t))
                    (save-restriction
                      (widen)
                      (if (fboundp 'replace-region-contents)
                          (replace-region-contents (point-min) (point-max) source)
                        (with-suppressed-warnings ((obsolete replace-buffer-contents))
                          (replace-buffer-contents source))))
                    (basic-save-buffer)))))
          (with-temp-file path
            (insert content)))
        (acp-send-response
         :client (agent-ide-session-client session)
         :response (acp-make-fs-write-text-file-response
                    :request-id (map-elt request 'id)))
        (agent-ide-renderer-append-status
         session
         (format "Wrote %s" (abbreviate-file-name path))))
    (error
     (acp-send-response
      :client (agent-ide-session-client session)
      :response (acp-make-fs-write-text-file-response
                 :request-id (map-elt request 'id)
                 :error (acp-make-error
                         :code -32603
                         :message (error-message-string err)))))))

(provide 'agent-ide-protocol)

;;; agent-ide-protocol.el ends here
