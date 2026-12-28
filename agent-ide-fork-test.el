;;; agent-ide-fork-test.el --- Tests for ACP session/fork -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'agent-ide)

(ert-deftest agent-ide-fork-capability-detection ()
  "Fork capability detection supports camelCase and snake_case ACP fields."
  (let ((s (agent-ide--make-session)))
    (should-not (agent-ide-protocol-supports-fork-p s))
    (setf (agent-ide-session-capabilities s) '((sessionCapabilities (resume))))
    (should-not (agent-ide-protocol-supports-fork-p s))
    (setf (agent-ide-session-capabilities s) '((sessionCapabilities (fork))))
    (should (agent-ide-protocol-supports-fork-p s))
    (setf (agent-ide-session-capabilities s) '((session_capabilities (fork))))
    (should (agent-ide-protocol-supports-fork-p s))))

(ert-deftest agent-ide-fork-creates-independent-session-and-sends-request ()
  "Forking opens a new buffer, copies config/history, and sends `session/fork'."
  (let* ((dir (file-name-as-directory (expand-file-name temporary-file-directory)))
         (agent-ide--sessions nil)
         (agent-ide--session-metadata (make-hash-table :test 'eq))
         (sent-requests nil)
         (source nil)
         (forked nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-ide--make-client)
                   (lambda (_s) '((:mock . t))))
                  ((symbol-function 'agent-ide--subscribe-client) #'ignore)
                  ((symbol-function 'agent-ide--display-buffer) #'ignore)
                  ((symbol-function 'agent-ide-protocol-send-request)
                   (lambda (s req &rest args)
                     (push (cons s req) sent-requests)
                     (pcase (map-elt req :method)
                       ("initialize"
                        (funcall (plist-get args :on-success)
                                 '((agentCapabilities
                                    . ((sessionCapabilities (fork)))))))
                       ("session/fork"
                        (funcall (plist-get args :on-success)
                                 '((sessionId . "forked-456")
                                   (configOptions
                                    . [((id . "model") (category . "model")
                                        (type . "select") (currentValue . "sonnet")
                                        (options . [((value . "sonnet") (name . "Sonnet"))]))])
                                   (availableCommands
                                    . [((name . "review") (description . "Review code"))]))))))))
          (setq source (agent-ide--create-session
                        dir t '(:backend "agy"
                                :command ("agy" "acp")
                                :environment ("FOO=1")
                                :mcp-servers [])))
          (setf (agent-ide-session-acp-session-id source) "orig-123"
                (agent-ide-session-initialized source) t
                (agent-ide-session-capabilities source) '((sessionCapabilities (fork)))
                (agent-ide-session-status source) "idle"
                (agent-ide-session-prompt-history source) '("second prompt" "first prompt"))
          (agent-ide--session-metadata-put source :title "Feature work")
          (with-current-buffer (agent-ide-session-buffer source)
            (setq forked (agent-ide-fork)))
          (should (agent-ide-session-p forked))
          (should-not (eq forked source))
          (should-not (eq (agent-ide-session-buffer forked)
                          (agent-ide-session-buffer source)))
          ;; Fork request parameters verified.
          (let ((fork-req (cdr (cl-find-if
                                (lambda (pair)
                                  (equal (map-elt (cdr pair) :method) "session/fork"))
                                sent-requests))))
            (should fork-req)
            (should (equal (agent-ide--get-in fork-req '(:params sessionId)) "orig-123"))
            (should (equal (agent-ide--get-in fork-req '(:params cwd))
                           (directory-file-name dir))))
          ;; Forked session state adopted cleanly.
          (should (equal (agent-ide-session-acp-session-id forked) "forked-456"))
          (should (equal (agent-ide-session-status forked) "idle"))
          (should (equal (agent-ide--session-backend forked) "agy"))
          (should (equal (agent-ide--session-title forked) "Feature work (fork)"))
          (should (equal (agent-ide--session-metadata-get forked :command) '("agy" "acp")))
          (should (equal (agent-ide--session-metadata-get forked :environment) '("FOO=1")))
          (should (equal (agent-ide-session-prompt-history forked)
                         '("second prompt" "first prompt")))
          (should (agent-ide-renderer-input-active-p forked))
          (should (equal (agent-ide-renderer--model-label forked) "sonnet"))
          ;; Source session remains completely untouched.
          (should (equal (agent-ide-session-acp-session-id source) "orig-123"))
          (should (equal (agent-ide--session-title source) "Feature work")))
      (dolist (s (copy-sequence agent-ide--sessions))
        (when (buffer-live-p (agent-ide-session-buffer s))
          (kill-buffer (agent-ide-session-buffer s)))))))

(ert-deftest agent-ide-fork-rejects-unsupported-backend-and-missing-id ()
  "Forking fails fast when session has no ID or backend lacks `fork' capability."
  (let* ((dir (file-name-as-directory (expand-file-name temporary-file-directory)))
         (agent-ide--sessions nil)
         (agent-ide--session-metadata (make-hash-table :test 'eq))
         (source (agent-ide--create-session dir t)))
    (unwind-protect
        (with-current-buffer (agent-ide-session-buffer source)
          ;; No session ID yet.
          (should-error (agent-ide-fork) :type 'user-error)
          ;; Backend initialized without fork capability.
          (setf (agent-ide-session-acp-session-id source) "orig-123"
                (agent-ide-session-initialized source) t
                (agent-ide-session-capabilities source) '((sessionCapabilities (resume))))
          (should-not (agent-ide-menu--can-fork-p))
          (should-error (agent-ide-fork) :type 'user-error))
      (dolist (s (copy-sequence agent-ide--sessions))
        (when (buffer-live-p (agent-ide-session-buffer s))
          (kill-buffer (agent-ide-session-buffer s)))))))

(ert-deftest agent-ide-fork-supports-custom-directory-and-handles-failure ()
  "Forking accepts a custom directory and reports RPC failure cleanly."
  (let* ((dir (file-name-as-directory (expand-file-name temporary-file-directory)))
         (worktree (make-temp-file "agent-ide-wt-" t))
         (agent-ide--sessions nil)
         (agent-ide--session-metadata (make-hash-table :test 'eq))
         (seen-cwd nil)
         (source nil)
         (forked nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-ide--make-client)
                   (lambda (_s) '((:mock . t))))
                  ((symbol-function 'agent-ide--subscribe-client) #'ignore)
                  ((symbol-function 'agent-ide--display-buffer) #'ignore)
                  ((symbol-function 'agent-ide-protocol-send-request)
                   (lambda (_s req &rest args)
                     (pcase (map-elt req :method)
                       ("initialize"
                        (funcall (plist-get args :on-success)
                                 '((agentCapabilities . ((sessionCapabilities (fork)))))))
                       ("session/fork"
                        (setq seen-cwd (agent-ide--get-in req '(:params cwd)))
                        (funcall (plist-get args :on-failure)
                                 '((message . "fork not permitted"))))))))
          (setq source (agent-ide--create-session dir t))
          (setf (agent-ide-session-acp-session-id source) "orig-999"
                (agent-ide-session-initialized source) t
                (agent-ide-session-capabilities source) '((sessionCapabilities (fork)))
                (agent-ide-session-status source) "idle")
          (setq forked (agent-ide--fork-session source worktree))
          (should (equal seen-cwd (directory-file-name (expand-file-name worktree))))
          (should (equal (agent-ide-session-status forked) "failed"))
          (with-current-buffer (agent-ide-session-buffer forked)
            (should (string-match-p "fork not permitted" (buffer-string))))
          ;; Source stays idle and intact.
          (should (equal (agent-ide-session-status source) "idle")))
      (dolist (s (copy-sequence agent-ide--sessions))
        (when (buffer-live-p (agent-ide-session-buffer s))
          (kill-buffer (agent-ide-session-buffer s))))
      (when (file-directory-p worktree)
        (delete-directory worktree t)))))

(ert-deftest agent-ide-fork-applies-source-and-default-config-options ()
  "Forking carries over source mode/model and applies default config options."
  (let* ((dir (file-name-as-directory (expand-file-name temporary-file-directory)))
         (agent-ide--sessions nil)
         (agent-ide--session-metadata (make-hash-table :test 'eq))
         (agent-ide-default-config-options '(("mode" . "auto")
                                             ("thought_level" . "high")))
         (set-calls nil)
         (source nil)
         (forked nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-ide--make-client)
                   (lambda (_s) '((:mock . t))))
                  ((symbol-function 'agent-ide--subscribe-client) #'ignore)
                  ((symbol-function 'agent-ide--display-buffer) #'ignore)
                  ((symbol-function 'acp-make-initialize-request)
                   (lambda (&rest _) '((:method . "initialize"))))
                  ((symbol-function 'agent-ide-protocol-send-request)
                   (lambda (_s req &rest args)
                     (pcase (map-elt req :method)
                       ("initialize"
                        (funcall (plist-get args :on-success)
                                 '((agentCapabilities
                                    . ((sessionCapabilities (fork)))))))
                       ("session/fork"
                        ;; Backend resets mode to "default" on fork.
                        (funcall (plist-get args :on-success)
                                 '((sessionId . "forked-789")
                                   (configOptions
                                    . [((id . "mode") (category . "mode")
                                        (type . "select") (currentValue . "default")
                                        (options . [((value . "default") (name . "Default"))
                                                    ((value . "auto") (name . "Auto"))
                                                    ((value . "plan") (name . "Plan"))]))
                                       ((id . "thought_level") (category . "thought_level")
                                        (type . "select") (currentValue . "medium")
                                        (options . [((value . "medium") (name . "Medium"))
                                                    ((value . "high") (name . "High"))]))]))))
                       ("session/set_config_option"
                        (let ((cid (agent-ide--get-in req '(:params configId)))
                              (val (agent-ide--get-in req '(:params value))))
                          (push (cons cid val) set-calls)
                          (funcall (plist-get args :on-success)
                                   `((configOptions
                                      . [((id . "mode") (category . "mode")
                                          (type . "select")
                                          (currentValue . ,(if (equal cid "mode") val "auto"))
                                          (options . [((value . "default") (name . "Default"))
                                                      ((value . "auto") (name . "Auto"))
                                                      ((value . "plan") (name . "Plan"))]))
                                         ((id . "thought_level") (category . "thought_level")
                                          (type . "select")
                                          (currentValue . ,(if (equal cid "thought_level") val "medium"))
                                          (options . [((value . "medium") (name . "Medium"))
                                                      ((value . "high") (name . "High"))]))])))))))))
          (setq source (agent-ide--create-session dir t))
          (setf (agent-ide-session-acp-session-id source) "orig-789"
                (agent-ide-session-initialized source) t
                (agent-ide-session-capabilities source) '((sessionCapabilities (fork)))
                (agent-ide-session-status source) "idle")
          ;; Source was explicitly switched to "plan"; thought_level not set on source.
          (agent-ide--session-metadata-put
           source :config-options
           '[((id . "mode") (category . "mode") (type . "select")
              (currentValue . "plan")
              (options . [((value . "default") (name . "Default"))
                          ((value . "auto") (name . "Auto"))
                          ((value . "plan") (name . "Plan"))]))])
          (setq forked (agent-ide--fork-session source))
          ;; Source's "plan" overrides default "auto"; default "high" applies for thought_level.
          (should (equal (nreverse set-calls)
                         '(("mode" . "plan")
                           ("thought_level" . "high")))))
      (dolist (s (copy-sequence agent-ide--sessions))
        (when (buffer-live-p (agent-ide-session-buffer s))
          (kill-buffer (agent-ide-session-buffer s)))))))

(provide 'agent-ide-fork-test)

;;; agent-ide-fork-test.el ends here
