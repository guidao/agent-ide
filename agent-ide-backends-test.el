;;; agent-ide-backends-test.el --- Multi-backend configuration tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)

(unless (or (featurep 'acp) (require 'acp nil t))
  (provide 'acp))

(require 'agent-ide-core)
(require 'agent-ide-config)
(require 'agent-ide-renderer)
(require 'agent-ide-protocol)
(require 'agent-ide-session-mode)
(require 'agent-ide-session)
(require 'agent-ide-sidebar)
(require 'agent-ide-tab-line)
(require 'agent-ide-inline)

(defun agent-ide-backends-test--cleanup ()
  "Kill live test sessions and reset global backend state."
  (dolist (session (copy-sequence agent-ide--sessions))
    (when-let* ((buf (agent-ide-session-buffer session)))
      (when (buffer-live-p buf)
        (let ((kill-buffer-hook nil))
          (kill-buffer buf))))
    (remhash session agent-ide--session-metadata))
  (setq agent-ide--sessions nil
        agent-ide--last-backend nil))

(defmacro agent-ide-backends-test--with-env (&rest body)
  "Run BODY with isolated session and backend globals."
  (declare (indent 0))
  `(let ((agent-ide--sessions nil)
         (agent-ide--session-metadata (make-hash-table :test 'eq))
         (agent-ide-backends nil)
         (agent-ide-default-backend nil)
         (agent-ide--last-backend nil)
         (agent-ide-command '("legacy-agent" "acp"))
         (agent-ide-environment '("GLOBAL=1"))
         (agent-ide-mcp-servers [((name . "global-mcp"))])
         (agent-ide-model "global-model")
         (agent-ide-default-config-options '(("mode" . "global"))))
     (unwind-protect
         (progn ,@body)
       (agent-ide-backends-test--cleanup))))

(ert-deftest agent-ide-backends-legacy-mode-uses-global-config-without-prompting ()
  (agent-ide-backends-test--with-env
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (ert-fail "Must not prompt when agent-ide-backends is nil"))))
      (let ((config (agent-ide--read-backend)))
        (should-not (plist-get config :backend))
        (should (equal (plist-get config :command) '("legacy-agent" "acp")))
        (should (equal (plist-get config :environment) '("GLOBAL=1")))
        (should (equal (plist-get config :mcp-servers) [((name . "global-mcp"))]))
        (should-not (plist-member config :model))
        (should-not (plist-member config :default-config-options))))))

(ert-deftest agent-ide-backends-single-entry-auto-selects-without-prompting ()
  (agent-ide-backends-test--with-env
    (setq agent-ide-backends '(("agy" :command ("agy" "acp"))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (ert-fail "Must not prompt for a single backend"))))
      (let ((config (agent-ide--read-backend)))
        (should (equal (plist-get config :backend) "agy"))
        (should (equal (plist-get config :command) '("agy" "acp")))
        (should (equal (plist-get config :environment) '("GLOBAL=1")))
        (should (equal (plist-get config :mcp-servers) [((name . "global-mcp"))]))))))

(ert-deftest agent-ide-backends-supports-plist-overrides-and-command-shorthand ()
  (agent-ide-backends-test--with-env
    (setq agent-ide-backends
          '(("agy" "agy" "acp")
            ("codex"
             :command ("codex-acp")
             :environment ("OPENAI_API_KEY=test")
             :mcp-servers []
             :model nil
             :default-config-options (("mode" . "full-auto")))))
    (let ((agy (agent-ide--find-backend "agy"))
          (codex (agent-ide--find-backend 'codex)))
      (should (equal (plist-get agy :backend) "agy"))
      (should (equal (plist-get agy :command) '("agy" "acp")))
      (should (equal (plist-get agy :environment) '("GLOBAL=1")))
      (should-not (plist-member agy :model))
      (should-not (plist-member agy :default-config-options))

      (should (equal (plist-get codex :backend) "codex"))
      (should (equal (plist-get codex :command) '("codex-acp")))
      (should (equal (plist-get codex :environment) '("OPENAI_API_KEY=test")))
      (should (equal (plist-get codex :mcp-servers) []))
      (should (plist-member codex :model))
      (should-not (plist-get codex :model))
      (should (equal (plist-get codex :default-config-options)
                     '(("mode" . "full-auto")))))))

(ert-deftest agent-ide-backends-read-prompts-in-order-with-annotations-and-remembers-last ()
  (agent-ide-backends-test--with-env
    (setq agent-ide-backends
          '(("agy" :command ("agy" "acp"))
            ("codex" :command ("codex-acp" "--stdio")))
          agent-ide-default-backend "codex")
    (let (seen-defaults)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table _pred require-match _init _hist default &rest _)
                   (should require-match)
                   (push default seen-defaults)
                   (let* ((metadata (completion-metadata "" table nil))
                          (annot (completion-metadata-get metadata 'annotation-function)))
                     (should (eq (completion-metadata-get metadata 'display-sort-function) 'identity))
                     (should (equal (all-completions "" table) '("agy" "codex")))
                     (should (string-match-p "agy acp" (funcall annot "agy")))
                     (should (string-match-p "codex-acp --stdio" (funcall annot "codex"))))
                   "agy")))
        (let ((first (agent-ide--read-backend)))
          (should (equal (plist-get first :backend) "agy"))
          (should (equal agent-ide--last-backend "agy")))
        (let ((second (agent-ide--read-backend)))
          (should (equal (plist-get second :backend) "agy"))))
      (should (equal (nreverse seen-defaults) '("codex" "agy"))))))

(ert-deftest agent-ide-backends-create-session-sets-buffer-name-and-metadata ()
  (agent-ide-backends-test--with-env
    (setq agent-ide-backends
          '(("agy" :command ("agy" "acp") :model "gemini-pro")
            ("codex" :command ("codex-acp") :environment ("CODEX=1") :model nil)))
    (let ((clients nil))
      (cl-letf (((symbol-function 'acp-make-client)
                 (lambda (&rest args)
                   (push args clients)
                   (list (cons :args args))))
                ((symbol-function 'acp-subscribe-to-notifications) #'ignore)
                ((symbol-function 'acp-subscribe-to-requests) #'ignore)
                ((symbol-function 'acp-subscribe-to-errors) #'ignore)
                ((symbol-function 'agent-ide-renderer--ensure-header-icon-animation) #'ignore))
        (let ((s1 (agent-ide--create-session "/tmp/myproj" nil "agy"))
              (s2 (agent-ide--create-session "/tmp/myproj" nil "codex")))
          (should (equal (buffer-name (agent-ide-session-buffer s1)) "*agent:agy:myproj*"))
          (should (equal (buffer-name (agent-ide-session-buffer s2)) "*agent:codex:myproj*"))
          (should (equal (agent-ide--session-backend s1) "agy"))
          (should (equal (agent-ide--session-backend s2) "codex"))
          (should (equal (agent-ide--session-metadata-get s1 :command) '("agy" "acp")))
          (should (equal (agent-ide--session-metadata-get s2 :command) '("codex-acp")))
          (should (equal (agent-ide--session-metadata-get s2 :environment) '("CODEX=1")))
          (should (equal (agent-ide--session-metadata-get s1 :model) "gemini-pro"))
          (should (agent-ide--session-metadata-contains-p s2 :model))
          (should-not (agent-ide--session-metadata-get s2 :model))
          ;; Most recent client created was codex.
          (should (equal (plist-get (car clients) :command) "codex-acp"))
          (should (equal (plist-get (cadr clients) :command) "agy")))))))

(ert-deftest agent-ide-backends-protocol-new-session-respects-backend-model-and-config ()
  (agent-ide-backends-test--with-env
    (setq agent-ide-model "global-model"
          agent-ide-default-config-options '(("mode" . "global")))
    (with-temp-buffer
      (agent-ide-session-mode)
      (let* ((session (agent-ide--make-session
                       :directory default-directory
                       :buffer (current-buffer)
                       :initialized t
                       :status "starting"
                       :tool-calls (make-hash-table :test 'equal)))
             sent)
        (setq-local agent-ide--session session)
        (agent-ide-renderer-initialize-buffer session)
        ;; Explicit :model nil suppresses global agent-ide-model; backend options override global.
        (agent-ide--session-metadata-put session :model nil)
        (agent-ide--session-metadata-put session :default-config-options '(("mode" . "codex-auto")))
        (cl-letf (((symbol-function 'acp-make-session-new-request)
                   (lambda (&rest args)
                     `((:method . "session/new") (:params . ,args))))
                  ((symbol-function 'agent-ide-protocol-send-request)
                   (lambda (_session request &rest callbacks)
                     (push request sent)
                     (pcase (map-elt request :method)
                       ("session/new"
                        (funcall (plist-get callbacks :on-success)
                                 '((sessionId . "s1")
                                   (configOptions
                                    . [((id . "mode") (category . "mode") (type . "select")
                                        (currentValue . "default")
                                        (options . [((value . "default"))
                                                    ((value . "global"))
                                                    ((value . "codex-auto"))]))]))))
                       ("session/set_config_option"
                        (funcall (plist-get callbacks :on-success) '())))))
                  ((symbol-function 'agent-ide-protocol-set-model)
                   (lambda (&rest _) (ert-fail "Explicit :model nil must not apply global model"))))
          (agent-ide-protocol-new-session session))
        (setq sent (nreverse sent))
        (should (equal (mapcar (lambda (r) (map-elt r :method)) sent)
                       '("session/new" "session/set_config_option")))
        (should (equal (agent-ide--get-in (cadr sent) '(:params value)) "codex-auto"))))))

(ert-deftest agent-ide-backends-interactive-commands-prompt-and-restart-preserves-backend ()
  (agent-ide-backends-test--with-env
    (setq agent-ide-backends
          '(("agy" :command ("agy" "acp"))
            ("codex" :command ("codex-acp"))))
    (let (started)
      (cl-letf (((symbol-function 'agent-ide--working-directory) (lambda () "/tmp/demo/"))
                ((symbol-function 'completing-read) (lambda (&rest _) "codex"))
                ((symbol-function 'agent-ide--start-session)
                 (lambda (&optional dir backend)
                   (push (list dir (plist-get backend :backend) (plist-get backend :command))
                         started)
                   'started)))
        ;; Interactive `agent-ide' prompts when no session exists in project.
        (call-interactively #'agent-ide)
        ;; Interactive `agent-ide-new-session' prompts.
        (call-interactively #'agent-ide-new-session))
      (should (equal (nreverse started)
                     '(("/tmp/demo/" "codex" ("codex-acp"))
                       (nil "codex" ("codex-acp")))))))
  ;; `agent-ide-restart' preserves current backend; prefix arg prompts for new backend.
  (agent-ide-backends-test--with-env
    (setq agent-ide-backends
          '(("agy" :command ("agy" "acp"))
            ("codex" :command ("codex-acp"))))
    (let (restarted)
      (cl-letf (((symbol-function 'acp-make-client) (lambda (&rest _) '((:fake . t))))
                ((symbol-function 'acp-subscribe-to-notifications) #'ignore)
                ((symbol-function 'acp-subscribe-to-requests) #'ignore)
                ((symbol-function 'acp-subscribe-to-errors) #'ignore)
                ((symbol-function 'acp-shutdown) #'ignore)
                ((symbol-function 'agent-ide-renderer--ensure-header-icon-animation) #'ignore)
                ((symbol-function 'agent-ide--start-session)
                 (lambda (dir backend) (setq restarted (list dir backend)))))
        (let ((s (agent-ide--create-session "/tmp/demo" nil "codex")))
          (with-current-buffer (agent-ide-session-buffer s)
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) (ert-fail "Plain restart must not prompt"))))
              (agent-ide-restart)))
          (should (equal (plist-get (cadr restarted) :backend) "codex"))
          (should (equal (plist-get (cadr restarted) :command) '("codex-acp"))))
        (let ((s (agent-ide--create-session "/tmp/demo" nil "codex")))
          (with-current-buffer (agent-ide-session-buffer s)
            (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "agy")))
              (agent-ide-restart t)))
          (should (equal (plist-get (cadr restarted) :backend) "agy"))
          (should (equal (plist-get (cadr restarted) :command) '("agy" "acp"))))))))

(ert-deftest agent-ide-backends-resume-outside-session-prompts-and-preserves-backend-name ()
  (agent-ide-backends-test--with-env
    (setq agent-ide-backends
          '(("agy" :command ("agy" "acp"))
            ("codex" :command ("codex-acp"))))
    (let (fetched resumed)
      (with-temp-buffer
        (setq default-directory "/tmp/")
        (cl-letf (((symbol-function 'agent-ide--working-directory) (lambda () "/tmp/"))
                  ((symbol-function 'completing-read)
                   (lambda (prompt collection &rest _)
                     (if (string-match-p "backend" prompt)
                         "codex"
                       (car (all-completions "" collection)))))
                  ((symbol-function 'agent-ide-history-fetch)
                   (lambda (cmd env dir)
                     (setq fetched (list cmd env dir))
                     '(((sessionId . "s-codex") (cwd . "/tmp") (title . "Fix bug")))))
                  ((symbol-function 'agent-ide--resume-entry)
                   (lambda (entry) (setq resumed entry))))
          (call-interactively #'agent-ide-resume)))
      (should (equal (car fetched) '("codex-acp")))
      (should (equal (map-elt resumed 'backend) "codex"))
      (should (equal (map-elt resumed 'command) '("codex-acp"))))))

(ert-deftest agent-ide-backends-ui-displays-backend-in-header-sidebar-and-tab-line ()
  (agent-ide-backends-test--with-env
    (let* ((buf (get-buffer-create "*agent:agy:proj*"))
           (session (agent-ide--make-session
                     :directory "/tmp/proj/"
                     :buffer buf
                     :status "idle"
                     :tool-calls (make-hash-table :test 'equal)
                     :models [((id . "m1") (name . "Gemini") (isDefault . t))])))
      (push session agent-ide--sessions)
      (agent-ide--session-metadata-put session :backend "agy")
      (with-current-buffer buf
        (agent-ide-session-mode)
        (setq-local agent-ide--session session))
      ;; Header summary includes backend and model.
      (should (string-match-p "agy · Gemini"
                              (substring-no-properties
                               (agent-ide-renderer--header-summary session))))
      ;; Sidebar line 2 includes backend and model.
      (should (string-match-p "agy · Gemini"
                              (substring-no-properties
                               (agent-ide-sidebar--format-line2 session))))
      ;; Tab-line label and tooltip include backend.
      (should (equal (agent-ide-tab-line--session-label session) "agy · proj"))
      (should (string-match-p "Backend: agy"
                              (agent-ide-tab-line--tooltip session "idle"))))))

(provide 'agent-ide-backends-test)
;;; agent-ide-backends-test.el ends here
