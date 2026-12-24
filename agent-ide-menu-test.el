;;; agent-ide-menu-test.el --- Tests for agent-ide-menu transient hub -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'agent-ide)

(defun agent-ide-menu-test--session ()
  "Create a live test session in the current buffer."
  (let ((session (agent-ide--make-session
                  :directory default-directory
                  :buffer (current-buffer)
                  :tool-calls (make-hash-table :test 'equal)
                  :acp-session-id "menu-session"
                  :status "idle")))
    (setq-local agent-ide--session session)
    (agent-ide-renderer-initialize-buffer session)
    (agent-ide-renderer-create-prompt session)
    session))

(ert-deftest agent-ide-menu-is-bound-and-defined ()
  "Transient prefix `agent-ide-menu' is defined and bound globally and in session buffers."
  (should (commandp 'agent-ide-menu))
  (should (get 'agent-ide-menu 'transient--prefix))
  (should (eq (lookup-key global-map (kbd "C-,"))
              #'agent-ide-menu))
  (should (eq (lookup-key agent-ide-session-mode-map (kbd "C-,"))
              #'agent-ide-menu))
  (should (eq (lookup-key agent-ide-session-mode-map (kbd "C-c ?"))
              #'agent-ide-menu)))

(ert-deftest agent-ide-menu-global-key-can-be-changed-or-disabled ()
  "Changing or disabling `agent-ide-menu-global-key' updates `global-map' cleanly."
  (let ((orig-key agent-ide-menu-global-key)
        (orig-bound agent-ide-menu--bound-global-key)
        (orig-global (lookup-key global-map (kbd "C-,"))))
    (unwind-protect
        (progn
          (agent-ide-menu--apply-global-key "C-c C-.")
          (should-not (eq (lookup-key global-map (kbd "C-,")) #'agent-ide-menu))
          (should (eq (lookup-key global-map (kbd "C-c C-.")) #'agent-ide-menu))
          (agent-ide-menu--apply-global-key nil)
          (should-not (eq (lookup-key global-map (kbd "C-c C-.")) #'agent-ide-menu)))
      (agent-ide-menu--apply-global-key nil)
      (define-key global-map (kbd "C-,") orig-global)
      (setq agent-ide-menu-global-key orig-key
            agent-ide-menu--bound-global-key orig-bound))))

(ert-deftest agent-ide-menu-header-reflects-live-session-state ()
  "Dynamic menu header shows backend, model, mode, status, context, and queue."
  (let ((agent-ide--sessions nil))
    (with-temp-buffer
      (should (string-match-p "No active session" (agent-ide-menu--header)))))
  (with-temp-buffer
    (agent-ide-session-mode)
    (let* ((session (agent-ide-menu-test--session))
           (agent-ide--sessions (list session)))
      (agent-ide--session-metadata-put session :backend "agy")
      (agent-ide--session-metadata-put session :title "Refactor parser")
      (agent-ide--session-metadata-put
       session :config-options
       '(((id . "model") (category . "model") (type . "select")
          (currentValue . "sonnet")
          (options . [((value . "sonnet") (name . "Claude Sonnet"))]))
         ((id . "mode") (category . "mode") (type . "select")
          (currentValue . "auto")
          (options . [((value . "auto") (name . "Auto"))]))))
      (agent-ide--session-metadata-put session :context-usage '((used . 20) (size . 100)))
      (setf (agent-ide-session-status session) "running")
      (agent-ide-queue-enqueue session "follow up")
      (let ((header (agent-ide-menu--header)))
        (should (string-match-p "agy" header))
        (should (string-match-p "Refactor parser" header))
        (should (string-match-p "sonnet" header))
        (should (string-match-p "Auto" header))
        (should (string-match-p "running" header))
        (should (string-match-p "context left: 80%" header))
        (should (string-match-p "1 queued" header)))
      (should (string-match-p "Enqueue prompt" (agent-ide-menu--desc-submit)))
      (should (string-match-p "Manage queue (1)" (agent-ide-menu--desc-queue)))
      (should (string-match-p "sonnet" (agent-ide-menu--desc-model)))
      (should (string-match-p "Auto" (agent-ide-menu--desc-config))))))

(ert-deftest agent-ide-menu-wrappers-operate-on-project-session-from-source-buffer ()
  "Menu action wrappers target the project session even when called from another buffer."
  (let* ((session-buf (generate-new-buffer " *agent-menu-test*"))
         (session nil)
         (selected nil)
         (agent-ide--sessions nil))
    (unwind-protect
        (progn
          (with-current-buffer session-buf
            (agent-ide-session-mode)
            (setq session (agent-ide-menu-test--session))
            (push session agent-ide--sessions)
            (agent-ide-renderer-insert-permission
             session "perm-menu" "echo hi" "Command: echo hi"
             [((optionId . "allow") (kind . "allow_once") (name . "Allow"))
              ((optionId . "always") (kind . "allow_always") (name . "Always"))]
             (lambda (opt) (setq selected opt))))
          (with-temp-buffer
            (should (eq (agent-ide-menu--session) session))
            (should (agent-ide-menu--has-permission-p))
            (should (string-match-p "awaiting approval" (agent-ide-menu--header)))
            (agent-ide-menu-approve-always)
            (should (equal selected "always"))
            (should-not (agent-ide-menu--has-permission-p))))
      (when (buffer-live-p session-buf)
        (kill-buffer session-buf)))))

(ert-deftest agent-ide-menu-toggles-header-line-and-activity-bar ()
  "View toggles flip custom variables and update dynamic descriptions."
  (let ((agent-ide-show-header-line nil)
        (agent-ide-activity-bar-enable t)
        (agent-ide--sessions nil))
    (should (string-match-p "\\[off\\]" (agent-ide-menu--desc-header-line)))
    (agent-ide-menu-toggle-header-line)
    (should agent-ide-show-header-line)
    (should (string-match-p "\\[on\\]" (agent-ide-menu--desc-header-line)))
    (should (string-match-p "\\[on\\]" (agent-ide-menu--desc-activity-bar)))
    (agent-ide-menu-toggle-activity-bar)
    (should-not agent-ide-activity-bar-enable)
    (should (string-match-p "\\[off\\]" (agent-ide-menu--desc-activity-bar)))))

(provide 'agent-ide-menu-test)

;;; agent-ide-menu-test.el ends here
