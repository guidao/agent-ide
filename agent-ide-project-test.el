;;; agent-ide-project-test.el --- Tests for project tracking and switching -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)

(unless (or (featurep 'acp) (require 'acp nil t))
  (provide 'acp))

(require 'agent-ide)

(defun agent-ide-project-test--cleanup-sessions ()
  "Kill live test sessions and reset global session state."
  (dolist (session (copy-sequence agent-ide--sessions))
    (when-let* ((buf (agent-ide-session-buffer session)))
      (when (buffer-live-p buf)
        (let ((kill-buffer-hook nil))
          (kill-buffer buf))))
    (remhash session agent-ide--session-metadata))
  (setq agent-ide--sessions nil))

(defmacro agent-ide-project-test--with-env (&rest body)
  "Run BODY with isolated temp project directories and persistence file."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "agent-ide-proj-test-" t)))
          (dir-a (file-name-as-directory (expand-file-name "alpha" root)))
          (dir-b (file-name-as-directory (expand-file-name "beta" root)))
          (dir-c (file-name-as-directory (expand-file-name "gamma" root)))
          (store-file (expand-file-name "projects.eld" root))
          (agent-ide-projects-file store-file)
          (agent-ide-projects-max-entries 50)
          (agent-ide-project--list nil)
          (agent-ide-project--loaded-file :unloaded)
          (agent-ide--sessions nil)
          (agent-ide--session-metadata (make-hash-table :test 'eq))
          (agent-ide-backends nil)
          (agent-ide-command '("test-agent" "acp")))
     (make-directory dir-a t)
     (make-directory dir-b t)
     (make-directory dir-c t)
     (unwind-protect
         (progn ,@body)
       (agent-ide-project-test--cleanup-sessions)
       (ignore-errors (delete-directory root t)))))

(ert-deftest agent-ide-project-record-dedupes-orders-mru-and-persists ()
  "Recording projects maintains MRU order, deduplicates, respects max limit, and persists."
  (agent-ide-project-test--with-env
    (let ((agent-ide-projects-max-entries 2))
      (agent-ide-project-record (directory-file-name dir-a))
      (agent-ide-project-record dir-b)
      ;; Re-recording dir-a without trailing slash moves it to the front without duplicating.
      (agent-ide-project-record dir-a)
      (should (equal (agent-ide-project-list)
                     (list (abbreviate-file-name dir-a)
                           (abbreviate-file-name dir-b))))
      ;; Adding a third project trims oldest entry (dir-b).
      (agent-ide-project-record dir-c)
      (should (equal (agent-ide-project-list)
                     (list (abbreviate-file-name dir-c)
                           (abbreviate-file-name dir-a))))
      ;; Non-existent directory is ignored.
      (should-not (agent-ide-project-record (expand-file-name "missing" root)))
      ;; Reload from disk in a fresh in-memory state.
      (setq agent-ide-project--list nil
            agent-ide-project--loaded-file :unloaded)
      (should (equal (agent-ide-project-list)
                     (list (abbreviate-file-name dir-c)
                           (abbreviate-file-name dir-a)))))))

(ert-deftest agent-ide-project-session-creation-records-directory ()
  "Creating a session automatically records its working directory."
  (agent-ide-project-test--with-env
    (cl-letf (((symbol-function 'acp-make-client) (lambda (&rest _) '((:fake . t))))
              ((symbol-function 'acp-subscribe-to-notifications) #'ignore)
              ((symbol-function 'acp-subscribe-to-requests) #'ignore)
              ((symbol-function 'acp-subscribe-to-errors) #'ignore)
              ((symbol-function 'acp-shutdown) #'ignore)
              ((symbol-function 'agent-ide-renderer--ensure-header-icon-animation) #'ignore))
      (agent-ide--create-session dir-a nil)
      (agent-ide--create-session dir-b nil)
      (should (equal (agent-ide-project-list)
                     (list (abbreviate-file-name dir-b)
                           (abbreviate-file-name dir-a))))
      (should (file-exists-p store-file)))))

(ert-deftest agent-ide-project-switch-orders-other-projects-first-and-annotates-live-sessions ()
  "Candidate list puts current project last and annotates open sessions."
  (agent-ide-project-test--with-env
    (agent-ide-project-record dir-a)
    (agent-ide-project-record dir-b)
    (agent-ide-project-record dir-c)
    (cl-letf (((symbol-function 'acp-make-client) (lambda (&rest _) '((:fake . t))))
              ((symbol-function 'acp-subscribe-to-notifications) #'ignore)
              ((symbol-function 'acp-subscribe-to-requests) #'ignore)
              ((symbol-function 'acp-subscribe-to-errors) #'ignore)
              ((symbol-function 'acp-shutdown) #'ignore)
              ((symbol-function 'agent-ide-renderer--ensure-header-icon-animation) #'ignore))
      (let ((session-b (agent-ide--create-session dir-b nil)))
        (setf (agent-ide-session-status session-b) "running")
        ;; Pretend current working directory is dir-b (which is now MRU).
        (cl-letf (((symbol-function 'agent-ide--working-directory) (lambda () dir-b))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt table _pred require-match _init _hist default &rest _)
                     (should require-match)
                     (let* ((candidates (all-completions "" table))
                            (metadata (completion-metadata "" table nil))
                            (annot (completion-metadata-get metadata 'annotation-function)))
                       (should (eq (completion-metadata-get metadata 'display-sort-function)
                                   'identity))
                       ;; Other projects (dir-c, dir-a) come before current (dir-b), then browse.
                       (should (equal candidates
                                      (list (abbreviate-file-name dir-c)
                                            (abbreviate-file-name dir-a)
                                            (abbreviate-file-name dir-b)
                                            agent-ide-project--browse-candidate)))
                       (should (equal default (abbreviate-file-name dir-c)))
                       (should (string-match-p "open · running"
                                               (funcall annot (abbreviate-file-name dir-b))))
                       (should (string-match-p "(current)"
                                               (funcall annot (abbreviate-file-name dir-b)))))
                     (abbreviate-file-name dir-a)))
                  ((symbol-function 'agent-ide--start-session)
                   (lambda (dir &optional _backend) (list :started dir))))
          (let ((result (call-interactively #'agent-ide-switch-project)))
            (should (equal result (list :started dir-a)))
            ;; dir-a was bumped to MRU after switching to it.
            (should (equal (car (agent-ide-project-list))
                           (abbreviate-file-name dir-a)))))))))

(ert-deftest agent-ide-project-switch-reuses-existing-or-starts-new-with-prefix ()
  "Switching to a project reuses its open session unless prefix arg is given."
  (agent-ide-project-test--with-env
    (cl-letf (((symbol-function 'acp-make-client) (lambda (&rest _) '((:fake . t))))
              ((symbol-function 'acp-subscribe-to-notifications) #'ignore)
              ((symbol-function 'acp-subscribe-to-requests) #'ignore)
              ((symbol-function 'acp-subscribe-to-errors) #'ignore)
              ((symbol-function 'acp-shutdown) #'ignore)
              ((symbol-function 'agent-ide-renderer--ensure-header-icon-animation) #'ignore))
      (let* ((session-a (agent-ide--create-session dir-a nil))
             (displayed nil)
             (started nil))
        (cl-letf (((symbol-function 'agent-ide--display-buffer)
                   (lambda (buf) (setq displayed buf)))
                  ((symbol-function 'agent-ide--start-session)
                   (lambda (dir &optional _backend) (setq started dir))))
          ;; Reuse existing session.
          (agent-ide-switch-project dir-a nil)
          (should (eq displayed (agent-ide-session-buffer session-a)))
          (should-not started)
          ;; Force fresh session with prefix argument.
          (agent-ide-switch-project dir-a t)
          (should (equal started dir-a)))))))

(ert-deftest agent-ide-project-switch-browse-and-empty-fallback ()
  "Switching falls back to `read-directory-name' when empty or browsing."
  (agent-ide-project-test--with-env
    (let ((browsed nil)
          (started nil))
      (cl-letf (((symbol-function 'read-directory-name)
                 (lambda (&rest _) (setq browsed t) dir-a))
                ((symbol-function 'agent-ide--start-session)
                 (lambda (dir &optional _backend) (setq started dir))))
        ;; Empty list prompts via `read-directory-name'.
        (call-interactively #'agent-ide-switch-project)
        (should browsed)
        (should (equal started dir-a)))
      ;; Selecting the browse candidate also invokes `read-directory-name'.
      (setq browsed nil started nil)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) agent-ide-project--browse-candidate))
                ((symbol-function 'read-directory-name)
                 (lambda (&rest _) (setq browsed t) dir-b))
                ((symbol-function 'agent-ide--start-session)
                 (lambda (dir &optional _backend) (setq started dir))))
        (call-interactively #'agent-ide-switch-project)
        (should browsed)
        (should (equal started dir-b))))))

(ert-deftest agent-ide-project-forget-and-prune ()
  "Forget and prune commands remove entries and persist the updated list."
  (agent-ide-project-test--with-env
    (agent-ide-project-record dir-a)
    (agent-ide-project-record dir-b)
    (agent-ide-project-record dir-c)
    (agent-ide-forget-project dir-b)
    (should (equal (agent-ide-project-list)
                   (list (abbreviate-file-name dir-c)
                         (abbreviate-file-name dir-a))))
    ;; Delete dir-a on disk; prune removes it.
    (delete-directory dir-a t)
    (should (equal (agent-ide-project-list t)
                   (list (abbreviate-file-name dir-c))))
    (should (= (agent-ide-prune-projects) 1))
    (should (equal (agent-ide-project-list)
                   (list (abbreviate-file-name dir-c))))
    ;; Missing directory signals user-error when switched directly.
    (should-error (agent-ide-switch-project dir-a) :type 'user-error)))

(ert-deftest agent-ide-project-keybinding-and-menu ()
  "Keybinding C-c C-w is wired to `agent-ide-switch-project'."
  (should (commandp 'agent-ide-switch-project))
  (should (eq (lookup-key agent-ide-session-mode-map (kbd "C-c C-w"))
              #'agent-ide-switch-project)))

(provide 'agent-ide-project-test)

;;; agent-ide-project-test.el ends here
