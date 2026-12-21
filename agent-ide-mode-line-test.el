;;; agent-ide-mode-line-test.el --- Tests for Agent IDE global mode-line -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)

(unless (or (featurep 'acp) (require 'acp nil t))
  (provide 'acp))

(require 'agent-ide-core)
(require 'agent-ide-renderer)
(require 'agent-ide-mode-line)

(defun agent-ide-mode-line-test--make-session (directory status &rest plist)
  "Create a live test session for DIRECTORY with STATUS."
  (let* ((buf (generate-new-buffer (format "*agent-ml-test:%s*"
                                           (agent-ide--directory-name directory))))
         (session (agent-ide--make-session
                   :directory (file-name-as-directory (expand-file-name directory))
                   :buffer buf
                   :status status
                   :tool-calls (make-hash-table :test 'equal))))
    (with-current-buffer buf
      (setq-local default-directory (agent-ide-session-directory session))
      (setq-local agent-ide--session session))
    (when-let* ((backend (plist-get plist :backend)))
      (agent-ide--session-metadata-put session :backend backend))
    (when-let* ((title (plist-get plist :title)))
      (agent-ide--session-metadata-put session :title title))
    session))

(defmacro agent-ide-mode-line-test--with-env (&rest body)
  "Run BODY with isolated sessions, metadata, and mode-line state."
  (declare (indent 0))
  `(let ((agent-ide--sessions nil)
         (agent-ide--session-metadata (make-hash-table :test 'eq))
         (agent-ide-mode-line-enable t)
         (agent-ide-mode-line-style 'flat)
         (agent-ide-mode-line-hide-when-empty t)
         (agent-ide-mode-line--cache-key nil)
         (agent-ide-mode-line--cache-value nil))
     (unwind-protect
         (progn ,@body)
       (dolist (buf (buffer-list))
         (when (string-prefix-p "*agent-ml-test:" (buffer-name buf))
           (let ((kill-buffer-hook nil))
             (kill-buffer buf))))
       (setq agent-ide--sessions nil)
       (agent-ide-mode-line--invalidate))))

(ert-deftest agent-ide-mode-line-hides-when-empty-by-default ()
  (agent-ide-mode-line-test--with-env
    (should (equal (agent-ide-mode-line--format) ""))
    (setq agent-ide-mode-line-hide-when-empty nil)
    (let ((rendered (agent-ide-mode-line--format)))
      (should (string-match-p "○ Agent" rendered))
      (should (string-match-p "no open sessions"
                              (get-text-property 1 'help-echo rendered))))))

(ert-deftest agent-ide-mode-line-approval-overrides-all-other-states ()
  (agent-ide-mode-line-test--with-env
    (let ((s-idle (agent-ide-mode-line-test--make-session "/tmp/alpha" "idle" :backend "agy"))
          (s-run (agent-ide-mode-line-test--make-session "/tmp/beta" "running" :backend "codex"))
          (s-ask (agent-ide-mode-line-test--make-session "/tmp/gamma" "running" :backend "agy")))
      (setq agent-ide--sessions (list s-ask s-run s-idle))
      ;; Without approval: aggregated state is running.
      (let* ((summary (agent-ide-mode-line--summary))
             (rendered (agent-ide-mode-line--format)))
        (should (eq (plist-get summary :state) 'running))
        (should (= (plist-get summary :running) 2))
        (should (string-match-p "● Agent · Running 2" rendered))
        (should (eq (get-text-property 1 'face rendered) 'agent-ide-mode-line-running)))
      ;; Adding a pending permission immediately elevates to approval.
      (agent-ide-renderer--put-tool-record
       s-ask "p1" '(:permission t :pending t :title "Run rm -rf"))
      (let* ((summary (agent-ide-mode-line--summary))
             (rendered (agent-ide-mode-line--format))
             (tip (get-text-property 1 'help-echo rendered)))
        (should (eq (plist-get summary :state) 'ask))
        (should (= (plist-get summary :ask) 1))
        (should (string-match-p "● Agent · Approve" rendered))
        (should (eq (get-text-property 1 'face rendered) 'agent-ide-mode-line-ask))
        (should (string-match-p "1 awaiting approval" tip))
        (should (string-match-p "agy · gamma — awaiting approval: Run rm -rf" tip)))
      ;; Adding a structured elicitation on a second session increments approval count.
      (let ((forms (make-hash-table :test 'equal)))
        (puthash 1 '(:id 1) forms)
        (agent-ide--session-metadata-put s-run :elicitations forms))
      (let* ((summary (agent-ide-mode-line--summary))
             (rendered (agent-ide-mode-line--format)))
        (should (eq (plist-get summary :state) 'ask))
        (should (= (plist-get summary :ask) 2))
        (should (string-match-p "● Agent · Approve 2" rendered))))))

(ert-deftest agent-ide-mode-line-priority-pending-failed-idle ()
  (agent-ide-mode-line-test--with-env
    (let ((s1 (agent-ide-mode-line-test--make-session "/tmp/a" "idle"))
          (s2 (agent-ide-mode-line-test--make-session "/tmp/b" "idle")))
      (setq agent-ide--sessions (list s2 s1))
      (should (eq (plist-get (agent-ide-mode-line--summary) :state) 'idle))
      (should (string-match-p "○ Agent 2" (agent-ide-mode-line--format)))

      (setf (agent-ide-session-status s1) "disconnected")
      (should (eq (plist-get (agent-ide-mode-line--summary) :state) 'failed))
      (should (string-match-p "● Agent · Error" (agent-ide-mode-line--format)))

      (setf (agent-ide-session-status s2) "resuming")
      (should (eq (plist-get (agent-ide-mode-line--summary) :state) 'pending))
      (should (string-match-p "● Agent · Starting" (agent-ide-mode-line--format))))))

(ert-deftest agent-ide-mode-line-svg-pill-renders-clean-markup ()
  (agent-ide-mode-line-test--with-env
    (let* ((ask-colors (agent-ide-mode-line--state-colors 'ask))
           (idle-colors (agent-ide-mode-line--state-colors 'idle))
           (svg-ask (agent-ide-mode-line--svg-pill "Agent · Approve <1>&2" 'ask ask-colors))
           (svg-idle (agent-ide-mode-line--svg-pill "Agent" 'idle idle-colors)))
      (should (string-prefix-p "<svg " svg-ask))
      (should (string-match-p "Agent · Approve &lt;1&gt;&amp;2" svg-ask))
      ;; Active states have a glowing halo circle plus filled dot.
      (should (string-match-p "fill-opacity=" svg-ask))
      ;; Idle state uses a hollow ring (stroke) without halo.
      (should-not (string-match-p "fill-opacity=" svg-idle))
      (should (string-match-p "fill=\"none\"" svg-idle)))))

(ert-deftest agent-ide-mode-line-jump-prioritizes-and-cycles-approvals ()
  (agent-ide-mode-line-test--with-env
    (let ((s1 (agent-ide-mode-line-test--make-session "/tmp/one" "idle"))
          (s2 (agent-ide-mode-line-test--make-session "/tmp/two" "running"))
          (s3 (agent-ide-mode-line-test--make-session "/tmp/three" "running"))
          jumped)
      (setq agent-ide--sessions (list s3 s2 s1))
      (agent-ide-renderer--put-tool-record s2 "p1" '(:permission t :pending t :title "A"))
      (agent-ide-renderer--put-tool-record s3 "p2" '(:permission t :pending t :title "B"))
      (cl-letf (((symbol-function 'agent-ide-mode-line--display-session)
                 (lambda (s) (push s jumped))))
        ;; From non-session buffer, jumps to first approval session (s2, oldest first).
        (agent-ide-mode-line-jump)
        ;; From s2, cycles to s3.
        (with-current-buffer (agent-ide-session-buffer s2)
          (agent-ide-mode-line-jump))
        ;; From s3, wraps back to s2.
        (with-current-buffer (agent-ide-session-buffer s3)
          (agent-ide-mode-line-jump)))
      (should (equal (nreverse jumped) (list s2 s3 s2))))))

(ert-deftest agent-ide-mode-line-toggle-manages-global-mode-string ()
  (let ((global-mode-string (copy-sequence global-mode-string))
        (agent-ide-mode-line-enable t))
    (agent-ide-mode-line--sync-global-mode-string)
    (should (member agent-ide-mode-line--global-entry global-mode-string))
    (agent-ide-mode-line-toggle)
    (should-not agent-ide-mode-line-enable)
    (should-not (member agent-ide-mode-line--global-entry global-mode-string))
    (agent-ide-mode-line-toggle)
    (should agent-ide-mode-line-enable)
    (should (member agent-ide-mode-line--global-entry global-mode-string))))

(provide 'agent-ide-mode-line-test)
;;; agent-ide-mode-line-test.el ends here
