;;; agent-ide-queue-test.el --- Tests for prompt queue/steer and bug fixes -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'agent-ide-session)
(require 'agent-ide-inline)
(require 'agent-ide-hotload)

(defun agent-ide-queue-test--session ()
  "Create a minimal live session in the current buffer."
  (let ((session (agent-ide--make-session
                  :directory default-directory
                  :buffer (current-buffer)
                  :tool-calls (make-hash-table :test 'equal)
                  :prompt-history nil
                  :acp-session-id "test-session"
                  :status "idle"
                  :capabilities '((promptCapabilities . ((image . t)))))))
    (setq-local agent-ide--session session)
    (agent-ide-renderer-initialize-buffer session)
    (agent-ide-renderer-create-prompt session)
    session))

(defun agent-ide-queue-test--type (session text)
  "Insert TEXT into SESSION's editable prompt."
  (goto-char (marker-position (agent-ide-session-input-end-marker session)))
  (insert text))

;;; Prompt queue & steer tests

(ert-deftest agent-ide-queue-enqueues-while-busy-and-dispatches-fifo ()
  "Submitting while running queues prompts and dispatches them FIFO on turn end."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let* ((session (agent-ide-queue-test--session))
           (sent nil)
           (callbacks nil))
      (cl-letf (((symbol-function 'agent-ide-protocol-send-request)
                 (lambda (s req &rest args)
                   (when (equal (map-elt req :method) "session/prompt")
                     (let* ((blocks (agent-ide--get-in req '(:params prompt)))
                            (text (map-elt (aref blocks 0) 'text)))
                       (push text sent)
                       (push (cons (plist-get args :on-success)
                                   (plist-get args :on-failure))
                             callbacks)
                       (setf (agent-ide-session-active-requests s) (list req)))))))
        ;; Turn 1 starts immediately when idle.
        (agent-ide-queue-test--type session "turn 1")
        (agent-ide-submit)
        (should (equal sent '("turn 1")))
        (should (equal (agent-ide-session-status session) "running"))
        ;; Submit two follow-ups while running.
        (agent-ide-queue-test--type session "follow-up 1")
        (agent-ide-submit)
        (should (equal (agent-ide-renderer-current-input session) ""))
        (agent-ide-queue-test--type session "follow-up 2")
        (agent-ide-submit)
        (should (= (agent-ide-queue-count session) 2))
        ;; Queue banner overlay is visible.
        (let ((ov (agent-ide--session-metadata-get session :queue-overlay)))
          (should (overlayp ov))
          (should (string-match-p "Queued (2)" (overlay-get ov 'before-string)))
          (should (string-match-p "follow-up 1" (overlay-get ov 'before-string)))
          (should (string-match-p "follow-up 2" (overlay-get ov 'before-string))))
        ;; Turn 1 completes -> automatically sends follow-up 1.
        (let ((cb1 (car (pop callbacks))))
          (setf (agent-ide-session-active-requests session) nil)
          (funcall cb1 '((stopReason . "end_turn"))))
        (should (equal (reverse sent) '("turn 1" "follow-up 1")))
        (should (= (agent-ide-queue-count session) 1))
        (should (equal (agent-ide-session-status session) "running"))
        ;; Turn 2 completes -> automatically sends follow-up 2.
        (let ((cb2 (car (pop callbacks))))
          (setf (agent-ide-session-active-requests session) nil)
          (funcall cb2 '((stopReason . "end_turn"))))
        (should (equal (reverse sent) '("turn 1" "follow-up 1" "follow-up 2")))
        (should (= (agent-ide-queue-count session) 0))
        (should-not (agent-ide--session-metadata-get session :queue-overlay))))))

(ert-deftest agent-ide-queue-dispatch-preserves-active-draft-and-attachments ()
  "Auto-dispatching a queued prompt preserves in-progress draft text, cursor, and attachments."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let* ((session (agent-ide-queue-test--session))
           (sent-prompts nil)
           (sent-attachments nil)
           (png (concat (unibyte-string 137 80 78 71 13 10 26 10) "fake"))
           (callbacks nil))
      (cl-letf (((symbol-function 'agent-ide-protocol-send-request)
                 (lambda (s req &rest args)
                   (when (equal (map-elt req :method) "session/prompt")
                     (let ((blocks (append (agent-ide--get-in req '(:params prompt)) nil)))
                       (push (map-elt (car blocks) 'text) sent-prompts)
                       (push (cdr blocks) sent-attachments)
                       (push (plist-get args :on-success) callbacks)
                       (setf (agent-ide-session-active-requests s) (list req)))))))
        (agent-ide-queue-test--type session "first")
        (agent-ide-submit)
        ;; Queue a prompt with an image attachment.
        (agent-ide-attachment-add session png "queued.png")
        (agent-ide-queue-test--type session "second with img")
        (agent-ide-submit)
        (should-not (agent-ide-attachment-list session))
        ;; Now type a new draft + attach a separate image while turn 1 is still running.
        (agent-ide-attachment-add session png "draft.png")
        (agent-ide-queue-test--type session "work in progress")
        (goto-char (+ (marker-position (agent-ide-session-input-start-marker session)) 4))
        ;; Complete turn 1 -> dispatches "second with img" with queued.png.
        (let ((cb (pop callbacks)))
          (setf (agent-ide-session-active-requests session) nil)
          (funcall cb '((stopReason . "end_turn"))))
        (should (equal (car sent-prompts) "second with img"))
        (should (= (length (car sent-attachments)) 1))
        ;; Active draft, cursor offset, and draft.png remain intact!
        (should (equal (agent-ide-renderer-current-input session t) "work in progress"))
        (should (= (- (point) (marker-position (agent-ide-session-input-start-marker session))) 4))
        (should (= (length (agent-ide-attachment-list session)) 1))
        (should (equal (plist-get (car (agent-ide-attachment-list session)) :name) "draft.png"))))))

(ert-deftest agent-ide-queue-pauses-on-manual-cancel-and-resumes-manually ()
  "Manual cancellation pauses the queue; `agent-ide-queue-send-next' resumes it."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let* ((session (agent-ide-queue-test--session))
           (sent nil)
           (on-success nil))
      (cl-letf (((symbol-function 'agent-ide-protocol-send-request)
                 (lambda (s req &rest args)
                   (when (equal (map-elt req :method) "session/prompt")
                     (push (map-elt (aref (agent-ide--get-in req '(:params prompt)) 0) 'text)
                           sent)
                     (setq on-success (plist-get args :on-success))
                     (setf (agent-ide-session-active-requests s) (list req)))))
                ((symbol-function 'acp-send-notification) #'ignore))
        (agent-ide-queue-test--type session "turn 1")
        (agent-ide-submit)
        (agent-ide-queue-test--type session "queued item")
        (agent-ide-submit)
        (agent-ide-interrupt)
        (setf (agent-ide-session-active-requests session) nil)
        (funcall on-success '((stopReason . "cancelled")))
        ;; Must NOT auto-send after manual interrupt.
        (should (equal sent '("turn 1")))
        (should (equal (agent-ide-session-status session) "idle"))
        (should (= (agent-ide-queue-count session) 1))
        (should (agent-ide--session-metadata-get session :queue-paused))
        ;; Manual send-next delivers it.
        (agent-ide-queue-send-next)
        (should (equal (reverse sent) '("turn 1" "queued item")))
        (should (= (agent-ide-queue-count session) 0))))))

(ert-deftest agent-ide-queue-pauses-on-turn-error ()
  "An unexpected turn failure pauses remaining queued prompts."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let* ((session (agent-ide-queue-test--session))
           (sent nil)
           (on-failure nil))
      (cl-letf (((symbol-function 'agent-ide-protocol-send-request)
                 (lambda (s req &rest args)
                   (when (equal (map-elt req :method) "session/prompt")
                     (push (map-elt (aref (agent-ide--get-in req '(:params prompt)) 0) 'text)
                           sent)
                     (setq on-failure (plist-get args :on-failure))
                     (setf (agent-ide-session-active-requests s) (list req))))))
        (agent-ide-queue-test--type session "turn 1")
        (agent-ide-submit)
        (agent-ide-queue-test--type session "queued item")
        (agent-ide-submit)
        (setf (agent-ide-session-active-requests session) nil)
        (funcall on-failure '((message . "network error")))
        (should (equal sent '("turn 1")))
        (should (= (agent-ide-queue-count session) 1))
        (should (agent-ide--session-metadata-get session :queue-paused))))))

(ert-deftest agent-ide-steer-cancels-and-sends-immediately-on-cancel-or-error ()
  "Steering prepends ahead of existing queue and dispatches on cancel response or RPC cancel error."
  (dolist (settle-mode '(cancelled rpc-error))
    (with-temp-buffer
      (agent-ide-session-mode)
      (let* ((session (agent-ide-queue-test--session))
             (sent nil)
             (cancelled 0)
             (on-success nil)
             (on-failure nil))
        (cl-letf (((symbol-function 'agent-ide-protocol-send-request)
                   (lambda (s req &rest args)
                     (when (equal (map-elt req :method) "session/prompt")
                       (push (map-elt (aref (agent-ide--get-in req '(:params prompt)) 0) 'text)
                             sent)
                       (setq on-success (plist-get args :on-success)
                             on-failure (plist-get args :on-failure))
                       (setf (agent-ide-session-active-requests s) (list req)))))
                  ((symbol-function 'acp-send-notification)
                   (lambda (&rest _) (cl-incf cancelled))))
          (agent-ide-queue-test--type session "turn 1")
          (agent-ide-submit)
          ;; Queue a normal follow-up first.
          (agent-ide-queue-test--type session "later")
          (agent-ide-submit)
          ;; Now steer with a higher-priority prompt via C-u C-c RET.
          (agent-ide-queue-test--type session "urgent steer")
          (agent-ide-submit t)
          (should (= cancelled 1))
          (should (equal (agent-ide-session-status session) "interrupting"))
          (should (agent-ide--session-metadata-get session :steer-pending))
          (should (= (agent-ide-queue-count session) 2))
          ;; Settle the cancelled turn.
          (setf (agent-ide-session-active-requests session) nil)
          (if (eq settle-mode 'cancelled)
              (funcall on-success '((stopReason . "cancelled")))
            (funcall on-failure '((message . "Request cancelled"))))
          ;; Steering prompt dispatched ahead of "later"!
          (should (equal (reverse sent) '("turn 1" "urgent steer")))
          (should-not (agent-ide--session-metadata-get session :steer-pending))
          (should (= (agent-ide-queue-count session) 1))
          (should (equal (plist-get (car (agent-ide-queue-list session)) :prompt)
                         "later")))))))

(ert-deftest agent-ide-steer-with-empty-input-steers-head-of-queue ()
  "Calling `agent-ide-steer' with empty input steers the first queued prompt."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let* ((session (agent-ide-queue-test--session))
           (sent nil)
           (cancelled 0)
           (on-success nil))
      (cl-letf (((symbol-function 'agent-ide-protocol-send-request)
                 (lambda (s req &rest args)
                   (when (equal (map-elt req :method) "session/prompt")
                     (push (map-elt (aref (agent-ide--get-in req '(:params prompt)) 0) 'text)
                           sent)
                     (setq on-success (plist-get args :on-success))
                     (setf (agent-ide-session-active-requests s) (list req)))))
                ((symbol-function 'acp-send-notification)
                 (lambda (&rest _) (cl-incf cancelled))))
        (agent-ide-queue-test--type session "turn 1")
        (agent-ide-submit)
        (agent-ide-queue-test--type session "first queued")
        (agent-ide-submit)
        (agent-ide-steer)
        (should (= cancelled 1))
        (setf (agent-ide-session-active-requests session) nil)
        (funcall on-success '((stopReason . "cancelled")))
        (should (equal (reverse sent) '("turn 1" "first queued")))))))

(ert-deftest agent-ide-queue-pop-remove-and-clear ()
  "Popping restores prompt and attachments; remove and clear update queue cleanly."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let* ((session (agent-ide-queue-test--session))
           (png (concat (unibyte-string 137 80 78 71 13 10 26 10) "fake")))
      (setf (agent-ide-session-status session) "running")
      (agent-ide-queue-test--type session "item 1")
      (agent-ide-submit)
      (agent-ide-attachment-add session png "pic.png")
      (agent-ide-queue-test--type session "item 2")
      (agent-ide-submit)
      (should (= (agent-ide-queue-count session) 2))
      ;; Pop restores the most recently queued item (item 2) and its attachment.
      (agent-ide-queue-pop)
      (should (= (agent-ide-queue-count session) 1))
      (should (equal (agent-ide-renderer-current-input session) "item 2"))
      (should (= (length (agent-ide-attachment-list session)) 1))
      ;; Clear empties remaining queue and removes overlay.
      (agent-ide-queue-clear)
      (should (= (agent-ide-queue-count session) 0))
      (should-not (agent-ide--session-metadata-get session :queue-overlay)))))

;;; Detail bug fix regression tests

(ert-deftest agent-ide-format-region-context-does-not-truncate-by-default ()
  "Region formatting keeps all selected lines unless `agent-ide-yank-region-max-lines' is set."
  (let* ((lines (cl-loop for i from 1 to 30 collect (format "line-%d" i)))
         (region `((:file . "/tmp/demo.el")
                   (:line-start . 1)
                   (:line-end . 30)
                   (:content . ,(string-join lines "\n")))))
    (let ((agent-ide-yank-region-max-lines nil))
      (let ((out (agent-ide--format-region-context region "/tmp/")))
        (should (string-match-p "30: line-30" out))
        (should-not (string-match-p "^  \\.\\.\\.$" out))))
    (let ((agent-ide-yank-region-max-lines 5))
      (let ((out (agent-ide--format-region-context region "/tmp/")))
        (should (string-match-p "5: line-5" out))
        (should-not (string-match-p "6: line-6" out))
        (should (string-match-p "  \\.\\.\\." out))))))

(ert-deftest agent-ide-open-expanded-output-preserves-session-directory ()
  "Opening expanded diff output sets `default-directory' to the session project root."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let* ((project-dir (file-name-as-directory (expand-file-name temporary-file-directory)))
           (session (agent-ide-queue-test--session))
           (opened nil))
      (setf (agent-ide-session-directory session) project-dir)
      (let ((button (agent-ide-renderer--insert-open-output-button
                     "--- a/foo.txt\n+++ b/foo.txt\n@@ -1 +1 @@\n-a\n+b"
                     'diff-mode
                     "*agent-ide-test-diff*")))
        (unwind-protect
            (cl-letf (((symbol-function 'pop-to-buffer)
                       (lambda (buf &rest _) (setq opened buf))))
              (agent-ide-renderer-open-expanded-output-at-point button)
              (should (buffer-live-p opened))
              (with-current-buffer opened
                (should (equal default-directory project-dir))))
          (when (buffer-live-p opened)
            (kill-buffer opened)))))))

(ert-deftest agent-ide-inline-visit-passes-display-action-and-clear-removes-scroll-hook ()
  "Inline visit passes a valid display-buffer action and clearing removes its scroll hook."
  (with-temp-buffer
    (insert "origin\n")
    (goto-char (point-min))
    (let* ((session (agent-ide-queue-test--session))
           (agent-ide-new-session-split 'vertical)
           (seen-action nil)
           (ov (agent-ide-inline--response-overlay-create
                session (current-buffer) (point)))
           (hook (overlay-get ov 'agent-ide-inline-scroll-hook)))
      (should (functionp hook))
      (should (memq hook window-scroll-functions))
      (cl-letf (((symbol-function 'pop-to-buffer)
                 (lambda (_buf action) (setq seen-action action))))
        (agent-ide-inline--response-visit ov))
      (should (listp seen-action))
      (should (equal (alist-get 'side (cdr seen-action)) 'right))
      (agent-ide-inline-clear-response-overlay ov)
      (should-not (memq hook window-scroll-functions)))))

(ert-deftest agent-ide-transcript-diff-line-omits-lisp-alist-syntax ()
  "Diff summary lines format action cleanly without raw `((type . ...))' syntax."
  (let* ((diff '((type . "update")
                 (path . "src/app.el")
                 (diff . "--- a/src/app.el\n+++ b/src/app.el\n@@ -1 +1 @@\n-a\n+b")))
         (line (agent-ide-transcript--format-diff-line diff t)))
    (should (string-match-p "\\[update\\] src/app\\.el" line))
    (should-not (string-match-p "((type \\." line))))

(ert-deftest agent-ide-hotload-enable-keybinding-iterates-sessions-variable ()
  "Enabling hotload keybinding iterates `agent-ide--sessions' without calling it as a function."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let* ((session (agent-ide-queue-test--session))
           (agent-ide--sessions (list session)))
      (agent-ide-hotload-enable-keybinding)
      (should (eq (lookup-key (current-local-map) (kbd "C-c C-l"))
                  #'agent-ide-load-file)))))

(ert-deftest agent-ide-protocol-fs-write-preserves-point-and-avoids-extra-buffers ()
  "Writing an open file preserves point; writing an unopened file does not leak a buffer."
  (let* ((dir (make-temp-file "agent-ide-fs-" t))
         (open-path (expand-file-name "open.txt" dir))
         (closed-path (expand-file-name "closed.txt" dir))
         (responses nil))
    (unwind-protect
        (with-temp-buffer
          (agent-ide-session-mode)
          (let ((session (agent-ide-queue-test--session)))
            (setf (agent-ide-session-directory session) (file-name-as-directory dir))
            (with-temp-file open-path (insert "alpha\nbeta\ngamma\n"))
            (let ((visiting (find-file-noselect open-path)))
              (unwind-protect
                  (cl-letf (((symbol-function 'acp-send-response)
                             (lambda (&rest args) (push args responses))))
                    (with-current-buffer visiting
                      (goto-char (point-min))
                      (search-forward "beta"))
                    (agent-ide-protocol-handle-fs-write
                     session
                     '((id . 1)
                       (params . ((path . "open.txt")
                                  (content . "alpha\nbeta\ngamma-updated\n")))))
                    (with-current-buffer visiting
                      (should (looking-back "beta" nil))
                      (should (equal (buffer-string) "alpha\nbeta\ngamma-updated\n")))
                    (agent-ide-protocol-handle-fs-write
                     session
                     '((id . 2)
                       (params . ((path . "closed.txt")
                                  (content . "fresh file\n")))))
                    (should-not (find-buffer-visiting closed-path))
                    (should (equal (with-temp-buffer
                                     (insert-file-contents closed-path)
                                     (buffer-string))
                                   "fresh file\n"))
                    (should (= (length responses) 2)))
                (when (buffer-live-p visiting)
                  (kill-buffer visiting))))))
      (delete-directory dir t))))

;;; Compact card timeline & live activity bar tests

(ert-deftest agent-ide-card-timeline-updates-status-in-place-and-stacks-tightly ()
  "Tool cards update status icon and left accent bar in-place without blank gaps."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-queue-test--session)))
      (agent-ide-renderer-update-tool
       session "t1" "Ran command" "  $ ls\n  └ output: 1 line [expand]" "running" nil "ok")
      (goto-char (point-min))
      (search-forward "* Ran command")
      (let ((button (button-at (line-beginning-position))))
        (should (string-match-p "● Running command" (button-get button 'display)))
        (should (eq (get-text-property (line-beginning-position) 'agent-ide-card-kind) 'running))
        ;; Status transition updates display and bar in-place.
        (agent-ide-renderer-update-tool session "t1" nil nil "completed")
        (should (string-match-p "✓ Ran command" (button-get button 'display)))
        (should (eq (get-text-property (line-beginning-position) 'agent-ide-card-kind) 'done))
        ;; Failed transition shows error icon and kind.
        (agent-ide-renderer-update-tool session "t1" nil nil "failed")
        (should (string-match-p "✗ Ran command" (button-get button 'display)))
        (should (eq (get-text-property (line-beginning-position) 'agent-ide-card-kind) 'error))))))

(ert-deftest agent-ide-plan-card-shows-progress-and-semantic-icons ()
  "Plan updates render progress ratio and semantic checklist icons."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-queue-test--session)))
      (agent-ide-transcript-handle-notification
       session
       '((method . "session/update")
         (params . ((update . ((sessionUpdate . "plan")
                               (entries . [((content . "Inspect") (status . "completed"))
                                           ((content . "Implement") (status . "in_progress"))
                                           ((content . "Verify") (status . "pending"))])))))))
      (goto-char (point-min))
      (should (search-forward "* Plan · 1/3" nil t))
      (should (search-forward "✓ Inspect" nil t))
      (should (search-forward "▸ Implement" nil t))
      (should (search-forward "○ Verify" nil t)))))

(ert-deftest agent-ide-activity-bar-shows-while-busy-and-clears-when-idle ()
  "Live activity bar renders active phase and step count while running and clears when idle."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-queue-test--session))
          (agent-ide-activity-bar-enable t)
          (agent-ide-activity-bar-interval nil))
      (should-not (agent-ide--session-metadata-get session :activity-overlay))
      (agent-ide--set-status session "running")
      (agent-ide-renderer-update-tool session "cmd-1" "Ran command" "  $ make test" "running")
      (let* ((ov (agent-ide--session-metadata-get session :activity-overlay))
             (str (and (overlayp ov) (overlay-get ov 'before-string))))
        (should (overlayp ov))
        (should (string-match-p "Running · Running command" str))
        (should (string-match-p "1 step" str))
        (should (string-match-p "\\[C-c C-c stop\\]" str)))
      (agent-ide--set-status session "idle")
      (should-not (agent-ide--session-metadata-get session :activity-overlay)))))

(ert-deftest agent-ide-tool-card-omits-duplicate-body-and-puts-expand-on-heading ()
  "Tools whose summary repeats the heading render on one line with an inline output chip."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-queue-test--session))
          (cmd "emacsclient --eval '(agent-ide-reload-all)'"))
      (agent-ide-transcript--render-tool
       session
       `((sessionUpdate . "tool_call")
         (toolCallId . "cmd-dup")
         (title . ,cmd)
         (status . "in_progress")))
      (agent-ide-transcript--render-tool-update
       session
       `((sessionUpdate . "tool_call_update")
         (toolCallId . "cmd-dup")
         (title . ,cmd)
         (status . "completed")
         (content . "\"Reloaded 20/20 files ✓\"")))
      (goto-char (point-min))
      (should (search-forward (concat "* " cmd) nil t))
      ;; No duplicate second line!
      (should-not (search-forward (concat "└ " cmd) nil t))
      ;; Inline [expand] chip lives right on the heading line and expands/collapses cleanly.
      (goto-char (point-min))
      (should (search-forward "[expand]" nil t))
      (let ((btn (button-at (1- (point)))))
        (should (equal (button-get btn 'display) "[1 line]"))
        (agent-ide-renderer-toggle-expand-at-point btn)
        (should (equal (button-get btn 'display) "[collapse]"))
        (should (string-match-p "Reloaded 20/20 files" (buffer-string)))
        (agent-ide-renderer-toggle-expand-at-point btn)
        (should (equal (button-get btn 'display) "[1 line]"))))))

(ert-deftest agent-ide-auto-expanded-diff-stays-before-later-permission-and-reply ()
  "Auto-expanded diff must not push later permissions or assistant replies above it."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-queue-test--session)))
      ;; Simulate a submitted turn so `:active-input-boundary-marker' is active.
      (agent-ide-freeze-user-prompt session "edit file")
      (agent-ide-transcript--render-tool
       session
       '((sessionUpdate . "tool_call")
         (toolCallId . "diff-1")
         (status . "completed")
         (content . [((type . "diff")
                      (path . "a.el")
                      (diff . "--- a/a.el\n+++ b/a.el\n@@ -1 +1 @@\n-old-line\n+new-line"))])))
      (agent-ide-renderer-insert-permission
       session "perm-1" "run test" "Command: run test"
       [((optionId . "allow") (name . "Allow"))] #'ignore)
      (agent-ide-renderer-append-stream-chunk session 'message "Final answer here.")
      (agent-ide-renderer-finish-stream session)
      (let* ((text (buffer-string))
             (diff-pos (string-match-p "\\+new-line" text))
             (perm-pos (string-match-p "\\[Approval required\\]" text))
             (reply-pos (string-match-p "Final answer here\\." text)))
        (should diff-pos)
        (should perm-pos)
        (should reply-pos)
        (should (< diff-pos perm-pos))
        (should (< perm-pos reply-pos))))))

(ert-deftest agent-ide-tool-card-puts-tool-name-on-heading-and-command-on-body ()
  "Tools with an explicit name show the tool name on line 1 and args/command on line 2."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-queue-test--session)))
      (agent-ide-freeze-user-prompt session "run tools")
      (agent-ide-transcript--render-tool
       session
       '((sessionUpdate . "tool_call")
         (toolCallId . "run-1")
         (name . "run_command")
         (title . "emacsclient --eval '(agent-ide-reload-all)'")
         (status . "completed")
         (content . "\"Reloaded 21/21 files ✓\"")))
      (agent-ide-transcript--render-tool
       session
       '((sessionUpdate . "tool_call")
         (toolCallId . "read-1")
         (name . "read_file")
         (title . "File agent-ide-renderer.el")
         (status . "completed")
         (content . "file contents")))
      (goto-char (point-min))
      (should (search-forward "* run_command" nil t))
      (should (search-forward "└ emacsclient --eval '(agent-ide-reload-all)' [expand]" nil t))
      (should (search-forward "* read_file" nil t))
      (should (search-forward "└ File agent-ide-renderer.el [expand]" nil t)))))

(provide 'agent-ide-queue-test)

;;; agent-ide-queue-test.el ends here
