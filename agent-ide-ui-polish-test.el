;;; agent-ide-ui-polish-test.el --- Tests for UI polish features -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for code fence cards ([copy]/[open]), Markdown rendering enhancements
;; (blockquotes, horizontal rules, heading hierarchy, strikethrough, task lists,
;; inline code), and running placeholder deduplication with the activity bar.

;;; Code:

(require 'ert)
(require 'agent-ide)

(defun agent-ide-ui-polish-test--make-session ()
  "Create a minimal session bound to the current buffer."
  (agent-ide--make-session
   :directory default-directory
   :buffer (current-buffer)
   :tool-calls (make-hash-table :test 'equal)
   :acp-session-id "ui-polish-test"
   :status "idle"))

(defun agent-ide-ui-polish-test--face-memq (pos face)
  "Return non-nil when FACE is in the face property at POS."
  (memq face (ensure-list (get-text-property pos 'face))))

(ert-deftest agent-ide-ui-polish-code-fence-card-and-actions ()
  "Code fences render a header strip with language, [copy], [open], and card surface."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-ui-polish-test--make-session)))
      (setq-local agent-ide--session session)
      (agent-ide-renderer-initialize-buffer session)
      (agent-ide-renderer-append-stream-chunk
       session 'message
       "```elisp\n(defun hello () :ok)\n```\n")
      (agent-ide-renderer-finish-stream session)
      (goto-char (point-min))
      (search-forward "```elisp")
      (let ((ticks (match-beginning 0)))
        (should (get-text-property ticks 'agent-ide-code-header))
        (should (string-match-p "elisp" (get-text-property ticks 'display)))
        (should (equal (substring-no-properties (get-text-property (1+ ticks) 'display))
                       "[copy]"))
        (should (eq (get-text-property (1+ ticks) 'keymap)
                    agent-ide-code-copy-map))
        (should (string-match-p "\\[open\\]" (get-text-property (+ ticks 2) 'display)))
        (should (eq (get-text-property (+ ticks 2) 'keymap)
                    agent-ide-code-open-map))
        ;; `follow-link t' translates mouse-1 clicks into mouse-2 in Emacs.
        (should (eq (lookup-key agent-ide-code-copy-map [mouse-2])
                    #'agent-ide-renderer--mouse-copy-code-block))
        (should (eq (lookup-key agent-ide-code-open-map [mouse-2])
                    #'agent-ide-renderer--mouse-open-code-block))
        (should (get-text-property ticks 'line-prefix))
        ;; Copy from header line.
        (let ((kill-ring nil))
          (agent-ide-copy-code-block (1+ ticks))
          (should (equal (car kill-ring) "(defun hello () :ok)"))))
      ;; Code body has card surface and supports copy & open.
      (search-forward "defun")
      (let ((body-pos (1- (point))))
        (should (get-text-property body-pos 'agent-ide-markdown-code-content))
        (should (agent-ide-ui-polish-test--face-memq body-pos 'agent-ide-code-block-face))
        (should (get-text-property body-pos 'line-prefix))
        (let ((kill-ring nil))
          (agent-ide-copy-code-block body-pos)
          (should (equal (car kill-ring) "(defun hello () :ok)")))
        (let (opened-buf)
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (buf &rest _) (setq opened-buf buf))))
            (agent-ide-open-code-block body-pos)
            (unwind-protect
                (progn
                  (should (buffer-live-p opened-buf))
                  (with-current-buffer opened-buf
                    (should (eq major-mode 'emacs-lisp-mode))
                    (should (string-match-p "(defun hello () :ok)" (buffer-string)))))
              (when (buffer-live-p opened-buf)
                (kill-buffer opened-buf))))))
      ;; Closing fence stays hidden.
      (search-forward "```")
      (should (equal (get-text-property (line-beginning-position) 'display) "")))))

(ert-deftest agent-ide-ui-polish-markdown-headings-hierarchy ()
  "Markdown headings H1-H4 map to hierarchical heading faces."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-ui-polish-test--make-session)))
      (setq-local agent-ide--session session)
      (agent-ide-renderer-initialize-buffer session)
      (agent-ide-renderer-append-stream-chunk
       session 'message
       "# Alpha\n## Beta\n### Gamma\n#### Delta\n")
      (agent-ide-renderer-finish-stream session)
      (goto-char (point-min))
      (search-forward "Alpha")
      (should (agent-ide-ui-polish-test--face-memq (1- (point)) 'agent-ide-heading-1-face))
      (search-forward "Beta")
      (should (agent-ide-ui-polish-test--face-memq (1- (point)) 'agent-ide-heading-2-face))
      (search-forward "Gamma")
      (should (agent-ide-ui-polish-test--face-memq (1- (point)) 'agent-ide-heading-3-face))
      (search-forward "Delta")
      (should (agent-ide-ui-polish-test--face-memq (1- (point)) 'agent-ide-header-face)))))

(ert-deftest agent-ide-ui-polish-markdown-blockquotes-hrules-tasks-strike ()
  "Blockquotes, horizontal rules, task lists, strikethrough, and inline code render cleanly."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-ui-polish-test--make-session)))
      (setq-local agent-ide--session session)
      (agent-ide-renderer-initialize-buffer session)
      (agent-ide-renderer-append-stream-chunk
       session 'message
       (concat "> Quoted insight\n"
               "\n"
               "---\n"
               "*****\n"
               "- [x] Completed task\n"
               "- [ ] Pending task\n"
               "Keep ~~removed~~ and `inline-fn`.\n"))
      (agent-ide-renderer-finish-stream session)
      ;; Blockquote
      (goto-char (point-min))
      (search-forward "> ")
      (should (equal (get-text-property (line-beginning-position) 'display) ""))
      (should (get-text-property (line-beginning-position) 'line-prefix))
      (should (agent-ide-ui-polish-test--face-memq (point) 'agent-ide-blockquote-face))
      ;; Horizontal rules (including ***** not broken by emphasis)
      (search-forward "---")
      (should (get-text-property (line-beginning-position) 'agent-ide-hrule))
      (should (eq (get-text-property (line-beginning-position) 'face) 'agent-ide-hrule-face))
      (search-forward "*****")
      (should (get-text-property (line-beginning-position) 'agent-ide-hrule))
      (should (eq (get-text-property (line-beginning-position) 'face) 'agent-ide-hrule-face))
      ;; Task lists
      (search-forward "- [x] ")
      (should (equal (get-text-property (line-beginning-position) 'display) ""))
      (should (equal (get-text-property (+ (line-beginning-position) 2) 'display) "✓"))
      (should (agent-ide-ui-polish-test--face-memq (point) 'agent-ide-plan-done-face))
      (search-forward "- [ ] ")
      (should (equal (get-text-property (line-beginning-position) 'display) ""))
      (should (equal (get-text-property (+ (line-beginning-position) 2) 'display) "○"))
      (should-not (agent-ide-ui-polish-test--face-memq (point) 'agent-ide-plan-done-face))
      ;; Strikethrough and inline code
      (search-forward "removed")
      (should (agent-ide-ui-polish-test--face-memq (1- (point)) 'agent-ide-strikethrough-face))
      (search-forward "inline-fn")
      (should (agent-ide-ui-polish-test--face-memq (1- (point)) 'agent-ide-inline-code-face)))))

(ert-deftest agent-ide-ui-polish-running-placeholder-with-activity-bar ()
  "Running placeholder shows queue hint and disables animation when activity bar is on."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-ui-polish-test--make-session)))
      (setq-local agent-ide--session session)
      (agent-ide-renderer-initialize-buffer session)
      (setf (agent-ide-session-status session) "running")
      (let ((agent-ide-activity-bar-enable t))
        (should (equal (agent-ide-renderer--placeholder-text session)
                       agent-ide-queue-placeholder-text))
        (cl-letf (((symbol-function 'get-buffer-window-list)
                   (lambda (&rest _) (list (selected-window)))))
          (should-not (agent-ide-renderer--placeholder-should-animate-p session))))
      (let ((agent-ide-activity-bar-enable nil))
        (should (equal (agent-ide-renderer--placeholder-text session)
                       agent-ide-running-placeholder-text))))))

(ert-deftest agent-ide-ui-polish-auto-collapses-contiguous-tool-group-on-reply ()
  "Contiguous tool calls and thinking auto-collapse when Assistant replies, and toggle cleanly."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-ui-polish-test--make-session))
          (agent-ide-auto-collapse-tools t)
          (agent-ide-auto-collapse-tools-min-count 1))
      (setq-local agent-ide--session session)
      (agent-ide-renderer-initialize-buffer session)
      (agent-ide-renderer-create-prompt session)
      ;; Simulate a real submitted turn so `:active-input-boundary-marker' is set
      ;; and Assistant output is inserted right at the end of the tool run.
      (agent-ide-freeze-user-prompt session "edit foo.el")
      ;; Interleaved thinking + 2 completed tools (one with diff).
      (agent-ide-renderer-append-stream-chunk session 'thought "Checking files...")
      (agent-ide-transcript--render-tool
       session
       '((sessionUpdate . "tool_call")
         (toolCallId . "t1")
         (name . "read_file")
         (title . "File foo.el")
         (status . "completed")
         (content . "contents")))
      (agent-ide-transcript--render-tool
       session
       '((sessionUpdate . "tool_call")
         (toolCallId . "t2")
         (status . "completed")
         (content . [((type . "diff")
                      (path . "/tmp/foo.el")
                      (diff . "--- a/foo.el\n+++ b/foo.el\n@@ -1 +1 @@\n-old\n+new"))])))
      ;; Before Assistant replies, tools are still expanded live.
      (should-not (agent-ide--session-metadata-get session :tool-groups))
      ;; Assistant begins replying -> tool group auto-collapses!
      (agent-ide-renderer-append-stream-chunk session 'message "Done editing foo.el.")
      (agent-ide-renderer-finish-stream session)
      (let* ((groups (agent-ide--session-metadata-get session :tool-groups))
             (group (car groups))
             (body-ov (plist-get group :body-overlay))
             (header-ov (plist-get group :header-overlay))
             (header (overlay-get header-ov 'before-string)))
        (should (= (length groups) 1))
        (should (plist-get group :collapsed))
        (should (eq (overlay-get body-ov 'invisible) t))
        (should (eq (overlay-get body-ov 'keymap) agent-ide-tool-group-map))
        (should (string-match-p "2 steps" header))
        (should (string-match-p "1 file change" header))
        ;; Tool content is hidden inside `body-ov'.
        (goto-char (point-min))
        (should (search-forward "+new" nil t))
        (should (invisible-p (match-beginning 0)))
        ;; Assistant heading and reply stay strictly outside and visible.
        (goto-char (point-min))
        (should (search-forward "Assistant" nil t))
        (should (<= (overlay-end body-ov) (match-beginning 0)))
        (should-not (invisible-p (match-beginning 0)))
        (should (search-forward "Done editing foo.el." nil t))
        (should-not (invisible-p (match-beginning 0)))
        ;; Expanding clears body overlay keymap so inner buttons work unshadowed.
        (agent-ide-toggle-tool-group (overlay-start body-ov))
        (should-not (plist-get group :collapsed))
        (should-not (overlay-get body-ov 'invisible))
        (should-not (overlay-get body-ov 'keymap))
        (should (string-match-p "\\[hide\\]" (overlay-get header-ov 'before-string)))
        ;; Toggle-all collapses it back.
        (agent-ide-toggle-all-tool-groups)
        (should (plist-get group :collapsed))
        (should (eq (overlay-get body-ov 'invisible) t))))))

(ert-deftest agent-ide-ui-polish-lone-thinking-and-permissions-not-collapsed ()
  "Lone thinking blocks without tools and pending permissions are never auto-collapsed."
  (with-temp-buffer
    (agent-ide-session-mode)
    (let ((session (agent-ide-ui-polish-test--make-session))
          (agent-ide-auto-collapse-tools t))
      (setq-local agent-ide--session session)
      (agent-ide-renderer-initialize-buffer session)
      (agent-ide-renderer-create-prompt session)
      ;; Lone thinking followed by message -> no tool group created.
      (agent-ide-renderer-append-stream-chunk session 'thought "Just thinking.")
      (agent-ide-renderer-append-stream-chunk session 'message "Simple answer.")
      (agent-ide-renderer-finish-stream session)
      (should-not (agent-ide--session-metadata-get session :tool-groups))
      ;; Tool followed by pending permission -> permission breaks group and stays visible.
      (agent-ide-transcript--render-tool
       session
       '((sessionUpdate . "tool_call")
         (toolCallId . "t-perm")
         (name . "run_command")
         (title . "make test")
         (status . "completed")))
      (agent-ide-renderer-insert-permission
       session "perm-1" "rm -rf /tmp/x" "Command: rm -rf /tmp/x"
       [((optionId . "allow") (name . "Allow"))] #'ignore)
      (agent-ide-renderer-append-stream-chunk session 'message "Waiting.")
      (goto-char (point-min))
      (should (search-forward "[Approval required]" nil t))
      (should-not (invisible-p (match-beginning 0))))))

(provide 'agent-ide-ui-polish-test)
;;; agent-ide-ui-polish-test.el ends here
