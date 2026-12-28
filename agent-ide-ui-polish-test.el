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

(provide 'agent-ide-ui-polish-test)
;;; agent-ide-ui-polish-test.el ends here
