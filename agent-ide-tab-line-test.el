;;; agent-ide-tab-line-test.el --- Tests for Agent IDE flat tab line -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)

(unless (featurep 'acp)
  (provide 'acp))

(require 'agent-ide-core)
(require 'agent-ide-renderer)
(require 'agent-ide-session-mode)
(require 'agent-ide-session)
(require 'agent-ide-tab-line)

(defun agent-ide-tab-line-test--make-session (directory status &rest plist)
  "Create a live test session for DIRECTORY with STATUS."
  (let* ((buf-name (or (plist-get plist :buffer-name)
                       (generate-new-buffer-name
                        (format "*agent-tab-test:%s*"
                                (agent-ide--directory-name directory)))))
         (buffer (get-buffer-create buf-name))
         (session (agent-ide--make-session
                   :directory (file-name-as-directory (expand-file-name directory))
                   :buffer buffer
                   :status status
                   :tool-calls (make-hash-table :test 'equal)
                   :models (plist-get plist :models))))
    (with-current-buffer buffer
      (agent-ide-session-mode)
      (setq-local default-directory (agent-ide-session-directory session))
      (setq-local agent-ide--session session)
      (add-hook 'kill-buffer-hook #'agent-ide--handle-buffer-killed nil t))
    (when-let* ((title (plist-get plist :title)))
      (agent-ide--session-metadata-put session :title title))
    session))

(defun agent-ide-tab-line-test--teardown ()
  "Clean up test sessions and buffers."
  (setq agent-ide--sessions nil)
  (setq agent-ide-tab-line-enable t)
  (dolist (buf (buffer-list))
    (when (string-prefix-p "*agent-tab-test:" (buffer-name buf))
      (let ((kill-buffer-hook nil))
        (kill-buffer buf)))))

(ert-deftest agent-ide-tab-line-enables-and-toggles-in-session-mode ()
  "Session buffers enable flat tab-line by default and toggle cleanly."
  (unwind-protect
      (let* ((s (agent-ide-tab-line-test--make-session "/tmp/alpha" "idle"))
             (buf (agent-ide-session-buffer s)))
        (with-current-buffer buf
          (should (equal tab-line-format '(:eval (agent-ide-tab-line--format))))
          (should agent-ide-tab-line--face-cookies))
        (agent-ide-tab-line-toggle)
        (should-not agent-ide-tab-line-enable)
        (with-current-buffer buf
          (should (null tab-line-format))
          (should (null agent-ide-tab-line--face-cookies)))
        (agent-ide-tab-line-toggle)
        (should agent-ide-tab-line-enable)
        (with-current-buffer buf
          (should (equal tab-line-format '(:eval (agent-ide-tab-line--format))))))
    (agent-ide-tab-line-test--teardown)))

(ert-deftest agent-ide-tab-line-renders-creation-order-and-separators ()
  "Tabs render oldest-to-newest, omit dividers next to active tab, and end with +."
  (unwind-protect
      (let ((a (agent-ide-tab-line-test--make-session "/tmp/alpha" "idle"))
            (b (agent-ide-tab-line-test--make-session "/tmp/beta" "running"))
            (c (agent-ide-tab-line-test--make-session "/tmp/gamma" "failed")))
        ;; `agent-ide--sessions' stores newest first.
        (setq agent-ide--sessions (list c b a))
        (with-current-buffer (agent-ide-session-buffer a)
          (let* ((parts (agent-ide-tab-line--render))
                 (plain (mapconcat #'substring-no-properties parts "")))
            (should (string-match-p "○ alpha.*● beta.*│.*● gamma.*\\+" plain))
            ;; No divider right after active tab `alpha'.
            (should-not (string-match-p "alpha.*│.*beta" plain))
            ;; First piece is active tab with `agent-ide-tab-line-tab-current'.
            (should (eq (get-text-property 0 'face (car parts))
                        'agent-ide-tab-line-tab-current)))))
    (agent-ide-tab-line-test--teardown)))

(ert-deftest agent-ide-tab-line-escapes-percent-in-title ()
  "Percent signs in session titles are escaped for tab-line rendering."
  (unwind-protect
      (let ((s (agent-ide-tab-line-test--make-session
                "/tmp/proj" "idle" :title "Fix 100% CPU")))
        (setq agent-ide--sessions (list s))
        (with-current-buffer (agent-ide-session-buffer s)
          (let* ((parts (agent-ide-tab-line--render))
                 (plain (mapconcat #'substring-no-properties parts "")))
            (should (string-match-p "Fix 100%% CPU" plain)))))
    (agent-ide-tab-line-test--teardown)))

(ert-deftest agent-ide-tab-line-status-and-tooltip-reflect-permission-and-tool ()
  "Pending permission takes precedence as `ask' and populates hover tooltip."
  (unwind-protect
      (let ((s (agent-ide-tab-line-test--make-session
                "/tmp/proj" "running"
                :models [((id . "m1") (name . "Gemini") (isDefault . t))])))
        (setq agent-ide--sessions (list s))
        (agent-ide-renderer--put-tool-record
         s "t1" '(:title "Run tests" :status "in_progress"))
        (with-current-buffer (agent-ide-session-buffer s)
          (let* ((tab (car (agent-ide-tab-line--render)))
                 (tip (get-text-property 0 'help-echo tab)))
            (should (string-match-p "Model: Gemini" tip))
            (should (string-match-p "Tool: Run tests" tip))
            (should (string-match-p "\\[running\\]" tip))))
        (agent-ide-renderer--put-tool-record
         s "p1" '(:permission t :pending t :title "Shell command"))
        (with-current-buffer (agent-ide-session-buffer s)
          (let* ((tab (car (agent-ide-tab-line--render)))
                 (tip (get-text-property 0 'help-echo tab))
                 (glyph-pos (string-match "●" tab)))
            (should glyph-pos)
            (should (memq 'agent-ide-tab-line-status-ask
                          (get-text-property glyph-pos 'face tab)))
            (should (string-match-p "awaiting your response" tip))
            (should (string-match-p "Waiting: Shell command" tip)))))
    (agent-ide-tab-line-test--teardown)))

(ert-deftest agent-ide-tab-line-overflow-scrolls-and-keeps-current-visible ()
  "Overflowing tabs show scroll indicators while keeping the active tab visible."
  (unwind-protect
      (let ((sessions
             (cl-loop for i from 1 to 8
                      collect (agent-ide-tab-line-test--make-session
                               (format "/tmp/project-%d" i) "idle"))))
        (setq agent-ide--sessions (reverse sessions))
        (let ((last-session (car (last sessions))))
          (with-current-buffer (agent-ide-session-buffer last-session)
            (set-window-parameter nil 'agent-ide-tab-line-offset 0)
            (set-window-parameter nil 'agent-ide-tab-line-manual-scroll nil)
            (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 40)))
              (let* ((parts (agent-ide-tab-line--render))
                     (plain (mapconcat #'substring-no-properties parts "")))
                (should (string-match-p "‹" plain))
                (should (string-match-p "project-8" plain)))))))
    (agent-ide-tab-line-test--teardown)))

(ert-deftest agent-ide-tab-line-keyboard-navigation-and-attention-jump ()
  "Next, previous, index selection, and jump-attention switch buffers in place."
  (unwind-protect
      (let* ((a (agent-ide-tab-line-test--make-session "/tmp/a" "idle"))
             (b (agent-ide-tab-line-test--make-session "/tmp/b" "running"))
             (c (agent-ide-tab-line-test--make-session "/tmp/c" "failed"))
             (win (selected-window)))
        (setq agent-ide--sessions (list c b a))
        (set-window-buffer win (agent-ide-session-buffer a))
        (agent-ide-tab-line-next)
        (should (eq (window-buffer win) (agent-ide-session-buffer b)))
        (agent-ide-tab-line-previous)
        (should (eq (window-buffer win) (agent-ide-session-buffer a)))
        ;; Wrap backward from first tab to last tab.
        (agent-ide-tab-line-previous)
        (should (eq (window-buffer win) (agent-ide-session-buffer c)))
        ;; Select 1-based index.
        (agent-ide-tab-line-select-index 2)
        (should (eq (window-buffer win) (agent-ide-session-buffer b)))
        ;; Jump to session needing attention (`c' is failed).
        (agent-ide-tab-line-jump-attention)
        (should (eq (window-buffer win) (agent-ide-session-buffer c))))
    (agent-ide-tab-line-test--teardown)))

(ert-deftest agent-ide-tab-line-close-switches-to-adjacent-session ()
  "Closing the active tab switches the window to an adjacent live session."
  (unwind-protect
      (let* ((agent-ide-tab-line-confirm-close nil)
             (a (agent-ide-tab-line-test--make-session "/tmp/a" "idle"))
             (b (agent-ide-tab-line-test--make-session "/tmp/b" "idle"))
             (c (agent-ide-tab-line-test--make-session "/tmp/c" "idle"))
             (win (selected-window)))
        (setq agent-ide--sessions (list c b a))
        (set-window-buffer win (agent-ide-session-buffer b))
        (with-current-buffer (agent-ide-session-buffer b)
          (agent-ide-tab-line-close-current))
        (should-not (buffer-live-p (agent-ide-session-buffer b)))
        ;; Next tab to the right (`c') is shown in the same window.
        (should (eq (window-buffer win) (agent-ide-session-buffer c)))
        ;; Closing background tab `a' keeps `c' displayed.
        (agent-ide-tab-line--close-session a win)
        (should-not (buffer-live-p (agent-ide-session-buffer a)))
        (should (eq (window-buffer win) (agent-ide-session-buffer c))))
    (agent-ide-tab-line-test--teardown)))

(ert-deftest agent-ide-tab-line-caches-until-session-changes ()
  "Tab-line formatting reuses its window cache until state changes."
  (unwind-protect
      (let* ((s (agent-ide-tab-line-test--make-session "/tmp/a" "idle"))
             (renders 0)
             (orig (symbol-function 'agent-ide-tab-line--render)))
        (setq agent-ide--sessions (list s))
        (set-window-parameter nil 'agent-ide-tab-line-cache nil)
        (with-current-buffer (agent-ide-session-buffer s)
          (cl-letf (((symbol-function 'agent-ide-tab-line--render)
                     (lambda ()
                       (cl-incf renders)
                       (funcall orig))))
            (agent-ide-tab-line--format)
            (agent-ide-tab-line--format)
            (agent-ide-tab-line--format)
            (should (= renders 1))
            (agent-ide--set-status s "running")
            (agent-ide-tab-line--format)
            (should (= renders 2)))))
    (agent-ide-tab-line-test--teardown)))

(ert-deftest agent-ide-tab-line-svg-pill-renders-and-escapes-xml ()
  "SVG pill generator emits valid rounded pill markup and XML-escapes labels."
  (let* ((palette (agent-ide-tab-line--palette))
         (active-svg (agent-ide-tab-line--svg-pill-body
                      "fupan <2> & test" "running" t t palette))
         (idle-svg (agent-ide-tab-line--svg-pill-body
                    "alpha" "idle" nil nil palette))
         (close-svg (agent-ide-tab-line--svg-pill-close t palette))
         (new-svg (agent-ide-tab-line--svg-icon-button 'new palette)))
    (should (string-prefix-p "<svg " active-svg))
    (should (string-match-p "fupan &lt;2&gt; &amp; test" active-svg))
    ;; Active running pill includes glow halo and drop shadow.
    (should (string-match-p "r=\"5.8\"" active-svg))
    (should (string-match-p "fill=\"#000000\"" active-svg))
    ;; Idle pill uses hollow ring and full rect when close button hidden.
    (should (string-match-p "fill=\"none\"" idle-svg))
    (should (string-match-p "<rect " idle-svg))
    ;; Close cap and new button emit vector path icons.
    (should (string-match-p "stroke-linecap=\"round\"" close-svg))
    (should (string-match-p "stroke-linecap=\"round\"" new-svg))))

(ert-deftest agent-ide-tab-line-hides-header-line-by-default-and-keeps-context-in-tooltip ()
  "Header line stays hidden by default while hover tooltip includes context left."
  (unwind-protect
      (let ((s (agent-ide-tab-line-test--make-session "/tmp/proj" "idle")))
        (setq agent-ide--sessions (list s))
        (agent-ide--session-metadata-put s :context-usage '((used . 25) (size . 100)))
        (agent-ide-renderer-update-header s)
        (with-current-buffer (agent-ide-session-buffer s)
          (should (null header-line-format))
          (let ((tip (agent-ide-tab-line--tooltip s "idle")))
            (should (string-match-p "context left: 75%" tip)))))
    (agent-ide-tab-line-test--teardown)))

(provide 'agent-ide-tab-line-test)

;;; agent-ide-tab-line-test.el ends here
