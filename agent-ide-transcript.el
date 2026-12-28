;;; agent-ide-transcript.el --- Agent event handling -*- lexical-binding: t; -*-

;;; Commentary:

;; Interprets ACP notifications/requests and updates Agent IDE buffers.

;;; Code:

(require 'json)
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-ide-core)
(require 'agent-ide-renderer)
(require 'agent-ide-protocol)

(defvar agent-ide-message-chunk-functions nil
  "Hook run for each agent message text chunk.
Called with (SESSION TEXT) after the chunk is rendered in the transcript.")

(defun agent-ide-transcript--alist-object-p (value)
  "Return non-nil when VALUE is an ACP object represented as an alist."
  (and (listp value)
       (proper-list-p value)
       (cl-every (lambda (entry)
                   (and (consp entry)
                        (or (symbolp (car entry))
                            (stringp (car entry)))))
                 value)))

(defun agent-ide-transcript--content-text (content)
  "Return readable text from ACP CONTENT."
  (cond
   ((null content) "")
   ((stringp content) content)
   ((vectorp content)
    (mapconcat #'agent-ide-transcript--content-text (append content nil) "\n"))
   ((and (agent-ide-transcript--alist-object-p content)
         (equal (map-elt content 'type) "image")
         (stringp (map-elt content 'data))
         (stringp (map-elt content 'mimeType)))
    (format "\n![image](data:%s;base64,%s)\n"
            (map-elt content 'mimeType) (map-elt content 'data)))
   ((and (agent-ide-transcript--alist-object-p content)
         (map-elt content 'text))
    (map-elt content 'text))
   ((and (agent-ide-transcript--alist-object-p content)
         (map-elt content 'content))
    (agent-ide-transcript--content-text (map-elt content 'content)))
   ((agent-ide-transcript--alist-object-p content)
    (agent-ide--json-string content))
   ((listp content)
    (mapconcat #'agent-ide-transcript--content-text content "\n"))
   (t (format "%S" content))))

(defun agent-ide-transcript--tool-title (tool-call)
  "Return display title for TOOL-CALL."
  (or (agent-ide-transcript--nonblank-string (map-elt tool-call 'title))
      (agent-ide-transcript--nonblank-string (map-elt tool-call 'name))
      (agent-ide-transcript--nonblank-string (map-elt tool-call 'toolName))
      (agent-ide-transcript--nonblank-string (map-elt tool-call 'kind))))

(defun agent-ide-transcript--nonblank-string (value)
  "Return VALUE when it is a nonblank string."
  (when (and (stringp value)
             (not (string-empty-p (string-trim value))))
    (string-trim value)))

(defun agent-ide-transcript--command-string (command)
  "Return a readable shell COMMAND string."
  (cond
   ((stringp command)
    (agent-ide-transcript--nonblank-string command))
   ((vectorp command)
    (agent-ide-transcript--command-string (append command nil)))
   ((and (listp command)
         (not (keywordp (car-safe (car-safe command))))
         (cl-every #'stringp command))
    (agent-ide-transcript--nonblank-string
     (combine-and-quote-strings command)))
   ((listp command)
    (agent-ide-transcript--raw-command-string command))
   (t nil)))

(defun agent-ide-transcript--raw-command-string (raw)
  "Extract a command-like string from RAW input."
  (when (listp raw)
    (seq-some
     (lambda (key)
       (agent-ide-transcript--command-string (map-elt raw key)))
     '(command cmd shellCommand commandLine args argv invocation))))

(defun agent-ide-transcript--tool-field-string (tool-call key)
  "Return TOOL-CALL field KEY as a nonblank string."
  (agent-ide-transcript--nonblank-string (map-elt tool-call key)))

(defun agent-ide-transcript--web-search-tool-p (tool-call)
  "Return non-nil when TOOL-CALL looks like a web search."
  (let* ((raw (map-elt tool-call 'rawInput))
         (content (map-elt tool-call 'content))
         (haystack (string-join
                    (delq nil
                          (list (agent-ide-transcript--tool-field-string
                                 tool-call 'kind)
                                (agent-ide-transcript--tool-field-string
                                 tool-call 'title)
                                (agent-ide-transcript--tool-field-string
                                 tool-call 'name)
                                (agent-ide-transcript--tool-field-string
                                 tool-call 'toolName)))
                    " ")))
    (or (string-match-p "\\b\\(?:web\\|search\\|browser\\)\\b"
                        (downcase haystack))
        (and (listp raw)
             (or (map-elt raw 'query)
                 (map-elt raw 'queries))
             (not (seq-some (lambda (key) (map-elt raw key))
                            '(command cmd shellCommand commandLine args argv))))
        (agent-ide-transcript--web-search-result-query content))))

(defun agent-ide-transcript--query-list (value)
  "Return VALUE as a list of nonblank query strings."
  (cond
   ((stringp value)
    (when-let* ((query (agent-ide-transcript--nonblank-string value)))
      (list query)))
   ((vectorp value)
    (seq-mapcat #'agent-ide-transcript--query-list (append value nil)))
   ((and (listp value)
         (not (agent-ide-transcript--alist-object-p value)))
    (seq-mapcat #'agent-ide-transcript--query-list value))))

(defun agent-ide-transcript--web-search-queries (tool-call)
  "Return web search queries from TOOL-CALL."
  (let ((raw (map-elt tool-call 'rawInput)))
    (delete-dups
     (append (agent-ide-transcript--query-list (map-elt raw 'query))
             (agent-ide-transcript--query-list (map-elt raw 'queries))))))

(defun agent-ide-transcript--web-search-result-query (content)
  "Return query from web search result CONTENT text."
  (let ((text (agent-ide-transcript--content-text content)))
    (when (and (stringp text)
               (string-match
                "Web search results for query: \"\\([^\"]+\\)\""
                text))
      (match-string 1 text))))

(defun agent-ide-transcript--content-list (content)
  "Return CONTENT as a list when it represents a sequence."
  (cond
   ((vectorp content) (append content nil))
   ((and (listp content)
         (not (agent-ide-transcript--alist-object-p content)))
    content)
   (content (list content))
   (t nil)))

(defun agent-ide-transcript--diff-content-p (content)
  "Return non-nil when CONTENT looks like a file diff object."
  (and (agent-ide-transcript--alist-object-p content)
       (or (map-elt content 'path)
           (map-elt content 'diff)
           (map-elt content 'patch)
           (map-elt content 'output)
           (map-elt content 'text)
           (map-elt content 'changes)
           (map-elt content 'oldText)
           (map-elt content 'newText))
       (member (map-elt content 'type) '("diff" "create" "update" "delete" nil))))

(defun agent-ide-transcript--top-level-diffs (items)
  "Return top-level diff objects from ITEMS without nested duplicates."
  (let ((diffs (seq-filter #'agent-ide-transcript--diff-content-p items)))
    (or (seq-filter (lambda (diff)
                      (not (map-elt diff 'changes)))
                    diffs)
        diffs)))

(defun agent-ide-transcript--diff-action (diff)
  "Return a short action string for DIFF."
  (or (map-elt diff 'type)
      (cond
       ((and (not (map-elt diff 'oldText))
             (map-elt diff 'newText))
        "create")
       ((and (map-elt diff 'oldText)
             (not (map-elt diff 'newText)))
        "delete")
       (t "diff"))))

(defun agent-ide-transcript--count-lines (text)
  "Return number of lines in TEXT."
  (if (stringp text)
      (1+ (cl-count ?\n text))
    0))

(defun agent-ide-transcript--diff-stat (diff)
  "Return a compact change stat for DIFF."
  (let* ((stats (agent-ide-transcript--diff-text-stats
                 (agent-ide-transcript--diff-text diff)))
         (old-text (map-elt diff 'oldText))
         (new-text (map-elt diff 'newText)))
    (if (and (null stats)
             (stringp old-text)
             (stringp new-text)
             (string= old-text new-text))
        "no changes"
      (let* ((old-lines (or (plist-get stats :removed)
                            (agent-ide-transcript--count-lines old-text)))
             (new-lines (or (plist-get stats :added)
                            (agent-ide-transcript--count-lines new-text)))
             (lines (or (plist-get stats :line-count)
                        (max old-lines new-lines))))
        (format "+%d/-%d, %d %s"
                new-lines
                old-lines
                lines
                (if (= lines 1) "line" "lines"))))))

(defun agent-ide-transcript--file-name (path)
  "Return a compact display name for PATH."
  (if (stringp path)
      (file-name-nondirectory (directory-file-name path))
    "file"))

(defun agent-ide-transcript--apply-patch-file-paths (text)
  "Return file paths mentioned by an apply-patch TEXT."
  (when (stringp text)
    (let (paths)
      (dolist (line (split-string text "\n"))
        (when (string-match
               (rx line-start
                   "*** "
                   (or "Add" "Update" "Delete")
                   " File: "
                   (group (+ nonl))
                   line-end)
               line)
          (push (match-string 1 line) paths)))
      (nreverse paths))))

(defun agent-ide-transcript--apply-patch-file-diff-header (kind path move-to)
  "Return unified diff file header for apply-patch KIND PATH MOVE-TO."
  (pcase kind
    ("Add" (format "--- /dev/null\n+++ b/%s" path))
    ("Delete" (format "--- a/%s\n+++ /dev/null" path))
    (_ (format "--- a/%s\n+++ b/%s" path (or move-to path)))))

(defun agent-ide-transcript--apply-patch-diff-text (text)
  "Convert apply-patch TEXT to a unified-diff-like string, or nil."
  (when (and (stringp text)
             (string-match-p (rx line-start "*** Begin Patch") text))
    (let (sections kind path move-to body)
      (cl-labels
          ((flush-section
            ()
            (when path
              (push (string-join
                     (cons (agent-ide-transcript--apply-patch-file-diff-header
                            kind path move-to)
                           (nreverse body))
                     "\n")
                    sections))
            (setq kind nil
                  path nil
                  move-to nil
                  body nil)))
        (dolist (line (split-string text "\n"))
          (cond
           ((string-match
             (rx line-start
                 "*** "
                 (group (or "Add" "Update" "Delete"))
                 " File: "
                 (group (+ nonl))
                 line-end)
             line)
            (flush-section)
            (setq kind (match-string 1 line)
                  path (match-string 2 line)))
           ((and path
                 (string-match
                  (rx line-start "*** Move to: " (group (+ nonl)) line-end)
                  line))
            (setq move-to (match-string 1 line)))
           ((or (string-match-p
                 (rx line-start "*** " (or "Begin Patch" "End Patch") line-end)
                 line)
                (string-match-p
                 (rx line-start "*** End of File" line-end)
                 line))
            nil)
           (path
            (push line body))))
        (flush-section)
        (when sections
          (string-join (nreverse sections) "\n\n"))))))

(defun agent-ide-transcript--diff-text-has-file-header-p (diff path)
  "Return non-nil when DIFF already contains a file header for PATH."
  (or (string-match-p (rx line-start "diff --") diff)
      (and path
           (string-match-p (regexp-quote (format "+++ %s" path)) diff))
      (and path
           (string-match-p (regexp-quote (format "+++ b/%s" path)) diff))
      (and path
           (string-match-p (regexp-quote (format "*** Update File: %s" path))
                           diff))
      (and path
           (string-match-p (regexp-quote (format "*** Add File: %s" path))
                           diff))
      (and path
           (string-match-p (regexp-quote (format "*** Delete File: %s" path))
                           diff))))

(defun agent-ide-transcript--wrap-headerless-diff (path diff)
  "Return DIFF wrapped with standard file headers for PATH."
  (string-join
   (list (format "diff --git a/%s b/%s" path path)
         (format "--- a/%s" path)
         (format "+++ b/%s" path)
         diff)
   "\n"))

(defun agent-ide-transcript--diff-lines (text)
  "Return TEXT split into diff lines without trailing newline markers."
  (if (stringp text)
      (split-string (string-trim-right text "\n") "\n")
    nil))

(defun agent-ide-transcript--diff-file-header (side path text)
  "Return unified diff file header on SIDE for PATH and TEXT."
  (if (or (null text) (string-empty-p text))
      (format "%s /dev/null" side)
    (format "%s %s/%s"
            side
            (if (string= side "---") "a" "b")
            path)))

(defun agent-ide-transcript--normalize-computed-diff (raw path old-text new-text)
  "Normalize RAW unified diff for PATH between OLD-TEXT and NEW-TEXT."
  (let ((old-header (agent-ide-transcript--diff-file-header "---" path old-text))
        (new-header (agent-ide-transcript--diff-file-header "+++" path new-text))
        (result nil)
        (state 'start))
    (dolist (line (split-string raw "\n"))
      (pcase state
        ('start
         (cond
          ((string-prefix-p "--- " line)
           (push old-header result)
           (setq state 'old))
          ((string-prefix-p "Binary files " line)
           (push line result)
           (setq state 'done))))
        ('old
         (when (string-prefix-p "+++ " line)
           (push new-header result)
           (setq state 'body)))
        ('body
         (push line result))
        (_ nil)))
    (string-trim-right (string-join (nreverse result) "\n") "\n")))

(defun agent-ide-transcript--unified-diff-fallback (path old-text new-text)
  "Return naive unified diff when external diff is unavailable."
  (let* ((path (or path "unknown"))
         (old-text (or old-text ""))
         (new-text (or new-text ""))
         (old-lines (agent-ide-transcript--diff-lines old-text))
         (new-lines (agent-ide-transcript--diff-lines new-text))
         (old-count (length old-lines))
         (new-count (length new-lines)))
    (string-join
     (append
      (list (agent-ide-transcript--diff-file-header "---" path old-text)
            (agent-ide-transcript--diff-file-header "+++" path new-text)
            (format "@@ -1,%d +1,%d @@" old-count new-count))
      (mapcar (lambda (line) (concat "-" line)) old-lines)
      (mapcar (lambda (line) (concat "+" line)) new-lines))
     "\n")))

(defun agent-ide-transcript--compute-unified-diff-from-text (path old-text new-text)
  "Return unified diff for PATH comparing OLD-TEXT to NEW-TEXT."
  (let* ((path (or path "unknown"))
         (old-text (or old-text ""))
         (new-text (or new-text "")))
    (cond
     ((string= old-text new-text)
      nil)
     ((not (executable-find "diff"))
      (agent-ide-transcript--unified-diff-fallback path old-text new-text))
     (t
      (let ((old-file (make-temp-file "agent-ide-old"))
            (new-file (make-temp-file "agent-ide-new")))
        (unwind-protect
            (progn
              (with-temp-file old-file (insert old-text))
              (with-temp-file new-file (insert new-text))
              (let ((raw (with-temp-buffer
                           (call-process "diff" nil t nil "-U3" old-file new-file)
                           (buffer-string))))
                (if (string-empty-p (string-trim raw))
                    (agent-ide-transcript--unified-diff-fallback
                     path old-text new-text)
                  (agent-ide-transcript--normalize-computed-diff
                   raw path old-text new-text))))
          (when (file-exists-p old-file) (delete-file old-file))
          (when (file-exists-p new-file) (delete-file new-file))))))))

(defun agent-ide-transcript--unified-diff (diff)
  "Return a compact unified diff string for DIFF."
  (agent-ide-transcript--compute-unified-diff-from-text
   (or (map-elt diff 'path) "unknown")
   (map-elt diff 'oldText)
   (map-elt diff 'newText)))

(defun agent-ide-transcript--unified-diffs (diffs)
  "Return unified diff text for DIFFS, or nil when all diffs are empty."
  (agent-ide-transcript--nonblank-string
   (string-join
    (delq nil
          (mapcar #'agent-ide-transcript--diff-text diffs))
    "\n\n")))

(defvar agent-ide-transcript--diff-cache nil
  "Dynamically scoped cache shared by one tool display calculation.")

(defun agent-ide-transcript--diff-text (diff)
  "Extract DIFF once per tool update, including empty results."
  (if (not agent-ide-transcript--diff-cache)
      (agent-ide-transcript--compute-diff-text diff)
    (let ((cached (gethash diff agent-ide-transcript--diff-cache 'missing)))
      (if (eq cached 'missing)
          (puthash diff (agent-ide-transcript--compute-diff-text diff)
                   agent-ide-transcript--diff-cache)
        cached))))

(defun agent-ide-transcript--compute-diff-text (diff)
  "Extract normalized diff text from DIFF."
  (let ((item-diff (or (map-elt diff 'diff)
                       (map-elt diff 'patch)
                       (map-elt diff 'output)
                       (map-elt diff 'text)))
        (path (map-elt diff 'path)))
    (cond
     ((and (stringp item-diff)
           (not (string-empty-p (string-trim item-diff))))
      (let ((normalized (or (agent-ide-transcript--apply-patch-diff-text
                             item-diff)
                            item-diff)))
        (if (and path
                 (not (agent-ide-transcript--diff-text-has-file-header-p
                       normalized path)))
            (agent-ide-transcript--wrap-headerless-diff path normalized)
          normalized)))
     ((map-elt diff 'changes)
      (agent-ide-transcript--unified-diffs
       (agent-ide-transcript--content-list (map-elt diff 'changes))))
     ((or (map-elt diff 'oldText)
          (map-elt diff 'newText))
      (agent-ide-transcript--unified-diff diff)))))

(defun agent-ide-transcript--diff-text-stats (diff-text)
  "Return a plist summarizing DIFF-TEXT."
  (when (and (stringp diff-text)
             (not (string-empty-p (string-trim diff-text))))
    (let ((added 0)
          (removed 0)
          filename)
      (dolist (line (split-string diff-text "\n"))
        (cond
         ((and (not filename)
               (string-match
                (rx line-start "diff --git " (? "a/")
                    (group (+ (not (any " \n")))))
                line))
          (setq filename (match-string 1 line)))
         ((string-match (rx line-start "+++" (+ space) (? "b/")
                            (group (+ (not (any " \n")))))
                        line)
          (setq filename (or filename (match-string 1 line))))
         ((and (string-prefix-p "+" line)
               (not (string-prefix-p "+++" line)))
          (setq added (1+ added)))
         ((and (string-prefix-p "-" line)
               (not (string-prefix-p "---" line)))
          (setq removed (1+ removed)))))
      (list :filename (or filename "changes")
            :added added
            :removed removed
            :line-count (agent-ide-transcript--count-lines diff-text)))))

(defun agent-ide-transcript--format-diff-line (diff &optional controls)
  "Return a Codex-like summary line for DIFF.
When CONTROLS is non-nil, append inline diff action buttons."
  (let* ((diff-text (agent-ide-transcript--diff-text diff))
         (stats (agent-ide-transcript--diff-text-stats diff-text))
         (path (or (plist-get stats :filename)
                   (map-elt diff 'path)
                   "unknown"))
         (action (agent-ide-transcript--diff-action diff)))
    (format "  └ [%s] %s\n  └ diff: %s (%s)%s"
            action
            path
            (agent-ide-transcript--file-name path)
            (agent-ide-transcript--diff-stat diff)
            (if controls " [expand] [open diff]" ""))))

(defun agent-ide-transcript--format-diff-lines (diffs &optional has-output)
  "Return Codex-like summary lines for DIFFS.
When HAS-OUTPUT is non-nil (default t), append expand/open controls on
the last diff line."
  (let ((index 0)
        (count (length diffs))
        (show-controls (if (eq has-output :none) nil t)))
    (mapconcat (lambda (diff)
                 (setq index (1+ index))
                 (agent-ide-transcript--format-diff-line
                  diff (and show-controls (= index count))))
               diffs
               "\n")))

(defun agent-ide-transcript--command-output-text (tool-call)
  "Return readable output text for TOOL-CALL."
  (agent-ide-transcript--content-text (map-elt tool-call 'content)))

(defun agent-ide-transcript--line-count-label (text)
  "Return compact line count label for TEXT."
  (let ((lines (agent-ide-transcript--count-lines text)))
    (format "%d %s" lines (if (= lines 1) "line" "lines"))))

(defun agent-ide-transcript--tool-detail-text (tool-call)
  "Return expanded detail text for TOOL-CALL."
  (agent-ide-transcript--nonblank-string
   (agent-ide-transcript--tool-body tool-call)))

(defun agent-ide-transcript--tool-heading-name (tool-call)
  "Return explicit tool name from TOOL-CALL to display on the heading line.
Prefer `name' or `toolName', or a snake_case `kind' identifier such as
`run_command' or `read_file'."
  (or (agent-ide-transcript--nonblank-string (map-elt tool-call 'name))
      (agent-ide-transcript--nonblank-string (map-elt tool-call 'toolName))
      (when-let* ((kind (agent-ide-transcript--nonblank-string (map-elt tool-call 'kind)))
                  ((string-match-p "_" kind)))
        kind)))

(defconst agent-ide-transcript--direct-input-keys
  '(CommandLine command query queries pattern path Path file url)
  "Single-value `rawInput' keys displayed directly without a key prefix.")

(defconst agent-ide-transcript--priority-input-keys
  '("query" "expr" "promql" "logsql" "sql" "commandline" "command"
    "path" "file" "uri" "url" "pattern" "queries" "title" "name"
    "id" "service" "metric" "message" "prompt")
  "Lowercased parameter names prioritized in compact `rawInput' summaries.")

(defconst agent-ide-transcript--wrapper-input-keys
  '(Arguments arguments input params)
  "Nested container keys unwrapped when summarizing structured `rawInput'.")

(defun agent-ide-transcript--parse-json-object (value)
  "Return VALUE as an alist JSON object when possible, or nil."
  (cond
   ((and (agent-ide-transcript--alist-object-p value) value)
    value)
   ((and (stringp value)
         (string-prefix-p "{" (string-trim-left value)))
    (let ((parsed (ignore-errors
                    (json-parse-string value
                                       :object-type 'alist
                                       :array-type 'array
                                       :null-object nil
                                       :false-object :false))))
      (when (and (agent-ide-transcript--alist-object-p parsed) parsed)
        parsed)))
   (t nil)))

(defun agent-ide-transcript--raw-input-args (raw)
  "Extract structured argument alist from RAW input, unwrapping containers.
Returns a cons cell (ARGS . WRAPPED-P), or nil when RAW has no arguments."
  (when-let* ((obj (agent-ide-transcript--parse-json-object raw)))
    (let ((wrapped-entry
           (seq-find (lambda (key) (map-contains-key obj key))
                     agent-ide-transcript--wrapper-input-keys)))
      (if wrapped-entry
          (when-let* ((inner (agent-ide-transcript--parse-json-object
                              (map-elt obj wrapped-entry))))
            (cons inner t))
        (cons obj nil)))))

(defun agent-ide-transcript--structured-raw-input-p (raw)
  "Return non-nil when RAW has structured parameters to summarize."
  (when-let* ((extracted (agent-ide-transcript--raw-input-args raw))
              (args (car extracted))
              (wrapped (cdr extracted)))
    (or wrapped
        (> (length args) 1)
        (and (= (length args) 1)
             (not (memq (caar args) agent-ide-transcript--direct-input-keys))))))

(defun agent-ide-transcript--key-name (key)
  "Return KEY (symbol or string) as a string."
  (if (symbolp key) (symbol-name key) (format "%s" key)))

(defun agent-ide-transcript--format-param-value (value)
  "Format parameter VALUE concisely for single-line display, or nil if empty."
  (cond
   ((null value) nil)
   ((eq value t) "true")
   ((eq value :false) "false")
   ((numberp value) (number-to-string value))
   ((stringp value)
    (let ((clean (string-trim (replace-regexp-in-string "[[:space:]\n\r\t]+" " " value))))
      (unless (string-empty-p clean)
        (let ((short (if (> (string-width clean) 60)
                         (truncate-string-to-width clean 60 nil nil "…")
                       clean)))
          (if (string-match-p "[[:space:],=]" short)
              (format "\"%s\"" short)
            short)))))
   ((vectorp value)
    (let ((len (length value)))
      (cond
       ((= len 0) nil)
       ((and (<= len 3)
             (cl-every (lambda (v) (or (stringp v) (numberp v) (memq v '(t :false))))
                       (append value nil)))
        (let ((items (delq nil (mapcar #'agent-ide-transcript--format-param-value
                                       (append value nil)))))
          (when items (format "[%s]" (string-join items ", ")))))
       (t (format "[%d items]" len)))))
   ((agent-ide-transcript--alist-object-p value)
    (if value "{...}" nil))
   (t
    (let ((s (format "%s" value)))
      (if (> (string-width s) 40)
          (truncate-string-to-width s 40 nil nil "…")
        s)))))

(defun agent-ide-transcript--order-input-entries (args)
  "Order ARGS alist so high-signal parameter keys appear first."
  (let (priority rest)
    (dolist (entry args)
      (let* ((name (downcase (agent-ide-transcript--key-name (car entry))))
             (rank (cl-position name agent-ide-transcript--priority-input-keys
                                :test #'string=)))
        (if rank
            (push (cons rank entry) priority)
          (push entry rest))))
    (append (mapcar #'cdr (sort priority (lambda (a b) (< (car a) (car b)))))
            (nreverse rest))))

(defun agent-ide-transcript--format-raw-input-summary (raw &optional max-width)
  "Return a compact single-line `key=value' summary for structured RAW input."
  (when-let* ((extracted (agent-ide-transcript--raw-input-args raw))
              (args (car extracted)))
    (let ((limit (or max-width 96))
          (parts nil))
      (dolist (entry (agent-ide-transcript--order-input-entries args))
        (when-let* ((val-str (agent-ide-transcript--format-param-value (cdr entry))))
          (push (format "%s=%s" (agent-ide-transcript--key-name (car entry)) val-str)
                parts)))
      (when parts
        (let ((joined (string-join (nreverse parts) ", ")))
          (if (> (string-width joined) limit)
              (truncate-string-to-width joined limit nil nil "…")
            joined))))))

(defun agent-ide-transcript--format-raw-input-json (raw)
  "Return pretty-printed JSON block for structured RAW input, or nil."
  (when-let* ((extracted (agent-ide-transcript--raw-input-args raw))
              (args (car extracted)))
    (condition-case nil
        (let ((json-encoding-pretty-print t)
              (json-encoding-default-indentation "  "))
          (format "Input:\n```json\n%s\n```"
                  (string-trim-right (json-encode args))))
      (error nil))))

(defun agent-ide-transcript--tool-summary-text (tool-call &optional heading-title)
  "Return compact summary text for TOOL-CALL.
When HEADING-TITLE is non-nil, prefer a candidate distinct from it and
avoid falling back to a bare tool name or generic category."
  (let* ((raw (map-elt tool-call 'rawInput))
         (structured-p (agent-ide-transcript--structured-raw-input-p raw))
         (structured-input (when structured-p
                             (agent-ide-transcript--format-raw-input-summary raw)))
         (direct-input (when (and raw (not structured-p))
                         (seq-some
                          (lambda (key)
                            (agent-ide-transcript--command-string (map-elt raw key)))
                          agent-ide-transcript--direct-input-keys)))
         (input (or structured-input direct-input))
         (raw-title (agent-ide-transcript--nonblank-string (map-elt tool-call 'title)))
         (tool-name (agent-ide-transcript--tool-heading-name tool-call))
         (kind (agent-ide-transcript--nonblank-string (map-elt tool-call 'kind)))
         (arg-candidates (delq nil (list raw-title input)))
         (all-candidates (delq nil (list raw-title input tool-name kind))))
    (if heading-title
        (seq-find (lambda (candidate) (not (equal candidate heading-title)))
                  arg-candidates)
      (car all-candidates))))

(defun agent-ide-transcript--tool-summary-body (summary detail)
  "Return compact body for SUMMARY and optional DETAIL."
  (format "  └ %s%s"
          (or summary "Tool call")
          (if detail " [expand]" "")))

(defun agent-ide-transcript--codex-tool-display (tool-call &optional update-only existing-title)
  "Return plist display data for TOOL-CALL in a Codex-like style.
When UPDATE-ONLY is non-nil, omit fallback titles so the renderer keeps the
existing tool heading.  EXISTING-TITLE is the heading already rendered for
this tool, used to avoid repeating the title in the body."
  (let* ((agent-ide-transcript--diff-cache (make-hash-table :test 'eq))
         (raw (map-elt tool-call 'rawInput))
         (content (map-elt tool-call 'content))
         (items (agent-ide-transcript--content-list content))
         (diffs (agent-ide-transcript--top-level-diffs items))
         (command (agent-ide-transcript--raw-command-string raw))
         (tool-id (agent-ide-transcript--tool-id tool-call))
         (tool-name (agent-ide-transcript--tool-heading-name tool-call))
         (title (agent-ide-transcript--tool-title tool-call))
         (preferred-heading (or (and tool-name
                                     (not (agent-ide-transcript--tool-title-id-p
                                           tool-name tool-id))
                                     tool-name)
                                (and title
                                     (not (agent-ide-transcript--tool-title-id-p
                                           title tool-id))
                                     title)))
         (resolved-title (and (not update-only)
                              (or preferred-heading
                                  (agent-ide-transcript--tool-summary-text tool-call)
                                  "Tool call")))
         (heading (or resolved-title existing-title))
         (summary (agent-ide-transcript--tool-summary-text tool-call heading)))
    (cond
     (diffs
      (let ((unified (agent-ide-transcript--unified-diffs diffs)))
        (list :title (format "Prepared %d file %s"
                             (length diffs)
                             (if (= (length diffs) 1) "change" "changes"))
              :body (agent-ide-transcript--format-diff-lines
                     diffs (if unified t :none))
              :expanded-output unified)))
     (command
      (let ((output (agent-ide-transcript--command-output-text tool-call)))
        (list :title (or (and (not update-only) tool-name) "Ran command")
              :body (string-join
                     (delq nil
                           (list (format "  $ %s" command)
                                 (when (and output
                                            (not (string-empty-p
                                                  (string-trim output))))
                                   (format "  └ output: %s [expand]"
                                           (agent-ide-transcript--line-count-label
                                            output)))))
                     "\n")
              :expanded-output output)))
     (t
      (let* ((detail (agent-ide-transcript--tool-detail-text tool-call))
             (duplicate-p (and heading summary (equal summary heading))))
        (list :title resolved-title
              :body (cond
                     (duplicate-p nil)
                     (summary
                      (agent-ide-transcript--tool-summary-body summary detail))
                     ((and detail (not update-only) (not heading))
                      (agent-ide-transcript--tool-summary-body nil detail)))
              :expanded-output detail))))))

(defun agent-ide-transcript--tool-title-id-p (title tool-id)
  "Return non-nil when TITLE is just a generated TOOL-ID."
  (and (stringp title)
       (or (equal title tool-id)
           (string-match-p "\\`\\(?:call\\|fc\\)_[[:alnum:]_]+\\'" title))))

(defun agent-ide-transcript--tool-title-cache-key (tool-id)
  "Return metadata key for TOOL-ID title cache."
  (intern (format ":tool-title-%s" tool-id)))

(defun agent-ide-transcript--tool-id (tool-call)
  "Return stable renderer key for TOOL-CALL."
  (or (map-elt tool-call 'toolCallId)
      (map-elt tool-call 'id)
      (format "tool-%s" (sxhash tool-call))))

(defun agent-ide-transcript--format-tool-argument (title)
  "Return TITLE formatted as a compact tool argument line."
  (when-let* ((title (agent-ide-transcript--nonblank-string title)))
    (format "  └ %s" title)))

(defun agent-ide-transcript--tool-output (tool-call)
  "Return output text carried by TOOL-CALL content."
  (let ((content (agent-ide-transcript--content-text
                  (map-elt tool-call 'content))))
    (agent-ide-transcript--nonblank-string content)))

(defun agent-ide-transcript--join-tool-body (&rest parts)
  "Join nonblank PARTS into a compact tool body."
  (string-join
   (delq nil
         (mapcar #'agent-ide-transcript--nonblank-string parts))
   "\n"))

(defun agent-ide-transcript--tool-argument-body (tool-call)
  "Return the argument line for TOOL-CALL.
ACP `tool_call_update' events report arguments in their `title' field."
  (agent-ide-transcript--format-tool-argument
   (map-elt tool-call 'title)))

(defun agent-ide-transcript--tool-body (tool-call)
  "Return body text for TOOL-CALL."
  (let* ((raw (map-elt tool-call 'rawInput))
         (command (agent-ide-transcript--raw-command-string raw))
         (description (and (agent-ide-transcript--alist-object-p raw)
                           (map-elt raw 'description)))
         (structured-json (and (not command)
                               (agent-ide-transcript--structured-raw-input-p raw)
                               (agent-ide-transcript--format-raw-input-json raw)))
         (content (agent-ide-transcript--content-text
                   (map-elt tool-call 'content)))
         (has-content (and (stringp content) (not (string-empty-p (string-trim content)))))
         (parts nil))
    (when command
      (push (format "Command: %s" command) parts))
    (when description
      (push (format "Description: %s" description) parts))
    (when structured-json
      (push structured-json parts))
    (when has-content
      (push (if structured-json
                (format "Output:\n%s" content)
              content)
            parts))
    (string-join (nreverse parts) "\n\n")))

(defun agent-ide-transcript--tool-input-cache (session)
  "Return hash table caching `rawInput' by tool call ID for SESSION."
  (or (agent-ide--session-metadata-get session :tool-inputs)
      (agent-ide--session-metadata-put
       session :tool-inputs (make-hash-table :test 'equal))))

(defun agent-ide-transcript--merge-cached-input (session tool-id update)
  "Cache `rawInput' from UPDATE under TOOL-ID, or fill it from cache if absent."
  (let* ((cache (agent-ide-transcript--tool-input-cache session))
         (raw (map-elt update 'rawInput)))
    (cond
     (raw
      (puthash tool-id raw cache)
      update)
     ((gethash tool-id cache)
      (cons (cons 'rawInput (gethash tool-id cache)) update))
     (t update))))

(defun agent-ide-transcript--render-tool (session update)
  "Render ACP tool UPDATE for SESSION."
  (let* ((tool-id (agent-ide-transcript--tool-id update))
         (enriched (agent-ide-transcript--merge-cached-input session tool-id update))
         (display (agent-ide-transcript--codex-tool-display enriched)))
    (agent-ide-renderer-update-tool
     session
     tool-id
     (plist-get display :title)
     (plist-get display :body)
     (map-elt update 'status)
     nil
     (plist-get display :expanded-output))))

(defun agent-ide-transcript--render-tool-update (session update)
  "Render ACP tool UPDATE for SESSION."
  (let* ((tool-id (agent-ide-transcript--tool-id update))
         (enriched (agent-ide-transcript--merge-cached-input session tool-id update))
         (existing (agent-ide-renderer--tool-record session tool-id))
         (existing-title (and existing (plist-get existing :title)))
         (display (agent-ide-transcript--codex-tool-display
                   enriched t existing-title)))
    (agent-ide-renderer-update-tool
     session
     tool-id
     (plist-get display :title)
     (plist-get display :body)
     (map-elt update 'status)
     nil
     (plist-get display :expanded-output))))

(defun agent-ide-transcript--plan-entries (entries)
  "Return ENTRIES as a list when it represents a sequence of plan items."
  (cond
   ((vectorp entries) (append entries nil))
   ((and (listp entries)
         (not (agent-ide-transcript--alist-object-p entries)))
    entries)
   (t nil)))

(defun agent-ide-transcript--plan-title (entries)
  "Return a Plan heading with progress count when ENTRIES is a sequence."
  (let ((items (agent-ide-transcript--plan-entries entries)))
    (if (not items)
        "Plan"
      (let* ((total (length items))
             (done (cl-count-if
                    (lambda (entry)
                      (and (listp entry)
                           (member (downcase (or (map-elt entry 'status) ""))
                                   '("completed" "done"))))
                    items)))
        (format "Plan · %d/%d" done total)))))

(defun agent-ide-transcript--format-plan (entries)
  "Return styled, readable plan ENTRIES with semantic status icons."
  (let ((items (agent-ide-transcript--plan-entries entries)))
    (cond
     (items
      (mapconcat
       (lambda (entry)
         (let* ((text (or (and (listp entry) (map-elt entry 'content))
                          (and (listp entry) (map-elt entry 'text))
                          (format "%S" entry)))
                (status (downcase (or (and (listp entry) (map-elt entry 'status)) ""))))
           (pcase status
             ((or "completed" "done")
              (concat "  "
                      (agent-ide-renderer--status-icon
                       'done "✓" 'agent-ide-card-bar-done-face)
                      " "
                      (propertize text 'face 'agent-ide-plan-done-face)))
             ((or "in_progress" "in-progress" "running")
              (concat "  "
                      (agent-ide-renderer--status-icon
                       'chevron-right "▸" 'agent-ide-card-bar-running-face)
                      " "
                      (propertize text 'face 'agent-ide-plan-active-face)))
             (_
              (concat "  "
                      (agent-ide-renderer--status-icon
                       'muted "○" 'agent-ide-card-bar-muted-face)
                      " "
                      (propertize text 'face 'agent-ide-plan-pending-face))))))
       items
       "\n"))
     ((stringp entries) entries)
     (t (format "%S" entries)))))

(defun agent-ide-transcript-handle-notification (session notification)
  "Handle ACP NOTIFICATION for SESSION."
  (let ((id (agent-ide--get-in notification '(params sessionId))))
    (unless (and id (agent-ide-session-acp-session-id session)
                 (not (equal id (agent-ide-session-acp-session-id session))))
      (if (and (equal (map-elt notification 'method) "session/update")
               (agent-ide--session-metadata-get session :loading-history))
          (agent-ide--session-metadata-put
           session :replay-notifications
           (cons notification (agent-ide--session-metadata-get session :replay-notifications)))
        (agent-ide-transcript--render-notification session notification)))))

(defun agent-ide-transcript-replay (session notifications)
  "Replace SESSION history with NOTIFICATIONS, preserving its editable draft.
Called only after a successful load.  Historical messages never run live hooks."
  (let ((draft (agent-ide-renderer-current-input session t)))
    (with-current-buffer (agent-ide-session-buffer session)
      (when (agent-ide-renderer-input-active-p session)
        (agent-ide-renderer-freeze-current-input session))
      (remove-overlays)
      (agent-ide-renderer-reset-stream session)
      (setf (agent-ide-session-tool-calls session) (make-hash-table :test 'equal)
            (agent-ide-session-prompt-history session) nil
            (agent-ide-session-prompt-history-index session) nil
            (agent-ide-session-usage session) nil)
      (agent-ide--session-metadata-put session :context-usage nil)
      (agent-ide--session-metadata-put session :tool-inputs nil)
      (agent-ide-renderer-initialize-buffer session)
      (agent-ide--session-metadata-put session :replaying t)
      (agent-ide--session-metadata-put session :replay-last-kind nil)
      (agent-ide--session-metadata-put session :replay-last-id nil)
      (unwind-protect
          (dolist (notification notifications)
            (condition-case err
                (agent-ide-transcript--render-notification session notification)
              (error
               (message "Agent IDE: skipped malformed history entry: %s"
                        (error-message-string err)))))
        (agent-ide--session-metadata-put session :replaying nil)
        (agent-ide-renderer-finish-stream session)
        (agent-ide-renderer-reset-stream session)
        (agent-ide-renderer-finalize-tool-group session t)
        (agent-ide-renderer-create-prompt session t)
        (agent-ide-renderer-replace-current-input session draft))
      (agent-ide--session-metadata-put session :has-transcript t))))

(defun agent-ide-transcript--render-notification (session notification)
  "Render NOTIFICATION for SESSION without queueing history replay."
  (pcase (map-elt notification 'method)
    ("$/cancel_request"
     (when-let* ((id (agent-ide--get-in notification '(params requestId))))
       (agent-ide-protocol-cancel-interactions session id)))
    ("session/update"
     (let* ((update (agent-ide--get-in notification '(params update)))
            (kind (map-elt update 'sessionUpdate))
            (id (map-elt update 'messageId))
            (replaying (agent-ide--session-metadata-get session :replaying))
            (new-message
             (or (not (equal kind (agent-ide--session-metadata-get session :replay-last-kind)))
                 (and id (not (equal id (agent-ide--session-metadata-get session :replay-last-id)))))))
       (when (and replaying new-message)
         (agent-ide-renderer-finish-stream session)
         (agent-ide-renderer-reset-stream session))
       (agent-ide--session-metadata-put session :replay-last-kind kind)
       (agent-ide--session-metadata-put session :replay-last-id id)
       (pcase kind
         ("user_message_chunk"
          (let ((text (agent-ide-transcript--content-text (map-elt update 'content))))
            (agent-ide-renderer-append-stream-chunk session 'user text)
            (when replaying
              (if new-message
                  (push text (agent-ide-session-prompt-history session))
                (setcar (agent-ide-session-prompt-history session)
                        (concat (car (agent-ide-session-prompt-history session)) text))))))
         ("agent_message_chunk"
          (let ((text (agent-ide-transcript--content-text
                       (map-elt update 'content))))
            (agent-ide-renderer-append-stream-chunk session 'message text)
            (agent-ide--session-metadata-put session :has-transcript t)
            (unless replaying
              (run-hook-with-args 'agent-ide-message-chunk-functions
                                 session text))))
         ("agent_thought_chunk"
          (agent-ide-renderer-append-stream-chunk
           session
           'thought
           (agent-ide-transcript--content-text (map-elt update 'content))))
	 ("tool_call"
	  (agent-ide-transcript--render-tool session update))
         ("tool_call_update"
          (agent-ide-transcript--render-tool-update session update))
         ("plan"
          (let ((entries (map-elt update 'entries)))
            (agent-ide-renderer-update-tool
             session
             "plan"
             (agent-ide-transcript--plan-title entries)
             (agent-ide-transcript--format-plan entries)
             nil)))
         ("available_commands_update"
          (agent-ide--session-metadata-put
           session :available-commands (map-elt update 'availableCommands))
          (agent-ide-renderer-update-tool
           session
           "available-commands"
           "Available commands"
           (agent-ide-transcript--content-text
            (map-elt update 'availableCommands))
           nil
           nil
           nil
           t))
         ("config_option_update"
          (agent-ide-config-update session (map-elt update 'configOptions)))
         ("session_info_update"
          (dolist (field '((title . :title) (updatedAt . :updated-at)))
            (when (map-contains-key update (car field))
              (agent-ide--session-metadata-put session (cdr field) (map-elt update (car field)))))
          (agent-ide-renderer-update-header session)
          (agent-ide--notify-sessions-changed))
         ("current_mode_update"
          (setf (agent-ide-session-modes session) update)
          (agent-ide-renderer-update-header session))
         ("usage_update"
          (agent-ide--session-metadata-put session :context-usage update)
          (setf (agent-ide-session-usage session) update)
          (agent-ide-renderer-update-header session))
         (_
          (when acp-logging-enabled
            (agent-ide-renderer-update-tool
             session
             (format "notification-%s" (sxhash notification))
             (format "Unhandled update: %s" kind)
             (agent-ide--json-string notification)
             nil))))))
    (_
     (when acp-logging-enabled
       (agent-ide-renderer-update-tool
        session
        (format "notification-%s" (sxhash notification))
        (format "Unhandled notification: %s" (map-elt notification 'method))
        (agent-ide--json-string notification)
        nil)))))

(defun agent-ide-transcript--permission-options (request)
  "Return permission options from REQUEST as a list."
  (let ((options (agent-ide--get-in request '(params options))))
    (cond
     ((vectorp options) (append options nil))
     ((listp options) options)
     (t nil))))

(defun agent-ide-transcript--handle-permission (session request)
  "Handle session/request_permission REQUEST for SESSION."
  (let* ((tool-call (agent-ide--get-in request '(params toolCall)))
         (tool-id (or (map-elt tool-call 'toolCallId)
                      (format "permission-%s" (map-elt request 'id))))
         ;; A backend may reuse tool IDs after reconnecting.  Old buttons must
         ;; never resolve a new connection's request with the same tool ID.
         (key (format "permission-%s-%s"
                      (or (agent-ide--session-metadata-get session :connection-generation) 0)
                      tool-id))
         (request-id (map-elt request 'id))
         (title (agent-ide-transcript--tool-title tool-call))
         (body (agent-ide-transcript--tool-body tool-call))
         (options (agent-ide-transcript--permission-options request)))
    (agent-ide-renderer-insert-permission
     session
     key
     title
     body
     options
     (lambda (option-id)
       (agent-ide-protocol-respond-permission session request-id option-id)
       (agent-ide-renderer-update-tool
	session
	key
        "[Approval resolved]"
        (if option-id
            (format "Selected: %s" option-id)
          "Cancelled")
        nil)))
    (let ((record (agent-ide-renderer--tool-record session key)))
      (agent-ide-renderer--put-tool-record session key (plist-put record :request-id request-id)))
    (when (equal (agent-ide-session-status session) "interrupting")
      (agent-ide-renderer-respond-permission session key nil))))

(defun agent-ide-transcript-handle-request (session request)
  "Handle incoming ACP REQUEST for SESSION."
  (pcase (map-elt request 'method)
    ("elicitation/create"
     (agent-ide-elicitation-handle session request))
    ("session/request_permission"
     (agent-ide-transcript--handle-permission session request))
    ("fs/read_text_file"
     (agent-ide-protocol-handle-fs-read session request))
    ("fs/write_text_file"
     (agent-ide-protocol-handle-fs-write session request))
    (_
     (acp-send-response
      :client (agent-ide-session-client session)
      :response `((:request-id . ,(map-elt request 'id))
                  (:error . ,(acp-make-error
                              :code -32601
                              :message (format "Method not found: %s"
                                               (map-elt request 'method))))))
     (agent-ide-renderer-append-error
      session
      (format "Unhandled ACP request: %s" (map-elt request 'method))))))

(defun agent-ide-transcript-handle-error (session error)
  "Handle agent process ERROR for SESSION."
  (agent-ide-renderer-append-error
   session
   (or (map-elt error 'message)
       (format "%S" error))))

(provide 'agent-ide-transcript)

;;; agent-ide-transcript.el ends here
