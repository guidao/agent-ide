;;; agent-ide-project.el --- Recent project tracking and switching -*- lexical-binding: t; -*-

;;; Commentary:

;; Automatically records project directories whenever Agent IDE opens
;; or reuses a session, persists them across Emacs restarts, and
;; provides `agent-ide-switch-project' to jump directly to another
;; project and open Agent IDE there.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'agent-ide-core)

(declare-function agent-ide--open-directory "agent-ide-session"
                  (directory &optional new-session interactive-p))
(declare-function agent-ide--sessions-in-directory "agent-ide-session" (directory))
(declare-function agent-ide-renderer-active-tools "agent-ide-renderer" (session))

;;;###autoload
(defcustom agent-ide-projects-file
  (locate-user-emacs-file "agent-ide-projects.eld")
  "File used to persist directories previously opened with Agent IDE.
Set to nil to keep recorded project paths only for the current Emacs
session."
  :type '(choice (file :tag "File path")
                 (const :tag "Do not persist" nil))
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-projects-max-entries 50
  "Maximum number of project directories kept by Agent IDE.
Set to nil for no limit."
  :type '(choice (integer :tag "Maximum entries")
                 (const :tag "Unlimited" nil))
  :group 'agent-ide)

(defconst agent-ide-project--browse-candidate "[Browse another directory...]"
  "Special completion candidate that opens `read-directory-name'.")

(defvar agent-ide-project--list nil
  "List of recorded project directories, ordered most recently used first.")

(defvar agent-ide-project--loaded-file :unloaded
  "Value of `agent-ide-projects-file' last loaded into memory.")

(defun agent-ide-project--normalize (directory)
  "Normalize DIRECTORY into an abbreviated directory name with trailing slash."
  (when (and (stringp directory) (not (string-empty-p directory)))
    (file-name-as-directory
     (abbreviate-file-name
      (expand-file-name directory)))))

(defun agent-ide-project--canonical-key (directory)
  "Return a canonical comparison key for DIRECTORY."
  (let ((expanded (expand-file-name directory)))
    (file-name-as-directory
     (if (file-exists-p expanded)
         (file-truename expanded)
       expanded))))

(defun agent-ide-project--same-p (dir-a dir-b)
  "Return non-nil when DIR-A and DIR-B refer to the same directory."
  (string= (agent-ide-project--canonical-key dir-a)
           (agent-ide-project--canonical-key dir-b)))

(defun agent-ide-project--persist-p ()
  "Return non-nil when project history should be persisted to disk."
  (and (stringp agent-ide-projects-file)
       (not (string-empty-p agent-ide-projects-file))
       ;; Avoid polluting the user's real Emacs directory from unrelated batch tests.
       (not (and noninteractive
                 (equal (expand-file-name agent-ide-projects-file)
                        (expand-file-name
                         (locate-user-emacs-file "agent-ide-projects.eld")))))))

(defun agent-ide-project--trim (dirs)
  "Deduplicate DIRS preserving order and apply `agent-ide-projects-max-entries'."
  (let ((seen (make-hash-table :test 'equal))
        (result nil)
        (limit (and (integerp agent-ide-projects-max-entries)
                    (> agent-ide-projects-max-entries 0)
                    agent-ide-projects-max-entries)))
    (dolist (dir dirs)
      (when-let* ((norm (agent-ide-project--normalize dir)))
        (let ((key (agent-ide-project--canonical-key norm)))
          (unless (gethash key seen)
            (puthash key t seen)
            (push norm result)))))
    (setq result (nreverse result))
    (if (and limit (> (length result) limit))
        (cl-subseq result 0 limit)
      result)))

(defun agent-ide-project--read-file (file)
  "Read recorded project list from FILE, returning nil on any read error."
  (when (and (stringp file) (file-readable-p file))
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (let ((data (read (current-buffer))))
            (when (listp data)
              (cl-remove-if-not #'stringp data))))
      (error nil))))

(defun agent-ide-project--ensure-loaded ()
  "Load `agent-ide-project--list' from `agent-ide-projects-file' if needed."
  (unless (equal agent-ide-project--loaded-file agent-ide-projects-file)
    (let ((switching (not (eq agent-ide-project--loaded-file :unloaded))))
      (setq agent-ide-project--loaded-file agent-ide-projects-file)
      (cond
       ((agent-ide-project--persist-p)
        (let ((from-disk (agent-ide-project--read-file agent-ide-projects-file)))
          (setq agent-ide-project--list
                (agent-ide-project--trim
                 (if switching from-disk (append agent-ide-project--list from-disk))))))
       (switching
        (setq agent-ide-project--list nil))))))

(defun agent-ide-project--save ()
  "Persist `agent-ide-project--list' to `agent-ide-projects-file'."
  (when (agent-ide-project--persist-p)
    (condition-case nil
        (let* ((file (expand-file-name agent-ide-projects-file))
               (dir (file-name-directory file))
               (coding-system-for-write 'utf-8-unix))
          (when (and dir (not (file-directory-p dir)))
            (make-directory dir t))
          (with-temp-file file
            (insert ";;; -*- lisp-data -*-\n")
            (insert "(")
            (when agent-ide-project--list
              (insert "\n")
              (dolist (entry agent-ide-project--list)
                (insert " ")
                (prin1 entry (current-buffer))
                (insert "\n")))
            (insert ")\n")))
      (file-error nil))))

(defun agent-ide-project-record (directory)
  "Record DIRECTORY as the most recently used Agent IDE project.
Non-existent directories are ignored.  Returns the normalized directory
path when recorded, or nil otherwise."
  (when-let* ((norm (agent-ide-project--normalize directory))
              ((file-directory-p (expand-file-name norm))))
    (agent-ide-project--ensure-loaded)
    (let ((key (agent-ide-project--canonical-key norm)))
      (setq agent-ide-project--list
            (agent-ide-project--trim
             (cons norm
                   (cl-remove-if
                    (lambda (item)
                      (string= key (agent-ide-project--canonical-key item)))
                    agent-ide-project--list))))
      (agent-ide-project--save)
      norm)))

(defun agent-ide-project-list (&optional existing-only)
  "Return recorded Agent IDE project directories, most recently used first.
Includes directories of any currently live sessions not yet in the list.
When EXISTING-ONLY is non-nil, omit directories that do not exist on disk."
  (agent-ide-project--ensure-loaded)
  (agent-ide--cleanup-dead-sessions)
  (let* ((live-dirs (delq nil
                          (mapcar (lambda (session)
                                    (agent-ide-session-directory session))
                                  agent-ide--sessions)))
         (combined (agent-ide-project--trim
                    (append agent-ide-project--list live-dirs))))
    (if existing-only
        (cl-remove-if-not (lambda (dir)
                            (file-directory-p (expand-file-name dir)))
                          combined)
      combined)))

(defun agent-ide-project-remove (directory)
  "Remove DIRECTORY from the recorded Agent IDE project list."
  (agent-ide-project--ensure-loaded)
  (when-let* ((norm (agent-ide-project--normalize directory)))
    (let ((key (agent-ide-project--canonical-key norm)))
      (setq agent-ide-project--list
            (cl-remove-if
             (lambda (item)
               (or (string= item norm)
                   (string= key (agent-ide-project--canonical-key item))))
             agent-ide-project--list))
      (agent-ide-project--save))))

(defun agent-ide-project--session-awaiting-p (session)
  "Return non-nil when SESSION is awaiting approval or a structured answer."
  (or (when-let* ((forms (agent-ide--session-metadata-get session :elicitations)))
        (> (hash-table-count forms) 0))
      (when (fboundp 'agent-ide-renderer-active-tools)
        (let ((found nil))
          (maphash
           (lambda (_key record)
             (when (and (plist-get record :permission)
                        (plist-get record :pending))
               (setq found t)))
           (agent-ide-renderer-active-tools session))
          found))))

(defun agent-ide-project--session-annotation (directory)
  "Return a propertized live-session badge for DIRECTORY, or nil."
  (when (fboundp 'agent-ide--sessions-in-directory)
    (when-let* ((sessions (agent-ide--sessions-in-directory directory)))
      (let* ((count (length sessions))
             (prefix (if (= count 1) "open" (format "%d open" count)))
             (state
              (cond
               ((cl-some #'agent-ide-project--session-awaiting-p sessions)
                (cons "awaiting approval" 'warning))
               ((cl-some (lambda (s)
                           (member (downcase (or (agent-ide-session-status s) ""))
                                   '("running" "working")))
                         sessions)
                (cons "running" 'success))
               ((cl-some (lambda (s)
                           (member (downcase (or (agent-ide-session-status s) ""))
                                   '("failed" "disconnected")))
                         sessions)
                (cons "disconnected" 'error))
               (t
                (cons "idle" 'shadow)))))
        (propertize (format "[%s · %s]" prefix (car state))
                    'face (cdr state))))))

(defun agent-ide-project--ordered-candidates ()
  "Return completion candidates ordered MRU, placing the current project last."
  (let* ((projects (agent-ide-project-list t))
         (current (ignore-errors
                    (agent-ide-project--normalize (agent-ide--working-directory))))
         (current-key (and current (agent-ide-project--canonical-key current)))
         (others nil)
         (matched-current nil))
    (dolist (dir projects)
      (if (and current-key
               (string= current-key (agent-ide-project--canonical-key dir)))
          (push dir matched-current)
        (push dir others)))
    (append (nreverse others) (nreverse matched-current))))

(defun agent-ide-project--read-directory (&optional prompt)
  "Prompt for a recorded project directory using `completing-read'.
Falls back to `read-directory-name' when no projects are recorded yet
or when the user selects `agent-ide-project--browse-candidate'."
  (let ((projects (agent-ide-project--ordered-candidates)))
    (if (null projects)
        (read-directory-name (or prompt "Open Agent IDE in directory: ")
                             default-directory nil t)
      (let* ((current (ignore-errors
                        (agent-ide-project--normalize (agent-ide--working-directory))))
             (current-key (and current (agent-ide-project--canonical-key current)))
             (candidates (append projects (list agent-ide-project--browse-candidate)))
             (max-width (apply #'max 0 (mapcar #'string-width candidates)))
             (annotations (make-hash-table :test 'equal))
             (default (car projects)))
        (dolist (dir projects)
          (let* ((badge (agent-ide-project--session-annotation dir))
                 (cur-tag (when (and current-key
                                     (string= current-key
                                              (agent-ide-project--canonical-key dir)))
                            (propertize "(current)" 'face 'shadow)))
                 (parts (delq nil (list badge cur-tag))))
            (when parts
              (puthash dir (string-join parts " ") annotations))))
        (puthash agent-ide-project--browse-candidate
                 (propertize "Pick a directory on disk" 'face 'shadow)
                 annotations)
        (let* ((metadata
                `((category . agent-ide-project)
                  (display-sort-function . identity)
                  (cycle-sort-function . identity)
                  (annotation-function
                   . ,(lambda (candidate)
                        (when-let* ((info (gethash candidate annotations)))
                          (concat (make-string (+ 2 (max 0 (- max-width (string-width candidate)))) ?\s)
                                  info))))))
               (table (lambda (string predicate action)
                        (if (eq action 'metadata)
                            (cons 'metadata metadata)
                          (complete-with-action action candidates string predicate))))
               (choice (completing-read
                        (format-prompt (or prompt "Switch Agent IDE project") default)
                        table nil t nil nil default)))
          (if (string= choice agent-ide-project--browse-candidate)
              (read-directory-name "Open Agent IDE in directory: "
                                   default-directory nil t)
            choice))))))

;;;###autoload
(defun agent-ide-switch-project (directory &optional new-session)
  "Switch to project DIRECTORY and open an Agent IDE session there.
Interactively, choose from directories previously opened with Agent IDE,
ordered by most recently used (with the current project placed last so
the default switches to another project).  If a session is already open
for DIRECTORY, reuse it; with prefix argument NEW-SESSION, start a fresh
session."
  (interactive
   (list (agent-ide-project--read-directory)
         current-prefix-arg))
  (let ((expanded (file-name-as-directory (expand-file-name directory))))
    (unless (file-directory-p expanded)
      (user-error "Project directory no longer exists: %s" directory))
    (require 'agent-ide-session)
    (agent-ide--open-directory expanded new-session (called-interactively-p 'any))))

;;;###autoload
(defun agent-ide-forget-project (directory)
  "Remove DIRECTORY from the list of recorded Agent IDE projects."
  (interactive
   (let ((projects (agent-ide-project-list)))
     (unless projects
       (user-error "No recorded Agent IDE projects"))
     (let* ((table (lambda (string predicate action)
                     (if (eq action 'metadata)
                         '(metadata (category . agent-ide-project)
                                    (display-sort-function . identity)
                                    (cycle-sort-function . identity))
                       (complete-with-action action projects string predicate)))))
       (list (completing-read "Forget Agent IDE project: " table nil t)))))
  (agent-ide-project-remove directory)
  (message "Removed project: %s" directory))

;;;###autoload
(defun agent-ide-prune-projects ()
  "Remove recorded Agent IDE projects whose directories no longer exist."
  (interactive)
  (agent-ide-project--ensure-loaded)
  (let* ((before (length agent-ide-project--list))
         (kept (cl-remove-if-not
                (lambda (dir)
                  (file-directory-p (expand-file-name dir)))
                agent-ide-project--list))
         (removed (- before (length kept))))
    (setq agent-ide-project--list kept)
    (agent-ide-project--save)
    (message "Pruned %d missing Agent IDE project%s"
             removed (if (= removed 1) "" "s"))
    removed))

(provide 'agent-ide-project)

;;; agent-ide-project.el ends here
