;;; agent-ide-queue.el --- Prompt queuing and steering -*- lexical-binding: t; -*-

;;; Commentary:

;; Allows queuing follow-up prompts while an agent turn is running,
;; automatically dispatching them in FIFO order when the turn completes,
;; or steering (interrupting the active turn and sending immediately).

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-ide-core)
(require 'agent-ide-renderer)
(require 'agent-ide-attachment)

(declare-function agent-ide-protocol-cancel "agent-ide-protocol" (session))
(declare-function agent-ide-deliver-prompt "agent-ide-session" (session prompt &optional attachments))
(declare-function agent-ide--deliver-prompt-preserving-draft "agent-ide-session" (session prompt &optional attachments))
(declare-function agent-ide-submit "agent-ide-session" (&optional steer))

(defvar agent-ide-pre-submit-functions)

(defcustom agent-ide-queue-auto-send t
  "When non-nil, send the next queued prompt when the current turn finishes.
Manually cancelling a turn with `agent-ide-interrupt' always pauses the
queue instead of auto-sending, unless steering was explicitly requested."
  :type 'boolean
  :group 'agent-ide)

(defcustom agent-ide-queue-preview-max-width 72
  "Maximum column width for a queued prompt preview line."
  :type 'integer
  :group 'agent-ide)

(defvar agent-ide-queue--next-id 0
  "Monotonic identifier for queued prompt items.")

(defvar agent-ide-queue--dispatching-item nil
  "Dynamically bound to the queued item currently being dispatched.")

;;; State inspection

(defun agent-ide-queue-list (session)
  "Return SESSION's queued prompts in FIFO order."
  (agent-ide--session-metadata-get session :prompt-queue))

(defun agent-ide-queue-count (session)
  "Return the number of queued prompts for SESSION."
  (length (agent-ide-queue-list session)))

(defun agent-ide-queue--process-live-p (session)
  "Return non-nil when SESSION's client process is live or absent (mocked)."
  (let ((process (map-elt (agent-ide-session-client session) :process)))
    (or (not process) (process-live-p process))))

(defun agent-ide-queue-ready-p (session)
  "Return non-nil when SESSION is live and ready to send a prompt now."
  (and (agent-ide--session-live-p session)
       (agent-ide-session-acp-session-id session)
       (member (agent-ide-session-status session) '(nil "idle"))
       (agent-ide-queue--process-live-p session)))

(defun agent-ide-queue-busy-p (session)
  "Return non-nil when SESSION has an active turn that can accept queued prompts."
  (and (agent-ide--session-live-p session)
       (agent-ide-session-acp-session-id session)
       (member (downcase (or (agent-ide-session-status session) ""))
               '("running" "working" "interrupting"))
       (agent-ide-queue--process-live-p session)))

;;; Queue mutation

(defun agent-ide-queue-enqueue (session prompt &optional attachments front steer)
  "Add PROMPT and ATTACHMENTS to SESSION's prompt queue.
When FRONT is non-nil, prepend instead of appending.
When STEER is non-nil, mark the item as a steering prompt.
Return the created queue item plist."
  (when (and (string-empty-p (string-trim (or prompt "")))
             (not attachments))
    (user-error "Prompt is empty"))
  (when attachments
    (agent-ide-attachment-check session))
  (let* ((item (list :id (cl-incf agent-ide-queue--next-id)
                     :prompt (or prompt "")
                     :attachments attachments
                     :steer (and steer t)))
         (queue (agent-ide-queue-list session))
         (updated (if front
                      (cons item queue)
                    (append queue (list item)))))
    (agent-ide--session-metadata-put session :prompt-queue updated)
    (when (or steer (agent-ide-queue-busy-p session))
      (agent-ide--session-metadata-put session :queue-paused nil))
    (agent-ide-queue-refresh session)
    (agent-ide--notify-sessions-changed)
    item))

(defun agent-ide-queue--remove-item (session item)
  "Remove ITEM from SESSION's prompt queue."
  (let* ((queue (agent-ide-queue-list session))
         (updated (delq item queue)))
    (agent-ide--session-metadata-put session :prompt-queue updated)
    (unless updated
      (agent-ide--session-metadata-put session :steer-pending nil)
      (agent-ide--session-metadata-put session :queue-paused nil))
    (agent-ide-queue-refresh session)
    (agent-ide--notify-sessions-changed)
    updated))

(defun agent-ide-queue--move-to-front (session item)
  "Move ITEM to the front of SESSION's queue and mark it as steering."
  (let* ((queue (agent-ide-queue-list session))
         (rest (delq item queue)))
    (plist-put item :steer t)
    (agent-ide--session-metadata-put session :prompt-queue (cons item rest))
    (agent-ide-queue-refresh session)
    item))

(defun agent-ide-queue-clear-overlay (session)
  "Delete SESSION's queue display overlay, if any."
  (when-let* ((overlay (agent-ide--session-metadata-get session :queue-overlay)))
    (when (overlayp overlay)
      (delete-overlay overlay))
    (agent-ide--session-metadata-put session :queue-overlay nil)))

;;; Display rendering

(defun agent-ide-queue--preview-text (item)
  "Return a compact single-line summary for queue ITEM."
  (let* ((raw (string-trim
               (replace-regexp-in-string
                "[[:space:]\n\r\t]+" " "
                (or (plist-get item :prompt) ""))))
         (attachments (plist-get item :attachments))
         (base (if (string-empty-p raw) "(image only)" raw))
         (max-w (max 16 (or agent-ide-queue-preview-max-width 72)))
         (short (if (> (string-width base) max-w)
                    (truncate-string-to-width base max-w nil nil "…")
                  base))
         (img-tag (when attachments
                    (format " (+%d %s)"
                            (length attachments)
                            (if (= (length attachments) 1) "image" "images")))))
    (concat short (or img-tag ""))))

(defun agent-ide-queue--action-button (label face help fn)
  "Return a clickable text control with LABEL, FACE, HELP, and callback FN."
  (let ((map (make-sparse-keymap))
        (handler (lambda (&optional _event)
                   (interactive)
                   (funcall fn))))
    (define-key map [mouse-1] handler)
    (define-key map [mouse-2] handler)
    (define-key map (kbd "RET") handler)
    (propertize label
                'face face
                'mouse-face 'highlight
                'keymap map
                'follow-link t
                'help-echo help)))

(defun agent-ide-queue--format-banner (session items)
  "Format the queue display banner for SESSION's queued ITEMS."
  (let* ((count (length items))
         (steer-pending (agent-ide--session-metadata-get session :steer-pending))
         (busy (agent-ide-queue-busy-p session))
         (ready (agent-ide-queue-ready-p session))
         (state-note (cond
                      (steer-pending " · steering...")
                      ((and ready (not busy)) " · paused")
                      (t "")))
         (header-title
          (propertize (format "Queued (%d)%s" count state-note)
                      'face (if steer-pending 'warning 'agent-ide-muted-face)))
         (primary-btn
          (cond
           (busy
            (agent-ide-queue--action-button
             "[steer]" 'agent-ide-card-action-face
             "Interrupt the current turn and send the next queued prompt now"
             (lambda () (agent-ide-queue--steer-item session (car items)))))
           (ready
            (agent-ide-queue--action-button
             "[send next]" 'agent-ide-card-action-face
             "Send the next queued prompt now"
             (lambda () (agent-ide-queue--send-next session))))))
         (clear-btn
          (agent-ide-queue--action-button
           "[clear]" 'agent-ide-muted-face
           "Clear all queued prompts"
           (lambda () (agent-ide-queue--clear session))))
         (bar (agent-ide-renderer--card-bar (if steer-pending 'running 'muted)))
         (header (concat bar header-title
                         (when primary-btn (concat "  " primary-btn))
                         "  " clear-btn))
         (index 0)
         (lines
          (mapcar
           (lambda (item)
             (setq index (1+ index))
             (let* ((prefix (if (plist-get item :steer) "  ⚡ " (format "  %d. " index)))
                    (preview (propertize (agent-ide-queue--preview-text item)
                                         'face 'agent-ide-card-meta-face))
                    (edit-btn (agent-ide-queue--action-button
                               "[edit]" 'agent-ide-card-action-face
                               "Pop this prompt back into the input box for editing"
                               (lambda () (agent-ide-queue--pop-item session item))))
                    (del-btn (agent-ide-queue--action-button
                              "[×]" 'agent-ide-card-meta-face
                              "Remove this prompt from the queue"
                              (lambda () (agent-ide-queue--remove-item session item)))))
               (concat bar
                       (propertize prefix 'face (if (plist-get item :steer) 'warning 'agent-ide-card-meta-face))
                       preview "  " edit-btn " " del-btn)))
           items))
         (banner (concat header "\n" (string-join lines "\n") "\n")))
    (add-face-text-property 0 (length banner) 'agent-ide-card-face 'append banner)
    (concat banner (propertize "\n" 'face 'agent-ide-spacer-face))))

(defun agent-ide-queue-refresh (session)
  "Refresh SESSION's queued prompt banner above the active input box."
  (when (and (agent-ide-session-p session)
             (buffer-live-p (agent-ide-session-buffer session)))
    (with-current-buffer (agent-ide-session-buffer session)
      (let ((items (agent-ide-queue-list session)))
        (if (or (null items)
                (not (agent-ide-renderer-input-active-p session)))
            (agent-ide-queue-clear-overlay session)
          (let* ((anchor (or (agent-ide--session-metadata-get
                              session :input-display-start-marker)
                             (agent-ide-session-input-prompt-start-marker session)))
                 (pos (and (markerp anchor) (marker-buffer anchor)
                           (marker-position anchor)))
                 (overlay (agent-ide--session-metadata-get session :queue-overlay)))
            (when pos
              (if (and (overlayp overlay)
                       (eq (overlay-buffer overlay) (current-buffer)))
                  (move-overlay overlay pos pos (current-buffer))
                (setq overlay (make-overlay pos pos (current-buffer) t nil))
                (overlay-put overlay 'agent-ide-queue t)
                (overlay-put overlay 'priority 20)
                (agent-ide--session-metadata-put session :queue-overlay overlay))
              (overlay-put overlay 'before-string
                           (agent-ide-queue--format-banner session items)))))))))

;;; Dispatch & lifecycle hooks

(defun agent-ide-queue--dispatch-next (session)
  "Pop and deliver the next queued prompt for SESSION if ready."
  (when (and (agent-ide-queue-ready-p session)
             (agent-ide-queue-list session))
    (let* ((queue (agent-ide-queue-list session))
           (item (car queue))
           (rest (cdr queue))
           (prompt (plist-get item :prompt))
           (attachments (plist-get item :attachments)))
      (agent-ide--session-metadata-put session :prompt-queue rest)
      (agent-ide--session-metadata-put session :queue-paused nil)
      (agent-ide-queue-refresh session)
      (agent-ide--notify-sessions-changed)
      (condition-case err
          (let ((agent-ide-queue--dispatching-item item))
            (unless (run-hook-with-args-until-success
                     'agent-ide-pre-submit-functions session prompt)
              (agent-ide--deliver-prompt-preserving-draft
               session prompt attachments)))
        (error
         ;; Put the item back at the front so nothing is lost on synchronous error.
         (agent-ide--session-metadata-put
          session :prompt-queue
          (cons item (agent-ide-queue-list session)))
         (agent-ide--session-metadata-put session :queue-paused t)
         (agent-ide-queue-refresh session)
         (agent-ide--notify-sessions-changed)
         (agent-ide-renderer-append-error
          session (format "Failed to send queued prompt: %s"
                          (error-message-string err))))))))

(defun agent-ide-queue-on-turn-end (session response)
  "Handle turn completion RESPONSE for SESSION, dispatching queued prompts."
  (when (agent-ide-session-p session)
    (let ((steer-pending (agent-ide--session-metadata-get session :steer-pending))
          (stop-reason (map-elt response 'stopReason)))
      (agent-ide--session-metadata-put session :steer-pending nil)
      (if (not (agent-ide-queue-list session))
          (agent-ide-queue-refresh session)
        (cond
         ((and steer-pending (agent-ide-queue-ready-p session))
          (agent-ide-queue--dispatch-next session))
         ((equal stop-reason "cancelled")
          (agent-ide--session-metadata-put session :queue-paused t)
          (agent-ide-queue-refresh session)
          (agent-ide-renderer-append-status
           session
           (format "Queue paused (%d pending; C-c C-q to manage or C-c M-RET to send)."
                   (agent-ide-queue-count session))))
         ((and agent-ide-queue-auto-send (agent-ide-queue-ready-p session))
          (agent-ide-queue--dispatch-next session))
         (t
          (agent-ide-queue-refresh session)))))))

(defun agent-ide-queue-on-turn-failure (session _error)
  "Handle turn failure for SESSION.
If steering was requested and the session is still ready (for example when
a backend reports cancellation as an RPC error), dispatch the steering
prompt; otherwise pause the remaining queue."
  (when (agent-ide-session-p session)
    (let ((steer-pending (agent-ide--session-metadata-get session :steer-pending)))
      (agent-ide--session-metadata-put session :steer-pending nil)
      (when (agent-ide-queue-list session)
        (if (and steer-pending (agent-ide-queue-ready-p session))
            (agent-ide-queue--dispatch-next session)
          (agent-ide--session-metadata-put session :queue-paused t)
          (agent-ide-queue-refresh session)
          (agent-ide-renderer-append-status
           session
           (format "Queue paused after error (%d pending; C-c C-q to manage)."
                   (agent-ide-queue-count session))))))))

(defun agent-ide-queue-on-disconnect (session)
  "Clear transient steer state when SESSION disconnects, preserving queued items."
  (when (agent-ide-session-p session)
    (agent-ide--session-metadata-put session :steer-pending nil)
    (when (agent-ide-queue-list session)
      (agent-ide--session-metadata-put session :queue-paused t))
    (agent-ide-queue-refresh session)))

;;; Internal interactive helpers

(defun agent-ide-queue--session ()
  "Return the current buffer's Agent IDE session or signal a user error."
  (or (agent-ide--session-for-buffer)
      (user-error "No Agent IDE session")))

(defun agent-ide-queue--choose-item (session prompt)
  "Choose a queued item in SESSION using PROMPT.
When only one item is queued, return it without prompting."
  (let ((items (agent-ide-queue-list session)))
    (unless items
      (user-error "No queued prompts"))
    (if (= (length items) 1)
        (car items)
      (let* ((choices
              (cl-loop for item in items
                       for index from 1
                       collect (cons (format "%d: %s" index (agent-ide-queue--preview-text item))
                                     item)))
             (table (lambda (string predicate action)
                      (if (eq action 'metadata)
                          '(metadata (display-sort-function . identity)
                                     (cycle-sort-function . identity))
                        (complete-with-action action choices string predicate))))
             (choice (completing-read prompt table nil t)))
        (or (cdr (assoc choice choices))
            (user-error "No queued prompt selected"))))))

(defun agent-ide-queue--pop-item (session item)
  "Pop ITEM from SESSION's queue back into the editable input box."
  (unless (agent-ide-renderer-input-active-p session)
    (user-error "No editable prompt"))
  (let* ((current (agent-ide-renderer-current-input session))
         (current-attachments (agent-ide-attachment-list session))
         (has-draft (or (not (string-empty-p (string-trim current)))
                        current-attachments)))
    (when (and has-draft
               (not (y-or-n-p "Replace current draft with queued prompt? ")))
      (user-error "Cancelled"))
    (agent-ide-queue--remove-item session item)
    (agent-ide--session-metadata-put session :attachments (plist-get item :attachments))
    (agent-ide-renderer-replace-current-input session (or (plist-get item :prompt) ""))
    (agent-ide-attachment-refresh session)
    (with-current-buffer (agent-ide-session-buffer session)
      (when-let* ((end (agent-ide-session-input-end-marker session))
                  ((marker-buffer end)))
        (goto-char (marker-position end))))
    (agent-ide-renderer-follow-input session)))

(defun agent-ide-queue--steer-item (session item)
  "Send ITEM immediately in SESSION, interrupting the active turn if busy."
  (agent-ide-queue--move-to-front session item)
  (cond
   ((agent-ide-queue-ready-p session)
    (agent-ide-queue--dispatch-next session))
   ((agent-ide-queue-busy-p session)
    (agent-ide--session-metadata-put session :steer-pending t)
    (agent-ide--session-metadata-put session :queue-paused nil)
    (agent-ide-queue-refresh session)
    (unless (equal (agent-ide-session-status session) "interrupting")
      (condition-case err
          (agent-ide-protocol-cancel session)
        (error
         (agent-ide--session-metadata-put session :steer-pending nil)
         (agent-ide-queue-refresh session)
         (signal (car err) (cdr err))))))
   (t
    (agent-ide--assert-ready session))))

(defun agent-ide-queue--send-next (session)
  "Send the head of SESSION's queue when idle."
  (unless (agent-ide-queue-list session)
    (user-error "No queued prompts"))
  (when (agent-ide-queue-busy-p session)
    (user-error "Session is busy; use `agent-ide-steer' to interrupt and send immediately"))
  (agent-ide--assert-ready session)
  (agent-ide-queue--dispatch-next session))

(defun agent-ide-queue--clear (session)
  "Clear all queued prompts in SESSION."
  (agent-ide--session-metadata-put session :prompt-queue nil)
  (agent-ide--session-metadata-put session :steer-pending nil)
  (agent-ide--session-metadata-put session :queue-paused nil)
  (agent-ide-queue-refresh session)
  (agent-ide--notify-sessions-changed)
  (message "Cleared prompt queue"))

;;; Interactive commands

;;;###autoload
(defun agent-ide-steer ()
  "Interrupt the active turn and immediately send the current prompt.
If the input box is empty, steer using the first queued prompt instead.
When the session is already idle, send immediately without cancelling."
  (interactive)
  (let* ((session (agent-ide-queue--session))
         (prompt (agent-ide-renderer-current-input session))
         (attachments (agent-ide-attachment-list session))
         (has-draft (or (not (string-empty-p (string-trim prompt)))
                        attachments)))
    (cond
     ((agent-ide-queue-ready-p session)
      (cond
       (has-draft (agent-ide-submit))
       ((agent-ide-queue-list session) (agent-ide-queue--send-next session))
       (t (user-error "Prompt is empty and queue is empty"))))
     ((agent-ide-queue-busy-p session)
      (let ((target
             (if has-draft
                 (progn
                   (when attachments
                     (agent-ide-attachment-check session))
                   (agent-ide--session-metadata-put session :attachments nil)
                   (agent-ide-renderer-replace-current-input session "")
                   (agent-ide-attachment-refresh session)
                   (agent-ide-queue-enqueue session prompt attachments t t))
               (or (car (agent-ide-queue-list session))
                   (user-error "Prompt is empty and queue is empty")))))
        (agent-ide-queue--steer-item session target)))
     (t
      (agent-ide--assert-ready session)))))

;;;###autoload
(defun agent-ide-queue-pop ()
  "Pop the most recently queued prompt back into the input box for editing."
  (interactive)
  (let* ((session (agent-ide-queue--session))
         (items (agent-ide-queue-list session)))
    (unless items
      (user-error "No queued prompts"))
    (agent-ide-queue--pop-item session (car (last items)))))

;;;###autoload
(defun agent-ide-queue-remove ()
  "Remove a queued prompt from the current session."
  (interactive)
  (let* ((session (agent-ide-queue--session))
         (item (agent-ide-queue--choose-item session "Remove queued prompt: ")))
    (agent-ide-queue--remove-item session item)))

;;;###autoload
(defun agent-ide-queue-clear ()
  "Clear all queued prompts for the current session."
  (interactive)
  (let ((session (agent-ide-queue--session)))
    (unless (agent-ide-queue-list session)
      (user-error "No queued prompts"))
    (agent-ide-queue--clear session)))

;;;###autoload
(defun agent-ide-queue-send-next ()
  "Send the next queued prompt when the current session is idle."
  (interactive)
  (agent-ide-queue--send-next (agent-ide-queue--session)))

;;;###autoload
(defun agent-ide-queue-manage ()
  "Interactively manage queued prompts in the current session."
  (interactive)
  (let* ((session (agent-ide-queue--session))
         (item (agent-ide-queue--choose-item session "Queued prompt: "))
         (action
          (car (read-multiple-choice
                (format "Queued (%s)" (agent-ide-queue--preview-text item))
                '((?e "edit" "Pop this prompt back into the input box")
                  (?s "steer/send" "Send immediately (interrupt active turn if busy)")
                  (?d "delete" "Remove this prompt from the queue")
                  (?c "clear all" "Clear every queued prompt"))))))
    (pcase action
      (?e (agent-ide-queue--pop-item session item))
      (?s (agent-ide-queue--steer-item session item))
      (?d (agent-ide-queue--remove-item session item))
      (?c (agent-ide-queue--clear session)))))

(provide 'agent-ide-queue)

;;; agent-ide-queue.el ends here
