;;; max-read.el --- Track reading progress in MAX conversations -*- lexical-binding: t; -*-

;;; Code:

(require 'max-cli)

(declare-function max--confirm-read "max-root" (profile chat id))

;; Reads must survive quitting a window and must not block chat history or
;; composition.  Each chat has at most one write in flight and one newer target.
(cl-defstruct max--read-job target timer busy)
(defvar max--read-jobs (make-hash-table :test #'equal))
(defvar-local max--before-command nil)
(defvar-local max--visible-timer nil)

(defun max--read-finished (key job id)
  "Release the write for ID and send a newer queued boundary if necessary."
  (setf (max--read-job-busy job) nil)
  (if (equal id (max--read-job-target job))
      (remhash key max--read-jobs)
    (max--send-read key job)))

(defun max--send-read (key job)
  "Write JOB's exact message boundary for profile and chat KEY."
  (let ((id (max--read-job-target job))
	(worker (generate-new-buffer " *max-mark-read*")))
    (setf (max--read-job-timer job) nil (max--read-job-busy job) t)
    (with-current-buffer worker
      (setq max--live-profile (car key))
      (condition-case err
	  (max--cli-request
	   (list "chats" "mark-read" "--until-id" id "--" (cdr key))
	   (lambda (response)
	     (let ((item (gethash "item" response)))
	       (unless (and (hash-table-p item)
			    (equal (gethash "chat_id" item) (cdr key))
			    (equal (gethash "until" item) id))
		 (error "WireCat не подтвердил отметку о прочтении"))
	       (max--confirm-read (car key) (cdr key) id)))
	   (lambda ()
	     (kill-buffer worker)
	     (max--read-finished key job id)))
	(error
	 (kill-buffer worker)
	 (remhash key max--read-jobs)
	 (message "MAX: %s" (error-message-string err)))))))

(defun max--read-target (item pending)
  "Find the newest unread incoming message through ITEM, after PENDING.
Walk in chat order so full-width WireCat IDs stay opaque strings."
  (let ((remaining max--unread-count) reached)
    (cl-loop for message in (reverse max--messages)
	     until (or (<= remaining 0) (equal (max--id message) pending))
	     when (eq message item) do (setq reached t)
	     unless (max--mine-p message)
	     do (cl-decf remaining)
	     (when reached (cl-return (max--id message))))))

(defun max--queue-read (item)
  "Advance through ITEM, merging rapid movements and ignoring backward jumps."
  (when (and item (> max--unread-count 0) max--live-profile max--chat-id
	     (not max--context-id) (not max--opening))
    (let* ((key (cons max--live-profile max--chat-id))
	   (job (gethash key max--read-jobs))
	   (id (max--read-target item (and job (max--read-job-target job)))))
      (when (and id (string-match-p (rx string-start (+ digit) string-end) id))
	(unless job
	  (setq job (puthash key (make-max--read-job) max--read-jobs)))
	(setf (max--read-job-target job) id)
	(unless (max--read-job-busy job)
	  (when (max--read-job-timer job) (cancel-timer (max--read-job-timer job)))
	  (setf (max--read-job-timer job) (run-at-time 0.35 nil #'max--send-read key job)))))))

(defun max--active-chat-p ()
  "Whether this is the selected, focused, fully loaded live conversation."
  (and max--live-profile max--chat-id (not max--context-id) (not max--opening)
       (eq (current-buffer) (window-buffer (selected-window)))
       (not (active-minibuffer-window))
       (frame-focus-state)))

(defun max--check-visible (buffer)
  "Mark through the newest message only if still visible in active BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq max--visible-timer nil)
      (when (and (eq max-auto-mark-as-read 'on-visible) (max--active-chat-p)
		 (> max--unread-count 0) (not (buffer-narrowed-p))
		 (pos-visible-in-window-p (max (point-min) (1- (point-max)))
					  (selected-window)))
	(max--queue-read (car (last max--messages)))))))

(defun max--schedule-visible (&rest _)
  "Recheck visibility after redisplay, without blocking the command loop."
  (when (and (eq max-auto-mark-as-read 'on-visible) (> max--unread-count 0)
	     (not max--visible-timer) (max--active-chat-p))
    (setq max--visible-timer
	  (run-at-time 0.15 nil #'max--check-visible (current-buffer)))))

(defun max--before-move ()
  "Remember point before an explicit user command."
  (setq max--before-command (and (max--active-chat-p) (cons this-command (point)))))

(defun max--after-move ()
  "Ignore point changes caused by redisplay, watch events or opening a buffer."
  (let ((before max--before-command))
    (setq max--before-command nil)
    (when (and (eq max-auto-mark-as-read 'on-cursor)
	       (or (and before (eq (car before) this-command) (/= (cdr before) (point)))
		   (memq this-command '(max-latest-messages max-chat-end end-of-buffer mouse-set-point)))
	       (max--active-chat-p))
      (max--queue-read (get-text-property (max--message-position) 'max-item))))
  (max--schedule-visible))

(defun max--divider-position ()
  "Return the position of the unread separator, if any."
  (text-property-any (point-min) (point-max) 'max-unread-divider t))

(defun max--show-divider ()
  "Position the cursor and the top of the selected chat window on the divider."
  (when-let* ((pos (max--divider-position)))
    (goto-char pos)
    (when (eq (current-buffer) (window-buffer (selected-window)))
      (set-window-point (selected-window) pos)
      (set-window-start (selected-window) pos))
    t))

(provide 'max-read)
;;; max-read.el ends here
