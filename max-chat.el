;;; max-chat.el --- Conversation history and message actions -*- lexical-binding: t; -*-

;;; Code:

(require 'max-notifications)
(require 'max-media)
(require 'max-read)

(defvar max-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'max-refresh)
    map)
  "Keymap for a MAX conversation.")

(define-derived-mode max-chat-mode special-mode "MAX Chat"
  "Read a MAX conversation."
  (add-hook 'pre-command-hook #'max--before-move nil t)
  (add-hook 'post-command-hook #'max--after-move nil t)
  (add-hook 'window-scroll-functions #'max--schedule-visible nil t)
  (add-hook 'post-command-hook #'max--at-end nil t))

(defcustom max-group-messages t
  "Show the sender once per consecutive group within five minutes."
  :type 'boolean :group 'max-appearance :set #'max--set-appearance)

(defcustom max-color-senders t
  "Choose distinct sender colors, overriding the foreground of `max-sender'."
  :type 'boolean :group 'max-appearance :set #'max--set-appearance)

(defcustom max-show-sender-avatars t
  "Show avatars next to sender names in conversations."
  :type 'boolean :group 'max-appearance :set #'max--set-appearance)

(defcustom max-message-layout 'inline
  "Where to put the sender name relative to the message body."
  :type '(choice (const :tag "В одной строке с текстом" inline)
		 (const :tag "Над текстом" stacked))
  :group 'max-appearance :set #'max--set-appearance)

(defcustom max-message-time-format "%H:%M"
  "Message time format for `format-time-string', or nil to hide times."
  :type '(choice (const :tag "Скрыть время" nil) string)
  :group 'max-appearance :set #'max--set-appearance)

(defcustom max-message-date-format "%d.%m.%Y"
  "Day separator format for `format-time-string', or nil to hide dates."
  :type '(choice (const :tag "Скрыть дату" nil) string)
  :group 'max-appearance :set #'max--set-appearance)

(defcustom max-follow-tail t
  "Keep point at the bottom on arrival if it was already there."
  :type 'boolean :group 'max)

(defvar-local max--new-count 0)
(defvar-local max--older-loaded nil)
(defvar-local max--history-start nil)
(defvar-local max--chat-kind nil)
(defvar-local max--partner-id nil)

(defface max-chat-title '((t :inherit bold))
  "Conversation heading." :group 'max-appearance)
(defface max-message '((t nil))
  "Incoming message text." :group 'max-appearance)
(defface max-own-message '((t nil))
  "Outgoing message text." :group 'max-appearance)
(defface max-read '((t :inherit success :weight bold))
  "Confirmed read receipts." :group 'max-appearance)

(defun max--reader-ids (item)
  "Return other users known to have read outgoing ITEM in this chat."
  (when-let* (((max--mine-p item))
	      (table (gethash max--live-profile max--read-marks))
	      (marks (gethash max--chat-id table))
	      (self (or (gethash "sender_id" item) (gethash "account" item)))
	      (stamp (max--time (gethash "timestamp" item)))
	      ((time-less-p 0 stamp)))
    (cl-loop for (user . boundary) in marks
	     unless (or (equal user (format "%s" self))
			(equal user (gethash "account" item))
			(and max--partner-id (not (equal max--partner-id user)))
			(time-less-p boundary stamp))
	     collect user)))

(defun max--receipt (item &optional details)
  "Return the outgoing status of ITEM, as a label or full text with DETAILS."
  (when (max--mine-p item)
    (let* ((delivery (gethash "delivery" item))
	   (count (length (max--reader-ids item)))
	   (read (or (> count 0) (equal delivery "read")))
	   (group (and (> count 0) (not (equal max--chat-kind "dialog"))))
	   (delivered (equal delivery "delivered"))
	   (status (cond (group (format "Подтвердили прочтение: %d" count))
			 (read "Прочитано")
			 (delivered "Доставлено, прочтение не подтверждено")
			 (t "Отправлено, данных о прочтении нет"))))
      (if details status
	(propertize (cond (group (format "✓✓ %d" count))
			  (read "✓✓") (delivered "✓ доставлено") (t "✓"))
		    'max-receipt t 'face (if read 'max-read 'max-time)
		    'help-echo (concat status " · I — подробнее"))))))

(defun max--refresh-receipts ()
  "Update only the status spans, keeping point and the rest of the history intact."
  (let ((inhibit-read-only t) (pos (point-min)))
    (save-excursion
      (while (setq pos (text-property-any pos (point-max) 'max-receipt t))
	(let* ((end (next-single-property-change pos 'max-receipt nil (point-max)))
	       (id (get-text-property pos 'max-message-id))
	       (item (get-text-property pos 'max-item))
	       (label (max--receipt item)))
	  (unless (equal label (buffer-substring-no-properties pos end))
	    (goto-char pos)
	    (delete-region pos end)
	    (insert label)
	    (setq end (point))
	    (add-text-properties pos end
				 (list 'max-item item 'max-message-id id 'max-block-id id)))
	  (setq pos end))))))

(defun max--reader-name (user)
  "Look up USER in the loaded history without fetching anyone's profile."
  (let ((item (seq-find (lambda (m) (and (equal user (gethash "sender_id" m))
					 (gethash "sender_name" m))) max--messages)))
    (if item (format "%s [%s]" (max--one-line (max--sender item)) user)
      (if (equal user max--partner-id) (format "%s [%s]" max--chat-title user)
	(format "ID %s" user)))))

(defun max-message-info ()
  "Show message details, including known readers of an outgoing message."
  (interactive)
  (let* ((item (max--item-at-point))
	 (status (max--receipt item t))
	 (readers (max--reader-ids item)))
    (max--show-details
     "сообщение"
     (concat (format "%s · %s\nID %s\n" (max--sender item)
		     (max--format-time (gethash "timestamp" item) "%d.%m.%Y %H:%M:%S")
		     (max--id item))
	     (when status (concat "\n" status))
	     (when readers
	       (concat "\n\nПодтверждения от участников\n"
		       (mapconcat #'max--reader-name readers "\n")))))))

(defun max--sender-face (item)
  "Select a stable face for ITEM's author."
  (cond ((max--mine-p item) 'max-self)
	((not max-color-senders) 'max-sender)
	(t (let ((colors (if (eq (frame-parameter nil 'background-mode) 'dark)
			     ["#87cefa" "#dfa4fa" "#83d7bb" "#ffab91" "#edca85" "#91c5cd"]
			   ["#235994" "#70408e" "#24655b" "#923d39" "#775611" "#386279"])))
	     (list :inherit 'max-sender :foreground
		   (aref colors (mod (sxhash-equal (or (gethash "sender_id" item)
						       (max--sender item)))
				     (length colors))))))))

(defun max--same-group-p (previous item)
  "Whether ITEM continues a burst of messages from PREVIOUS's author."
  (and max-group-messages previous
       (equal (gethash "sender_id" item) (gethash "sender_id" previous))
       (equal (max--sender previous) (max--sender item))
       (eq (max--mine-p previous) (max--mine-p item))
       (when-let* ((a (max--time (gethash "timestamp" previous)))
		   (b (max--time (gethash "timestamp" item))))
	 (<= 0 (float-time (time-subtract b a)) 300))))

(defun max--quote (item)
  "Format a one-line attribution and preview for ITEM."
  (format "%s: %s" (max--one-line (max--sender item) 30) (max--snippet item 90)))

(defun max--reactions (reactions)
  "Summarize REACTIONS and emphasize the current user's choice."
  (when (hash-table-p reactions)
    (mapconcat (lambda (entry)
		 (let ((emoji (gethash "reaction" entry)))
		   (propertize (format "%s %s" emoji (gethash "count" entry))
			       'face (if (equal emoji (gethash "mine" reactions))
					 '(bold max-reaction) 'max-reaction))))
	       (gethash "counts" reactions) "  ")))

(defun max--insert-message (item previous unread)
  "Insert ITEM after PREVIOUS, with a divider when UNREAD starts here."
  (let* ((stamp (gethash "timestamp" item))
	 (day (max--format-time stamp "%F"))
	 (new-day (and (not (string-empty-p day))
		       (not (and previous
				 (equal day (max--format-time (gethash "timestamp" previous) "%F"))))))
	 (time (if max-message-time-format (max--format-time stamp max-message-time-format) ""))
	 (grouped (and (not new-day) (not unread) (max--same-group-p previous item)))
	 (stacked (and (not grouped) (eq max-message-layout 'stacked)))
	 (continuation (if (or stacked (string-empty-p time)) "\n"
			 (concat "\n" (make-string (1+ (string-width time)) ?\s))))
	 (forward (gethash "forwarded_from" item))
	 (reply (gethash "reply_to" item))
	 (name (max--sender item))
	 (block (point))
	 (reactions (max--reactions (gethash "reactions" item)))
	 start)
    (when (and new-day max-message-date-format)
      (insert (propertize (concat "── " (max--format-time stamp max-message-date-format)
				  " ──\n") 'face 'max-date)))
    (when unread
      (insert (propertize "── Новые ──\n" 'face 'max-unread 'max-unread-divider t)))
    (setq start (point))
    (unless (string-empty-p time) (insert (propertize time 'face 'max-time) " "))
    (if grouped
	(when (and max-show-sender-avatars (eq max-message-layout 'inline)) (insert "    "))
      (when max-show-sender-avatars
	(insert (max--avatar name (gethash "sender_id" item) max-sender-avatar-files) " "))
      (insert (propertize name 'face (max--sender-face item)) (if stacked "\n" ": ")))
    (when (or reply (gethash "reply_to_id" item))
      (insert (propertize (concat "↪ " (if reply (max--quote reply)
					 (format "#%s" (gethash "reply_to_id" item))))
			  'face 'max-quote) continuation))
    (when forward
      (insert (propertize (format "Переслано от %s" (max--sender forward))
			  'face 'max-quote) continuation))
    (let ((body (if (and forward (string-blank-p (or (gethash "text" item) ""))
			 (zerop (length (gethash "attachments" item))))
		    forward item)))
      (when (and forward (eq body item))
	(insert (propertize (max--snippet forward) 'face 'max-quote) continuation))
      (let ((begin (point)))
	(insert (max--message-body body))
	;; Keep button and link faces ahead of the message face.
	(add-face-text-property begin (point)
				(if (max--mine-p item) 'max-own-message 'max-message) t)))
    (when (gethash "edited_at" item) (insert (propertize "  (изменено)" 'face 'max-time)))
    (when (and reactions (not (string-empty-p reactions))) (insert "  " reactions))
    (when-let* ((receipt (max--receipt item))) (insert "  " receipt))
    (insert "\n")
    (let ((id (max--id item)))
      (put-text-property block (point) 'max-block-id id)
      (add-text-properties start (point) (list 'max-message-id id 'max-item item)))))

(defun max--message-start (id)
  "Find the start of message ID in this buffer."
  (when id
    (let ((pos (point-min)))
      (while (and (< pos (point-max))
		  (not (equal id (get-text-property pos 'max-message-id))))
	(setq pos (next-single-property-change pos 'max-message-id nil (point-max))))
      (when (< pos (point-max)) pos))))

(defun max--anchor (pos)
  "Return a stable message and offset for POS, with a position fallback."
  (let* ((id (get-text-property pos 'max-message-id))
	 (start (and id (previous-single-property-change (1+ pos) 'max-message-id))))
    (list id (- pos (or start pos)) pos (get-text-property pos 'max-unread-divider))))

(defun max--resolve-anchor (anchor)
  "Resolve ANCHOR after pagination or a history update."
  (or (and (nth 3 anchor) (max--divider-position))
      (when-let* ((start (max--message-start (car anchor))))
	(min (+ start (cadr anchor))
	     (1- (next-single-property-change start 'max-message-id nil (point-max)))))
      (min (point-max) (nth 2 anchor))))

(defun max--first-unread (items count)
  "Find the earliest of COUNT unread incoming messages in ITEMS."
  (when (> count 0)
    (let ((incoming (seq-remove #'max--mine-p items)))
      (car (last incoming count)))))

(defun max--update-mode-line ()
  "Update the pending message indicator."
  (setq mode-line-process (when (> max--new-count 0)
			    (format " [+%d ↓]" max--new-count)))
  (force-mode-line-update))

(defun max--at-end ()
  "Clear the local counter on returning to the bottom."
  (when (and (eobp) (> max--new-count 0))
    (setq max--new-count 0)
    (max--update-mode-line)))

(defun max-chat-end ()
  "Jump to the latest message and reset the local counter."
  (interactive)
  (goto-char (point-max))
  (max--at-end))

(defun max--block-start (item)
  "Find the start of ITEM including its day and unread separators."
  (let ((pos (max--message-start (max--id item))))
    (if pos (previous-single-property-change (1+ pos) 'max-block-id nil (point-min))
      (point-max))))

(defun max--replace-blocks (items changed unread)
  "Replace CHANGED and the adjacent block whose grouping may depend on it.
ITEMS contains the new history and UNREAD its first unread message."
  (let* ((idx (cl-position changed max--messages))
	 (old (nthcdr idx max--messages))
	 (new (nthcdr idx items))
	 (after (nth 2 old))
	 (previous (and (> idx 0) (nth (1- idx) items))))
    (goto-char (max--block-start changed))
    (delete-region (point) (max--block-start after))
    (while (and new (not (eq (car new) after)))
      (max--insert-message (car new) previous (eq unread (car new)))
      (setq previous (pop new)))))

(defun max--render-history (items &optional append-item changed)
  "Render ITEMS, updating just APPEND-ITEM or the area around CHANGED if given."
  (let* ((inhibit-read-only t)
	 (tail (and max-follow-tail (eobp)))
	 (anchor (max--anchor (point)))
	 (windows (mapcar (lambda (w)
			    (list w (max--anchor (window-point w))
				  (max--anchor (window-start w))
				  (and max-follow-tail (= (window-point w) (point-max)))))
			  (get-buffer-window-list nil nil t)))
	 (unread (max--first-unread items max--unread-count))
	 (previous (and append-item (car (last max--messages)))))
    (atomic-change-group
      (cond
       (append-item
	(goto-char (point-max))
	(max--insert-message append-item previous (eq unread append-item)))
       (changed (max--replace-blocks items changed unread))
       (t
	(erase-buffer)
	(insert (propertize (or max--chat-title "MAX") 'face 'max-chat-title) "\n\n")
	(dolist (item items)
	  (max--insert-message item previous (eq unread item))
	  (setq previous item)))))
    (setq max--messages items)
    (if tail (max-chat-end)
      (goto-char (max--resolve-anchor anchor)))
    (pcase-dolist (`(,window ,pos ,start ,follow) windows)
      (if follow (set-window-point window (point-max))
	(set-window-point window (max--resolve-anchor pos))
	(set-window-start window (max--resolve-anchor start) t)))
    (max--load-next-sticker)
    (max--schedule-visible)))

(defun max--merge (left right)
  "Merge chronological pages LEFT and RIGHT, preferring newer copies on overlap."
  (let ((seen (make-hash-table :test #'equal)) result)
    (dolist (item (reverse (append left right)))
      (unless (gethash (max--id item) seen)
	(puthash (max--id item) t seen)
	(push item result)))
    result))

(defun max--history-args (&optional before)
  "Build a history request, optionally for messages strictly BEFORE an ID."
  (append (list "messages" "list" "--limit" (number-to-string (max 1 max-chat-history-limit))
		"--" max--chat-id)
	  (when before (list (concat "id<" before)))))

(defun max--display-page (items)
  "Fill the unread range before positioning a newly opened conversation."
  (let ((first (max--id (car items))))
    (if (and max--opening (eq max-auto-mark-as-read 'on-cursor)
	     first (not (equal first max--history-start))
	     (< (seq-count (lambda (item) (not (max--mine-p item))) items)
		max--unread-count))
	(max--cli-list
	 (max--history-args first)
	 (lambda (older)
	   (let ((combined (max--merge older items)))
	     (if (equal first (max--id (car combined)))
		 (setq max--history-start first)
	       (setq max--older-loaded t))
	     (max--display-page combined))))
      (max--render-history items)
      (when max--opening
	(setq max--opening nil max--before-command nil)
	(unless (and (eq max-auto-mark-as-read 'on-cursor) (max--show-divider))
	  (max-chat-end))
	(when (and (eq max-auto-mark-as-read 'on-open) (max--active-chat-p))
	  (max--queue-read (car (last items))))
	(max--schedule-visible))
      (max--update-preview max--live-profile max--chat-id (car (last items))))))

(defun max--refresh-messages ()
  "Refresh recent history, retaining previously loaded older pages."
  (max--cli-list
   (max--history-args)
   (lambda (items)
     (let* ((first (car items))
	    (cut (and first (gethash "timestamp" first)))
	    (older (and max--older-loaded cut
			(seq-take-while
			 (lambda (item)
			   (and (not (equal (max--id first) (max--id item)))
				(not (string< cut (or (gethash "timestamp" item) "")))))
			 max--messages))))
       (max--display-page (max--merge older items))))))

(defun max-load-older ()
  "Prepend one older page, preserving point and the visible message."
  (interactive)
  (max--require-live-chat)
  (max--available)
  (let ((before (max--id (car max--messages))))
    (unless (and before (not (equal before max--history-start)))
      (user-error "Более ранних сообщений нет"))
    (max--cli-list
     (max--history-args before)
     (lambda (items)
       (let ((combined (max--merge items max--messages)))
	 (if (= (length combined) (length max--messages))
	     (progn (setq max--history-start before)
		    (message "MAX: начало истории"))
	   (setq max--older-loaded t)
	   (max--render-history combined)))))))

(defun max--chat-event (_id data)
  "Apply live DATA directly.  Return nil if a fresh history request is needed."
  (let* ((event (gethash "event" data))
	 (item (gethash "message" data))
	 (mid (or (max--id item) (gethash "message_id" data)))
	 (old (and mid (seq-find (lambda (m) (equal (max--id m) mid)) max--messages)))
	 (last (car (last max--messages))))
    (cond
     ((equal event "read") (max--refresh-receipts) t)
     ((equal event "chat") t)
     ((and max--context-id (equal event "message")) t)
     ((or max--opening (and max--pending-request (not max--messages))) nil)
     ((equal event "message")
      (cond (old t)
	    ((or (not mid) (not item)
		 (and last (string< (or (gethash "timestamp" item) "")
				    (or (gethash "timestamp" last) "")))) nil)
	    (t
	     (unless (max--mine-p item)
	       (cl-incf max--unread-count)
	       (unless (and max-follow-tail (eobp))
		 (cl-incf max--new-count)
		 (max--update-mode-line)))
	     (max--render-history (append max--messages (list item)) item)
	     (not max--pending-request))))
     ((not old) (member event '("edit" "reaction" "delete")))
     ((equal event "delete")
      (when (and (not (max--mine-p old))
		 (memq old (last (seq-remove #'max--mine-p max--messages) max--unread-count)))
	(cl-decf max--unread-count))
      (max--render-history (remq old max--messages) nil old)
      (when (and (eq last old) (not max--context-id))
	(max--update-preview max--live-profile max--chat-id (car (last max--messages))))
      (not max--pending-request))
     ((member event '("edit" "reaction"))
      (unless item
	(setq item (copy-hash-table old))
	(puthash "reactions" (gethash "reactions" data) item))
      (max--render-history (cl-substitute item old max--messages) nil old)
      (not max--pending-request)))))

(defun max-copy-message ()
  "Copy the text of the selected message without timestamps or decorations."
  (interactive)
  (let* ((item (max--item-at-point)) (text (gethash "text" item)))
    (kill-new (if (and text (not (string-empty-p text))) text
		(substring-no-properties (max--message-body (or (gethash "forwarded_from" item)
								item)))))
    (message "MAX: скопировано")))

(defun max--message-action (args label)
  "Run ARGS on a selected message, then refresh and report LABEL."
  (max--require-live-chat)
  (max--available)
  (max--cli-request args
		    (lambda (_)
		      (max--refresh-live-buffers max--live-profile (list max--chat-id))
		      (message "MAX: %s" label))))

(defun max-add-reaction (emoji)
  "Set EMOJI as your reaction to this message."
  (interactive (list (completing-read "Реакция: " '("👍" "❤️" "🔥" "😂" "👏" "😢" "👎"))))
  (when (string-blank-p emoji) (user-error "Выбери реакцию"))
  (max--message-action (list "reactions" "add" "--" max--chat-id
			     (max--message-id-at-point) emoji) "реакция добавлена"))

(defun max-remove-reaction ()
  "Remove your reaction from this message."
  (interactive)
  (max--message-action (list "reactions" "remove" "--" max--chat-id
			     (max--message-id-at-point)) "реакция снята"))

(defun max-delete-message (&optional everyone)
  "Delete the selected message after confirmation, for EVERYONE with prefix."
  (interactive "P")
  (max--require-live-chat)
  (max--available)
  (let ((id (max--message-id-at-point)))
    (when (yes-or-no-p (format "Удалить %s в «%s» сообщение «%s» [%s]? "
			       (if everyone "У ВСЕХ" "у себя") max--chat-title
			       (max--snippet (max--item-at-point) 50) id))
      (max--cli-request
       (append '("messages" "delete" "--allow-dangerous") (when everyone '("--for-everyone"))
	       (list "--" max--chat-id id))
       (lambda (_)
	 (let ((data (make-hash-table :test #'equal)))
	   (puthash "event" "delete" data)
	   (puthash "message_id" id data)
	   (max--chat-event max--chat-id data))
	 (max--refresh-live-buffers max--live-profile (list max--chat-id)))))))

(defun max-delete-for-everyone ()
  "Confirm deletion of the selected message for everyone."
  (interactive)
  (max-delete-message t))

(provide 'max-chat)
;;; max-chat.el ends here
