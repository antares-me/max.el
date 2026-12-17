;;; max-core.el --- Common MAX settings and helpers -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'parse-time)

(defgroup max nil
  "Browse MAX conversations."
  :group 'applications)

(defcustom max-cli-program "max"
  "Path to the WireCat MAX CLI executable."
  :type 'string)

(defcustom max-cli-profile "personal"
  "WireCat profile used to open personal MAX conversations."
  :type 'string)

(defcustom max-chat-history-limit 200
  "Number of recent messages to load in each chat buffer."
  :type 'natnum)

(defcustom max-auto-mark-as-read 'on-cursor
  "When to send read receipts to MAX, visible to other participants.
With `on-cursor', open at the first unread message and mark through
the message selected by the user.  With `on-open', mark the loaded
history on opening.  With `on-visible', wait for the newest message
to be visible in the selected chat.  Nil means manual marking only."
  :type '(choice (const :tag "По курсору, открывать с первого нового" on-cursor)
		 (const :tag "При открытии чата" on-open)
		 (const :tag "Когда виден конец чата" on-visible)
		 (const :tag "Только вручную" nil)))

(defcustom max-notify-new-messages t
  "Whether incoming messages produce a desktop or Emacs notification."
  :type 'boolean)

(defgroup max-appearance nil
  "Appearance of MAX conversations and the chat list."
  :group 'max)

(declare-function max-refresh-appearance "max-root" (&optional mode))

(defun max--set-appearance (symbol value)
  "Apply VALUE for SYMBOL to existing MAX views after customization."
  (set-default symbol value)
  (when (fboundp 'max-refresh-appearance)
    (max-refresh-appearance
     (pcase symbol
       ('max-avatar-size nil)
       ((or 'max-chat-avatar-files 'max-chat-list-columns 'max-chat-list-hidden-columns
	    'max-chat-list-time-format 'max-chat-list-date-format) 'max-chat-list-mode)
       (_ 'max-chat-mode)))))

(defcustom max-self-display-name "Вы"
  "Name shown next to your own messages in MAX chat buffers."
  :group 'max-appearance :set #'max--set-appearance
  :type 'string)

(defcustom max-sender-avatar-files nil
  "Local avatar image files keyed by MAX sender ID as a string."
  :group 'max-appearance :set #'max--set-appearance
  :type '(alist :key-type string :value-type file))

(defcustom max-chat-avatar-files nil
  "Local avatar image files keyed by MAX chat ID as a string."
  :group 'max-appearance :set #'max--set-appearance
  :type '(alist :key-type string :value-type file))

(defcustom max-avatar-size 24
  "Maximum width and height in pixels of local avatar images."
  :type 'natnum :group 'max-appearance :set #'max--set-appearance)

(defvar-local max--live-profile nil)
(defvar-local max--result-profile nil
  "Profile owning this search result, contact list or detail view.")
(defvar-local max--chat-id nil)
(defvar-local max--chat-title nil)
(defvar-local max--opening nil)
(defvar-local max--context-id nil)
(defvar-local max--refresh-queued nil)
(defvar-local max--refresh-function nil)
(defvar-local max--pending-request nil)
(defvar-local max--sticker-images nil
  "Cached sticker images or load errors in the current chat.")

(defun max-refresh ()
  "Refresh conversations or messages in the current MAX buffer."
  (interactive)
  (when (and (called-interactively-p 'interactive) (derived-mode-p 'max-chat-mode))
    (setq max--sticker-images
	  (seq-filter (lambda (entry) (consp (cdr entry))) max--sticker-images)))
  (if max--refresh-function
      (funcall max--refresh-function)
    (revert-buffer)))

(defun max--live-buffers (profile)
  "Return the live Emacs buffers for PROFILE."
  (seq-filter (lambda (buffer)
		(and (buffer-local-value 'max--refresh-function buffer)
		     (equal profile (buffer-local-value 'max--live-profile buffer))))
	      (buffer-list)))

(defun max--avatar (name id files)
  "Return an avatar for NAME using the local image for ID from FILES if present."
  (let* ((id (and id (format "%s" id)))
	 (file (and (display-images-p) (cdr (assoc id files))))
	 (image (when (and file (not (file-remote-p file)) (file-regular-p file))
		  (ignore-errors
		    (create-image (expand-file-name file) nil nil
				  :max-width (max 1 max-avatar-size)
				  :max-height (max 1 max-avatar-size) :ascent 'center))))
	 (words (split-string name "[^[:alnum:]]+" t))
	 (initials (if words
		       (upcase (mapconcat (lambda (word) (substring word 0 1))
					  (seq-take words 2) ""))
		     "?"))
	 (colors ["#355c91" "#715298" "#2f6d5f" "#874b45" "#65552d" "#456878"])
	 (color (aref colors (mod (sxhash-equal (or id name)) (length colors))))
	 (badge (propertize (format " %s " initials)
			    'face (list :foreground "#ffffff" :background color)
			    'help-echo (if id (format "%s [%s]" name id) name))))
    (when image
      (put-text-property 0 (length badge) 'display image badge))
    badge))

(defface max-sender '((t :inherit font-lock-function-name-face :weight bold))
  "Message author." :group 'max-appearance)
(defface max-self '((t :inherit success :weight bold))
  "Your name in the chat." :group 'max-appearance)
(defface max-time '((t :inherit shadow))
  "Message timestamps and annotations." :group 'max-appearance)
(defface max-date '((t :inherit font-lock-keyword-face :weight bold))
  "Day separators." :group 'max-appearance)
(defface max-quote '((t :inherit font-lock-doc-face))
  "Quoted message snippets." :group 'max-appearance)
(defface max-unread '((t :inherit warning :weight bold))
  "Unread conversations and separators." :group 'max-appearance)
(defface max-reaction '((t :inherit font-lock-constant-face))
  "Reactions under messages." :group 'max-appearance)

(defvar-local max--chat-entries nil)
(defvar-local max--event-function nil)
(defvar-local max--preview-function nil)
(defvar-local max--messages nil)
(defvar-local max--unread-count 0)

(defun max--one-line (text &optional width)
  "Return a compact plain-text version of TEXT up to WIDTH columns."
  (truncate-string-to-width
   (string-trim (replace-regexp-in-string "[[:cntrl:][:space:]]+" " "
					  (substring-no-properties (or text ""))))
   (or width 100) nil nil "…"))

(defun max--time (stamp)
  "Parse WireCat ISO time STAMP, preserving milliseconds for read receipts."
  (when (stringp stamp)
    (ignore-errors
      ;; Some Emacs versions discard fractional seconds in `date-to-time'.
      (if (string-match (rx "." (group (= 3 digit)) "Z" string-end) stamp)
	  (let ((ms (string-to-number (match-string 1 stamp)))
		(seconds (concat (substring stamp 0 (match-beginning 0)) "Z")))
	    (time-add (date-to-time seconds) (cons ms 1000)))
	(date-to-time stamp)))))

(defun max--format-time (stamp format)
  "Display STAMP in local time using FORMAT."
  (if-let* ((time (max--time stamp))) (format-time-string format time) ""))

(defun max--mine-p (item)
  "Whether ITEM was sent by this account."
  (eq t (gethash "sender_is_me" item (gethash "outgoing" item))))

(defun max--sender (item)
  "Display name of the sender of ITEM."
  (if (max--mine-p item) max-self-display-name
    (or (gethash "sender_name" item) (gethash "sender_id" item) "—")))

(defun max--id (item)
  "Return the exact string ID of ITEM, without numeric conversion."
  (when-let* ((id (and item (gethash "id" item)))) (format "%s" id)))

(defun max--message-position ()
  "Resolve point after the final newline to the previous message."
  (if (and (eobp) (not (bobp))) (1- (point)) (point)))

(defun max--message-id-at-point ()
  "Get the current message ID, including at the end of the buffer."
  (or (get-text-property (max--message-position) 'max-message-id)
      (user-error "Поставь курсор на сообщение")))

(defun max--item-at-point ()
  "Return the current message."
  (or (get-text-property (max--message-position) 'max-item)
      (user-error "Поставь курсор на сообщение")))

(defun max--root-buffer (profile)
  "Return the conversation list for PROFILE, if open."
  (get-buffer (format "*MAX %s*" profile)))

(defun max--update-preview (profile id item)
  "Offer ITEM from chat ID to the list for PROFILE."
  (when-let* ((root (max--root-buffer profile)))
    (with-current-buffer root
      (when max--preview-function (funcall max--preview-function id item)))))

(defun max--available ()
  "Reject conflicting foreground actions instead of silently dropping them."
  (when max--pending-request (user-error "Дождись завершения текущего запроса MAX")))

(defun max--require-live-chat ()
  "Ensure the current buffer is a connected MAX conversation."
  (unless (and (derived-mode-p 'max-chat-mode) max--live-profile max--chat-id)
    (user-error "Открой реальный чат MAX")))

(provide 'max-core)
;;; max-core.el ends here
