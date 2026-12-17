;;; max-root.el --- Conversations, contacts and search -*- lexical-binding: t; -*-

;;; Code:

(require 'max-chat)
(require 'max-compose)
(require 'tabulated-list)

(declare-function sqlite-open "sqlite.c" (&optional file readonly))
(declare-function sqlite-select "sqlite.c" (db query &optional values return-type))
(declare-function sqlite-close "sqlite.c" (db))

(defconst max--demo-chats
  '(("project" "Проект MAX" 1
     ("Аня" . "Начнём со списка диалогов.")
     ("Саша" . "И добавим отдельный буфер для каждого чата."))
    ("anna" "Аня" 0
     ("Аня" . "До встречи!"))
    ("reminder" "Напоминания" 0
     ("Напоминания" . "Пора проверить новые сообщения."))
    ("notes" "Заметки" 0
     ("Вы" . "Проверить навигацию между чатами.")))
  "Local sample conversations.")

(defvar max-chat-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "g") #'max-refresh)
    (define-key map (kbd "q") #'max-quit)
    (define-key map (kbd "RET") #'max-open-chat)
    map)
  "Keymap for the MAX chat list.")

(defconst max--column-names
  '((avatar . "") (title . "Чат") (unread . "Новые") (type . "Тип")
    (time . "Время") (notifications . "Уведомления") (preview . "Последнее сообщение")))

(defconst max--column-choices
  (cl-loop for (key . name) in max--column-names
	   collect (list 'const :tag (if (eq key 'avatar) "Аватар" name) key))
  "Column choices shared by the layout and visibility widgets.")

(defcustom max-chat-list-columns
  '((avatar . 5) (title . 24) (unread . 6) (type . 10) (time . 10)
    (notifications . 13) (preview . 100))
  "Columns in display order, each paired with its width in characters.
The last column uses the remaining space, with previews limited to
the specified width.  Use `max-chat-list-hidden-columns' to hide
columns without changing this layout."
  :type `(repeat (cons (choice ,@max--column-choices) (natnum :tag "Ширина")))
  :group 'max-appearance :set #'max--set-appearance)

(defcustom max-chat-list-hidden-columns nil
  "Отметь колонки, которые нужно скрыть в списке чатов.
Сними отметку, чтобы вернуть колонку на прежнее место с прежней шириной.
Если скрыты все колонки, останется название чата."
  :type `(set ,@max--column-choices)
  :group 'max-appearance :set #'max--set-appearance)

(defcustom max-chat-list-time-format "%H:%M"
  "Format for today's activity in the chat list, as in `format-time-string'."
  :type 'string :group 'max-appearance :set #'max--set-appearance)

(defcustom max-chat-list-date-format "%d.%m.%Y"
  "Format for other days in the chat list, as in `format-time-string'."
  :type 'string :group 'max-appearance :set #'max--set-appearance)

(defface max-list-title '((t nil))
  "Chat names in the list." :group 'max-appearance)
(defface max-list-unread-title '((t :inherit max-unread))
  "Names of chats with unread messages." :group 'max-appearance)
(defface max-list-count '((t nil))
  "Empty or unknown unread counts." :group 'max-appearance)
(defface max-list-unread-count '((t :inherit max-unread))
  "Positive unread counts." :group 'max-appearance)
(defface max-list-type '((t nil))
  "Conversation types in the list." :group 'max-appearance)
(defface max-list-time '((t nil))
  "Last activity times in the list." :group 'max-appearance)
(defface max-list-notifications '((t nil))
  "Notification settings in the list." :group 'max-appearance)
(defface max-list-preview '((t nil))
  "Last message previews in the list." :group 'max-appearance)

(defvar-local max--visible-columns nil)

(defun max--configure-columns ()
  "Keep the table header and row layout in sync with the visible columns."
  (let (columns)
    (pcase-dolist (`(,key . ,width) max-chat-list-columns)
      (when (and (assq key max--column-names) (not (assq key columns))
		 (integerp width) (> width 0))
	(push (cons key width) columns)))
    (setq columns (nreverse columns))
    (unless (assq 'title columns) (push '(title . 24) columns))
    (setq columns (or (seq-remove (lambda (column)
				    (memq (car column) max-chat-list-hidden-columns))
				  columns)
		      (list (assq 'title columns))))
    (unless (equal columns max--visible-columns)
      (setq max--visible-columns columns
	    tabulated-list-format
	    (vconcat (cl-loop for (key . width) in columns
			      collect (list (alist-get key max--column-names) width
					    (and (memq key '(title type)) t)))))
      (unless (assoc (car tabulated-list-sort-key) (append tabulated-list-format nil))
	(setq tabulated-list-sort-key nil))
      (tabulated-list-init-header))))

(defvar-local max--partner-bots nil
  "Partner IDs mapped to t for bots or :false for known non-bots.")
(defvar-local max--store-path nil
  "Local WireCat archive path, or a symbol while pending or unavailable.")

(defvar-local max--chat-category 'all)
(defvar-local max--previews nil)
(defvar-local max--confirmed-counts nil
  "Confirmed unread limits while a list response can still be stale.")
(defvar-local max--deleted-chats nil
  "Latest confirmed deletion time per chat in this profile's list.")
(defvar-local max--archive-requested nil)
(defvar-local max--list-status nil
  "Loading or stale-data notice for the conversation list.")

(defcustom max-archive-preview-limit 500
  "Number of recent local search hits to sample once for previews, zero to skip."
  :type 'natnum :group 'max)
(defvar-local max--chat-filter "")

(define-derived-mode max-chat-list-mode tabulated-list-mode "MAX Chats"
  "Browse MAX conversations."
  (setq max--previews (make-hash-table :test #'equal)
	max--partner-bots (make-hash-table :test #'equal)
	max--confirmed-counts (make-hash-table :test #'equal)
	max--deleted-chats (make-hash-table :test #'equal)
	max--preview-function #'max--remember-preview
	max--event-function #'max--list-event
	tabulated-list-padding 2)
  (max--configure-columns))

;;;###autoload (autoload 'max-customize-appearance "max" "Customize MAX appearance." t)
(defun max-customize-appearance ()
  "Customize MAX chat and list appearance."
  (interactive)
  (customize-group 'max-appearance))

(defun max-refresh-appearance (&optional mode)
  "Redraw open chats and lists from cached data, optionally only for MODE."
  (interactive)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (or (null mode) (derived-mode-p mode))
	(cond ((derived-mode-p 'max-chat-list-mode) (max--print-chat-list))
	      ((and (derived-mode-p 'max-chat-mode) (> (buffer-size) 0))
	       (setq max--before-command nil)
	       (max--render-history max--messages)))))))

(defun max--session-buffers (profile)
  "Return user-facing MAX buffers owned by PROFILE, or demo buffers for nil."
  (seq-filter
   (lambda (buffer)
     (with-current-buffer buffer
       (cond ((derived-mode-p 'max-chat-list-mode 'max-chat-mode)
	      (equal profile max--live-profile))
	     ((derived-mode-p 'max-search-mode 'max-contacts-mode 'max-details-mode)
	      (equal profile max--result-profile))
	     ((derived-mode-p 'max-compose-mode)
	      (equal profile max--compose-profile)))))
   (buffer-list)))

(defun max-quit ()
  "Confirm closing the chat list and every MAX view for its profile."
  (interactive)
  (unless (derived-mode-p 'max-chat-list-mode)
    (user-error "Открой список чатов MAX"))
  (let* ((root (current-buffer))
	 (profile max--live-profile)
	 (drafts (seq-some (lambda (buffer)
			     (with-current-buffer buffer (derived-mode-p 'max-compose-mode)))
			   (max--session-buffers profile))))
    (when (y-or-n-p (format "%sЗакрыть MAX (%s) и все его буферы? "
			    (if drafts "Несохранённые черновики будут потеряны. " "")
			    (or profile "демо")))
      ;; Requests can finish and open more views while the prompt is active.
      (dolist (buffer (delq root (max--session-buffers profile)))
	(when (buffer-live-p buffer) (quit-windows-on buffer t)))
      (when (buffer-live-p root) (quit-windows-on root t)))))

(defun max-search-chats (query)
  "Filter chats by the literal text QUERY in their titles or IDs."
  (interactive (list (read-string "Поиск чатов (пусто — все): " max--chat-filter)))
  (setq max--chat-filter (string-trim query))
  (max--print-chat-list))

(defun max--require-live-chat-list ()
  "Ensure the current chat list can accept a WireCat request."
  (unless (and (derived-mode-p 'max-chat-list-mode) max--live-profile)
    (user-error "Открой список через M-x max-live-chats"))
  (when max--pending-request
    (user-error "Дождись завершения текущего запроса MAX")))

(define-derived-mode max-contacts-mode tabulated-list-mode "MAX Contacts"
  "Display MAX contacts that match a search."
  (setq tabulated-list-format [("Имя" 34 t) ("Имя пользователя" 23 t) ("ID" 22 nil)]
	tabulated-list-padding 2)
  (tabulated-list-init-header))

(defun max-search-contacts (query)
  "Find existing contacts by name, username or ID matching QUERY."
  (interactive (list (read-string "Имя, @username или ID контакта: ")))
  (max--require-live-chat-list)
  (let ((profile max--live-profile)
	(pattern (regexp-quote (string-remove-prefix "@" (string-trim query)))))
    (max--cli-list
     '("contacts" "list" "--all")
     (lambda (items)
       (let ((case-fold-search t)
	     entries)
	 (dolist (item items)
	   (let* ((id (format "%s" (gethash "id" item)))
		  (name (gethash "name" item))
		  (display (or (gethash "display_name" item) (gethash "alias" item) name id))
		  (username (gethash "username" item))
		  (handles (append (gethash "usernames" item) nil)))
	     (when (seq-some (lambda (field)
			       (and (stringp field) (string-match-p pattern field)))
			     (append (list display name (gethash "alias" item) username id) handles))
	       (push (list id (vector display (or username (car handles) "—") id)) entries))))
	 (let ((buffer (get-buffer-create (format "*MAX контакты %s*" profile))))
	   (with-current-buffer buffer
	     (max-contacts-mode)
	     (setq max--result-profile profile tabulated-list-entries (nreverse entries))
	     (tabulated-list-print))
	   (pop-to-buffer buffer)
	   (unless entries (message "MAX: контакты не найдены"))))))))

(defun max--manage-chat (command success &optional confirm)
  "Run chat COMMAND at point and report SUCCESS.  Ask CONFIRM before deletion."
  (max--require-live-chat-list)
  (let* ((id (tabulated-list-get-id))
	 (title (and id (aref (cadr (assoc id max--chat-entries)) 0))))
    (unless id (user-error "Выбери чат в списке"))
    (when (or (not confirm)
	      (yes-or-no-p (format "Удалить чат «%s» [%s] из твоего аккаунта MAX? " title id)))
      (max--cli-request
       (append (list "chats" command)
	       (when confirm '("--allow-dangerous"))
	       (list "--" id))
       (lambda (response)
	 (pcase command
	   ("mute" (max--set-mute max--live-profile id t))
	   ("unmute" (max--set-mute max--live-profile id :false))
	   ("mark-read" (max--sync-unread max--live-profile id 0))
	   ("delete"
	    (let ((item (gethash "item" response)))
	      (unless (and (hash-table-p item) (equal (gethash "chat_id" item) id))
		(error "WireCat не подтвердил удаление выбранного чата")))
	    (puthash id (current-time) max--deleted-chats)
	    (remhash id max--previews)
	    (remhash id max--confirmed-counts)
	    (setq max--chat-entries (assoc-delete-all id max--chat-entries))
	    (max--print-chat-list)))
	 (setq max--refresh-queued t)
	 (message "MAX: %s — %s" success title))))))

(defun max-delete-chat ()
  "Delete the selected chat from the connected MAX account."
  (interactive)
  (max--manage-chat "delete" "чат удалён" t))

(defun max-mark-chat-read ()
  "Mark the selected chat read in MAX."
  (interactive)
  (max--manage-chat "mark-read" "чат отмечен прочитанным"))

(defun max-mute-chat ()
  "Mute notifications for the selected chat in MAX."
  (interactive)
  (max--manage-chat "mute" "уведомления выключены"))

(defun max-unmute-chat ()
  "Unmute notifications for the selected chat in MAX."
  (interactive)
  (max--manage-chat "unmute" "уведомления включены"))

;; Enter through max.el so deferred startup also loads the keymaps and menus.
;;;###autoload (autoload 'max-live-chats "max" "Open personal MAX conversations." t)
(defun max-live-chats ()
  "Open conversations from the configured WireCat profile."
  (interactive)
  (let ((buffer (get-buffer-create (format "*MAX %s*" max-cli-profile))))
    (with-current-buffer buffer
      (unless (and (derived-mode-p 'max-chat-list-mode) max--previews max--deleted-chats
		   max--partner-bots)
	(max-chat-list-mode))
      (setq max--live-profile max-cli-profile
	    max--refresh-function #'max--refresh-chat-list)
      (cond (max--pending-request (setq max--refresh-queued t))
	    (max--chat-entries (max-refresh))
	    (t (max--start-chat-list)))
      (max--enable-watch))
    (pop-to-buffer buffer)))

;;;###autoload (autoload 'max-chats "max" "Open the local MAX demo." t)
(defun max-chats ()
  "Open the MAX chat list with local demonstration data."
  (interactive)
  (let ((buffer (get-buffer-create "*MAX*")))
    (with-current-buffer buffer
      (max-chat-list-mode)
      (setq max--refresh-function #'max--print-chat-list
	    max--chat-entries
	    (mapcar (lambda (chat)
		      (list (car chat)
			    (vector (nth 1 chat)
				    (number-to-string (nth 2 chat)) "—" nil
				    (pcase (car chat)
				      ("project" "group") ("reminder" "bot")
				      ("notes" "saved") (_ "dialog")))))
		    max--demo-chats))
      (max--print-chat-list))
    (pop-to-buffer buffer)))

(defun max--chat-time (stamp)
  "Format last activity STAMP for a compact conversation row."
  (max--one-line
   (max--format-time stamp (if (equal (max--format-time stamp "%F") (format-time-string "%F"))
			       max-chat-list-time-format max-chat-list-date-format))))

(defun max--chat-type (cols)
  "Return the display type of a conversation described by COLS."
  (pcase (aref cols 4)
    ("group" "Группа")
    ("channel" "Канал")
    ("saved" "Избранное")
    ("bot" "Бот")
    ("dialog"
     (if (and (> (length cols) 5) (eq t (gethash (aref cols 5) max--partner-bots)))
	 "Бот" "Контакт"))
    (_ "—")))

(defun max--list-preview (id stamp width)
  "Return a preview for ID up to WIDTH columns if at least as recent as STAMP."
  (let ((latest (gethash id max--previews)))
    (cond ((and latest (not (string< (or (gethash "timestamp" latest) "") (or stamp ""))))
	   (max--snippet latest width))
	  ((not max--live-profile)
	   (max--one-line (cdr (car (last (assoc id max--demo-chats)))) width))
	  (t ""))))

(defun max--list-row (id cols unread)
  "Render only the visible fields of chat ID from COLS and its UNREAD state."
  (let ((title (aref cols 0)))
    (vconcat
     (cl-loop for (key . width) in max--visible-columns
	      collect
	      (pcase key
		('avatar (max--avatar title id max-chat-avatar-files))
		('title (propertize title 'face
				    (if unread 'max-list-unread-title 'max-list-title)))
		('unread (propertize (aref cols 1) 'face
				     (if unread 'max-list-unread-count 'max-list-count)))
		('type (propertize (max--chat-type cols) 'face 'max-list-type))
		('time (propertize (max--chat-time (aref cols 3)) 'face 'max-list-time))
		('notifications (propertize (aref cols 2) 'face 'max-list-notifications))
		('preview (propertize (max--list-preview id (aref cols 3) width)
				      'face 'max-list-preview)))))))

(defun max--print-chat-list ()
  "Apply category and literal search together, retaining the selected chat."
  (max--configure-columns)
  (let ((pattern (regexp-quote max--chat-filter))
	(case-fold-search t))
    (setq tabulated-list-entries
	  (cl-loop for (id cols) in max--chat-entries
		   for title = (aref cols 0)
		   for unread = (> (string-to-number (aref cols 1)) 0)
		   for kind = (aref cols 4)
		   when (and (or (string-match-p pattern id) (string-match-p pattern title))
			     (pcase max--chat-category
			       ('unread unread) ('groups (equal kind "group"))
			       ('personal (member kind '("dialog" "bot"))) (_ t)))
		   collect (list id (max--list-row id cols unread))))
    (setq mode-line-process
	  (format " [%s%s · %d%s]" (pcase max--chat-category
				     ('unread "непрочитанные") ('groups "группы")
				     ('personal "личные") (_ "все"))
		  (if (string-empty-p max--chat-filter) ""
		    (concat " / " (replace-regexp-in-string "%" "%%" max--chat-filter)))
		  (length tabulated-list-entries)
		  (if max--list-status
		      (concat " · " (replace-regexp-in-string "%" "%%" max--list-status)) "")))
    (tabulated-list-print t)
    (unless tabulated-list-entries
      (let ((inhibit-read-only t))
	(insert (cond (max--chat-entries "Нет чатов по фильтру. Нажми a, чтобы показать все.")
		      (max--list-status max--list-status)
		      (t "Список чатов пуст. Нажми g, чтобы обновить.")) "\n")))
    (unless (tabulated-list-get-id) (goto-char (point-min)))))

(defun max--filter-category (category)
  "Display CATEGORY in the chat list."
  (setq max--chat-category category)
  (max--print-chat-list))

(defun max-show-unread () "Show unread chats." (interactive) (max--filter-category 'unread))
(defun max-show-groups () "Show groups." (interactive) (max--filter-category 'groups))
(defun max-show-personal () "Show dialogs." (interactive) (max--filter-category 'personal))
(defun max-show-all ()
  "Reset both filters."
  (interactive)
  (setq max--chat-filter "")
  (max--filter-category 'all))

(defun max--remember-preview (id item &optional defer)
  "Cache ITEM for ID unless an even newer message is known.  DEFER skips redisplay."
  (let ((old (gethash id max--previews)))
    (when (or (not old) (not item) (equal (max--id item) (max--id old))
	      (string< (or (gethash "timestamp" old) "") (or (gethash "timestamp" item) "")))
      (if item (puthash id item max--previews) (remhash id max--previews))
      (unless defer (max--print-chat-list)))))

(defun max--list-event (id data)
  "Update previews for chat ID from watch DATA."
  (let ((old (gethash id max--previews))
	(item (gethash "message" data)))
    (pcase (gethash "event" data)
      ("message"
       (remhash id max--confirmed-counts)
       (max--remember-preview id item t))
      ("edit" (when (equal (max--id old) (max--id item)) (max--remember-preview id item t)))
      ("delete" (when (equal (max--id old) (gethash "message_id" data))
		  (remhash id max--previews)))))
  t)

(defun max--sync-unread (profile id count)
  "Update the divider in any open chat ID of PROFILE to match COUNT."
  (when-let* ((buffer (get-buffer (format "*MAX %s: %s*" profile id))))
    (with-current-buffer buffer
      (when (and (numberp count) (/= count max--unread-count))
	(let ((divider (get-text-property (point) 'max-unread-divider)))
	  (setq max--unread-count count max--new-count (min count max--new-count))
	  (max--update-mode-line)
	  (when (and max--messages (not max--opening))
	    (max--render-history max--messages)
	    (when (and divider (eq max-auto-mark-as-read 'on-cursor))
	      (unless (max--show-divider) (max-chat-end)))))))))

(defun max--confirm-read (profile id through)
  "Apply a confirmed read THROUGH a message in PROFILE's chat ID.
Count only incoming messages after THROUGH, including live arrivals."
  (let* ((chat (get-buffer (format "*MAX %s: %s*" profile id)))
	 (root (max--root-buffer profile))
	 (count
	  (when chat
	    (with-current-buffer chat
	      (when-let* ((tail (cl-member through max--messages :key #'max--id :test #'equal)))
		(min max--unread-count
		     (seq-count (lambda (m) (not (max--mine-p m))) (cdr tail))))))))
    (when count (max--sync-unread profile id count))
    (when root
      (with-current-buffer root
	(when-let* ((row (cadr (assoc id max--chat-entries)))
		    (remaining count))
	  (aset row 1 (number-to-string remaining))
	  (puthash id (cons (aref row 3) count) max--confirmed-counts)
	  (max--print-chat-list))
	(if max--pending-request (setq max--refresh-queued t)
	  (max-refresh))))))

(defun max--chat-visible-p (chat)
  "Hide CHAT after deletion until a newer list entry or message arrives."
  (unless (equal (gethash "membership_state" chat) "left")
    (let* ((id (max--id chat))
	   (deleted (gethash id max--deleted-chats)))
      (or (not deleted)
	  (when-let* ((at (max--time (gethash "last_message_at" chat))))
	    (time-less-p deleted at))
	  (when-let* ((preview (gethash id max--previews))
		      (at (max--time (gethash "timestamp" preview))))
	    (time-less-p deleted at))))))

(defun max--read-bot-flags (ids)
  "Look up dialog partner IDS in WireCat's local archive, read-only."
  ;; WireCat 0.129 stores the bot bit but omits it from both list commands.
  ;; An older schema or a locked archive must not prevent chat display.
  (when (and (stringp max--store-path) (file-name-absolute-p max--store-path)
	     (not (file-remote-p max--store-path)) (file-regular-p max--store-path))
    (condition-case nil
	(let ((db (sqlite-open max--store-path t)))
	  (unwind-protect
	      (dolist (batch (seq-partition ids 500))
		(let ((sql (concat "SELECT external_id, bot FROM identities "
				   "WHERE provider = 'max' AND external_id IN ("
				   (mapconcat (lambda (_) "?") batch ",") ")")))
		  (dolist (row (sqlite-select db sql batch))
		    (puthash (car row) (if (equal (cadr row) 1) t :false) max--partner-bots))))
	    (sqlite-close db)))
      (error nil))))

(defun max--request-store-path ()
  "Ask WireCat for this profile's archive path once, outside the list request."
  (let ((root (current-buffer))
	(profile max--live-profile)
	(index max--partner-bots)
	(worker (generate-new-buffer " *max-store-info*")))
    (setq max--store-path 'pending)
    (with-current-buffer worker
      (setq max--live-profile profile)
      (condition-case nil
	  (max--cli-request
	   '("store" "info" "--offline" "--json=path")
	   (lambda (response)
	     (when (buffer-live-p root)
	       (with-current-buffer root
		 (when (eq index max--partner-bots)
		   (setq max--store-path (or (gethash "path" (gethash "item" response))
					     'unavailable))
		   (max--update-bot-flags max--chat-entries)
		   (max--print-chat-list)))))
	   (lambda () (kill-buffer worker)) #'ignore)
	(error (kill-buffer worker))))))

(defun max--update-bot-flags (rows)
  "Resolve bot markers by partner ID, independently of dialog titles."
  (when (and (fboundp 'sqlite-available-p) (sqlite-available-p))
    (let ((ids (cl-loop for (_ cols) in rows
			for id = (and (> (length cols) 5) (aref cols 5))
			when (and id (not (gethash id max--partner-bots))) collect id)))
      (when ids
	(cond ((null max--store-path) (max--request-store-path))
	      ((stringp max--store-path) (max--read-bot-flags ids)))))))

(defun max--chat-rows (items &optional cached)
  "Filter ITEMS consistently for CACHED, partial and full WireCat lists."
  (let ((rows (cl-loop for chat in items when (max--chat-visible-p chat)
		       collect (max--chat-row chat cached))))
    (max--update-bot-flags rows)
    rows))

(defun max--chat-row (chat &optional cached)
  "Build a list row from CHAT.  CACHED rows must not change live read state."
  (let* ((id (max--id chat))
	 (title (or (gethash "title" chat) id))
	 (unread (gethash "unread_count" chat))
	 (muted (gethash "muted" chat))
	 (confirmed (and (not cached) (gethash id max--confirmed-counts))))
    (when confirmed
      ;; An older chats list request may complete after the read write.
      (if (and (car confirmed) (equal (car confirmed) (gethash "last_message_at" chat))
	       (numberp unread) (> unread (cdr confirmed)))
	  (setq unread (cdr confirmed))
	(remhash id max--confirmed-counts)))
    (unless cached
      (max--set-mute max--live-profile id muted (gethash "muted_until" chat))
      (max--sync-unread max--live-profile id unread))
    (when (hash-table-p (gethash "last_message" chat))
      (max--remember-preview id (gethash "last_message" chat) t))
    (list id (vector (max--one-line title 150)
		     (if (numberp unread) (number-to-string unread) "—")
		     (cond ((if cached (eq t muted) (max--muted-p max--live-profile id)) "Выключены")
			   ((eq :false muted) "Включены") (t "—"))
		     (gethash "last_message_at" chat) (gethash "kind" chat)
		     (max--dialog-partner chat)))))

(defun max--parse-hit (hit)
  "Extract exact chat and message IDs from a WireCat MAX search HIT."
  (let ((ref (gethash "ref" hit)))
    (cond
     ((and (stringp ref)
	   (string-match (rx string-start "msg:max/" (+ (not (any "/"))) "/"
			     (group (? "-") (+ digit)) "/" (group (+ digit)) string-end) ref))
      (cons (match-string 1 ref) (match-string 2 ref)))
     ((and (gethash "chat_id" hit) (max--id hit))
      (cons (gethash "chat_id" hit) (max--id hit))))))

(defun max--archive-previews ()
  "Seed recent previews with one bounded, local-only search per list buffer."
  (when (and (not max--archive-requested) (> max-archive-preview-limit 0))
    (setq max--archive-requested t)
    (max--cli-list
     (list "search" "messages" "--offline" "--backend" "archive" "--newest"
	   "--limit" (number-to-string max-archive-preview-limit) "--" "date>90d")
     (lambda (hits)
       (dolist (hit hits)
	 (when-let* ((ids (max--parse-hit hit))
		     (row (assoc (car ids) max--chat-entries))
		     (stamp (gethash "timestamp" hit)))
	   ;; An old archive excerpt must never impersonate a newer message.
	   (when (equal stamp (aref (cadr row) 3))
	     (puthash "id" (cdr ids) hit)
	     (max--remember-preview (car ids) hit t))))
       (max--print-chat-list)))))

(defun max--start-chat-list ()
  "Read confirmed deletions before displaying the first cached list."
  (setq max--list-status "Загрузка чатов…")
  (max--print-chat-list)
  ;; MAX can merge local rows into even an online chats list.  The
  ;; operation log survives restarts and contains no message bodies.
  (max--cli-list
   '("sends" "list" "--offline" "--all" "--json=at,profile,chat_id,outcome,kind,action"
     "--" "outcome:sent")
   #'max--load-cached-chats
   (lambda (_detail partial) (max--load-cached-chats partial))))

(defun max--load-cached-chats (operations)
  "Use OPERATIONS from this profile to filter the archive, then refresh."
  (dolist (op operations)
    (when-let* (((equal (gethash "profile" op) max--live-profile))
		((equal (gethash "outcome" op) "sent"))
		((equal (gethash "kind" op) "chat"))
		((equal (gethash "action" op) "delete"))
		(id (gethash "chat_id" op))
		(at (max--time (gethash "at" op))))
      (let ((old (gethash id max--deleted-chats)))
	(when (or (not old) (time-less-p old at))
	  (puthash id at max--deleted-chats)))))
  (max--cli-list
   '("chats" "list" "--all" "--offline")
   (lambda (items)
     (when items
       (setq max--chat-entries (max--chat-rows items t)
	     max--list-status "Архив · обновление…")
       (max--print-chat-list))
     (max--refresh-chat-list))
   ;; A new WireCat profile may not have an archive yet.
   (lambda (_detail _partial) (max--refresh-chat-list))))

(defun max--chat-list-failed (detail partial)
  "Show DETAIL and merge PARTIAL chats without losing previously loaded rows."
  (when partial
    (let ((rows (max--chat-rows partial))
	  (received (make-hash-table :test #'equal)))
      (dolist (chat partial) (puthash (max--id chat) t received))
      (setq max--chat-entries
	    (append rows (seq-remove (lambda (entry) (gethash (car entry) received))
				     max--chat-entries)))))
  (setq max--list-status
	(concat (if max--chat-entries "Данные могут быть устаревшими. " "")
		(max--one-line detail 160) " · g — повторить"))
  (max--print-chat-list)
  (message "MAX: %s" max--list-status))

(defun max--refresh-chat-list ()
  "Fetch chats and display them before reading any archive excerpts."
  (unless max--pending-request
    (max--cli-list
     '("chats" "list" "--all")
     (lambda (items)
       (setq max--chat-entries (max--chat-rows items)
	     max--list-status nil)
       (max--flush-notifications max--live-profile)
       (max--print-chat-list)
       (when items (max--archive-previews)))
     #'max--chat-list-failed)))

(defun max--demo-history (id)
  "Return local demo messages for ID in WireCat format."
  (cl-loop for (name . body) in (nthcdr 3 (assoc id max--demo-chats))
	   for i from 1
	   collect (let ((item (make-hash-table :test #'equal)))
		     (puthash "id" (number-to-string i) item)
		     (puthash "sender_name" name item)
		     (puthash "text" body item)
		     (puthash "timestamp" (format "2026-01-01T10:0%d:00Z" i) item)
		     (puthash "sender_is_me" (if (equal name "Вы") t :false) item)
		     item)))

(defun max--open-conversation (profile id title &optional unread partner)
  "Open chat ID with TITLE and UNREAD count for PROFILE and optional PARTNER."
  (let ((buffer (get-buffer-create (if profile (format "*MAX %s: %s*" profile id)
				     (format "*MAX: %s*" id)))))
    (pop-to-buffer buffer)
    (with-current-buffer buffer
      (unless (derived-mode-p 'max-chat-mode) (max-chat-mode))
      (setq max--live-profile profile max--chat-id (and profile id)
	    max--chat-title title max--opening (and profile t)
	    max--unread-count (or unread max--unread-count)
	    max--event-function #'max--chat-event
	    max--refresh-function (if profile #'max--refresh-messages
				    (lambda () (max--render-history (max--demo-history id)))))
      (when profile (max--set-chat-identity profile id))
      (when partner (setq max--chat-kind "dialog" max--partner-id partner))
      (if max--pending-request (setq max--refresh-queued t) (max-refresh))
      (if profile (max--enable-watch) (max-chat-end)))))

(defun max-open-chat ()
  "Open the conversation at point."
  (interactive)
  (let* ((id (tabulated-list-get-id)) (row (cadr (assoc id max--chat-entries))))
    (unless row (user-error "Выбери чат в списке"))
    (max--open-conversation max--live-profile id (aref row 0) (string-to-number (aref row 1)))))

(defun max--dialog-partner (chat)
  "Read the partner's ID from a WireCat dialog, never from its chat ID."
  (when-let* (((equal "dialog" (gethash "kind" chat)))
	      (metadata (gethash "provider_metadata" chat))
	      (id (or (gethash "partnerId" metadata) (gethash "partner_id" metadata))))
    (format "%s" id)))

(defun max--set-chat-identity (profile id)
  "Remember the kind and partner of chat ID from PROFILE's list."
  (when-let* ((root (max--root-buffer profile))
	      (row (cadr (assoc id (buffer-local-value 'max--chat-entries root)))))
    (when (and max--opening (string-match-p (rx string-start (+ digit) string-end) (aref row 1)))
      (setq max--unread-count (string-to-number (aref row 1))))
    (setq max--chat-kind (aref row 4)
	  max--partner-id (and (> (length row) 5) (aref row 5)))))

(defun max--contact-text (item)
  "Format the available contact details in ITEM without phone numbers."
  (let* ((id (max--id item))
	 (name (or (gethash "display_name" item) (gethash "alias" item)
		   (gethash "name" item) id))
	 (handles (delete-dups (delq nil (cons (gethash "username" item)
					       (append (gethash "usernames" item) nil)))))
	 (flags (gethash "flags" item))
	 (registered (gethash "registered" item))
	 (seen (gethash "seen" item))
	 (groups (seq-filter (lambda (chat) (equal (gethash "kind" chat) "group"))
			     (gethash "chats" item))))
    (mapconcat
     #'identity
     (delq nil
	   (list (concat (max--avatar name id max-sender-avatar-files) " "
			 (propertize (max--one-line name) 'face 'bold)
			 (when (and flags (eq t (gethash "bot" flags))) " · Бот"))
		 (format "ID %s" id)
		 (when (and (gethash "name" item) (not (equal name (gethash "name" item))))
		   (concat "Имя в MAX: " (max--one-line (gethash "name" item))))
		 (when handles
		   (mapconcat (lambda (handle) (concat "@" (string-remove-prefix "@" handle)))
			      handles "  "))
		 (cond ((equal seen "online") (propertize "В сети" 'face 'success))
		       ((max--time seen)
			(concat "Последняя активность: " (max--format-time seen "%d.%m.%Y %H:%M"))))
		 (when-let* ((date (and registered (gethash "at" registered)))
			     ((max--time date)))
		   (concat "Дата регистрации: " (max--format-time date "%d.%m.%Y")))
		 (when-let* ((bio (gethash "description" item)))
		   (concat "\n" (max--linkify bio)))
		 (when (> (length groups) 0)
		   (concat "\nОбщие группы\n"
			   (mapconcat (lambda (chat)
					(concat "• " (max--one-line (or (gethash "title" chat)
									(max--id chat)))))
				      groups "\n")))))
     "\n")))

(defun max--fetch-contact (profile id)
  "Open the contact identified by ID in PROFILE."
  (let ((max--live-profile profile))
    (max--cli-item
     (list "contacts" "show" "--hide-phone" "--" id)
     (lambda (item)
       (when-let* ((flags (gethash "flags" item))
		   (bot (gethash "bot" flags))
		   (root (max--root-buffer profile)))
	 (with-current-buffer root
	   (puthash id bot max--partner-bots)
	   (max--print-chat-list)))
       (max--show-details (format "контакт %s" id) (max--contact-text item))))))

(defun max--lookup-partner (profile chat)
  "Ask WireCat for CHAT's partner when PROFILE's list lacks the contact ID."
  (max--cli-item
   (list "chats" "show" "--" chat)
   (lambda (item)
     (let ((id (max--dialog-partner item)))
       (unless id (user-error "WireCat не сообщил ID собеседника"))
       (max--fetch-contact profile id)))))

(defun max-contact-info ()
  "Show the contact at point or the other person in a direct conversation."
  (interactive)
  (cond
   ((derived-mode-p 'max-contacts-mode)
    (max--fetch-contact max--result-profile (or (tabulated-list-get-id)
						(user-error "Выбери контакт"))))
   ((derived-mode-p 'max-chat-list-mode)
    (max--require-live-chat-list)
    (let* ((chat (tabulated-list-get-id))
	   (row (cadr (assoc chat max--chat-entries))))
      (unless row (user-error "Выбери чат"))
      (unless (equal (aref row 4) "dialog")
	(user-error "Открой группу и нажми i на сообщении участника"))
      (if-let* ((id (and (> (length row) 5) (aref row 5))))
	  (max--fetch-contact max--live-profile id)
	(max--lookup-partner max--live-profile chat))))
   (t
    (max--require-live-chat)
    (let* ((item (get-text-property (max--message-position) 'max-item))
	   (dialog (equal max--chat-kind "dialog"))
	   (sender (and item (not (max--mine-p item))
			(not (eq t (gethash "sender_is_chat" item)))
			(gethash "sender_id" item)))
	   (id (or max--partner-id sender
		   (when dialog
		     (cl-loop for other in max--messages
			      when (and (eq :false (gethash "sender_is_me" other))
					(gethash "sender_id" other))
			      return (gethash "sender_id" other))))))
      (cond (id (max--fetch-contact max--live-profile id))
	    ((or dialog (not max--chat-kind))
	     (max--lookup-partner max--live-profile max--chat-id))
	    (t (user-error "Выбери сообщение другого участника")))))))

(defun max-open-contact ()
  "Resolve a contact's existing direct conversation by ID."
  (interactive)
  (let ((id (tabulated-list-get-id)) (profile max--result-profile))
    (unless id (user-error "Выбери контакт"))
    (let ((max--live-profile profile))
      (max--cli-item
       (list "contacts" "show" "--hide-phone" "--" id)
       (lambda (item)
	 (let ((dialog (seq-find (lambda (row) (equal (gethash "kind" row) "dialog"))
				 (gethash "chats" item))))
	   (unless dialog (user-error "У контакта нет доступного личного чата"))
	   (max--open-conversation profile (max--id dialog)
				   (or (gethash "title" dialog) (gethash "name" item) id)
				   nil id)))))))

(define-derived-mode max-search-mode tabulated-list-mode "MAX Search"
  "Browse message search results."
  (setq tabulated-list-format [("Дата" 17 t) ("Чат" 23 t) ("Автор" 18 t) ("Сообщение" 0 nil)])
  (tabulated-list-init-header))

(defun max--search (query chat)
  "Search for QUERY, optionally restricting results to CHAT."
  (max--available)
  (unless max--live-profile (user-error "Открой личные чаты MAX"))
  (when (string-blank-p query) (user-error "Введи запрос"))
  (let ((profile max--live-profile)
	(expression (if chat (format "chat:\"%s\" AND (%s)" chat query) query)))
    (max--cli-list
     (list "search" "messages" "--backend" "both" "--limit" "100" "--" expression)
     (lambda (items)
       (let ((buffer (get-buffer-create (format "*MAX поиск %s*" profile))))
	 (with-current-buffer buffer
	   (max-search-mode)
	   (setq max--result-profile profile
		 tabulated-list-entries
		 (cl-loop for hit in items for ids = (max--parse-hit hit)
			  when (and ids (or (not chat) (equal (car ids) chat)))
			  collect (list ids (vector (max--format-time (gethash "timestamp" hit)
								      "%d.%m.%Y %H:%M")
						    (max--one-line (or (gethash "chat_title" hit)
								       (car ids)))
						    (max--one-line (max--sender hit))
						    (max--snippet hit 180)))))
	   (tabulated-list-print)
	   (goto-char (point-min))
	   (unless tabulated-list-entries (message "MAX: сообщений не найдено")))
	 (pop-to-buffer buffer))))))

(defun max-search-messages (query)
  "Search for QUERY in this chat."
  (interactive "sПоиск в чате: ")
  (max--require-live-chat)
  (max--search query max--chat-id))

(defun max-search-all-messages (query)
  "Search across chats in the current profile."
  (interactive "sПоиск по всем чатам: ")
  (max--search query nil))

(defun max-latest-messages ()
  "Switch from search context to the live chat, or jump to its end."
  (interactive)
  (if max--context-id
      (max--open-conversation max--live-profile max--chat-id max--chat-title)
    (max-chat-end)))

(defun max-open-search-hit ()
  "Jump to a loaded message or open an independent context around it."
  (interactive)
  (let* ((ids (tabulated-list-get-id)) (profile max--result-profile)
	 (chat (car ids)) (mid (cdr ids))
	 (title (and ids (aref (tabulated-list-get-entry) 1)))
	 (live (get-buffer (format "*MAX %s: %s*" profile chat))))
    (unless ids (user-error "Выбери сообщение"))
    (if-let* ((pos (and live (with-current-buffer live (max--message-start mid)))))
	(progn (pop-to-buffer live) (goto-char pos))
      (let ((buffer (get-buffer-create (format "*MAX контекст %s: %s/%s*" profile chat mid))))
	(with-current-buffer buffer
	  (unless (derived-mode-p 'max-chat-mode) (max-chat-mode))
	  (max--set-chat-identity profile chat)
	  (setq max--live-profile profile max--chat-id chat max--chat-title title
		max--context-id mid
		max--event-function #'max--chat-event
		max--refresh-function
		(lambda ()
		  (max--cli-list
		   (list "messages" "context" "--" chat mid)
		   (lambda (items)
		     (max--render-history items)
		     (goto-char (or (max--message-start mid) (point-min)))))))
	  (max-refresh)
	  (max--enable-watch))
	(pop-to-buffer buffer)))))

(provide 'max-root)
;;; max-root.el ends here
