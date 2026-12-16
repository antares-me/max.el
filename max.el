;;; max.el --- Browse MAX conversations in Emacs -*- lexical-binding: t; -*-

;; Version: 0.6.0
;; Package-Requires: ((emacs "27.1") (transient "0.3.0"))
;; Keywords: comm

;;; Commentary:

;; Run M-x max-chats to browse the demonstration conversations.

;;; Code:

(require 'button)
(require 'browse-url)
(require 'cl-lib)
(require 'goto-addr)
(require 'json)
(require 'notifications nil t)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'xml)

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

(defcustom max-self-display-name "Вы"
  "Name shown next to your own messages in MAX chat buffers."
  :type 'string)

(defcustom max-sender-avatar-files nil
  "Local avatar image files keyed by MAX sender ID as a string."
  :type '(alist :key-type string :value-type file))

(defcustom max-chat-avatar-files nil
  "Local avatar image files keyed by MAX chat ID as a string."
  :type '(alist :key-type string :value-type file))

(defcustom max-notify-new-messages t
  "Whether incoming messages produce a desktop or Emacs notification."
  :type 'boolean)

(defvar max--watchers (make-hash-table :test #'equal)
  "Active watch processes or reconnect timers, keyed by profile.")

(defvar-local max--live-profile nil)
(defvar-local max--chat-id nil)
(defvar-local max--chat-title nil)
(defvar-local max--jump-to-chat-end nil)
(defvar-local max--refresh-queued nil)
(defvar-local max--refresh-function nil)
(defvar-local max--pending-request nil)

(defun max--cli-response (process target output errors callback)
  "Deliver PROCESS's JSON response from OUTPUT or ERRORS to CALLBACK in TARGET."
  (unwind-protect
      (when (buffer-live-p target)
	(with-current-buffer target
	  (when (eq process max--pending-request)
	    (setq max--pending-request nil)
	    (condition-case err
		(if (and (eq (process-status process) 'exit)
			 (zerop (process-exit-status process)))
		    (save-current-buffer
		      (funcall callback
			       (with-current-buffer output
				 (goto-char (point-min))
				 (json-parse-buffer :null-object nil))))
		  (let ((detail (with-current-buffer errors
				  (goto-char (point-min))
				  (ignore-errors
				    (gethash "message" (gethash "error" (json-parse-buffer)))))))
		    (error "%s" (or detail (format "WireCat завершился с кодом %s"
						   (process-exit-status process))))))
	      (error (message "MAX: %s" (error-message-string err))))
	    (when (and max--refresh-queued (not max--pending-request))
	      (setq max--refresh-queued nil)
	      (max-refresh)))))
    (kill-buffer output)
    (kill-buffer errors)))

(defun max--cli-request (arguments callback)
  "Run WireCat with ARGUMENTS and pass the JSON response to CALLBACK."
  (unless max--pending-request
    (let ((program (or (executable-find max-cli-program)
                       (user-error "WireCat MAX CLI не найден: %s" max-cli-program)))
          (target (current-buffer))
          (output (generate-new-buffer " *max-cli-output*"))
          (errors (generate-new-buffer " *max-cli-errors*")))
      (condition-case err
          (setq max--pending-request
                (make-process
                 :name "max-cli"
		 :command (append (list program max--live-profile "--json") arguments)
                 :buffer output :stderr errors
                 :connection-type 'pipe :coding 'utf-8-unix :noquery t
                 :sentinel
                 (lambda (process _event)
		   (when (memq (process-status process) '(exit signal failed))
		     (max--cli-response process target output errors callback)))))
        (error
         (kill-buffer output)
         (kill-buffer errors)
         (signal (car err) (cdr err)))))))

(defun max--cli-list (arguments callback)
  "Run WireCat with ARGUMENTS and pass the result items to CALLBACK."
  (max--cli-request
   arguments
   (lambda (response)
     (let ((items (and (hash-table-p response) (gethash "items" response))))
       (unless (vectorp items)
	 (error "Неожиданный формат ответа WireCat"))
       (funcall callback (append items nil))))))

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
                (equal profile (buffer-local-value 'max--live-profile buffer)))
              (buffer-list)))

(defun max--notify (chat-title)
  "Show a notification for a new message in CHAT-TITLE."
  (let ((body (if chat-title (format "Новое сообщение · %s" chat-title)
                "Новое сообщение")))
    (unless (and (fboundp 'notifications-notify)
                 (ignore-errors (notifications-notify :app-name "MAX"
                                                      :title "MAX" :body (xml-escape-string body))))
      (message "MAX: %s" body))))

(defun max--watch-refresh (process)
  "Refresh buffers affected by incoming events from PROCESS."
  (let ((profile (process-get process 'profile))
        (ids (process-get process 'changed-chats))
        (all (process-get process 'refresh-all)))
    (process-put process 'refresh-timer nil)
    (process-put process 'changed-chats nil)
    (process-put process 'refresh-all nil)
    (max--refresh-live-buffers profile ids all)))

(defun max--refresh-live-buffers (profile ids &optional all)
  "Refresh the chat list and open chats with IDS for PROFILE.
When ALL is non-nil, refresh every open conversation."
  (dolist (buffer (max--live-buffers profile))
    (with-current-buffer buffer
      (when (or all (null max--chat-id) (member max--chat-id ids))
	(if max--pending-request
            (setq max--refresh-queued t)
          (condition-case err
              (max-refresh)
            (error (message "MAX: %s" (error-message-string err)))))))))

(defun max--watch-record (process record)
  "Handle one JSONL RECORD from WireCat PROCESS."
  (when (and (hash-table-p record) (equal (gethash "type" record) "item"))
    (let* ((data (gethash "data" record))
           (event (gethash "event" data))
           (item (gethash "message" data))
           (chat (gethash "chat" data))
           (id (or (gethash "chat_id" data)
                   (and item (gethash "chat_id" item))
                   (and chat (gethash "id" chat)))))
      (when id
        (process-put process 'changed-chats
                     (cons (format "%s" id) (process-get process 'changed-chats))))
      (unless (process-get process 'refresh-timer)
        (process-put process 'refresh-timer
                     (run-at-time 1 nil #'max--watch-refresh process)))
      (when (and max-notify-new-messages (equal event "message")
                 item (eq (gethash "sender_is_me" item) :false))
        (max--notify (gethash "chat_title" item))))))

(defun max--watch-filter (process chunk)
  "Decode complete JSON lines from PROCESS output CHUNK."
  (let ((data (concat (process-get process 'fragment) chunk))
        (start 0))
    (while (string-match "\n" data start)
      (let ((line (substring data start (match-beginning 0))))
        (setq start (match-end 0))
        (condition-case nil
            (max--watch-record process (json-parse-string line :null-object nil))
          (json-parse-error nil))))
    (process-put process 'fragment (substring data start))))

(defun max--watch-sentinel (process _event)
  "Reconnect after the watch PROCESS exits unexpectedly."
  (when (memq (process-status process) '(exit signal failed))
    (let ((timer (process-get process 'refresh-timer))
          (profile (process-get process 'profile)))
      (when timer (cancel-timer timer))
      (when (eq process (gethash profile max--watchers))
        (remhash profile max--watchers)
        (when (max--live-buffers profile)
          (message "MAX: поток обновлений прервался, повтор через 15 секунд")
          (puthash profile (run-at-time 15 nil #'max--start-watch profile t)
                   max--watchers))))))

(defun max--start-watch (profile &optional reconnect)
  "Start listening for PROFILE.  When RECONNECT is set, also refresh buffers."
  (when reconnect (remhash profile max--watchers))
  (when (and (not (gethash profile max--watchers)) (max--live-buffers profile))
    (let ((program (executable-find max-cli-program)))
      (when program
        (let* ((stderr (make-pipe-process :name "max-watch-stderr"
                                         :filter #'ignore :noquery t))
               (process
                (condition-case err
                    (make-process
                     :name "max-watch" :noquery t :coding 'utf-8-unix
                     :connection-type 'pipe :stderr stderr
                     :command (list program profile "watch" "--events"
                                    "--jsonl" "--no-input" "--no-record"
                                    "--max-output-bytes" "0")
                     :filter #'max--watch-filter
                     :sentinel (lambda (watch event)
                                 (when (memq (process-status watch) '(exit signal failed))
                                   (delete-process stderr))
                                 (max--watch-sentinel watch event)))
                  (error
                   (delete-process stderr)
                   (signal (car err) (cdr err))))))
          (process-put process 'profile profile)
          (puthash profile process max--watchers)
          (when reconnect
            (process-put process 'refresh-all t)
            (max--watch-refresh process)))))))

(defun max--release-watch ()
  "Stop watching when the last live buffer for this profile goes away."
  (when (and max--live-profile
             (not (delq (current-buffer) (max--live-buffers max--live-profile))))
    (let ((watch (gethash max--live-profile max--watchers)))
      (remhash max--live-profile max--watchers)
      (cond ((timerp watch) (cancel-timer watch))
            ((processp watch) (delete-process watch))))))

(defun max--enable-watch ()
  "Keep the shared watch process running while this buffer is live."
  (add-hook 'kill-buffer-hook #'max--release-watch nil t)
  (add-hook 'change-major-mode-hook #'max--release-watch nil t)
  (max--start-watch max--live-profile))

(defconst max--demo-chats
  '(("project" "Проект MAX" 1
     ("Аня" . "Начнём со списка диалогов.")
     ("Саша" . "И добавим отдельный буфер для каждого чата."))
    ("notes" "Заметки" 0
     ("Вы" . "Проверить навигацию между чатами.")))
  "Local sample conversations.")

(defvar max-chat-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "g") #'max-refresh)
    (define-key map (kbd "RET") #'max-open-chat)
    map)
  "Keymap for the MAX chat list.")

(defvar-local max--chat-entries nil)
(defvar-local max--chat-filter "")

(defconst max--chat-list-format
  [("" 6 nil) ("Чат" 34 t) ("Непрочитанные" 15 nil) ("Уведомления" 12 nil)])

(define-derived-mode max-chat-list-mode tabulated-list-mode "MAX Chats"
  "Browse MAX conversations."
  (setq tabulated-list-format max--chat-list-format
        tabulated-list-padding 2)
  (tabulated-list-init-header))

(defvar max-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'max-refresh)
    map)
  "Keymap for a MAX conversation.")

(define-key max-chat-mode-map (kbd "m") #'max-compose-message)
(define-key max-chat-mode-map (kbd "r") #'max-reply-message)
(define-key max-chat-mode-map (kbd "f") #'max-forward-message)
(define-key max-chat-mode-map (kbd "P") #'max-compose-poll)

(define-derived-mode max-chat-mode special-mode "MAX Chat"
  "Read a MAX conversation.")

(defvar-local max--compose-profile nil)
(defvar-local max--compose-chat-id nil)
(defvar-local max--compose-send-process nil)
(defvar-local max--compose-attempt nil)
(defvar-local max--compose-options nil)
(defvar-local max--compose-title nil)
(defvar max--last-operation-id 0
  "Last numeric MAX operation ID generated by this Emacs.")

(defun max--send-operation-id (request)
  "Reuse the operation ID for REQUEST or mint a new one in milliseconds."
  (unless (and (equal request (car max--compose-attempt))
               (string-match-p (rx string-start (repeat 1 15 digit) string-end)
                               (cdr max--compose-attempt)))
    ;; WireCat accepts a decimal safe integer as the MAX message CID.
    (setq max--last-operation-id
          (max (floor (* 1000 (float-time))) (1+ max--last-operation-id))
          max--compose-attempt
	  (cons request (number-to-string max--last-operation-id))))
  (cdr max--compose-attempt))

(defvar max-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'max-send-message)
    (define-key map (kbd "C-c C-k") #'quit-window)
    map)
  "Keymap for composing MAX messages.")

(define-derived-mode max-compose-mode text-mode "MAX Compose"
  "Write a text message for a MAX conversation."
  (setq-local buffer-offer-save nil))

(defun max--require-live-chat ()
  "Ensure the current buffer is a connected MAX conversation."
  (unless (and (derived-mode-p 'max-chat-mode) max--live-profile max--chat-id)
    (user-error "Открой реальный чат MAX")))

(defun max--message-id-at-point ()
  "Return the message ID at point or report that none is selected."
  (or (get-text-property (point) 'max-message-id)
      (user-error "Поставь курсор на сообщение")))

(defun max--compose-header ()
  "Update the draft header from the selected content and delivery options."
  (let* ((opts max--compose-options)
	 (files (plist-get opts :files))
	 (parts (delq nil
		      (list (format "Кому: %s" max--compose-title)
			    (when-let* ((id (plist-get opts :reply)))
			      (format "Ответ на %s" id))
			    (when-let* ((source (plist-get opts :forward)))
			      (format "Пересылка %s" (cadr source)))
			    (when (plist-get opts :poll) "Опрос: вопрос и варианты по строкам")
			    (when files (mapconcat #'file-name-nondirectory files ", "))
			    (when-let* ((id (plist-get opts :sticker)))
			      (format "Стикер %s" id))
			    (when (plist-get opts :markdown) "Разметка")
			    (when (plist-get opts :silent) "Тихо")
			    (when-let* ((time (plist-get opts :at)))
			      (format "Отправка %s" time))))))
    (setq header-line-format
	  (replace-regexp-in-string "%" "%%"
				    (mapconcat #'identity
					       (append parts '("C-c C-c отправить")) "  ·  ")))))

(defun max--open-draft (id title &optional options suffix)
  "Open a draft to chat ID named TITLE with initial OPTIONS and buffer SUFFIX."
  (let* ((profile max--live-profile)
	 (draft (get-buffer-create
		 (format "*MAX черновик %s: %s%s*" profile id (or suffix "")))))
    (with-current-buffer draft
      (unless (derived-mode-p 'max-compose-mode)
        (max-compose-mode)
        (setq max--compose-profile profile
	      max--compose-chat-id id
	      max--compose-options options))
      (setq max--compose-title (or title id))
      (max--compose-header))
    (pop-to-buffer draft)))

(defun max-compose-message ()
  "Open the draft for the current conversation."
  (interactive)
  (max--require-live-chat)
  (max--open-draft max--chat-id max--chat-title))

(defun max-reply-message ()
  "Compose a reply to the message at point."
  (interactive)
  (max--require-live-chat)
  (let ((id (max--message-id-at-point)))
    (max--open-draft max--chat-id max--chat-title
		     (list :reply id) (format " ответ %s" id))))

(defun max-compose-poll ()
  "Compose a poll with the question and one answer on each following line."
  (interactive)
  (max--require-live-chat)
  (max--open-draft max--chat-id max--chat-title '(:poll t) " опрос"))

(defun max-forward-message ()
  "Prepare a forward of the message at point to another chat."
  (interactive)
  (max--require-live-chat)
  (let* ((source max--chat-id)
	 (message-id (max--message-id-at-point))
	 (entries (with-current-buffer
		      (or (get-buffer (format "*MAX %s*" max--live-profile))
			  (current-buffer))
		    max--chat-entries))
	 (choices (mapcar (lambda (entry)
			    (cons (format "%s [%s]" (aref (cadr entry) 0) (car entry))
				  (car entry)))
			  entries))
	 (target (completing-read "Переслать в чат (или введи его ID): " choices))
	 (id (or (cdr (assoc target choices)) target)))
    (unless (string-match-p (rx string-start (? "-") (+ digit) string-end) id)
      (user-error "Выбери чат из списка или введи его числовой ID"))
    (max--open-draft id target (list :forward (list source message-id))
		     (format " пересылка %s/%s" source message-id))))

(defun max--editable-draft ()
  "Ensure MAX draft options can currently be changed."
  (unless (derived-mode-p 'max-compose-mode)
    (user-error "Открой черновик MAX"))
  (when max--compose-send-process
    (user-error "Сообщение уже отправляется"))
  (when max--pending-request
    (user-error "Ожидается список стикеров")))

(defun max--choose-sticker-item (prompt items)
  "Select an ID from sticker inventory ITEMS with PROMPT."
  (unless items (user-error "В этом списке нет стикеров"))
  (let ((choices
	 (mapcar (lambda (item)
		   (let ((id (format "%s" (gethash "id" item)))
			 (title (or (gethash "title" item)
				    (mapconcat #'identity (gethash "emoji" item) " "))))
		     (cons (format "%s [%s]" title id) id)))
		 items)))
    (cdr (assoc (completing-read prompt choices nil t) choices))))

(defun max--choose-sticker ()
  "Fetch WireCat sticker sets, then add a sticker from the selected set."
  (let ((max--live-profile max--compose-profile))
    (max--cli-list
     '("stickers" "list")
     (lambda (sets)
       (max--editable-draft)
       (let ((max--live-profile max--compose-profile)
	     (set (max--choose-sticker-item "Набор стикеров: " sets)))
	 (max--cli-list
	  (list "stickers" "list" "--set" set)
	  (lambda (stickers)
	    (max--editable-draft)
	    (let* ((opts (copy-sequence max--compose-options))
		   (id (max--choose-sticker-item "Стикер: " stickers)))
	      (setq max--compose-options
		    (plist-put (plist-put (plist-put opts :kind nil) :files nil)
			       :sticker id))
	      (max--compose-header)))))))))

(defun max-compose-attachment (&optional choice)
  "Choose an attachment for the current MAX draft, or use CHOICE."
  (interactive)
  (max--editable-draft)
  (when (or (plist-get max--compose-options :poll)
	    (plist-get max--compose-options :forward))
    (user-error "Этот черновик отправляется отдельным сообщением"))
  (let* ((opts (copy-sequence max--compose-options))
	 (choice (or choice (completing-read "Вложение: "
					     '("Фото (добавить)" "Видео или файл" "Как файл"
					       "Голосовое Ogg Opus" "Стикер из набора" "Стикер по ID"
					       "Убрать вложения")
					     nil t)))
	 (kind (pcase choice
		 ("Фото (добавить)" 'photo)
		 ("Видео или файл" 'file)
		 ("Как файл" 'as-file)
		 ("Голосовое Ogg Opus" 'voice)))
	 (files (when kind
		  (let ((file (expand-file-name (read-file-name "Файл: " nil nil t))))
		    (unless (and (file-regular-p file) (not (file-remote-p file)))
		      (user-error "Выбери локальный файл"))
		    (if (and (eq kind 'photo) (eq (plist-get opts :kind) 'photo))
			(append (plist-get opts :files) (list file))
		      (list file)))))
	 (sticker (when (equal choice "Стикер по ID")
		    (let ((id (read-string "ID стикера: ")))
		      (unless (string-match-p (rx string-start (+ digit) string-end) id)
			(user-error "Введи числовой ID стикера"))
		      id))))
    (if (equal choice "Стикер из набора")
	(max--choose-sticker)
      (setq max--compose-options
	    (plist-put (plist-put (plist-put opts :kind kind) :files files) :sticker sticker))
      (max--compose-header))))

(defun max-compose-delivery (&optional choice)
  "Set a formatting or delivery option for the current MAX draft, or use CHOICE."
  (interactive)
  (max--editable-draft)
  (let* ((opts (copy-sequence max--compose-options))
	 (poll (plist-get opts :poll))
	 (ordinary (not (or poll (plist-get opts :forward))))
	 (choice (or choice (completing-read
			     "Параметр: "
			     (append '("Без уведомления")
				     (when ordinary '("Разметка MAX" "Время отправки"))
				     (when poll '("Несколько ответов" "Анонимный опрос" "Разрешить переголосовать")))
			     nil t)))
	 (key (pcase choice
		("Без уведомления" :silent)
		("Разметка MAX" :markdown)
		("Время отправки" :at)
		("Несколько ответов" :multiple)
		("Анонимный опрос" :anonymous)
		("Разрешить переголосовать" :revote)))
	 (value (if (eq key :at)
		    (let ((time (string-trim
				 (read-string "Время (например, 2h, пусто — сразу): "
					      (plist-get opts :at)))))
		      (unless (string-empty-p time) time))
		  (not (plist-get opts key)))))
    (when (and value (or (and (eq key :at) (plist-get opts :silent))
			 (and (eq key :silent) (plist-get opts :at))))
      (user-error "Отложенное сообщение нельзя отправить без уведомления"))
    (setq max--compose-options (plist-put opts key value))
    (max--compose-header)
    (message "MAX: %s %s" choice (if value "включено" "выключено"))))

(defun max--send-plan (body id opts)
  "Build (COMMAND ARGUMENTS INPUT) for BODY to chat ID with OPTS."
  (let* ((forward (plist-get opts :forward))
	 (poll (plist-get opts :poll))
	 (files (plist-get opts :files))
	 (kind (plist-get opts :kind))
	 (sticker (plist-get opts :sticker))
	 (reply (plist-get opts :reply))
	 (at (plist-get opts :at))
	 (silent (when (plist-get opts :silent) '("--silent"))))
    (cond
     (forward
      (unless (string-blank-p body)
	(user-error "Пересылка отправляется без дополнительного текста"))
      (list '("messages" "forward")
	    (append silent (list (concat "--to=" id) "--") forward)))
     (poll
      (let ((lines (split-string body "\n" t "[[:space:]]+")))
	(unless (>= (length lines) 3)
	  (user-error "Введи вопрос и хотя бы два варианта, каждый на своей строке"))
	(list '("polls" "create")
	      (append silent
		      (when (plist-get opts :multiple) '("--multiple"))
		      (when (plist-get opts :anonymous) '("--anonymous"))
		      (when (plist-get opts :revote) '("--revote"))
		      (list "--" id) lines))))
     (t
      (when (and (string-blank-p body) (not (or files sticker)))
	(user-error "Напиши сообщение или добавь вложение"))
      (when (and (or sticker (eq kind 'voice)) (not (string-blank-p body)))
	(user-error "Стикер и голосовое отправляются без текста"))
      (dolist (file files)
	(unless (file-readable-p file) (user-error "Файл недоступен: %s" file)))
      (list '("messages" "send")
	    (append silent
		    (when reply (list (concat "--reply-to=" reply)))
		    (when at (list "--at-time" at))
		    (when (and (plist-get opts :markdown) (not (or sticker (eq kind 'voice))))
		      '("--md"))
		    (when sticker (list "--sticker" sticker))
		    (when (eq kind 'as-file) '("--as-file"))
		    (mapcar (lambda (file)
			      (concat (pcase kind
					('photo "--photo=")
					('voice "--voice=")
					(_ "--file="))
				      file))
			    files)
		    (list "--" id)
		    ;; WireCat reads stdin only for text-only messages.
		    (when (and files (not (eq kind 'voice))) (list body)))
	    (unless (or files sticker) body))))))

(defun max--send-finished (process draft profile id errors scheduled)
  "Update DRAFT and refresh chat ID in PROFILE after PROCESS finishes.
Read WireCat's error from ERRORS if sending failed."
  (let ((sent (and (eq (process-status process) 'exit)
                   (zerop (process-exit-status process))))
        (failure (with-current-buffer errors
                   (goto-char (point-min))
                   (ignore-errors (gethash "error" (json-parse-buffer))))))
    (kill-buffer errors)
    (when (buffer-live-p draft)
      (with-current-buffer draft
        (when (eq process max--compose-send-process)
          (setq max--compose-send-process nil
                buffer-read-only nil)
          (when sent
	    (let ((opts max--compose-options))
	      (save-restriction
		(widen)
		(erase-buffer))
	      (set-buffer-modified-p nil)
	      (if (plist-get opts :forward)
		  (kill-buffer draft)
		(setq max--compose-attempt nil
		      max--compose-options
		      (cond ((plist-get opts :poll) '(:poll t))
			    ((plist-get opts :reply)
			     (list :reply (plist-get opts :reply)))))
		(max--compose-header)))))))
    (if sent
        (progn
          (max--refresh-live-buffers profile (list id))
	  (message (if scheduled "MAX: сообщение запланировано"
		     "MAX: сообщение отправлено")))
      (let ((detail (and (hash-table-p failure)
                         (or (gethash "message" failure) (gethash "reason" failure)))))
	(message "MAX: отправка не подтверждена. %s%s"
		 (if scheduled "Проверь отложенные сообщения в MAX перед повтором."
		   "Проверь чат перед повтором.")
                 (if (stringp detail)
                     (concat " " (truncate-string-to-width
                                  (replace-regexp-in-string "[[:cntrl:]]+" " " detail)
                                  180))
                   ""))))))

(defun max-send-message ()
  "Send the current MAX draft to the conversation shown in its header."
  (interactive)
  (max--editable-draft)
  (let* ((body (save-restriction
		 (widen)
		 (buffer-substring-no-properties (point-min) (point-max))))
         (draft (current-buffer))
         (profile max--compose-profile)
	 (id max--compose-chat-id)
	 (opts max--compose-options)
	 (scheduled (plist-get opts :at))
	 (plan (max--send-plan body id opts))
	 (program (or (executable-find max-cli-program)
		      (user-error "WireCat MAX CLI не найден: %s" max-cli-program)))
	 (operation-id
	  (unless scheduled
	    (max--send-operation-id
	     (cons plan (mapcar (lambda (file)
				  (let ((attrs (file-attributes file)))
				    (list (file-attribute-modification-time attrs)
					  (file-attribute-size attrs))))
				(plist-get opts :files))))))
	 (errors (generate-new-buffer " *max-send-errors*")))
    (condition-case err
	(progn
	  (setq max--compose-send-process
		(make-process
		 :name "max-send" :buffer nil :stderr errors :noquery t
		 :connection-type 'pipe :coding 'utf-8-unix
		 :command (append (list program profile) (car plan)
				  '("--json" "--no-input" "--no-record")
				  (when operation-id (list "--operation-id" operation-id))
				  (cadr plan))
		 :sentinel (lambda (process _event)
			     (when (memq (process-status process) '(exit signal failed))
			       (max--send-finished process draft profile id errors scheduled)))))
	  (setq buffer-read-only t)
	  (when (nth 2 plan)
	    (process-send-string max--compose-send-process (nth 2 plan)))
	  (process-send-eof max--compose-send-process)
	  (message "MAX: сообщение отправляется…"))
      (error
       (unless max--compose-send-process (kill-buffer errors))
       (signal (car err) (cdr err))))))

(defvar-local max--sticker-download nil)

(defun max--sticker-ranges (function)
  "Call FUNCTION with the bounds and URL of each sticker in this buffer."
  (let ((start (point-min)))
    (while (< start (point-max))
      (let ((end (next-single-property-change start 'max-sticker-url nil (point-max)))
            (url (get-text-property start 'max-sticker-url)))
        (when url (funcall function start end url))
        (setq start end)))))

(defun max--load-next-sticker ()
  "Start loading the next sticker from the MAX image server."
  (when (and (display-images-p) (not max--sticker-download))
    (when-let* ((curl (executable-find "curl")))
      (let (urls)
        (max--sticker-ranges (lambda (_start _end url) (push url urls)))
        (setq max--sticker-images
              (seq-filter (lambda (item) (member (car item) urls)) max--sticker-images))
        (when-let* ((url (seq-find (lambda (candidate)
                                    (and (string-prefix-p "https://i.oneme.ru/" candidate)
                                         (not (assoc candidate max--sticker-images))))
                                  urls)))
          (max--download-sticker curl url nil))))))

(defun max--open-sticker (button)
  "Retry or manually load the sticker at BUTTON."
  (unless (display-images-p)
    (user-error "Для просмотра стикеров нужен графический Emacs"))
  (when max--sticker-download
    (user-error "Подожди, пока загрузится текущий стикер"))
  (max--download-sticker (or (executable-find "curl") (user-error "Нужен curl"))
                         (button-get button 'max-sticker-url) t))

(defun max--sticker-download-finished (process chat output url manual)
  "Apply PROCESS output for URL in CHAT.  Report failures for MANUAL requests."
  (unwind-protect
      (when (buffer-live-p chat)
        (let ((result
               (condition-case err
                   (progn
                     (unless (and (eq (process-status process) 'exit)
                                  (zerop (process-exit-status process)))
                       (error "curl завершился с кодом %s" (process-exit-status process)))
                     (with-current-buffer output
                       (let* ((bytes (buffer-string))
                              (type (image-type-from-data bytes)))
                         (unless (and (memq type '(png gif jpeg webp))
                                      (image-type-available-p type))
                           (error "Emacs не распознал поддерживаемую картинку (%s байт)"
                                  (length bytes)))
                         (or (create-image bytes type t :max-width 160 :max-height 160)
                             (error "Emacs не смог создать изображение %s" type)))))
                 (error (error-message-string err)))))
          (with-current-buffer chat
            (when (eq process max--sticker-download)
              (setq max--sticker-download nil)
              (setf (alist-get url max--sticker-images nil nil #'equal) result)
              (let ((inhibit-read-only t))
                (max--sticker-ranges
                 (lambda (start end current-url)
                   (when (equal current-url url)
                     (if (stringp result)
                         (put-text-property start end 'help-echo result)
                       (put-text-property start end 'display result))))))
              (when (and manual (stringp result))
                (message "MAX: %s" result))
              (max--load-next-sticker)))))
    (kill-buffer output)))

(defun max--download-sticker (curl url manual)
  "Download the sticker at URL using CURL.  MANUAL marks an explicit request."
  (let ((chat (current-buffer))
        (output (generate-new-buffer " *max-sticker*")))
    (with-current-buffer output (set-buffer-multibyte nil))
    (condition-case err
        (setq max--sticker-download
              (make-process
               :name "max-sticker" :buffer output :noquery t
               :coding 'binary :connection-type 'pipe
               :command (list curl "-q" "--silent" "--fail" "--location" "--max-redirs" "3"
                              "--max-time" "15" "--max-filesize" "4194304"
                              "--proto" "=https" "--proto-redir" "=https" "--" url)
               :sentinel
               (lambda (process _event)
                 (when (memq (process-status process) '(exit signal failed))
                   (max--sticker-download-finished process chat output url manual)))))
      (error
       (kill-buffer output)
       (if manual (signal (car err) (cdr err))
         (message "MAX: %s" (error-message-string err)))))))

(defun max--web-url-p (url)
  "Return non-nil if URL is an HTTP or HTTPS address."
  (and (stringp url) (string-match-p (rx string-start (or "http://" "https://")
                                         (+ (not (any space cntrl))) string-end) url)))

(defun max--link-text (label url)
  "Make LABEL open URL in the browser."
  (propertize (if (and (stringp label) (not (string-empty-p label))) label url)
              'max-link-url url 'button t 'category 'default-button
              'keymap button-map 'face 'link 'mouse-face 'highlight
              'follow-link t 'help-echo url
              'action (lambda (button) (browse-url (button-get button 'max-link-url)))))

(defun max--linkify (text)
  "Make web addresses in TEXT clickable, retaining surrounding punctuation."
  (let ((result (copy-sequence text)) (start 0))
    (while (string-match goto-address-url-regexp text start)
      (let* ((begin (match-beginning 0))
             (end (match-end 0))
             (url (substring text begin end)))
        (setq start end)
        (when (max--web-url-p url)
          (while (and (string-suffix-p ")" url)
                      (> (seq-count (lambda (ch) (= ch ?\))) url)
                         (seq-count (lambda (ch) (= ch ?\()) url)))
            (setq url (substring url 0 -1)))
          (add-text-properties begin (+ begin (length url))
                               (text-properties-at 0 (max--link-text url url)) result))))
    result))

(defun max--sticker-text (attachment)
  "Format a sticker ATTACHMENT for a chat buffer."
  (let ((url (gethash "url" attachment)))
    (if (and (stringp url) (string-prefix-p "https://" url))
        (let ((label (propertize "[Стикер]" 'max-sticker-url url
                                 'button t 'category 'default-button
                                 'keymap button-map 'mouse-face 'highlight
                                 'action #'max--open-sticker
                                 'follow-link t 'help-echo "Показать стикер")))
          (when-let* ((image (cdr (assoc url max--sticker-images))))
            (put-text-property 0 (length label)
                               (if (stringp image) 'help-echo 'display) image label))
          label)
      "[Стикер]")))

(defun max--message-body (item)
  "Format message text, shared links, keyboard links and stickers in ITEM."
  (let* ((text (gethash "text" item))
         (parts (when (and (stringp text) (not (string-empty-p text)))
                  (list (max--linkify text))))
         (inline-urls (let ((start 0) (body (car parts)) urls)
                        (while (< start (length body))
                          (push (get-text-property start 'max-link-url body) urls)
                          (setq start (next-property-change start body (length body))))
                        urls)))
    (seq-doseq (attachment (gethash "attachments" item))
      (pcase (gethash "kind" attachment)
        ("sticker" (push (max--sticker-text attachment) parts))
        ((or "share" "link")
         (let ((url (gethash "url" attachment)))
           (when (and (max--web-url-p url)
                      (not (member url inline-urls)))
             (push (max--link-text (gethash "title" attachment) url) parts))))
        ("inline_keyboard"
         (seq-doseq (row (gethash "buttons" attachment))
           (seq-doseq (button row)
             (let ((url (gethash "url" button)))
               (when (and (equal (gethash "kind" button) "link") (max--web-url-p url))
                 (push (max--link-text (gethash "text" button) url) parts))))))))
    (if parts (mapconcat #'identity (nreverse parts) " ") "[Сообщение без текста]")))

(defun max--copy-chat-properties (source)
  "Synchronize generated text properties even when SOURCE has the same text."
  (let ((target (current-buffer)))
    (with-current-buffer source
      (let ((start (point-min)))
        (while (< start (point-max))
          (let ((end (next-property-change start nil (point-max)))
                (properties (text-properties-at start)))
            (with-current-buffer target
              (set-text-properties start end properties))
            (setq start end)))))))

(defun max--avatar (name id files)
  "Return an avatar for NAME using the local image for ID from FILES if present."
  (let* ((id (and id (format "%s" id)))
	 (file (and (display-images-p) (cdr (assoc id files))))
	 (image (when (and file (not (file-remote-p file)) (file-regular-p file))
		  (ignore-errors
		    (create-image (expand-file-name file) nil nil
				  :max-width 24 :max-height 24 :ascent 'center))))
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

(defun max--render-chat (title messages &optional ids sender-ids)
  "Display TITLE and MESSAGES with optional message IDS and SENDER-IDS."
  (let ((target (current-buffer))
        (initial (zerop (buffer-size))))
    (with-temp-buffer
      (insert (propertize title 'face 'bold) "\n\n")
      (dolist (message messages)
	(let ((start (point))
	      (id (pop ids)))
	  (insert (max--avatar (car message) (pop sender-ids) max-sender-avatar-files) " "
		  (propertize (car message) 'face 'bold)
		  ": " (cdr message) "\n")
	  (when id (put-text-property start (point) 'max-message-id (format "%s" id)))))
      (let ((source (current-buffer)))
        (with-current-buffer target
          (let ((inhibit-read-only t))
            (with-suppressed-warnings ((obsolete replace-buffer-contents))
              (replace-buffer-contents source 0.05))
            (max--copy-chat-properties source)
	    (cond
	     (max--jump-to-chat-end
	      (setq max--jump-to-chat-end nil)
	      (goto-char (point-max))
	      (dolist (window (get-buffer-window-list target nil t))
		(set-window-point window (point-max))))
	     (initial (goto-char (point-min))))))))
    (max--load-next-sticker)))

(defun max--print-chat-list ()
  "Display chat entries that match the current search."
  (unless (equal tabulated-list-format max--chat-list-format)
    (setq tabulated-list-format max--chat-list-format)
    (tabulated-list-init-header))
  (let ((pattern (regexp-quote max--chat-filter))
	(case-fold-search t))
    (setq tabulated-list-entries
	  (cl-loop for (id columns) in max--chat-entries
		   for title = (aref columns 0)
		   when (or (string-match-p pattern id) (string-match-p pattern title))
		   collect (list id (vconcat (list (max--avatar title id max-chat-avatar-files))
					     columns))))
    (setq mode-line-process
	  (unless (string-empty-p max--chat-filter)
	    (format " [фильтр: %s]" (replace-regexp-in-string "%" "%%" max--chat-filter))))
    (tabulated-list-print t)
    (when (and max--chat-entries (null tabulated-list-entries))
      (message "MAX: нет подходящих чатов"))))

(defun max-search-chats (query)
  "Filter chats by the literal text QUERY in their titles or IDs."
  (interactive (list (read-string "Поиск чатов (пусто — все): " max--chat-filter)))
  (setq max--chat-filter (string-trim query))
  (max--print-chat-list))

(defun max--refresh-chat-list ()
  "Request the list of conversations for the buffer's WireCat profile."
  (max--cli-list
   '("chats" "list" "--all")
   (lambda (items)
     (setq max--chat-entries
           (mapcar (lambda (chat)
                     (let ((id (format "%s" (gethash "id" chat)))
                           (title (gethash "title" chat))
			   (unread (gethash "unread_count" chat))
			   (muted (gethash "muted" chat)))
                       (list id (vector (if (stringp title) title id)
					(if (numberp unread) (number-to-string unread) "—")
					(pcase muted
					  ('t "Выключены")
					  (':false "Включены")
					  (_ "—"))))))
                   items))
     (max--print-chat-list)
     (unless items (message "MAX: список диалогов пуст")))))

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
     '("contacts" "list" "--all" "--no-input" "--no-record")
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
	     (setq tabulated-list-entries (nreverse entries))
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
       (append (list "chats" command "--no-input" "--no-record")
	       (when confirm '("--allow-dangerous"))
	       (list "--" id))
       (lambda (_response)
	 (when confirm
	   (setq max--chat-entries (assoc-delete-all id max--chat-entries))
	   (max--print-chat-list))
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

(defun max--refresh-messages (id title)
  "Request the latest messages in conversation ID with TITLE, oldest first."
  (max--cli-list
   (list "messages" "list" id "--limit" (number-to-string max-chat-history-limit))
   (lambda (items)
     (max--render-chat
      title
      (mapcar (lambda (item)
                (cons (if (eq (gethash "sender_is_me" item) t)
                          max-self-display-name
                        (or (gethash "sender_name" item) "—"))
                      (max--message-body item)))
	      items)
      (mapcar (lambda (item) (gethash "id" item)) items)
      (mapcar (lambda (item) (gethash "sender_id" item)) items)))))

(defun max-open-chat ()
  "Open the conversation at point."
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (profile max--live-profile)
	 (title (and id (aref (cadr (assoc id max--chat-entries)) 0))))
    (unless id
      (user-error "Выбери чат в списке"))
    (let ((buffer (get-buffer-create
                   (if profile (format "*MAX %s: %s*" profile id)
                     (format "*MAX: %s*" id)))))
      (with-current-buffer buffer
        (unless (derived-mode-p 'max-chat-mode)
          (max-chat-mode)
          (max--render-chat title nil))
        (setq max--live-profile profile
              max--chat-id (and profile id)
              max--chat-title title
	      max--jump-to-chat-end t
              max--refresh-function
              (if profile (lambda () (max--refresh-messages id title))
                (lambda ()
                  (max--render-chat title (nthcdr 3 (assoc id max--demo-chats))))))
        (max-refresh)
        (when profile (max--enable-watch)))
      (pop-to-buffer buffer)
      (goto-char (point-max)))))

;;;###autoload
(defun max-live-chats ()
  "Open conversations from the configured WireCat profile."
  (interactive)
  (let ((buffer (get-buffer-create (format "*MAX %s*" max-cli-profile))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'max-chat-list-mode)
        (max-chat-list-mode))
      (setq max--live-profile max-cli-profile
            max--refresh-function #'max--refresh-chat-list)
      (max-refresh)
      (max--enable-watch))
    (pop-to-buffer buffer)))

;;;###autoload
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
				    (number-to-string (nth 2 chat)) "—")))
                    max--demo-chats))
      (max--print-chat-list))
    (pop-to-buffer buffer)))

(transient-define-prefix max-chat-list-menu ()
  "Show MAX chat list commands."
  [["Диалоги"
    ("RET" "Открыть чат" max-open-chat)
    ("/" "Фильтр чатов" max-search-chats)
    ("g" "Обновить список" max-refresh)
    ("q" "Закрыть окно" quit-window)]
   ["Управление" :if-non-nil max--live-profile
    ("C" "Найти контакт" max-search-contacts)
    ("R" "Отметить прочитанным" max-mark-chat-read)
    ("M" "Выключить уведомления" max-mute-chat)
    ("U" "Включить уведомления" max-unmute-chat)
    ("D" "Удалить чат" max-delete-chat)]])

(transient-define-prefix max-chat-menu ()
			 "Show commands for the current MAX conversation."
			 [["Сообщения"
			   ("m" "Написать" max-compose-message)
			   ("r" "Ответить" max-reply-message)
			   ("f" "Переслать" max-forward-message)
			   ("P" "Создать опрос" max-compose-poll)]
			  ["Чат"
			   ("g" "Обновить историю" max-refresh)
			   ("q" "Закрыть окно" quit-window)]])

(defun max--compose-can-attach-p ()
  "Return non-nil if the current draft supports attachments."
  (not (or (plist-get max--compose-options :poll)
	   (plist-get max--compose-options :forward))))

(defun max--compose-poll-p ()
  "Return non-nil if the current draft is a poll."
  (plist-get max--compose-options :poll))

(transient-define-prefix max-attachment-menu ()
			 "Choose an attachment for the current MAX draft."
			 [["Вложения"
			   ("p" "Добавить фото" (lambda () (interactive)
						  (max-compose-attachment "Фото (добавить)")))
			   ("f" "Видео или файл" (lambda () (interactive)
						   (max-compose-attachment "Видео или файл")))
			   ("F" "Отправить файлом" (lambda () (interactive)
						     (max-compose-attachment "Как файл")))
			   ("v" "Голосовое Ogg Opus" (lambda () (interactive)
						       (max-compose-attachment "Голосовое Ogg Opus")))
			   ("s" "Стикер из набора" (lambda () (interactive)
						     (max-compose-attachment "Стикер из набора")))
			   ("i" "Стикер по ID" (lambda () (interactive)
						 (max-compose-attachment "Стикер по ID")))
			   ("x" "Убрать вложения" (lambda () (interactive)
						    (max-compose-attachment "Убрать вложения")))]])

(transient-define-prefix max-delivery-menu ()
			 "Set formatting and delivery options for the current MAX draft."
			 [["Отправка"
			   ("s" "Без уведомления" (lambda () (interactive)
						    (max-compose-delivery "Без уведомления")))
			   ("m" "Разметка MAX" (lambda () (interactive)
						 (max-compose-delivery "Разметка MAX"))
			    :if max--compose-can-attach-p)
			   ("t" "Время отправки" (lambda () (interactive)
						   (max-compose-delivery "Время отправки"))
			    :if max--compose-can-attach-p)]
			  ["Опрос" :if max--compose-poll-p
			   ("M" "Несколько ответов" (lambda () (interactive)
						      (max-compose-delivery "Несколько ответов")))
			   ("A" "Анонимный опрос" (lambda () (interactive)
						    (max-compose-delivery "Анонимный опрос")))
			   ("R" "Разрешить переголосовать" (lambda () (interactive)
							     (max-compose-delivery "Разрешить переголосовать")))]])

(transient-define-prefix max-compose-menu ()
			 "Show commands for the current MAX draft."
			 [["Черновик"
			   ("a" "Вложения" max-attachment-menu :if max--compose-can-attach-p)
			   ("o" "Параметры отправки" max-delivery-menu)
			   ("C-c C-c" "Отправить" max-send-message)
			   ("C-c C-k" "Свернуть" quit-window)]])

(define-key max-chat-list-mode-map (kbd "/") #'max-search-chats)
(define-key max-chat-list-mode-map (kbd "C") #'max-search-contacts)
(define-key max-chat-list-mode-map (kbd "R") #'max-mark-chat-read)
(define-key max-chat-list-mode-map (kbd "M") #'max-mute-chat)
(define-key max-chat-list-mode-map (kbd "U") #'max-unmute-chat)
(define-key max-chat-list-mode-map (kbd "D") #'max-delete-chat)
(define-key max-chat-list-mode-map (kbd "?") #'max-chat-list-menu)
(define-key max-chat-mode-map (kbd "?") #'max-chat-menu)
(define-key max-compose-mode-map (kbd "C-c ?") #'max-compose-menu)
(define-key max-compose-mode-map (kbd "C-c C-a") #'max-attachment-menu)
(define-key max-compose-mode-map (kbd "C-c C-o") #'max-delivery-menu)

(provide 'max)
;;; max.el ends here
