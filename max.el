;;; max.el --- Browse MAX conversations in Emacs -*- lexical-binding: t; -*-

;; Version: 0.4.4
;; Package-Requires: ((emacs "27.1"))
;; Keywords: comm

;;; Commentary:

;; Run M-x max-chats to browse the demonstration conversations.

;;; Code:

(require 'button)
(require 'json)
(require 'notifications nil t)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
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

(defcustom max-self-display-name "Вы"
  "Name shown next to your own messages in MAX chat buffers."
  :type 'string)

(defcustom max-notify-new-messages t
  "Whether incoming messages produce a desktop or Emacs notification."
  :type 'boolean)

(defvar max--watchers (make-hash-table :test #'equal)
  "Active watch processes or reconnect timers, keyed by profile.")

(defvar-local max--live-profile nil)
(defvar-local max--chat-id nil)
(defvar-local max--chat-title nil)
(defvar-local max--refresh-queued nil)
(defvar-local max--refresh-function nil)
(defvar-local max--pending-request nil)

(defun max--cli-list (arguments callback)
  "Run WireCat with ARGUMENTS and pass the result items to CALLBACK."
  (unless (process-live-p max--pending-request)
    (let ((program (or (executable-find max-cli-program)
                       (user-error "WireCat MAX CLI не найден: %s" max-cli-program)))
          (target (current-buffer))
          (output (generate-new-buffer " *max-cli-output*"))
          (errors (generate-new-buffer " *max-cli-errors*")))
      (condition-case err
          (setq max--pending-request
                (make-process
                 :name "max-cli"
                 :command (append (list program max--live-profile)
                                  arguments '("--json"))
                 :buffer output :stderr errors
                 :connection-type 'pipe :coding 'utf-8-unix :noquery t
                 :sentinel
                 (lambda (process _event)
                   (when (memq (process-status process) '(exit signal))
                     (unwind-protect
                         (when (buffer-live-p target)
                           (with-current-buffer target
                             (when (eq process max--pending-request)
                               (setq max--pending-request nil)
                               (condition-case err
                                   (if (zerop (process-exit-status process))
                                       (let* ((response
                                               (with-current-buffer output
                                                 (goto-char (point-min))
                                                 (json-parse-buffer :null-object nil)))
                                              (items (and (hash-table-p response)
                                                          (gethash "items" response))))
                                         (unless (vectorp items)
                                           (error "Неожиданный формат ответа WireCat"))
                                         (funcall callback (append items nil)))
                                     (error "WireCat завершился с кодом %s. Проверь профиль командой max %s account show"
                                            (process-exit-status process) max--live-profile))
                                 (error (message "MAX: %s" (error-message-string err)))))))
                       (kill-buffer output)
                       (kill-buffer errors))
                     (when (buffer-live-p target)
                       (with-current-buffer target
                         (when max--refresh-queued
                           (setq max--refresh-queued nil)
                           (max-refresh))))))))
        (error
         (kill-buffer output)
         (kill-buffer errors)
         (signal (car err) (cdr err)))))))

(defun max-refresh ()
  "Refresh conversations or messages in the current MAX buffer."
  (interactive)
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
        (if (process-live-p max--pending-request)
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

(define-derived-mode max-chat-list-mode tabulated-list-mode "MAX Chats"
  "Browse MAX conversations."
  (setq tabulated-list-format [("Чат" 34 t) ("Непрочитанные" 15 nil)]
        tabulated-list-padding 2)
  (tabulated-list-init-header))

(defvar max-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'max-refresh)
    map)
  "Keymap for a MAX conversation.")

(define-key max-chat-mode-map (kbd "m") #'max-compose-message)

(define-derived-mode max-chat-mode special-mode "MAX Chat"
  "Read a MAX conversation.")

(defvar-local max--compose-profile nil)
(defvar-local max--compose-chat-id nil)
(defvar-local max--compose-send-process nil)
(defvar-local max--compose-attempt nil)
(defvar max--last-operation-id 0
  "Last numeric MAX operation ID generated by this Emacs.")

(defun max--send-operation-id (body)
  "Reuse the operation ID for BODY or mint a new one in milliseconds."
  (unless (and (equal body (car max--compose-attempt))
               (string-match-p (rx string-start (repeat 1 15 digit) string-end)
                               (cdr max--compose-attempt)))
    ;; WireCat accepts a decimal safe integer as the MAX message CID.
    (setq max--last-operation-id
          (max (floor (* 1000 (float-time))) (1+ max--last-operation-id))
          max--compose-attempt
          (cons body (number-to-string max--last-operation-id))))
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

(defun max-compose-message ()
  "Open the draft for the current conversation."
  (interactive)
  (unless (and (derived-mode-p 'max-chat-mode) max--live-profile max--chat-id)
    (user-error "Открой реальный чат MAX"))
  (let ((profile max--live-profile)
        (id max--chat-id)
        (title max--chat-title)
        (draft (get-buffer-create (format "*MAX черновик %s: %s*"
                                          max--live-profile max--chat-id))))
    (with-current-buffer draft
      (unless (derived-mode-p 'max-compose-mode)
        (max-compose-mode)
        (setq max--compose-profile profile
              max--compose-chat-id id))
      (setq header-line-format
            (list "Кому: " (replace-regexp-in-string "%" "%%" (or title id))
                  "    C-c C-c отправить    C-c C-k свернуть")))
    (pop-to-buffer draft)))

(defun max--send-finished (process draft profile id errors)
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
            (setq max--compose-attempt nil)
            (erase-buffer)
            (set-buffer-modified-p nil)))))
    (if sent
        (progn
          (max--refresh-live-buffers profile (list id))
          (message "MAX: сообщение отправлено"))
      (let ((detail (and (hash-table-p failure)
                         (or (gethash "message" failure) (gethash "reason" failure)))))
        (message "MAX: отправка не подтверждена. Проверь чат перед повтором.%s"
                 (if (stringp detail)
                     (concat " " (truncate-string-to-width
                                  (replace-regexp-in-string "[[:cntrl:]]+" " " detail)
                                  180))
                   ""))))))

(defun max-send-message ()
  "Send the current MAX draft to the conversation shown in its header."
  (interactive)
  (unless (and (derived-mode-p 'max-compose-mode)
               max--compose-profile max--compose-chat-id)
    (user-error "Открой черновик из чата MAX"))
  (when (process-live-p max--compose-send-process)
    (user-error "Сообщение уже отправляется"))
  (let* ((body (buffer-substring-no-properties (point-min) (point-max)))
         (draft (current-buffer))
         (profile max--compose-profile)
         (id max--compose-chat-id))
    (when (string-blank-p body)
      (user-error "Напиши сообщение перед отправкой"))
    (let ((program (or (executable-find max-cli-program)
                       (user-error "WireCat MAX CLI не найден: %s" max-cli-program)))
          (errors (generate-new-buffer " *max-send-errors*")))
      (condition-case err
          (progn
            (setq max--compose-send-process
                  (make-process
                   :name "max-send" :buffer nil :stderr errors :noquery t
                   :connection-type 'pipe :coding 'utf-8-unix
                   :command (list program profile "messages" "send" "--json"
                                  "--no-input" "--no-record" "--operation-id"
                                  (max--send-operation-id body) "--" id)
                   :sentinel (lambda (process _event)
                               (when (memq (process-status process) '(exit signal failed))
                                 (max--send-finished process draft profile id errors)))))
            (setq buffer-read-only t)
            (process-send-string max--compose-send-process body)
            (process-send-eof max--compose-send-process)
            (message "MAX: сообщение отправляется…"))
        (error
         (unless max--compose-send-process (kill-buffer errors))
         (signal (car err) (cdr err)))))))

(defvar-local max--sticker-images nil
  "Sticker images or failed attempts for the current chat history.")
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
        (let ((image
               (when (and (eq (process-status process) 'exit)
                          (zerop (process-exit-status process)))
                 (with-current-buffer output
                   (let* ((bytes (buffer-string))
                          (type (image-type-from-data bytes)))
                     (when (memq type '(png gif jpeg webp))
                       (ignore-errors
                         (create-image bytes type t :max-width 160 :max-height 160))))))))
          (with-current-buffer chat
            (when (eq process max--sticker-download)
              (setq max--sticker-download nil)
              (setf (alist-get url max--sticker-images nil nil #'equal) image)
              (when image
                (let ((inhibit-read-only t))
                  (max--sticker-ranges
                   (lambda (start end current-url)
                     (when (equal current-url url)
                       (put-text-property start end 'display image))))))
              (when (and manual (null image))
                (message "MAX: не удалось показать стикер (curl: %s)"
                         (process-exit-status process)))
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

(defun max--message-body (item)
  "Format the text and sticker attachments in ITEM."
  (let ((text (gethash "text" item))
        (stickers nil))
    (seq-doseq (attachment (gethash "attachments" item))
      (when (equal (gethash "kind" attachment) "sticker")
        (let ((url (gethash "url" attachment)))
          (push (if (and (stringp url) (string-prefix-p "https://" url))
                    (let ((label (propertize "[Стикер]" 'max-sticker-url url
                                             'button t 'category 'default-button
                                             'keymap button-map 'mouse-face 'highlight
                                             'action #'max--open-sticker
                                             'follow-link t 'help-echo "Показать стикер")))
                      (when-let* ((image (cdr (assoc url max--sticker-images))))
                        (put-text-property 0 (length label) 'display image label))
                      label)
                  "[Стикер]")
                stickers))))
    (if stickers
        (mapconcat #'identity
                   (append (unless (or (null text) (string-empty-p text)) (list text))
                           (nreverse stickers))
                   " ")
      (or text "[Сообщение без текста]"))))

(defun max--copy-sticker-buttons (source)
  "Synchronize sticker button properties in this chat with SOURCE."
  (remove-text-properties (point-min) (point-max)
                          '(max-sticker-url nil button nil category nil action nil keymap nil mouse-face nil
                            follow-link nil help-echo nil display nil))
  (let ((target (current-buffer)))
    (with-current-buffer source
      (max--sticker-ranges
       (lambda (start end _url)
         (let ((properties (text-properties-at start)))
           (with-current-buffer target
             (add-text-properties start end properties))))))))

(defun max--render-chat (title messages)
  "Display TITLE and MESSAGES in the current chat buffer."
  (let ((target (current-buffer))
        (initial (zerop (buffer-size))))
    (with-temp-buffer
      (insert (propertize title 'face 'bold) "\n\n")
      (dolist (message messages)
        (insert (propertize (car message) 'face 'bold)
                ": " (cdr message) "\n"))
      (let ((source (current-buffer)))
        (with-current-buffer target
          (let ((inhibit-read-only t))
            (with-suppressed-warnings ((obsolete replace-buffer-contents))
              (replace-buffer-contents source 0.05))
            (max--copy-sticker-buttons source)
            (when initial (goto-char (point-min)))))))
    (max--load-next-sticker)))

(defun max--refresh-chat-list ()
  "Request the list of conversations for the buffer's WireCat profile."
  (max--cli-list
   '("chats" "list" "--all")
   (lambda (items)
     (setq tabulated-list-entries
           (mapcar (lambda (chat)
                     (let ((id (format "%s" (gethash "id" chat)))
                           (title (gethash "title" chat))
                           (unread (gethash "unread_count" chat)))
                       (list id (vector (if (stringp title) title id)
                                        (if (numberp unread) (number-to-string unread) "—")))))
                   items))
     (tabulated-list-print t t)
     (unless items (message "MAX: список диалогов пуст")))))

(defun max--refresh-messages (id title)
  "Request the latest messages in conversation ID with TITLE."
  (max--cli-list
   (list "messages" "list" id "--limit" "50")
   (lambda (items)
     (max--render-chat
      title
      (mapcar (lambda (item)
                (cons (if (eq (gethash "sender_is_me" item) t)
                          max-self-display-name
                        (or (gethash "sender_name" item) "—"))
                      (max--message-body item)))
              (reverse items))))))

(defun max-open-chat ()
  "Open the conversation at point."
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (profile max--live-profile)
         (title (and id (aref (tabulated-list-get-entry) 0))))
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
              max--refresh-function
              (if profile (lambda () (max--refresh-messages id title))
                (lambda ()
                  (max--render-chat title (nthcdr 3 (assoc id max--demo-chats))))))
        (max-refresh)
        (when profile (max--enable-watch)))
      (pop-to-buffer buffer))))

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
      (setq max--refresh-function (lambda () (tabulated-list-print t))
            tabulated-list-entries
            (mapcar (lambda (chat)
                      (list (car chat)
                            (vector (nth 1 chat)
                                    (number-to-string (nth 2 chat)))))
                    max--demo-chats))
      (tabulated-list-print))
    (pop-to-buffer buffer)))

(provide 'max)
;;; max.el ends here
