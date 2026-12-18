;;; max-transient.el --- Key bindings and menus -*- lexical-binding: t; -*-

;;; Code:

(require 'max-root)
(require 'max-compose)
(require 'transient)

(transient-define-prefix max-chat-list-menu ()
			 "Show MAX chat list commands."
			 [["Диалоги"
			   ("RET" "Открыть чат" max-open-chat)
			   ("/" "Фильтр чатов" max-search-chats)
			   ("g" "Обновить список" max-refresh)
			   ("A" "Внешний вид" max-customize-appearance)
			   ("N" "Звук уведомлений" max-customize-notification-sound)
			   ("q" "Выйти из MAX" max-quit)]
			  ["Фильтры"
			   ("u" "Непрочитанные" max-show-unread)
			   ("G" "Группы" max-show-groups)
			   ("L" "Личные" max-show-personal)
			   ("a" "Показать все" max-show-all)]
			  ["Управление" :if-non-nil max--live-profile
			   ("S" "Поиск сообщений" max-search-all-messages)
			   ("C" "Найти контакт" max-search-contacts)
			   ("i" "О контакте" max-contact-info)
			   ("R" "Отметить прочитанным" max-mark-chat-read)
			   ("M" "Выключить уведомления" max-mute-chat)
			   ("U" "Включить уведомления" max-unmute-chat)
			   ("D" "Удалить чат" max-delete-chat)]])

(transient-define-prefix max-chat-menu ()
			 "Show commands for the current MAX conversation."
			 [["Сообщения" :if-non-nil max--live-profile
			   ("m" "Написать" max-compose-message)
			   ("r" "Ответить" max-reply-message)
			   ("f" "Переслать" max-forward-message)
			   ("P" "Опрос" max-compose-poll)
			   ("e" "Изменить" max-edit-message)
			   ("d" "Удалить у себя" max-delete-message)
			   ("D" "Удалить у всех" max-delete-for-everyone)]
			  ["Действия" :if-non-nil max--live-profile
			   ("+" "Реакция" max-add-reaction)
			   ("-" "Снять реакцию" max-remove-reaction)
			   ("v" "Открыть вложение" max-view-attachment)
			   ("w" "Сохранить файлы" max-save-attachments)
			   ("t" "Расшифровать" max-transcribe-voice)
			   ("s" "Поиск в чате" max-search-messages)
			   ("S" "Поиск везде" max-search-all-messages)]
			  ["Навигация"
			   ("i" "О контакте" max-contact-info :if-non-nil max--live-profile)
			   ("I" "О сообщении" max-message-info)
			   ("y" "Копировать" max-copy-message)
			   ("b" "Ранее" max-load-older :if-non-nil max--live-profile)
			   ("M->" "В конец" max-latest-messages)
			   ("g" "Обновить" max-refresh)
			   ("A" "Внешний вид" max-customize-appearance)
			   ("N" "Звук уведомлений" max-customize-notification-sound)
			   ("q" "Закрыть" quit-window)]])

(defun max--compose-delivery-p ()
  "Whether delivery settings apply to this draft."
  (not (plist-get max--compose-options :edit)))

(defun max--compose-can-attach-p ()
  "Return non-nil if the current draft supports attachments."
  (not (or (plist-get max--compose-options :edit)
	   (plist-get max--compose-options :poll)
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
			   ("o" "Параметры отправки" max-delivery-menu :if max--compose-delivery-p)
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

(define-key max-chat-mode-map (kbd "m") #'max-compose-message)
(define-key max-chat-mode-map (kbd "r") #'max-reply-message)
(define-key max-chat-mode-map (kbd "f") #'max-forward-message)
(define-key max-chat-mode-map (kbd "P") #'max-compose-poll)

(define-key max-contacts-mode-map (kbd "RET") #'max-open-contact)
(define-key max-search-mode-map (kbd "RET") #'max-open-search-hit)
(define-key max-chat-list-mode-map (kbd "u") #'max-show-unread)
(define-key max-chat-list-mode-map (kbd "G") #'max-show-groups)
(define-key max-chat-list-mode-map (kbd "L") #'max-show-personal)
(define-key max-chat-list-mode-map (kbd "a") #'max-show-all)
(define-key max-chat-list-mode-map (kbd "S") #'max-search-all-messages)
(define-key max-chat-mode-map (kbd "s") #'max-search-messages)
(define-key max-chat-mode-map (kbd "S") #'max-search-all-messages)
(define-key max-chat-mode-map (kbd "b") #'max-load-older)
(define-key max-chat-mode-map (kbd "M->") #'max-latest-messages)
(define-key max-chat-mode-map (kbd "v") #'max-view-attachment)
(define-key max-chat-mode-map (kbd "w") #'max-save-attachments)
(define-key max-chat-mode-map (kbd "t") #'max-transcribe-voice)
(define-key max-chat-mode-map (kbd "e") #'max-edit-message)
(define-key max-chat-mode-map (kbd "d") #'max-delete-message)
(define-key max-chat-mode-map (kbd "D") #'max-delete-for-everyone)
(define-key max-chat-mode-map (kbd "+") #'max-add-reaction)
(define-key max-chat-mode-map (kbd "-") #'max-remove-reaction)
(define-key max-chat-mode-map (kbd "y") #'max-copy-message)

(define-key max-chat-list-mode-map (kbd "i") #'max-contact-info)
(define-key max-contacts-mode-map (kbd "i") #'max-contact-info)
(define-key max-chat-mode-map (kbd "i") #'max-contact-info)
(define-key max-chat-mode-map (kbd "I") #'max-message-info)

(provide 'max-transient)
;;; max-transient.el ends here
