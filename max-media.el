;;; max-media.el --- Links, stickers and attachments -*- lexical-binding: t; -*-

;;; Code:

(require 'max-cli)
(require 'button)
(require 'browse-url)
(require 'goto-addr)

(defcustom max-photo-previews t
  "Automatically preview small photos from the MAX image host."
  :type 'boolean :group 'max)

(defcustom max-download-directory (expand-file-name "~/Downloads/")
  "Default directory offered for WireCat downloads."
  :type 'directory :group 'max)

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
  "Format the body and attachments of ITEM."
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
		 (push (max--link-text (gethash "text" button) url) parts))))))
	(_ (push (max--attachment-text attachment) parts))))
    (if parts (mapconcat #'identity (nreverse parts) " ") "[Сообщение без текста]")))

(defconst max--media-kinds '("photo" "video" "file" "voice"))

(defun max--attachment-label (att)
  "Make a compact label for ATT with its name and size when known."
  (let* ((kind (gethash "kind" att))
	 (contact (gethash "contact" att))
	 (name (or (gethash "name" att) (gethash "title" att)
		   (and contact (gethash "name" contact))))
	 (size (gethash "size" att))
	 (label (pcase kind
		  ("photo" "Фото") ("video" "Видео") ("voice" "Голосовое")
		  ("file" "Файл") ("poll" "Опрос") ("contact" "Контакт")
		  ("control" "Событие чата") ("sticker" "Стикер")
		  ((or "share" "link") "Ссылка") (_ (or kind "Вложение")))))
    (concat "[" label (when name (concat " · " (max--one-line name 70)))
	    (when (numberp size) (concat " · " (file-size-human-readable size))) "]")))

(defun max--snippet (item &optional width)
  "Return a short plain-text preview of ITEM up to WIDTH columns."
  (let ((text (or (gethash "text" item) (gethash "excerpt" item) ""))
	(attachments (gethash "attachments" item)))
    (max--one-line
     (cond ((not (string-blank-p text)) text)
	   ((> (length attachments) 0) (max--attachment-label (elt attachments 0)))
	   ((gethash "forwarded_from" item) "[Переслано]")
	   (t "[Без текста]")) width)))

(defun max--attachment-text (att)
  "Render ATT as a label or an actionable media button."
  (let ((kind (gethash "kind" att))
	(label (max--attachment-label att))
	(url (gethash "url" att)))
    (when (or (equal kind "poll") (member kind max--media-kinds))
      (add-text-properties
       0 (length label)
       (list 'button t 'category 'default-button 'max-attachment att
	     'face 'link 'keymap button-map 'mouse-face 'highlight 'follow-link t
	     'help-echo "RET — открыть, w — сохранить вложения"
	     'action (lambda (button)
		       (goto-char (button-start button))
		       (max-view-attachment))) label))
    ;; Reuse the size-limited, serial image queue and its buffer-local cache.
    (when (and max-photo-previews (equal kind "photo") (stringp url)
	       (string-prefix-p "https://i.oneme.ru/" url))
      (put-text-property 0 (length label) 'max-sticker-url url label)
      (let ((image (cdr (assoc url max--sticker-images))))
	(when (consp image) (put-text-property 0 (length label) 'display image label))))
    label))

(defun max--media-list (item)
  "List downloadable attachments in ITEM in their original order."
  (seq-filter (lambda (att) (member (gethash "kind" att) max--media-kinds))
	      (append (gethash "attachments" item) nil)))

(defun max--download (id directory callback)
  "Save all attachments of ID under DIRECTORY and pass files to CALLBACK."
  (max--require-live-chat)
  (when (file-remote-p directory) (user-error "Выбери локальную папку"))
  (max--cli-item
   (list "messages" "download" "--output-dir" (expand-file-name directory)
	 "--" max--chat-id id)
   (lambda (item)
     (let ((files (append (gethash "files" item) nil)))
       (unless files (user-error "Нет сохранённых файлов"))
       (when (eq :false (gethash "complete" item))
	 (user-error "Часть вложений не скачалась. Проверь %s" directory))
       (funcall callback files)))))

(defun max-save-attachments ()
  "Download all files of the current message to a local directory."
  (interactive)
  (max--require-live-chat)
  (unless (max--media-list (max--item-at-point)) (user-error "Нет файлов для загрузки"))
  (max--download (max--message-id-at-point)
		 (read-directory-name "Сохранить вложения в: " max-download-directory)
		 (lambda (files)
		   (message "MAX: сохранено %d · %s" (length files)
			    (file-name-directory (gethash "path" (car files)))))))

(define-derived-mode max-details-mode special-mode "MAX Details"
  "View MAX contact, message or attachment details.")

(defun max--show-details (title text)
  "Show TEXT read-only in a MAX buffer with TITLE."
  (let* ((profile (or max--live-profile max--result-profile))
	 (buffer (get-buffer-create (if profile (format "*MAX %s: %s*" profile title)
				      (format "*MAX: %s*" title)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
	(erase-buffer)
	(insert text)
	(goto-char (point-min))
	(max-details-mode)
	(setq max--result-profile profile)))
    (pop-to-buffer buffer)))

(defun max--poll-text (poll)
  "Render the question and vote counts in POLL."
  (concat (gethash "question" poll) (if (eq t (gethash "closed" poll)) " (закрыт)" "")
	  "\n\n"
	  (mapconcat (lambda (answer)
		       (format "%s %s — %s" (if (eq t (gethash "chosen" answer)) "✓" "•")
			       (gethash "text" answer) (gethash "voters" answer)))
		     (gethash "answers" poll) "\n")))

(defvar-local max--media-directory nil)

(defun max--clear-media ()
  "Remove this chat's temporary downloaded copies."
  (when (and max--media-directory (file-directory-p max--media-directory))
    (delete-directory max--media-directory t))
  (setq max--media-directory nil))

(defun max--media-temp-dir ()
  "Return a unique, private directory for this message's attachments."
  (unless max--media-directory
    (setq max--media-directory (make-temp-file "max-media-" t))
    (add-hook 'kill-buffer-hook #'max--clear-media nil t)
    (add-hook 'change-major-mode-hook #'max--clear-media nil t))
  (make-temp-file (expand-file-name "msg-" max--media-directory) t))

(defun max--view-file (file kind)
  "Show downloaded photo FILE or play media of KIND."
  (if (equal kind "photo")
      (let* ((type (image-type-from-file-header file))
	     (image (and (memq type '(png gif jpeg webp))
			 (create-image file type nil :max-width 900 :max-height 700))))
	(unless image (user-error "Не удалось показать фото. Сохрани его через w"))
	(max--show-details "фото" (propertize "[Фото]" 'display image)))
    (make-process :name "max-player" :noquery t :buffer nil
		  :command (append (list "mpv" "--no-config" "--no-ytdl" "--demuxer=lavf" "--demuxer-lavf-o=protocol_whitelist=file"
					 "--load-scripts=no" "--autoload-files=no")
				   (when (equal kind "voice") '("--no-video"))
				   (list "--" file))
		  :sentinel (lambda (proc _)
			      (when (and (eq (process-status proc) 'exit)
					 (/= 0 (process-exit-status proc)))
				(message "MAX: mpv не смог воспроизвести запись"))))))

(defun max-view-attachment ()
  "Open the attachment at point or choose one from the current message."
  (interactive)
  (max--require-live-chat)
  (max--available)
  (let* ((id (max--message-id-at-point))
	 (item (max--item-at-point))
	 (media (max--media-list item))
	 (all (seq-filter (lambda (att) (or (memq att media) (equal (gethash "kind" att) "poll")))
			  (append (gethash "attachments" item) nil)))
	 (choices (cl-loop for att in all for i from 1
			   collect (cons (format "%d. %s" i (max--attachment-label att)) att)))
	 (att (or (get-text-property (point) 'max-attachment)
		  (if (cdr all) (cdr (assoc (completing-read "Вложение: " choices nil t) choices))
		    (car all))))
	 (kind (and att (gethash "kind" att))))
    (cond
     ((null att) (user-error "Нет доступных вложений"))
     ((equal kind "poll")
      (max--cli-item (list "polls" "show" "--" max--chat-id id)
		     (lambda (poll) (max--show-details "опрос" (max--poll-text poll)))))
     ((equal kind "file") (max-save-attachments))
     (t
      (if (equal kind "photo")
	  (unless (display-images-p) (user-error "Нужен графический Emacs. Сохранить — w"))
	(unless (executable-find "mpv") (user-error "Нужен mpv. Сохранить — w")))
      (let ((dir (max--media-temp-dir))
	    (index (cl-position att media)))
	(max--download
	 id dir
	 (lambda (files)
	   (let* ((entry (nth index files))
		  (file (and entry (gethash "path" entry))))
	     (unless (and (= (length files) (length media))
			  (equal (gethash "kind" entry) kind)
			  file (file-regular-p file) (file-in-directory-p file dir))
	       (user-error "Не удалось сопоставить вложения. Сохрани их через w"))
	     (max--view-file file kind)))))))))

(defun max-transcribe-voice ()
  "Ask WireCat to transcribe a voice message with a local speech model."
  (interactive)
  (max--require-live-chat)
  (unless (seq-some (lambda (att) (equal "voice" (gethash "kind" att)))
		    (max--media-list (max--item-at-point)))
    (user-error "Выбери голосовое сообщение"))
  (max--cli-item (list "messages" "transcribe" "--" max--chat-id (max--message-id-at-point))
		 (lambda (item) (max--show-details "расшифровка" (gethash "text" item)))))

(provide 'max-media)
;;; max-media.el ends here
