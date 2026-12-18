;;; max-notifications.el --- Live MAX events and notifications -*- lexical-binding: t; -*-

;;; Code:

(require 'max-cli)
(require 'xml)
(require 'ring)

(require 'notifications nil t)

(defcustom max-notification-sound nil
  "Sound for new message notifications.
Nil keeps the desktop's default.  Use `silent' to request silence,
`bell' for the Emacs bell, or a local audio file.  Relative paths
are resolved under `user-emacs-directory'.  Preview with
`max-test-notification-sound'."
  :type '(choice (const :tag "Как в системе" nil)
		 (const :tag "Без звука" silent)
		 (const :tag "Сигнал Emacs" bell)
		 (file :tag "Звуковой файл" :must-match t))
  :group 'max)

(defvar max--sound-process nil
  "Current notification player, to avoid overlapping sounds.")

(defun max-customize-notification-sound ()
  "Choose the sound for incoming MAX messages."
  (interactive)
  (customize-option 'max-notification-sound))

(defun max--sound-command (name)
  "Return a local audio player command for sound file NAME."
  (let ((file (expand-file-name name user-emacs-directory)))
    (unless (and (not (file-remote-p file)) (file-regular-p file) (file-readable-p file))
      (user-error "Выбери доступный локальный звуковой файл"))
    (let ((player (seq-find #'executable-find '("mpv" "paplay" "pw-play" "afplay" "aplay"))))
      (unless player (user-error "Для звука нужен mpv, paplay, pw-play, afplay или aplay"))
      (if (equal player "mpv")
	  (list player "--no-config" "--no-video" "--no-ytdl" "--load-scripts=no"
		"--autoload-files=no" "--demuxer=lavf" "--demuxer-lavf-o=protocol_whitelist=file"
		"--" file)
	(list player file)))))

(defun max--play-notification-sound ()
  "Play the selected MAX sound without blocking the message stream."
  (pcase max-notification-sound
    ('bell (ding t))
    ((pred stringp)
     (unless (and max--sound-process (process-live-p max--sound-process))
       (setq max--sound-process
	     (make-process
	      :name "max-notification-sound" :buffer nil :noquery t :connection-type 'pipe
	      :command (max--sound-command max-notification-sound)
	      :sentinel (lambda (process _event)
			  (when (and (eq (process-status process) 'exit)
				     (not (zerop (process-exit-status process))))
			    (message "MAX: не удалось воспроизвести звук уведомления")))))))))

(defun max-test-notification-sound ()
  "Preview the selected MAX sound without sending a message."
  (interactive)
  (pcase max-notification-sound
    ('nil (message "MAX: звук определяют системные уведомления"))
    ('silent (message "MAX: звук отключён"))
    (_ (max--play-notification-sound))))

(defvar-local max--pending-notifications nil)
(defvar max--mutes (make-hash-table :test #'equal))
(defvar max--recent-events (make-hash-table :test #'equal))
(defvar max--read-marks (make-hash-table :test #'equal)
  "Per-profile tables of chat IDs and the latest read boundary per reader.")
(defvar max--watchers (make-hash-table :test #'equal)
  "Active watch processes or reconnect timers, keyed by profile.")

(defun max--notify (chat-title)
  "Show a notification for a new message in CHAT-TITLE."
  (let ((body (if chat-title (format "Новое сообщение · %s" chat-title)
		"Новое сообщение")))
    (condition-case err
	(max--play-notification-sound)
      (error (message "MAX: %s" (error-message-string err))))
    (unless (and (fboundp 'notifications-notify)
		 (ignore-errors
		   (notifications-notify :app-name "MAX" :title "MAX"
					 :body (xml-escape-string body)
					 :suppress-sound (and max-notification-sound t))))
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
      (remhash max--live-profile max--mutes)
      (remhash max--live-profile max--recent-events)
      (remhash max--live-profile max--read-marks)
      (cond ((timerp watch) (cancel-timer watch))
	    ((processp watch) (delete-process watch))))))

(defun max--enable-watch ()
  "Keep the shared watch process running while this buffer is live."
  (add-hook 'kill-buffer-hook #'max--release-watch nil t)
  (add-hook 'change-major-mode-hook #'max--release-watch nil t)
  (max--start-watch max--live-profile))

(defun max--set-mute (profile id muted &optional until)
  "Remember a chat mute for PROFILE and ID, optionally expiring at UNTIL."
  (let ((table (or (gethash profile max--mutes)
		   (puthash profile (make-hash-table :test #'equal) max--mutes))))
    (pcase muted
      ('t (puthash id (or (max--time until) t) table))
      (':false (remhash id table)))))

(defun max--muted-p (profile id)
  "Check the last known mute of ID for PROFILE."
  (when-let* ((table (gethash profile max--mutes))
	      (mute (gethash id table)))
    (or (eq t mute) (time-less-p nil mute))))

(defun max--duplicate-p (profile id mid)
  "Remember the last 512 message keys across reconnects for PROFILE."
  (when (and id mid)
    (let ((ring (or (gethash profile max--recent-events)
		    (puthash profile (make-ring 512) max--recent-events)))
	  (key (cons id mid)))
      (if (ring-member ring key) t
	(ring-insert ring key) nil))))

(defun max--flush-notifications (profile)
  "Check messages received before PROFILE's initial mute settings arrived."
  (dolist (entry (nreverse max--pending-notifications))
    (when (and max-notify-new-messages (not (max--muted-p profile (car entry))))
      (max--notify (cdr entry))))
  (setq max--pending-notifications nil))

(defun max--notify-incoming (profile id title)
  "Notify about ID with TITLE when PROFILE's mute settings permit."
  (let ((root (max--root-buffer profile)))
    (if (and root (not (gethash profile max--mutes))
	     (buffer-local-value 'max--pending-request root))
	(with-current-buffer root (push (cons id title) max--pending-notifications))
      (unless (max--muted-p profile id) (max--notify title)))))

(defun max--record-read (profile id data)
  "Keep the latest valid read boundary from DATA for chat ID of PROFILE.
The boundary is the time of a message, not the time it was opened."
  (when-let* ((user (gethash "user_id" data))
	      (time (max--time (gethash "up_to_time" data)))
	      (table (or (gethash profile max--read-marks)
			 (puthash profile (make-hash-table :test #'equal) max--read-marks))))
    (let* ((marks (gethash id table))
	   (key (format "%s" user))
	   (old (assoc key marks)))
      (when (and (not (string-empty-p key)) (or (not old) (time-less-p (cdr old) time)))
	(if old (setcdr old time)
	  (puthash id (cons (cons key time) marks) table))))))

(defun max--watch-record (process record)
  "Apply one JSONL RECORD from PROCESS and coalesce list refreshes."
  (when (and (hash-table-p record) (equal (gethash "type" record) "item")
	     (hash-table-p (gethash "data" record)))
    (let* ((data (gethash "data" record))
	   (profile (process-get process 'profile))
	   (event (gethash "event" data))
	   (item (gethash "message" data))
	   (chat (gethash "chat" data))
	   (id (or (gethash "chat_id" data)
		   (and item (gethash "chat_id" item)) (max--id chat)))
	   (new (equal event "message")))
      (when id (setq id (format "%s" id)))
      (unless (and new (max--duplicate-p profile id (max--id item)))
	(when (and id (equal event "read"))
	  (max--record-read profile id data))
	(when (and chat (gethash "muted" chat))
	  (max--set-mute profile id (gethash "muted" chat) (gethash "muted_until" chat)))
	(when (and id new item max-notify-new-messages
		   (eq :false (gethash "sender_is_me" item)))
	  (max--notify-incoming profile id (gethash "chat_title" item)))
	(dolist (buffer (max--live-buffers profile))
	  (with-current-buffer buffer
	    (when (and max--event-function (or (null max--chat-id) (equal id max--chat-id)))
	      (unless (condition-case err
			  (funcall max--event-function id data)
			(error (message "MAX: %s" (error-message-string err)) nil))
		(when max--chat-id
		  (process-put process 'changed-chats
			       (cons id (process-get process 'changed-chats))))))))
	(unless id (process-put process 'refresh-all t))
	(unless (process-get process 'refresh-timer)
	  (process-put process 'refresh-timer
		       (run-at-time 1 nil #'max--watch-refresh process)))))))

(provide 'max-notifications)
;;; max-notifications.el ends here
