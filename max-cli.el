;;; max-cli.el --- WireCat requests -*- lexical-binding: t; -*-

;;; Code:

(require 'max-core)
(require 'json)

(defun max--cli-json (buffer)
  "Read WireCat's JSON object from BUFFER."
  (with-current-buffer buffer
    (goto-char (point-min))
    (json-parse-buffer :null-object nil)))

(defun max--cli-failure (process errors)
  "Describe PROCESS's failure, distinguishing an exit code from a signal."
  (let ((code (process-exit-status process))
	(detail (ignore-errors (gethash "message" (gethash "error" (max--cli-json errors))))))
    (cond ((eq (process-status process) 'signal)
	   (format "Процесс WireCat остановлен сигналом %d" code))
	  ((= code 9)
	   (concat "Истекло время ожидания WireCat (код 9)"
		   (when (stringp detail) (concat " — " detail))))
	  (t (or detail (format "WireCat завершился с кодом %s" code))))))

(defun max--cli-response (process target output errors callback &optional failure)
  "Deliver PROCESS's JSON from OUTPUT or report ERRORS in TARGET.
FAILURE can receive the error and partial list data instead of CALLBACK."
  (unwind-protect
      (when (buffer-live-p target)
	(with-current-buffer target
	  (when (eq process max--pending-request)
	    (setq max--pending-request nil)
	    (let (partial)
	      (condition-case err
		  (if (and (eq (process-status process) 'exit)
			   (zerop (process-exit-status process)))
		      (save-current-buffer (funcall callback (max--cli-json output)))
		    ;; WireCat can return a list on stdout even on timeout.
		    ;; Never deliver an incomplete result as a successful write.
		    (when (and failure (eq (process-status process) 'exit))
		      (let ((items (ignore-errors (gethash "items" (max--cli-json output)))))
			(when (vectorp items) (setq partial (append items nil)))))
		    (error "%s" (max--cli-failure process errors)))
		(error
		 (if failure (funcall failure (error-message-string err) partial)
		   (message "MAX: %s" (error-message-string err))))))
	    (when (and max--refresh-queued (not max--pending-request))
	      (setq max--refresh-queued nil)
	      (max-refresh)))))
    (kill-buffer output)
    (kill-buffer errors)))

(defun max--cli-request (arguments callback &optional cleanup failure)
  "Run WireCat with ARGUMENTS and pass the JSON response to CALLBACK.
Call CLEANUP after the process finishes, including on failure.
Optional FAILURE handles errors and any partial list returned by WireCat."
  (let ((program (or (executable-find max-cli-program)
		     (user-error "WireCat MAX CLI не найден: %s" max-cli-program))))
    (max--start-request
     (append (list program max--live-profile "--json" "--no-input" "--no-record") arguments)
     callback cleanup failure)))

(defun max--start-request (command callback &optional cleanup failure)
  "Run COMMAND with the same CALLBACK, CLEANUP and FAILURE as `max--cli-request'."
  (unless max--pending-request
    (let ((target (current-buffer))
	  (output (generate-new-buffer " *max-cli-output*"))
	  (errors (generate-new-buffer " *max-cli-errors*")))
      (condition-case err
	  (setq max--pending-request
		(make-process
		 :name "max-cli"
		 :command command
		 :buffer output :stderr errors
		 :connection-type 'pipe :coding 'utf-8-unix :noquery t
		 :sentinel
		 (lambda (process _event)
		   (when (memq (process-status process) '(exit signal failed))
		     (unwind-protect
			 (max--cli-response process target output errors callback failure)
		       (when cleanup (funcall cleanup)))))))
	(error
	 (kill-buffer output)
	 (kill-buffer errors)
	 (signal (car err) (cdr err)))))))

(defun max--cli-list (arguments callback &optional failure)
  "Pass WireCat list results for ARGUMENTS to CALLBACK.
If supplied, FAILURE receives an error string and any partial items."
  (max--cli-request
   arguments
   (lambda (response)
     (let ((items (and (hash-table-p response) (gethash "items" response))))
       (unless (vectorp items)
	 (error "Неожиданный формат ответа WireCat"))
       (funcall callback (append items nil))))
   nil failure))

(defun max--cli-item (arguments callback &optional failure)
  "Pass the result item for ARGUMENTS to CALLBACK, or errors to FAILURE."
  (max--available)
  (let ((success (lambda (response)
		   (let ((item (gethash "item" response)))
		     (unless (hash-table-p item) (error "Неожиданный ответ WireCat"))
		     (funcall callback item)))))
    (if failure (max--cli-request arguments success nil failure)
      (max--cli-request arguments success))))

(provide 'max-cli)
;;; max-cli.el ends here
