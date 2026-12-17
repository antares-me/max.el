;;; max-cli.el --- WireCat requests -*- lexical-binding: t; -*-

;;; Code:

(require 'max-core)
(require 'json)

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

(defun max--cli-request (arguments callback &optional cleanup)
  "Run WireCat with ARGUMENTS and pass the JSON response to CALLBACK.
Call CLEANUP after the process finishes, including on failure."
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
		 :command (append (list program max--live-profile "--json" "--no-input" "--no-record") arguments)
		 :buffer output :stderr errors
		 :connection-type 'pipe :coding 'utf-8-unix :noquery t
		 :sentinel
		 (lambda (process _event)
		   (when (memq (process-status process) '(exit signal failed))
		     (unwind-protect
			 (max--cli-response process target output errors callback)
		       (when cleanup (funcall cleanup)))))))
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

(defun max--cli-item (arguments callback)
  "Pass the single result item for ARGUMENTS to CALLBACK."
  (max--available)
  (max--cli-request
   arguments
   (lambda (response)
     (let ((item (gethash "item" response)))
       (unless (hash-table-p item) (error "Неожиданный ответ WireCat"))
       (funcall callback item)))))

(provide 'max-cli)
;;; max-cli.el ends here
