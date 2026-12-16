;;; max.el --- Browse MAX conversations in Emacs -*- lexical-binding: t; -*-

;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1") (transient "0.3.0"))
;; Keywords: comm

;;; Commentary:

;; Run M-x max-live-chats for WireCat or M-x max-chats for a local demo.

;;; Code:

;; Support both package installation and loading this file by absolute path.
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name))
		       load-path)))
  (require 'max-transient))

(provide 'max)
;;; max.el ends here
