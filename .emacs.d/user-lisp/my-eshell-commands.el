;;; my-eshell-commands.el --- Eshell window command -*- lexical-binding: t; -*-

;;; Commentary:
;; Open an Eshell in the current buffer's directory.

;;; Code:

(declare-function eshell-send-input "esh-mode")

;;;###autoload
(defun eshell-here ()
  "Opens up a new shell in the directory associated with the
current buffer's file. The eshell is renamed to match that
directory to make multiple eshell windows easier."
  (interactive)
  (let* ((parent (if (buffer-file-name)
                     (file-name-directory (buffer-file-name))
                   default-directory))
         (height (/ (window-total-height) 3))
         (name   (car (last (split-string parent "/" t)))))
    (split-window-vertically (- height))
    (other-window 1)
    (eshell "new")
    (rename-buffer (concat "*eshell: " name "*"))

    (insert (concat "ls"))
    (eshell-send-input)))

(provide 'my-eshell-commands)

;;; my-eshell-commands.el ends here
