;;; my-commands.el --- Small interactive commands -*- lexical-binding: t; -*-

;;; Commentary:
;; General-purpose commands used by init.el bindings or M-x.

;;; Code:

(eval-when-compile (require 'sql))

;;;###autoload
(defun ask-before-closing ()
  "Ask whether or not to close, and then close if y was pressed."
  (interactive)
  (if (y-or-n-p (format "Are you sure you want to exit Emacs? "))
      (if (< emacs-major-version 22)
          (save-buffers-kill-terminal)
        (save-buffers-kill-emacs))
    (message "Canceled exit")))

;;;###autoload
(defun my/stefan ()
  ""
  (interactive)
  (insert "Co-authored-by: Stefan Hengl <stefan@sourcegraph.com>"))

;;;###autoload
(defun my/william ()
  ""
  (interactive)
  (insert "Co-authored-by: William Bezuidenhout <william.bezuidenhout@sourcegraph.com>"))

;;;###autoload
(defun my-compile ()
  "Make it possible to do recompile via a prefix arg"
  (interactive)
  (call-interactively (if (equal current-prefix-arg nil) #'compile #'recompile)))

;;;###autoload
(defun k/kill-word-or-region ()
  "kills region if region is active otherwise kills word"
  (interactive)
  (if (use-region-p)
      (call-interactively #'kill-region)
    (call-interactively #'backward-kill-word)))

;;;###autoload
(defun my-open-in-vscode ()
  "Open the current buffer in Visual Studio Code."
  (interactive)
  (start-process "code" nil "code" "--goto" (format "%s:%d" (buffer-file-name) (line-number-at-pos))))

;;;###autoload
(defun my-sql-postgres ()
  "Connect to postgres based on envvars"
  (interactive)
  (let ((sql-server (getenv "PGHOST"))
        (sql-user (getenv "PGUSER"))
        (sql-port (string-to-number (or (getenv "PGPORT") "5432")))
        (sql-database (getenv "PGDATABASE")))
    (call-interactively #'sql-postgres)))

(provide 'my-commands)

;;; my-commands.el ends here
