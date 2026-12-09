;;; my-magit-commands.el --- Magit commands and callbacks -*- lexical-binding: t; -*-

;;; Commentary:
;; Magit dispatch and clone directory helpers; registration remains in init.el.

;;; Code:

;;;###autoload
;; from https://www.bennee.com/~alex/blog/2020/12/14/magit-file-dispatch/
(defun my-magit-dispatch (&optional prefix)
  (interactive "P")
  (if (or prefix
          (not (buffer-file-name))
          (not (functionp 'magit-file-dispatch)))
      (magit-status)
    (magit-file-dispatch)))

;;;###autoload
(defun my-magit-clone-default-directory (repo)
  "Lay out clones under ~/src."
  (if (string-match
       (rx "git@github.com:"
           (submatch (+? anything) "/")
           (+? anything))
       repo)
      (expand-file-name (concat "~/src/github.com/" (match-string 1 repo)))
    default-directory))

;;;###autoload
(defun my-git-commit-mode-hook ()
  "sets fill-column to the suggested git convention."
  (setq fill-column 72))

(provide 'my-magit-commands)

;;; my-magit-commands.el ends here
