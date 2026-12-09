;;; my-project-commands.el --- Repository and project commands -*- lexical-binding: t; -*-

;;; Commentary:
;; Repository selection and project buffer management commands.

;;; Code:

;; consult version of my counsel-repo elisp.
;;;###autoload
(defun consult-project ()
  "jump to a repo"
  (interactive)
  (let* ((default-directory (getenv "HOME")) ; disable TRAMP
         (dirs (or (parse-colon-path (getenv "SRCPATH"))
                   '("~/src")))
         (cmd (string-join (cons "counsel-repo -verbose" dirs) " "))
         (cands (mapcar (lambda (line) (butlast (split-string line)))
                        (split-string (shell-command-to-string cmd) "\n")))
         (repo (completing-read "Find repo: " cands nil t))
         (path (cadr (assoc repo cands))))
    (magit-status path)))

;;;###autoload
(defun consult-project-remote ()
  "jump to a remote repo"
  (interactive)
  (let* ((host (if (string= (system-name) "habitat") "fa.local" "habitat"))
         (default-directory (concat "/sshx:" host ":"))
         (cmd "counsel-repo ~/src")
         (cands (split-string (shell-command-to-string cmd) "\n" t))
         (repo (completing-read "Find repo: " cands nil t))
         (path (concat default-directory "src/" repo)))
    (magit-status path)))

;; consult version of counsel-git. Faster than using consult-find. No need for
;; the fancy async stuff for the repos I work on. Probably could configure
;; consult-find-command instead.
;;;###autoload
(defun consult-git ()
  "Find file in the current Git repository."
  (interactive)
  (let* ((default-directory (project-root (project-current)))
         (cmd "git ls-files -z --full-name --")
         (cands (split-string (shell-command-to-string cmd) "\0" t))
         (file (completing-read "Find file: " cands nil t)))
    (find-file file)))

;;;###autoload
(defun my-project-kill-buffers-all ()
  "Offer to kill buffers in every open project."
  (interactive)
  (require 'project)
  (let (projects
        found-buffers)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when-let* ((project (project-current nil)))
          (unless (member project projects)
            (push project projects)))))
    (dolist (project (sort projects
                           (lambda (a b)
                             (string< (project-name a) (project-name b)))))
      (let ((buffers (project--buffers-to-kill project)))
        (when buffers
          (setq found-buffers t)
          (with-current-buffer (car buffers)
            (project-kill-buffers)))))
    (unless found-buffers
      (message "No project buffers to kill"))))

(provide 'my-project-commands)

;;; my-project-commands.el ends here
