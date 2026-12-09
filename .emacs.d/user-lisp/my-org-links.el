;;; my-org-links.el --- Org links and browser helpers -*- lexical-binding: t; -*-

;;; Commentary:
;; Format browser pages as Org links and insert them in buffers.

;;; Code:

(require 'json)
(require 'rx)
(require 'subr-x)

;;;###autoload
(defun my-org-link (url name)
  "Generate an org link using URL and NAME (title of page)."
  (cond
   ;; github issue/pr title
   ((string-match
     (rx (optional "(" (one-or-more digit) ") ")      ; notification count: eg "(1) "
         (submatch (+? anything))                     ; title: eg "my issue title"
         (optional " by " (one-or-more alphanumeric)) ; pr author: eg " by foo"
         " · "
         (or "Pull Request" "Issue")
         " #"
         (submatch (one-or-more digit))               ; PR/Issue ID
         " · "
         (submatch (one-or-more graphic))             ; owner: eg "microsoft"
         "/"
         (submatch (one-or-more graphic)))            ; repo:  eg "vscode"
     name)
    (let* ((title (match-string 1 name))
           (id    (match-string 2 name))
           (owner (match-string 3 name))
           (repo  (match-string 4 name))
           (desc  (cond ((equal repo "sourcegraph") "")
                        ((equal owner "sourcegraph") repo)
                        (t (format "%s/%s" owner repo)))))
      (format "%s [[%s][%s#%s]]" title url desc id)))
   ;; linear issue
   ((string-match
     (rx (submatch (+ upper) "-" (+ digit)) ; id: eg "CODY-123"
         " "
         (submatch (+ anything)))           ; title: eg "my issue title"
     name)
    (let* ((id    (match-string 1 name))
           (title (match-string 2 name)))
      (format "[[%s][%s]] %s" url id title)))
   ;; Sourcegraph RFC
   ((string-match
     (rx (submatch "RFC " (one-or-more digit)) ;; RFC number: eg "RFC 30"
         (optional " " (one-or-more letter))
         (optional " " (one-or-more letter))
         ": "
         (submatch (one-or-more anything)) ;; Title: eg "Zoekt Horizontal Scaling"
         " - Google Docs")
     name)
    (let ((id    (match-string 1 name))
          (title (match-string 2 name))
          (url   (replace-regexp-in-string "/edit.*" "" url)))
      (format "%s: %s [[%s][%s]]" id title url id)))
   ;; Other Google Doc links
   ((string-match
     (rx (submatch (one-or-more anything)) ;; Title: eg "Zoekt Horizontal Scaling"
         " - Google Docs")
     name)
    (let ((title (match-string 1 name))
          (url   (replace-regexp-in-string "/edit.*" "" url)))
      (format "[[%s][%s]]" url title)))
   ;; titles that look like jira issues
   ((string-match
     (rx "["
         (submatch (+? graphic))                        ; ticket
         "] "
         (submatch (+? anything))                       ; title
         " - Jira Service Desk")
     name)
    (let ((ticket (match-string 1 name))
          (title  (match-string 2 name)))
      (format "[[%s][{%s}]] %s" url ticket title)))
   ;; titles that look like "prefix: title"
   ((string-match
     (rx (submatch (+? graphic))                        ; prefix
         ": "
         (submatch (+? anything))                       ; title
         (optional " - " (one-or-more (not (any "-")))) ; suffix
         string-end)
     name)
    (let ((prefix (match-string 1 name))
          (title  (match-string 2 name)))
      (format "[[%s][%s]]: %s" url prefix title)))
   ;; no title (title is URL without scheme). Need to trim \u200 prefix
   ((string-suffix-p (string-trim name (rx nonascii)) url) url)
   ;; default
   (t (format "[[%s][%s]]" url name))))

(defun my-pgrep-exact? (name)
  (equal 0 (call-process "pgrep" nil nil nil "-q" "-x" name)))

(defun my-safari-url ()
  (json-read-from-string
   (do-applescript "tell application \"Safari\" to get the URL of front document")))

(defun my-safari-name ()
  (json-read-from-string
   (do-applescript "tell application \"Safari\" to get the name of front window")))

(defun my-safari-link ()
  (my-org-link (my-safari-url) (my-safari-name)))

(defun my-chrome-url ()
  (json-read-from-string
   (do-applescript "tell application \"Google Chrome\" to get URL of active tab of first window")))

(defun my-chrome-name ()
  (json-read-from-string
   (do-applescript "tell application \"Google Chrome\" to get name of active tab of first window")))

(defun my-chrome-link ()
  (my-org-link (my-chrome-url) (my-chrome-name)))

;;;###autoload
(defun my-browser-link ()
  (cond
   ((my-pgrep-exact? "Google Chrome") (my-chrome-link))
   ((my-pgrep-exact? "Safari") (my-safari-link))))

;;;###autoload
(defun my-insert-link ()
  (interactive)
  (insert-before-markers (my-browser-link)))

;; https://www.reddit.com/r/orgmode/comments/oiui2v/comment/h503cbg/
;;;###autoload
(defun hr/paste-html-to-org ()
  "Takes the contents of the system clip/paste-board, and uses
`pandoc' to convert it to the org-mode format."
  (interactive)
  (let* ((clip (if (eq system-type 'darwin)
                   "pbv public.html"
                 "xclip -out -selection 'clipboard' -t text/html"))
         (format (if (eq major-mode 'org-mode) "org" "markdown"))
         (pandoc (concat "pandoc -f html -t " format))
         (cmd    (concat clip " | " pandoc))
         (text   (shell-command-to-string cmd)))
    (kill-new text)
    (yank)))

(provide 'my-org-links)

;;; my-org-links.el ends here
