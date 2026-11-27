;;; html-xwidget.el --- Open local HTML files in WebKit -*- lexical-binding: t; -*-

(require 'browse-url)

(declare-function xwidget-webkit-new-session "xwidget" (url))

(defvar html-xwidget--visit-source nil
  "When non-nil, visit HTML source for commands that need a file buffer.")

(defun html-xwidget--local-html-p (file)
  "Return non-nil when FILE is a readable local HTML file viewable here."
  (and (not html-xwidget--visit-source)
       (featurep 'xwidget-internal)
       (display-graphic-p)
       (let ((case-fold-search t)) (string-match-p "\\.html?\\'" file))
       (not (file-remote-p file))
       (file-regular-p file)
       (file-readable-p file)))

(defun html-xwidget--open (file)
  "Render FILE in a fresh WebKit buffer in the selected window."
  (require 'xwidget)
  (let ((switch-to-buffer-obey-display-actions nil))
    (when (window-dedicated-p)
      (set-window-dedicated-p (selected-window) nil))
    (xwidget-webkit-new-session
     (browse-url-file-url (file-name-unquote (expand-file-name file))))
    (current-buffer)))

(defun html-xwidget--find-file (original file &optional wildcards)
  "Render local HTML FILE, or delegate to ORIGINAL with WILDCARDS."
  (if (and (html-xwidget--local-html-p file)
           (not (and wildcards find-file-wildcards
                     (not (file-name-quoted-p file))
                     (string-match-p "[[*?]" file))))
      (html-xwidget--open file)
    (funcall original file wildcards)))

(defun html-xwidget--org-open-file (original path &optional in-emacs line search)
  "Render local HTML at PATH and preserve Org's source and external commands."
  (let ((file (substitute-in-file-name (expand-file-name path)))
        (html-xwidget--visit-source
         (or html-xwidget--visit-source line search
             (member in-emacs '((16) system)))))
    (if (and (not (equal path "")) (html-xwidget--local-html-p file))
        (html-xwidget--open file)
      (funcall original path in-emacs line search))))

(dolist (command '(find-file find-file-other-window find-file-other-frame))
  (advice-add command :around #'html-xwidget--find-file))

(with-eval-after-load 'org
  (advice-add 'org-open-file :around #'html-xwidget--org-open-file))

(provide 'html-xwidget)
;;; html-xwidget.el ends here
