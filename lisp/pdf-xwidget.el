;;; pdf-xwidget.el --- Open PDFs in the current window's WebKit -*- lexical-binding: t; -*-

;;; Commentary:
;; Route PDF links and file visits to fresh WebKit buffers.  Keep the normal
;; handlers in terminal frames, where xwidgets cannot be displayed.

;;; Code:

(require 'browse-url)
(require 'url-parse)
(require 'url-util)

(declare-function xwidget-webkit-new-session "xwidget" (url))
(declare-function xwidget-webkit-current-session "xwidget" ())
(declare-function xwidget-webkit-goto-uri "xwidget.c" (widget uri))
(declare-function xwidget-webkit-execute-script "xwidget.c" (widget script &optional callback))
(declare-function pdf-xwidget--install-frame-script "pdf-xwidget-controls" (script))

(defconst pdf-xwidget--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defun pdf-xwidget--enable-controls ()
  "Install controls inside WebKit's PDF frame and enable PDF key bindings."
  ;; Emacs's JavaScript API only reaches the outer document.  WebKit's user
  ;; scripts can reach the PDF frame without disabling its origin protection.
  (unless (fboundp 'pdf-xwidget--install-frame-script)
    (let* ((source (expand-file-name "pdf-xwidget-controls.c" pdf-xwidget--directory))
           (module (expand-file-name "../.cache/pdf-xwidget-controls.so"
                                     pdf-xwidget--directory)))
      (when (or (not (file-exists-p module)) (file-newer-than-file-p source module))
        (make-directory (file-name-directory module) t)
        (let ((flags (split-string-and-unquote
                      (with-temp-buffer
                        (unless (zerop (call-process "pkg-config" nil t nil
                                                     "--cflags" "--libs" "webkit2gtk-4.1"))
                          (error "Cannot find WebKit development libraries: %s" (buffer-string)))
                        (buffer-string)))))
          (with-temp-buffer
            (unless (zerop (apply #'call-process "cc" nil t nil
                                  "-shared" "-fPIC" "-Wall" "-Wextra"
                                  "-o" module source flags))
              (error "Cannot build PDF controls: %s" (buffer-string))))))
      (module-load module)))
  (pdf-xwidget--install-frame-script
   (with-temp-buffer
     (insert-file-contents (expand-file-name "pdf-xwidget-controls.js"
                                            pdf-xwidget--directory))
     (buffer-string)))
  (pdf-xwidget-controls-mode 1))

(defun pdf-xwidget--scroll (direction)
  "Scroll the embedded PDF viewer by DIRECTION screenfuls."
  (xwidget-webkit-execute-script
   (xwidget-webkit-current-session)
   (format "document.querySelector('iframe')?.contentWindow.postMessage({type:'emacs-pdf-scroll',direction:%s}, '*');"
           direction)))

(defun pdf-xwidget-page-down (&optional count)
  "Scroll the PDF down COUNT screenfuls."
  (interactive "p")
  (pdf-xwidget--scroll (or count 1)))

(defun pdf-xwidget-page-up (&optional count)
  "Scroll the PDF up COUNT screenfuls."
  (interactive "p")
  (pdf-xwidget--scroll (- (or count 1))))

(defun pdf-xwidget--pan (x y)
  "Scroll the embedded PDF by X horizontal and Y vertical pixels."
  (xwidget-webkit-execute-script
   (xwidget-webkit-current-session)
   (format "document.querySelector('iframe')?.contentWindow.postMessage({type:'emacs-pdf-pan',x:%d,y:%d}, '*');"
           x y)))

(defun pdf-xwidget-arrow-down (&optional count)
  "Scroll the PDF down COUNT small steps."
  (interactive "p")
  (pdf-xwidget--pan 0 (* 40 (or count 1))))

(defun pdf-xwidget-arrow-up (&optional count)
  "Scroll the PDF up COUNT small steps."
  (interactive "p")
  (pdf-xwidget--pan 0 (* -40 (or count 1))))

(defun pdf-xwidget-arrow-right (&optional count)
  "Scroll the PDF right COUNT small steps when it is wider than the window."
  (interactive "p")
  (pdf-xwidget--pan (* 40 (or count 1)) 0))

(defun pdf-xwidget-arrow-left (&optional count)
  "Scroll the PDF left COUNT small steps when it is wider than the window."
  (interactive "p")
  (pdf-xwidget--pan (* -40 (or count 1)) 0))

(defvar pdf-xwidget-controls-mode-map (make-sparse-keymap))
;; Update the existing map too when reloading this file in a live session.
(dolist (binding '(([next] . pdf-xwidget-page-down)
                   ([prior] . pdf-xwidget-page-up)
                   ([down] . pdf-xwidget-arrow-down)
                   ([up] . pdf-xwidget-arrow-up)
                   ([right] . pdf-xwidget-arrow-right)
                   ([left] . pdf-xwidget-arrow-left)
                   ([remap xwidget-webkit-scroll-up] . pdf-xwidget-page-down)
                   ([remap xwidget-webkit-scroll-down] . pdf-xwidget-page-up)))
  (define-key pdf-xwidget-controls-mode-map (car binding) (cdr binding)))

(define-minor-mode pdf-xwidget-controls-mode
  "Use PDF-aware scrolling in this WebKit buffer."
  :lighter nil
  :keymap pdf-xwidget-controls-mode-map)

(defun pdf-xwidget--available-p ()
  "Return non-nil when the selected frame can display WebKit."
  (and (featurep 'xwidget-internal) (display-graphic-p)))

(defun pdf-xwidget--pdf-p (name)
  "Return non-nil when NAME ends in .pdf, optionally with URL parameters."
  (let ((case-fold-search t))
    (and (stringp name)
         (string-match-p "\\`[^?#]*\\.pdf\\(?:[?#].*\\)?\\'" name))))

(defun pdf-xwidget--url-p (url)
  "Return non-nil when URL is a PDF that WebKit can open here."
  (and (pdf-xwidget--available-p)
       (pdf-xwidget--pdf-p url)
       (let ((case-fold-search t))
         (string-match-p "\\`\\(?:https?\\|file\\):" url))))

(defun pdf-xwidget--set-buffer-name (url)
  "Include URL's decoded PDF filename in the current buffer's name."
  (let* ((path (car (url-path-and-query (url-generic-parse-url url))))
         (filename (decode-coding-string
                    (url-unhex-string (file-name-nondirectory path)) 'utf-8))
         (name (format "*xwidget-webkit: %s*" filename)))
    ;; WebKit renames buffers after loading.  Keep this buffer's format
    ;; independent of the often empty PDF document title.
    (setq-local xwidget-webkit-buffer-name-format
                (replace-regexp-in-string "%" "%%" name t t))
    (rename-buffer name t)))

(defun pdf-xwidget-browse-url (url &optional _new-window)
  "Open PDF URL in a fresh WebKit buffer in the selected window.
Ignore browser requests for a new window or reuse of an existing session."
  (require 'xwidget)
  ;; Do not let display rules redirect `switch-to-buffer' into a popup.
  (let ((switch-to-buffer-obey-display-actions nil))
    (when (window-dedicated-p)
      (set-window-dedicated-p (selected-window) nil))
    (xwidget-webkit-new-session "about:blank")
    (pdf-xwidget--enable-controls)
    (pdf-xwidget--set-buffer-name url)
    (xwidget-webkit-goto-uri (xwidget-webkit-current-session) url)
    (current-buffer)))

(function-put 'pdf-xwidget-browse-url 'browse-url-browser-kind 'internal)

(defun pdf-xwidget--browse (original url &rest args)
  "Route PDF URL to a new session, otherwise call ORIGINAL with ARGS."
  (if (pdf-xwidget--url-p url)
      (pdf-xwidget-browse-url url)
    (apply original url args)))

(defun pdf-xwidget--local-pdf-p (file)
  "Return non-nil when FILE is a readable local PDF viewable here."
  (and (pdf-xwidget--available-p)
       (stringp file)
       (let ((case-fold-search t)) (string-match-p "\\.pdf\\'" file))
       (not (file-remote-p file))
       (file-regular-p file)
       (file-readable-p file)))

(defun pdf-xwidget--find-file (original file &rest args)
  "Display local PDF FILE here, otherwise call ORIGINAL with ARGS."
  (if (pdf-xwidget--local-pdf-p file)
      (pdf-xwidget-browse-url (browse-url-file-url (expand-file-name file)))
    (apply original file args)))

(defun pdf-xwidget--org-open-file (original path &optional in-emacs line search)
  "Open Org PDF PATH here, preserving numeric page and SEARCH locators.
For other files or terminal frames, call ORIGINAL normally."
  (let ((file (substitute-in-file-name (expand-file-name path))))
    (if (pdf-xwidget--local-pdf-p file)
        (pdf-xwidget-browse-url
         (concat (browse-url-file-url file)
                 (cond (line (format "#page=%d" line))
                       (search (concat "#search=" (url-hexify-string search)))
                       (t ""))))
      (funcall original path in-emacs line search))))

(add-to-list 'browse-url-handlers
             '(pdf-xwidget--url-p . pdf-xwidget-browse-url))

;; Some callers invoke WebKit directly, bypassing `browse-url-handlers'.
(with-eval-after-load 'xwidget
  (advice-add 'xwidget-webkit-browse-url :around #'pdf-xwidget--browse))

(dolist (command '(find-file find-file-other-window find-file-other-frame))
  (advice-add command :around #'pdf-xwidget--find-file))

(with-eval-after-load 'org
  (advice-add 'org-open-file :around #'pdf-xwidget--org-open-file))

(provide 'pdf-xwidget)
;;; pdf-xwidget.el ends here
