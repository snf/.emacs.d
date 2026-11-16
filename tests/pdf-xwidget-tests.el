;;; pdf-xwidget-tests.el --- PDF routing regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'pdf-xwidget)

(defconst pdf-xwidget-tests--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defun pdf-xwidget-tests--wait-for-script (widget script)
  "Wait up to ten seconds for WIDGET's SCRIPT to return true."
  (let ((deadline (+ (float-time) 10)) result)
    (while (and (not result) (< (float-time) deadline))
      (xwidget-webkit-execute-script widget script (lambda (value) (setq result value)))
      ;; JavaScript replies arrive as input events, not process output.
      (let ((event (read-event nil nil 0.05)))
        (when (and (consp event) (eq (car event) 'xwidget-event))
          (let ((last-input-event event)) (xwidget-event-handler)))))
    (should result)))

(ert-deftest pdf-xwidget-gui-scrolls-inside-pdf-frame ()
  ;; Supply a PDF with at least four pages for this integration test.
  (skip-unless (and (pdf-xwidget--available-p)
                    (getenv "PDF_XWIDGET_SCROLL_TEST_FILE")))
  (require 'xwidget)
  (save-window-excursion
    (let* ((file (getenv "PDF_XWIDGET_SCROLL_TEST_FILE"))
           (buffer (find-file file))
           (widget (xwidget-webkit-current-session)))
      (unwind-protect
          (progn
            (pdf-xwidget--install-frame-script
             (concat
              (with-temp-buffer
                (insert-file-contents (expand-file-name "pdf-xwidget-controls.js"
                                                       pdf-xwidget--directory))
                (buffer-string))
              (with-temp-buffer
                (insert-file-contents (expand-file-name "pdf-xwidget-controls-tests.js"
                                                       pdf-xwidget-tests--directory))
                (buffer-string))))
            (xwidget-webkit-goto-uri widget (browse-url-file-url file))
            (pdf-xwidget-tests--wait-for-script widget "window.__pdfTest?.nativePageUp === true")
            (should (string-match-p (regexp-quote (file-name-nondirectory file))
                                    (buffer-name buffer)))
            (dolist (arrow '((down . "Down") (up . "Up") (right . "Right") (left . "Left")))
              (call-interactively (key-binding (vector (car arrow))))
              (xwidget-webkit-execute-script widget
               (format "document.querySelector('iframe').contentWindow.postMessage({test:'arrow-state',key:'%s'},'*')"
                       (cdr arrow)))
              (pdf-xwidget-tests--wait-for-script widget
               (format "window.__pdfTest?.emacsArrow%s === true" (cdr arrow))))
            (call-interactively (key-binding [next]))
            (xwidget-webkit-execute-script widget
             "document.querySelector('iframe').contentWindow.postMessage({test:'down'},'*')")
            (pdf-xwidget-tests--wait-for-script widget "window.__pdfTest?.emacsPageDown === true")
            (call-interactively (key-binding [prior]))
            (xwidget-webkit-execute-script widget
             "document.querySelector('iframe').contentWindow.postMessage({test:'auto'},'*')")
            (pdf-xwidget-tests--wait-for-script widget "window.__pdfTest?.escapeStops === true")
            (pdf-xwidget-tests--wait-for-script widget
             "Object.values(window.__pdfTest).every(value => value === true)"))
        (with-current-buffer buffer (setq-local kill-buffer-query-functions nil))
        (kill-buffer buffer)))))

(ert-deftest pdf-xwidget-recognizes-pdf-urls ()
  (dolist (url '("https://example.test/report.pdf"
                 "https://example.test/report.PDF?download=1#page=2"
                 "file:///tmp/report%20name.pdf#page=1"))
    (should (pdf-xwidget--pdf-p url)))
  (dolist (url '("https://example.test/report.pdf.html"
                 "https://example.test/index?file=report.pdf"
                 "https://example.test/index?file=report.pdf&view=1"
                 "https://example.test/report.html"))
    (should-not (pdf-xwidget--pdf-p url))))

(ert-deftest pdf-xwidget-terminal-keeps-original-handlers ()
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
    (should-not (pdf-xwidget--url-p "https://example.test/report.pdf"))
    (should (equal (pdf-xwidget--browse #'list "https://example.test/report.pdf" t)
                   '("https://example.test/report.pdf" t)))
    (should (equal (pdf-xwidget--find-file #'list "/tmp/report.pdf" t)
                   '("/tmp/report.pdf" t)))
    (should (equal (pdf-xwidget--org-open-file #'list "/tmp/report.pdf" nil 2)
                   '("/tmp/report.pdf" nil 2 nil)))))

(ert-deftest pdf-xwidget-other-files-keep-original-handlers ()
  (should (equal (pdf-xwidget--browse #'list "https://example.test/index.html" t)
                 '("https://example.test/index.html" t)))
  (should (equal (pdf-xwidget--find-file #'list "/tmp/notes.txt" t)
                 '("/tmp/notes.txt" t))))

(ert-deftest pdf-xwidget-gui-links-create-buffers-without-popups ()
  (skip-unless (and (pdf-xwidget--available-p)
                    (getenv "PDF_XWIDGET_TEST_FILE")))
  (require 'xwidget)
  (require 'org)
  (require 'markdown-mode)
  (let* ((file (getenv "PDF_XWIDGET_TEST_FILE"))
         (url (browse-url-file-url file))
         (source (generate-new-buffer " *pdf-link-source*"))
         (other (generate-new-buffer " *pdf-other-window*"))
         buffers)
    (save-window-excursion
      (delete-other-windows)
      (switch-to-buffer source)
      (let* ((window (selected-window))
             (neighbor (split-window-right))
             (frames (frame-list))
             ;; Even an explicit popup display rule must not win.
             (switch-to-buffer-obey-display-actions t)
             (display-buffer-alist '((".*" (display-buffer-pop-up-window)))))
        (set-window-buffer neighbor other)
        (unwind-protect
            (dolist (open (list (lambda () (browse-url url nil))
                               (lambda () (browse-url url t))
                               (lambda () (xwidget-webkit-browse-url url nil))
                               (lambda () (find-file file))
                               (lambda () (find-file-other-window file))
                               (lambda () (find-file-other-frame file))
                               (lambda () (org-open-file file nil 1))
                               (lambda ()
                                 (markdown-mode)
                                 (insert (format "[PDF](%s)" url))
                                 (goto-char (point-min))
                                 (forward-char 2)
                                 (markdown-follow-link-at-point))))
              (switch-to-buffer source)
              (funcall open)
              (should (eq (selected-window) window))
              (should (= (length (window-list)) 2))
              (should (equal (frame-list) frames))
              (should (eq (window-buffer neighbor) other))
              (should (eq major-mode 'xwidget-webkit-mode))
              (should (string-match-p (regexp-quote (file-name-nondirectory file))
                                      (buffer-name)))
              (should-not (memq (current-buffer) buffers))
              (push (current-buffer) buffers)
              (should (equal (xwidget-webkit-uri (xwidget-webkit-current-session))
                             (if (= (length buffers) 7)
                                 (concat url "#page=1") url))))
          (dolist (buffer (cons source (cons other buffers)))
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (setq-local kill-buffer-query-functions nil))
              (kill-buffer buffer))))))))

(provide 'pdf-xwidget-tests)
;;; pdf-xwidget-tests.el ends here
