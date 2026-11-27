;;; markdown-preview-session.el --- Reliable local WebKit preview -*- lexical-binding: t; -*-

;;; Commentary:
;; grip-mode opens the browser before go-grip listens, and leaves the mode
;; enabled when the browser is closed.  Separate server startup, HTTP readiness,
;; and display; retain the widget on its source buffer, not in WebKit's global
;; last-session variable.  Keep this integration outside the package checkout.

;;; Code:
(require 'cl-lib)
(require 'grip-mode)
(require 'url-http)
(require 'url-util)

(defvar markdown-preview-session-timeout 5
  "Maximum seconds to wait for the preview server to respond successfully.")
(defvar-local markdown-preview-session--widget nil
  "WebKit widget belonging to this Markdown source buffer.")
(defvar-local markdown-preview-session--root nil
  "Filesystem root served by this buffer's go-grip process.")
(defvar-local markdown-preview-session--source nil
  "Source buffer owning this WebKit preview.")

(defconst markdown-preview-session--launcher
  (expand-file-name "../scripts/go-grip-preview.sh"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Build launcher for the go-grip used by WebKit previews.")

(defun markdown-preview-session--prepare-go-grip ()
  "Return the executable for the patched go-grip renderer."
  (with-temp-buffer
    (unless (eq 0 (call-process markdown-preview-session--launcher
                               nil t nil "--prepare"))
      (error "Could not build the Markdown preview renderer: %s"
             (string-trim (buffer-string))))
    (goto-char (point-max))
    (forward-line -1)
    (buffer-substring-no-properties (point) (line-end-position))))

(defun markdown-preview-session--start-go-grip ()
  "Serve the repository root, preserving root-relative and sibling assets.
go-grip uses the parent of its file argument as its HTTP root.  Passing a
nested Markdown file would hide assets elsewhere in the repository, even
when its working directory is the repository root.  Omit the file argument
and navigate to the source's path relative to the served root instead."
  (setq markdown-preview-session--root
        (or (locate-dominating-file buffer-file-name ".git")
            (file-name-directory buffer-file-name)))
  (let ((default-directory markdown-preview-session--root)
        (renderer (markdown-preview-session--prepare-go-grip)))
    (setq grip--command 'go-grip
          grip--process
          (start-process (format "go-grip-%d" grip--port)
                         (format " *go-grip-%d*" grip--port)
                         renderer
                         (format "--host=%s" grip-preview-host)
                         (format "--port=%d" grip--port)
                         "--browser=false" "--bounding-box=false" "--no-reload"))
    (process-put grip--process 'markdown-preview-session-managed t)
    (add-hook 'after-save-hook #'markdown-preview-session--refresh nil t)
    (add-hook 'after-revert-hook #'markdown-preview-session--refresh nil t)))

(defun markdown-preview-session--url ()
  "Return the source URL, retaining directories under the HTTP root."
  (let ((path (if markdown-preview-session--root
                  (file-relative-name grip--preview-file
                                      markdown-preview-session--root)
                (file-name-nondirectory grip--preview-file))))
    (format "http://%s:%d/%s" grip-preview-host grip--port
            (mapconcat #'url-hexify-string (split-string path "/") "/"))))

(declare-function markdown-github-preview--enable-autoscroll "init" (&optional session))
(declare-function xwidget-live-p "xwidget.c" (xwidget))
(declare-function xwidget-buffer "xwidget.c" (xwidget))
(declare-function xwidget-webkit-goto-uri "xwidget.c" (xwidget uri))
(declare-function xwidget-webkit-new-session "xwidget" (url))
(declare-function xwidget-webkit-current-session "xwidget" ())
(declare-function xwidget-webkit-reload "xwidget" ())
(declare-function xwidget-webkit-uri "xwidget.c" (xwidget))

(defun markdown-preview-session--view ()
  "Return the live preview buffer owned by the current source."
  (let ((widget markdown-preview-session--widget))
    (when (and widget (xwidget-live-p widget))
      (let ((view (xwidget-buffer widget)))
        (when (buffer-live-p view) view)))))

(defun markdown-preview-session--refresh ()
  "Reload the associated preview after its source is saved or reverted."
  (when (process-live-p grip--process)
    (when-let* ((view (markdown-preview-session--view))
                (uri (xwidget-webkit-uri markdown-preview-session--widget))
                (url (markdown-preview-session--url)))
      (when (or (equal uri url) (string-prefix-p (concat url "#") uri))
        (with-current-buffer view
          (xwidget-webkit-reload))))))

(defun markdown-preview-session--view-killed ()
  "Stop the server for the source that owns this preview."
  (when (buffer-live-p markdown-preview-session--source)
    (let ((view (current-buffer))
          (grip-preview-in-webkit nil))
      (with-current-buffer markdown-preview-session--source
        (when (eq view (markdown-preview-session--view))
          (setq markdown-preview-session--widget nil)
          (grip-mode -1))))))

(defun markdown-preview-session--stop-owned (original)
  "Run ORIGINAL Grip cleanup and close the current source's own preview."
  (if (or markdown-preview-session--root markdown-preview-session--widget)
      (let ((view (markdown-preview-session--view))
            (grip-preview-in-webkit nil))
        (remove-hook 'after-save-hook #'markdown-preview-session--refresh t)
        (remove-hook 'after-revert-hook #'markdown-preview-session--refresh t)
        (setq markdown-preview-session--root nil
              markdown-preview-session--widget nil)
        (unwind-protect (funcall original)
          (when (buffer-live-p view)
            (let ((kill-buffer-query-functions nil))
              (kill-buffer view)))))
    (funcall original)))

(advice-add 'grip--kill-process :around #'markdown-preview-session--stop-owned)

(defun markdown-preview-session--free-port ()
  "Ask the OS for a currently available loopback port.
Release it before go-grip binds; a remaining bind race is reported on startup."
  (let ((listener (make-network-process
                   :name "markdown-preview-port" :server t
                   :host "127.0.0.1" :family 'ipv4 :service t :noquery t)))
    (unwind-protect (process-contact listener :service)
      (delete-process listener))))

(defun markdown-preview-session--http-ready-p (url)
  "Return non-nil if URL responds with HTTP 200 within a short timeout."
  (let ((url-proxy-services nil)
        (url-show-status nil)
        (url-request-method "GET")
        (url-request-extra-headers '(("Connection" . "close"))))
    (let ((response (condition-case nil
                        (url-retrieve-synchronously url t t 0.3)
                      (error nil))))
      (when (buffer-live-p response)
        (unwind-protect
            (with-current-buffer response (eq url-http-response-status 200))
          (kill-buffer response))))))

(defun markdown-preview-session--failure (reason)
  "Report REASON and retain the server log for inspection."
  (let ((log (and (processp grip--process) (process-buffer grip--process))))
    (user-error "%s%s" reason
                (if (buffer-live-p log)
                    (format "; see buffer %s" (buffer-name log)) ""))))

(defun markdown-preview-session--wait (url)
  "Wait a bounded time for URL, detecting a server exit before opening WebKit."
  (let ((deadline (+ (float-time) markdown-preview-session-timeout))
        ready)
    (while (and (not ready) (< (float-time) deadline))
      (unless (process-live-p grip--process)
        (markdown-preview-session--failure "Markdown preview server exited"))
      (setq ready (markdown-preview-session--http-ready-p url))
      (unless ready (accept-process-output grip--process 0.05)))
    (unless ready
      (markdown-preview-session--failure "Timed out waiting for Markdown preview"))))

(defun markdown-preview-session--display (url)
  "Display URL in the source's own widget, recreating it if it was closed."
  (require 'xwidget)
  (let ((source (current-buffer))
        (widget markdown-preview-session--widget)
        (view (markdown-preview-session--view)))
    (if view
        (progn
          (pop-to-buffer view)
          ;; Retry navigation even if this widget previously showed an error.
          (xwidget-webkit-goto-uri widget url))
      (xwidget-webkit-new-session url)
      (setq widget (xwidget-webkit-current-session))
      (with-current-buffer source
        (setq markdown-preview-session--widget widget)))
    (with-current-buffer (xwidget-buffer widget)
      (setq markdown-preview-session--source source)
      (add-hook 'kill-buffer-hook #'markdown-preview-session--view-killed nil t))
    (markdown-github-preview--enable-autoscroll widget)))

(defun markdown-preview-session-open ()
  "Ensure the current Markdown source has a ready server and visible preview."
  (unless (and (display-graphic-p) (featurep 'xwidget-internal))
    (user-error "Markdown preview requires a graphical Emacs with xwidgets"))
  ;; Switch servers left by an older version when its preview is reopened.
  (when (and (eq grip-command 'go-grip) (processp grip--process)
             (process-live-p grip--process)
             (not (process-get grip--process 'markdown-preview-session-managed)))
    (delete-process grip--process)
    (setq grip--process nil))
  (unless (process-live-p grip--process)
    (setq grip--port (markdown-preview-session--free-port))
    ;; Suppress only the premature browser launch.  grip-mode still owns
    ;; source hooks, process lifecycle and refresh-on-save behavior.
    (setq markdown-preview-session--root nil)
    (let ((default-directory (file-name-directory buffer-file-name))
          (start-process-function (symbol-function 'grip-start-process)))
      (cl-letf (((symbol-function 'grip--preview-1) #'ignore)
                ((symbol-function 'grip-start-process)
                 (if (eq grip-command 'go-grip)
                     #'markdown-preview-session--start-go-grip
                   start-process-function)))
        (grip-mode 1))))
  (let ((url (markdown-preview-session--url)))
    (markdown-preview-session--wait url)
    (markdown-preview-session--display url)))

(provide 'markdown-preview-session)
;;; markdown-preview-session.el ends here
