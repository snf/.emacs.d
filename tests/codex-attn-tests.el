;;; codex-attn-tests.el --- Regression tests for codex-attn -*- lexical-binding: t; -*-

;;; Commentary:
;; Focused tests for terminal identity, cleanup, and incremental refreshes.

;;; Code:

(require 'ert)
(require 'cl-lib)

;; (unless (fboundp 'vterm-mode)
;;   (define-derived-mode vterm-mode fundamental-mode "VTerm"))

(unless (fboundp 'ghostel-mode)
  (define-derived-mode ghostel-mode fundamental-mode "Ghostel"))

(add-to-list 'load-path (expand-file-name "../lisp" (file-name-directory (or load-file-name buffer-file-name))))
(require 'codex-attn)

(defconst codex-attn-test--config-directory
  (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name))))

(defmacro codex-attn-test--with-buffers (specs &rest body)
  "Create temporary terminal buffers described by SPECS, then run BODY.

Each item in SPECS is (SYMBOL NAME CWD &optional MODE).  SYMBOL is bound to
the new buffer, using `ghostel-mode' unless MODE is supplied."
  (declare (indent 1) (debug t))
  `(let (codex-attn-test--buffers)
     (unwind-protect
         (let ,(mapcar
                (lambda (spec)
                  (let ((sym (nth 0 spec))
                        (name (nth 1 spec))
                        (cwd (nth 2 spec))
                        ;; (mode (or (nth 3 spec) 'vterm-mode))
                        (mode (or (nth 3 spec) 'ghostel-mode)))
                    `(,sym
                      (let ((buf (generate-new-buffer ,name)))
                        (push buf codex-attn-test--buffers)
                        (with-current-buffer buf
                          (setq default-directory ,cwd)
                          (,mode))
                        buf))))
                specs)
           ,@body)
       (mapc (lambda (buf)
               (when (buffer-live-p buf)
                 (kill-buffer buf)))
             codex-attn-test--buffers))))

(defmacro codex-attn-test--with-state (&rest body)
  "Run BODY with isolated provider state and internal indexes."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "codex-attn-test-" t))
          (codex-attn-state-dir (expand-file-name "codex/threads" root))
          (codex-attn-opencode-state-dir (expand-file-name "opencode/threads" root))
          (codex-attn-omp-state-dir (expand-file-name "omp/threads" root))
          (codex-attn-agy-state-dir (expand-file-name "agy/threads" root))
          (codex-attn-providers
           `((codex :state-dir ,codex-attn-state-dir :buffer-prefix "*codex: ")
             (opencode :state-dir ,codex-attn-opencode-state-dir :buffer-prefix "*opencode: ")
             (omp :state-dir ,codex-attn-omp-state-dir :buffer-prefix "*omp: ")
             (agy :state-dir ,codex-attn-agy-state-dir :buffer-prefix "*agy: ")))
          (codex-attn--emacs-instance-id "test-emacs")
          (codex-attn--pending-sessions nil)
          (codex-attn--actionable-session-list nil)
          (codex-attn--terminal-id->buffer (make-hash-table :test 'equal))
          (codex-attn--thread-id->buffer (make-hash-table :test 'equal))
          (codex-attn--sessions-by-buffer (make-hash-table :test 'eq))
          (codex-attn--state-cache (make-hash-table :test 'equal))
          (codex-attn--acknowledged-cache (make-hash-table :test 'equal))
          (codex-attn--snoozed-until (make-hash-table :test 'equal)))
     (unwind-protect
         (progn
           (make-directory codex-attn-state-dir t)
           (make-directory codex-attn-opencode-state-dir t)
           (make-directory codex-attn-omp-state-dir t)
           (make-directory codex-attn-agy-state-dir t)
           ,@body)
       (delete-directory root t))))

(defun codex-attn-test--write-state (dir thread &rest fields)
  (let ((file (expand-file-name (concat thread ".json") dir)))
    (with-temp-file file
      (insert (json-encode
               (append (list :thread_id thread
                             :provider "codex"
                             :pending_since 1
                             :last_event_ts 2)
                       fields))))
    file))

(ert-deftest codex-attn-recognizes-ghostel-buffer ()
  (codex-attn-test--with-buffers
      ((buf "*codex: repo*" "/tmp/codex-attn-test/" ghostel-mode))
    (should (eq (codex-attn--buffer-provider buf) 'codex))
    (should (codex-attn--provider-terminal-buffer-p buf 'codex))))

(ert-deftest codex-attn-agy-questions-prioritize-and-clear-on-visit ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((agy "*agy: same-project*" "/tmp/")
         (other "*agy: same-project*" "/tmp/"))
      (let* ((question-fields (list :request_id "question-1" :type "question-asked"
                                    :emacs_instance_id codex-attn--emacs-instance-id
                                    :terminal_id (buffer-local-value 'codex-attn-terminal-id agy)))
             (question (apply #'codex-attn-test--write-state
                              codex-attn-agy-state-dir "thread-question" question-fields)))
        (codex-attn-test--write-state
         codex-attn-agy-state-dir "thread-complete" :turn_id "turn-1"
         :emacs_instance_id codex-attn--emacs-instance-id
         :terminal_id (buffer-local-value 'codex-attn-terminal-id other))
        (let ((first (car (codex-attn-pending-sessions 'fifo))))
          (should (eq (codex-attn--buffer-for-session first) agy))
          (should (codex-attn-buffer-waiting-for-answer-p agy))
          (should-not (codex-attn-buffer-waiting-for-answer-p other)))
        (save-window-excursion
          (switch-to-buffer agy)
          (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) t)))
            (codex-attn--refresh)))
        (should-not (file-exists-p question))
        (should (codex-attn--turn-acknowledged-p question "question-1"))
        (apply #'codex-attn-test--write-state codex-attn-agy-state-dir "thread-question" question-fields)
        (codex-attn--refresh)
        (should-not (codex-attn-buffer-needs-attention-p agy))
        (should (codex-attn-buffer-needs-attention-p other))))))

(ert-deftest codex-attn-agy-failure-appears-in-attention-and-clears-on-visit ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((agy "*agy: failure-project*" "/tmp/"))
      (let* ((error-text "NOT_FOUND (code 404): Requested entity was not found.")
             (terminal-id (buffer-local-value 'codex-attn-terminal-id agy))
             (process-environment (codex-attn--environment-with-identity
                                   process-environment terminal-id))
             (transcript (expand-file-name "transcript.jsonl" root))
             (failure (expand-file-name "failure-agy-thread.json" codex-attn-agy-state-dir)))
        (write-region "" nil transcript)
        (with-temp-buffer
          (insert (json-encode
                   (list :hookEventName "Stop" :conversationId "agy-thread"
                         :terminationReason "ERROR" :error error-text
                         :transcriptPath transcript :fullyIdle :json-false)))
          (should (zerop (call-process-region
                          (point-min) (point-max) "python3" nil nil nil
                          (expand-file-name "codex-notify.py" codex-attn-test--config-directory)
                          "--provider" "agy" "--state-dir" codex-attn-agy-state-dir))))
        (let ((session (car (codex-attn-pending-sessions 'fifo))))
          (should (eq (codex-attn--buffer-for-session session) agy))
          (should (codex-attn-buffer-needs-attention-p agy))
          (should (string-match-p "Failed: NOT_FOUND" (codex-attn--format-session session)))
          (save-window-excursion
            (switch-to-buffer agy)
            (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) t)))
              (codex-attn--refresh)))
          (should-not (file-exists-p failure))
          (should (codex-attn--turn-acknowledged-p failure (plist-get session :turn_id))))))))

(ert-deftest codex-attn-shared-notifier-keeps-resolved-question-unread ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: question*" "/tmp/"))
      (let ((user-emacs-directory codex-attn-test--config-directory))
        (codex-attn-notify-question buf "question-asked" "thread-1" "request-1")
        (codex-attn--refresh)
        (should (codex-attn-buffer-waiting-for-answer-p buf))
        (codex-attn-notify-question buf "question-resolved" "thread-1" "request-1")
        (codex-attn--refresh)
        (should (codex-attn-buffer-needs-attention-p buf))
        (should-not (codex-attn-buffer-waiting-for-answer-p buf))
        (save-window-excursion
          (switch-to-buffer buf)
          (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) t)))
            (codex-attn--refresh)))
        (codex-attn-notify-question buf "question-asked" "thread-1" "request-1")
        (codex-attn--refresh)
        (should-not (codex-attn-buffer-needs-attention-p buf))
        (codex-attn-notify-question buf "question-asked" "thread-1" "request-2")
        (codex-attn--refresh)
        (should (codex-attn-buffer-waiting-for-answer-p buf))))))

(ert-deftest codex-attn-focused-codex-question-stays-pending-until-answered ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: question*" "/tmp/"))
      (let ((user-emacs-directory codex-attn-test--config-directory))
        (save-window-excursion
          (switch-to-buffer buf)
          (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) t)))
            (codex-attn-notify-question buf "question-asked" "thread-1" "request-1")
            (let* ((session (car (codex-attn-pending-sessions 'fifo)))
                   (file (plist-get session :file)))
              (should (codex-attn-buffer-waiting-for-answer-p buf))
              (codex-attn-jump-most-recent)
              (should (codex-attn-buffer-waiting-for-answer-p buf))
              (should-not (codex-attn--turn-acknowledged-p file "request-1"))
              (codex-attn-notify-question buf "question-resolved" "thread-1" "request-1")
              (codex-attn--refresh)
              (should-not (codex-attn-buffer-needs-attention-p buf))
              (should (codex-attn--turn-acknowledged-p file "request-1")))))))))

(ert-deftest codex-attn-recognizes-opencode-ghostel-buffer ()
  (codex-attn-test--with-buffers
      ((buf "*opencode: repo*" "/tmp/codex-attn-test/" ghostel-mode))
    (should (eq (codex-attn--buffer-provider buf) 'opencode))
    (should (codex-attn--provider-terminal-buffer-p buf 'opencode))))

(ert-deftest codex-attn-recognizes-omp-ghostel-buffer ()
  (codex-attn-test--with-buffers
      ((buf "*omp: repo*" "/tmp/codex-attn-test/" ghostel-mode))
    (should (eq (codex-attn--buffer-provider buf) 'omp))
    (should (codex-attn--provider-terminal-buffer-p buf 'omp))))

(ert-deftest codex-attn-maps-omp-notification-by-terminal-identity ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*omp: repo*" "/tmp/"))
      (let ((file
             (codex-attn-test--write-state
              codex-attn-omp-state-dir "omp-session"
              :provider "omp"
              :emacs_instance_id "test-emacs"
              :terminal_id (buffer-local-value 'codex-attn-terminal-id buf))))
        (codex-attn--refresh)
        (should (file-exists-p file))
        (should (= 1 (length codex-attn--pending-sessions)))
        (should (eq buf (codex-attn--buffer-for-session
                         (car codex-attn--pending-sessions))))))))

(ert-deftest codex-attn-public-buffer-status-api ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: public-api*" "/tmp/"))
      (puthash buf (list 'pending) codex-attn--sessions-by-buffer)
      (should (memq buf (codex-attn-buffers 'codex)))
      (should (eq (codex-attn-buffer-provider buf) 'codex))
      (should (equal (codex-attn-provider-buffer-prefix 'codex) "*codex: "))
      (should (codex-attn-buffer-needs-attention-p buf)))))

(ert-deftest codex-attn-state-change-hook-runs-after-indicator-update ()
  (let* ((calls 0)
         (codex-attn-state-change-hook
          (list (lambda () (setq calls (1+ calls))))))
    (cl-letf (((symbol-function 'codex-attn--start-blink) #'ignore)
              ((symbol-function 'codex-attn--stop-blink) #'ignore))
      (codex-attn--update-indicator))
    (should (= 1 calls))))

(ert-deftest codex-attn-ghostel-environment-has-stable-identities ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: repo*" "/tmp/"))
      (with-current-buffer buf
        (let ((terminal-id codex-attn-terminal-id))
          (should (member "CODEX_ATTN_EMACS_INSTANCE_ID=test-emacs"
                          ghostel-environment))
          (should (member (concat "CODEX_ATTN_TERMINAL_ID=" terminal-id)
                          ghostel-environment))
          (codex-attn--ghostel-setup)
          (should (equal terminal-id codex-attn-terminal-id))
          (should (= 1 (seq-count
                        (lambda (entry)
                          (string-prefix-p "CODEX_ATTN_TERMINAL_ID=" entry))
                        ghostel-environment))))))))

(ert-deftest codex-attn-terminal-id-selects-exact-buffer ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf1 "*codex: one*" "/tmp/")
         (buf2 "*codex: two*" "/tmp/"))
      (let ((session (list :provider 'codex
                           :thread_id "thread-1"
                           :cwd "/tmp/"
                           :emacs_instance_id "test-emacs"
                           :terminal_id (buffer-local-value
                                         'codex-attn-terminal-id buf2))))
        (should-not (eq buf1 (codex-attn--buffer-for-session session)))
        (should (eq buf2 (codex-attn--buffer-for-session session)))))))

(ert-deftest codex-attn-kill-buffer-cleans-owned-state ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: repo*" "/tmp/"))
      (let* ((terminal-id (buffer-local-value 'codex-attn-terminal-id buf))
             (file (codex-attn-test--write-state
                    codex-attn-state-dir "thread-1"
                    :emacs_instance_id "test-emacs"
                    :terminal_id terminal-id)))
        (codex-attn--refresh)
        (should (= 1 (length codex-attn--pending-sessions)))
        (should (eq buf (codex-attn--buffer-for-session
                         (car codex-attn--pending-sessions))))
        (kill-buffer buf)
        (should-not (file-exists-p file))
        (should-not codex-attn--pending-sessions)
        (should-not (gethash terminal-id codex-attn--terminal-id->buffer))))))

(ert-deftest codex-attn-multiple-kills-are-independent ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf1 "*codex: one*" "/tmp/")
         (buf2 "*codex: two*" "/tmp/"))
      (let* ((id1 (buffer-local-value 'codex-attn-terminal-id buf1))
             (id2 (buffer-local-value 'codex-attn-terminal-id buf2))
             (file1 (codex-attn-test--write-state
                     codex-attn-state-dir "thread-1"
                     :emacs_instance_id "test-emacs" :terminal_id id1))
             (file2 (codex-attn-test--write-state
                     codex-attn-state-dir "thread-2"
                     :emacs_instance_id "test-emacs" :terminal_id id2)))
        (codex-attn--refresh)
        (kill-buffer buf1)
        (should-not (file-exists-p file1))
        (should (file-exists-p file2))
        (should (= 1 (length codex-attn--pending-sessions)))
        (kill-buffer buf2)
        (should-not (file-exists-p file2))
        (should-not codex-attn--pending-sessions)))))

(ert-deftest codex-attn-kill-buffer-also-cleans-snoozed-state ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: repo*" "/tmp/"))
      (let* ((terminal-id (buffer-local-value 'codex-attn-terminal-id buf))
             (file (codex-attn-test--write-state
                    codex-attn-state-dir "thread-snoozed"
                    :emacs_instance_id "test-emacs"
                    :terminal_id terminal-id)))
        (codex-attn--refresh)
        (puthash file (+ (float-time) 60) codex-attn--snoozed-until)
        (codex-attn--refresh)
        (should-not codex-attn--pending-sessions)
        (kill-buffer buf)
        (should-not (file-exists-p file))
        (should (= 0 (hash-table-count codex-attn--state-cache)))))))

(ert-deftest codex-attn-late-notification-after-kill-is-orphaned ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: repo*" "/tmp/"))
      (let ((terminal-id (buffer-local-value 'codex-attn-terminal-id buf)))
        (kill-buffer buf)
        (let ((file (codex-attn-test--write-state
                     codex-attn-state-dir "thread-late"
                     :emacs_instance_id "test-emacs"
                     :terminal_id terminal-id)))
          (codex-attn--refresh)
          (should-not (file-exists-p file))
          (should-not codex-attn--pending-sessions))))))

(ert-deftest codex-attn-foreign-emacs-state-is-ignored-not-deleted ()
  (codex-attn-test--with-state
    (let ((file (codex-attn-test--write-state
                 codex-attn-state-dir "thread-foreign"
                 :emacs_instance_id "another-emacs"
                 :terminal_id "another-terminal")))
      (codex-attn--refresh)
      (should (file-exists-p file))
      (should-not codex-attn--pending-sessions)
      (should (= 1 (hash-table-count codex-attn--state-cache))))))

(ert-deftest codex-attn-shared-state-waits-for-thread-binding ()
  (codex-attn-test--with-state
    (let ((file (codex-attn-test--write-state
                 codex-attn-state-dir "thread-without-identity" :cwd "/tmp/")))
      (codex-attn--refresh)
      (should (file-exists-p file))
      (should-not codex-attn--pending-sessions)
      (should (= 1 (hash-table-count codex-attn--state-cache))))))

(ert-deftest codex-attn-thread-id-selects-shared-server-buffer ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf1 "*codex: one*" "/tmp/")
         (buf2 "*codex: two*" "/tmp/"))
      (codex-attn-bind-buffer-thread buf2 "thread-shared")
      (let ((file (codex-attn-test--write-state
                   codex-attn-state-dir "thread-shared" :cwd "/tmp/")))
        (codex-attn--refresh)
        (should (file-exists-p file))
        (should (= 1 (length codex-attn--pending-sessions)))
        (should-not (eq buf1 (codex-attn--buffer-for-session
                              (car codex-attn--pending-sessions))))
        (should (eq buf2 (codex-attn--buffer-for-session
                          (car codex-attn--pending-sessions))))))))

(ert-deftest codex-attn-proxy-notification-records-terminal-identity ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: proxy*" "/tmp/"))
      (codex-attn-notify-buffer buf 'codex "thread-proxy" "turn-proxy")
      (codex-attn--refresh)
      (let ((session (car codex-attn--pending-sessions)))
        (should (= 1 (length codex-attn--pending-sessions)))
        (should (equal (codex-attn--session-thread-id session) "thread-proxy"))
        (should (equal (plist-get session :turn_id) "turn-proxy"))
        (should (equal (codex-attn--session-emacs-instance-id session)
                       "test-emacs"))
        (should (eq buf (codex-attn--buffer-for-session session)))))))

(ert-deftest codex-attn-killing-remote-buffer-preserves-shared-state ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: remote*" "/tmp/"))
      (codex-attn-bind-buffer-thread buf "thread-remote")
      (let ((file (codex-attn-test--write-state
                   codex-attn-state-dir "thread-remote" :cwd "/tmp/")))
        (codex-attn--refresh)
        (kill-buffer buf)
        (should (file-exists-p file))
        (should-not (gethash "thread-remote"
                             codex-attn--thread-id->buffer))))))

(ert-deftest codex-attn-cache-does-not-reparse-unchanged-files ()
  (codex-attn-test--with-state
    (dotimes (number 1000)
      (codex-attn-test--write-state
       codex-attn-state-dir (format "thread-%04d" number)
       :emacs_instance_id "another-emacs"
       :terminal_id (format "terminal-%04d" number)))
    (let ((reads 0)
          (original (symbol-function 'codex-attn--read-session-file)))
      (cl-letf (((symbol-function 'codex-attn--read-session-file)
                 (lambda (provider file)
                   (setq reads (1+ reads))
                   (funcall original provider file))))
        (codex-attn--refresh)
        (should (= 1000 reads))
        (setq reads 0)
        (codex-attn--refresh)
        (should (= 0 reads))
        (should (= 1000 (hash-table-count codex-attn--state-cache)))))))

(ert-deftest codex-attn-window-hook-never-reconciles-filesystem ()
  (codex-attn-test--with-state
    (let ((codex-attn-mode t))
      (cl-letf (((symbol-function 'codex-attn--sync-state-cache)
                 (lambda () (ert-fail "window hook scanned filesystem"))))
        (codex-attn--on-buffer-visibility-change)))))

(ert-deftest codex-attn-refresh-bursts-use-one-timer ()
  (let ((codex-attn--refresh-timer nil)
        (codex-attn-refresh-delay 60))
    (unwind-protect
        (progn
          (codex-attn--schedule-refresh)
          (let ((timer codex-attn--refresh-timer))
            (codex-attn--schedule-refresh)
            (should (eq timer codex-attn--refresh-timer))))
      (when codex-attn--refresh-timer
        (cancel-timer codex-attn--refresh-timer)))))

(ert-deftest codex-attn-aborted-kill-keeps-state ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: repo*" "/tmp/"))
      (let* ((terminal-id (buffer-local-value 'codex-attn-terminal-id buf))
             (file (codex-attn-test--write-state
                    codex-attn-state-dir "thread-1"
                    :emacs_instance_id "test-emacs"
                    :terminal_id terminal-id))
             (reject (lambda () nil)))
        (codex-attn--refresh)
        (with-current-buffer buf
          (add-hook 'kill-buffer-query-functions reject nil t))
        (should-not (kill-buffer buf))
        (should (buffer-live-p buf))
        (should (file-exists-p file))
        (should (= 1 (length codex-attn--pending-sessions)))
        (with-current-buffer buf
          (remove-hook 'kill-buffer-query-functions reject t))))))

(ert-deftest codex-attn-resumed-thread-survives-old-terminal-identity ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: resumed*" "/tmp/"))
      (codex-attn-bind-buffer-thread buf "thread-resumed")
      (let ((file (codex-attn-test--write-state
                   codex-attn-state-dir "thread-resumed"
                   :emacs_instance_id "test-emacs"
                   :terminal_id "closed-terminal")))
        (codex-attn--refresh)
        (should (file-exists-p file))
        (should (codex-attn-buffer-needs-attention-p buf))))))

(ert-deftest codex-attn-unfocused-selected-buffer-keeps-attention ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: unfocused*" "/tmp/"))
      (save-window-excursion
        (switch-to-buffer buf)
        (let ((file (codex-attn-test--write-state
                     codex-attn-state-dir "thread-unfocused"
                     :emacs_instance_id "test-emacs"
                     :terminal_id (buffer-local-value 'codex-attn-terminal-id buf))))
          (cl-letf (((symbol-function 'frame-focus-state) (lambda (&optional _) nil)))
            (codex-attn--refresh)
            (should (file-exists-p file))
            (should (codex-attn-buffer-needs-attention-p buf)))
          (cl-letf (((symbol-function 'frame-focus-state) (lambda (&optional _) t)))
            (codex-attn--on-buffer-visibility-change)
            (codex-attn--refresh)
            (should-not (file-exists-p file))
            (should-not (codex-attn-buffer-needs-attention-p buf))))))))

(ert-deftest codex-attn-ack-old-event-preserves-new-completion ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: racing*" "/tmp/"))
      (codex-attn-bind-buffer-thread buf "thread-racing")
      (let ((file (codex-attn-test--write-state
                   codex-attn-state-dir "thread-racing" :turn_id "old")))
        (codex-attn--refresh)
        (let ((old (car codex-attn--pending-sessions)))
          (codex-attn-test--write-state
           codex-attn-state-dir "thread-racing" :turn_id "new-completion")
          (codex-attn--ack-session old)
          (should (file-exists-p file))
          (codex-attn--refresh)
          (should (equal "new-completion"
                         (plist-get (car codex-attn--pending-sessions) :turn_id))))))))

(ert-deftest codex-attn-watch-success-retains-reconciliation-poll ()
  (codex-attn-test--with-state
    (let ((codex-attn--watches nil)
          (codex-attn--poll-timer nil)
          (codex-attn--refresh-timer nil))
      (unwind-protect
          (cl-letf (((symbol-function 'file-notify-add-watch)
                     (lambda (&rest _) 'test-watch))
                    ((symbol-function 'file-notify-rm-watch) #'ignore))
            (codex-attn--start-watch)
            (should (= 4 (length codex-attn--watches)))
            (should (timerp codex-attn--poll-timer)))
        (codex-attn--stop-watch)))))

(ert-deftest codex-attn-poll-recovers-lost-watch-and-expired-snooze ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: polling*" "/tmp/"))
      (let ((codex-attn-mode t)
            (codex-attn-poll-interval 0.05)
            (codex-attn-refresh-delay 0.01)
            (codex-attn--watches nil)
            (codex-attn--poll-timer nil)
            (codex-attn--refresh-timer nil)
            (codex-attn--blink-timer nil))
        (unwind-protect
            (progn
              (codex-attn-bind-buffer-thread buf "thread-polling")
              (codex-attn--start-watch)
              ;; Simulate watches stopping after successful registration.
              (mapc #'file-notify-rm-watch codex-attn--watches)
              (let ((file (codex-attn-test--write-state
                           codex-attn-state-dir "thread-polling")))
                (let ((deadline (+ (float-time) 3)))
                  (while (and (not (codex-attn-buffer-needs-attention-p buf))
                              (< (float-time) deadline))
                    (accept-process-output nil 0.02)))
                (should (codex-attn-buffer-needs-attention-p buf))
                (puthash file (+ (float-time) 0.1) codex-attn--snoozed-until)
                (codex-attn--refresh)
                (should-not (codex-attn-buffer-needs-attention-p buf))
                ;; No new filesystem event should be needed to wake a snooze.
                (let ((deadline (+ (float-time) 3)))
                  (while (and (not (codex-attn-buffer-needs-attention-p buf))
                              (< (float-time) deadline))
                    (accept-process-output nil 0.02)))
                (should (codex-attn-buffer-needs-attention-p buf))))
          (codex-attn--stop-watch)
          (codex-attn--stop-blink))))))

(ert-deftest codex-attn-read-receipt-survives-cache-reset-and-late-duplicate ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: duplicate*" "/tmp/"))
      (codex-attn-bind-buffer-thread buf "thread-duplicate")
      (let ((file (codex-attn-test--write-state
                   codex-attn-state-dir "thread-duplicate" :turn_id "turn-read")))
        (codex-attn--refresh)
        (codex-attn--ack-session (car codex-attn--pending-sessions))
        (should-not (file-exists-p file))
        ;; Recreate the event with a fresh timestamp, as the shared hook can.
        ;; Empty caches also model a new Emacs process reading the receipts.
        (clrhash codex-attn--state-cache)
        (clrhash codex-attn--acknowledged-cache)
        (codex-attn-test--write-state
         codex-attn-state-dir "thread-duplicate" :turn_id "turn-read" :timestamp 99)
        (codex-attn--refresh)
        (should-not (codex-attn-buffer-needs-attention-p buf))
        (codex-attn-test--write-state
         codex-attn-state-dir "thread-duplicate" :turn_id "turn-new")
        (codex-attn--refresh)
        (should (codex-attn-buffer-needs-attention-p buf))))))

(ert-deftest codex-attn-proxy-duplicate-does-not-recreate-read-turn ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: proxy-duplicate*" "/tmp/"))
      (codex-attn-notify-buffer buf 'codex "thread-duplicate" "turn-read")
      (codex-attn--refresh)
      (codex-attn--ack-session (car codex-attn--pending-sessions))
      (codex-attn-notify-buffer buf 'codex "thread-duplicate" "turn-read")
      (codex-attn--refresh)
      (should-not (file-exists-p
                   (expand-file-name "thread-duplicate.json" codex-attn-state-dir)))
      (should-not (codex-attn-buffer-needs-attention-p buf)))))

(ert-deftest codex-attn-originating-terminal-wins-over-duplicate-thread-index ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((origin "*codex: origin*" "/tmp/")
         (duplicate "*codex: duplicate*" "/tmp/"))
      (codex-attn-bind-buffer-thread origin "thread-shared")
      (codex-attn-bind-buffer-thread duplicate "thread-shared")
      (should (eq duplicate (codex-attn--buffer-for-thread-id "thread-shared")))
      (let ((session (list :thread_id "thread-shared"
                           :emacs_instance_id "test-emacs"
                           :terminal_id (buffer-local-value 'codex-attn-terminal-id origin))))
        (should (eq origin (codex-attn--buffer-for-session session)))))))

(ert-deftest codex-attn-old-completion-never-rebinds-switched-terminal ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: switched*" "/tmp/"))
      (codex-attn-bind-buffer-thread buf "thread-current")
      (let ((session (list :thread_id "thread-old"
                           :emacs_instance_id "test-emacs"
                           :terminal_id (buffer-local-value 'codex-attn-terminal-id buf))))
        (should-not (codex-attn--buffer-for-session session))
        (should (equal "thread-current" (buffer-local-value 'codex-attn-thread-id buf)))))))

(ert-deftest codex-attn-standalone-terminal-can-learn-a-new-session ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*opencode: standalone*" "/tmp/"))
      (let ((session (list :thread_id "session-first"
                           :emacs_instance_id "test-emacs"
                           :terminal_id (buffer-local-value 'codex-attn-terminal-id buf))))
        (should (eq buf (codex-attn--buffer-for-session session)))
        (setq session (plist-put session :thread_id "session-next"))
        (should (eq buf (codex-attn--buffer-for-session session)))
        (should (equal "session-next" (buffer-local-value 'codex-attn-thread-id buf)))))))

(ert-deftest codex-attn-viewing-either-terminal-acknowledges-shared-thread ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((origin "*codex: origin*" "/tmp/")
         (viewed "*codex: viewed*" "/tmp/"))
      (codex-attn-bind-buffer-thread origin "thread-shared")
      (codex-attn-bind-buffer-thread viewed "thread-shared")
      (save-window-excursion
        (switch-to-buffer viewed)
        (let ((file (codex-attn-test--write-state
                     codex-attn-state-dir "thread-shared" :turn_id "turn-read"
                     :emacs_instance_id "test-emacs"
                     :terminal_id (buffer-local-value 'codex-attn-terminal-id origin))))
          (cl-letf (((symbol-function 'frame-focus-state) (lambda (&optional _) t)))
            (codex-attn--refresh))
          (should-not (file-exists-p file))
          (should-not codex-attn--pending-sessions)
          (should (codex-attn--turn-acknowledged-p file "turn-read")))))))

(ert-deftest codex-attn-jump-candidates-exclude-old-threads-in-switched-terminals ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((switched "*codex: switched*" "/tmp/")
         (live "*codex: live*" "/tmp/"))
      (codex-attn-bind-buffer-thread switched "thread-current")
      (codex-attn-bind-buffer-thread live "thread-live")
      (codex-attn-test--write-state
       codex-attn-state-dir "thread-old"
       :emacs_instance_id "test-emacs"
       :terminal_id (buffer-local-value 'codex-attn-terminal-id switched))
      (codex-attn-test--write-state codex-attn-state-dir "thread-live")
      (let ((candidates (codex-attn-pending-sessions 'fifo)))
        (should (= 1 (length candidates)))
        (should (equal "thread-live" (plist-get (car candidates) :thread_id)))))))

(ert-deftest codex-attn-jump-to-hidden-session-uses-selected-window ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: hidden*" "/tmp/"))
      (save-window-excursion
        (delete-other-windows)
        (let* ((source (selected-window))
               (other (split-window-right))
               (other-buffer (window-buffer other))
               (session (list :thread_id "thread-hidden")))
          (codex-attn-bind-buffer-thread buf "thread-hidden")
          (codex-attn--jump-to-session session)
          (should (eq source (selected-window)))
          (should (eq buf (window-buffer source)))
          (should (eq other-buffer (window-buffer other)))
          (should (= 2 (length (window-list)))))))))

(ert-deftest codex-attn-jump-to-visible-session-reuses-its-window ()
  (codex-attn-test--with-state
    (codex-attn-test--with-buffers
        ((buf "*codex: visible*" "/tmp/"))
      (save-window-excursion
        (delete-other-windows)
        (let* ((source (selected-window))
               (source-buffer (window-buffer source))
               (target (split-window-right))
               (session (list :thread_id "thread-visible")))
          (set-window-buffer target buf)
          (codex-attn-bind-buffer-thread buf "thread-visible")
          (codex-attn--jump-to-session session)
          (should (eq target (selected-window)))
          (should (eq source-buffer (window-buffer source)))
          (should (= 2 (length (window-list)))))))))

(provide 'codex-attn-tests)

;;; codex-attn-tests.el ends here
