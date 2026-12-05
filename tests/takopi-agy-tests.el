;;; takopi-agy-tests.el --- ERT tests for takopi-agy and SessionStart binding -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'json)

(unless (fboundp 'ghostel-mode)
  (define-derived-mode ghostel-mode fundamental-mode "Ghostel"))

(add-to-list 'load-path
             (expand-file-name "../lisp"
                               (file-name-directory
                                (or load-file-name buffer-file-name))))
(require 'codex-attn)
(require 'takopi-agy)

(ert-deftest takopi-agy-open-conversations-and-relay ()
  (let* ((buf-codex (generate-new-buffer "*codex: alpha*"))
         (buf-agy (generate-new-buffer "*agy: beta*"))
         (pasted nil)
         (keys nil))
    (unwind-protect
        (progn
          (with-current-buffer buf-codex
            (ghostel-mode)
            (setq-local codex-attn-thread-id "codex-t1"))
          (with-current-buffer buf-agy
            (ghostel-mode)
            (setq-local codex-attn-thread-id "agy-t1"))
          (let ((pairs (json-read-from-string (takopi-agy-open-conversations))))
            (should (cl-find ["codex" "codex-t1"] pairs :test #'equal))
            (should (cl-find ["agy" "agy-t1"] pairs :test #'equal)))
          (should (equal (takopi-agy-find-buffer "agy-t1") (buffer-name buf-agy)))
          (should-not (takopi-agy-find-buffer "codex-t1"))
          (cl-letf (((symbol-function 'ghostel-paste-string)
                     (lambda (s) (push s pasted)))
                    ((symbol-function 'ghostel-send-key)
                     (lambda (k &optional _m) (push k keys))))
            (should (equal (takopi-agy-send-prompt "agy-t1" "hello\nworld" "gemini-4-neon-xhigh")
                           (buffer-name buf-agy)))
            (should (equal (car pasted) "/model gemini-4-neon-xhigh hello\nworld"))
            (should (equal (car keys) "return"))
            (should (eq (takopi-agy-cancel "agy-t1") t))
            (should (equal (car keys) "escape"))))
      (when (buffer-live-p buf-codex) (kill-buffer buf-codex))
      (when (buffer-live-p buf-agy) (kill-buffer buf-agy)))))

(ert-deftest codex-attn-session-started-binds-thread-without-alert ()
  (let* ((root (make-temp-file "codex-attn-ss-" t))
         (codex-attn-state-dir (expand-file-name "codex/threads" root))
         (codex-attn-opencode-state-dir (expand-file-name "opencode/threads" root))
         (codex-attn-omp-state-dir (expand-file-name "omp/threads" root))
         (codex-attn-agy-state-dir (expand-file-name "agy/threads" root))
         (codex-attn-providers
          `((codex :state-dir ,codex-attn-state-dir :buffer-prefix "*codex: ")
            (agy :state-dir ,codex-attn-agy-state-dir :buffer-prefix "*agy: ")))
         (codex-attn--emacs-instance-id "test-emacs")
         (codex-attn--pending-sessions nil)
         (codex-attn--actionable-session-list nil)
         (codex-attn--terminal-id->buffer (make-hash-table :test 'equal))
         (codex-attn--thread-id->buffer (make-hash-table :test 'equal))
         (codex-attn--sessions-by-buffer (make-hash-table :test 'eq))
         (codex-attn--state-cache (make-hash-table :test 'equal))
         (codex-attn--acknowledged-cache (make-hash-table :test 'equal))
         (codex-attn--snoozed-until (make-hash-table :test 'equal))
         (buf (generate-new-buffer "*agy: demo*")))
    (unwind-protect
        (progn
          (make-directory codex-attn-agy-state-dir t)
          (with-current-buffer buf
            (ghostel-mode)
            (setq-local codex-attn-terminal-id "term-1")
            (puthash "term-1" buf codex-attn--terminal-id->buffer))
          (let ((binding-file (expand-file-name "binding-agy-new.json" codex-attn-agy-state-dir)))
            (with-temp-file binding-file
              (insert (json-encode
                       '((state_version . 3)
                         (type . "session-started")
                         (thread_id . "agy-new")
                         (provider . "agy")
                         (emacs_instance_id . "test-emacs")
                         (terminal_id . "term-1")))))
            (let ((sessions (codex-attn--read-state-dir)))
              (should (null sessions))
              (should (equal (buffer-local-value 'codex-attn-thread-id buf) "agy-new"))
              (should-not (file-exists-p binding-file)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory root t))))

(provide 'takopi-agy-tests)
;;; takopi-agy-tests.el ends here
