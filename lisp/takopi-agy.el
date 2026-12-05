;;; takopi-agy.el --- Emacs Ghostel relay helpers for Takopi Antigravity -*- lexical-binding: t; -*-

;;; Commentary:
;; Small `emacsclient'-callable helpers allowing Takopi to discover open
;; Codex/Antigravity terminal buffers and relay Telegram prompts into a live
;; Ghostel `*agy:*' buffer without spawning a competing `agy' process.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'codex-attn)

(declare-function ghostel-paste-string "ghostel" (string))
(declare-function ghostel-send-key "ghostel" (key &optional modifiers))

(defun takopi-agy--find-buffer-object (thread-id)
  "Return the live Ghostel `*agy:*' buffer bound to THREAD-ID, or nil."
  (when (and (stringp thread-id) (not (string-empty-p thread-id)))
    (cl-find-if
     (lambda (buf)
       (and (buffer-live-p buf)
            (with-current-buffer buf
              (and (derived-mode-p 'ghostel-mode)
                   (equal codex-attn-thread-id thread-id)))))
     (codex-attn-buffers 'agy))))

;;;###autoload
(defun takopi-agy-open-conversations ()
  "Return a JSON array of `[PROVIDER THREAD_ID]' pairs for open buffers."
  (let (entries)
    (dolist (buf (codex-attn-buffers))
      (when (buffer-live-p buf)
        (let ((tid (buffer-local-value 'codex-attn-thread-id buf))
              (provider (codex-attn-buffer-provider buf)))
          (when (and (stringp tid) (not (string-empty-p tid)))
            (push (vector (if provider (symbol-name provider) "codex") tid)
                  entries)))))
    (json-encode (vconcat (delete-dups (nreverse entries))))))

;;;###autoload
(defun takopi-agy-find-buffer (thread-id)
  "Return the buffer name of the live `*agy:*' Ghostel buffer for THREAD-ID."
  (when-let* ((buf (takopi-agy--find-buffer-object thread-id)))
    (buffer-name buf)))

;;;###autoload
(defun takopi-agy-send-prompt (thread-id prompt &optional model-slug)
  "Paste PROMPT into the live `*agy:*' Ghostel buffer for THREAD-ID and press Return.
When MODEL-SLUG is non-nil, prefix `/model MODEL-SLUG ' for a single-turn
model override without altering `settings.json'."
  (unless (and (stringp prompt) (not (string-empty-p (string-trim prompt))))
    (error "Cannot relay an empty prompt to Antigravity"))
  (let ((buf (takopi-agy--find-buffer-object thread-id)))
    (unless (buffer-live-p buf)
      (error "No live Emacs Antigravity Ghostel buffer for %s" thread-id))
    (with-current-buffer buf
      (let ((payload (if (and (stringp model-slug)
                              (not (string-empty-p model-slug)))
                         (format "/model %s %s" model-slug prompt)
                       prompt)))
        (ghostel-paste-string payload)
        (ghostel-send-key "return"))
      (buffer-name buf))))

;;;###autoload
(defun takopi-agy-cancel (thread-id)
  "Send Escape to the live `*agy:*' Ghostel buffer for THREAD-ID."
  (let ((buf (takopi-agy--find-buffer-object thread-id)))
    (if (buffer-live-p buf)
        (progn
          (with-current-buffer buf
            (ghostel-send-key "escape"))
          t)
      :json-false)))

(provide 'takopi-agy)
;;; takopi-agy.el ends here
