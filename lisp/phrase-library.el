;;; phrase-library.el --- Save and insert reusable phrases -*- lexical-binding: t; -*-

;;; Commentary:
;; A persistent phrase library with minibuffer completion.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup phrase-library nil
  "Save and insert reusable phrases."
  :group 'editing)

(defcustom my/phrases-file (locate-user-emacs-file "phrases.eld")
  "File containing the saved phrases as a list of strings."
  :type 'file
  :group 'phrase-library)

(defun my/phrases--read (file)
  "Read the phrase list from FILE, or return nil if it doesn't exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix)
            (read-circle nil))
        (insert-file-contents file)
        (let ((phrases (condition-case nil
                           (read (current-buffer))
                         ((end-of-file invalid-read-syntax)
                          (user-error "Invalid phrase library in %s" file)))))
          (skip-chars-forward " \t\r\n")
          (unless (and (eobp) (proper-list-p phrases)
                       (cl-every #'stringp phrases))
            (user-error "Invalid phrase library in %s" file))
          (mapcar #'substring-no-properties phrases))))))

(defun my/phrases--write (file phrases)
  "Replace FILE atomically with PHRASES."
  (let ((temporary (make-temp-file
                    (expand-file-name ".phrases-" (file-name-directory file))))
        (coding-system-for-write 'utf-8-unix)
        (print-length nil)
        (print-level nil)
        (print-escape-newlines t)
        (print-escape-control-characters t))
    (unwind-protect
        (progn
          (with-temp-buffer
            (prin1 phrases (current-buffer))
            (insert "\n")
            (write-region nil nil temporary nil 'silent))
          (rename-file temporary file t))
      (when (file-exists-p temporary)
        (delete-file temporary)))))

(defun my/phrases--update (function)
  "Apply FUNCTION to the current phrase list and save it if changed."
  (let ((file (file-truename my/phrases-file)))
    (make-directory (file-name-directory file) t)
    (let ((already-locked (eq (file-locked-p file) t)))
      (unless already-locked
        (lock-file file))
      (unwind-protect
          (progn
            (when (and create-lockfiles (not (eq (file-locked-p file) t)))
              (user-error "Could not lock phrase library %s" file))
            (let* ((phrases (my/phrases--read file))
                   (updated (funcall function phrases)))
              (unless (equal phrases updated)
                (my/phrases--write file updated)
                t)))
        (unless already-locked
          (unlock-file file))))))

(defun my/phrases--choose (prompt)
  "Read a saved phrase with PROMPT."
  (let ((phrases (my/phrases--read my/phrases-file)))
    (unless phrases
      (user-error "No saved phrases; use M-x my/save-phrase first"))
    (let ((choice (completing-read prompt phrases nil t)))
      (or (assoc-string choice phrases)
          (and completion-ignore-case (assoc-string choice phrases t))
          (user-error "Choose a saved phrase")))))

;;;###autoload
(defun my/insert-phrase ()
  "Choose a saved phrase and insert it at point."
  (interactive "*")
  (insert (my/phrases--choose "Insert phrase: ")))

;;;###autoload
(defun my/save-phrase (beg end)
  "Save the text between BEG and END as a reusable phrase."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (user-error "Select a phrase first")))
  (let ((phrase (buffer-substring-no-properties beg end)))
    (when (string-empty-p phrase)
      (user-error "Select a phrase first"))
    (if (my/phrases--update (lambda (phrases)
                             (if (member phrase phrases)
                                 phrases
                               (cons phrase phrases))))
        (message "Phrase saved")
      (message "Phrase already saved"))))

;;;###autoload
(defun my/delete-phrase ()
  "Choose a phrase to remove from the library."
  (interactive)
  (let ((phrase (my/phrases--choose "Delete phrase: ")))
    (if (my/phrases--update (lambda (phrases) (remove phrase phrases)))
        (message "Phrase deleted")
      (message "Phrase already deleted"))))

(provide 'phrase-library)

;;; phrase-library.el ends here
