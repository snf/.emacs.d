;;; voice-metrics-tests.el --- Tests for spoken vs. written voice metrics -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)

(unless (fboundp 'ghostel-mode)
  (define-derived-mode ghostel-mode fundamental-mode "Ghostel"))

(add-to-list 'load-path
             (expand-file-name "../lisp"
                               (file-name-directory
                                (or load-file-name buffer-file-name))))

(require 'voice-metrics)
(require 'whisper-target)
(require 'codex-voice)

(defun voice-metrics-test--read-jsonl (file)
  "Read FILE as a list of parsed JSON plists."
  (when (file-exists-p file)
    (let ((json-object-type 'plist)
          (json-key-type 'keyword)
          (json-array-type 'list)
          (json-false :false)
          (json-null :null)
          rows)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (string-trim (buffer-substring-no-properties
                                    (line-beginning-position)
                                    (line-end-position)))))
            (unless (string-empty-p line)
              (push (json-read-from-string line) rows)))
          (forward-line 1)))
      (nreverse rows))))

(defmacro voice-metrics-test--with-temp-file (&rest body)
  "Run BODY with an isolated temporary `voice-metrics-file'."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "voice-metrics-test-" t))
          (voice-metrics-file (expand-file-name "events.jsonl" root))
          (voice-metrics-enabled t)
          (voice-metrics--allow-noninteractive t))
     (unwind-protect
         (progn ,@body)
       (delete-directory root t))))

(ert-deftest voice-metrics-initializes-and-records-without-raw-text ()
  (voice-metrics-test--with-temp-file
    (voice-metrics-ensure-initialized)
    ;; Calling twice must not duplicate the tracking_started line.
    (voice-metrics-ensure-initialized)
    (voice-metrics-record
     :source "codex-voice"
     :provider 'agy
     :thread-id "conv-123"
     :text "Please run the test suite.\n"
     :spoken-text "Por favor corre los tests"
     :recording-seconds 4.56
     :delivered t
     :submitted t
     :translated t
     :timestamp 1796860000.0)
    (let ((rows (voice-metrics-test--read-jsonl voice-metrics-file))
          (raw (with-temp-buffer
                 (insert-file-contents voice-metrics-file)
                 (buffer-string))))
      (should (= (length rows) 2))
      (should (equal (plist-get (nth 0 rows) :event) "tracking_started"))
      (let ((ev (nth 1 rows)))
        (should (equal (plist-get ev :event) "dictation"))
        (should (equal (plist-get ev :source) "codex-voice"))
        (should (equal (plist-get ev :provider) "agy"))
        (should (equal (plist-get ev :thread_id) "conv-123"))
        (should (= (plist-get ev :spoken_words) 5))
        (should (= (plist-get ev :words) 5))
        (should (= (plist-get ev :chars) 26))
        (should (= (plist-get ev :recording_seconds) 4.6))
        (should (eq (plist-get ev :delivered) t))
        (should (eq (plist-get ev :submitted) t))
        (should (eq (plist-get ev :translated) t))
        (should (stringp (plist-get ev :text_sha256)))
        (should (= (length (plist-get ev :text_sha256)) 64)))
      ;; Raw dictated or delivered prompt text must never be persisted.
      (should-not (string-match-p "Please run the test suite" raw))
      (should-not (string-match-p "Por favor corre" raw)))))

(ert-deftest voice-metrics-record-never-errors-on-unwritable-path ()
  (voice-metrics-test--with-temp-file
    (let ((voice-metrics-file "/dev/null/impossible/events.jsonl"))
      (should-not (voice-metrics-record :source "whisper" :text "hello world")))))

(ert-deftest voice-metrics-tracks-direct-whisper-in-agent-and-other-buffers ()
  (voice-metrics-test--with-temp-file
    (let* ((codex-attn-providers '((codex :buffer-prefix "*codex: ")
                                   (agy :buffer-prefix "*agy: ")))
           (agent-buf (generate-new-buffer "*codex: metrics-demo*"))
           (notes-buf (generate-new-buffer " *notes-demo*"))
           (stdout (get-buffer-create whisper--stdout-buffer-name))
           (whisper--ffmpeg-input-file nil))
      (unwind-protect
          (progn
            (with-current-buffer agent-buf
              (ghostel-mode)
              (setq-local codex-attn-thread-id "thread-abc")
              (setq my/whisper--target-buffer agent-buf
                    my/whisper--last-recording-seconds 6.2
                    whisper--marker (point-marker)))
            (with-current-buffer stdout
              (erase-buffer)
              (insert "hello from direct whisper"))
            (cl-letf (((symbol-function 'ghostel-send-string) #'ignore))
              (whisper--handle-transcription-output #'ignore))

            ;; Now dictate into a non-agent buffer.
            (with-current-buffer notes-buf
              (setq my/whisper--target-buffer notes-buf
                    my/whisper--last-recording-seconds 2.0
                    whisper--marker (point-marker)))
            (with-current-buffer stdout
              (erase-buffer)
              (insert "plain note"))
            (whisper--handle-transcription-output #'ignore)

            ;; File transcription must be ignored.
            (let ((whisper--ffmpeg-input-file "/tmp/sample.mp3"))
              (with-current-buffer notes-buf
                (setq my/whisper--target-buffer notes-buf
                      whisper--marker (point-marker)))
              (with-current-buffer stdout
                (erase-buffer)
                (insert "from file"))
              (whisper--handle-transcription-output #'ignore))

            (let* ((rows (voice-metrics-test--read-jsonl voice-metrics-file))
                   (events (cl-remove-if-not
                            (lambda (r) (equal (plist-get r :event) "dictation"))
                            rows)))
              (should (= (length events) 2))
              (should (equal (plist-get (nth 0 events) :provider) "codex"))
              (should (equal (plist-get (nth 0 events) :thread_id) "thread-abc"))
              (should (equal (plist-get (nth 0 events) :source) "whisper"))
              (should (= (plist-get (nth 0 events) :words) 4))
              (should (= (plist-get (nth 0 events) :recording_seconds) 6.2))
              (should (equal (plist-get (nth 1 events) :provider) "other"))
              (should (= (plist-get (nth 1 events) :words) 2))))
        (setq my/whisper--target-buffer nil
              my/whisper--last-recording-seconds nil)
        (dolist (buf (list agent-buf notes-buf stdout))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest voice-metrics-tracks-codex-voice-formatter-delivery ()
  (voice-metrics-test--with-temp-file
    (let* ((codex-attn-providers '((agy :buffer-prefix "*agy: ")))
           (target (generate-new-buffer "*agy: metrics-test*"))
           (out-buf (generate-new-buffer " *fake-agy-out*"))
           (err-buf (generate-new-buffer " *fake-agy-err*"))
           (proc (make-process :name "fake-agy-formatter"
                               :command (list "true")
                               :buffer out-buf
                               :stderr err-buf
                               :noquery t)))
      (unwind-protect
          (progn
            (with-current-buffer target
              (ghostel-mode)
              (setq-local codex-attn-thread-id "conv-voice-1"))
            (while (process-live-p proc)
              (accept-process-output proc 0.05))
            (with-current-buffer out-buf
              (erase-buffer)
              (insert (json-encode
                       '((status . "SUCCESS")
                         (response . "Check why the parser skipped line 42")
                         (conversation_id . "ephemeral-1")))))
            (process-put proc 'codex-voice-error-buffer err-buf)
            (process-put proc 'codex-voice-target target)
            (process-put proc 'codex-voice-submit t)
            (process-put proc 'codex-voice-provider 'agy)
            (process-put proc 'codex-voice-dictation "Revisa por qué el parser saltó la línea 42")
            (process-put proc 'codex-voice-recording-seconds 9.3)
            (process-put proc 'codex-voice-thread-id "conv-voice-1")
            (cl-letf (((symbol-function 'ghostel-paste-string) #'ignore)
                      ((symbol-function 'ghostel-send-key) #'ignore)
                      ((symbol-function 'codex-voice--cleanup-agy-conversation) #'ignore))
              (codex-voice--formatter-finished proc "finished\n"))
            (let* ((rows (voice-metrics-test--read-jsonl voice-metrics-file))
                   (events (cl-remove-if-not
                            (lambda (r) (equal (plist-get r :event) "dictation"))
                            rows)))
              (should (= (length events) 1))
              (let ((ev (car events)))
                (should (equal (plist-get ev :source) "codex-voice"))
                (should (equal (plist-get ev :provider) "agy"))
                (should (equal (plist-get ev :thread_id) "conv-voice-1"))
                (should (= (plist-get ev :spoken_words) 9))
                (should (= (plist-get ev :words) 7))
                (should (= (plist-get ev :recording_seconds) 9.3))
                (should (eq (plist-get ev :delivered) t))
                (should (eq (plist-get ev :submitted) t)))))
        (dolist (buf (list target out-buf err-buf))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest voice-metrics-report-renders-buffer ()
  (voice-metrics-test--with-temp-file
    (let* ((codex-hist (expand-file-name "codex-history.jsonl" root))
           (agy-hist (expand-file-name "agy-history.jsonl" root))
           (voice-metrics-codex-history-file codex-hist)
           (voice-metrics-agy-history-file agy-hist)
           (now (float-time)))
      (voice-metrics-record
       :source "codex-voice"
       :provider 'codex
       :thread-id "t1"
       :text "Ship the feature now"
       :spoken-text "Saca la funcionalidad ahora"
       :recording-seconds 5.0
       :delivered t
       :submitted t
       :translated t
       :timestamp (- now 30))
      (with-temp-file codex-hist
        (insert (json-encode `((session_id . "t1")
                               (ts . ,(floor (- now 28)))
                               (text . "Ship the feature now")))
                "\n"
                (json-encode `((session_id . "t1")
                               (ts . ,(floor (- now 10)))
                               (text . "Typed follow up")))
                "\n"))
      (with-temp-file agy-hist (insert ""))
      (let ((report-text (voice-metrics--render-report "since")))
        (should (string-match-p "Spoken vs. Written Agent Input Metrics" report-text))
        (should (string-match-p "Codex" report-text))
        (should (string-match-p "50\\.0%" report-text))))))

(provide 'voice-metrics-tests)

;;; voice-metrics-tests.el ends here
