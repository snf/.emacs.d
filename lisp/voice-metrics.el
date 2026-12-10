;;; voice-metrics.el --- Track spoken vs. written agent input -*- lexical-binding: t; -*-

;;; Commentary:
;; Lightweight, non-intrusive append-only logging for Whisper dictation,
;; `codex-voice', and `codex-chatty', plus an on-demand report comparing spoken
;; vs. typed input for Codex and Antigravity.
;;
;; Only metadata, word/character counts, recording duration, and a SHA-256 hash
;; of normalized delivered text are persisted — raw prompt text is not stored.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(declare-function codex-attn-buffer-provider "codex-attn" (buffer))

(defgroup voice-metrics nil
  "Track spoken vs. written input to Codex and Antigravity."
  :group 'tools)

(defcustom voice-metrics-enabled t
  "When non-nil, record completed Whisper/voice dictation events."
  :type 'boolean)

(defcustom voice-metrics-file
  (locate-user-emacs-file ".cache/voice-metrics/events.jsonl")
  "Append-only JSONL file where voice dictation metrics are stored."
  :type 'file)

(defcustom voice-metrics-codex-history-file
  (expand-file-name "history.jsonl" (or (getenv "CODEX_HOME") "~/.codex/"))
  "Codex CLI prompt history file used for spoken-vs-written reports."
  :type 'file)

(defcustom voice-metrics-agy-history-file
  (expand-file-name "~/.gemini/antigravity-cli/history.jsonl")
  "Antigravity CLI prompt history file used for spoken-vs-written reports."
  :type 'file)

(defcustom voice-metrics-python-program "python3"
  "Python executable used to compute the voice metrics report."
  :type 'string)

(defcustom voice-metrics-default-range "since"
  "Default time range shown by `voice-metrics-report'.
Valid values are \"today\", \"7d\", \"30d\", \"since\", and \"all\"."
  :type '(choice (const :tag "Since tracking started" "since")
                 (const :tag "Today" "today")
                 (const :tag "Last 7 days" "7d")
                 (const :tag "Last 30 days" "30d")
                 (const :tag "All history" "all")))

(defconst voice-metrics--report-script
  (expand-file-name "voice-metrics-report.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Path to the report aggregation helper script.")

(defvar voice-metrics--allow-noninteractive nil
  "When non-nil, allow recording in noninteractive Emacs sessions (for tests).")

(defvar-local voice-metrics--current-range nil
  "Active range displayed in the `*Voice Metrics*' buffer.")

(defun voice-metrics--active-p ()
  "Return non-nil when voice metrics should be written."
  (and voice-metrics-enabled
       (stringp voice-metrics-file)
       (not (string-empty-p voice-metrics-file))
       (or (not noninteractive) voice-metrics--allow-noninteractive)))

(defun voice-metrics--normalize-text (text)
  "Return TEXT trimmed with runs of whitespace collapsed to single spaces."
  (if (stringp text)
      (string-trim (replace-regexp-in-string "[ \t\r\n]+" " " text))
    ""))

(defun voice-metrics--count-words (text)
  "Return the number of whitespace-delimited words in TEXT."
  (let ((normalized (voice-metrics--normalize-text text)))
    (if (string-empty-p normalized)
        0
      (length (split-string normalized " " t)))))

(defun voice-metrics--count-chars (text)
  "Return the trimmed character length of TEXT."
  (if (stringp text)
      (length (string-trim text))
    0))

(defun voice-metrics--text-hash (text)
  "Return SHA-256 hex digest of normalized TEXT, or nil when empty."
  (let ((normalized (voice-metrics--normalize-text text)))
    (unless (string-empty-p normalized)
      (secure-hash 'sha256 (encode-coding-string normalized 'utf-8)))))

(defun voice-metrics--provider-name (provider target)
  "Resolve provider string for PROVIDER or TARGET buffer."
  (let ((resolved
         (or provider
             (and (buffer-live-p target)
                  (fboundp 'codex-attn-buffer-provider)
                  (codex-attn-buffer-provider target)))))
    (cond
     ((symbolp resolved) (if resolved (symbol-name resolved) "other"))
     ((and (stringp resolved) (not (string-empty-p resolved)))
      (downcase resolved))
     (t "other"))))

(defun voice-metrics--thread-id (thread-id target)
  "Resolve thread id string from THREAD-ID or TARGET buffer."
  (or (and (stringp thread-id) (not (string-empty-p thread-id)) thread-id)
      (when (buffer-live-p target)
        (let ((val (and (local-variable-p 'codex-attn-thread-id target)
                        (buffer-local-value 'codex-attn-thread-id target))))
          (and (stringp val) (not (string-empty-p val)) val)))))

(defun voice-metrics--append-json (alist)
  "Append ALIST as one JSON line to `voice-metrics-file', silently."
  (when (voice-metrics--active-p)
    (condition-case nil
        (let* ((file (expand-file-name voice-metrics-file))
               (dir (file-name-directory file))
               (existed (file-exists-p file))
               (line (concat (json-encode alist) "\n"))
               (coding-system-for-write 'utf-8-unix)
               (inhibit-message t))
          (unless (file-directory-p dir)
            (make-directory dir t)
            (ignore-errors (set-file-modes dir #o700)))
          (write-region line nil file t 'silent)
          (unless existed
            (ignore-errors (set-file-modes file #o600)))
          t)
      (error nil))))

;;;###autoload
(defun voice-metrics-ensure-initialized ()
  "Create `voice-metrics-file' with a `tracking_started' marker if missing.
Safe to call at startup; does nothing if the file already exists or tracking is
disabled."
  (when (and (voice-metrics--active-p)
             (not (file-exists-p (expand-file-name voice-metrics-file))))
    (voice-metrics--append-json
     `((v . 1)
       (event . "tracking_started")
       (ts . ,(float-time))))))

;;;###autoload
(cl-defun voice-metrics-record (&key source provider target thread-id
                                     text spoken-text recording-seconds
                                     (delivered t) submitted translated
                                     timestamp)
  "Record one completed voice dictation event.

This function never signals errors and never prompts, so it cannot disrupt
dictation or terminal delivery."
  (when (voice-metrics--active-p)
    (condition-case nil
        (let* ((delivered-text (if (stringp text) (string-trim text) ""))
               (raw-text (if (stringp spoken-text)
                             (string-trim spoken-text)
                           delivered-text))
               (chars (voice-metrics--count-chars delivered-text))
               (words (voice-metrics--count-words delivered-text))
               (spoken-chars (voice-metrics--count-chars raw-text))
               (spoken-words (voice-metrics--count-words raw-text)))
          (when (or (> chars 0) (> spoken-chars 0))
            (voice-metrics-ensure-initialized)
            (let* ((provider-str (voice-metrics--provider-name provider target))
                   (tid (voice-metrics--thread-id thread-id target))
                   (buf-name (when (buffer-live-p target) (buffer-name target)))
                   (mode-name (when (buffer-live-p target)
                                (symbol-name (buffer-local-value 'major-mode target))))
                   (duration (when (and (numberp recording-seconds)
                                        (>= recording-seconds 0))
                               (/ (round (* 10.0 recording-seconds)) 10.0)))
                   (hash (voice-metrics--text-hash delivered-text))
                   (payload
                    `((v . 1)
                      (event . "dictation")
                      (ts . ,(or timestamp (float-time)))
                      (source . ,(if (symbolp source) (symbol-name source)
                                   (or source "whisper")))
                      (provider . ,provider-str)
                      (thread_id . ,(or tid :json-null))
                      (buffer . ,(or buf-name :json-null))
                      (major_mode . ,(or mode-name :json-null))
                      (delivered . ,(if delivered t :json-false))
                      (submitted . ,(if submitted t :json-false))
                      (translated . ,(if translated t :json-false))
                      (recording_seconds . ,(or duration :json-null))
                      (spoken_chars . ,spoken-chars)
                      (spoken_words . ,spoken-words)
                      (chars . ,chars)
                      (words . ,words)
                      (text_sha256 . ,(or hash :json-null)))))
              (voice-metrics--append-json payload))))
      (error nil))))

(defvar voice-metrics-report-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'voice-metrics-report-refresh)
    (define-key map (kbd "d") #'voice-metrics-report-select-range)
    (define-key map (kbd "1") (lambda () (interactive) (voice-metrics-report "today")))
    (define-key map (kbd "2") (lambda () (interactive) (voice-metrics-report "7d")))
    (define-key map (kbd "3") (lambda () (interactive) (voice-metrics-report "30d")))
    (define-key map (kbd "4") (lambda () (interactive) (voice-metrics-report "since")))
    (define-key map (kbd "5") (lambda () (interactive) (voice-metrics-report "all")))
    map)
  "Keymap for `voice-metrics-report-mode'.")

(define-derived-mode voice-metrics-report-mode special-mode "VoiceMetrics"
  "Major mode for viewing spoken vs. written agent input metrics.

\\{voice-metrics-report-mode-map}"
  (setq-local truncate-lines t))

(defun voice-metrics--render-report (range)
  "Run the report helper script for RANGE and return formatted text."
  (let ((python (executable-find voice-metrics-python-program)))
    (unless python
      (user-error "Python executable not found: %s" voice-metrics-python-program))
    (unless (file-readable-p voice-metrics--report-script)
      (user-error "Report script not found: %s" voice-metrics--report-script))
    (with-temp-buffer
      (let ((status
             (process-file
              python nil (list (current-buffer) t) nil
              voice-metrics--report-script
              "--events" (expand-file-name voice-metrics-file)
              "--codex-history" (expand-file-name voice-metrics-codex-history-file)
              "--agy-history" (expand-file-name voice-metrics-agy-history-file)
              "--range" range)))
        (unless (zerop status)
          (user-error "Voice metrics report failed: %s"
                      (string-trim (buffer-string))))
        (buffer-string)))))

;;;###autoload
(defun voice-metrics-report (&optional range)
  "Display spoken vs. written metrics for Codex and Antigravity.

RANGE is one of \"today\", \"7d\", \"30d\", \"since\", or \"all\".
With a prefix argument, prompt for RANGE."
  (interactive
   (list (when current-prefix-arg
           (completing-read "Range: " '("since" "today" "7d" "30d" "all") nil t))))
  (let* ((selected (or range voice-metrics-default-range "since"))
         (text (voice-metrics--render-report selected))
         (buffer (get-buffer-create "*Voice Metrics*")))
    (with-current-buffer buffer
      (voice-metrics-report-mode)
      (setq voice-metrics--current-range selected)
      (setq header-line-format
            (format " Voice Metrics [%s]  |  1:today  2:7d  3:30d  4:since  5:all  |  g:refresh  q:quit"
                    selected))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun voice-metrics-report-refresh ()
  "Refresh the current `*Voice Metrics*' buffer."
  (interactive)
  (voice-metrics-report (or voice-metrics--current-range voice-metrics-default-range)))

(defun voice-metrics-report-select-range ()
  "Choose a new time range for `*Voice Metrics*'."
  (interactive)
  (let ((range (completing-read "Range: " '("since" "today" "7d" "30d" "all") nil t)))
    (voice-metrics-report range)))

(provide 'voice-metrics)

;;; voice-metrics.el ends here
