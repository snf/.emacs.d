;;; codex-voice-tests.el --- Tests for context-aware Codex voice follow-ups -*- lexical-binding: t; -*-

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
(require 'codex-voice)

(ert-deftest codex-voice-does-not-clear-whispers-default-audio-path ()
  "Loading voice support before Whisper must retain Whisper's WAV filename."
  (require 'whisper)
  (should (stringp whisper--temp-file))
  (should (not (string-empty-p whisper--temp-file))))

(defmacro codex-voice-test--with-target (&rest body)
  "Run BODY in an isolated Codex Ghostel buffer with saved context."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "codex-voice-test-" t))
          (codex-voice-context-dir root)
          (codex-attn-providers
           '((codex :buffer-prefix "*codex: ")))
          (buffer (generate-new-buffer "*codex: voice-test*")))
     (unwind-protect
         (with-current-buffer buffer
           (ghostel-mode)
           (setq-local codex-attn-terminal-id "terminal-voice")
           (setq-local codex-attn-thread-id "thread-voice")
           (with-temp-file (expand-file-name "thread-voice.json" root)
             (insert
              (json-encode
               '((thread_id . "thread-voice")
                 (provider . "codex")
                 (terminal_id . "terminal-voice")
                 (last_user_message . "Which behavior do you want?")
                 (last_assistant_message . "Choose automatic or review.")))))
           ,@body)
       (when (buffer-live-p buffer)
         (kill-buffer buffer))
       (delete-directory root t))))

(ert-deftest codex-voice-reads-exact-thread-context ()
  (codex-voice-test--with-target
    (let ((context (codex-voice--read-context (current-buffer))))
      (should (equal (plist-get context :thread_id) "thread-voice"))
      (should (equal (plist-get context :last_assistant_message)
                     "Choose automatic or review.")))))

(ert-deftest codex-voice-falls-back-to-live-terminal-context ()
  (codex-voice-test--with-target
    (delete-file (codex-voice--context-file (current-buffer)))
    (erase-buffer)
    (insert "Older output that remains in the terminal.\n"
            "Latest Codex progress update.")
    (let ((codex-voice-live-context-max-chars 40))
      (let ((context (codex-voice--read-context (current-buffer))))
        (should (equal (plist-get context :context_version) 0))
        (should (equal (plist-get context :thread_id) "thread-voice"))
        (should (equal (plist-get context :terminal_id) "terminal-voice"))
        (should (string-match-p "Latest Codex progress update"
                                (plist-get context :last_assistant_message)))
        (should (<= (length (plist-get context :last_assistant_message))
                    40))))))

(ert-deftest codex-voice-prompt-includes-conversation-and-dictation ()
  (codex-voice-test--with-target
    (let ((prompt
           (codex-voice--formatter-prompt
            (codex-voice--read-context (current-buffer))
            "Automático, pero luego podemos revisar")))
      (should (string-match-p "Choose automatic or review" prompt))
      (should (string-match-p "Which behavior do you want" prompt))
      (should (string-match-p "Autom.tico, pero luego podemos revisar" prompt))
      (should (string-match-p "there are no repeated points" prompt))
      (should (string-match-p "words that are weirdly translated" prompt))
      (should (string-match-p "Output only the finished user response" prompt)))))

(ert-deftest codex-voice-prompt-keeps-only-last-legacy-user-message ()
  (let ((prompt
         (codex-voice--formatter-prompt
          '(:input_messages ("old request" "most recent request")
            :last_assistant_message "Latest Codex response")
          "Sí")))
    (should (string-match-p "most recent request" prompt))
    (should-not (string-match-p "old request" prompt))))

(ert-deftest codex-voice-uses-terra-6-1-with-xhigh-reasoning ()
  (let ((command (codex-voice--formatter-command)))
    (should (member "gpt-6.1-terra" command))
    (should (member "model_reasoning_effort=\"xhigh\"" command))))

(ert-deftest codex-voice-follows-configured-codex-runtime ()
  "The default formatter must use the configured runtime rather than PATH."
  (let ((codex-app-server-codex-program "/configured/release/bin/codex"))
    (should (equal (car (codex-voice--formatter-command))
                   codex-app-server-codex-program))
    (setq codex-app-server-codex-program "/next/release/bin/codex")
    (should (equal (car (codex-voice--formatter-command))
                   codex-app-server-codex-program))))

(ert-deftest codex-voice-delivers-with-bracketed-paste-and-return ()
  (codex-voice-test--with-target
    (let (pasted keys)
      (cl-letf (((symbol-function 'ghostel-paste-string)
                 (lambda (text) (setq pasted text)))
                ((symbol-function 'ghostel-send-key)
                 (lambda (key &optional _mods) (push key keys))))
        (codex-voice--deliver (current-buffer) "Polished follow-up" t))
      (should (equal pasted "Polished follow-up"))
      (should (equal keys '("return"))))))

(ert-deftest codex-voice-review-mode-does-not-submit ()
  (codex-voice-test--with-target
    (let (pasted submitted)
      (cl-letf (((symbol-function 'ghostel-paste-string)
                 (lambda (text) (setq pasted text)))
                ((symbol-function 'ghostel-send-key)
                 (lambda (&rest _) (setq submitted t))))
        (codex-voice--deliver (current-buffer) "Review me" nil))
      (should (equal pasted "Review me"))
      (should-not submitted))))

(ert-deftest codex-voice-clear-capture-releases-timer-and-target-hook ()
  (codex-voice-test--with-target
    (let ((codex-voice--capture nil)
          (codex-voice-capture-timeout 3600))
      (unwind-protect
          (let* ((capture
                  (codex-voice--install-capture
                   (current-buffer)
                   (codex-voice--read-context (current-buffer))
                   t))
                 (timer (plist-get capture :timer)))
            (should (timerp timer))
            (should
             (memq #'codex-voice--capture-target-killed kill-buffer-hook))
            (codex-voice--clear-capture)
            (should-not codex-voice--capture)
            (should-not (memq timer timer-list))
            (should-not
             (memq #'codex-voice--capture-target-killed kill-buffer-hook)))
        (codex-voice--clear-capture)))))

(ert-deftest codex-voice-capture-timeout-releases-stale-context ()
  (codex-voice-test--with-target
    (let ((codex-voice--capture nil)
          (codex-voice-capture-timeout 3600))
      (unwind-protect
          (let ((capture
                 (codex-voice--install-capture
                  (current-buffer)
                  (codex-voice--read-context (current-buffer))
                  t)))
            (codex-voice--capture-expired capture)
            (should-not codex-voice--capture))
        (codex-voice--clear-capture)))))

(ert-deftest codex-voice-allows-an-unlimited-capture ()
  "A nil capture timeout does not schedule an automatic cancellation."
  (codex-voice-test--with-target
    (let ((codex-voice--capture nil)
          (codex-voice-capture-timeout nil))
      (unwind-protect
          (let ((capture
                 (codex-voice--install-capture
                  (current-buffer)
                  (codex-voice--read-context (current-buffer))
                  t)))
            (should-not (plist-get capture :timer)))
        (codex-voice--clear-capture)))))

(ert-deftest codex-voice-cancel-command-cancels-active-capture ()
  "The public cancellation command delegates to capture cleanup."
  (let ((codex-voice--capture 'active-capture)
        cancelled)
    (cl-letf (((symbol-function 'whisper-recording-p) (lambda () t))
              ((symbol-function 'codex-voice--cancel-capture)
               (lambda (&rest _) (setq cancelled t))))
      (codex-voice-cancel-dictation)
      (should cancelled))))

(ert-deftest codex-voice-target-kill-releases-capture ()
  (codex-voice-test--with-target
    (let ((codex-voice--capture nil)
          (codex-voice-capture-timeout 3600))
      (unwind-protect
          (progn
            (codex-voice--install-capture
             (current-buffer)
             (codex-voice--read-context (current-buffer))
             t)
            (codex-voice--capture-target-killed)
            (should-not codex-voice--capture)
            (should-not
             (memq #'codex-voice--capture-target-killed kill-buffer-hook)))
        (codex-voice--clear-capture)))))

(ert-deftest codex-voice-whisper-error-releases-capture ()
  (codex-voice-test--with-target
    (let ((codex-voice--capture nil)
          (codex-voice-capture-timeout 3600))
      (unwind-protect
          (let ((capture
                 (codex-voice--install-capture
                  (current-buffer)
                  (codex-voice--read-context (current-buffer))
                  t)))
            (cl-letf (((symbol-function 'whisper-run)
                       (lambda (&rest _) (error "simulated Whisper failure"))))
              (should-error (codex-voice--run-whisper-for-capture capture)
                            :type 'error))
            (should-not codex-voice--capture))
        (codex-voice--clear-capture)))))

(ert-deftest codex-voice-formatter-process-delivers-successful-output ()
  (codex-voice-test--with-target
    (let ((fake-codex (expand-file-name "fake-codex" root))
          (codex-voice--formatter-processes nil)
          pasted
          submitted)
      (with-temp-file fake-codex
        (insert "#!/bin/sh\ncat >/dev/null\nprintf 'Context-aware follow-up'\n"))
      (set-file-modes fake-codex #o700)
      (let ((codex-voice-codex-program fake-codex))
        (cl-letf (((symbol-function 'ghostel-paste-string)
                   (lambda (text) (setq pasted text)))
                  ((symbol-function 'ghostel-send-key)
                   (lambda (&rest _) (setq submitted t))))
          (let ((process
                 (codex-voice--start-formatter
                  (current-buffer)
                  (codex-voice--read-context (current-buffer))
                  "Sí, hazlo automáticamente"
                  t)))
            (while (process-live-p process)
              (accept-process-output process 0.1))
            (accept-process-output nil 0.05))))
      (should (equal pasted "Context-aware follow-up"))
      (should submitted))))

(ert-deftest codex-voice-allows-concurrent-formatters ()
  (codex-voice-test--with-target
    (let ((fake-codex (expand-file-name "slow-fake-codex" root))
          (codex-voice--formatter-processes nil))
      (with-temp-file fake-codex
        (insert "#!/bin/sh\ncat >/dev/null\nsleep 0.2\nprintf 'done'\n"))
      (set-file-modes fake-codex #o700)
      (let ((codex-voice-codex-program fake-codex))
        (let ((first
               (codex-voice--start-formatter
                (current-buffer) (codex-voice--read-context (current-buffer))
                "first" nil))
              (second
               (codex-voice--start-formatter
                (current-buffer) (codex-voice--read-context (current-buffer))
                "second" nil)))
          (should (process-live-p first))
          (should (process-live-p second))
          (should (= (length codex-voice--formatter-processes) 2))
          (while (or (process-live-p first) (process-live-p second))
            (accept-process-output nil 0.1)))))))

(ert-deftest codex-voice-releases-microphone-before-transcription ()
  (codex-voice-test--with-target
    (let* ((fake-whisper (expand-file-name "fake-whisper" root))
           (whisper--temp-file (expand-file-name "recording.wav" root))
           (whisper--transcribing-process nil)
           (codex-voice--capture nil)
           (codex-voice--transcription-processes nil)
           dictation)
      (with-temp-file fake-whisper
        (insert "#!/bin/sh\nsleep 0.2\nprintf 'texto transcrito'\n"))
      (set-file-modes fake-whisper #o700)
      (with-temp-file whisper--temp-file
        (insert "fake audio"))
      (let* ((capture
              (codex-voice--install-capture
               (current-buffer) (codex-voice--read-context (current-buffer)) t))
             (recording
              (make-process :name "fake-recording" :command '("sh" "-c" "true")
                            :noquery t)))
        (setf (plist-get capture :process) recording)
        (process-put recording 'codex-voice-capture capture)
        (while (process-live-p recording)
          (accept-process-output recording 0.05))
        (cl-letf (((symbol-function 'whisper-command)
                   (lambda (_audio-file) (list fake-whisper)))
                  ((symbol-function 'codex-voice--start-formatter)
                   (lambda (_target _context text _submit)
                     (setq dictation text))))
          (codex-voice--recording-finished recording "finished\n")
          (should-not codex-voice--capture)
          (should-not whisper--transcribing-process)
          (let ((transcription (car codex-voice--transcription-processes)))
            (should (process-live-p transcription))
            (while (process-live-p transcription)
              (accept-process-output transcription 0.1))
            (accept-process-output nil 0.05)))
        (should (equal dictation "texto transcrito"))))))

(ert-deftest codex-voice-preserves-context-when-terminal-closes ()
  (codex-voice-test--with-target
    (let ((file (codex-voice--context-file (current-buffer))))
      (should (file-exists-p file))
      (kill-buffer (current-buffer))
      (should (file-exists-p file)))))

(ert-deftest codex-voice-empty-and-failed-transcriptions-keep-audio ()
  "Silence is a normal outcome; actual failures retain visible diagnostics."
  (dolist (exit-code '(0 2))
    (codex-voice-test--with-target
      (let* ((fake-whisper (expand-file-name "fake-whisper" root))
             (audio-file (expand-file-name "recording.wav" root))
             (codex-voice--transcription-processes nil)
             process output-buffer error-buffer displayed last-message)
        (with-temp-file fake-whisper
          (insert "#!/bin/sh\nprintf 'ASR diagnostic\\n' >&2\nprintf ' \\n'\n"
                  (format "exit %d\n" exit-code)))
        (set-file-modes fake-whisper #o700)
        (with-temp-file audio-file (insert "fake audio"))
        (unwind-protect
            (progn
              (cl-letf (((symbol-function 'whisper-command)
                         (lambda (_file) (list fake-whisper)))
                        ((symbol-function 'codex-voice--start-formatter)
                         (lambda (&rest _) (ert-fail "Empty dictation was submitted")))
                        ((symbol-function 'display-buffer)
                         (lambda (buffer &rest _) (setq displayed buffer)))
                        ((symbol-function 'message)
                         (lambda (format-string &rest args)
                           (setq last-message (apply #'format format-string args)))))
                (setq process
                      (codex-voice--start-transcription
                       (list :target (current-buffer) :context nil :submit t)
                       audio-file)
                      output-buffer (process-buffer process)
                      error-buffer (process-get process 'codex-voice-error-buffer))
                (while (process-live-p process)
                  (accept-process-output process 0.1))
                (accept-process-output nil 0.05))
              (should (file-exists-p audio-file))
              (should-not (buffer-live-p output-buffer))
              (should-not codex-voice--transcription-processes)
              (if (zerop exit-code)
                  (progn
                    (should-not displayed)
                    (should-not (buffer-live-p error-buffer))
                    (should (string-match-p "No speech detected" last-message)))
                (should (eq displayed error-buffer))
                (should (string-match-p "transcription failed" last-message))
                (with-current-buffer error-buffer
                  (should (string-match-p "ASR diagnostic" (buffer-string)))
                  (should (string-match-p (regexp-quote audio-file) (buffer-string))))))
          (dolist (buffer (list output-buffer error-buffer))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest codex-voice-checks-the-microphone-before-installing-a-capture ()
  (codex-voice-test--with-target
    (let ((codex-voice--capture nil)
          (whisper--recording-process nil)
          (whisper--transcribing-process nil))
      (cl-letf (((symbol-function 'my/whisper--check-input)
                 (lambda () (user-error "Microphone disconnected")))
                ((symbol-function 'codex-voice--run-whisper-for-capture)
                 (lambda (&rest _) (ert-fail "Recording started without a microphone"))))
        (should-error (codex-voice-dictate-followup) :type 'user-error)
        (should-not codex-voice--capture)))))

(defmacro codex-voice-test--with-agy-target (&rest body)
  "Run BODY in an isolated Antigravity Ghostel buffer with saved context."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "codex-voice-agy-test-" t))
          (codex-voice-agy-context-dir root)
          (codex-attn-providers
           '((codex :buffer-prefix "*codex: ")
             (agy :buffer-prefix "*agy: ")))
          (buffer (generate-new-buffer "*agy: voice-test*")))
     (unwind-protect
         (with-current-buffer buffer
           (ghostel-mode)
           (setq-local codex-attn-terminal-id "terminal-agy")
           (setq-local codex-attn-thread-id "conv-agy")
           (with-temp-file (expand-file-name "conv-agy.json" root)
             (insert
              (json-encode
               '((thread_id . "conv-agy")
                 (provider . "agy")
                 (terminal_id . "terminal-agy")
                 (last_user_message . "Which model tier should we use?")
                 (last_assistant_message . "Choose Hydrogen or Neon.")))))
           ,@body)
       (when (buffer-live-p buffer)
         (kill-buffer buffer))
       (delete-directory root t))))

(ert-deftest codex-voice-agy-reads-saved-context-and-falls-back-to-live-terminal ()
  (codex-voice-test--with-agy-target
    (should (eq (codex-voice--prepare-target (current-buffer)) 'agy))
    (let ((context (codex-voice--read-context (current-buffer))))
      (should (equal (plist-get context :provider) "agy"))
      (should (equal (plist-get context :thread_id) "conv-agy"))
      (should (equal (plist-get context :last_assistant_message)
                     "Choose Hydrogen or Neon.")))
    (delete-file (codex-voice--context-file (current-buffer)))
    (erase-buffer)
    (insert "Live Antigravity terminal output.")
    (let ((context (codex-voice--read-context (current-buffer))))
      (should (equal (plist-get context :context_version) 0))
      (should (equal (plist-get context :provider) "agy"))
      (should (equal (plist-get context :last_assistant_message)
                     "Live Antigravity terminal output.")))))

(ert-deftest codex-voice-agy-prompt-uses-antigravity-context ()
  (codex-voice-test--with-agy-target
    (let ((prompt
           (codex-voice--formatter-prompt
            (codex-voice--read-context (current-buffer))
            "Usemos Hydrogen con esfuerzo extra alto"
            'agy)))
      (should (string-match-p "existing Antigravity conversation" prompt))
      (should (string-match-p "last_antigravity_message" prompt))
      (should (string-match-p "Choose Hydrogen or Neon" prompt))
      (should (string-match-p "Usemos Hydrogen" prompt)))))

(ert-deftest codex-voice-agy-uses-hydrogen-medium-and-strict-isolation ()
  (let* ((command (codex-voice--formatter-command 'agy))
         (settings-raw (cadr (member "--settings" command)))
         (json-object-type 'plist)
         (json-key-type 'keyword)
         (json-false nil)
         (settings (json-read-from-string settings-raw)))
    (should (equal (car command) codex-voice-agy-program))
    (should (equal (cadr (member "--input-format" command)) "text"))
    (should (equal (cadr (member "--output-format" command)) "json"))
    (should (member "--disable-slash-commands" command))
    (should (member "--sandbox" command))
    (should (equal (cadr (member "--model" command)) "gemini-4-hydrogen-medium"))
    (should-not (member "--effort" command))
    (should (equal (plist-get settings :toolPermission) "strict"))
    (should (eq (plist-get settings :allowNonWorkspaceAccess) nil)))
  (let ((codex-voice-agy-reasoning-effort "high"))
    (should (equal (cadr (member "--effort"
                                 (codex-voice--formatter-command 'agy)))
                   "high"))))

(ert-deftest codex-voice-agy-formatter-delivers-json-response-cleans-up-and-isolates-env ()
  (codex-voice-test--with-agy-target
    (let* ((fake-agy (expand-file-name "fake-agy" root))
           (env-log (expand-file-name "env.log" root))
           (cleanup-log (expand-file-name "cleanup.log" root))
           (codex-voice--formatter-processes nil)
           (process-environment
            (append '("CODEX_ATTN_EMACS_INSTANCE_ID=emacs-leak"
                      "CODEX_ATTN_TERMINAL_ID=terminal-leak")
                    process-environment))
           pasted
           submitted)
      (with-temp-file fake-agy
        (insert
         (format "#!/bin/sh
if [ \"$1\" = \"conversations\" ]; then
  printf '%%s\\n' \"$*\" >> %s
  exit 0
fi
printf 'TERM=%%s INST=%%s PWD=%%s\\n' \"${CODEX_ATTN_TERMINAL_ID:-}\" \"${CODEX_ATTN_EMACS_INSTANCE_ID:-}\" \"$(pwd)\" > %s
cat >/dev/null
printf '%%s\\n' '{\"conversation_id\":\"ephemeral-agy-1\",\"status\":\"SUCCESS\",\"response\":\"Use Hydrogen xhigh.\\n\"}'
"
                 (shell-quote-argument cleanup-log)
                 (shell-quote-argument env-log))))
      (set-file-modes fake-agy #o700)
      (let ((codex-voice-agy-program fake-agy)
            (codex-voice-agy-cleanup-ephemeral t))
        (cl-letf (((symbol-function 'ghostel-paste-string)
                   (lambda (text) (setq pasted text)))
                  ((symbol-function 'ghostel-send-key)
                   (lambda (&rest _) (setq submitted t))))
          (let ((process
                 (codex-voice--start-formatter
                  (current-buffer)
                  (codex-voice--read-context (current-buffer))
                  "Usemos Hydrogen"
                  t)))
            (while (process-live-p process)
              (accept-process-output process 0.1))
            (accept-process-output nil 0.1))))
      (should (equal pasted "Use Hydrogen xhigh."))
      (should submitted)
      (with-temp-buffer
        (insert-file-contents env-log)
        (should (string-match-p "TERM= INST= " (buffer-string))))
      (let ((deadline (+ (float-time) 2.0)))
        (while (and (not (file-exists-p cleanup-log))
                    (< (float-time) deadline))
          (accept-process-output nil 0.05)))
      (should (file-exists-p cleanup-log))
      (with-temp-buffer
        (insert-file-contents cleanup-log)
        (should (string-match-p
                 "conversations clean --yes ephemeral-agy-1"
                 (buffer-string)))))))

(ert-deftest codex-voice-agy-formatter-surfaces-json-errors-and-cleans-up ()
  (codex-voice-test--with-agy-target
    (let* ((fake-agy (expand-file-name "fake-agy-err" root))
           (cleanup-log (expand-file-name "cleanup-err.log" root))
           (codex-voice--formatter-processes nil)
           displayed
           last-message
           error-buffer)
      (with-temp-file fake-agy
        (insert
         (format "#!/bin/sh
if [ \"$1\" = \"conversations\" ]; then
  printf '%%s\\n' \"$*\" >> %s
  exit 0
fi
cat >/dev/null
printf '{\"conversation_id\":\"ephemeral-err-2\",\"status\":\"ERROR\",\"response\":\"\",\"error\":\"model unavailable\"}\\n'
exit 1
"
                 (shell-quote-argument cleanup-log))))
      (set-file-modes fake-agy #o700)
      (unwind-protect
          (let ((codex-voice-agy-program fake-agy)
                (codex-voice-agy-cleanup-ephemeral t))
            (cl-letf (((symbol-function 'ghostel-paste-string)
                       (lambda (&rest _) (ert-fail "Errored formatter must not deliver")))
                      ((symbol-function 'display-buffer)
                       (lambda (buf &rest _) (setq displayed buf)))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (setq last-message (apply #'format fmt args)))))
              (let ((process
                     (codex-voice--start-formatter
                      (current-buffer)
                      (codex-voice--read-context (current-buffer))
                      "hola"
                      t)))
                (setq error-buffer (process-get process 'codex-voice-error-buffer))
                (while (process-live-p process)
                  (accept-process-output process 0.1))
                (accept-process-output nil 0.1)))
            (should (eq displayed error-buffer))
            (should (string-match-p "Antigravity voice formatter failed: model unavailable"
                                    last-message))
            (with-current-buffer error-buffer
              (should (string-match-p "model unavailable" (buffer-string))))
            (let ((deadline (+ (float-time) 2.0)))
              (while (and (not (file-exists-p cleanup-log))
                          (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should (file-exists-p cleanup-log)))
        (when (buffer-live-p error-buffer)
          (kill-buffer error-buffer))))))

(ert-deftest codex-voice-agy-review-mode-and-provider-mismatch ()
  (codex-voice-test--with-agy-target
    (let (pasted submitted)
      (cl-letf (((symbol-function 'ghostel-paste-string)
                 (lambda (text) (setq pasted text)))
                ((symbol-function 'ghostel-send-key)
                 (lambda (&rest _) (setq submitted t))))
        (codex-voice--deliver (current-buffer) "Review Antigravity" nil 'agy)
        (should (equal pasted "Review Antigravity"))
        (should-not submitted)
        (should-error
         (codex-voice--deliver (current-buffer) "Wrong provider" t 'codex)
         :type 'user-error)))))

(provide 'codex-voice-tests)

;;; codex-voice-tests.el ends here
