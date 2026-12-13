;;; whisper-target.el --- Keep Whisper output in its originating buffer -*- lexical-binding: t; -*-

;;; Commentary:
;; `whisper-run' remembers an insertion marker, but its output handling is
;; asynchronous.  This small adapter records the buffer selected when a
;; recording begins and directs output there.  A new transcription buffer is
;; used only when that target cannot accept the text.

;;; Code:

(require 'whisper)
(require 'cl-lib)
(require 'subr-x)
(require 'whisper-input)
(require 'whisper-realtime)
(require 'voice-metrics nil t)

(declare-function codex-voice-cancel-dictation "codex-voice" ())
(declare-function voice-metrics-record "voice-metrics" (&rest args))

(defvar my/whisper--target-buffer nil
  "Buffer selected when the current Whisper recording began.")

(defvar my/whisper--write-failure-tag nil
  "Dynamically bound tag used to leave a failed Whisper insertion.")

(defvar my/whisper--recording-started-at nil
  "Wall-clock timestamp when the current local Whisper recording began.")

(defvar my/whisper--last-recording-seconds nil
  "Duration in seconds of the most recently finished local Whisper recording.")

(defvar my/whisper--output-source nil
  "Dynamically bound voice-metrics source for the active transcription output.")

(defvar my/whisper--output-recording-seconds nil
  "Dynamically bound recording duration for the active transcription output.")

(defvar my/whisper--batch-transcriber nil
  "Command builder selected for the current local batch dictation.")

(defcustom my/whisper-better-model-directory nil
  "Directory containing the Large v3 Q5_0 model file.
When nil, use whisper.cpp/models under `whisper-install-directory'.
Only `whisper-file-better' uses these models."
  :type '(choice (const :tag "Whisper installation" nil) directory)
  :group 'whisper)

(defcustom my/whisper-silero-model-file nil
  "Silero v6.2.0 model file used by all local Whisper commands.
When nil, use ggml-silero-v6.2.0.bin in the Whisper installation's models directory."
  :type '(choice (const :tag "Whisper installation" nil) file)
  :group 'whisper)

(defun my/whisper--add-silero (command)
  "Enable Silero speech detection in the local Whisper COMMAND."
  (if (member "--vad" command)
      command
    (let ((model (or my/whisper-silero-model-file
                     (expand-file-name "whisper.cpp/models/ggml-silero-v6.2.0.bin"
                                       whisper-install-directory))))
      (unless (file-readable-p model)
        (user-error "Silero model is missing or unreadable: %s" model))
      (append command (list "--vad" "--vad-model" model)))))

(advice-add 'whisper-command :filter-return #'my/whisper--add-silero)

(defun my/whisper--batch-command (original audio-file)
  "Build the selected batch command for AUDIO-FILE, or call ORIGINAL."
  (funcall (or my/whisper--batch-transcriber original) audio-file))

;; An alternate command handles its own speech filtering.
(advice-add 'whisper-command :around #'my/whisper--batch-command '((depth . -50)))

(defun my/whisper--finish-batch (original process event)
  "Deliver an alternate batch result through the existing output handler."
  (when (memq (process-status process) '(exit signal))
    (let ((my/whisper--output-source "cohere"))
      (cond
       ((eq (process-status process) 'signal)
        (funcall original process event))
       ((not (zerop (process-exit-status process)))
        (let ((logs (get-buffer-create "*Dictation Error*")))
          (with-current-buffer logs
            (let ((inhibit-read-only t))
              (erase-buffer)
              (when-let* ((stderr (get-buffer whisper--stderr-buffer-name)))
                (insert-buffer-substring stderr))))
          (whisper--cleanup-transcription)
          (display-buffer logs)
          (message "Cohere transcription failed")))
       ((and (buffer-live-p (process-buffer process))
             (with-current-buffer (process-buffer process)
               (string-blank-p (buffer-string))))
        (whisper--cleanup-transcription)
        (message "No speech detected; check microphone mute/input"))
       (t (funcall original process event))))))

(defun my/whisper--start-batch-subprocess (original)
  "Run ORIGINAL and handle completion for the selected batch transcriber."
  (prog1 (funcall original)
    (when my/whisper--batch-transcriber
      (add-function :around (process-sentinel whisper--transcribing-process)
                    #'my/whisper--finish-batch))))

(advice-add 'whisper--transcribe-via-subprocess :around
            #'my/whisper--start-batch-subprocess)

(defun my/whisper--run-with-batch-transcriber (transcriber)
  "Start the microphone recorder with alternate command builder TRANSCRIBER."
  (let ((my/whisper--batch-transcriber transcriber)
        (whisper-install-whispercpp nil)
        (whisper-server-mode nil)
        (previous-process whisper--recording-process))
    (whisper-run)
    ;; The recorder's sentinel starts transcription after this binding ends.
    (when (and (processp whisper--recording-process)
               (not (eq previous-process whisper--recording-process)))
      (add-function :around (process-sentinel whisper--recording-process)
        (lambda (original process event)
          (let ((my/whisper--batch-transcriber transcriber)
                (whisper-server-mode nil))
            (condition-case err
                (funcall original process event)
              (error
               (whisper--cleanup-transcription)
               (message "%s" (error-message-string err))))))))))

(defcustom my/whisper-long-recording-delay 300
  "Seconds to wait before showing the long-recording indicator."
  :type 'number
  :group 'whisper)

(defcustom my/whisper-long-recording-blink-interval 0.7
  "Seconds between visibility changes of the long-recording indicator."
  :type 'number
  :group 'whisper)

(defvar my/whisper--long-recording-timer nil
  "Timer that enables the long-recording indicator.")

(defvar my/whisper--long-recording-blink-timer nil
  "Timer that blinks the long-recording indicator.")

(defvar my/whisper--long-recording-active nil
  "Non-nil while the recording has passed the long-recording threshold.")

(defvar my/whisper--long-recording-visible nil
  "Non-nil when the long-recording indicator is currently visible.")

(defconst my/whisper--long-recording-mode-line-entry
  '(:eval (my/whisper--long-recording-mode-line))
  "The long-recording entry installed in `global-mode-string'.")

(defun my/whisper--long-recording-mode-line ()
  "Return the long-recording status text when it should be displayed."
  (when (and my/whisper--long-recording-active
             my/whisper--long-recording-visible)
    (propertize " ● REC 5m"
                'face '(:inherit font-lock-warning-face :height 1.15))))

(defun my/whisper--ensure-long-recording-mode-line-entry ()
  "Install the long-recording status entry once."
  (unless (member my/whisper--long-recording-mode-line-entry global-mode-string)
    (setq global-mode-string
          (append global-mode-string
                  (list my/whisper--long-recording-mode-line-entry)))))

(defun my/whisper--cancel-long-recording-timers ()
  "Cancel the timers that maintain the long-recording indicator."
  (dolist (timer (list my/whisper--long-recording-timer
                       my/whisper--long-recording-blink-timer))
    (when (timerp timer)
      (cancel-timer timer)))
  (setq my/whisper--long-recording-timer nil
        my/whisper--long-recording-blink-timer nil))

(defun my/whisper--clear-long-recording-status ()
  "Hide the long-recording indicator and stop its timers."
  (my/whisper--cancel-long-recording-timers)
  (my/whisper--stop-input-monitor)
  (setq my/whisper--long-recording-active nil
        my/whisper--long-recording-visible nil)
  (force-mode-line-update t))

(defun my/whisper--blink-long-recording-status ()
  "Toggle visibility of the long-recording indicator."
  (setq my/whisper--long-recording-visible
        (not my/whisper--long-recording-visible))
  (force-mode-line-update t))

(defun my/whisper--show-long-recording-status ()
  "Start blinking the five-minute recording status indicator."
  (setq my/whisper--long-recording-timer nil
        my/whisper--long-recording-active t
        my/whisper--long-recording-visible t)
  (setq my/whisper--long-recording-blink-timer
        (run-at-time my/whisper-long-recording-blink-interval
                     my/whisper-long-recording-blink-interval
                     #'my/whisper--blink-long-recording-status))
  (force-mode-line-update t))

(defun my/whisper--recording-elapsed-seconds ()
  "Return elapsed seconds for the current local recording process, if known."
  (when (and (processp whisper--recording-process)
             (process-live-p whisper--recording-process))
    (condition-case nil
        (when-let* ((attributes
                     (process-attributes (process-id whisper--recording-process)))
                    (elapsed (alist-get 'etime attributes)))
          (float-time elapsed))
      (error nil))))

(defun my/whisper--start-long-recording-timer ()
  "Schedule the five-minute status indicator for the active recording."
  (my/whisper--clear-long-recording-status)
  (let ((remaining
         (max 0 (- my/whisper-long-recording-delay
                   (or (my/whisper--recording-elapsed-seconds) 0)))))
    (if (zerop remaining)
        (my/whisper--show-long-recording-status)
      (setq my/whisper--long-recording-timer
            (run-at-time remaining nil
                         #'my/whisper--show-long-recording-status)))))

(defun my/whisper--watch-recording-start (&rest _)
  "Schedule long-recording status after Whisper has started recording."
  (when (and (whisper-recording-p)
             (or (not (my/whisper-realtime--p whisper--recording-process))
                 (process-get whisper--recording-process 'whisper-input-pid)))
    (setq my/whisper--recording-started-at (float-time)
          my/whisper--last-recording-seconds nil)
    (my/whisper--start-long-recording-timer)
    (my/whisper--start-input-monitor)))

(defun my/whisper--watch-recording-mode-line (command phase)
  "Clear long-recording status when Whisper hides its recording indicator."
  (when (and (eq command :hide) (eq phase 'recording))
    (when my/whisper--recording-started-at
      (setq my/whisper--last-recording-seconds
            (max 0.0 (- (float-time) my/whisper--recording-started-at))
            my/whisper--recording-started-at nil))
    (my/whisper--clear-long-recording-status)))

(defun my/whisper--target-writable-p ()
  "Return non-nil when the saved Whisper target can receive text."
  (and (buffer-live-p my/whisper--target-buffer)
       (with-current-buffer my/whisper--target-buffer
         ;; These modes send text to an underlying terminal or window and can
         ;; do so even when their displayed buffer is read-only.
         (or (not buffer-read-only)
             (memq major-mode '(ghostel-mode vterm-mode eat-mode exwm-mode))))))

(defun my/whisper--display-fallback-buffer ()
  "Put the prepared Whisper output in a new transcription buffer."
  (let ((buffer (get-buffer-create
                 (funcall whisper-transcription-buffer-name-function))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert-buffer-substring (get-buffer whisper--stdout-buffer-name)))
      (when whisper-display-transcription-buffer
        (display-buffer buffer)
        (visual-line-mode))
      (run-hooks 'whisper-after-insert-hook))))

(defun my/whisper--insert-text-with-fallback (original text)
  "Call ORIGINAL for TEXT, escaping to the fallback on a write failure."
  (if my/whisper--write-failure-tag
      (condition-case error-data
          (funcall original text)
        (error (throw my/whisper--write-failure-tag error-data)))
    (funcall original text)))

(defun my/whisper--record-metrics (target delivered)
  "Record a completed direct Whisper microphone dictation silently."
  (when (and (fboundp 'voice-metrics-record)
             (not (bound-and-true-p whisper--ffmpeg-input-file)))
    (ignore-errors
      (when-let* ((stdout (get-buffer whisper--stdout-buffer-name))
                  (text (with-current-buffer stdout (buffer-string))))
        (let ((translated
               (if (buffer-live-p target)
                   (buffer-local-value 'whisper-translate target)
                 (bound-and-true-p whisper-translate)))
              (duration (or my/whisper--output-recording-seconds
                            my/whisper--last-recording-seconds)))
          (voice-metrics-record
           :source (or my/whisper--output-source "whisper")
           :target target
           :text text
           :spoken-text text
           :recording-seconds duration
           :delivered delivered
           :submitted nil
           :translated translated))))))

(defun my/whisper--handle-output-in-target (original pre-processor)
  "Insert Whisper output in the saved target, with a new-buffer fallback."
  (if (not my/whisper--target-buffer)
      (prog1 (funcall original pre-processor)
        (let ((target (and (markerp whisper--marker)
                           (marker-buffer whisper--marker))))
          (my/whisper--record-metrics target (and whisper-insert-text-at-point t))))
    ;; Whisper chooses its insertion branch in the output buffer.  Bind its
    ;; setting there even if the stopping buffer has a different local value.
    (with-current-buffer whisper--stdout-buffer-name
      (let ((target my/whisper--target-buffer))
        (if (not (my/whisper--target-writable-p))
            ;; Avoid Whisper's insertion branch altogether when the target is
            ;; already known to be unavailable.  The original handler still runs
            ;; its output-processing hooks before it creates the fallback buffer.
            (prog1 (let ((whisper-insert-text-at-point nil))
                     (funcall original pre-processor))
              (my/whisper--record-metrics target nil))
          (let ((failure
                 (catch 'my/whisper-write-failure
                   (let ((my/whisper--write-failure-tag 'my/whisper-write-failure))
                     (let ((whisper-insert-text-at-point t))
                       (funcall original pre-processor))
                     nil))))
            (if failure
                (progn
                  ;; At this point Whisper has already prepared its output and run its
                  ;; transcription hooks.  Do not run those hooks a second time.
                  (my/whisper--display-fallback-buffer)
                  (my/whisper--record-metrics target nil))
              (my/whisper--record-metrics target t))))))))

(defun my/whisper--clear-target (&rest _)
  "Forget the target after Whisper finishes or is cancelled."
  (setq my/whisper--target-buffer nil
        my/whisper--recording-started-at nil
        my/whisper--last-recording-seconds nil))

(advice-add 'whisper--insert-text :around #'my/whisper--insert-text-with-fallback)
(advice-add 'whisper--handle-transcription-output :around
            #'my/whisper--handle-output-in-target)
(advice-add 'whisper--cleanup-transcription :after #'my/whisper--clear-target)
(advice-add 'whisper--record-audio :after #'my/whisper--watch-recording-start)
(advice-add 'whisper--setup-mode-line :after #'my/whisper--watch-recording-mode-line)

(my/whisper--ensure-long-recording-mode-line-entry)

;; When this file is reloaded during an existing recording, preserve the
;; original five-minute threshold instead of starting a fresh five-minute wait.
(when (whisper-recording-p)
  (my/whisper--watch-recording-start))

(defun my/whisper-cancel-recording ()
  "Cancel the current Whisper recording without transcribing partial audio.

When the recording belongs to `codex-voice', cancel its capture as well so
that no partial follow-up is sent to Codex."
  (interactive)
  (cond
   ((and (boundp 'codex-voice--capture)
         codex-voice--capture
         (whisper-recording-p)
         (fboundp 'codex-voice-cancel-dictation))
    (codex-voice-cancel-dictation))
   ((whisper-recording-p)
    ;; `interrupt-process' is Whisper's normal stop-and-transcribe action.
    ;; Deleting the FFmpeg process instead leaves its sentinel without a
    ;; completed recording event, so no partial audio is transcribed.
    (if (my/whisper-realtime--p whisper--recording-process)
        (my/whisper-realtime--cancel whisper--recording-process)
      (delete-process whisper--recording-process))
    (my/whisper--clear-target)
    (my/whisper--clear-long-recording-status)
    (message "Whisper recording cancelled"))
   (t
    (user-error "No Whisper recording is active"))))

(defun my/whisper--start-or-stop (translate &optional realtime transcriber)
  "Start a Whisper recording in the current buffer, or stop the active one.
When TRANSLATE is non-nil, translate its output to English.
When REALTIME is non-nil, decode in the background while recording.
TRANSCRIBER optionally builds an alternate command for batch dictation."
  (let ((my/whisper--realtime realtime)
        (starting (not (or (whisper-recording-p) (whisper-transcribing-p)))))
    (if (not starting)
        (whisper-run)
      (my/whisper--check-input)
      (setq my/whisper--target-buffer (current-buffer))
      ;; Whisper checks this before recording.  Let a read-only target proceed
      ;; so the output handler can place the result in its fallback buffer.
      (setq-local whisper-insert-text-at-point
                  (my/whisper--target-writable-p))
      (setq-local whisper-translate translate)
      (condition-case error-data
          (if transcriber
              (my/whisper--run-with-batch-transcriber transcriber)
            (whisper-run))
        (error
         (my/whisper--clear-target)
         (signal (car error-data) (cdr error-data)))))))

(defun my/whisper-transcribe ()
  "Transcribe the whole microphone recording after stopping.
Invoke again to stop.  Insert only the completed transcript at the saved cursor."
  (interactive)
  (my/whisper--start-or-stop nil))

(defun my/whisper-translate ()
  "Translate the whole microphone recording after stopping.
Invoke again to stop.  Insert only the completed translation at the saved cursor."
  (interactive)
  (my/whisper--start-or-stop t))

;;;###autoload
(defun my/whisper-transcribe-realtime ()
  "Decode microphone audio while recording, inserting only the final transcript.
Invoke again to stop and finish the remaining audio.  Output stays hidden
until complete, then is inserted at the saved cursor in the starting buffer."
  (interactive)
  (my/whisper--start-or-stop nil t))

;; Optional Large v3 file transcription (disabled for now).
;; (defun whisper-file-better (file)
;;   "Transcribe FILE with Whisper Large v3 Q5_0 and Silero VAD.
;; Use the usual file picker and output handling without changing the model
;; used by `whisper-file' or microphone dictation."
;;   (interactive "fMedia file: ")
;;   (when (or (whisper-recording-p) (whisper-transcribing-p)
;;             (and (buffer-live-p whisper--compilation-buffer)
;;                  (process-live-p (get-buffer-process whisper--compilation-buffer))))
;;     (user-error "Whisper is busy; finish or cancel the current job first"))
;;   (let* ((models (or my/whisper-better-model-directory
;;                      (expand-file-name "whisper.cpp/models"
;;                                        whisper-install-directory)))
;;          (model (expand-file-name "ggml-large-v3-q5_0.bin" models))
;;          (original-command (symbol-function 'whisper-command))
;;          (command (lambda (input-file)
;;                     (let ((args (funcall original-command input-file)))
;;                       (setf (cadr (member "--model" args)) model)
;;                       args)))
;;          (run (lambda (function &rest args)
;;                 (let ((whisper-install-whispercpp nil)
;;                       (whisper-server-mode nil))
;;                   (cl-letf (((symbol-function 'whisper-command) command))
;;                     (apply function args)))))
;;          (previous-process whisper--recording-process))
;;     (unless (file-readable-p model)
;;       (user-error "Whisper Better model is missing or unreadable: %s" model))
;;     (unless (file-readable-p file)
;;       (user-error "Media file is missing or unreadable: %s" file))
;;     (funcall run #'whisper-run (expand-file-name file))
;;     ;; Reapply this job's overrides when FFmpeg finishes converting the file.
;;     (when (and (processp whisper--recording-process)
;;                (not (eq whisper--recording-process previous-process)))
;;       (add-function :around (process-sentinel whisper--recording-process) run))))

(provide 'whisper-target)
;;; whisper-target.el ends here
