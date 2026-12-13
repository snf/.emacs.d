;;; cohere-dictation.el --- Local batch dictation with Cohere Nano -*- lexical-binding: t; -*-

(require 'whisper-target)

(declare-function codex-voice--dictate-followup "codex-voice"
                  (review realtime &optional transcriber))

(defgroup cohere-dictation nil
  "Local dictation using Cohere Transcribe 2 Nano."
  :group 'multimedia)

(defcustom cohere-dictation-runtime-directory "/opt/transcribe.cpp"
  "Directory containing the native library and Python bindings."
  :type 'directory
  :group 'cohere-dictation)

(defcustom cohere-dictation-model
  "/projects/transcribe/cohere-transcribe-2-pilot-20261212/models/cohere-transcribe-2.0-nano-Q8_0.gguf"
  "Local Cohere Transcribe 2 Nano model file."
  :type 'file
  :group 'cohere-dictation)

(defcustom cohere-dictation-backend 'cpu
  "Device used for one-shot dictation."
  :type '(choice (const cpu) (const vulkan))
  :group 'cohere-dictation)

(defconst cohere-dictation--script
  (expand-file-name "cohere-dictation.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun cohere-dictation--command (language audio-file)
  "Build the Nano command for AUDIO-FILE in LANGUAGE."
  (let* ((python (executable-find "python3"))
         (runtime (expand-file-name cohere-dictation-runtime-directory))
         (model (expand-file-name cohere-dictation-model))
         (vad (or (executable-find "whisper-vad-speech-segments")
                  (expand-file-name "whisper.cpp/build/bin/whisper-vad-speech-segments"
                                    whisper-install-directory)))
         (vad-model
          (expand-file-name
           (or my/whisper-silero-model-file "whisper.cpp/models/ggml-silero-v6.2.0.bin")
           whisper-install-directory)))
    (unless (and python (executable-find "ffmpeg"))
      (user-error "Cohere dictation requires Python 3 and FFmpeg"))
    (unless (and (file-readable-p (expand-file-name "native/libtranscribe.so" runtime))
                 (file-readable-p (expand-file-name "python/transcribe_cpp/__init__.py" runtime)))
      (user-error "Cohere runtime is missing from %s" runtime))
    (unless (file-readable-p model)
      (user-error "Cohere model is missing or unreadable: %s" model))
    (unless (and (file-executable-p vad) (file-readable-p vad-model))
      (user-error "Cohere dictation requires whisper-vad-speech-segments and Silero at %s"
                  vad-model))
    (list python cohere-dictation--script "--runtime" runtime "--model" model
          "--vad" vad "--vad-model" vad-model "--language" language
          "--threads" (number-to-string (or whisper-use-threads 4))
          "--backend" (symbol-name cohere-dictation-backend)
          (expand-file-name audio-file))))

;;;###autoload
(defun my/cohere-transcribe ()
  "Start or stop local Cohere dictation and insert at the saved cursor."
  (interactive)
  (my/whisper--start-or-stop
   nil nil (apply-partially #'cohere-dictation--command whisper-language)))

;;;###autoload
(defun my/cohere-dictate-followup (&optional review)
  "Start or stop a Cohere-based agent follow-up.
With prefix argument REVIEW, reverse automatic submission for this dictation."
  (interactive "P")
  (require 'codex-voice)
  (codex-voice--dictate-followup
   review nil (apply-partially #'cohere-dictation--command whisper-language)))

(provide 'cohere-dictation)
;;; cohere-dictation.el ends here
