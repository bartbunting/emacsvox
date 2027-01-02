;;; emacsvox-tts-tests.el --- TTS runtime contract tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Pin the generic speech runtime behavior before the DTK-to-TTS namespace
;; migration.  These tests do not start a speech server or produce audio.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'dectalk-voices)
(require 'tts-speak)
(require 'emacsvox-sounds)
(require 'espeak-voices)
(require 'mac-voices)
(require 'omnivox-voices)
(require 'outloud-voices)
(require 'plain-voices)
(require 'swiftmac-voices)
(require 'voice-setup)

(ert-deftest emacsvox-tts-unicode-customize-updates-conversion ()
  "Applying charset exceptions changes conversion immediately in both directions."
  (let ((value (default-value 'tts-unicode-untouched-charsets))
        (properties (copy-tree (symbol-plist 'tts-unicode-untouched-charsets)))
        (filter tts-unicode-charset-filter-regexp)
        (tts-unicode-handlers (list (lambda (_) "replacement"))))
    (unwind-protect
        (progn
          (tts-unicode-update-untouched-charsets '(ascii))
          (dolist (case '(((ascii latin-iso8859-1) "é")
                          ((ascii) "replacement")
                          (nil "replacement")))
            (customize-set-variable 'tts-unicode-untouched-charsets (car case))
            (with-temp-buffer
              (insert "é")
              (tts-unicode-replace-chars 'all)
              (should (equal (buffer-string) (cadr case))))))
      (set-default 'tts-unicode-untouched-charsets value)
      (setq tts-unicode-charset-filter-regexp filter)
      (setplist 'tts-unicode-untouched-charsets properties))))

(defconst emacsvox-test--legacy-protocol-functions
  '(dtk-interp-silence
    dtk-interp-tone
    dtk-interp-queue
    dtk-interp-queue-code
    dtk-interp-speak
    dtk-interp-say
    dtk-interp-stop
    dtk-interp-sync
    dtk-interp-letter
    dtk-interp-next-language
    dtk-interp-previous-language
    dtk-interp-language
    dtk-interp-preferred-language
    dtk-interp-say-version
    dtk-interp-set-rate
    dtk-interp-set-character-scale
    dtk-interp-toggle-split-caps
    dtk-interp-set-punctuations
    dtk-interp-reset-state)
  "Removed DECtalk-era names for the generic speech-server protocol.")

(defconst emacsvox-test--legacy-notification-functions
  '(dtk-notify-process
    dtk-notify-stop
    dtk-notify-apply
    dtk-notify
    dtk-notify-icon
    dtk-notify-initialize)
  "Removed DECtalk-era names for generic notification speech.")

(defconst emacsvox-test--legacy-audio-cue-functions
  '(dtk-tone-deletion
    dtk-tone-upcase
    dtk-tone-downcase
    dtk-silence
    dtk-tone
    tts-tone-deletion
    tts-tone-upcase
    tts-tone-downcase)
  "Removed legacy names for generic tones and silence.")

(defconst emacsvox-test--legacy-punctuation-functions
  '(dtk-set-punctuations
    dtk-set-punctuations-to-all
    dtk-set-punctuations-to-some
    dtk-toggle-punctuation-mode)
  "Removed DECtalk-era names for generic punctuation commands.")

(defconst emacsvox-test--legacy-rate-functions
  '(dtk-set-rate
    dtk-rate-adjust
    dtk-set-predefined-rate
    dtk-set-character-scale)
  "Removed DECtalk-era names for generic speech-rate commands.")

(defconst emacsvox-test--legacy-behavior-functions
  '(dtk-strip-octals
    dtk-handle-caps
    dtk-toggle-quiet
    dtk-toggle-split-caps
    dtk-toggle-strip-octals
    dtk-toggle-caps
    dtk-toggle-speak-nonprinting-chars)
  "Removed DECtalk-era names for generic speech behavior.")

(defconst emacsvox-test--legacy-style-functions
  '(dtk-get-style
    dtk-get-voice-for-face
    dtk-speak-using-voice
    dtk-next-single-property-change
    dtk-next-style-change
    dtk-previous-style-change
    dtk-plain-cons-p
    dtk-audio-format)
  "Removed DECtalk-era names for generic styled speech.")

(defconst emacsvox-test--legacy-text-preparation-functions
  '(dtk-add-cleanup-pattern
    dtk-handle-repeating-patterns
    dtk-replace-duplicates
    dtk-fix-brackets
    dtk-fix-control-chars
    dtk-fix-backslash
    dtk-quote
    dtk-complement-chunk-separator-syntax
    dtk-chunk-on-white-space-and-punctuations
    dtk-chunk-only-on-punctuations
    dtk-move-across-a-chunk
    dtk-toggle-splitting-on-white-space
    dtk-set-chunk-separator-syntax
    dtk-org-fold
    dtk--skip-invisible-forward
    dtk--skip-invisible-backward
    dtk--delete-invisible-text
    dtk--with-charset-priority)
  "Removed DECtalk-era names for generic text preparation.")

(defconst emacsvox-test--legacy-character-functions
  '(dtk-speak-setup-character-table
    dtk-char-to-speech
    dtk-letter
    dtk-unicode-charset-limits
    dtk-unicode-build-skip-regexp
    dtk-unicode-update-untouched-charsets
    dtk-unicode-char-in-charsets-p
    dtk-unicode-char-untouched-p
    dtk-unicode-name-for-char
    dtk-unicode-char-punctuation-p
    dtk-unicode-apply-name-transformation-rules
    dtk-unicode-uncustomize-char
    dtk-unicode-customize-char
    dtk-unicode-user-table-handler
    dtk-unicode-full-table-handler
    dtk-unicode-full-name-for-char
    dtk-unicode-short-name-for-char
    dtk-unicode-replace-chars)
  "Removed DECtalk-era names for generic character pronunciation.")

(defconst emacsvox-test--legacy-server-functions
  '(dtk-set-language
    dtk-set-next-language
    dtk-set-previous-language
    dtk-set-preferred-language
    dtk-dispatch
    dtk-reset-default-voice
    dtk-reset-state
    dtk-select-server
    dtk-cloud
    dtk-local-server
    dtk-make-process
    dtk-initialize)
  "Removed DECtalk-era names for generic server lifecycle operations.")

(defmacro emacsvox-test--with-discovery-child (expression &rest body)
  "Run BODY with discovery launching a real child Emacs evaluating EXPRESSION."
  (declare (indent 1) (debug t))
  `(let ((launch (symbol-function 'make-process))
         (emacs (expand-file-name invocation-name invocation-directory))
         (tts-speaker-process nil)
         discovery-command discovery-process discovery-stderr discovery-output)
     (unwind-protect
         (cl-letf (((symbol-function 'omnivox--server-program)
                    (lambda () "/tmp/server path/omnivox"))
                   ((symbol-function 'omnivox-remote-enabled-p) (lambda () nil))
                   ((symbol-function 'make-process)
                    (lambda (&rest args)
                      (if (not (equal (car (plist-get args :command)) "/tmp/server path/omnivox"))
                          (apply launch args)
                        (setq discovery-command (plist-get args :command)
                              discovery-stderr (plist-get args :stderr)
                              discovery-output (plist-get args :buffer)
                              discovery-process
                              (apply launch
                                     (plist-put args :command
                                                (list emacs "-Q" "--batch" "--eval"
                                                      (prin1-to-string ,expression)))))))))
           ,@body
           (should-not (process-live-p discovery-process))
           (should-not (process-live-p discovery-stderr))
           (should-not (buffer-live-p discovery-output))
           (should-not (buffer-live-p (process-buffer discovery-stderr))))
       (dolist (child (list discovery-process discovery-stderr))
         (when (processp child) (delete-process child)))
       (when (buffer-live-p discovery-output) (kill-buffer discovery-output)))))

(ert-deftest emacsvox-tts-omnivox-discovers-physical-voice-identifiers ()
  "Omnivox discovery invokes the server safely and preserves backend IDs."
  (emacsvox-test--with-discovery-child
      '(princ "((\"winrt:HKEY\\\\Voice\" \"Microsoft David\" \"en-US\" \"Enhanced\"))")
    (should (equal (omnivox-query-voices)
                   '(("winrt:HKEY\\Voice" "Microsoft David" "en-US" "Enhanced"))))
    (should (equal discovery-command '("/tmp/server path/omnivox" "--list-voices-alist")))))

(ert-deftest emacsvox-tts-omnivox-separates-voice-discovery-diagnostics ()
  "Child stderr cannot corrupt voices, but remains available on failure."
  (dolist (exit-status '(0 1))
    (emacsvox-test--with-discovery-child
        `(progn
           (princ "((\"id\" \"Voice\" \"en\" \"Standard\"))")
           (princ "Backend diagnostic" 'external-debugging-output)
           (kill-emacs ,exit-status))
      (if (zerop exit-status)
          (should (equal (omnivox-query-voices) '(("id" "Voice" "en" "Standard"))))
        (should (string-match-p
                 "Backend diagnostic"
                 (error-message-string (should-error (omnivox-query-voices)))))))))

(ert-deftest emacsvox-tts-omnivox-local-discovery-reuses-live-inventory ()
  "Local compatibility queries need no subprocess once inventory is ready."
  (let ((tts-speaker-process (make-pipe-process :name "local-inventory-test" :noquery t)))
    (unwind-protect
        (progn
          (process-put tts-speaker-process omnivox--control-inventory-property
                       '(:engines [(:id "espeak" :voices
                                   [(:id (:voice_id "en") :display_name "English")])]))
          (cl-letf (((symbol-function 'omnivox-remote-enabled-p) (lambda () nil))
                    ((symbol-function 'omnivox--server-program)
                     (lambda () (ert-fail "Ready inventory must not spawn discovery"))))
            (should (equal (omnivox-query-voices) '(("en" "English" "" ""))))))
      (delete-process tts-speaker-process))
    ;; A retired worker's inventory cannot substitute for a new connection.
    (cl-letf (((symbol-function 'omnivox--server-program) (lambda () nil))
              ((symbol-function 'omnivox-remote-enabled-p) (lambda () nil)))
      (should (string-match-p "Could not find" (error-message-string
                                               (should-error (omnivox-query-voices)))))
      (cl-letf (((symbol-function 'omnivox-remote-enabled-p) (lambda () t)))
        (should-error (omnivox-query-voices) :type 'user-error)))))

(ert-deftest emacsvox-tts-omnivox-discovery-timeout-keeps-callbacks-and-cleans-up ()
  "A hanging child is retired at the deadline while other timers can run."
  (let ((omnivox--discovery-timeout 0.1) ticked)
    (emacsvox-test--with-discovery-child '(sleep-for 60)
      (let ((timer (run-at-time 0.01 nil (lambda () (setq ticked t)))))
        (unwind-protect
            (should (string-match-p "timed out" (error-message-string
                                                 (should-error (omnivox-query-voices)))))
          (cancel-timer timer)))
      (should ticked))))

(ert-deftest emacsvox-tts-omnivox-discovery-quit-and-large-output-clean-up ()
  "Quitting and excessive stdout or stderr release all discovery resources."
  (emacsvox-test--with-discovery-child '(sleep-for 60)
    (cl-letf (((symbol-function 'accept-process-output) (lambda (&rest _) (signal 'quit nil))))
      (should (condition-case nil (progn (omnivox-query-voices) nil) (quit t)))))
  (dolist (destination '(nil external-debugging-output))
    (emacsvox-test--with-discovery-child
        `(princ (make-string (* 5 1024 1024) ?x) ',destination)
      (should (string-match-p "output limit" (error-message-string
                                             (should-error (omnivox-query-voices))))))))

(ert-deftest emacsvox-tts-omnivox-rejects-malformed-voice-discovery ()
  "Malformed discovery data cannot become selectable Omnivox voices."
  (should-error
   (omnivox--parse-voices "((\"id\" \"name\" \"language\"))")
   :type 'error)
  (should-error
   (omnivox--parse-voices "((\"id\" \"name\" \"language\" \"quality\")) trailing")
   :type 'error))

(ert-deftest emacsvox-tts-local-process-separates-server-diagnostics ()
  "Diagnostics stay separate and startup preserves focus in both visibility modes."
  (dolist (hidden '(t nil))
    (let* ((tts-hide-diagnostic-buffers hidden)
           (name "Emacsvox test speech")
           (diagnostics (concat (if hidden " " "")
                                (format "*%s diagnostics*" name)))
           (start (symbol-function 'make-process))
           (emacs (expand-file-name invocation-name invocation-directory))
           (origin (current-buffer))
           (window (selected-window))
           (layout (current-window-configuration))
           process output)
      (unwind-protect
          (cl-letf
              (((symbol-function 'omnivox-remote-enabled-p) (lambda () nil))
               ((symbol-function 'tts--resolve-program) (lambda (_) emacs))
               ((symbol-function 'make-process)
                (lambda (&rest arguments)
                  (apply start
                         (plist-put
                          arguments :command
                          (list emacs "-Q" "--batch" "--eval"
                                (prin1-to-string
                                 '(progn
                                    (princ "Backend diagnostic" 'external-debugging-output)
                                    (princ "protocol output\n")))))))))
            (setq process (tts-make-process name))
            (set-process-filter
             process (lambda (_ chunk) (setq output (concat output chunk))))
            (let ((deadline (+ (float-time) 10)))
              (while (and (process-live-p process) (< (float-time) deadline))
                (accept-process-output process 0.05)))
            (should-not (process-live-p process))
            (accept-process-output nil 0.1)
            (should (equal output "protocol output\n"))
            (should
             (with-current-buffer diagnostics
               (string-match-p "Backend diagnostic" (buffer-string))))
            (should (eq origin (current-buffer)))
            (should (eq window (selected-window)))
            (should (compare-window-configurations
                     layout (current-window-configuration)))
            (with-current-buffer (list-buffers-noselect)
              (goto-char (point-min))
              (should (eq (not hidden)
                          (not (null (search-forward diagnostics nil t)))))))
        (when (processp process) (delete-process process))
        (when (get-buffer diagnostics) (kill-buffer diagnostics))))))

(ert-deftest emacsvox-tts-diagnostics-preserve-output-across-visibility-changes ()
  "Changing visibility reuses the buffer and retains diagnostic output."
  (let* ((name "Emacsvox test visibility")
         (tts-hide-diagnostic-buffers nil)
         (buffer (tts--diagnostic-buffer name t)))
    (unwind-protect
        (progn
          (with-current-buffer buffer (insert "Retained error\n"))
          (dolist (hidden '(t nil t))
            (setq tts-hide-diagnostic-buffers hidden)
            ;; Lookup works before restarting speech applies the new setting.
            (should (eq buffer (tts--diagnostic-buffer name)))
            (should (eq buffer (tts--diagnostic-buffer name t)))
            (should (equal (buffer-name buffer)
                           (concat (if hidden " " "")
                                   "*Emacsvox test visibility diagnostics*")))
            (should (equal (with-current-buffer buffer (buffer-string))
                           "Retained error\n"))))
      (kill-buffer buffer))))

(ert-deftest emacsvox-tts-show-diagnostics-opens-selected-stream ()
  "Explicit inspection opens either stream and reports unavailable diagnostics."
  (save-window-excursion
    (let ((speaker (generate-new-buffer " *Emacsvox test speaker diagnostics*"))
          (notify (generate-new-buffer " *Emacsvox test notify diagnostics*")))
      (unwind-protect
          (cl-letf (((symbol-function 'tts--diagnostic-buffer)
                     (lambda (name &optional _create)
                       (pcase name ("Speaker" speaker) ("Notify" notify)))))
            (dolist (entry `(("Speaker" . ,speaker) ("Notify" . ,notify)))
              (tts-show-diagnostics (car entry))
              (should (eq (window-buffer (selected-window)) (cdr entry)))))
        (kill-buffer speaker)
        (kill-buffer notify)))
    (cl-letf (((symbol-function 'tts--diagnostic-buffer) (lambda (&rest _) nil)))
      (let ((layout (current-window-configuration)))
        (should-error (tts-show-diagnostics "Speaker") :type 'user-error)
        (should (compare-window-configurations
                 layout (current-window-configuration)))))))

(ert-deftest emacsvox-tts-omnivox-selects-voice-on-both-streams ()
  "Physical voice selection updates speaker and notification processes."
  (let ((tts-speaker-process 'speaker)
        (tts-notify-process 'notifier)
        (omnivox-default-voice-id "")
        writes)
    (cl-letf
        (((symbol-function 'process-live-p) (lambda (_process) t))
         ((symbol-function 'process-send-string)
          (lambda (process command)
            (push (list process command) writes))))
      (should
       (equal
        (omnivox-set-voice "winrt:HKEY\\Voice")
        "winrt:HKEY\\Voice")))
    (should (equal omnivox-default-voice-id "winrt:HKEY\\Voice"))
    (should
     (equal
      (nreverse writes)
      '((speaker "tts_set_voice winrt:HKEY\\Voice\n")
        (notifier "tts_set_voice winrt:HKEY\\Voice\n"))))))

(defun emacsvox-test--omnivox-decode-command (command)
  "Decode one Omnivox control COMMAND emitted by the adapter."
  (unless
      (string-match
       "\\`omnivox_control {\\([^}\n]+\\)}\n\\'" command)
    (error "Invalid Omnivox control command"))
  (json-parse-string
   (decode-coding-string
    (base64-decode-string (match-string 1 command)) 'utf-8 t)
   :object-type 'plist :array-type 'list
   :null-object nil :false-object nil))

(defun emacsvox-test--omnivox-event (response)
  "Encode RESPONSE as one Omnivox control event."
  (format "%s%s\n"
          omnivox-control-event-prefix
          (omnivox--encode-control-request response)))

(defun emacsvox-test--omnivox-marker-event (event)
  "Encode EVENT as one Omnivox playback marker record."
  (format "%s%s\n"
          omnivox-marker-event-prefix
          (omnivox--encode-control-request event)))

(ert-deftest emacsvox-tts-omnivox-encodes-versioned-control-requests ()
  "Control requests are UTF-8 JSON in a newline-free Base64 field."
  (let* ((encoded
          (omnivox--encode-control-request
           '(:protocol_version 1 :request_id 42 :type "capabilities")))
         (decoded
          (json-parse-string
           (decode-coding-string (base64-decode-string encoded) 'utf-8 t)
           :object-type 'plist)))
    (should-not (string-match-p "\n" encoded))
    (should (= (plist-get decoded :protocol_version) 1))
    (should (= (plist-get decoded :request_id) 42))
    (should (equal (plist-get decoded :type) "capabilities"))))

(ert-deftest emacsvox-tts-omnivox-control-filter-handles-fragments ()
  "Control responses tolerate fragments and do not hide ordinary output."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-omnivox-filter-test" :buffer nil :noquery t))
         (response
          '(:protocol_version 1 :request_id 7 :type "capabilities"
            :server_version "1.3.0" :supported_protocol_versions [1]
            :features ["control_v1"]))
         (event (emacsvox-test--omnivox-event response))
         received
         forwarded)
    (unwind-protect
        (progn
          (set-process-filter
           process
           (lambda (_process output) (push output forwarded)))
          (omnivox--install-control-filter process)
          (puthash
           7 (lambda (_process value) (setq received value))
           (omnivox--pending-requests process))
          (omnivox--control-process-filter
           process (concat "server notice\n" (substring event 0 25)))
          (should-not received)
          (omnivox--control-process-filter process (substring event 25))
          (should (equal (plist-get received :type) "capabilities"))
          (should (equal (nreverse forwarded) '("server notice\n")))
          (should-not (gethash 7 (omnivox--pending-requests process))))
      (delete-process process))))

(ert-deftest emacsvox-tts-default-preview-restores-voice-in-one-dispatch ()
  "Standalone previews queue native codes and restore default voice state."
  (let ((tts-voice-preview-code-function
         (lambda (selector)
           (format "voice:%s" (plist-get selector :voice-id))))
        operations
        result)
    (cl-letf
        (((symbol-function 'tts--resolve-voice-preview-selector)
          (lambda (selector &optional _inventory)
            (list :engine-id (plist-get selector :engine-id)
                  :voice-id (plist-get selector :voice-id))))
         ((symbol-function 'tts-stop)
          (lambda () (push '(stop) operations)))
         ((symbol-function 'tts--protocol-queue-code)
          (lambda (code) (push (list 'code code) operations)))
         ((symbol-function 'tts--protocol-queue-text)
          (lambda (text) (push (list 'text text) operations)))
         ((symbol-function 'tts-voice-reset-code)
          (lambda () "default-voice"))
         ((symbol-function 'tts--protocol-dispatch)
          (lambda () (push '(dispatch) operations))))
      (let ((tts-speaker-process (make-pipe-process :name "preview" :noquery t)))
        (unwind-protect
            (tts-default-voice-preview-sequence
             '((:text "same text"
                :selector (:kind exact :engine-id "dectalk" :voice-id "paul")
                :acss (:stress 0.7) :effects (:reverb 0.5))
               (:text "same text"
                :selector (:kind exact :engine-id "dectalk" :voice-id "betty")))
             (lambda (value) (setq result value)))
          (delete-process tts-speaker-process))))
    (should
     (equal
      (nreverse operations)
      '((stop)
        (code "voice:paul") (text "same text") (code "default-voice")
        (code "voice:betty") (text "same text") (code "default-voice")
        (dispatch))))
    (should (eq (plist-get result :status) 'queued))
    (should (eq (plist-get result :completion-guarantee) 'queued-only))
    (should
     (equal (plist-get (car (plist-get result :results)) :degraded-acss)
            '(:stress)))
    (should
     (equal (plist-get (car (plist-get result :results)) :degraded-effects)
            '(:reverb)))))

(defun emacsvox-test--complete-preview-entry (&optional automatic)
  "Return a complete preview entry matching the independent wire examples."
  (list :text "The quick brown fox jumps over the lazy dog."
        :selectors (unless automatic
                     '((:kind exact :engine-id "dectalk" :voice-id "Paul")
                       (:kind exact :engine-id "eloquence" :voice-id "Reed")))
        :language "en-AU" :acss '(:average-pitch 0.0 :richness 1.0)
        :rate-offset 4 :effects '(:gain 0.5 :pan 0.5)
        :fallback-policy '(:preferred-engines ("dectalk" "eloquence")
                                              :allow-same-language-on-requested-engine t
                                              :global-default nil :fallback-engines ("espeak"))
        :disabled-engine-ids '("winrt")))

(defmacro emacsvox-test--with-complete-preview (&rest body)
  "Run BODY with isolated foreground and notification preview processes."
  (declare (indent 0) (debug t))
  `(let* ((speaker (make-pipe-process :name "complete-preview-main" :noquery t :coding 'utf-8-unix))
          (notifier (make-pipe-process :name "complete-preview-notifier" :noquery t))
          (tts-speaker-process speaker) (tts-notify-process notifier)
          (tts-voice-preview-function #'omnivox-preview-voice-sequence)
          (tts-stopped-hook nil) (omnivox--control-request-sequence 40)
          (omnivox-average-pitch-contrast 1.0)
          writes results preview-write-hook (stops 0))
     (unwind-protect
         (progn
           (process-put speaker omnivox--control-capabilities-property
                        '(:features ("exact_voice_preview" "voice_chain_preview_v1")))
           (omnivox--install-control-filter speaker)
           (cl-letf (((symbol-function 'process-send-string)
                      (lambda (process command)
                        (should (eq process speaker))
                        (when preview-write-hook (funcall preview-write-hook process command))
                        (if (equal command "s\n") (cl-incf stops)
                          (push command writes)))))
             (tts-queue--install)
             (process-put speaker 'tts-queue--state (tts-queue--make-state :queue 0 :framing 0))
             ,@body))
       (run-hook-with-args 'tts-stopped-hook speaker)
       (when (process-live-p speaker) (delete-process speaker))
       (when (process-live-p notifier) (delete-process notifier)))))

(defun emacsvox-test--complete-preview-response (identifier &optional disabled)
  "Return successful full preview metadata for IDENTIFIER and DISABLED engines."
  (list :protocol_version 1 :request_id identifier :type "preview_voice_completed"
        :status "completed" :realized '(:engine_id "eloquence" :voice_id "Reed")
        :realizations [(:engine_id "eloquence" :voice_id "Reed")]
        :realizations_truncated :false :degraded_acss [] :degraded_effects []
        :message :null :base_rate 0.65 :effective_disabled_engine_ids (or disabled ["winrt"])))

(ert-deftest emacsvox-tts-preview-protects-sample-on-wire-and-in-results ()
  "Only visible words reach playback.  Keep their marks out of the result."
  (dolist (emacsvox-emoji-naming-enabled '(nil t))
    (with-temp-buffer
      (setq-local voice-lock-mode t)
      (setq buffer-invisibility-spec '(fold))
      (emacsvox-test--with-complete-preview
        (let* ((sample (concat "Blue " (propertize "Pears" 'secret t)
                               (propertize " Plums" 'invisible 'fold)
                               (propertize " Mango" 'personality '(bold inaudible))
                               " " (propertize "Peach" 'emacsvox-aural--password-source 'concealed-text)
                               (propertize " Pie" 'invisible 'other 'help-echo "Apricot")))
               (entry (plist-put (emacsvox-test--complete-preview-entry) :text sample)))
          (tts-preview-voices (list entry) (lambda (value) (push value results)))
          (should (equal (plist-get (emacsvox-test--omnivox-decode-command (car writes)) :text)
                         "Blue Pears hidden text Pie"))
          (should (equal sample "Blue Pears Plums Mango Peach Pie"))
          (should (get-text-property 5 'secret sample))
          (omnivox--control-process-filter
           speaker (emacsvox-test--omnivox-event (emacsvox-test--complete-preview-response 41)))
          (let* ((item (car (plist-get (car results) :results)))
                 (text (plist-get (plist-get item :request-snapshot) :text)))
            (should (eq (plist-get item :status) 'completed))
            (should (string-prefix-p "Blue " text))
            (should (string-suffix-p " Pie" text))
            (should-not (string-match-p (regexp-opt '("Pears" "Plums" "Mango" "Peach" "Apricot"))
                                        (prin1-to-string results)))))))))

(ert-deftest emacsvox-tts-preview-freezes-sample-and-rejects-silent-comparisons ()
  "Check the whole comparison before interrupting a running preview."
  (with-temp-buffer
    (setq-local voice-lock-mode t)
    (emacsvox-test--with-complete-preview
      (let* ((text (copy-sequence "Blue"))
             (one (plist-put (emacsvox-test--complete-preview-entry) :text text))
             (two (plist-put (emacsvox-test--complete-preview-entry)
                             :text (propertize "Green" 'personality 'inaudible))))
        (tts-preview-voices (list one) (lambda (value) (push value results)))
        (aset text 0 ?C)
        (should-error (tts-preview-voices (list one two) #'ignore) :type 'user-error)
        (should (= stops 1))
        (should (= (length writes) 1))
        (omnivox--control-process-filter
         speaker (emacsvox-test--omnivox-event (emacsvox-test--complete-preview-response 41)))
        (let ((item (car (plist-get (car results) :results))))
          (should (equal (plist-get (plist-get item :request-snapshot) :text) "Blue")))))))

(ert-deftest emacsvox-tts-complete-preview-wire-comparison-is-frozen ()
  "Both full wire requests match fixtures and accept an actual fallback voice."
  (emacsvox-test--with-complete-preview
   (let* ((fixture (with-temp-buffer
                     (insert-file-contents "test/fixtures/voice-editor/preview-chain.json")
                     (json-parse-buffer :object-type 'plist :array-type 'list
                                        :null-object nil :false-object nil)))
          (original (emacsvox-test--complete-preview-entry))
          (edited (emacsvox-test--complete-preview-entry t))
          (entries (list original edited)))
     (tts-preview-voices entries (lambda (value) (push value results)))
     (should (= stops 1))
     (should (= (length writes) 1))
     (should-not results)
     (let ((request (emacsvox-test--omnivox-decode-command (car writes))))
       (dolist (key '(:type :text :preferences :language :acss :rate_offset :effects
                            :fallback_policy :disabled_engine_ids :request_id))
         (should (equal (plist-get request key)
                        (plist-get (plist-get (car (plist-get fixture :cases)) :request) key)))))
     ;; Mutating the caller's draft must not change the second half.
     (setf (plist-get edited :selectors) (plist-get original :selectors)
           (plist-get edited :text) "Changed later")
     (omnivox--control-process-filter speaker
                                      (emacsvox-test--omnivox-event (emacsvox-test--complete-preview-response 41)))
     (should (= (length writes) 2))
     (let ((request (emacsvox-test--omnivox-decode-command (car writes))))
       (should (equal (plist-get request :preferences) nil))
       (should (= (plist-get request :expected_base_rate) 0.65))
       (should (equal (plist-get request :text) (plist-get original :text))))
     (omnivox--control-process-filter speaker
                                      (emacsvox-test--omnivox-event (emacsvox-test--complete-preview-response 42)))
     (should (= (length results) 1))
     (should (eq (plist-get (car results) :status) 'completed))
     (should (equal (plist-get (car (plist-get (car results) :results)) :realizations)
                    '((:engine-id "eloquence" :voice-id "Reed"))))
     (should-not tts-stopped-hook)
     (should (zerop (hash-table-count (omnivox--pending-requests speaker)))))))

(ert-deftest emacsvox-tts-complete-preview-preflights-every-entry ()
  "A bad second half produces neither first-half playback nor a stop."
  (emacsvox-test--with-complete-preview
   (dolist (invalid '(too-many missing-policy mixed missing-disabled bad-id empty-text))
     (let ((entry (emacsvox-test--complete-preview-entry)))
       (pcase invalid
         ('too-many (setf (plist-get entry :selectors)
                          (make-list 33 '(:kind exact :engine-id "a" :voice-id "b"))))
         ('missing-policy (setf (plist-get entry :fallback-policy) nil))
         ('mixed (setq entry (plist-put entry :selector '(:kind properties))))
         ('missing-disabled (setq entry (cl-loop for (k v) on entry by #'cddr
                                                 unless (eq k :disabled-engine-ids) append (list k v))))
         ('bad-id (setf (plist-get entry :selectors) '((:kind exact :engine-id "bad id" :voice-id "b"))))
         ('empty-text (setf (plist-get entry :text) "")))
       (should-error (tts-preview-voices (list (emacsvox-test--complete-preview-entry) entry) #'ignore))))
   (should-not writes)
   (should (= stops 0))))

(ert-deftest emacsvox-tts-complete-preview-negotiates-foreground-not-cache ()
  "Cached/global and notification capabilities cannot authorize a new request."
  (emacsvox-test--with-complete-preview
   (process-put speaker omnivox--control-capabilities-property
                '(:features ("exact_voice_preview")))
   (process-put notifier omnivox--control-capabilities-property
                '(:features ("voice_chain_preview_v1")))
   (let ((omnivox-control-capabilities '(:features ("voice_chain_preview_v1"))))
     (should-error (tts-preview-voices (list (emacsvox-test--complete-preview-entry)) #'ignore)
                   :type 'user-error))
   (should-not writes)
   (should (= stops 0))))

(ert-deftest emacsvox-tts-complete-preview-stop-ignores-late-response ()
  "Only foreground stop owns this preview, with one terminal callback."
  (emacsvox-test--with-complete-preview
   (tts-preview-voices (list (emacsvox-test--complete-preview-entry)
                             (emacsvox-test--complete-preview-entry t))
                       (lambda (value) (push value results)))
   (let ((late (gethash 41 (omnivox--pending-requests speaker))))
     (run-hook-with-args 'tts-stopped-hook notifier)
     (should-not results)
     (run-hook-with-args 'tts-stopped-hook speaker)
     (funcall late speaker (emacsvox-test--complete-preview-response 41))
     (should (= (length results) 1))
     (should (eq (plist-get (car results) :status) 'cancelled))
     (should (= (length writes) 1))
     (should (zerop (hash-table-count (omnivox--pending-requests speaker)))))))

(ert-deftest emacsvox-tts-complete-preview-replacement-does-not-replay ()
  "A new foreground connection cannot receive the old comparison's second half."
  (emacsvox-test--with-complete-preview
   (tts-preview-voices (list (emacsvox-test--complete-preview-entry)
                             (emacsvox-test--complete-preview-entry t))
                       (lambda (value) (push value results)))
   (setq tts-speaker-process notifier)
   (omnivox--control-process-filter speaker
                                    (emacsvox-test--omnivox-event (emacsvox-test--complete-preview-response 41)))
   (should (= (length writes) 1))
   (should (eq (plist-get (car results) :status) 'cancelled))))

(ert-deftest emacsvox-tts-complete-preview-policy-change-invalidates-comparison ()
  "Different effective server disablements cannot pass as the same comparison."
  (emacsvox-test--with-complete-preview
   (tts-preview-voices (list (emacsvox-test--complete-preview-entry)
                             (emacsvox-test--complete-preview-entry t))
                       (lambda (value) (push value results)))
   (omnivox--control-process-filter speaker
                                    (emacsvox-test--omnivox-event (emacsvox-test--complete-preview-response 41)))
   (omnivox--control-process-filter speaker
                                    (emacsvox-test--omnivox-event (emacsvox-test--complete-preview-response 42 ["winrt" "dectalk"])))
   (should (eq (plist-get (car results) :status) 'failed))
   (should (string-match-p "restart comparison" (plist-get (car results) :message)))))

(ert-deftest emacsvox-tts-complete-preview-timeout-cleans-up ()
  "A timeout retires its request and interrupts once before notification."
  (emacsvox-test--with-complete-preview
   (let (timeout)
     (cl-letf (((symbol-function 'run-at-time)
                (lambda (_time _repeat callback) (setq timeout callback) nil)))
       (tts-preview-voices (list (emacsvox-test--complete-preview-entry))
                          (lambda (value) (push value results)))
       (funcall timeout)
       (funcall timeout)
       (should (= (length results) 1))
       (should (eq (plist-get (car results) :status) 'failed))
       (should (= stops 2))
       (should-not tts-stopped-hook)
       (should (zerop (hash-table-count (omnivox--pending-requests speaker))))))))

(ert-deftest emacsvox-tts-complete-preview-standalone-rejects-before-dispatch ()
  "An unimplemented standalone projection never claims full preview support."
  (let ((tts-voice-preview-function #'tts-default-voice-preview-sequence))
    (cl-letf (((symbol-function 'tts-stop) (lambda (&rest _) (ert-fail "Unexpected stop"))))
      (should-error (tts-preview-voices (list (emacsvox-test--complete-preview-entry)) #'ignore)
                    :type 'user-error))))

(ert-deftest emacsvox-tts-complete-preview-new-operation-retires-old-one ()
  "A newer comparison on the same process owns callbacks and playback."
  (emacsvox-test--with-complete-preview
    (tts-preview-voices (list (emacsvox-test--complete-preview-entry))
                        (lambda (value) (push value results)))
    (let ((late (gethash 41 (omnivox--pending-requests speaker))))
      (tts-preview-voices (list (emacsvox-test--complete-preview-entry t))
                          (lambda (value) (push value results)))
      (should (eq (plist-get (car results) :status) 'cancelled))
      (funcall late speaker (emacsvox-test--complete-preview-response 41))
      (should (= (length results) 1))
      (should (gethash 42 (omnivox--pending-requests speaker)))
      (omnivox--control-process-filter speaker
       (emacsvox-test--omnivox-event (emacsvox-test--complete-preview-response 42)))
      (should (= (length results) 2))
      (should (eq (plist-get (car results) :status) 'completed)))))

(ert-deftest emacsvox-tts-complete-preview-stop-callback-newest-operation-wins ()
  "A comparison started by a stop observer supersedes an outer pending start."
  (emacsvox-test--with-complete-preview
    (tts-preview-voices
     (list (emacsvox-test--complete-preview-entry))
     (lambda (value)
       (push value results)
       (tts-preview-voices (list (emacsvox-test--complete-preview-entry t)) #'ignore)))
    (tts-preview-voices (list (emacsvox-test--complete-preview-entry))
                        (lambda (value) (push value results)))
    (should (= (length results) 2))
    (should (cl-every (lambda (result) (eq (plist-get result :status) 'cancelled)) results))
    (should (= (length writes) 2))
    (should (gethash 42 (omnivox--pending-requests speaker)))))

(ert-deftest emacsvox-tts-complete-preview-timeout-callback-can-start-replacement ()
  "The old timeout interrupts before its callback can start a replacement."
  (emacsvox-test--with-complete-preview
    (let (timeout stops-at-callback)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat callback) (setq timeout callback) nil)))
        (tts-preview-voices
         (list (emacsvox-test--complete-preview-entry))
         (lambda (value)
           (setq stops-at-callback stops)
           (push value results)
           (tts-preview-voices (list (emacsvox-test--complete-preview-entry t)) #'ignore)))
        (funcall timeout)
        (should (= (length results) 1))
        (should (gethash 42 (omnivox--pending-requests speaker)))
        (should (= stops-at-callback 2))
        (should (= stops 3))))))

(ert-deftest emacsvox-tts-complete-preview-dead-owner-finishes-without-replay ()
  "Disconnect releases pending callbacks even when a later server is available."
  (emacsvox-test--with-complete-preview
    (tts-preview-voices (list (emacsvox-test--complete-preview-entry)
                             (emacsvox-test--complete-preview-entry t))
                        (lambda (value) (push value results)))
    (delete-process speaker)
    (run-hook-with-args 'tts-stopped-hook speaker)
    (should (= (length results) 1))
    (should (eq (plist-get (car results) :status) 'failed))
    (should-not tts-stopped-hook)
    (should (zerop (hash-table-count (omnivox--pending-requests speaker))))))

(ert-deftest emacsvox-tts-complete-preview-invalid-response-is-terminal ()
  "Malformed or mismatched terminal metadata cannot start the next half."
  (emacsvox-test--with-complete-preview
    (tts-preview-voices (list (emacsvox-test--complete-preview-entry)
                             (emacsvox-test--complete-preview-entry t))
                        (lambda (value) (push value results)))
    (let ((response (emacsvox-test--complete-preview-response 41)))
      (setf (plist-get response :realizations) [:null])
      (omnivox--control-process-filter speaker (emacsvox-test--omnivox-event response)))
    (should (= (length results) 1))
    (should (eq (plist-get (car results) :status) 'failed))
    (should (= (length writes) 1))
    (should-not tts-stopped-hook)))

(ert-deftest emacsvox-tts-omnivox-preview-is-exact-and-non-mutating ()
  "Omnivox preview waits for its owned playback response without registration."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-omnivox-preview-test" :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-notify-process nil)
         (omnivox--control-request-sequence 300)
         (omnivox--logical-registry-generation 17)
         (omnivox-average-pitch-contrast 1.0)
         writes
         result)
    (unwind-protect
        (progn
          (process-put
           process omnivox--control-capabilities-property
           '(:features ("exact_voice_preview" "relative_rate_v1")))
          (omnivox--install-control-filter process)
          (cl-letf
              (((symbol-function 'tts-stop) #'ignore)
               ((symbol-function 'process-send-string)
                (lambda (_process command) (unless (equal command "s\n") (push command writes)))))
            (set-process-coding-system process 'utf-8-unix 'utf-8-unix)
          (tts-queue--install)
          (process-put process 'tts-queue--state (tts-queue--make-state :queue 0 :framing 0))
          (omnivox-preview-voice-sequence
             '((:text "same text"
                :selector
                (:kind exact :scope session
                 :engine-id "eloquence" :voice-id "eci:Reed")
                :language "en-AU"
                :acss (:average-pitch 0.6 :richness 0.8)
                :rate-offset -4
                :effects (:reverb 0.5)))
             (lambda (value) (setq result value)))
            (should-not result)
            (let* ((request
                    (emacsvox-test--omnivox-decode-command (car writes)))
                   (identifier (plist-get request :request_id)))
              (should (equal (plist-get request :type) "preview"))
              (should (equal (plist-get (plist-get request :selector)
                                        :engine_id)
                             "eloquence"))
              (should (equal (plist-get (plist-get request :selector)
                                        :voice_id)
                             "eci:Reed"))
              (should (= (plist-get (plist-get request :acss)
                                    :average_pitch)
                         0.6))
              (should (= (plist-get request :rate_offset) -4))
              (omnivox--control-process-filter
               process
               (emacsvox-test--omnivox-event
                (list
                 :protocol_version 1 :request_id identifier
                 :type "preview_completed" :status "completed"
                 :requested (plist-get request :selector)
                 :realized '(:engine_id "eloquence" :voice_id "eci:Reed")
                 :degraded_acss ["richness" "rate"] :message :null)))))
          (should (eq (plist-get result :status) 'completed))
          (let ((preview (car (plist-get result :results))))
            (should (eq (plist-get preview :status) 'completed))
            (should
             (equal (plist-get preview :realized)
                    '(:engine-id "eloquence" :voice-id "eci:Reed")))
            (should
             (equal (plist-get preview :degraded-acss)
                    '(rate-offset richness)))
            (should (equal (plist-get preview :degraded-effects) '(:reverb))))
          (should (= omnivox--logical-registry-generation 17))
          (should-not (gethash 301 (omnivox--pending-requests process))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest emacsvox-tts-omnivox-rejects-mismatched-exact-preview-result ()
  "Fallback realization cannot be reported as the requested physical voice."
  (let ((result
         (omnivox--normalize-preview-response
          '(:selector (:kind exact :engine-id "eloquence" :voice-id "Reed"))
          '(:type "preview_completed" :status "completed"
            :realized (:engine_id "espeak" :voice_id "en")) t t)))
    (should (eq (plist-get result :status) 'failed))
    (should (string-match-p "requested exact" (plist-get result :message)))))

(defun emacsvox-test--individual-preview-entry ()
  "Return a synthetic exact audition with no inventory prediction."
  '(:text "sample" :selector (:kind exact :engine-id "test" :voice-id "one")))

(defun emacsvox-test--individual-preview-response (id &optional status)
  "Return a decoded legacy terminal for ID with STATUS."
  (list :protocol_version 1 :request_id id :type "preview_completed"
        :status (or status "completed") :realized '(:engine_id "test" :voice_id "one")
        :degraded_acss nil :degraded_effects nil :message nil))

(ert-deftest emacsvox-tts-omnivox-preview-failure-stops-the-sequence ()
  "An unavailable sample ends a sequence without submitting the second entry."
  (emacsvox-test--with-complete-preview
   (omnivox-preview-voice-sequence
    (make-list 2 (emacsvox-test--individual-preview-entry)) (lambda (value) (push value results)))
   (omnivox--dispatch-control-response speaker (emacsvox-test--individual-preview-response 41 "failed"))
   (should (= (length writes) 1))
   (should (eq (plist-get (car results) :status) 'failed))
   (should-not tts-stopped-hook)))

(ert-deftest emacsvox-tts-omnivox-preview-stop-cancels-late-callbacks ()
  "Only the preview owner cancels; a late completion cannot start another entry."
  (emacsvox-test--with-complete-preview
   (omnivox-preview-voice-sequence
    (make-list 2 (emacsvox-test--individual-preview-entry)) (lambda (value) (push value results)))
   (let ((late (gethash 41 (omnivox--pending-requests speaker))))
     (run-hook-with-args 'tts-stopped-hook notifier)
     (should-not results)
     (tts-stop)
     (funcall late speaker (emacsvox-test--individual-preview-response 41))
     (should (= (length writes) 1))
     (should (= (length results) 1))
     (should (eq (plist-get (car results) :status) 'cancelled))
     (should-not tts-stopped-hook)
     (should (zerop (hash-table-count (omnivox--pending-requests speaker)))))))

(ert-deftest emacsvox-tts-omnivox-preview-later-error-cleans-up ()
  "A later write error ends the exact sequence and releases its reservation."
  (emacsvox-test--with-complete-preview
   (omnivox-preview-voice-sequence
    (make-list 2 (emacsvox-test--individual-preview-entry)) (lambda (value) (push value results)))
   (cl-letf (((symbol-function 'omnivox--preview-command)
              (lambda (&rest _) (error "Later encoding failure"))))
     (should-error (omnivox--dispatch-control-response
                    speaker (emacsvox-test--individual-preview-response 41))))
   (should (= (length results) 1))
   (should (eq (plist-get (car results) :status) 'failed))
   (should-not tts-stopped-hook)
   (should (zerop (hash-table-count (omnivox--pending-requests speaker))))))

(ert-deftest emacsvox-tts-omnivox-old-preview-omits-relative-rate-visibly ()
  "An older Omnivox is never sent an absolute fallback rate."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-omnivox-old-rate-preview-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (omnivox--control-request-sequence 325)
         result writes)
    (process-put
     process omnivox--control-capabilities-property
     '(:features ("exact_voice_preview")))
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-send-string)
              (lambda (_process command) (unless (equal command "s\n") (push command writes))))
             ((symbol-function 'tts-stop) #'ignore))
          (set-process-coding-system process 'utf-8-unix 'utf-8-unix)
          (tts-queue--install)
          (process-put process 'tts-queue--state (tts-queue--make-state :queue 0 :framing 0))
          (omnivox-preview-voice-sequence
           '((:text "relative preview"
              :selector
              (:kind exact :scope session
               :engine-id "dectalk" :voice-id "Paul")
              :acss nil :rate-offset 4 :effects nil))
           (lambda (value) (setq result value)))
          (let* ((request
                  (emacsvox-test--omnivox-decode-command (car writes)))
                 (identifier (plist-get request :request_id)))
            (should-not (plist-member request :rate_offset))
            (should-not (plist-member (plist-get request :acss) :rate))
            (omnivox--control-process-filter
             process
             (emacsvox-test--omnivox-event
              (list
               :protocol_version 1 :request_id identifier
               :type "preview_completed" :status "completed"
               :requested (plist-get request :selector)
               :realized '(:engine_id "dectalk" :voice_id "Paul")
               :degraded_acss [] :degraded_effects [] :message :null))))
          (should
           (equal
            (plist-get (car (plist-get result :results)) :degraded-acss)
            '(rate-offset))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest emacsvox-tts-omnivox-preview-transports-supported-effects ()
  "Omnivox sends supported post-synthesis effects and reports degradation."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-omnivox-effect-preview-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (omnivox--control-request-sequence 350)
         result writes)
    (process-put
     process omnivox--control-capabilities-property
     '(:features ("exact_voice_preview" "post_synthesis_effects_v1")))
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-send-string)
              (lambda (_process command) (unless (equal command "s\n") (push command writes))))
             ((symbol-function 'tts-stop) #'ignore))
          (set-process-coding-system process 'utf-8-unix 'utf-8-unix)
          (tts-queue--install)
          (process-put process 'tts-queue--state (tts-queue--make-state :queue 0 :framing 0))
          (omnivox-preview-voice-sequence
           (list
            '(:text "effect preview"
              :selector
              (:kind exact :scope session
               :engine-id "dectalk" :voice-id "Paul")
              :acss nil
              :effects
              (:gain 0.5 :low-pass 0.75 :reverb 0.4 :chorus 0.6)))
           (lambda (value) (setq result value)))
          (let* ((request
                  (emacsvox-test--omnivox-decode-command (car writes)))
                 (identifier (plist-get request :request_id))
                 (effects (plist-get request :effects)))
            (should (= (plist-get effects :gain) 0.5))
            (should (= (plist-get effects :low_pass) 0.75))
            (should (= (plist-get effects :reverb) 0.4))
            (should (= (plist-get effects :chorus) 0.6))
            (omnivox--control-process-filter
             process
             (emacsvox-test--omnivox-event
              (list
               :protocol_version 1 :request_id identifier
               :type "preview_completed" :status "completed"
               :requested (plist-get request :selector)
               :realized '(:engine_id "dectalk" :voice_id "Paul")
               :degraded_acss [] :degraded_effects ["low_pass"]
               :message :null))))
          (let ((preview (car (plist-get result :results))))
            (should (equal (plist-get preview :degraded-effects)
                           '(low-pass)))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest emacsvox-tts-omnivox-negotiates-capabilities-and-inventory ()
  "Registration waits for inventory and uses the preferred engine."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-omnivox-negotiation-test" :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-notify-process nil)
         (omnivox-control-capabilities nil)
         (omnivox-engine-inventory nil)
         (omnivox-logical-voice-preferences nil)
         (omnivox-logical-voice-languages nil)
         (omnivox-engine-priority-ids nil)
         (omnivox-fallback-engine-ids '("espeak"))
         (omnivox-disabled-engine-ids nil)
         (omnivox-global-default-selector nil)
         (omnivox-allow-same-language-fallback t)
         (omnivox--logical-acss-table (make-hash-table :test #'equal))
         (omnivox--logical-registry-generation 0)
         (omnivox--logical-registry-signature nil)
         (omnivox-control-last-error nil)
         (omnivox-ready-hook nil)
         (omnivox-initial-routing-ready-hook nil)
         ready-process
         routing-ready-process
         (tts-handle-unicode t)
         (omnivox--control-request-sequence 80)
         writes)
    (puthash "voice-bolden" '(:average_pitch 0.4)
             omnivox--logical-acss-table)
    (add-hook 'omnivox-ready-hook
              (lambda (ready) (setq ready-process ready)))
    (add-hook 'omnivox-initial-routing-ready-hook
              (lambda (ready) (setq routing-ready-process ready)))
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-send-string)
              (lambda (_process command) (push command writes))))
          (omnivox--negotiate-process process)
          (should
           (eq
            (process-get
             process emacsvox-aural--delivery-readiness-process-property)
            'pending))
          (should
           (timerp
            (process-get
             process omnivox--control-negotiation-timer-property)))
          (let* ((request (emacsvox-test--omnivox-decode-command (car writes)))
                 (identifier (plist-get request :request_id)))
            (should (equal (plist-get request :type) "capabilities"))
            (omnivox--control-process-filter
             process
             (emacsvox-test--omnivox-event
              (list
               :protocol_version 1 :request_id identifier
               :type "capabilities" :server_version "1.3.0"
               :supported_protocol_versions [1]
               :deprecated_commands ["set_lang"
                                     "tts_set_notification_channel"]
               :features ["capitalization_presentation_v1"
                          "control_v1" "emacsvox_tx" "engine_inventory"
                          "logical_voice_registration"
                          "playback_marker_events_v1"
                          "presentation_tone_v1"
                          "preferred_engine"
                          "text_repertoire_routing_v1"
                          "tracked_playback_completion"]))))
          (should
           (eq
            (process-get
             process emacsvox-aural--delivery-readiness-process-property)
            'ready))
          (should-not
           (process-get
            process omnivox--control-negotiation-timer-property))
          (should (eq ready-process process))
          (should-not routing-ready-process)
          (should-not tts-handle-unicode)
          (let* ((request (emacsvox-test--omnivox-decode-command (car writes)))
                 (identifier (plist-get request :request_id)))
            (should (equal (plist-get request :type) "inventory"))
            (omnivox--control-process-filter
             process
             (emacsvox-test--omnivox-event
              (list
               :protocol_version 1 :request_id identifier :type "inventory"
               :inventory_generation 3 :preferred_engine_id "winrt"
               :engines []))))
          (let* ((request (emacsvox-test--omnivox-decode-command (car writes)))
                 (identifier (plist-get request :request_id))
                 (definition (car (plist-get request :definitions)))
                 (selector (car (plist-get definition :preferences))))
            (should (equal (plist-get request :type)
                           "register_logical_voices"))
            (should (equal (plist-get selector :kind) "engine_default"))
            (should (equal (plist-get selector :engine_id) "winrt"))
            (omnivox--control-process-filter
             process
             (emacsvox-test--omnivox-event
              (list
               :protocol_version 1 :request_id identifier
               :type "logical_voices_registered"
               :inventory_generation 3
               :registration
               '(:registry_generation 1 :bindings [])))))
          (should (eq routing-ready-process process))
          (should (equal (plist-get omnivox-control-capabilities :type)
                         "capabilities"))
          (should
           (equal
            (plist-get omnivox-control-capabilities :deprecated_commands)
            '("set_lang" "tts_set_notification_channel")))
          (should
           (process-get
            process emacsvox-aural--framed-delivery-process-property))
          (should
           (process-get
            process tts--tracked-playback-completion-property))
          (should
           (process-get process tts--marker-playback-events-property))
          (should
           (process-get
            process tts--capitalization-presentation-property))
          (should
           (=
            (process-get
             process emacsvox-aural--presentation-tone-process-property)
            1))
          (should (= (plist-get omnivox-engine-inventory
                                :inventory_generation)
                     3))
          (should-not omnivox-control-last-error)
          (should (= (hash-table-count
                      (omnivox--pending-requests process))
                     0)))
      (delete-process process))))

(ert-deftest emacsvox-tts-omnivox-aggregates-post-synthesis-capabilities ()
  "Adapter capabilities include effects advertised by any live engine."
  (let ((omnivox-control-capabilities '(:features ("relative_rate_v1")))
        (omnivox-engine-inventory
         '(:engines
           [(:id "eloquence"
             :capabilities
             (:acss (:rate t :average_pitch t)
              :post_synthesis_dimensions
              ["gain" "low_pass" "reverb" "chorus"]))
            (:id "dectalk"
             :capabilities
             (:acss (:rate t :pitch_range t)
              :post_synthesis_dimensions
              ["echo" "gain" "high_pass"]))
            (:id "legacy" :capabilities (:acss (:volume t)))])))
    (let ((capabilities (omnivox-voice-capabilities)))
      (should
       (eq (plist-get capabilities :language-selection) 'logical-voices))
      (should
       (equal (plist-get capabilities :dimensions)
              '(rate-offset average-pitch pitch-range volume)))
      (should
       (equal (plist-get capabilities :post-synthesis-dimensions)
              '(chorus echo gain high-pass low-pass reverb))))))

(ert-deftest emacsvox-tts-omnivox-keeps-inventory-out-of-capabilities ()
  "Capability lookup does not construct or embed the full voice inventory."
  (let ((omnivox-control-capabilities '(:features ("relative_rate_v1")))
        (omnivox-engine-inventory
         '(:engines
           [(:id "eloquence"
             :capabilities
             (:acss (:rate t :average_pitch t)
              :post_synthesis_dimensions ["reverb"]))])))
    (cl-letf (((symbol-function 'omnivox-voice-inventory)
               (lambda ()
                 (ert-fail "Capability lookup constructed the inventory"))))
      (let ((capabilities (omnivox-voice-capabilities)))
        (should (eq (plist-get capabilities :adapter) 'omnivox))
        (should-not (plist-member capabilities :inventory))))))

(ert-deftest emacsvox-tts-omnivox-negotiates-independent-routing-policy ()
  "Modern Omnivox receives global policy before selector-only registration."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-omnivox-routing-policy-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-notify-process nil)
         (omnivox-control-capabilities nil)
         (omnivox-engine-inventory nil)
         (omnivox-routing-policy-registration nil)
         (omnivox-logical-voice-preferences nil)
         (omnivox-logical-voice-languages nil)
         (omnivox-engine-priority-ids '("eloquence" "dectalk"))
         (omnivox-fallback-engine-ids '("espeak"))
         (omnivox-disabled-engine-ids '("dectalk"))
         (omnivox-global-default-selector nil)
         (omnivox-allow-same-language-fallback t)
         (omnivox--logical-acss-table (make-hash-table :test #'equal))
         (omnivox--logical-registry-generation 0)
         (omnivox--logical-registry-signature nil)
         (omnivox--control-request-sequence 100)
         writes)
    (puthash "voice-bolden" '(:average_pitch 0.4)
             omnivox--logical-acss-table)
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-send-string)
              (lambda (_process command) (push command writes))))
          (omnivox--negotiate-process process)
          (let* ((request (emacsvox-test--omnivox-decode-command (car writes)))
                 (identifier (plist-get request :request_id)))
            (omnivox--control-process-filter
             process
             (emacsvox-test--omnivox-event
              (list
               :protocol_version 1 :request_id identifier
               :type "capabilities" :server_version "1.3.0"
               :supported_protocol_versions [1]
               :features
               ["control_v1" "engine_inventory" "engine_recovery_probe"
                "logical_voice_registration" "runtime_routing_policy"]))))
          (let* ((request (emacsvox-test--omnivox-decode-command (car writes)))
                 (identifier (plist-get request :request_id)))
            (should (equal (plist-get request :type) "inventory"))
            (omnivox--control-process-filter
             process
             (emacsvox-test--omnivox-event
              (list
               :protocol_version 1 :request_id identifier :type "inventory"
               :inventory_generation 3 :preferred_engine_id "winrt"
               :routing_policy
               '(:routing_policy_generation 0
                 :policy
                 (:preferred_engine_ids ["winrt"]
                  :fallback_engine_ids [] :disabled_engine_ids []))
               :engine_runtime [] :engines []))))
          (let* ((request (emacsvox-test--omnivox-decode-command (car writes)))
                 (identifier (plist-get request :request_id)))
            (should (equal (plist-get request :type) "set_routing_policy"))
            (should (= (plist-get request :routing_policy_generation) 1))
            (should
             (equal (append (plist-get request :preferred_engine_ids) nil)
                    '("eloquence" "dectalk")))
            (should
             (equal (append (plist-get request :fallback_engine_ids) nil)
                    '("espeak")))
            (should
             (equal (append (plist-get request :disabled_engine_ids) nil)
                    '("dectalk")))
            (omnivox--control-process-filter
             process
             (emacsvox-test--omnivox-event
              (list
               :protocol_version 1 :request_id identifier
               :type "routing_policy_applied" :inventory_generation 4
               :routing_policy
               '(:routing_policy_generation 1
                 :policy
                 (:preferred_engine_ids ["eloquence" "dectalk"]
                  :fallback_engine_ids ["espeak"]
                  :disabled_engine_ids ["dectalk"]))
               :logical_voices
               '(:registry_generation 0 :bindings [])))))
          (let* ((request (emacsvox-test--omnivox-decode-command (car writes)))
                 (definition (car (plist-get request :definitions)))
                 (selector (car (plist-get definition :preferences)))
                 (fallback (plist-get request :fallback_policy)))
            (should (equal (plist-get request :type)
                           "register_logical_voices"))
            (should (equal (plist-get selector :kind) "properties"))
            (should-not (append (plist-get fallback :fallback_engines) nil)))
          (should
           (equal
            (plist-get
             (plist-get omnivox-routing-policy-registration :policy)
             :disabled_engine_ids)
            '("dectalk"))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest emacsvox-tts-omnivox-bounds-control-responses ()
  "The adapter rejects oversized responses before Base64 decoding."
  (should-error
   (omnivox--decode-control-response
    (make-string (1+ omnivox-control-max-encoded-bytes) ?A))
   :type 'error))

(ert-deftest emacsvox-tts-omnivox-bounds-marker-events ()
  "The adapter rejects oversized marker events before Base64 decoding."
  (should-error
   (omnivox--decode-marker-event
    (make-string (1+ omnivox-marker-max-encoded-bytes) ?A))
   :type 'error))

(ert-deftest emacsvox-tts-omnivox-gates-framing-on-capability ()
  "Legacy Omnivox processes are not sent framed presentations."
  (let ((process
        (make-pipe-process
          :name "emacsvox-omnivox-legacy-capability-test"
          :buffer nil :noquery t))
        (tts-speaker-process nil)
        (tts-handle-unicode nil))
    (unwind-protect
        (progn
          (omnivox--handle-capabilities-response
           process
           '(:type "capabilities" :server_version "1.3.0"
             :supported_protocol_versions (1)
             :features ("legacy_commands")))
          (should-not
           (process-get
            process emacsvox-aural--framed-delivery-process-property))
          (should-not
           (process-get
            process tts--tracked-playback-completion-property))
          (should-not
           (process-get
            process tts--capitalization-presentation-property))
          (should-not
           (process-get
            process emacsvox-aural--presentation-tone-process-property)))
      (delete-process process))))

(ert-deftest emacsvox-tts-omnivox-negotiates-timeline-v3-only ()
  "The adapter records older versions as errors and enables timeline V3."
  (let* ((process
         (make-pipe-process
           :name "emacsvox-omnivox-timeline-capability-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-handle-unicode nil)
         (omnivox-control-last-error nil))
    (unwind-protect
        (progn
          (omnivox--handle-capabilities-response
           process
           '(:type "capabilities" :server_version "1.3.0"
             :supported_protocol_versions (1)
             :features ("presentation_timeline_v1")))
          (should
           (=
            (process-get
             process emacsvox-aural--structured-timeline-process-property)
            1))
          (should
           (equal
            (plist-get
             (plist-get omnivox-control-last-error :response) :code)
            "upgrade_required"))
          (omnivox--handle-capabilities-response
           process
           '(:type "capabilities" :server_version "1.3.0"
             :supported_protocol_versions (1)
             :features ("presentation_timeline_v2")))
          (should
           (=
            (process-get
             process emacsvox-aural--structured-timeline-process-property)
            2))
          (should-error
           (emacsvox-aural-structured-timeline-available-p)
           :type 'error)
          (omnivox--handle-capabilities-response
           process
           '(:type "capabilities" :server_version "1.3.0"
             :supported_protocol_versions (1)
             :features ("presentation_timeline_v3")))
          (should
           (=
            (process-get
             process emacsvox-aural--structured-timeline-process-property)
            3))
          (should (emacsvox-aural-structured-timeline-available-p)))
      (delete-process process))))

(ert-deftest emacsvox-tts-omnivox-preserves-structured-voice-selectors ()
  "Logical preferences keep engine IDs separate from native voice IDs."
  (let* ((emacsvox-aural-voice-palette-registry (make-hash-table :test #'eq))
         (omnivox-logical-voice-preferences
          '((voice-annotate
             (exact "dectalk" "paul")
             (exact "eloquence" "eci:v1")
             (engine-default "winrt"))))
         (omnivox-logical-voice-languages '((voice-annotate . "en-US")))
         (omnivox--logical-acss-table (make-hash-table :test #'equal))
         (definition
          (omnivox--logical-definition-json
           (omnivox--logical-voice-id 'voice-annotate)))
         (selectors (plist-get definition :preferences)))
    (should (equal (plist-get definition :language) "en-US"))
    (should (equal (plist-get (aref selectors 0) :engine_id) "dectalk"))
    (should (equal (plist-get (aref selectors 0) :voice_id) "paul"))
    (should (equal (plist-get (aref selectors 1) :engine_id) "eloquence"))
    (should (equal (plist-get (aref selectors 1) :voice_id) "eci:v1"))
    (should (equal (plist-get (aref selectors 2) :kind) "engine_default"))))

(ert-deftest emacsvox-tts-omnivox-voices-emit-logical-routing-directives ()
  "Defined voices select their logical route before legacy style codes."
  (let ((omnivox-voice-table (make-hash-table))
        (omnivox--logical-acss-table (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'omnivox--schedule-logical-registration)
               #'ignore))
      (omnivox-define-voice
       'voice-annotate "[[pitch 1.4]]" '(:average_pitch 0.7)))
    (should
     (equal (omnivox-get-voice-command 'voice-annotate)
            "[[logical_voice voice-annotate]] [[pitch 1.4]]"))
    (should
     (equal (gethash "voice-annotate" omnivox--logical-acss-table)
            '(:average_pitch 0.7)))
    (should-error
     (omnivox--logical-voice-directive "invalid voice") :type 'error)))

(ert-deftest emacsvox-tts-omnivox-scales-average-pitch-contrast ()
  "Average-pitch contrast is consistent across structured and inline speech."
  (let ((omnivox-average-pitch-contrast 0.5)
        (omnivox-voice-table (make-hash-table))
        (omnivox--logical-acss-table (make-hash-table :test #'equal))
        (omnivox--generated-average-pitch-table (make-hash-table :test #'eq)))
    (should
     (< (abs (- (omnivox-scale-average-pitch (/ 5.0 9.0))
                (/ 5.0 9.0)))
        1e-9))
    (should
     (< (abs (- (omnivox-scale-average-pitch (/ 6.0 9.0))
                (/ 5.5 9.0)))
        1e-9))
    (should
     (< (abs (- (omnivox-scale-average-pitch 1.0) (/ 7.0 9.0)))
        1e-9))
    (should
     (< (abs (- (plist-get
                 (omnivox--scale-acss-json '(:average_pitch 0.4 :stress 0.7))
                 :average_pitch)
                (+ (/ 5.0 9.0) (* 0.5 (- 0.4 (/ 5.0 9.0))))))
        1e-9))
    (cl-letf (((symbol-function 'omnivox--schedule-logical-registration)
               #'ignore))
      (omnivox-define-voice-from-acss
       'emacsvox-test-pitch (make-acss :average-pitch 6)))
    (should
     (equal
      (omnivox-get-voice-command 'emacsvox-test-pitch)
      "[[logical_voice emacsvox-test-pitch]] [[pitch 1.1]]"))
    (let ((omnivox-average-pitch-contrast 1.0))
      (should
       (equal
        (omnivox-get-voice-command 'emacsvox-test-pitch)
        "[[logical_voice emacsvox-test-pitch]] [[pitch 1.2]]")))))

(ert-deftest emacsvox-tts-omnivox-zero-pitch-contrast-is-neutral ()
  "Zero contrast suppresses average-pitch variation without losing identity."
  (let ((omnivox-average-pitch-contrast 0.0))
    (should
     (= (omnivox-scale-average-pitch 0.0) (/ 5.0 9.0)))
    (should
     (= (omnivox-scale-average-pitch 1.0) (/ 5.0 9.0)))
    (should (equal (omnivox--average-pitch-command 0) "[[pitch 1.0]]"))
    (should (equal (omnivox--average-pitch-command 9) "[[pitch 1.0]]"))))

(ert-deftest emacsvox-tts-omnivox-registers-stable-logical-voice-aliases ()
  "Portable and personality names retain identity and share ACSS style."
  (let ((emacsvox-aural-voice-palette-registry (make-hash-table :test #'eq))
        (voice-setup--generated-acss-table (make-hash-table :test #'eq))
        (semantic-name 'emacsvox-test-semantic-voice)
        (omnivox-logical-voice-preferences
         '((emacsvox-test-semantic-voice
            (engine-default "espeak"))))
        (omnivox-logical-voice-languages
         '((emacsvox-test-semantic-voice . "en-US")))
        (omnivox-average-pitch-contrast 1.0)
        (omnivox--logical-acss-table (make-hash-table :test #'equal))
        (voice-setup-defined-voices '(emacsvox-test-semantic-voice)))
    (set semantic-name 'acss-a4-s6)
    (unwind-protect
        (progn
          (puthash "acss-a4-s6" '(:average_pitch 0.4)
                   omnivox--logical-acss-table)
          (cl-letf
              (((symbol-function 'omnivox--active-palette-entries)
                (lambda ()
                  '((annotate . emacsvox-test-semantic-voice)))))
            (should
             (equal
              (omnivox--logical-voice-ids)
              '("acss-a4-s6" "annotate"
                "emacsvox-test-semantic-voice")))
            (should
             (equal
              (plist-get
               (omnivox--logical-definition-json "annotate") :acss)
              '(:average_pitch 0.4)))
            (let* ((definition
                    (omnivox--logical-definition-json
                     "emacsvox-test-semantic-voice"))
                 (selector (aref (plist-get definition :preferences) 0)))
              (should (equal (plist-get definition :language) "en-US"))
              (should
               (equal (plist-get definition :acss) '(:average_pitch 0.4)))
              (should (equal (plist-get selector :kind) "engine_default"))
              (should (equal (plist-get selector :engine_id) "espeak")))))
      (makunbound semantic-name))))

(ert-deftest emacsvox-tts-omnivox-logical-generations-are-content-based ()
  "Identical registry retries retain a generation and changes advance it."
  (let ((omnivox-logical-voice-preferences nil)
        (omnivox-logical-voice-languages nil)
        (omnivox-fallback-engine-ids '("espeak"))
        (omnivox-global-default-selector nil)
        (omnivox-allow-same-language-fallback t)
        (omnivox--logical-acss-table (make-hash-table :test #'equal))
        (omnivox--logical-registry-generation 0)
        (omnivox--logical-registry-signature nil))
    (puthash "voice-bolden" '(:average_pitch 0.4)
             omnivox--logical-acss-table)
    (let ((first (omnivox--logical-registry-snapshot))
          (retry (omnivox--logical-registry-snapshot)))
      (should (= (plist-get first :registry_generation) 1))
      (should (= (plist-get retry :registry_generation) 1)))
    (puthash "voice-annotate" '(:stress 0.0)
             omnivox--logical-acss-table)
    (should (= (plist-get (omnivox--logical-registry-snapshot)
                          :registry_generation)
               2))))

(ert-deftest emacsvox-tts-omnivox-normalizes-logical-acss ()
  "Emacs ACSS values become clamped zero-to-one logical voice styles."
  (let ((style (make-acss :average-pitch 9 :pitch-range -2
                          :stress 5 :richness nil)))
    (should
     (equal
      (omnivox--normalized-acss-json style)
      '(:average_pitch 1.0 :pitch_range 0.0
        :stress 0.5555555555555556)))))

(ert-deftest emacsvox-tts-static-voice-inventory-preserves-identities ()
  "Static adapter families become structured engine/voice inventory."
  (let* ((tts-voice-capabilities-function #'outloud-voice-capabilities)
         (tts-voice-inventory-function #'tts-default-voice-inventory)
         (inventory (tts-voice-inventory))
         (engine (car (plist-get inventory :engines)))
         (voice (car (plist-get engine :voices))))
    (should (equal (plist-get inventory :adapter) "outloud"))
    (should (equal (plist-get inventory :source) "static"))
    (should (equal (plist-get inventory :preview-support) "family"))
    (should (equal (plist-get inventory :routing-policy-support)
                   "unsupported"))
    (should (equal (plist-get engine :engine-id) "outloud"))
    (should (equal (plist-get voice :engine-id) "outloud"))
    (should (stringp (plist-get voice :voice-id)))
    (should (stringp (plist-get voice :display-name)))
    (setf (plist-get voice :display-name) "changed")
    (should-not
     (equal
      (plist-get
       (car
        (plist-get
         (car (plist-get (tts-voice-inventory) :engines)) :voices))
       :display-name)
      "changed"))))

(ert-deftest emacsvox-tts-omnivox-projects-live-inventory ()
  "Omnivox inventory keeps engine and native voice IDs separate."
  (let* ((tts-speaker-process nil)
         (omnivox-engine-inventory
          '(:type "inventory" :inventory_generation 7
            :preferred_engine_id "eloquence"
            :engines
            ((:id "eloquence" :display_name "Eloquence" :version "6.1"
              :availability (:status "available")
              :health (:status "healthy")
              :default_voice_id "v1"
              :capabilities
              (:acss (:rate t :average_pitch nil)
               :markers (:word t))
              :voices
              ((:id (:engine_id "eloquence" :voice_id "eci:v1")
                :display_name "Adult male" :language "en-US"
                :gender "male" :quality "standard"
                :availability (:status "available")))))))
         (omnivox-engine-inventory-time '(0 0 0 0))
         (inventory (omnivox-voice-inventory))
         (engine (car (plist-get inventory :engines)))
         (voice (car (plist-get engine :voices))))
    (should (= (plist-get inventory :generation) 7))
    (should (equal (plist-get inventory :source) "cached"))
    (should (plist-get inventory :stale))
    (should (equal (plist-get inventory :preferred-engine-id) "eloquence"))
    (should (equal (plist-get engine :health) "healthy"))
    (should (equal (plist-get voice :engine-id) "eloquence"))
    (should (equal (plist-get voice :voice-id) "eci:v1"))))

(ert-deftest emacsvox-tts-omnivox-projects-runtime-engine-status ()
  "Normalized inventory keeps dynamic circuit state separate from capability."
  (let* ((omnivox-control-capabilities
          '(:features ("runtime_routing_policy" "engine_recovery_probe")))
         (omnivox-engine-inventory
          '(:type "inventory" :inventory_generation 9
            :preferred_engine_id "eloquence"
            :routing_policy
            (:routing_policy_generation 2
             :policy
             (:preferred_engine_ids ("eloquence" "dectalk")
              :fallback_engine_ids ("espeak")
              :disabled_engine_ids ("dectalk")))
            :engine_runtime
            ((:engine_id "eloquence" :circuit "cooldown"
              :last_failure "helper exited" :cooldown_remaining_ms 900
              :disabled_by_policy nil))
            :engines
            ((:id "eloquence" :display_name "Eloquence"
              :availability (:status "available")
              :health (:status "degraded" :reason "recovering")
              :capabilities
              (:audio_output "buffered_pcm"
               :acss (:rate t) :markers (:word t :native_index t))
              :voices nil))))
         (omnivox-engine-inventory-time '(0 0 0 0))
         (inventory (omnivox-voice-inventory))
         (engine (car (plist-get inventory :engines))))
    (should (equal (plist-get inventory :preferred-engine-order)
                   '("eloquence" "dectalk")))
    (should (equal (plist-get inventory :disabled-engine-ids) '("dectalk")))
    (should (equal (plist-get engine :audio-output) "buffered_pcm"))
    (should (equal (plist-get engine :circuit) "cooldown"))
    (should (equal (plist-get engine :last-failure) "helper exited"))
    (should (= (plist-get engine :cooldown-remaining-ms) 900))
    (should (equal (plist-get engine :marker-support)
                   '(word native-index)))
    (should (equal (plist-get engine :anchor-support)
                   "exact/native-index"))))

(ert-deftest emacsvox-tts-omnivox-requests-explicit-recovery-probe ()
  "The adapter sends one bounded probe request and refreshes its inventory."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-omnivox-recovery-probe-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-notify-process nil)
         (omnivox--control-request-sequence 500)
         writes result)
    (unwind-protect
        (progn
          (process-put
           process omnivox--control-capabilities-property
           '(:features ("engine_recovery_probe" "engine_inventory")))
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (_process command) (push command writes))))
            (omnivox-request-engine-recovery-probe
             "eloquence" (lambda (value) (setq result value)))
            (let* ((request
                    (emacsvox-test--omnivox-decode-command (car writes)))
                   (identifier (plist-get request :request_id)))
              (should
               (equal (plist-get request :type)
                      "request_engine_recovery_probe"))
              (should (equal (plist-get request :engine_id) "eloquence"))
              (omnivox--control-process-filter
               process
               (emacsvox-test--omnivox-event
                (list
                 :protocol_version 1 :request_id identifier
                 :type "engine_recovery_probe_requested"
                 :inventory_generation 10 :engine_id "eloquence"))))
            (should
             (equal (plist-get result :type)
                    "engine_recovery_probe_requested"))
            (should
             (equal
              (plist-get
               (emacsvox-test--omnivox-decode-command (car writes)) :type)
              "inventory"))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest emacsvox-tts-omnivox-reports-process-inventory-agreement ()
  "Normalized inventory diagnoses main and notification process divergence."
  (let* ((speaker
          (make-pipe-process
           :name "emacsvox-omnivox-agreement-speaker"
           :buffer nil :noquery t))
         (notifier
          (make-pipe-process
           :name "emacsvox-omnivox-agreement-notifier"
           :buffer nil :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process notifier)
         (inventory
          '(:inventory_generation 4 :preferred_engine_id "eloquence")))
    (unwind-protect
        (progn
          (process-put speaker omnivox--control-inventory-property inventory)
          (process-put notifier omnivox--control-inventory-property
                       (copy-tree inventory))
          (should
           (equal (omnivox--inventory-process-agreement) "agree"))
          (process-put
           notifier omnivox--control-inventory-property
           '(:inventory_generation 4 :preferred_engine_id "dectalk"))
          (should
           (equal (omnivox--inventory-process-agreement) "differ"))
          (delete-process notifier)
          (should
           (equal (omnivox--inventory-process-agreement) "single-process")))
      (when (process-live-p speaker) (delete-process speaker))
      (when (process-live-p notifier) (delete-process notifier)))))

(ert-deftest emacsvox-tts-swiftmac-projects-enumerated-voice-cache ()
  "SwiftMac exposes installed native IDs without parsing them into engine IDs."
  (let* ((swiftmac-voice-inventory-cache
          '((:engine-id "swiftmac"
             :voice-id "com.apple.voice.compact.en-AU.Karen"
             :display-name "Karen" :language "en-AU"
             :gender "female" :quality "default"
             :availability "available")))
         (swiftmac-voice-inventory-time (current-time))
         (swiftmac-voice-inventory-error nil)
         (inventory (swiftmac-voice-inventory))
         (engine (car (plist-get inventory :engines)))
         (voice (car (plist-get engine :voices))))
    (should (equal (plist-get inventory :source) "live"))
    (should (equal (plist-get inventory :preview-support) "exact"))
    (should (equal (plist-get voice :engine-id) "swiftmac"))
    (should
     (equal (plist-get voice :voice-id)
            "com.apple.voice.compact.en-AU.Karen"))))

(ert-deftest emacsvox-tts-swiftmac-preview-preserves-native-voice-id ()
  "SwiftMac exact preview emits the selected installed native identifier."
  (let ((tts-voice-inventory-function #'swiftmac-voice-inventory)
        (swiftmac-voice-inventory-cache
         '((:engine-id "swiftmac"
            :voice-id "com.apple.voice.compact.en-AU.Karen"
            :display-name "Karen" :language "en-AU"
            :availability "available")))
        (swiftmac-voice-inventory-time (current-time))
        (swiftmac-voice-inventory-error nil))
    (should
     (equal
      (swiftmac-voice-preview-code
       '(:kind exact :scope session :engine-id "swiftmac"
         :voice-id "com.apple.voice.compact.en-AU.Karen"))
      " [{voice com.apple.voice.compact.en-AU.Karen}] "))))

(ert-deftest emacsvox-tts-omnivox-registers-both-processes-atomically ()
  "Both servers share a generation but use their own preferred engine."
  (let* ((emacsvox-aural-voice-palette-registry (make-hash-table :test #'eq))
         (voice-setup--generated-acss-table (make-hash-table :test #'eq))
         (speaker
          (make-pipe-process
           :name "emacsvox-omnivox-registration-speaker"
           :buffer nil :noquery t))
         (notifier
          (make-pipe-process
           :name "emacsvox-omnivox-registration-notifier"
           :buffer nil :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process notifier)
         (omnivox-logical-voice-preferences nil)
         (omnivox-logical-voice-languages nil)
         (omnivox-engine-priority-ids nil)
         (omnivox-fallback-engine-ids '("espeak"))
         (omnivox-disabled-engine-ids nil)
         (omnivox-global-default-selector nil)
         (omnivox-allow-same-language-fallback t)
         (omnivox--logical-acss-table (make-hash-table :test #'equal))
         (voice-setup-defined-voices nil)
         (omnivox--logical-registry-generation 0)
         (omnivox--logical-registry-signature nil)
         (omnivox--control-request-sequence 200)
         writes)
    (puthash "voice-annotate" '(:stress 0.0)
             omnivox--logical-acss-table)
    (cl-letf (((symbol-function 'omnivox--active-palette-entries)
               (lambda () nil)))
      (unwind-protect
          (progn
          (process-put
           speaker omnivox--control-capabilities-property
           '(:type "capabilities"
             :features ("engine_inventory" "logical_voice_registration")))
          (process-put
           speaker omnivox--control-inventory-property
           '(:type "inventory" :preferred_engine_id "winrt"))
          (process-put
           notifier omnivox--control-capabilities-property
           '(:type "capabilities"
             :features ("engine_inventory" "logical_voice_registration")))
          (process-put
           notifier omnivox--control-inventory-property
           '(:type "inventory" :preferred_engine_id "espeak"))
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (process command)
                  (push (cons process command) writes))))
            (should (= (omnivox-register-logical-voices) 2)))
          (should (= (length writes) 2))
          (dolist (entry writes)
            (let* ((request
                    (emacsvox-test--omnivox-decode-command (cdr entry)))
                   (definition (car (plist-get request :definitions)))
                   (selector (car (plist-get definition :preferences)))
                   (expected
                    (if (eq (car entry) speaker) "winrt" "espeak")))
              (should (equal (plist-get request :type)
                             "register_logical_voices"))
              (should (= (plist-get request :registry_generation) 1))
              (should (= (length (plist-get request :definitions)) 1))
              (should (equal (plist-get selector :engine_id) expected)))))
        (delete-process speaker)
        (delete-process notifier)))))

(defun emacsvox-test--tts-capture-protocol (thunk)
  "Call THUNK and return chronological speech protocol writes."
  (let ((tts-speaker-process 'speaker)
        writes)
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (process string)
                 (push (list process string) writes))))
      (funcall thunk))
    (nreverse writes)))

(ert-deftest emacsvox-tts-protocol-queues-text-and-control-codes ()
  "Text and engine control codes retain their wire representation."
  (should
   (equal
    (emacsvox-test--tts-capture-protocol
     (lambda ()
       (tts--protocol-queue-text "hello")
       (tts--protocol-queue-code "voice")
       (tts--protocol-queue-text "   ")))
    '((speaker "q {hello }\n")
      (speaker "c {voice }\n")))))

(ert-deftest emacsvox-tts-protocol-dispatches-speech-operations ()
  "Core speech operations retain their exact server commands."
  (should
   (equal
    (emacsvox-test--tts-capture-protocol
     (lambda ()
       (tts--protocol-dispatch)
       (tts--protocol-say "hello")
       (tts--protocol-letter "x")
       (tts--protocol-stop)
       (tts--protocol-version)))
    '((speaker "d\n")
      (speaker "tts_say { hello}\n")
      (speaker "l {x}\n")
      (speaker "s\n")
      (speaker "version\n")))))

(defun emacsvox-test--pronunciation-result (text term pronunciation)
  "Apply one pronunciation to TEXT, bounding a regression's replacement loop."
  (with-temp-buffer
    (insert text)
    (let ((table (make-hash-table :test #'equal))
          (replace (symbol-function 'tts--replace-pronunciation))
          (replacements 0))
      (puthash term pronunciation table)
      (cl-letf (((symbol-function 'tts--replace-pronunciation)
                 (lambda (replacement)
                   (when (> (cl-incf replacements) 50)
                     (ert-fail "Pronunciation did not make progress"))
                   (funcall replace replacement))))
        (tts-apply-pronunciations table))
      (buffer-string))))

(ert-deftest emacsvox-tts-pronunciation-rejects-empty-literal-entries ()
  "Entry points reject empty literal terms without changing saved dictionaries."
  (let ((emacsvox-pronounce-dictionaries (make-hash-table :test #'eq)))
    (emacsvox-pronounce-set-dictionary 'review '(("word" . "spoken")))
    (dolist (replacement '("" "x"))
      (should-error
       (emacsvox-pronounce-set-dictionary
        'review `(("valid" . "word") ("" . ,replacement)))
       :type 'user-error)
      (should-error
       (emacsvox-pronounce-add-dictionary-entry 'review "" replacement)
       :type 'user-error)
      (with-temp-buffer
        (setq-local emacsvox-pronounce-table (make-hash-table :test #'equal))
        (should-error (emacsvox-pronounce-add-local-entry "" replacement)
                      :type 'user-error)
        (should (= 0 (hash-table-count emacsvox-pronounce-table)))))
    (should (equal (emacsvox-pronounce-get-dictionary 'review)
                   '(("word" . "spoken"))))))

(ert-deftest emacsvox-tts-pronunciation-editor-rejects-empty-literal-entries ()
  "A widget edit cannot bypass the dictionary entry validation."
  (let ((emacsvox-pronounce-dictionaries (make-hash-table :test #'eq)))
    (emacsvox-pronounce-set-dictionary 'review '(("word" . "spoken")))
    (cl-letf (((symbol-function 'widget-value) (lambda (_) '(("" . "x")))))
      (should-error
       (funcall (emacsvox-pronounce-edit-generate-callback 'review) nil)
       :type 'user-error))
    (should (equal (emacsvox-pronounce-get-dictionary 'review)
                   '(("word" . "spoken"))))))

(ert-deftest emacsvox-tts-pronunciation-imports-headerless-dictionary-on-first-load ()
  "A saved dictionary loads even when its warning needs fresh Lisp libraries."
  (let ((file (make-temp-file "emacsvox-pronunciation-" nil ".el"))
        (emacs (expand-file-name invocation-name invocation-directory)))
    (unwind-protect
        (progn
          ;; Saved dictionaries have no lexical-binding header.  Use a fresh
          ;; process so earlier warnings cannot hide a first-load failure.
          (with-temp-file file
            (insert "(emacsvox-pronounce-set-dictionary 'review '((\"word\" . \"spoken\")))\n"))
          (with-temp-buffer
            (let ((status
                   (call-process
                    emacs nil t nil "-Q" "--batch" "-L" emacsvox-lisp-directory
                    "-l" "emacsvox-preamble"
                    "--eval"
                    (prin1-to-string
                     `(progn
                        (emacsvox-pronounce-load-dictionaries ,file)
                        (unless (and emacsvox-pronounce-dictionaries-loaded
                                     (equal (emacsvox-pronounce-get-dictionary 'review)
                                            '(("word" . "spoken"))))
                          (error "Saved pronunciation dictionary did not load")))))))
              (unless (eq status 0) (ert-fail (buffer-string))))))
      (delete-file file))))

(ert-deftest emacsvox-tts-pronunciation-import-rejects-empty-literal-entries ()
  "Persisted invalid entries report their cause and leave the dictionary intact."
  (let ((file (make-temp-file "emacsvox-pronunciation-" nil ".el"))
        (emacsvox-pronounce-dictionaries (make-hash-table :test #'eq))
        (emacsvox-pronounce-dictionaries-loaded nil)
        messages)
    (unwind-protect
        (progn
          (emacsvox-pronounce-set-dictionary 'review '(("word" . "spoken")))
          (with-temp-file file
            (insert "(emacsvox-pronounce-set-dictionary 'review '((\"\" . \"x\")))\n"))
          (cl-letf (((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages))))
            (emacsvox-pronounce-load-dictionaries file))
          (should-not emacsvox-pronounce-dictionaries-loaded)
          (should (equal (emacsvox-pronounce-get-dictionary 'review)
                         '(("word" . "spoken"))))
          (should (cl-some (lambda (message) (string-match-p "empty" message))
                           messages)))
      (delete-file file))))

(ert-deftest emacsvox-tts-pronunciation-runtime-rejects-old-empty-literals ()
  "Invalid entries already in a table cannot hang speech preparation."
  (dolist (replacement '("" "x"))
    (should-error
     (emacsvox-test--pronunciation-result "sample" "" replacement)
     :type 'user-error)))

(ert-deftest emacsvox-tts-pronunciation-zero-width-templates-make-progress ()
  "Empty matches visit each source boundary once, including end of buffer."
  (dolist (case '(("ab" "$" "x" "abx")
                  ("ab\ncd" "$" "x" "abx\ncdx")
                  ("ab\ncd" "^" "x" "xab\nxcd")
                  ("é猫" "" "x" "xéx猫x")
                  ("ab" "a*" "x" "xxbx")
                  ("" "$" "x" "x")
                  ("ab" "$" "" "ab")
                  ("ab" "" "" "ab")))
    (pcase-let ((`(,text ,pattern ,replacement ,expected) case))
      (should
       (equal (substring-no-properties
               (emacsvox-test--pronunciation-result
                text pattern
                (cons #'re-search-forward (lambda (_) replacement))))
              expected)))))

(ert-deftest emacsvox-tts-pronunciation-deletion-preserves-adjacent-matches ()
  "Deleting a nonempty match remains valid even when point does not advance."
  (dolist (pronunciation (list "" (cons #'search-forward (lambda (_) ""))
                              (cons #'re-search-forward (lambda (_) ""))))
    (should (equal (emacsvox-test--pronunciation-result "aaa b" "a" pronunciation)
                   " b"))))

(ert-deftest emacsvox-tts-pronunciation-keeps-properties-and-template-entries ()
  "Progress handling keeps source properties and accepts empty template patterns."
  (with-temp-buffer
    (setq-local emacsvox-pronounce-table (make-hash-table :test #'equal))
    (emacsvox-pronounce-add-local-entry
     "" (cons #'re-search-forward (lambda (_) "x")))
    (should (= 1 (hash-table-count emacsvox-pronounce-table))))
  (let* ((text (propertize "ab" 'personality 'voice-bolden))
         (result (emacsvox-test--pronunciation-result
                  text "^" (cons #'re-search-forward (lambda (_) "x")))))
    (should (equal (substring-no-properties result) "xab"))
    (should (eq (get-text-property 1 'personality result) 'voice-bolden))
    (should (eq (get-text-property 2 'personality result) 'voice-bolden))))

(ert-deftest emacsvox-tts-list-speech-preserves-outer-pronunciation ()
  "List speech from a pronunciation callback preserves both utterances."
  (let ((tts-stop-immediately nil)
        (tts-speaker-process nil)
        (tts-handle-unicode nil)
        (emacsvox-pronounce-table (make-hash-table :test #'equal))
        (emacsvox-pronounce-personality nil)
        (voice-lock-mode nil)
        (emacsvox-use-icons nil)
        queued)
    (puthash "outer"
             (cons #'search-forward
                   (lambda (_)
                     (tts-speak-list '("inner"))
                     "replacement"))
             emacsvox-pronounce-table)
    (unwind-protect
        (cl-letf (((symbol-function 'emacsvox-aural-prepared-text-p)
                   (lambda (_) t))
                  ((symbol-function 'tts-speak) #'tts--speak-transaction)
                  ((symbol-function 'tts--protocol-sync) #'ignore)
                  ((symbol-function 'tts-move-across-a-chunk)
                   (lambda (&rest _) (goto-char (point-max)) t))
                  ((symbol-function 'tts-voice-reset-code) (lambda () "reset"))
                  ((symbol-function 'tts--protocol-queue-code) #'ignore)
                  ((symbol-function 'tts--protocol-queue-text)
                   (lambda (text) (push text queued)))
                  ((symbol-function 'tts--protocol-dispatch) #'ignore))
          (tts--speak-transaction "prefix-long-enough outer suffix")
          (should (equal (nreverse queued)
                         '("inner, " "prefix-long-enough replacement suffix"))))
      (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
        (kill-buffer scratch)))
    (should-not tts--scratch-buffers-in-use)
    (should-not (get-buffer " *tts-scratch-buffer* <2>"))))

(ert-deftest emacsvox-tts-list-speech-preserves-grouping-and-context ()
  "List assembly retains voice properties and speaks from the caller's buffer."
  (with-temp-buffer
    (setq-local tts-punctuation-mode 'all)
    (let ((origin (current-buffer))
          (tts-speaker-process nil)
          spoken)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text)
                   (should (eq (current-buffer) origin))
                   (should (eq tts-punctuation-mode 'some))
                   (setq spoken text))))
        (should (tts-speak-list
                 (list "one" (propertize "two" 'personality 'voice-bolden)
                       "three") '(2 1))))
      (should (equal (substring-no-properties spoken) "one two, three, "))
      (should (eq (get-text-property 4 'personality spoken) 'voice-bolden))
      (should (eq (get-text-property 7 'personality spoken) 'voice-bolden))
      (should (eq tts-punctuation-mode 'all)))))

(ert-deftest emacsvox-tts-list-speech-cleans-up-after-assembly-error ()
  "Failed list construction leaves an enclosing speech buffer and point intact."
  (let ((outer (get-buffer-create " *tts-scratch-buffer* "))
        assembly-buffer)
    (unwind-protect
        (with-current-buffer outer
          (erase-buffer)
          (insert "outer text")
          (goto-char 4)
          (let ((format-function (symbol-function 'format)))
            (cl-letf (((symbol-function 'format)
                       (lambda (format-string &rest arguments)
                         (if (equal format-string " %s")
                             (progn
                               (setq assembly-buffer (current-buffer))
                               (error "List formatting failed"))
                           (apply format-function format-string arguments)))))
              (should-error (tts-speak-list '("inner" 42)))))
          (should (equal (buffer-string) "outer text"))
          (should (= (point) 4))
          (should assembly-buffer)
          (should-not (buffer-live-p assembly-buffer)))
      (kill-buffer outer))))

(ert-deftest emacsvox-tts-reading-preserves-paste-settings-and-undo ()
  "Reading text cannot change the next paste or disable a paste's undo action."
  (let* ((tts-stop-immediately nil) (emacsvox-speak-messages nil)
         (emacsvox-pronounce-table nil) (voice-lock-mode nil)
         (emacsvox-use-icons nil) (last-command nil) (this-command 'yank)
         (select-enable-clipboard nil) (select-enable-primary nil)
         (interprogram-paste-function nil) (interprogram-cut-function nil)
         (settings '(invisible intangible)) (yank-excluded-properties settings)
         (yank-undo-function nil) (calls 0)
         (cancel (lambda (start end) (cl-incf calls) (delete-region start end)))
         (kill-ring (list (propertize "First" 'yank-handler (list nil nil nil cancel))
                          (propertize "Second" 'invisible t 'intangible t)))
         (kill-ring-yank-pointer kill-ring) queued)
    (with-temp-buffer
      (yank)
      (should (eq yank-undo-function cancel))
      (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
                ((symbol-function 'tts-voice-reset-code) (lambda () "reset"))
                ((symbol-function 'tts--protocol-queue-code) #'ignore)
                ((symbol-function 'tts--protocol-queue-text) (lambda (s) (push s queued)))
                ((symbol-function 'tts--protocol-dispatch) #'ignore))
        (tts--speak-transaction "Reading"))
      (should (equal queued '("Reading")))
      (setq last-command 'yank this-command 'yank-pop)
      (yank-pop 1)
      (should (= calls 1))
      (should (eq yank-excluded-properties settings))
      (should (equal (buffer-string) "Second"))
      (should-not (invisible-p 1))
      (should-not (get-text-property 1 'intangible)))))

(ert-deftest emacsvox-tts-reading-ignores-paste-handlers ()
  "A paste filter must not rewrite speech or uncover invisible words."
  (dolist (kind '(transform handler property))
    (let* ((tts-stop-immediately nil) (voice-lock-mode nil)
           (emacsvox-pronounce-table nil) (emacsvox-use-icons nil)
           (text (concat "Left " (propertize "Middle" 'invisible t) " Right"))
           (calls 0) queued
           (yank-transform-functions
            (when (eq kind 'transform)
              (list (lambda (s) (cl-incf calls) (substring-no-properties s)))))
           (yank-handled-properties
            (cons (cons 'sample
                        (lambda (value _start _end) (when value (cl-incf calls))))
                  yank-handled-properties)))
      (pcase kind
        ('handler
         (put-text-property 0 (length text) 'yank-handler
                            (list (lambda (_) (cl-incf calls) (insert "Replacement"))) text))
        ('property (put-text-property 0 (length text) 'sample t text)))
      (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
                ((symbol-function 'tts-voice-reset-code) (lambda () "reset"))
                ((symbol-function 'tts--protocol-queue-code) #'ignore)
                ((symbol-function 'tts--protocol-queue-text) (lambda (s) (push s queued)))
                ((symbol-function 'tts--protocol-dispatch) #'ignore))
        (tts--speak-transaction text))
      (should (= calls 0))
      (should (equal (split-string (apply #'concat (nreverse queued))) '("Left" "Right"))))))

(ert-deftest emacsvox-tts-completion-cannot-insert-the-last-utterance ()
  "Speech preparation must not add words to later buffer searches."
  (require 'dabbrev)
  (require 'hippie-exp)
  (let ((tts-stop-immediately nil) (emacsvox-speak-messages nil)
        (emacsvox-pronounce-table nil) (voice-lock-mode nil)
        (emacsvox-use-icons nil) (last-command nil)
        (scratch " *tts-scratch-buffer* "))
    (dolist (failed '(nil t))
      (dolist (cmd '(dabbrev-expand hippie-expand))
        (ert-info ((format "%s, dispatch failure %S" cmd failed))
          (let (queued)
            (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
                      ((symbol-function 'tts-voice-reset-code) (lambda () "reset"))
                      ((symbol-function 'tts--protocol-queue-code) #'ignore)
                      ((symbol-function 'tts--protocol-queue-text)
                       (lambda (text) (push text queued)))
                      ((symbol-function 'tts--protocol-dispatch)
                       (lambda () (when failed (error "Test dispatch failed")))))
              (if failed
                  (should-error (tts--speak-transaction "zvqheard"))
                (tts--speak-transaction "zvqheard")))
            (should (equal queued '("zvqheard")))
            (with-temp-buffer
              (rename-buffer "Expansion example" t)
              (insert "zvqwritten")
              (let* ((this-command cmd)
                     (buffers (list scratch (buffer-name)))
                     (dabbrev-search-these-buffers-only buffers)
                     (hippie-expand-only-buffers (mapcar #'regexp-quote buffers))
                     (hippie-expand-try-functions-list '(try-expand-dabbrev-all-buffers)))
                (with-temp-buffer
                  (insert "zvq")
                  (funcall cmd nil)
                  (should (equal (buffer-string) "zvqwritten")))))))))))

(ert-deftest emacsvox-tts-reentrant-speech-preserves-outer-text ()
  "Nested speech cannot erase the enclosing TTS preparation buffer."
  (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
    (kill-buffer scratch))
  (let ((tts-stop-immediately nil)
        (emacsvox-pronounce-table nil)
        (emacsvox-pronounce-personality nil)
        (voice-lock-mode nil)
        (emacsvox-use-icons nil)
        nested
        queued)
    (unwind-protect
        (cl-letf
            (((symbol-function 'emacsvox-aural-prepared-text-p)
              (lambda (_text) t))
             ((symbol-function 'tts--protocol-sync) #'ignore)
             ((symbol-function 'tts-move-across-a-chunk)
              (lambda (&rest _arguments)
                (goto-char (point-max))
                t))
             ((symbol-function 'tts-voice-reset-code)
              (lambda () "reset"))
             ((symbol-function 'tts--protocol-queue-code)
              (lambda (_code)
                (unless nested
                  (setq nested t)
                  (tts--speak-transaction "inner"))))
             ((symbol-function 'tts--protocol-queue-text)
              (lambda (text) (push text queued)))
             ((symbol-function 'tts--protocol-dispatch) #'ignore))
          (tts--speak-transaction "outer"))
      (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
        (kill-buffer scratch)))
    (should (equal (nreverse queued) '("inner" "outer")))
    (should-not (get-buffer " *tts-scratch-buffer* <2>"))))

(ert-deftest emacsvox-tts-ordinary-speech-stops-only-the-current-lane ()
  "Legacy foreground speech must not stop an independent notifier process."
  (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
    (kill-buffer scratch))
  (let ((tts-stop-immediately t)
        (emacsvox-pronounce-table nil)
        (emacsvox-pronounce-personality nil)
        (voice-lock-mode nil)
        (emacsvox-use-icons nil)
        stops)
    (unwind-protect
        (cl-letf
            (((symbol-function 'emacsvox-aural-prepared-text-p)
              (lambda (_text) t))
             ((symbol-function 'tts-stop)
              (lambda (&optional all) (push all stops)))
             ((symbol-function 'tts-notify-stop)
              (lambda ()
                (ert-fail "Foreground speech stopped notification speech")))
             ((symbol-function 'tts--protocol-sync) #'ignore)
             ((symbol-function 'tts-move-across-a-chunk)
              (lambda (&rest _arguments)
                (goto-char (point-max))
                t))
             ((symbol-function 'tts-voice-reset-code) (lambda () "reset"))
             ((symbol-function 'tts--protocol-queue-code) #'ignore)
             ((symbol-function 'tts--protocol-queue-text) #'ignore)
             ((symbol-function 'tts--protocol-dispatch) #'ignore))
          (tts--speak-transaction "foreground"))
      (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
        (kill-buffer scratch)))
    (should (equal stops '(nil)))))

(ert-deftest emacsvox-tts-speech-snapshots-local-capitalization-presentation ()
  "Speech preparation carries the source buffer's caps selector into scratch."
  (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
    (kill-buffer scratch))
  (let ((tts-stop-immediately nil)
        (emacsvox-pronounce-table nil)
        (emacsvox-pronounce-personality nil)
        (voice-lock-mode nil)
        observed)
    (unwind-protect
        (with-temp-buffer
          (setq-local emacsvox-capitalization-presentation 'spoken-tone)
          (cl-letf
              (((symbol-function 'emacsvox-aural-prepared-text-p)
                (lambda (_text) t))
               ((symbol-function 'tts--protocol-sync)
                (lambda ()
                  (setq observed emacsvox-capitalization-presentation)))
               ((symbol-function 'tts-move-across-a-chunk)
                (lambda (&rest _arguments)
                  (goto-char (point-max))
                  t))
               ((symbol-function 'tts-voice-reset-code)
                (lambda () "reset"))
               ((symbol-function 'tts--protocol-queue-code) #'ignore)
               ((symbol-function 'tts--protocol-queue-text) #'ignore)
               ((symbol-function 'tts--protocol-dispatch) #'ignore))
            (tts--speak-transaction "Word")))
      (when-let* ((scratch (get-buffer " *tts-scratch-buffer* ")))
        (kill-buffer scratch)))
    (should (eq observed 'spoken-tone))))

(ert-deftest emacsvox-tts-protocol-dispatches-tracked-speech ()
  "Tracked speech uses the supported playback command and returns its token."
  (let* ((process (make-pipe-process :name "tracked-protocol" :noquery t))
         (tts-speaker-process process)
         (tts--tracked-dispatch-sequence 40)
         (tts-program "windows-outloud")
         identifier writes)
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (owner command) (push (list owner command) writes))))
          (setq identifier (tts--protocol-dispatch-tracked #'ignore))
          (should (= identifier 41))
          (should (equal writes (list (list process "emacsvox_tracked_dispatch 41\n")))))
      (when identifier (tts-cancel-tracked-dispatch identifier))
      (delete-process process))))

(ert-deftest emacsvox-tts-tracked-direct-write-failure-does-not-register ()
  "A synchronous write failure leaves no tracked callback ownership behind."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-tracked-write-failure-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-program "/tmp/emacsvox/servers/omnivox")
         (tts--tracked-dispatch-sequence 40)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         callback)
    (unwind-protect
        (progn
          (process-put process tts--tracked-playback-completion-property t)
          (cl-letf
              (((symbol-function 'tts--ensure-tracked-process-filter) #'ignore)
               ((symbol-function 'process-send-string)
                (lambda (&rest _arguments)
                  (error "simulated tracked write failure"))))
            (should-error
             (tts--protocol-dispatch-tracked
              (lambda (&rest arguments) (setq callback arguments)))
             :type 'error))
          (should-not callback)
          (should (= (hash-table-count tts--tracked-dispatches) 0)))
      (delete-process process))))

(ert-deftest emacsvox-tts-protocol-dispatches-marker-aware-speech ()
  "Marker-aware speech uses its negotiated command and owns both callbacks."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-marker-dispatch-test" :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-program "/tmp/emacsvox/servers/omnivox")
         (tts--tracked-dispatch-sequence 40)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (tts--dispatch-lifecycles (make-hash-table :test #'eql))
         (emacsvox-aural--current-submission-id 88)
         identifier
         writes)
    (unwind-protect
        (progn
          (process-put process tts--tracked-playback-completion-property t)
          (process-put process tts--marker-playback-events-property t)
          (cl-letf
              (((symbol-function 'tts--ensure-tracked-process-filter)
                #'ignore)
               ((symbol-function 'process-send-string)
                (lambda (_process command &optional _kind)
                  (push command writes))))
            (setq
             identifier
             (tts--protocol-dispatch-marked #'ignore #'ignore)))
          (should (= identifier 41))
          (should (equal writes '("emacsvox_marker_dispatch 41\n")))
          (should (gethash identifier tts--tracked-dispatches))
          (should (gethash identifier tts--marker-dispatches))
          (should
           (=
            (tts--dispatch-lifecycle-submission-id
             (gethash identifier tts--dispatch-lifecycles))
            88)))
      (tts-cancel-tracked-dispatch identifier)
      (delete-process process))))

(ert-deftest emacsvox-tts-records-dispatch-onset-and-terminal-diagnostics ()
  "One sent dispatch records first observed source and one terminal outcome."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-lifecycle-diagnostic-test"
           :buffer nil :noquery t))
         (tts-program "omnivox")
         (tts--prepared-owners (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--dispatch-lifecycles (make-hash-table :test #'eql))
         events)
    (unwind-protect
        (cl-letf
            (((symbol-function 'emacsvox-aural-diagnostic-log-event)
              (lambda (event &rest fields)
                (push (cons event fields) events))))
          (tts--register-dispatch-lifecycle 73 process 19)
          (should-not
           (tts--dispatch-playback-marker-event
            process
            '(:dispatch_id 73 :sequence 1 :type "utterance_started"
              :utterance_id 4 :engine_id "flite"
              :actual_voice (:engine_id "flite" :voice_id "slt")
              :logical_voice_id "voice-animate")))
          (tts--dispatch-playback-marker-event
           process
           '(:dispatch_id 73 :sequence 2 :type "utterance_started"
             :utterance_id 5 :engine_id "flite"))
          (should
           (tts--complete-tracked-dispatch
            process "__EMACSVOX_TRACKED__ 73 completed"))
          (setq events (nreverse events))
          (should
           (equal
            (mapcar #'car events)
            '(dispatch-sent
              mixer-source-observed
              playback-terminal-observed)))
          (should
           (= (plist-get (cdr (nth 1 events)) :submission-id) 19))
          (should
           (equal (plist-get (cdr (nth 1 events)) :engine-id) "flite"))
          (should
           (numberp
            (plist-get (cdr (nth 1 events)) :dispatch-elapsed-ms)))
          (should
           (eq (plist-get (cdr (nth 2 events)) :status) 'completed))
          (should
           (numberp (plist-get (cdr (nth 2 events)) :onset-elapsed-ms)))
          (should-not (gethash 73 tts--dispatch-lifecycles)))
      (delete-process process))))

(ert-deftest emacsvox-tts-records-local-dispatch-cancellation ()
  "Forgetting a sent dispatch records one local cancellation outcome."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-lifecycle-cancellation-test"
           :buffer nil :noquery t))
         (tts--prepared-owners (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--dispatch-lifecycles (make-hash-table :test #'eql))
         events)
    (unwind-protect
        (cl-letf
            (((symbol-function 'emacsvox-aural-diagnostic-log-event)
              (lambda (event &rest fields)
                (push (cons event fields) events))))
          (tts--register-dispatch-lifecycle 74 process 20)
          (tts-cancel-tracked-dispatch 74)
          (tts-cancel-tracked-dispatch 74)
          (setq events (nreverse events))
          (should
           (equal
            (mapcar #'car events)
            '(dispatch-sent playback-terminal-observed)))
          (should
           (eq (plist-get (cdr (nth 1 events)) :status) 'cancelled))
          (should-not (gethash 74 tts--dispatch-lifecycles)))
      (delete-process process))))

(ert-deftest emacsvox-tts-omnivox-delivers-bounded-marker-events-in-order ()
  "The nested process filters decode markers and retire them before terminal status."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-marker-filter-test" :buffer nil :noquery t))
         (identifier 73)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         marker-events
         terminal-events
         forwarded)
    (unwind-protect
        (progn
          (set-process-filter
           process
           (lambda (_process output) (push output forwarded)))
          (omnivox--install-control-filter process)
          (tts--ensure-tracked-process-filter process)
          (puthash
           identifier
           (cons
            process
            (lambda (value status)
              (push (list value status) terminal-events)))
           tts--tracked-dispatches)
          (puthash
           identifier
           (tts--marker-dispatch-create
            :process process
            :callback
            (lambda (value event)
              (push (list value (plist-get event :type)) marker-events)))
           tts--marker-dispatches)
          (let* ((record
                  (emacsvox-test--omnivox-marker-event
                   (list
                    :protocol_version 1 :dispatch_id identifier :sequence 1
                    :type "utterance_started" :utterance_id 1 :text "hello"
                    :engine_id "winrt" :actual_voice nil
                    :logical_voice_id nil :sample_rate 44100 :frame_count 5)))
                 (split (/ (length record) 2)))
            (tts--speaker-process-filter process (substring record 0 split))
            (should-not marker-events)
            (tts--speaker-process-filter process (substring record split)))
          (should
           (equal marker-events '((73 "utterance_started"))))
          (tts--speaker-process-filter
           process "__EMACSVOX_TRACKED__ 73 completed\n")
          (should (equal terminal-events '((73 completed))))
          (should-not (gethash identifier tts--tracked-dispatches))
          (should-not (gethash identifier tts--marker-dispatches))
          (should-not forwarded))
      (delete-process process))))

(ert-deftest emacsvox-tts-omnivox-enriches-timeline-semantic-events ()
  "Version 2 semantic markers recover the richer client-side action value."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-timeline-marker-test" :buffer nil :noquery t))
         (identifier 74)
         (tts--marker-dispatches (make-hash-table :test #'eql))
         (semantic-value '(:id opening :kind cue :source scheme))
         (omnivox-timeline-last-event nil)
         observed hook-event)
    (unwind-protect
        (progn
          (puthash
           identifier
           (tts--marker-dispatch-create
            :process process
            :callback
            (lambda (_value event) (setq observed event))
            :semantic-actions
            (list (cons "semantic.1" semantic-value)))
           tts--marker-dispatches)
          (let ((omnivox-timeline-event-hook
                 (list (lambda (event) (setq hook-event event)))))
            (should
             (omnivox--handle-marker-line
              process
              (string-trim-right
               (emacsvox-test--omnivox-marker-event
                (list
                 :protocol_version 2 :dispatch_id identifier :sequence 1
                 :type "semantic_event_reached" :action_id "semantic.1"
                 :utterance_id 1 :engine_id "eloquence"))))))
          (should (equal (plist-get observed :semantic_value) semantic-value))
          (should (equal (plist-get hook-event :action_id) "semantic.1"))
          (should
           (equal
            (plist-get
             (plist-get omnivox-timeline-last-event :event) :type)
            "semantic_event_reached")))
      (delete-process process))))

(ert-deftest emacsvox-tts-omnivox-records-actual-route-and-degradation ()
  "Ordinary playback records realized engine, voice, and omitted dimensions."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-realized-route-test" :buffer nil :noquery t))
         (omnivox-last-realized-routes (make-hash-table :test #'equal))
         (omnivox--utterance-logical-voices
          (make-hash-table :test #'equal))
         changes)
    (unwind-protect
        (let ((omnivox-realized-route-changed-hook
               (list (lambda (route) (push route changes)))))
          (omnivox--handle-marker-line
           process
           (string-trim-right
            (emacsvox-test--omnivox-marker-event
             '(:protocol_version 2 :dispatch_id 75 :sequence 1
               :type "utterance_started" :utterance_id 3 :text "hello"
               :engine_id "eloquence"
               :actual_voice (:engine_id "eloquence" :voice_id "v1")
               :logical_voice_id "voice-bolden"
               :sample_rate 44100 :frame_count 20))))
          (omnivox--handle-marker-line
           process
           (string-trim-right
            (emacsvox-test--omnivox-marker-event
             '(:protocol_version 2 :dispatch_id 75 :sequence 2
               :type "timeline_style_degraded" :utterance_id 3
               :degraded_acss ["richness"]
               :degraded_effects ["reverb"]))))
          (let ((route (omnivox-last-realized-voice 'voice-bolden)))
            (should (equal (plist-get route :engine-id) "eloquence"))
            (should (equal (plist-get route :voice-id) "v1"))
            (should (equal (plist-get route :degraded-acss) '("richness")))
            (should (equal (plist-get route :degraded-effects) '("reverb"))))
          (should (= (length changes) 2)))
      (delete-process process))))

(ert-deftest emacsvox-tts-omnivox-overlapping-applies-own-their-generation ()
  "Overlapping snapshots converge on both lanes, including unchanged retry."
  (dolist (reverse-acks '(nil t))
    (let* ((speaker (make-pipe-process :name "config-overlap-main" :noquery t))
           (notification (make-pipe-process :name "config-overlap-notify" :noquery t))
           (tts-speaker-process speaker) (tts-notify-process notification)
           (omnivox--logical-registry-generation 0)
           (omnivox--logical-registry-signature nil)
           (omnivox-engine-priority-ids '("espeak"))
           (omnivox-fallback-engine-ids nil) (omnivox-disabled-engine-ids nil)
           (omnivox-voice-configuration-last-result nil)
           (omnivox-voice-configuration-applied-hook nil)
           (policy '(:preferred_engine_ids ["espeak"]
                     :fallback_engine_ids [] :disabled_engine_ids []))
           (receiver (make-hash-table :test #'eq))
           (revision 0.1)
           requests terminal)
      (cl-labels
          ((respond (write response)
             (omnivox--dispatch-control-response
              (car write)
              (append (list :protocol_version 1
                            :request_id (plist-get (cdr write) :request_id))
                      response)))
           (register (write)
             ;; Model the receiving generation/content contract: equal
             ;; generations are idempotent only for identical definitions.
             (let* ((process (car write)) (request (cdr write))
                    (generation (plist-get request :registry_generation))
                    (definitions (plist-get request :definitions))
                    (current (gethash process receiver))
                    (code (cond ((and current (< generation (car current)))
                                 "stale_generation")
                                ((and current (= generation (car current))
                                      (not (equal definitions (cdr current))))
                                 "generation_conflict"))))
               (if code
                   (respond write (list :type "error" :code code :message code))
                 (puthash process (cons generation definitions) receiver)
                 (respond write (list :type "logical_voices_registered"
                                      :registration
                                      (list :registry_generation generation
                                            :bindings [])))))))
        (unwind-protect
            (progn
              (dolist (process (list speaker notification))
                (process-put process omnivox--control-capabilities-property
                             '(:features ("runtime_routing_policy"
                                           "logical_voice_registration"))))
              (cl-letf
                  (((symbol-function 'process-send-string)
                    (lambda (process command)
                      (push (cons process (emacsvox-test--omnivox-decode-command command))
                            requests)))
                   ((symbol-function 'omnivox--process-logical-registry-content)
                    (lambda (_process)
                      (list :definitions
                            (vector (list :id "voice-test" :language :null
                                          :preferences []
                                          :acss (list :average_pitch revision)))
                            :fallback_policy
                            '(:allow_same_language_on_requested_engine t
                              :global_default :null :fallback_engines [])))))
                (omnivox-apply-voice-configuration
                 (lambda (result) (push (cons 'old result) terminal)))
                (setq revision 0.9)
                (omnivox-apply-voice-configuration
                 (lambda (result) (push (cons 'new result) terminal)))
                (let ((policies (if reverse-acks requests (reverse requests))))
                  (should (= (length policies) 4))
                  (setq requests nil)
                  (dolist (write policies)
                    (respond write (list :type "routing_policy_applied"
                                         :routing_policy
                                         (list :routing_policy_generation 1
                                               :policy policy)))))
                (let ((registrations (nreverse requests)))
                  (setq requests nil)
                  (should (= (length registrations) 4))
                  (dolist (write registrations)
                    (let* ((request (cdr write))
                           (definition (car (plist-get request :definitions)))
                           (pitch (plist-get (plist-get definition :acss) :average_pitch)))
                      (should (= (plist-get request :registry_generation)
                                 (if (= pitch 0.1) 1 2))))
                    (register write)))
                (should (= (plist-get (cdr (assq 'old terminal)) :registry-generation) 1))
                (should (= (plist-get (cdr (assq 'new terminal)) :registry-generation) 2))
                (should (eq (plist-get (cdr (assq 'new terminal)) :status) 'applied))
                (dolist (process (list speaker notification))
                  (should (= (car (gethash process receiver)) 2))
                  (should (= (plist-get (plist-get (cadr (gethash process receiver)) :acss)
                                        :average_pitch) 0.9)))
                (omnivox-apply-voice-configuration
                 (lambda (result) (push (cons 'retry result) terminal)))
                (should (= (length requests) 2))
                (dolist (write requests)
                  (should (= (plist-get (cdr write) :registry_generation) 2))
                  (register write))
                (should (eq (plist-get (cdr (assq 'retry terminal)) :status) 'applied))
                (should (= (length terminal) 3))))
          (delete-process speaker)
          (delete-process notification))))))

(defmacro emacsvox-test--with-configuration-requests (&rest body)
  "Run BODY with real request tables and controlled transport and timers."
  (declare (indent 0) (debug t))
  `(let* ((speaker (make-pipe-process :name "config-timeout-main" :noquery t))
          (notification (make-pipe-process :name "config-timeout-notify" :noquery t))
          (tts-speaker-process speaker) (tts-notify-process notification)
          (omnivox--logical-registry-generation 0)
          (omnivox--logical-registry-signature nil)
          (omnivox-engine-priority-ids '("espeak"))
          (omnivox-fallback-engine-ids nil) (omnivox-disabled-engine-ids nil)
          (omnivox-voice-configuration-last-result nil)
          (omnivox-voice-configuration-applied-hook nil)
          (omnivox-initial-routing-ready-hook nil)
          (omnivox-logical-voice-registration nil)
          (registry-content '(:definitions [] :fallback_policy nil))
          (cancel-timer-function (symbol-function 'cancel-timer))
          requests timers cancelled-timers terminal)
     (unwind-protect
         (progn
           (dolist (process (list speaker notification))
             (process-put process omnivox--control-capabilities-property
                          '(:features ("runtime_routing_policy"
                                        "logical_voice_registration"))))
           (cl-letf
               (((symbol-function 'process-send-string)
                 (lambda (process command)
                   (push (cons process (emacsvox-test--omnivox-decode-command command))
                         requests)))
                ((symbol-function 'run-at-time)
                 (lambda (_seconds _repeat function &rest arguments)
                   (let ((timer (timer-create)))
                     (timer-set-function timer function arguments)
                     (push timer timers)
                     timer)))
                ((symbol-function 'cancel-timer)
                 (lambda (timer)
                   (push timer cancelled-timers)
                   (funcall cancel-timer-function timer)))
                ((symbol-function 'omnivox--process-logical-registry-content)
                 (lambda (_) registry-content)))
             ,@body))
       (dolist (timer timers) (cancel-timer timer))
       (delete-process speaker)
       (delete-process notification))))

(defun emacsvox-test--configuration-ack (write)
  "Return a successful server acknowledgement for captured WRITE."
  (let ((request (cdr write)))
    (append
     (list :protocol_version 1 :request_id (plist-get request :request_id))
     (if (equal (plist-get request :type) "set_routing_policy")
         (list :type "routing_policy_applied"
               :routing_policy
               (list :routing_policy_generation
                     (plist-get request :routing_policy_generation)
                     :policy '(:preferred_engine_ids ["espeak"]
                               :fallback_engine_ids [] :disabled_engine_ids [])))
       (if (equal (plist-get request :type) "register_logical_voices_v2")
           (list :type "logical_voices_registered_v2"
                 :registry_generation (plist-get request :registry_generation)
                 :inventory_generation 1 :definition_count 0 :unresolved_logical_voice_ids [])
         (list :type "logical_voices_registered"
               :registration
               (list :registry_generation (plist-get request :registry_generation)
                     :bindings [])))))))

(ert-deftest emacsvox-tts-omnivox-timeout-retires-only-owned-requests ()
  "Timeout releases its callbacks and cannot send a later registration."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (let ((unrelated (omnivox--send-control-request
                      speaker '(:type "get_inventory") #'ignore)))
      (omnivox-apply-voice-configuration (lambda (result) (push result terminal)))
      (let* ((write (car requests))
             (response (emacsvox-test--configuration-ack write))
             (callback (omnivox--control-request-callback
                        (gethash (plist-get response :request_id)
                                 (omnivox--pending-requests speaker)))))
        (should (= 2 (hash-table-count (omnivox--pending-requests speaker))))
        (funcall (timer--function (car timers)))
        (funcall (timer--function (car timers)))
        (should (= 1 (hash-table-count (omnivox--pending-requests speaker))))
        (should (gethash unrelated (omnivox--pending-requests speaker)))
        (should (memq (car timers) cancelled-timers))
        (omnivox--dispatch-control-response speaker response)
        ;; A callback already captured by a dispatcher must also be harmless.
        (funcall callback speaker response)
        (should (= 2 (length requests)))
        (should-not (omnivox--process-routing-registration speaker))
        (should (= 1 (length terminal)))
        (should (eq 'timeout
                    (plist-get (car (plist-get (car terminal) :processes)) :phase)))))))

(ert-deftest emacsvox-tts-omnivox-timeout-ignores-late-registration ()
  "Legacy speech needs no generation observer after a timed-out apply."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (process-put speaker omnivox--control-capabilities-property
                 '(:features ("logical_voice_registration")))
    (omnivox-apply-voice-configuration (lambda (result) (push result terminal)))
    (let ((response (emacsvox-test--configuration-ack (car requests))))
      (funcall (timer--function (car timers)))
      (should (= 0 (hash-table-count (omnivox--pending-requests speaker))))
      (omnivox--dispatch-control-response speaker response)
      (should-not (process-get speaker omnivox--control-registration-property))
      (should (= 1 (length terminal)))
      (should (eq 'failed (plist-get (car terminal) :status))))))

(ert-deftest emacsvox-tts-omnivox-timeout-observes-late-registration ()
  "Late connection evidence cannot turn a timed-out apply into success."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (setq registry-content '(:type "register_logical_voices_v2" :definitions []
                             :fallback_policy nil :choice-process-generation nil))
    (process-put speaker omnivox--control-capabilities-property
                 '(:features ("logical_voice_registration")))
    (omnivox-apply-voice-configuration (lambda (result) (push result terminal)))
    (let ((response (emacsvox-test--configuration-ack (car requests))))
      (funcall (timer--function (car timers)))
      (should (= 1 (hash-table-count (omnivox--pending-requests speaker))))
      (omnivox--dispatch-control-response speaker response)
      (should (= 0 (hash-table-count (omnivox--pending-requests speaker))))
      (should (equal response (process-get speaker omnivox--control-registration-property)))
      (should (= 1 (length terminal)))
      (should (eq 'failed (plist-get (car terminal) :status))))))

(ert-deftest emacsvox-tts-omnivox-timeout-observer-is-bounded ()
  "A permanently lost reply releases its bounded observer without reapplying."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (setq registry-content '(:type "register_logical_voices_v2" :definitions []
                             :fallback_policy nil :choice-process-generation nil))
    (process-put speaker omnivox--control-capabilities-property
                 '(:features ("logical_voice_registration")))
    (omnivox-apply-voice-configuration (lambda (result) (push result terminal)))
    (let ((response (emacsvox-test--configuration-ack (car requests))))
      (funcall (timer--function (car timers)))
      (should (= 1 (hash-table-count (omnivox--pending-requests speaker))))
      (apply (timer--function (car timers)) (timer--args (car timers)))
      (should (= 0 (hash-table-count (omnivox--pending-requests speaker))))
      (omnivox--dispatch-control-response speaker response)
      (should-not (process-get speaker omnivox--control-registration-property))
      (should (= 1 (length requests)))
      (should (= 1 (length terminal))))))

(ert-deftest emacsvox-tts-omnivox-timeout-during-registration-write ()
  "Expiry before send returns still retains a bounded connection observer."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (setq registry-content '(:type "register_logical_voices_v2" :definitions []
                             :fallback_policy nil :choice-process-generation nil))
    (process-put speaker omnivox--control-capabilities-property
                 '(:features ("logical_voice_registration")))
    (let ((send (symbol-function 'process-send-string)))
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (process command)
                   (funcall send process command)
                   (funcall (timer--function (car timers))))))
        (omnivox-apply-voice-configuration (lambda (result) (push result terminal)))))
    (let* ((response (emacsvox-test--configuration-ack (car requests)))
           (entry (gethash (plist-get response :request_id) (omnivox--pending-requests speaker))))
      (should (timerp (omnivox--control-request-timer entry)))
      (omnivox--dispatch-control-response speaker response)
      (should (equal response (process-get speaker omnivox--control-registration-property)))
      (should (= 1 (length terminal)))
      (should (eq 'failed (plist-get (car terminal) :status))))))

(ert-deftest emacsvox-tts-omnivox-timeout-leaves-overlapping-apply-live ()
  "Expiring one apply cannot consume either lane's newer apply callbacks."
  (emacsvox-test--with-configuration-requests
    (omnivox-apply-voice-configuration
     (lambda (result) (push (cons 'old result) terminal)))
    (let ((expired-timer (car timers)) (old-writes requests))
      (setq requests nil)
      (omnivox-apply-voice-configuration
       (lambda (result) (push (cons 'new result) terminal)))
      (let ((new-writes requests))
        (setq requests nil)
        (funcall (timer--function expired-timer))
        (dolist (process (list speaker notification))
          (should (= 1 (hash-table-count (omnivox--pending-requests process)))))
        (dolist (write old-writes)
          (omnivox--dispatch-control-response
           (car write) (emacsvox-test--configuration-ack write)))
        (should-not requests)
        (dolist (write new-writes)
          (omnivox--dispatch-control-response
           (car write) (emacsvox-test--configuration-ack write)))
        (should (= 2 (length requests)))
        (dolist (write requests)
          (omnivox--dispatch-control-response
           (car write) (emacsvox-test--configuration-ack write)))
        (should (= 2 (length terminal)))
        (should (eq 'failed (plist-get (cdr (assq 'old terminal)) :status)))
        (should (eq 'applied (plist-get (cdr (assq 'new terminal)) :status)))
        (dolist (process (list speaker notification))
          (should (= 0 (hash-table-count (omnivox--pending-requests process)))))))))

(ert-deftest emacsvox-tts-omnivox-apply-rejects-replaced-owner ()
  "An old process reply cannot advance an apply after its owner is replaced."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (omnivox-apply-voice-configuration (lambda (result) (push result terminal)))
    (setq tts-speaker-process notification)
    (omnivox--dispatch-control-response
     speaker (emacsvox-test--configuration-ack (car requests)))
    (should (= 1 (length requests)))
    (should (= 1 (length terminal)))
    (should (eq 'failed (plist-get (car terminal) :status)))
    (should (= 0 (hash-table-count (omnivox--pending-requests speaker))))
    (should-not (process-get notification omnivox--control-registration-property))))

(ert-deftest emacsvox-tts-omnivox-apply-closes-on-second-phase-send-error ()
  "A failed registration send closes the operation and releases its timer."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (omnivox-apply-voice-configuration (lambda (result) (push result terminal)))
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (&rest _) (error "registration pipe failed"))))
      (omnivox--dispatch-control-response
       speaker (emacsvox-test--configuration-ack (car requests))))
    (should (= 1 (length terminal)))
    (should (eq 'failed (plist-get (car terminal) :status)))
    (should (= 0 (hash-table-count (omnivox--pending-requests speaker))))
    (should (memq (car timers) cancelled-timers))))

(ert-deftest emacsvox-tts-omnivox-apply-process-exit-retains-lane ()
  "A dead lane completes once with its original role while the other succeeds."
  (dolist (phase '(routing registration))
    (emacsvox-test--with-configuration-requests
      (set-process-sentinel speaker #'tts--speech-process-sentinel)
      (omnivox-apply-voice-configuration (lambda (result) (push result terminal)))
      (when (eq phase 'registration)
        (dolist (write (copy-sequence requests))
          (omnivox--dispatch-control-response
           (car write) (emacsvox-test--configuration-ack write))))
      (let ((stale (emacsvox-test--configuration-ack (assq speaker requests))))
        (delete-process speaker)
        (should-not tts-speaker-process)
        (should-not terminal)
        (should (zerop (hash-table-count (omnivox--pending-requests speaker))))
        (omnivox--dispatch-control-response speaker stale)
        (dotimes (_ (if (eq phase 'routing) 2 1))
          (let ((reply (emacsvox-test--configuration-ack (assq notification requests))))
            (omnivox--dispatch-control-response notification reply)
            (omnivox--dispatch-control-response notification reply)))
        (should (= 1 (length terminal)))
        (should (eq 'partial (plist-get (car terminal) :status)))
        (let ((results (plist-get (car terminal) :processes)))
          (should (eq 'failed (plist-get (seq-find (lambda (r) (eq 'speaker (plist-get r :role))) results) :status)))
          (should (eq 'applied (plist-get (seq-find (lambda (r) (eq 'notification (plist-get r :role))) results) :status))))
        (should (zerop (hash-table-count (omnivox--pending-requests notification))))
        (should (memq (car timers) cancelled-timers))))))

(ert-deftest emacsvox-tts-omnivox-apply-observer-error-still-completes ()
  "A failing completion observer cannot withhold the caller's terminal result."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (process-put speaker omnivox--control-capabilities-property
                 '(:features ("logical_voice_registration")))
    (let ((omnivox-voice-configuration-applied-hook
           (list (lambda (_) (error "Broken completion observer")))))
      (omnivox-apply-voice-configuration (lambda (result) (push result terminal)))
      (omnivox--dispatch-control-response
       speaker (emacsvox-test--configuration-ack (car requests)))
      (should (= 1 (length terminal)))
      (should (eq 'applied (plist-get (car terminal) :status)))
      (should (zerop (hash-table-count (omnivox--pending-requests speaker))))
      (should (memq (car timers) cancelled-timers)))))

(ert-deftest emacsvox-tts-omnivox-apply-handles-replies-during-send ()
  "Responses received while writing cannot leave completed requests retained."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (process command)
                 (omnivox--dispatch-control-response
                  process
                  (emacsvox-test--configuration-ack
                   (cons process (emacsvox-test--omnivox-decode-command command)))))))
      (omnivox-apply-voice-configuration (lambda (result) (push result terminal))))
    (should (= 1 (length terminal)))
    (should (eq 'applied (plist-get (car terminal) :status)))
    (should (= 0 (hash-table-count (omnivox--pending-requests speaker))))
    (should (memq (car timers) cancelled-timers))))

(defun emacsvox-test--apply-with-owned-caller-data (references callback)
  "Keep caller data in a separate activation for collection through REFERENCES."
  ;; Emacs 30's interpreter can retain locals until their function returns.
  (let ((payload (list 'caller-owned-data)))
    (puthash 'payload payload references)
    (omnivox-apply-voice-configuration
     (lambda (result) (funcall callback result) (length payload)))))

(ert-deftest emacsvox-tts-omnivox-operation-releases-caller-after-timeout ()
  "A bounded late observer does not retain the completed caller's data."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil
          registry-content '(:type "register_logical_voices_v2" :definitions []
                             :fallback_policy nil :choice-process-generation nil))
    (process-put speaker omnivox--control-capabilities-property
                 '(:features ("logical_voice_registration")))
    (let ((references (make-hash-table :weakness 'value)))
      (emacsvox-test--apply-with-owned-caller-data
       references (lambda (result) (push result terminal)))
      (funcall (timer--function (car timers)))
      (let* ((response (emacsvox-test--configuration-ack (car requests)))
             (entry (gethash (plist-get response :request_id)
                             (omnivox--pending-requests speaker))))
        (should (omnivox--control-request-p entry))
        ;; Drop the fixture's references to the cancelled operation timer.
        ;; Only the real request and its late-observer deadline remain.
        (setq timers (list (omnivox--control-request-timer entry))
              cancelled-timers nil)
        (garbage-collect)
        (should-not (gethash 'payload references))
        (omnivox--dispatch-control-response speaker response)
        (should (equal response
                       (process-get speaker omnivox--control-registration-property)))
        (should (= 1 (length terminal)))
        (should (eq 'failed (plist-get (car terminal) :status)))
        (should (zerop (hash-table-count (omnivox--pending-requests speaker))))))))

(ert-deftest emacsvox-tts-omnivox-operation-completion-can-start-another-apply ()
  "Nested completion during a send cannot retire another apply's requests."
  (emacsvox-test--with-configuration-requests
    (setq tts-notify-process nil)
    (process-put speaker omnivox--control-capabilities-property
                 '(:features ("logical_voice_registration")))
    (let ((send (symbol-function 'process-send-string)))
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (process command)
                   (funcall send process command)
                   (omnivox--dispatch-control-response
                    process (emacsvox-test--configuration-ack (car requests))))))
        (should
         (= 1 (omnivox-apply-voice-configuration
               (lambda (result)
                 (push (cons 'first result) terminal)
                 (omnivox-apply-voice-configuration
                  (lambda (next) (push (cons 'second next) terminal)))))))))
    (should (equal (mapcar #'car (reverse terminal)) '(first second)))
    (should (cl-every (lambda (entry) (eq 'applied (plist-get (cdr entry) :status)))
                      terminal))
    (should (= 2 (length requests)))
    (should (= 2 (length cancelled-timers)))
    (should (zerop (hash-table-count (omnivox--pending-requests speaker))))))

(ert-deftest emacsvox-tts-omnivox-reports-partial-configuration-apply ()
  "Complete configuration apply returns one terminal result per speech stream."
  (let* ((speaker
          (make-pipe-process
           :name "emacsvox-config-speaker-test" :buffer nil :noquery t))
         (notification
          (make-pipe-process
           :name "emacsvox-config-notification-test" :buffer nil :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process notification)
         (omnivox-logical-voice-preferences nil)
         (omnivox-logical-voice-languages nil)
         (omnivox-fallback-engine-ids nil)
         (omnivox-global-default-selector nil)
         (omnivox-allow-same-language-fallback t)
         (omnivox--logical-acss-table (make-hash-table :test #'equal))
         (omnivox--logical-registry-generation 0)
         (omnivox--logical-registry-signature nil)
         (omnivox-voice-configuration-last-result nil)
         writes terminal)
    (unwind-protect
        (progn
          (dolist (process (list speaker notification))
            (process-put
             process omnivox--control-capabilities-property
             '(:features ("logical_voice_registration"))))
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (process command)
                  (push (list process command) writes))))
            (should
             (= (omnivox-apply-voice-configuration
                 (lambda (result) (setq terminal result)))
                2)))
          (should (= (length writes) 2))
          (dolist (write writes)
            (let* ((process (car write))
                   (request
                    (emacsvox-test--omnivox-decode-command (cadr write)))
                   (identifier (plist-get request :request_id)))
              (should
               (equal (plist-get request :type) "register_logical_voices"))
              (omnivox--dispatch-control-response
               process
               (if (eq process speaker)
                   (list
                    :protocol_version 1 :request_id identifier
                    :type "logical_voices_registered"
                    :registration
                    '(:registry_generation 0 :bindings []))
                 (list
                  :protocol_version 1 :request_id identifier :type "error"
                  :code "engine_unavailable" :message "notification failed")))))
          (should (eq (plist-get terminal :status) 'partial))
          (should (= (length (plist-get terminal :processes)) 2))
          (should
           (= (cl-count 'applied (plist-get terminal :processes)
                        :key (lambda (result) (plist-get result :status)))
              1))
          (should (equal terminal omnivox-voice-configuration-last-result)))
      (delete-process speaker)
      (delete-process notification))))

(ert-deftest emacsvox-tts-omnivox-reports-unsupported-live-stream ()
  "A live older stream cannot be omitted from complete apply diagnostics."
  (let* ((speaker
          (make-pipe-process
           :name "emacsvox-config-supported-test" :buffer nil :noquery t))
         (notification
          (make-pipe-process
           :name "emacsvox-config-unsupported-test" :buffer nil :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process notification)
         (omnivox-logical-voice-preferences nil)
         (omnivox-logical-voice-languages nil)
         (omnivox-fallback-engine-ids nil)
         (omnivox-global-default-selector nil)
         (omnivox--logical-acss-table (make-hash-table :test #'equal))
         (omnivox--logical-registry-generation 0)
         (omnivox--logical-registry-signature nil)
         writes terminal)
    (unwind-protect
        (progn
          (process-put
           speaker omnivox--control-capabilities-property
           '(:features ("logical_voice_registration")))
          (process-put
           notification omnivox--control-capabilities-property
           '(:features ()))
          (cl-letf
              (((symbol-function 'process-send-string)
                (lambda (process command)
                  (push (list process command) writes))))
            (should
             (= (omnivox-apply-voice-configuration
                 (lambda (result) (setq terminal result)))
                2)))
          (should (= (length writes) 1))
          (let* ((request
                  (emacsvox-test--omnivox-decode-command
                   (cadar writes)))
                 (identifier (plist-get request :request_id)))
            (omnivox--dispatch-control-response
             speaker
             (list
              :protocol_version 1 :request_id identifier
              :type "logical_voices_registered"
              :registration '(:registry_generation 0 :bindings []))))
          (should (eq (plist-get terminal :status) 'partial))
          (let ((failure
                 (cl-find
                  'failed (plist-get terminal :processes)
                  :key (lambda (result) (plist-get result :status)))))
            (should (eq (plist-get failure :role) 'notification))
            (should (eq (plist-get failure :phase) 'negotiation))
            (should
             (eq (plist-get failure :code)
                 'logical-registration-unsupported))))
      (delete-process speaker)
      (delete-process notification))))

(ert-deftest emacsvox-tts-marker-speech-rejects-unsupported-server ()
  "Marker-aware speech fails before submitting text to an older server."
  (let ((tts-program "espeak") (tts-speaker-process nil) called)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (_text) (setq called t))))
      (should-error
       (tts-speak-marked "hello" #'ignore #'ignore)
       :type 'user-error)
      (should-not called))))

(ert-deftest emacsvox-tts-tracked-speech-rejects-unsupported-server ()
  "Tracked speech fails clearly when its server cannot report completion."
  (let ((tts-program "espeak") (tts-speaker-process nil) called)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (_text) (setq called t))))
      (should-error
       (tts-speak-tracked "hello" #'ignore)
       :type 'user-error)
      (should-not called))))

(ert-deftest emacsvox-tts-recognizes-tracked-server-by-basename ()
  "An absolute Windows Outloud path retains its completion capability."
  (should
   (tts-tracked-playback-completion-p
    "/tmp/emacsvox/servers/windows-outloud"))
  (should-not (tts-tracked-playback-completion-p "windows-dtk")))

(ert-deftest emacsvox-tts-recognizes-negotiated-omnivox-tracking ()
  "Omnivox tracking is enabled per process only after negotiation."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-omnivox-tracking-test" :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-program "/tmp/emacsvox/servers/omnivox"))
    (unwind-protect
        (progn
          (should-not (tts-tracked-playback-completion-p))
          (process-put
           process tts--tracked-playback-completion-property t)
          (should (tts-tracked-playback-completion-p))
          (should
           (tts-tracked-playback-completion-p
            "/tmp/emacsvox/servers/omnivox"))
          (should-not
           (tts-tracked-playback-completion-p "windows-dtk")))
      (delete-process process))))

(ert-deftest emacsvox-tts-tracked-filter-handles-fragments-and-forwards-output ()
  "Tracked process output tolerates fragments and preserves other output."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-tracked-filter-test" :buffer nil :noquery t))
         (identifier 73)
         statuses
         forwarded)
    (unwind-protect
        (progn
          (process-put
           process tts--tracked-filter-property
           (lambda (_process output)
             (push output forwarded)))
          (process-put process tts--tracked-fragment-property "")
          (puthash
           identifier
           (cons
            process
            (lambda (value status)
              (push (list value status) statuses)))
           tts--tracked-dispatches)
          (tts--speaker-process-filter
           process
           "server notice\n__EMACSVOX_TRACKED_")
          (should-not statuses)
          (tts--speaker-process-filter
           process "_ 73 completed\r\n")
          (should (equal statuses '((73 completed))))
          (should-not (gethash identifier tts--tracked-dispatches))
          (should (equal (nreverse forwarded) '("server notice\n"))))
      (remhash identifier tts--tracked-dispatches)
      (delete-process process))))

(ert-deftest emacsvox-tts-tracked-filter-reports-cancellation ()
  "Tracked cancellation retires its callback without claiming completion."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-tracked-cancel-test" :buffer nil :noquery t))
         status)
    (unwind-protect
        (progn
          (puthash
           74
           (cons
            process
            (lambda (identifier outcome)
              (setq status (list identifier outcome))))
           tts--tracked-dispatches)
          (tts--speaker-process-filter
           process "__EMACSVOX_TRACKED__ 74 cancelled\n")
          (should (equal status '(74 cancelled)))
          (should-not (gethash 74 tts--tracked-dispatches)))
      (remhash 74 tts--tracked-dispatches)
      (delete-process process))))

(ert-deftest emacsvox-tts-stop-reports-tracked-cancellation-once ()
  "Explicit and repeated stops give each issued dispatch one terminal result."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-tracked-stop-test" :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-notify-process nil)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         callbacks
         marker-events
         writes)
    (unwind-protect
        (progn
          (puthash
           17
           (cons
            process
            (lambda (identifier status)
              (push
               (list
                identifier status
                (gethash identifier tts--tracked-dispatches)
                (gethash identifier tts--marker-dispatches))
               callbacks)))
           tts--tracked-dispatches)
          (puthash
           17
           (tts--marker-dispatch-create
            :process process
            :callback
            (lambda (&rest event) (push event marker-events)))
           tts--marker-dispatches)
          (cl-letf
              (((symbol-function 'emacsvox-aural-cancel-pending-deliveries)
                #'ignore)
               ((symbol-function 'emacsvox-aural--delivery-submit)
                (lambda (owner command kind &rest _metadata)
                  (push (list owner command kind) writes))))
            (tts-stop)
            (tts-stop))
          (should (equal callbacks '((17 cancelled nil nil))))
          (should-not (gethash 17 tts--tracked-dispatches))
          (should-not (gethash 17 tts--marker-dispatches))
          (should-not
           (tts--dispatch-playback-marker-event
            process '(:dispatch_id 17 :sequence 1 :type "late")))
          (should-not marker-events)
          (should (= (length writes) 2)))
      (delete-process process))))

(ert-deftest emacsvox-tts-explicit-stop-all-targets-each-lane-once ()
  "An explicit stop-all interrupts both distinct speech owners exactly once."
  (let ((tts-speaker-process 'main)
        (tts-notify-process 'notification)
        cancellations
        interruptions)
    (cl-letf
        (((symbol-function 'process-live-p)
          (lambda (process) (memq process '(main notification))))
         ((symbol-function 'emacsvox-aural-cancel-pending-deliveries)
          (lambda (owner) (push owner cancellations)))
         ((symbol-function 'tts--interrupt-process)
          (lambda (owner &optional notifications)
            (push (list owner notifications) interruptions))))
      (tts-stop 'all))
    (should (equal (nreverse cancellations) '(main notification)))
    (should
     (equal
      (nreverse interruptions)
      '((main nil) (notification nil))))))

(ert-deftest emacsvox-tts-tracked-callback-errors-do-not-strand-peers ()
  "One failing terminal callback cannot prevent other callbacks from retiring."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-tracked-callback-error-test"
           :buffer nil :noquery t))
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (tts--marker-dispatches (make-hash-table :test #'eql))
         callbacks
         messages)
    (unwind-protect
        (progn
          (puthash
           18 (cons process (lambda (&rest _arguments) (error "callback boom")))
           tts--tracked-dispatches)
          (puthash
           19
           (cons
            process
            (lambda (identifier status)
              (push (list identifier status) callbacks)))
           tts--tracked-dispatches)
          (cl-letf
              (((symbol-function 'message)
                (lambda (format-string &rest arguments)
                  (push (apply #'format format-string arguments) messages))))
            (tts--cancel-process-tracked-dispatches process 'cancelled)
            (tts--cancel-process-tracked-dispatches process 'cancelled))
          (should (equal callbacks '((19 cancelled))))
          (should (= (hash-table-count tts--tracked-dispatches) 0))
          (should
           (seq-some
            (lambda (entry)
              (string-match-p "Tracked speech callback failed: callback boom"
                              entry))
            messages)))
      (delete-process process))))

(ert-deftest emacsvox-tts-retiring-process-cleans-owned-runtime-state ()
  "Retiring a server cancels delivery, callbacks, clients, and the process."
  (let ((process
         (make-pipe-process
          :name "emacsvox-retire-process-test" :buffer nil :noquery t))
        (tts--tracked-dispatches (make-hash-table :test #'eql))
        events)
    (unwind-protect
        (progn
          (puthash
           17
           (cons
            process
            (lambda (identifier status)
              (push (list 'callback identifier status) events)))
           tts--tracked-dispatches)
          (let ((tts-stopped-hook
                 (list (lambda (stopped) (push (list 'hook stopped) events)))))
            (cl-letf
                (((symbol-function 'emacsvox-aural-cancel-pending-deliveries)
                  (lambda (owner) (push (list 'cancel owner) events)))
                 ((symbol-function 'emacsvox-aural-delivery-send)
                  (lambda (owner command kind)
                    (push (list 'send owner command kind) events)))
                 ((symbol-function 'delete-process)
                  (lambda (owner) (push (list 'delete owner) events))))
              (tts--retire-process process)))
          (should-not (gethash 17 tts--tracked-dispatches))
          (should
           (equal
            (nreverse events)
            `((cancel ,process)
              (send ,process "s\n" stop)
              (callback 17 cancelled)
              (hook ,process)
              (delete ,process)))))
      (when (process-live-p process)
        (delete-process process)))))

(ert-deftest emacsvox-tts-retirement-failures-do-not-strand-state-or-observers ()
  "A failed send or hook cannot strand callbacks, peers, or the old server."
  (dolist (failure '(send hook both))
    (let* ((process
            (make-pipe-process
             :name "emacsvox-retirement-failure-test" :buffer nil :noquery t))
           (tts--tracked-dispatches (make-hash-table :test #'eql))
           (tts--marker-dispatches (make-hash-table :test #'eql))
           (tts--dispatch-lifecycles (make-hash-table :test #'eql))
           (emacsvox-aural-last-delivery-failure nil)
           cancellations callbacks stopped diagnostics
           (tts-stopped-hook
            (list
             (lambda (_owner)
               (when (memq failure '(hook both)) (error "observer broke")))
             (lambda (owner) (push owner stopped)))))
      (unwind-protect
          (progn
            (set-process-sentinel process #'tts--speech-process-sentinel)
            (puthash
             17 (cons process (lambda (id status) (push (list id status) callbacks)))
             tts--tracked-dispatches)
            (puthash
             17 (tts--marker-dispatch-create :process process :callback #'ignore)
             tts--marker-dispatches)
            (cl-letf
                (((symbol-function 'emacsvox-aural-cancel-pending-deliveries)
                  (lambda (owner) (push owner cancellations)))
                 ((symbol-function 'emacsvox-aural-delivery-send)
                  (lambda (&rest _)
                    (when (memq failure '(send both)) (error "pipe broke"))))
                 ((symbol-function 'message)
                  (lambda (format-string &rest arguments)
                    (push (apply #'format format-string arguments) diagnostics))))
              (tts--retire-process process)
              (tts--retire-process process))
            (should-not (process-live-p process))
            (should (equal cancellations (list process)))
            (should (equal callbacks '((17 cancelled))))
            (should (equal stopped (list process)))
            (should (= 0 (hash-table-count tts--tracked-dispatches)))
            (should (= 0 (hash-table-count tts--marker-dispatches)))
            (should-not emacsvox-aural-last-delivery-failure)
            (dolist (detail (pcase failure
                             ('send '("stop command.*pipe broke"))
                             ('hook '("stopped hook.*observer broke"))
                             (_ '("stop command.*pipe broke"
                                  "stopped hook.*observer broke"))))
              (should
               (seq-some
                (lambda (entry)
                  (and (string-match-p (process-name process) entry)
                       (string-match-p detail entry)))
                diagnostics))))
        (when (process-live-p process) (delete-process process))))))

(ert-deftest emacsvox-tts-retirement-is-reentrant-and-idempotent ()
  "Callbacks and observers may retire the same owner without recursion."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-retirement-reentrant-test" :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-notify-process nil)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         callbacks stopped writes
         (tts-stopped-hook
          (list (lambda (owner)
                  (push owner stopped)
                  (tts-stop)
                  (tts--retire-process owner)))))
    (unwind-protect
        (progn
          (puthash
           17 (cons process
                    (lambda (id status)
                      (push (list id status) callbacks)
                      (tts--retire-process process)))
           tts--tracked-dispatches)
          (cl-letf (((symbol-function 'emacsvox-aural-delivery-send)
                     (lambda (owner &rest _) (push owner writes))))
            (tts--retire-process process)
            (tts--retire-process process))
          (should-not (process-live-p process))
          (should (equal writes (list process)))
          (should (equal callbacks '((17 cancelled))))
          (should (equal stopped (list process))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest emacsvox-tts-retirement-cleans-an-already-dead-owner ()
  "Retirement cleans stale ownership without sending to a dead process."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-retirement-dead-test" :buffer nil :noquery t))
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         callbacks stopped
         (tts-stopped-hook (list (lambda (owner) (push owner stopped)))))
    (delete-process process)
    (puthash
     17 (cons process (lambda (id status) (push (list id status) callbacks)))
     tts--tracked-dispatches)
    (cl-letf (((symbol-function 'emacsvox-aural-delivery-send)
               (lambda (&rest _) (ert-fail "Sent to a dead process"))))
      (tts--retire-process process)
      (tts--retire-process process))
    (should (equal callbacks '((17 cancelled))))
    (should (equal stopped (list process)))))

(ert-deftest emacsvox-tts-retirement-defers-quit-until-cleanup ()
  "A user quit still propagates after callbacks, observers, and deletion."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-retirement-quit-test" :buffer nil :noquery t))
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         callbacks stopped
         (tts-stopped-hook (list (lambda (owner) (push owner stopped)))))
    (unwind-protect
        (progn
          (puthash
           17 (cons process (lambda (id status) (push (list id status) callbacks)))
           tts--tracked-dispatches)
          (cl-letf (((symbol-function 'emacsvox-aural-delivery-send)
                     (lambda (&rest _) (signal 'quit nil))))
            (should (eq 'quit
                        (condition-case nil
                            (progn (tts--retire-process process) 'returned)
                          (quit 'quit)))))
          (should-not (process-live-p process))
          (should (equal callbacks '((17 cancelled))))
          (should (equal stopped (list process))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest emacsvox-tts-initialize-recovers-from-retirement-errors ()
  "A failing old-server send and observer cannot block replacement setup."
  (let* ((old (make-pipe-process :name "emacsvox-retirement-old" :noquery t))
         (new (make-pipe-process :name "emacsvox-retirement-new" :noquery t))
         (tts-speaker-process old)
         (tts-notify-process nil)
         (tts-program "test-server")
         (tts-stopped-hook (list (lambda (_) (error "observer broke"))))
         configured)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tts-make-process) (lambda (_) new))
                    ((symbol-function 'emacsvox-aural-delivery-send)
                     (lambda (&rest _) (error "pipe broke")))
                    ((symbol-function 'tts-multistream-p) (lambda (_) nil))
                    ((symbol-function 'voice-setup)
                     (lambda () (setq configured tts-speaker-process))))
            (tts-initialize))
          (should (eq tts-speaker-process new))
          (should (eq configured new))
          (should (process-live-p new))
          (should-not (process-live-p old)))
      (when (process-live-p old) (delete-process old))
      (when (process-live-p new) (delete-process new)))))

(ert-deftest emacsvox-tts-initialize-quit-retires-unpublished-replacement ()
  "Quitting retirement cannot leave the newly started server unowned."
  (let* ((old (make-pipe-process :name "emacsvox-retirement-quit-old" :noquery t))
         (new (make-pipe-process :name "emacsvox-retirement-quit-new" :noquery t))
         (tts-speaker-process old)
         (tts-notify-process nil)
         (tts-program "test-server")
         (tts-stopped-hook (list (lambda (_) (signal 'quit nil)))))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tts-make-process) (lambda (_) new))
                    ((symbol-function 'emacsvox-aural-delivery-send) #'ignore))
            (should (eq 'quit
                        (condition-case nil
                            (progn (tts-initialize) 'returned)
                          (quit 'quit)))))
          (should-not (process-live-p old))
          (should-not (process-live-p new))
          (should-not (eq tts-speaker-process new)))
      (when (process-live-p old) (delete-process old))
      (when (process-live-p new) (delete-process new)))))

(ert-deftest emacsvox-tts-notifier-replacement-survives-retirement-errors ()
  "An observer failure leaves the replacement notifier live and current."
  (let* ((old (make-pipe-process :name "emacsvox-retirement-old-notify" :noquery t))
         (new (make-pipe-process :name "emacsvox-retirement-new-notify" :noquery t))
         (tts-notify-process old)
         (tts-program "test-server")
         (tts-notification-device "test-device")
         observed
         (tts-stopped-hook
          (list (lambda (_)
                  (setq observed tts-notify-process)
                  (error "observer broke")))))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tts-make-process) (lambda (_) new))
                    ((symbol-function 'emacsvox-aural-delivery-send) #'ignore))
            (should (eq (tts-notify-initialize) new)))
          (should (eq observed new))
          (should (eq tts-notify-process new))
          (should (process-live-p new))
          (should-not (process-live-p old)))
      (when (process-live-p old) (delete-process old))
      (when (process-live-p new) (delete-process new)))))

(ert-deftest emacsvox-tts-interrupt-deduplicates-notification-owner ()
  "Interrupting notifications stops each distinct process exactly once."
  (let ((speaker
         (make-pipe-process
          :name "emacsvox-interrupt-speaker-test" :buffer nil :noquery t))
        (notifier
         (make-pipe-process
          :name "emacsvox-interrupt-notifier-test" :buffer nil :noquery t))
        (tts--tracked-dispatches (make-hash-table :test #'eql)))
    (unwind-protect
        (dolist (case `((,notifier ,notifier 1) (,speaker ,notifier 2)))
          (let ((owner (nth 0 case))
                (tts-notify-process (nth 1 case))
                (expected (nth 2 case))
                writes
                stopped)
            (let ((tts-stopped-hook
                   (list (lambda (process) (push process stopped)))))
              (cl-letf
                  (((symbol-function 'emacsvox-aural--delivery-submit)
                    (lambda (process command kind _description &rest _private)
                      (push (list process command kind) writes)))
                   ((symbol-function
                     'emacsvox-aural-cancel-pending-deliveries)
                    #'ignore))
                (tts--interrupt-process owner t)))
            (should (= (length writes) expected))
            (should (= (length stopped) expected))
            (should (= (cl-count owner stopped :test #'eq) 1))
            (should
             (=
              (cl-count owner writes :key #'car :test #'eq)
              1))))
      (delete-process speaker)
      (delete-process notifier))))

(ert-deftest emacsvox-tts-unexpected-process-exit-retires-owned-state ()
  "An unexpected server exit fails callbacks and clears its runtime state."
  (let* ((process
          (make-process
           :name "emacsvox-unexpected-exit-test"
           :command '("sh" "-c" "exit 7")
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-notify-process nil)
         (tts--tracked-dispatches (make-hash-table :test #'eql))
         (emacsvox-aural-last-delivery-failure nil)
         callbacks
         cancellations
         stopped)
    (process-put process tts--speech-process-generation-property 19)
    (process-put process tts--speech-process-role-property 'speaker)
    (puthash
     31
     (cons
      process
      (lambda (identifier status)
        (push (list identifier status) callbacks)))
     tts--tracked-dispatches)
    (let ((tts-stopped-hook
           (list (lambda (owner) (push owner stopped)))))
      (cl-letf
          (((symbol-function 'emacsvox-aural-cancel-pending-deliveries)
            (lambda (owner) (push owner cancellations)))
           ((symbol-function 'message) #'ignore))
        (set-process-sentinel process #'tts--speech-process-sentinel)
        (while (process-live-p process)
          (accept-process-output process 0.1))
        (accept-process-output process 0.01)))
    (should-not tts-speaker-process)
    (should (equal callbacks '((31 failed))))
    (should-not (gethash 31 tts--tracked-dispatches))
    (should (equal cancellations (list process)))
    (should (equal stopped (list process)))
    (should
     (eq
      (plist-get emacsvox-aural-last-delivery-failure :reason)
      'speech-process-exited))
    (should
     (=
      (plist-get emacsvox-aural-last-delivery-failure :process-generation)
      19))
    (should
     (=
      (plist-get emacsvox-aural-last-delivery-failure :exit-status)
      7))))

(ert-deftest emacsvox-tts-old-process-exit-cannot-clear-replacement ()
  "A terminal event from an old process leaves the replacement current."
  (let ((old
         (make-pipe-process
          :name "emacsvox-old-speaker-test" :buffer nil :noquery t))
        (replacement
         (make-pipe-process
          :name "emacsvox-new-speaker-test" :buffer nil :noquery t))
        (tts--tracked-dispatches (make-hash-table :test #'eql))
        (emacsvox-aural-last-delivery-failure nil))
    (unwind-protect
        (let ((tts-speaker-process replacement)
              (tts-notify-process nil))
          (delete-process old)
          (cl-letf
              (((symbol-function 'message) #'ignore)
               ((symbol-function
                 'emacsvox-aural-cancel-pending-deliveries)
                #'ignore))
            (tts--speech-process-sentinel old "exited\n"))
          (should (eq tts-speaker-process replacement)))
      (when (process-live-p old) (delete-process old))
      (when (process-live-p replacement) (delete-process replacement)))))

(ert-deftest emacsvox-tts-intentional-retirement-suppresses-exit-failure ()
  "The sentinel does not report an intentionally retired server as failed."
  (let ((process
         (make-pipe-process
          :name "emacsvox-intentional-retire-test" :buffer nil :noquery t))
        (tts--tracked-dispatches (make-hash-table :test #'eql))
        (emacsvox-aural-last-delivery-failure nil)
        failures)
    (let ((emacsvox-aural-delivery-failed-hook
           (list (lambda (failure) (push failure failures)))))
      (process-put process tts--speech-process-retiring-property t)
      (delete-process process)
      (tts--speech-process-sentinel process "killed\n"))
    (should-not failures)
    (should-not emacsvox-aural-last-delivery-failure)))

(ert-deftest emacsvox-tts-initialize-retires-old-process-after-new-starts ()
  "Successful initialization retires the old server before publishing new."
  (let ((tts-speaker-process 'old)
        (tts-program "test-server")
        events)
    (cl-letf
        (((symbol-function 'process-command) (lambda (_) nil))
         ((symbol-function 'tts-make-process)
          (lambda (_name)
            (push 'started events)
            'new))
         ((symbol-function 'tts--retire-process)
          (lambda (process)
            (push (list 'retired process) events)))
         ((symbol-function 'processp)
          (lambda (process) (memq process '(old new))))
         ((symbol-function 'tts-multistream-p) (lambda (_) nil))
         ((symbol-function 'require) (lambda (&rest _) t))
         ((symbol-function 'voice-setup)
          (lambda () (push (list 'configured tts-speaker-process) events))))
      (tts-initialize))
    (should (eq tts-speaker-process 'new))
    (should
     (equal
      (nreverse events)
      '(started (retired old) (configured new))))))

(ert-deftest emacsvox-tts-initialize-retires-stale-notification-process ()
  "Switching to a single-stream server retires the previous notifier."
  (let ((tts-speaker-process 'old-speaker)
        (tts-notify-process 'old-notifier)
        (tts-program "single-stream-server")
        events)
    (cl-letf
        (((symbol-function 'process-command) (lambda (_) nil))
         ((symbol-function 'tts-make-process)
          (lambda (_name)
            (push 'started events)
            'new-speaker))
         ((symbol-function 'tts--retire-process)
          (lambda (process)
            (push
             (list 'retired process
                   :speaker tts-speaker-process
                   :notifier tts-notify-process)
             events)))
         ((symbol-function 'processp)
          (lambda (process)
            (memq process '(old-speaker old-notifier new-speaker))))
         ((symbol-function 'tts-multistream-p) (lambda (_) nil))
         ((symbol-function 'require) (lambda (&rest _) t))
         ((symbol-function 'voice-setup)
          (lambda () (push (list 'configured tts-speaker-process) events))))
      (tts-initialize))
    (should (eq tts-speaker-process 'new-speaker))
    (should-not tts-notify-process)
    (should
     (equal
      (nreverse events)
      '(started
        (retired old-speaker
                 :speaker old-speaker :notifier old-notifier)
        (retired old-notifier
                 :speaker new-speaker :notifier nil)
        (configured new-speaker))))))

(ert-deftest emacsvox-tts-initialize-keeps-main-when-notifier-start-fails ()
  "A failed optional notifier does not prevent main speech initialization."
  (let ((tts-speaker-process nil)
        (tts-notify-process nil)
        (tts-program "omnivox")
        events)
    (cl-letf
        (((symbol-function 'omnivox-library--prepare-engines) #'ignore)
         ((symbol-function 'tts-make-process)
          (lambda (_name) 'new-speaker))
         ((symbol-function 'tts-multistream-p) (lambda (_) t))
         ((symbol-function 'tts-notify-initialize)
          (lambda () (error "simulated notifier failure")))
         ((symbol-function 'message)
          (lambda (format-string &rest arguments)
            (push (apply #'format format-string arguments) events)))
         ((symbol-function 'require) (lambda (&rest _) t))
         ((symbol-function 'voice-setup)
          (lambda () (push (list 'configured tts-speaker-process) events))))
      (tts-initialize))
    (should (eq tts-speaker-process 'new-speaker))
    (should (equal (cadr events) '(configured new-speaker)))
    (should
     (string-match-p
      "Notification speech server unavailable"
      (car events)))))

(ert-deftest emacsvox-tts-notify-initialize-publishes-before-retirement ()
  "Notifier replacement uses common retirement after publishing its successor."
  (let ((tts-notify-process 'old)
        (tts-program "test-server")
        (tts-notification-device "test-device")
        events)
    (cl-letf
        (((symbol-function 'process-command) (lambda (_) nil))
         ((symbol-function 'tts-make-process)
          (lambda (_name)
            (push 'started events)
            'new))
         ((symbol-function 'process-live-p)
          (lambda (process)
            (push (list 'validated process) events)
            (eq process 'new)))
         ((symbol-function 'processp)
          (lambda (process) (memq process '(old new))))
         ((symbol-function 'tts--retire-process)
          (lambda (process)
            (push
             (list 'retired process :current tts-notify-process)
             events))))
      (should (eq (tts-notify-initialize) 'new)))
    (should (eq tts-notify-process 'new))
    (should
     (equal
      (nreverse events)
      '(started (validated new) (retired old :current new))))))

(ert-deftest emacsvox-tts-notify-reset-restores-omnivox-settings ()
  "Resetting notifications negotiates routing and restores only that lane."
  (let* ((speaker (make-pipe-process :name "notify-reset-main" :noquery t))
         (notifier (make-pipe-process :name "notify-reset-new" :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process nil)
         (tts-program "omnivox")
         (tts-notification-device nil)
         (omnivox-default-voice-id "espeak:en+croak")
         writes requests)
    (unwind-protect
        (cl-letf
            (((symbol-function 'tts-make-process) (lambda (_) notifier))
             ((symbol-function 'omnivox--send-control-request)
              (lambda (process request &rest _)
                (push (list process request) requests)))
             ((symbol-function 'process-send-string)
              (lambda (process command) (push (list process command) writes))))
          (should (eq (tts-notify-initialize) notifier))
          (should (equal requests (list (list notifier '(:type "capabilities")))))
          (should (emacsvox-aural-delivery-pending-p notifier))
          (should (member (list notifier "tts_set_voice espeak:en+croak\n") writes))
          (should (cl-some (lambda (write)
                             (string-prefix-p "tts_sync_state " (cadr write))) writes))
          (should (cl-every (lambda (write) (eq (car write) notifier)) writes)))
      (when-let* ((timer (process-get notifier omnivox--control-negotiation-timer-property)))
        (cancel-timer timer))
      (delete-process speaker)
      (delete-process notifier))))

(ert-deftest emacsvox-tts-notify-reset-preserves-old-on-configuration-error ()
  "A failed reset retires its replacement and preserves the working notifier."
  (let* ((old (make-pipe-process :name "notify-config-old" :noquery t))
         (new (make-pipe-process :name "notify-config-new" :noquery t))
         (tts-notify-process old)
         (tts-program "omnivox")
         (tts-notification-device nil)
         retired)
    (unwind-protect
        (cl-letf (((symbol-function 'tts-make-process) (lambda (_) new))
                  ((symbol-function 'omnivox--negotiate-process) #'ignore)
                  ((symbol-function 'tts--protocol-sync)
                   (lambda () (error "Notification connection lost")))
                  ((symbol-function 'tts--retire-process)
                   (lambda (process)
                     (push process retired)
                     (delete-process process))))
          (should-error (tts-notify-initialize))
          (should (eq tts-notify-process old))
          (should (process-live-p old))
          (should (equal retired (list new))))
      (delete-process old)
      (delete-process new))))

(ert-deftest emacsvox-tts-notify-initialize-preserves-old-on-start-failure ()
  "A notifier startup failure leaves the working old process current."
  (let ((tts-notify-process 'old)
        (tts-program "test-server")
        (tts-notification-device "test-device")
        retired)
    (cl-letf
        (((symbol-function 'tts-make-process)
          (lambda (_name) (error "simulated notifier startup failure")))
         ((symbol-function 'tts--retire-process)
          (lambda (process) (push process retired))))
      (should-error (tts-notify-initialize)))
    (should (eq tts-notify-process 'old))
    (should-not retired)))

(ert-deftest emacsvox-tts-notify-initialize-clears-disabled-stream ()
  "Disabling the separate notifier clears and retires its old owner."
  (let ((tts-notify-process 'old)
        (tts-program "test-server")
        (tts-notification-device "")
        observed)
    (cl-letf
        (((symbol-function 'process-command) (lambda (_) nil))
         ((symbol-function 'processp) (lambda (process) (eq process 'old)))
         ((symbol-function 'tts--retire-process)
          (lambda (process)
            (setq observed (list process tts-notify-process)))))
      (should-not (tts-notify-initialize)))
    (should-not tts-notify-process)
    (should (equal observed '(old nil)))))

(ert-deftest emacsvox-tts-output-volumes-adjust-only-the-selected-component ()
  "Customize preserves the other lane and components, including at zero."
  (let* ((speaker (make-pipe-process :name "volume-main" :noquery t))
         (notifier (make-pipe-process :name "volume-notify" :noquery t))
         (tts-speaker-process speaker) (tts-notify-process notifier)
         (tts-program "omnivox")
         (tts-main-tone-volume 100) (tts-main-earcon-volume 100)
         (tts-notification-speech-volume 100)
         (tts-notification-tone-volume 100) (tts-notification-earcon-volume 100)
         writes)
    (unwind-protect
        (progn
          (process-put speaker tts--speech-process-role-property 'speaker)
          (process-put notifier tts--speech-process-role-property 'notification)
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (process command) (push (list process command) writes))))
            (dolist (case '((tts-main-tone-volume 20 "tts_set_tone_volume 0.20\n")
                            (tts-main-earcon-volume 30 "tts_set_sound_volume 0.30\n")
                            (tts-notification-speech-volume 40 "tts_set_voice_volume 0.40\n")
                            (tts-notification-tone-volume 0 "tts_set_tone_volume 0.00\n")
                            (tts-notification-earcon-volume 100 "tts_set_sound_volume 1.00\n")))
              (setq writes nil)
              (funcall (get (car case) 'custom-set) (car case) (cadr case))
              (should (= (default-value (car case)) (cadr case)))
              (should (equal writes
                             (list (list (if (memq (car case)
                                                   '(tts-main-tone-volume tts-main-earcon-volume))
                                             speaker notifier)
                                         (nth 2 case))))))
            ;; Notification delivery temporarily binds the speaker to its lane.
            (let ((tts-speaker-process notifier))
              (setq writes nil)
              (tts--set-output-volume 'tts-notification-speech-volume 25)
              (should (equal writes (list (list notifier "tts_set_voice_volume 0.25\n")))))
            ;; Shared/fallback output must never acquire notification attenuation.
            (dolist (shared (list nil speaker))
              (let ((tts-notify-process shared))
                (setq writes nil)
                (tts--set-output-volume 'tts-notification-speech-volume 0)
                (should-not writes)))))
      (delete-process speaker)
      (delete-process notifier))))

(ert-deftest emacsvox-tts-output-volumes-reject-invalid-percentages ()
  "Invalid Customize input leaves the saved value and live output untouched."
  (let ((tts-main-tone-volume 35))
    (cl-letf (((symbol-function 'tts--send-output-volume)
               (lambda (&rest _) (ert-fail "Invalid volume reached the server"))))
      (dolist (value '(-1 101 0.5 "50" nil))
        (should-error (tts--set-output-volume 'tts-main-tone-volume value)
                      :type 'user-error)
        (should (= tts-main-tone-volume 35))))))

(ert-deftest emacsvox-tts-output-volumes-restore-on-local-and-remote-creation ()
  "Fresh and replacement workers receive only their own saved audio levels."
  (let ((tts-program "omnivox")
        (tts-main-tone-volume 20) (tts-main-earcon-volume 30)
        (tts-notification-speech-volume 40)
        (tts-notification-tone-volume 50) (tts-notification-earcon-volume 60)
        processes writes remote-called)
    (unwind-protect
        (dolist (remote '(nil t))
          (cl-letf (((symbol-function 'omnivox-remote-enabled-p) (lambda () remote))
                    ((symbol-function 'tts--resolve-program) (lambda (_) "/unused/omnivox"))
                    ((symbol-function 'make-process)
                     (lambda (&rest _) (make-pipe-process :name "volume-local" :noquery t)))
                    ((symbol-function 'omnivox-remote-make-process)
                     (lambda (_name)
                       (setq remote-called t)
                       (let ((process (make-pipe-process :name "volume-remote" :noquery t)))
                         ;; The real remote factory returns an authenticated
                         ;; connection with its input observer already attached.
                         (process-put process 'tts-queue--state
                                      (tts-queue--make-state :remote t :queue 0 :framing 0))
                         process)))
                    ((symbol-function 'process-send-string)
                     (lambda (process command) (push (list process command) writes))))
            (dotimes (_generation 2)
              (dolist (name '("Speaker" "Notify"))
                (setq writes nil remote-called nil)
                (let ((process (tts-make-process name)))
                  (push process processes)
                  (should (eq remote-called remote))
                  (should
                   (equal (nreverse writes)
                          (mapcar
                           (lambda (command) (list process command))
                           (if (equal name "Speaker")
                               '("tts_set_tone_volume 0.20\n" "tts_set_sound_volume 0.30\n")
                             '("tts_set_voice_volume 0.40\n" "tts_set_tone_volume 0.50\n"
                               "tts_set_sound_volume 0.60\n"))))))))))
      (dolist (process processes)
        (set-process-sentinel process nil)
        (delete-process process)))))

(ert-deftest emacsvox-tts-output-volume-startup-failure-retires-new-process ()
  "A failed initial level write does not leak an unpublished speech worker."
  (let ((tts-program "omnivox") process)
    (unwind-protect
        (cl-letf (((symbol-function 'omnivox-remote-enabled-p) (lambda () nil))
                  ((symbol-function 'tts--resolve-program) (lambda (_) "/unused/omnivox"))
                  ((symbol-function 'make-process)
                   (lambda (&rest _)
                     (setq process (make-pipe-process :name "volume-failed" :noquery t))))
                  ((symbol-function 'process-send-string)
                   (lambda (&rest _) (error "Volume write failed"))))
          (should-error (tts-make-process "Speaker"))
          (should-not (process-live-p process)))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest emacsvox-tts-output-volumes-leave-other-backends-alone ()
  "Unsupported speech servers never receive Omnivox output settings."
  (let ((tts-program "espeak") (tts-main-tone-volume 100))
    (cl-letf (((symbol-function 'tts--send-output-volume)
               (lambda (&rest _) (ert-fail "Sent Omnivox settings to another backend"))))
      (tts--set-output-volume 'tts-main-tone-volume 25)
      (tts--initialize-output-volumes nil)
      (should (= tts-main-tone-volume 25)))))

(ert-deftest emacsvox-tts-notification-output-menu-offers-channel-choices ()
  "Select channel routes from the notification Customize menu without typing."
  (require 'wid-edit)
  (dolist (case '(("Left" "left") ("Right" "right")
                  ("Both channels" "both")))
    (with-temp-buffer
      (let ((widget
             (widget-create
              (get 'tts-notification-device 'custom-type) :value nil)))
        (widget-setup)
        (cl-letf (((symbol-function 'widget-choose)
                   (lambda (_title choices &optional _event)
                     (let ((choice (assoc (car case) choices)))
                       (should choice)
                       (cdr choice)))))
          (widget-apply-action widget))
        (should (equal (widget-value widget) (cadr case)))
        (should-not (widget-apply widget :validate))))))

(ert-deftest emacsvox-tts-omnivox-notification-process-gets-channel-target ()
  "A distinct Omnivox notifier receives its own validated process route."
  (dolist (case '((nil "both") ("left" "left")
                  ("right" "right") ("both" "both")))
    (let ((process-environment (copy-sequence process-environment))
          (tts-notify-process nil)
          (tts-program "omnivox")
          (tts-notification-device (car case))
          observed)
      (setenv "OMNIVOX_AUDIO_TARGET" nil)
      (cl-letf
          (((symbol-function 'tts-make-process)
            (lambda (name)
              (setq observed (list name (getenv "OMNIVOX_AUDIO_TARGET")))
              'notification))
           ((symbol-function 'process-live-p)
            (lambda (process) (eq process 'notification))))
        (should (eq (tts-notify-initialize) 'notification)))
      (should (equal observed (list "Notify" (cadr case))))
      (should-not (getenv "OMNIVOX_AUDIO_TARGET")))))

(ert-deftest emacsvox-tts-omnivox-notification-routing-is-process-based ()
  "Omnivox supports a second process without inventing an in-process stream."
  (let ((tts-notification-device nil))
    (should (tts-multistream-p "C:/Omnivox/Omnivox.EXE")))
  (let ((tts-notification-device "default"))
    (should-not (tts-multistream-p "omnivox")))
  (let ((tts-program "omnivox")
        (tts-notification-device nil))
    (should
     (equal (tts--notification-omnivox-audio-target) "both"))
    (should (tts--notification-process-configured-p)))
  (let ((tts-program "omnivox")
        (tts-notification-device "named-device"))
    (should-not (tts--notification-omnivox-audio-target))
    (should-not (tts--notification-process-configured-p)))
  (let ((tts-program "C:/Omnivox/Omnivox.EXE")
        (tts-notification-device "left"))
    (should
     (equal (tts--notification-omnivox-audio-target) "left")))
  (let ((tts-program "swiftmac")
        (tts-notification-device "left"))
    (should-not (tts--notification-omnivox-audio-target))))

(ert-deftest emacsvox-tts-notification-without-second-process-shares-speaker ()
  "A disabled notifier keeps notifications on the main process and route."
  (let ((tts-speaker-process 'speaker)
        (tts-notify-process nil))
    (should (eq (tts-notify-process) 'speaker))))

(ert-deftest emacsvox-tts-protocol-dispatches-tone-and-silence ()
  "Tone and silence commands preserve optional forced dispatch."
  (should
   (equal
    (emacsvox-test--tts-capture-protocol
     (lambda ()
       (tts--protocol-tone 440 100)
       (tts--protocol-tone 880 50 t)
       (tts--protocol-silence 25)
       (tts--protocol-silence 30 t)))
    '((speaker "t 440 100\n")
      (speaker "t 880 50\nd\n")
      (speaker "sh 25\n")
      (speaker "sh 30\nd\n")))))

(ert-deftest emacsvox-tts-protocol-updates-engine-state ()
  "Rate, punctuation, character, capitalization, and reset stay stable."
  (should
   (equal
    (emacsvox-test--tts-capture-protocol
     (lambda ()
       (tts--protocol-set-rate 175)
       (tts--protocol-set-character-scale 1.5)
       (tts--protocol-set-split-caps t)
       (tts--protocol-set-split-caps nil)
       (tts--protocol-set-punctuations 'some)
       (tts--protocol-reset)))
    '((speaker "tts_set_speech_rate 175\n")
      (speaker "tts_set_character_scale 1.5\n")
      (speaker "tts_split_caps 1\n")
      (speaker "tts_split_caps 0\n")
      (speaker "tts_set_punctuations some\nd\n")
      (speaker "tts_reset \n")))))

(ert-deftest emacsvox-tts-punctuation-state-survives-a-stopped-server ()
  "A local punctuation choice is retained while the speech server is down."
  (with-temp-buffer
    (let ((tts-speaker-process nil))
      (setq-local tts-punctuation-mode 'all)
      (tts-set-punctuations 'some)
      (should (local-variable-p 'tts-punctuation-mode))
      (should (eq tts-punctuation-mode 'some))
      (should (eq tts-punctuation-mode-override 'some)))))

(ert-deftest emacsvox-tts-global-punctuation-survives-a-stopped-server ()
  "A global punctuation choice is retained while the speech server is down."
  (let ((saved-default (default-value 'tts-punctuation-mode)))
    (unwind-protect
        (with-temp-buffer
          (let ((tts-speaker-process nil))
            (setq-local tts-punctuation-mode 'all)
            (tts-set-punctuations 'none t)
            (should (eq tts-punctuation-mode 'none))
            (should (eq tts-punctuation-mode-override 'none))
            (should (eq (default-value 'tts-punctuation-mode) 'none))))
      (set-default 'tts-punctuation-mode saved-default))))

(ert-deftest emacsvox-tts-punctuation-policy-resolves-derived-modes ()
  "Automatic punctuation distinguishes prose, code, shells, and fallback."
  (dolist
      (case '((2048-mode some mode-policy 2048-mode)
              (agent-shell-mode all mode-policy agent-shell-mode)
              (eat-mode all mode-policy eat-mode)
              (eww-mode some mode-policy eww-mode)
              (Man-mode all mode-policy Man-mode)
              (org-mode some mode-policy org-mode)
              (markdown-mode some mode-policy markdown-mode)
              (muse-mode some mode-policy muse-mode)
              (TeX-mode some mode-policy TeX-mode)
              (LaTeX-mode some mode-policy LaTeX-mode)
              (speedbar-mode all mode-policy speedbar-mode)
              (sudoku-mode some mode-policy sudoku-mode)
              (texinfo-mode some mode-policy texinfo-mode)
              (conf-unix-mode all mode-policy conf-unix-mode)
              (html-helper-mode all mode-policy html-helper-mode)
              (sgml-mode all mode-policy sgml-mode)
              (xml-mode all mode-policy xml-mode)
              (nxml-mode all mode-policy nxml-mode)
              (xsl-mode all mode-policy xsl-mode)
              (bibtex-mode all mode-policy bibtex-mode)
              (text-mode some mode-policy text-mode)
              (prog-mode all mode-policy prog-mode)
              (comint-mode all mode-policy comint-mode)))
    (pcase-let ((`(,mode ,punctuation ,kind ,source) case))
      (with-temp-buffer
        (setq major-mode mode)
        (let ((state (tts-punctuation-mode-state)))
          (should (eq (plist-get state :mode) punctuation))
          (should (eq (plist-get state :source-kind) kind))
          (should (eq (plist-get state :source) source))))))
  (with-temp-buffer
    (let ((tts-punctuation-mode-policy-alist nil))
      (should
       (equal
        (tts-punctuation-mode-state)
        (list :mode (default-value 'tts-punctuation-mode)
              :source-kind 'global-default
              :source 'global))))))

(ert-deftest emacsvox-tts-punctuation-policy-does-not-create-an-override ()
  "Applying a mode policy should leave the buffer in automatic mode."
  (with-temp-buffer
    (setq major-mode 'text-mode)
    (let ((tts-speaker-process nil))
      (should
       (equal
        (tts-apply-punctuation-mode-policy)
        '(:mode some :source-kind mode-policy :source text-mode)))
      (should (eq tts-punctuation-mode 'some))
      (should-not tts-punctuation-mode-override))))

(ert-deftest emacsvox-tts-punctuation-reset-restores-mode-policy ()
  "Resetting should discard the override and report the automatic source."
  (with-temp-buffer
    (setq major-mode 'text-mode)
    (let ((tts-speaker-process nil))
      (tts-set-punctuations 'all)
      (should
       (equal
        (tts-punctuation-mode-state)
        '(:mode all :source-kind buffer-override :source buffer)))
      (should
       (equal
        (tts-reset-punctuation-mode)
        '(:mode some :source-kind mode-policy :source text-mode)))
      (should (eq tts-punctuation-mode 'some))
      (should-not tts-punctuation-mode-override)
      (should
       (equal
        (tts--punctuation-mode-description)
        "Punctuation some, text-mode policy")))))

(ert-deftest emacsvox-tts-punctuation-override-survives-major-mode-change ()
  "A buffer choice should take precedence after changing major mode."
  (with-temp-buffer
    (let ((tts-speaker-process nil))
      (tts-set-punctuations 'none)
      (prog-mode)
      (should (eq tts-punctuation-mode-override 'none))
      (should (eq tts-punctuation-mode 'none))
      (should
       (equal
        (tts-punctuation-mode-state)
        '(:mode none :source-kind buffer-override :source buffer))))))

(ert-deftest emacsvox-tts-temporary-punctuation-restores-after-error ()
  "A failed temporary speech operation restores punctuation state and protocol."
  (let ((tts-punctuation-mode 'all)
        (tts-speaker-process 'speaker)
        events)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'tts--protocol-set-punctuations)
               (lambda (mode) (push mode events))))
      (should-error
       (tts-with-punctuations 'some
         (should (eq tts-punctuation-mode 'some))
         (error "punctuation test failure")))
      (should (eq tts-punctuation-mode 'all))
      (should (equal (nreverse events) '(some all))))))

(ert-deftest emacsvox-tts-voice-capabilities-are-adapter-owned-and-copied ()
  "The generic interface returns an isolated adapter descriptor."
  (let* ((descriptor
          '(:adapter test
            :source static
            :family-selection enumerated
            :families ((test-voice :label "Test voice"))
            :dimensions (family)))
         (tts-voice-capabilities-function (lambda () descriptor))
         (first (tts-voice-capabilities))
         (second (tts-voice-capabilities)))
    (should (equal first descriptor))
    (setcar (plist-get first :dimensions) 'average-pitch)
    (should (equal (plist-get second :dimensions) '(family)))
    (should (equal (plist-get descriptor :dimensions) '(family)))))

(ert-deftest emacsvox-tts-outloud-describes-and-compiles-base-voices ()
  "Eloquence publishes all presets and compiles portable family names."
  (let* ((capabilities (outloud-voice-capabilities))
         command)
    (should (eq (plist-get capabilities :adapter) 'outloud))
    (should (eq (plist-get capabilities :family-selection) 'enumerated))
    (should (= (length (plist-get capabilities :families)) 8))
    (should
     (eq (tts-voice-family-id 'female capabilities) 'outloud-v2))
    (should (eq (tts-voice-family-id "V7" capabilities) 'outloud-v7))
    (cl-letf (((symbol-function 'outloud-define-voice)
               (lambda (_name value) (setq command value))))
      (outloud-define-voice-from-acss
       'test-outloud-family
       (make-acss :family 'female :average-pitch 5)))
    (should (string-match-p (regexp-quote "`v2") command))
    (should (string-match-p (regexp-quote "`vb65") command))))

(ert-deftest emacsvox-tts-dectalk-describes-and-compiles-base-voices ()
  "DECtalk publishes its built-ins and accepts non-Paul ACSS settings."
  (let* ((capabilities (dectalk-voice-capabilities))
         command)
    (should (eq (plist-get capabilities :adapter) 'dectalk))
    (should (eq (plist-get capabilities :family-selection) 'enumerated))
    (should (= (length (plist-get capabilities :families)) 9))
    (should (eq (tts-voice-family-id 'female capabilities) 'betty))
    (should (eq (tts-voice-family-id 'child capabilities) 'kit))
    (cl-letf (((symbol-function 'dectalk-define-voice)
               (lambda (_name value) (setq command value))))
      (dectalk-define-voice-from-acss
       'test-dectalk-family
       (make-acss :family 'betty :average-pitch 5)))
    (should (string-match-p (regexp-quote ":nb") command))
    (should (string-match-p (regexp-quote "ap 122") command))))

(ert-deftest emacsvox-tts-free-form-mac-families-compile-installed-names ()
  "The macOS adapters preserve free-form installed voice identifiers."
  (should
   (equal (mac-get-family-code "Samantha")
          " [{voice samantha}] "))
  (should
   (equal (swiftmac-get-family-code "en-US:Alex")
          " [{voice en-US:Alex}] ")))

(ert-deftest emacsvox-set-capitalization-presentation-supports-local-and-global ()
  "The capitalization selector changes one buffer or its global default."
  (let ((original (default-value 'emacsvox-capitalization-presentation)))
    (unwind-protect
        (with-temp-buffer
          (setq-local emacsvox-capitalization-presentation 'tone)
          (should
           (eq
            (emacsvox-set-capitalization-presentation 'spoken)
            'spoken))
          (should (local-variable-p 'emacsvox-capitalization-presentation))
          (should (eq emacsvox-capitalization-presentation 'spoken))
          (emacsvox-set-capitalization-presentation 'spoken-tone t)
          (should (eq emacsvox-capitalization-presentation 'spoken-tone))
          (should
           (eq
            (default-value 'emacsvox-capitalization-presentation)
            'spoken-tone))
          (should-error
           (emacsvox-set-capitalization-presentation 'unknown)
           :type 'user-error))
      (set-default 'emacsvox-capitalization-presentation original))))

(ert-deftest emacsvox-tts-capitalization-annotation-distinguishes-runs ()
  "Capital, camel-case, all-caps, numeric, and Unicode boundaries differ."
  (let* ((tts-caps t)
         (emacsvox-capitalization-presentation 'spoken)
         (text "Hello camelCase NASA A1 Élan ÉTÉ")
         (annotated (tts--annotate-capitalization text))
         found)
    (should (equal (substring-no-properties annotated) text))
    (dotimes (position (length annotated))
      (when-let* ((facts
                   (get-text-property
                    position emacsvox-aural-facts-property annotated)))
        (push
         (list
          (substring annotated position (1+ position))
          (plist-get facts :capitalization-kind)
          (plist-get facts :capitalization-presentation))
         found)))
    (should
     (equal
      (nreverse found)
      '(("H" capital spoken)
        ("C" capital spoken)
        ("N" all-caps spoken)
        ("A" all-caps spoken)
        ("É" capital spoken)
        ("É" all-caps spoken))))))

(ert-deftest emacsvox-tts-capitalization-annotation-composes-and-disables ()
  "Capitalization facts preserve provider facts and honor both off states."
  (let ((text (copy-sequence "Word")))
    (add-text-properties
     0 1
     (list emacsvox-aural-facts-property '(:role heading :level 2))
     text)
    (let* ((tts-caps t)
           (emacsvox-capitalization-presentation 'tone)
           (annotated (tts--annotate-capitalization text))
           (facts
            (get-text-property
             0 emacsvox-aural-facts-property annotated))
           (capital-facts
            (car
             (get-text-property
              0 emacsvox-aural-positioned-facts-property annotated))))
      (should (eq (plist-get facts :role) 'heading))
      (should (= (plist-get facts :level) 2))
      (should-not (plist-member facts :events))
      (should
       (equal
        (plist-get capital-facts :events)
        '(capitalization-located)))
      (should (eq (plist-get capital-facts :capitalization-kind) 'capital))
      (should
       (eq (plist-get capital-facts :capitalization-presentation) 'tone)))
    (dolist
        (settings
         '((nil tone) (t none)))
      (let* ((tts-caps (nth 0 settings))
             (emacsvox-capitalization-presentation (nth 1 settings))
             (annotated (tts--annotate-capitalization "Word")))
        (should-not
         (get-text-property
          0 emacsvox-aural-facts-property annotated))
        (should-not
         (get-text-property
          0 emacsvox-aural-positioned-facts-property annotated))))))

(ert-deftest emacsvox-tts-protocol-synchronizes-buffer-state ()
  "The synchronization command snapshots the current speech state."
  (let ((tts-punctuation-mode 'none)
        (tts-split-caps t)
        (tts-caps t)
        (tts-speech-rate 210))
    (should
     (equal
      (emacsvox-test--tts-capture-protocol #'tts--protocol-sync)
      '((speaker "tts_sync_state none 1 0 210\n"))))))

(ert-deftest emacsvox-tts-protocol-synchronizes-negotiated-capitalization ()
  "Negotiated Omnivox letters and state honor the current caps selector."
  (let* ((process
          (make-pipe-process
           :name "emacsvox-capitalization-protocol-test"
           :buffer nil :noquery t))
         (tts-speaker-process process)
         (tts-punctuation-mode 'none)
         (tts-split-caps t)
         (tts-caps t)
         (tts-speech-rate 210)
         (emacsvox-capitalization-presentation 'spoken-tone)
         writes)
    (unwind-protect
        (progn
          (process-put
           process tts--capitalization-presentation-property t)
          (cl-letf
              (((symbol-function 'emacsvox-aural--delivery-submit)
                (lambda (target command _kind _description &rest _private)
                  (push (list target command) writes))))
            (tts--protocol-sync)
            (should
             (equal
              (nreverse writes)
              (list
               (list
                process
                "tts_set_capitalization_presentation spoken-tone\n")
               (list process "tts_sync_state none 1 0 210\n"))))
            (setq writes nil
                  tts-caps nil)
            (tts-letter "A")
            (should
             (equal
              (nreverse writes)
              (list
               (list process "tts_set_capitalization_presentation none\n")
               (list process (format "tts_set_character_scale %s\n" tts-character-scale))
               (list process "l {A}\n"))))))
      (delete-process process))))

(ert-deftest emacsvox-tts-protocol-dispatches-language-operations ()
  "Language navigation and preference commands retain their protocol."
  (let ((tts-voice-capabilities-function #'tts-default-voice-capabilities))
    (should
     (equal
      (emacsvox-test--tts-capture-protocol
       (lambda ()
         (tts--protocol-next-language t)
         (tts--protocol-previous-language nil)
         (tts--protocol-set-language "en-gb" t)
         (tts--protocol-set-preferred-language "en" "en-gb")))
      '((speaker "set_next_lang t\n")
        (speaker "set_previous_lang nil\n")
        (speaker "set_lang en-gb t \n")
        (speaker "set_preferred_lang en en-gb \n"))))))

(ert-deftest emacsvox-tts-omnivox-refuses-legacy-language-operations ()
  "Omnivox language commands fail visibly before writing a no-op protocol."
  (let ((tts-speaker-process 'speaker)
        (tts-notify-process nil)
        (tts-voice-capabilities-function
         (lambda ()
           '(:adapter omnivox :language-selection logical-voices)))
        writes)
    (cl-letf
        (((symbol-function 'process-live-p) (lambda (_) t))
         ((symbol-function 'emacsvox-aural-delivery-send)
          (lambda (&rest arguments) (push arguments writes))))
      (dolist
          (operation
           (list
            (lambda () (tts--protocol-set-language "fr" nil))
            #'tts-set-next-language
            #'tts-set-previous-language
            (lambda () (tts-set-preferred-language "fr" "fr-FR"))))
        (let ((error-data (should-error (funcall operation) :type 'user-error)))
          (should
           (string-match-p
            "logical voices" (error-message-string error-data))))))
    (should-not writes)))

(ert-deftest emacsvox-tts-process-routing-honors-dynamic-binding ()
  "Temporarily selecting another process redirects protocol writes."
  (let ((tts-speaker-process 'primary)
        writes)
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (process string)
                 (push (list process string) writes))))
      (tts--protocol-stop)
      (let ((tts-speaker-process 'notification))
        (tts--protocol-stop)))
    (should
     (equal
      (nreverse writes)
      '((primary "s\n")
        (notification "s\n"))))))

(ert-deftest emacsvox-tts-notification-apply-selects-notification-process ()
  "Notification calls dynamically use the live notification process."
  (let ((primary (make-pipe-process :name "notification primary" :noquery t))
        (notification (make-pipe-process :name "notification secondary" :noquery t))
        selected)
    (unwind-protect
        (let ((tts-speaker-process primary) (tts-notify-process notification))
          (tts-notify-apply
           (lambda (_text) (setq selected tts-speaker-process)) "notice")
          (should (eq selected notification))
          (should (eq tts-speaker-process primary)))
      (delete-process primary)
      (delete-process notification))))

(ert-deftest emacsvox-tts-notification-preserves-semantic-occasion ()
  "Notification transport does not replace an established semantic occasion."
  (let ((emacsvox-aural-submission-context
         '(:module agent-shell :occasion state-change))
        (emacsvox-aural-submission-occasion 'state-change)
        captured-context
        captured-occasion)
    (cl-letf (((symbol-function 'tts-notify-process) #'ignore)
              ((symbol-function 'tts-speak)
               (lambda (_text)
                 (setq
                  captured-context
                  (copy-tree emacsvox-aural-submission-context)
                  captured-occasion
                  emacsvox-aural-submission-occasion))))
      (tts-notify "Session mode changed" 'dont-log))
    (should (eq captured-occasion 'state-change))
    (should
     (eq (plist-get captured-context :occasion) 'state-change))))

(ert-deftest emacsvox-tts-org-fold-uses-current-hidden-spec ()
  "Org link visibility uses the current Emacs 31 folding spec."
  (let (events)
    (cl-progv
        '(org-fold-core-style org-link-descriptive)
        '(text-properties t)
      (cl-letf (((symbol-function 'outline-mode)
                 (lambda () (push '(outline) events)))
                ((symbol-function 'org-fold-initialize)
                 (lambda (ellipsis)
                   (push (list 'initialize ellipsis) events)))
                ((symbol-function 'org-fold-folding-spec-p)
                 (lambda (spec) (eq spec 'org-fold-hidden)))
                ((symbol-function 'org-fold-core-set-folding-spec-property)
                 (lambda (spec property value &optional force)
                   (push
                    (list 'spec spec property value force)
                    events))))
        (tts-org-fold)))
    (should
     (equal
      (nreverse events)
      '((outline)
        (initialize "...")
        (spec org-fold-hidden :visible nil nil))))))

(ert-deftest emacsvox-tts-canonical-protocol-preserves-wire-format ()
  "Canonical protocol entry points produce the established commands."
  (should
   (equal
    (emacsvox-test--tts-capture-protocol
     (lambda ()
       (tts--protocol-queue-text "hello")
       (tts--protocol-set-rate 180)
       (tts--protocol-dispatch)))
    '((speaker "q {hello }\n")
      (speaker "tts_set_speech_rate 180\n")
      (speaker "d\n")))))

(ert-deftest emacsvox-tts-protocol-functions-support-native-advice ()
  "Canonical protocol functions remain directly adviceable."
  (let* ((calls 0)
         (advice (lambda (&rest _) (cl-incf calls))))
    (unwind-protect
        (progn
          (advice-add 'tts--protocol-stop :before advice)
          (emacsvox-test--tts-capture-protocol #'tts--protocol-stop)
          (should (= calls 1)))
      (advice-remove 'tts--protocol-stop advice))))

(ert-deftest emacsvox-tts-legacy-protocol-functions-are-removed ()
  "The generic protocol no longer exposes DECtalk-era function names."
  (dolist (function emacsvox-test--legacy-protocol-functions)
    (should-not (fboundp function))))

(ert-deftest emacsvox-tts-legacy-speech-function-is-removed ()
  "The generic speech entry point no longer exposes its DECtalk-era name."
  (should-not (fboundp 'dtk-speak)))

(ert-deftest emacsvox-tts-legacy-stop-function-is-removed ()
  "The speech stop entry point no longer exposes its DECtalk-era name."
  (should-not (fboundp 'dtk-stop)))

(ert-deftest emacsvox-tts-legacy-speak-list-function-is-removed ()
  "List speech no longer exposes its DECtalk-era function name."
  (should-not (fboundp 'dtk-speak-list)))

(ert-deftest emacsvox-tts-legacy-notification-api-is-removed ()
  "Notification speech no longer exposes DECtalk-era names."
  (dolist (function emacsvox-test--legacy-notification-functions)
    (should-not (fboundp function)))
  (should-not (boundp 'dtk-notify-process)))

(ert-deftest emacsvox-tts-legacy-audio-cue-functions-are-removed ()
  "Generic tones and silence no longer expose legacy helper names."
  (dolist (function emacsvox-test--legacy-audio-cue-functions)
    (should-not (fboundp function))))

(ert-deftest emacsvox-tts-legacy-punctuation-api-is-removed ()
  "Generic punctuation state and commands no longer expose DTK names."
  (dolist (function emacsvox-test--legacy-punctuation-functions)
    (should-not (fboundp function)))
  (should-not (boundp 'dtk-punctuation-mode))
  (should-not (boundp 'dtk-punctuation-mode-alist)))

(ert-deftest emacsvox-tts-legacy-rate-api-is-removed ()
  "Generic speech-rate state and commands no longer expose DTK names."
  (dolist (function emacsvox-test--legacy-rate-functions)
    (should-not (fboundp function)))
  (dolist
      (variable
       '(dtk-speech-rate
         dtk-speech-rate-base
         dtk-speech-rate-step
         dtk-character-scale))
    (should-not (boundp variable))))

(ert-deftest emacsvox-tts-legacy-behavior-api-is-removed ()
  "Generic speech behavior no longer exposes DECtalk-era names."
  (dolist (function emacsvox-test--legacy-behavior-functions)
    (should-not (fboundp function)))
  (dolist
      (variable
       '(dtk-quiet
         dtk-split-caps
         dtk-caps
         dtk-strip-octals
         dtk-speak-nonprinting-chars
         dtk-octal-chars
         dtk-caps-regexp
         dtk-caps-prefix
         dtk-allcaps-prefix))
    (should-not (boundp variable))))

(ert-deftest emacsvox-tts-legacy-style-api-is-removed ()
  "Generic styled speech no longer exposes DECtalk-era names."
  (dolist (function emacsvox-test--legacy-style-functions)
    (should-not (fboundp function))))

(ert-deftest emacsvox-tts-legacy-text-preparation-api-is-removed ()
  "Generic text preparation no longer exposes DECtalk-era names."
  (dolist (function emacsvox-test--legacy-text-preparation-functions)
    (should-not (fboundp function)))
  (dolist
      (variable
       '(dtk-cleanup-repeats
         dtk-bracket-regexp
         dtk-chunk-separator-syntax
         dtk-yank-excluded-properties))
    (should-not (boundp variable))))

(ert-deftest emacsvox-tts-legacy-character-api-is-removed ()
  "Generic character pronunciation no longer exposes DECtalk-era names."
  (dolist (function emacsvox-test--legacy-character-functions)
    (should-not (fboundp function)))
  (dolist
      (variable
       '(dtk-handle-unicode
         dtk-character-to-speech-table
         dtk-unicode-character-replacement-alist
         dtk-unicode-name-transformation-rules-alist
         dtk-unicode-untouched-charsets
         dtk-unicode-handlers
         dtk-unicode-charset-filter-regexp
         dtk-unicode-cache))
    (should-not (boundp variable))))

(ert-deftest emacsvox-tts-legacy-server-api-is-removed ()
  "Generic server lifecycle no longer exposes DECtalk-era names."
  (dolist (function emacsvox-test--legacy-server-functions)
    (should-not (fboundp function)))
  (dolist
      (variable
       '(dtk-program
         dtk-servers-alist
         dtk-cloud-server
         dtk-local-server-process
         dtk-speech-server-program
         dtk-local-server-port
         dtk-local-engine
         dtk-pamixer))
    (should-not (boundp variable))))

(ert-deftest emacsvox-tts-program-uses-canonical-environment-variable ()
  "TTS_PROGRAM selects the server and the removed DTK variable is ignored."
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "TTS_PROGRAM" "plain")
    (setenv "DTK_PROGRAM" "legacy")
    (should (equal (tts--default-program) "plain"))
    (setenv "TTS_PROGRAM" nil)
    (should-not (equal (tts--default-program) "legacy"))))

(ert-deftest emacsvox-tts-resolves-bundled-server-on-posix ()
  "POSIX Emacs prefers the bundled launcher over a program on PATH."
  (let ((system-type 'gnu/linux)
        (emacsvox-servers-directory "/tmp/emacsvox/servers"))
    (cl-letf (((symbol-function 'file-executable-p) (lambda (_) t))
              ((symbol-function 'executable-find)
               (lambda (_) "/usr/bin/omnivox")))
      (should
       (equal
        (tts--resolve-program "omnivox")
        "/tmp/emacsvox/servers/omnivox")))))

(ert-deftest emacsvox-tts-resolves-path-server-on-native-windows ()
  "Native Windows Emacs prefers its executable PATH over POSIX launchers."
  (let ((system-type 'windows-nt)
        (emacsvox-servers-directory "C:/emacsvox/servers"))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (program)
                 (and (equal program "omnivox")
                      "C:/Omnivox/omnivox.exe"))))
      (should
       (equal
        (tts--resolve-program "omnivox")
        "C:/Omnivox/omnivox.exe")))))

(ert-deftest emacsvox-tts-does-not-run-posix-launcher-on-native-windows ()
  "Native Windows reports a missing executable instead of running shell code."
  (let ((system-type 'windows-nt)
        (emacsvox-servers-directory "C:/emacsvox/servers"))
    (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
      (should-not (tts--resolve-program "omnivox")))))

(ert-deftest emacsvox-tts-preserves-absolute-server-program ()
  "An explicitly configured server path does not depend on platform lookup."
  (cl-letf (((symbol-function 'executable-find)
             (lambda (_) (ert-fail "Unexpected executable lookup"))))
    (should
     (equal
      (tts--resolve-program "/opt/omnivox/bin/omnivox")
      "/opt/omnivox/bin/omnivox"))))

(ert-deftest emacsvox-tts-omnivox-discovery-uses-active-program ()
  "Omnivox discovery and speech startup resolve the same executable."
  (let ((tts-program "C:/Omnivox/omnivox.exe"))
    (cl-letf (((symbol-function 'tts--resolve-program)
               (lambda (program)
                 (should (equal program tts-program))
                 "C:/Omnivox/omnivox.exe"))
              ((symbol-function 'file-executable-p) (lambda (_) t)))
      (should
       (equal
        (omnivox--server-program)
        "C:/Omnivox/omnivox.exe")))))

(defun emacsvox-test--tts-server-player (emacsvox-player emacspeak-player)
  "Return the Tcl TTS player selected from the supplied environment.

EMACSVOX-PLAYER and EMACSPEAK-PLAYER set their respective environment
variables; nil removes the variable."
  (let ((process-environment (copy-sequence process-environment))
        (library
         (expand-file-name "servers/tts-lib.tcl" emacsvox-directory)))
    (setenv "EMACSVOX_PLAY" emacsvox-player)
    (setenv "EMACSPEAK_PLAY" emacspeak-player)
    (with-temp-buffer
      (insert
       (format
        "source {%s}; tts_initialize; puts $tts(play)"
        library))
      (let ((status
             (call-process-region
              (point-min) (point-max) "tclsh" t t)))
        (unless (and (integerp status) (zerop status))
          (error "Could not exercise Tcl TTS initialization: %s"
                 (buffer-string)))
        (string-trim (buffer-string))))))

(ert-deftest emacsvox-tts-server-player-uses-emacsvox-environment ()
  "TTS servers honor EMACSVOX_PLAY and ignore the removed Emacspeak name."
  (skip-unless (executable-find "tclsh"))
  (should
   (equal
    (emacsvox-test--tts-server-player
     "/tmp/emacsvox-player" "/tmp/emacspeak-player")
    "/tmp/emacsvox-player"))
  (should
   (equal
    (emacsvox-test--tts-server-player nil "/tmp/emacspeak-player")
    "/usr/bin/paplay")))

(ert-deftest emacsvox-tts-state-remains-buffer-local ()
  "Changing speech state in one buffer does not alter another buffer."
  (let ((default-quiet (default-value 'tts-quiet))
        (default-rate (default-value 'tts-speech-rate)))
    (with-temp-buffer
      (setq tts-quiet (not default-quiet)
            tts-speech-rate (1+ default-rate))
      (should (eq tts-quiet (not default-quiet)))
      (should (= tts-speech-rate (1+ default-rate))))
    (with-temp-buffer
      (should (eq tts-quiet default-quiet))
      (should (= tts-speech-rate default-rate)))))

(ert-deftest emacsvox-tts-legacy-speaker-process-state-is-removed ()
  "The primary speech process no longer exposes its DECtalk-era state name."
  (should-not (boundp 'dtk-speaker-process)))

(ert-deftest emacsvox-tts-legacy-immediate-stop-state-is-removed ()
  "Immediate-stop state no longer exposes its DECtalk-era variable name."
  (should-not (boundp 'dtk-stop-immediately)))

(ert-deftest emacsvox-tts-auditory-icons-use-canonical-process ()
  "Queued resources and served icons use the canonical TTS process."
  (let ((tts-speaker-process 'canonical)
        (emacsvox-sounds-cache (make-hash-table))
        writes)
    (puthash 'served "/sounds/served.ogg" emacsvox-sounds-cache)
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (process string)
                 (push (list process string) writes))))
      (emacsvox-queue-resource "/sounds/queued.ogg")
      (emacsvox-serve-icon 'served))
    (should
     (equal
      (nreverse writes)
      '((canonical "a \"/sounds/queued.ogg\"\n")
        (canonical "p \"/sounds/served.ogg\"\n"))))))

(ert-deftest emacsvox-tts-dectalk-soft-uses-canonical-runtime ()
  "The software DECtalk selector uses the generic TTS runtime API."
  (let (events)
    (cl-letf (((symbol-function 'dectalk-configure-tts)
               (lambda () (push 'configure events)))
              ((symbol-function 'ems--fastload)
               (lambda (file) (push (list 'fastload file) events)))
              ((symbol-function 'tts-select-server)
               (lambda (server) (push (list 'select server) events)))
              ((symbol-function 'tts-initialize)
               (lambda () (push 'initialize events)))
              ((symbol-function 'tts-set-rate)
               (lambda (rate scope)
                 (push (list 'rate rate scope) events))))
      (dectalk-soft))
    (should
     (equal
      (nreverse events)
      `(configure
        (fastload "voice-defs")
        (select "dtk-soft")
        initialize
        (rate ,dectalk-default-speech-rate global))))))

(ert-deftest emacsvox-tts-omnivox-keeps-unicode-mitigation-until-negotiated ()
  "Omnivox keeps Unicode expansion until route-aware support is confirmed."
  (let ((variables
         '(tts-default-voice
           tts-handle-unicode
           tts-voice-capabilities-function
           tts-voice-inventory-function
           tts-voice-inventory-refresh-function
           tts-voice-configuration-apply-function
           tts-last-realized-voice-function
           tts-engine-recovery-probe-function
           tts-voice-preview-function
           tts-voice-preview-code-function
           tts-default-speech-rate
           tts-speech-rate
           tts-speech-rate-base
           tts-speech-rate-step
           emacsvox-play-program
           omnivox-default-voice-id
           omnivox-default-speech-rate)))
    (cl-progv
        variables
        (make-list (length variables) nil)
      (setq omnivox-default-voice-id ""
            omnivox-default-speech-rate 60
            tts-handle-unicode t)
      (cl-letf (((symbol-function 'set-default) #'ignore)
                ((symbol-function 'tts-unicode-update-untouched-charsets)
                 #'ignore)
                ((symbol-function 'omnivox--negotiate-processes) #'ignore)
                ((symbol-function 'tts-voice-defined-p) #'ignore)
                ((symbol-function 'tts-get-voice-command) #'ignore)
                ((symbol-function 'tts-define-voice-from-acss) #'ignore))
        (omnivox-configure-tts)
        (should tts-handle-unicode)))))

(ert-deftest emacsvox-tts-omnivox-preserves-unicode-after-all-streams-negotiate ()
  "Every live stream must route exact Unicode before client expansion stops."
  (let* ((speaker
          (make-pipe-process
           :name "emacsvox-unicode-routing-speaker"
           :buffer nil :noquery t))
         (notifier
          (make-pipe-process
           :name "emacsvox-unicode-routing-notifier"
           :buffer nil :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process notifier)
         (tts-handle-unicode t)
         (capabilities
          '(:type "capabilities"
            :features ("text_repertoire_routing_v1"))))
    (unwind-protect
        (progn
          (process-put speaker omnivox--control-capabilities-property
                       capabilities)
          (omnivox--update-unicode-preprocessing)
          (should tts-handle-unicode)
          (process-put notifier omnivox--control-capabilities-property
                       capabilities)
          (omnivox--update-unicode-preprocessing)
          (should-not tts-handle-unicode))
      (when (process-live-p speaker) (delete-process speaker))
      (when (process-live-p notifier) (delete-process notifier)))))

(ert-deftest emacsvox-tts-dectalk-configures-canonical-state ()
  "The DECtalk adapter configures generic TTS state and dispatch."
  (let ((saved-state
         (mapcar
          (lambda (symbol)
            (list symbol
                  (boundp symbol)
                  (and (boundp symbol) (symbol-value symbol))))
          '(tts-default-voice tts-default-speech-rate
            tts-speech-rate-step tts-speech-rate-base
            tts-handle-unicode tts-voice-capabilities-function)))
        defaults
        character-scale
        untouched-charsets)
    (unwind-protect
        (cl-letf (((symbol-function 'set-default)
                   (lambda (symbol value)
                     (push (cons symbol value) defaults)))
                  ((symbol-function 'tts-set-character-scale)
                   (lambda (scale scope)
                     (setq character-scale (list scale scope))))
                  ((symbol-function 'tts-unicode-update-untouched-charsets)
                   (lambda (charsets)
                     (setq untouched-charsets charsets)))
                  ((symbol-function 'tts-voice-defined-p) #'ignore)
                  ((symbol-function 'tts-get-voice-command) #'ignore)
                  ((symbol-function 'tts-define-voice-from-acss) #'ignore))
          (dectalk-configure-tts)
          (should (eq (symbol-value 'tts-default-voice) 'paul))
          (should
           (= (symbol-value 'tts-default-speech-rate)
              dectalk-default-speech-rate))
          (should (= (symbol-value 'tts-speech-rate-step) 50))
          (should (= (symbol-value 'tts-speech-rate-base) 150))
          (should (symbol-value 'tts-handle-unicode))
          (should
           (eq (symbol-function 'tts-voice-defined-p)
               'dectalk-voice-defined-p))
          (should
           (eq (symbol-function 'tts-get-voice-command)
               'dectalk-get-voice-command))
          (should
           (eq (symbol-function 'tts-define-voice-from-acss)
               'dectalk-define-voice-from-acss))
          (should
           (eq tts-voice-capabilities-function
               #'dectalk-voice-capabilities)))
      (dolist (entry saved-state)
        (if (nth 1 entry)
            (set (car entry) (nth 2 entry))
          (makunbound (car entry)))))
    (should
     (equal
      (nreverse defaults)
      `((tts-default-speech-rate . ,dectalk-default-speech-rate)
        (tts-speech-rate-step . 50)
        (tts-speech-rate-base . 150))))
    (should (equal character-scale '(1.5 default)))
    (should
     (equal
      untouched-charsets
      '(ascii latin-iso8859-1 latin-iso8859-15
              latin-iso8859-9 eight-bit-graphic)))))

(ert-deftest emacsvox-tts-outloud-uses-canonical-runtime ()
  "The Outloud selector uses the generic TTS runtime API."
  (let (events)
    (cl-letf (((symbol-function 'outloud-configure-tts)
               (lambda () (push 'configure events)))
              ((symbol-function 'ems--fastload)
               (lambda (file) (push (list 'fastload file) events)))
              ((symbol-function 'tts-select-server)
               (lambda (server) (push (list 'select server) events)))
              ((symbol-function 'tts-initialize)
               (lambda () (push 'initialize events))))
      (outloud))
    (should
     (equal
      (nreverse events)
      '(configure
        (fastload "voice-defs")
        (select "outloud")
        initialize)))))

(ert-deftest emacsvox-tts-outloud-configures-canonical-state ()
  "The Outloud adapter configures generic TTS state and dispatch."
  (let (defaults
        character-scale
        untouched-charsets)
    (cl-progv
        '(tts-default-voice tts-default-speech-rate
          tts-speech-rate-step tts-speech-rate-base
          tts-speech-rate tts-handle-unicode
          tts-voice-capabilities-function)
        '(nil 1 2 3 4 nil nil)
      (cl-letf (((symbol-function 'set-default)
                 (lambda (symbol value)
                   (push (cons symbol value) defaults)))
                ((symbol-function 'tts-set-character-scale)
                 (lambda (scale scope)
                   (setq character-scale (list scale scope))))
                ((symbol-function 'tts-unicode-update-untouched-charsets)
                 (lambda (charsets)
                   (setq untouched-charsets charsets)))
                ((symbol-function 'tts-voice-defined-p) #'ignore)
                ((symbol-function 'tts-get-voice-command) #'ignore)
                ((symbol-function 'tts-define-voice-from-acss) #'ignore))
        (outloud-configure-tts)
        (should (eq (symbol-value 'tts-default-voice) 'paul))
        (should
         (= (symbol-value 'tts-default-speech-rate)
            outloud-default-speech-rate))
        (should (= (symbol-value 'tts-speech-rate-step) 10))
        (should (= (symbol-value 'tts-speech-rate-base) 50))
        (should
         (= (symbol-value 'tts-speech-rate)
            outloud-default-speech-rate))
        (should (symbol-value 'tts-handle-unicode))
        (should
         (eq (symbol-function 'tts-voice-defined-p)
             'outloud-voice-defined-p))
        (should
         (eq (symbol-function 'tts-get-voice-command)
             'outloud-get-voice-command))
        (should
         (eq (symbol-function 'tts-define-voice-from-acss)
             'outloud-define-voice-from-acss))
        (should
         (eq tts-voice-capabilities-function
             #'outloud-voice-capabilities))))
    (should
     (equal
      (nreverse defaults)
      `((tts-default-speech-rate . ,outloud-default-speech-rate)
        (tts-speech-rate-step . 10)
        (tts-speech-rate . ,outloud-default-speech-rate)
        (tts-speech-rate-base . 50))))
    (should (equal character-scale '(1.5 default)))
    (should
     (equal
      untouched-charsets
      '(ascii latin-iso8859-1 latin-iso8859-15
              latin-iso8859-9 eight-bit-graphic)))))

(ert-deftest emacsvox-tts-espeak-uses-canonical-runtime ()
  "The eSpeak selector uses the generic TTS runtime API."
  (let (events)
    (cl-letf (((symbol-function 'espeak-configure-tts)
               (lambda () (push 'configure events)))
              ((symbol-function 'ems--fastload)
               (lambda (file) (push (list 'fastload file) events)))
              ((symbol-function 'tts-select-server)
               (lambda (server) (push (list 'select server) events)))
              ((symbol-function 'tts-initialize)
               (lambda () (push 'initialize events))))
      (espeak))
    (should
     (equal
      (nreverse events)
      '(configure
        (fastload "voice-defs")
        (select "espeak")
        initialize)))))

(ert-deftest emacsvox-tts-espeak-copies-canonical-character-table ()
  "The eSpeak table derives from canonical pronunciation state."
  (let ((espeak-character-to-speech-table nil)
        (source ["plain" "left [*] right"]))
    (cl-progv '(tts-character-to-speech-table) (list source)
      (espeak-setup-character-to-speech-table))
    (should
     (equal espeak-character-to-speech-table
            ["plain" "left   right"]))
    (should (equal source ["plain" "left [*] right"]))
    (should-not (eq espeak-character-to-speech-table source))))

(ert-deftest emacsvox-tts-espeak-configures-canonical-state ()
  "The eSpeak adapter configures generic TTS state and dispatch."
  (let (defaults
        character-table-setup
        untouched-charsets)
    (cl-progv
        '(tts-default-voice tts-default-speech-rate
          tts-voice-capabilities-function)
        '(unset 1 nil)
      (cl-letf (((symbol-function 'set-default)
                 (lambda (symbol value)
                   (push (cons symbol value) defaults)))
                ((symbol-function 'espeak-setup-character-to-speech-table)
                 (lambda () (setq character-table-setup t)))
                ((symbol-function 'tts-unicode-update-untouched-charsets)
                 (lambda (charsets)
                   (setq untouched-charsets charsets)))
                ((symbol-function 'tts-voice-defined-p) #'ignore)
                ((symbol-function 'tts-get-voice-command) #'ignore)
                ((symbol-function 'tts-define-voice-from-acss) #'ignore))
        (espeak-configure-tts)
        (should-not (symbol-value 'tts-default-voice))
        (should
         (= (symbol-value 'tts-default-speech-rate)
            espeak-default-speech-rate))
        (should
         (eq (symbol-function 'tts-voice-defined-p)
             'espeak-voice-defined-p))
        (should
         (eq (symbol-function 'tts-get-voice-command)
             'espeak-get-voice-command))
        (should
         (eq (symbol-function 'tts-define-voice-from-acss)
             'espeak-define-voice-from-acss))
        (should
         (eq tts-voice-capabilities-function
             #'espeak-voice-capabilities))))
    (should
     (equal
      defaults
      `((tts-default-speech-rate . ,espeak-default-speech-rate))))
    (should character-table-setup)
    (should (equal untouched-charsets '(ascii latin-iso8859-1)))))

(ert-deftest emacsvox-tts-swiftmac-uses-canonical-runtime ()
  "The SwiftMac selector uses the generic TTS runtime API."
  (let (events)
    (cl-letf (((symbol-function 'swiftmac-configure-tts)
               (lambda () (push 'configure events)))
              ((symbol-function 'ems--fastload)
               (lambda (file) (push (list 'fastload file) events)))
              ((symbol-function 'tts-select-server)
               (lambda (server) (push (list 'select server) events)))
              ((symbol-function 'tts-initialize)
               (lambda () (push 'initialize events))))
      (swiftmac))
    (should
     (equal
      (nreverse events)
      '(configure
        (fastload "voice-defs")
        (select "swiftmac")
        initialize)))))

(ert-deftest emacsvox-tts-swiftmac-configures-canonical-state ()
  "The SwiftMac adapter configures generic TTS state and dispatch."
  (let (defaults
        untouched-charsets)
    (cl-progv
        '(tts-default-voice tts-default-speech-rate
          emacsvox-play-program tts-voice-capabilities-function)
        '(unset 1 local-player nil)
      (cl-letf (((symbol-function 'set-default)
                 (lambda (symbol value)
                   (push (cons symbol value) defaults)))
                ((symbol-function 'tts-unicode-update-untouched-charsets)
                 (lambda (charsets)
                   (setq untouched-charsets charsets)))
                ((symbol-function 'tts-voice-defined-p) #'ignore)
                ((symbol-function 'tts-get-voice-command) #'ignore)
                ((symbol-function 'tts-define-voice-from-acss) #'ignore))
        (swiftmac-configure-tts)
        (should (eq (symbol-value 'tts-default-voice) 'paul))
        (should
         (= (symbol-value 'tts-default-speech-rate)
            swiftmac-default-speech-rate))
        (should-not (symbol-value 'emacsvox-play-program))
        (should
         (eq (symbol-function 'tts-voice-defined-p)
             'swiftmac-voice-defined-p))
        (should
         (eq (symbol-function 'tts-get-voice-command)
             'swiftmac-get-voice-command))
        (should
         (eq (symbol-function 'tts-define-voice-from-acss)
             'swiftmac-define-voice-from-acss))
        (should
         (eq tts-voice-capabilities-function
             #'swiftmac-voice-capabilities))))
    (should
     (equal
      defaults
      `((tts-default-speech-rate . ,swiftmac-default-speech-rate))))
    (should
     (equal
      untouched-charsets
      '(ascii latin-iso8859-1 latin-iso8859-15
              latin-iso8859-9 eight-bit-graphic)))))

(ert-deftest emacsvox-tts-mac-uses-canonical-runtime ()
  "The macOS selector uses the generic TTS runtime API."
  (let (events)
    (cl-letf (((symbol-function 'mac-configure-tts)
               (lambda () (push 'configure events)))
              ((symbol-function 'ems--fastload)
               (lambda (file) (push (list 'fastload file) events)))
              ((symbol-function 'tts-select-server)
               (lambda (server) (push (list 'select server) events)))
              ((symbol-function 'tts-initialize)
               (lambda () (push 'initialize events))))
      (mac))
    (should
     (equal
      (nreverse events)
      '(configure
        (fastload "voice-defs")
        (select "mac")
        initialize)))))

(ert-deftest emacsvox-tts-mac-configures-canonical-state ()
  "The macOS adapter configures generic TTS state and dispatch."
  (let (defaults
        untouched-charsets)
    (cl-progv
        '(tts-default-voice tts-default-speech-rate
          emacsvox-play-program tts-voice-capabilities-function)
        '(unset 1 local-player nil)
      (cl-letf (((symbol-function 'set-default)
                 (lambda (symbol value)
                   (push (cons symbol value) defaults)))
                ((symbol-function 'tts-unicode-update-untouched-charsets)
                 (lambda (charsets)
                   (setq untouched-charsets charsets)))
                ((symbol-function 'tts-voice-defined-p) #'ignore)
                ((symbol-function 'tts-get-voice-command) #'ignore)
                ((symbol-function 'tts-define-voice-from-acss) #'ignore))
        (mac-configure-tts)
        (should
         (eq (symbol-value 'tts-default-voice) 'systemDefault))
        (should
         (= (symbol-value 'tts-default-speech-rate)
            mac-default-speech-rate))
        (should-not (symbol-value 'emacsvox-play-program))
        (should
         (eq (symbol-function 'tts-voice-defined-p)
             'mac-voice-defined-p))
        (should
         (eq (symbol-function 'tts-get-voice-command)
             'mac-get-voice-command))
        (should
         (eq (symbol-function 'tts-define-voice-from-acss)
             'mac-define-voice-from-acss))
        (should
         (eq tts-voice-capabilities-function
             #'mac-voice-capabilities))))
    (should
     (equal
      defaults
      `((tts-default-speech-rate . ,mac-default-speech-rate))))
    (should
     (equal
      untouched-charsets
      '(ascii latin-iso8859-1 latin-iso8859-15
              latin-iso8859-9 eight-bit-graphic)))))

(ert-deftest emacsvox-tts-plain-uses-canonical-runtime ()
  "The Plain selector uses the generic TTS runtime API."
  (let (events)
    (cl-letf (((symbol-function 'plain-configure-tts)
               (lambda () (push 'configure events)))
              ((symbol-function 'ems--fastload)
               (lambda (file) (push (list 'fastload file) events)))
              ((symbol-function 'tts-select-server)
               (lambda (server) (push (list 'select server) events)))
              ((symbol-function 'tts-initialize)
               (lambda () (push 'initialize events))))
      (plain))
    (should
     (equal
      (nreverse events)
      '(configure
        (fastload "voice-defs")
        (select "plain")
        initialize)))))

(ert-deftest emacsvox-tts-plain-configures-canonical-state ()
  "The Plain adapter configures generic TTS state and dispatch."
  (let (defaults)
    (cl-progv
        '(tts-default-voice tts-default-speech-rate
          tts-voice-capabilities-function)
        '(unset 1 nil)
      (cl-letf (((symbol-function 'set-default)
                 (lambda (symbol value)
                   (push (cons symbol value) defaults)))
                ((symbol-function 'tts-voice-defined-p) #'ignore)
                ((symbol-function 'tts-get-voice-command) #'ignore)
                ((symbol-function 'tts-define-voice-from-acss) #'ignore))
        (plain-configure-tts)
        (should (eq (symbol-value 'tts-default-voice) 'paul))
        (should
         (= (symbol-value 'tts-default-speech-rate)
            plain-default-speech-rate))
        (should
         (eq (symbol-function 'tts-voice-defined-p)
             'plain-voice-defined-p))
        (should
         (eq (symbol-function 'tts-get-voice-command)
             'plain-get-voice-command))
        (should
         (eq (symbol-function 'tts-define-voice-from-acss)
             'plain-define-voice-from-acss))
        (should
         (eq tts-voice-capabilities-function
             #'plain-voice-capabilities))))
    (should
     (equal
      defaults
      `((tts-default-speech-rate . ,plain-default-speech-rate))))))

(ert-deftest emacsvox-tts-canonical-state-aliases-remain-buffer-local ()
  "Canonical buffer-local state does not leak between buffers."
  (let ((default-quiet (default-value 'tts-quiet))
        (default-rate (default-value 'tts-speech-rate))
        (default-separators (default-value 'tts-chunk-separator-syntax)))
    (with-temp-buffer
      (setq tts-quiet (not default-quiet)
            tts-speech-rate (1+ default-rate)
            tts-chunk-separator-syntax "canonical")
      (should (eq tts-quiet (not default-quiet)))
      (should (= tts-speech-rate (1+ default-rate)))
      (should (equal tts-chunk-separator-syntax "canonical"))
      (should (local-variable-p 'tts-quiet))
      (should (local-variable-p 'tts-chunk-separator-syntax)))
    (with-temp-buffer
      (should (eq tts-quiet default-quiet))
      (should (= tts-speech-rate default-rate))
      (should (equal tts-chunk-separator-syntax default-separators)))))

(ert-deftest emacsvox-tts-voice-setup-selects-engine-adapter ()
  "Each speech-server name selects the corresponding voice adapter."
  (dolist
      (case
       '(("outloud" outloud-voices outloud)
         ("dtk-soft" dectalk-voices dectalk)
         ("swiftmac" swiftmac-voices swiftmac)
         ("mac" mac-voices mac)
         ("espeak" espeak-voices espeak)
         ("C:/Omnivox/Omnivox.EXE" omnivox-voices omnivox)
         ("unknown" plain-voices plain)))
    (let ((tts-program (nth 0 case))
          required
          configured
          fastloaded)
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest _)
                   (push feature required)
                   feature))
                ((symbol-function 'outloud-configure-tts)
                 (lambda () (setq configured 'outloud)))
                ((symbol-function 'dectalk-configure-tts)
                 (lambda () (setq configured 'dectalk)))
                ((symbol-function 'swiftmac-configure-tts)
                 (lambda () (setq configured 'swiftmac)))
                ((symbol-function 'mac-configure-tts)
                 (lambda () (setq configured 'mac)))
                ((symbol-function 'espeak-configure-tts)
                 (lambda () (setq configured 'espeak)))
                ((symbol-function 'omnivox-configure-tts)
                 (lambda () (setq configured 'omnivox)))
                ((symbol-function 'plain-configure-tts)
                 (lambda () (setq configured 'plain)))
                ((symbol-function 'ems--fastload)
                 (lambda (file) (setq fastloaded file))))
        (voice-setup))
      (should (memq (nth 1 case) required))
      (should (eq configured (nth 2 case)))
      (should
       (eq tts-voice-configuration-apply-function
           #'voice-setup-apply-voice-configuration))
      (should (equal fastloaded "voice-defs")))))

(defmacro emacsvox-test--with-control-requests (&rest body)
  "Run BODY with private lanes, captured writes, and manually fired timers."
  (declare (indent 0) (debug t))
  `(let* ((speaker (make-pipe-process :name "control-main" :noquery t))
          (notification (make-pipe-process :name "control-notify" :noquery t))
          (tts-speaker-process speaker) (tts-notify-process notification)
          (omnivox--control-request-sequence 0)
          (omnivox-control-last-error nil)
          (omnivox-ready-hook nil)
          writes timers cancelled results)
     (unwind-protect
         (cl-letf (((symbol-function 'tts-queue--send-typed)
                    (lambda (process command &rest _)
                      (push (cons process (emacsvox-test--omnivox-decode-command command)) writes)))
                   ((symbol-function 'run-at-time)
                    (lambda (_seconds _repeat function &rest arguments)
                      (let ((timer (timer-create)))
                        (timer-set-function timer function arguments)
                        (push timer timers) timer)))
                   ((symbol-function 'cancel-timer)
                    (lambda (timer) (push timer cancelled))))
           ,@body)
       (delete-process speaker)
       (delete-process notification)
       (dolist (timer timers) (cancel-timer timer)))))

(defun emacsvox-test--fire-control-timer (timer)
  "Fire TIMER even if cancelled, to exercise a callback already selected to run."
  (should (timerp timer))
  (apply (timer--function timer) (timer--args timer)))

(ert-deftest emacsvox-tts-control-lifetime-silent-worker-times-out-once ()
  (emacsvox-test--with-control-requests
    (let ((id (omnivox--send-control-request
               speaker '(:type "inventory")
               (lambda (_ response) (push response results)))))
      (should (= (length timers) 1))
      (emacsvox-test--fire-control-timer (car timers))
      (emacsvox-test--fire-control-timer (car timers))
      (omnivox--dispatch-control-response
       speaker (list :protocol_version 1 :request_id id :type "inventory"))
      (omnivox--dispatch-control-response
       speaker (list :protocol_version 1 :request_id id :type "error" :message "late error"))
      (should (= (length results) 1))
      (should (equal (plist-get (car results) :code) "timeout"))
      (should (= (plist-get (car results) :request_id) id))
      (should (equal (plist-get (plist-get omnivox-control-last-error :response) :code) "timeout"))
      (should (memq (car timers) cancelled))
      (should (zerop (hash-table-count (omnivox--pending-requests speaker)))))))

(ert-deftest emacsvox-tts-control-lifetime-response-wins-deadline ()
  (emacsvox-test--with-control-requests
    (let ((id (omnivox--send-control-request
               speaker '(:type "inventory")
               (lambda (_ response) (push response results)))))
      (omnivox--dispatch-control-response
       speaker (list :protocol_version 1 :request_id id :type "inventory"))
      (should (= (length results) 1))
      (emacsvox-test--fire-control-timer (car timers))
      (should (= (length results) 1))
      (should (equal (plist-get (car results) :type) "inventory"))
      (should-not omnivox-control-last-error))))

(ert-deftest emacsvox-tts-control-lifetime-coalesces-background-inventory ()
  (emacsvox-test--with-control-requests
    (dolist (process (list speaker notification))
      (process-put process omnivox--control-capabilities-property '(:features ("engine_inventory"))))
    (dotimes (_ 100) (omnivox-refresh-voice-inventory))
    (should (= (length writes) 2))
    (dolist (process (list speaker notification))
      (should (= (hash-table-count (omnivox--pending-requests process)) 1)))
    (mapc #'emacsvox-test--fire-control-timer (copy-sequence timers))
    (omnivox-refresh-voice-inventory)
    (should (= (length writes) 4))))

(ert-deftest emacsvox-tts-control-lifetime-process-exit-is-independent ()
  (emacsvox-test--with-control-requests
    (let (sentinel-called)
      (set-process-sentinel speaker (lambda (&rest _) (setq sentinel-called t)))
      (dolist (process (list speaker notification))
        (omnivox--send-control-request
         process '(:type "inventory")
         (lambda (owner response) (push (cons owner response) results))))
      (delete-process speaker)
      (should sentinel-called)
      (should (= (length results) 1))
      (should (eq (caar results) speaker))
      (should (equal (plist-get (cdar results) :code) "process_closed"))
      (should (zerop (hash-table-count (omnivox--pending-requests speaker))))
      (should (= (hash-table-count (omnivox--pending-requests notification)) 1)))))

(ert-deftest emacsvox-tts-control-lifetime-retirement-survives-callback-errors ()
  (emacsvox-test--with-control-requests
    (omnivox--send-control-request speaker '(:type "inventory") (lambda (&rest _) (error "observer failed")))
    (omnivox--send-control-request speaker '(:type "request_engine_recovery_probe")
                                   (lambda (_ response) (push response results)))
    (cl-letf (((symbol-function 'emacsvox-aural-delivery-send) #'ignore))
      (tts--retire-process speaker))
    (should (= (length results) 1))
    (should (equal (plist-get (car results) :code) "process_closed"))
    (should (zerop (hash-table-count (omnivox--pending-requests speaker))))
    (mapc #'emacsvox-test--fire-control-timer timers)
    (should (= (length results) 1))))

(ert-deftest emacsvox-tts-control-lifetime-send-failure-releases-reservation ()
  (emacsvox-test--with-control-requests
    (cl-letf (((symbol-function 'tts-queue--send-typed) (lambda (&rest _) (error "write failed"))))
      (should-error (omnivox--send-control-request speaker '(:type "inventory")
                                                 (lambda (_ response) (push response results)))))
    (should (zerop (hash-table-count (omnivox--pending-requests speaker))))
    (should (= (length timers) 1))
    (should (memq (car timers) cancelled))
    (emacsvox-test--fire-control-timer (car timers))
    (should-not results)))

(ert-deftest emacsvox-tts-control-lifetime-late-capabilities-do-not-revive-startup ()
  (emacsvox-test--with-control-requests
    (omnivox--negotiate-process speaker)
    (let ((id (plist-get (cdar writes) :request_id)))
      (mapc #'emacsvox-test--fire-control-timer (copy-sequence timers))
      (omnivox--dispatch-control-response
       speaker (list :protocol_version 1 :request_id id :type "capabilities" :features nil))
      (should-not (process-get speaker omnivox--control-capabilities-property))
      (should (eq (process-get speaker emacsvox-aural--delivery-readiness-process-property) 'failed))
      (should-not (process-get speaker omnivox--control-negotiation-timer-property)))))

(ert-deftest emacsvox-tts-control-lifetime-bounds-admission ()
  (emacsvox-test--with-control-requests
    (dotimes (_ omnivox--control-request-limit)
      (omnivox--send-control-request speaker '(:type "inventory") #'ignore))
    (should-error (omnivox--send-control-request speaker '(:type "inventory") #'ignore))
    (should (= (length writes) omnivox--control-request-limit))
    (omnivox--dispatch-control-response speaker '(:protocol_version 1 :request_id 1 :type "inventory"))
    (omnivox--send-control-request speaker '(:type "inventory") #'ignore)
    (should (= (hash-table-count (omnivox--pending-requests speaker)) omnivox--control-request-limit))))

(ert-deftest emacsvox-tts-control-lifetime-reentrant-retry-owns-new-deadline ()
  (emacsvox-test--with-control-requests
    (omnivox--send-control-request
     speaker '(:type "inventory")
     (lambda (_ response)
       (push response results)
       (omnivox--send-control-request speaker '(:type "inventory") #'ignore)))
    (let ((old (car timers)))
      (emacsvox-test--fire-control-timer old)
      (emacsvox-test--fire-control-timer old)
      (should (= (length results) 1))
      (should (= (length writes) 2))
      (should (= (hash-table-count (omnivox--pending-requests speaker)) 1))
      (should-not (memq (car timers) cancelled)))))

(ert-deftest emacsvox-tts-control-lifetime-synchronous-startup-reply ()
  (emacsvox-test--with-control-requests
    (cl-letf (((symbol-function 'tts-queue--send-typed)
               (lambda (process command &rest _)
                 (omnivox--dispatch-control-response
                  process (list :protocol_version 1
                                :request_id (plist-get (emacsvox-test--omnivox-decode-command command) :request_id)
                                :type "capabilities" :features nil)))))
      (omnivox--negotiate-process speaker))
    (should (eq (process-get speaker emacsvox-aural--delivery-readiness-process-property) 'ready))
    (should-not (process-get speaker omnivox--control-negotiation-timer-property))
    (should (zerop (hash-table-count (omnivox--pending-requests speaker))))
    (should (memq (car timers) cancelled))))

(ert-deftest emacsvox-tts-control-lifetime-deadline-before-write ()
  (emacsvox-test--with-control-requests
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_seconds _repeat function &rest arguments)
                 (let ((timer (timer-create)))
                   (apply function arguments)
                   (push timer timers) timer))))
      (omnivox--send-control-request speaker '(:type "inventory")
                                     (lambda (_ response) (push response results))))
    (should (= (length results) 1))
    (should-not writes)
    (should (memq (car timers) cancelled))
    (should (zerop (hash-table-count (omnivox--pending-requests speaker))))))

(ert-deftest emacsvox-tts-control-lifetime-library-keeps-its-own-wait ()
  (require 'omnivox-library)
  (emacsvox-test--with-control-requests
    (cl-letf (((symbol-function 'omnivox-library--wait)
               (lambda (&rest _)
                 (should-not timers)
                 (should (= (hash-table-count (omnivox--pending-requests speaker)) 1))
                 (error "Library operation timed out"))))
      (should-error (omnivox-library--control speaker '(:type "inventory"))))
    (should (zerop (hash-table-count (omnivox--pending-requests speaker))))))

(ert-deftest emacsvox-tts-control-lifetime-real-timer ()
  "A live, silent private pipe delivers one failure using the Emacs timer loop."
  (let ((process (make-pipe-process :name "control-real-deadline" :noquery t))
        (omnivox--control-request-timeout 0.01)
        (omnivox-control-last-error nil)
        results)
    (unwind-protect
        (cl-letf (((symbol-function 'tts-queue--send-typed) #'ignore))
          (omnivox--send-control-request process '(:type "inventory")
                                         (lambda (_ response) (push response results)))
          (let ((deadline (+ (float-time) 1)))
            (while (and (not results) (< (float-time) deadline))
              (accept-process-output nil 0.01)))
          (should (= (length results) 1))
          (should (process-live-p process))
          (should (equal (plist-get (car results) :code) "timeout"))
          (should (zerop (hash-table-count (omnivox--pending-requests process)))))
      (delete-process process))))

(ert-deftest emacsvox-tts-control-lifetime-original-sentinel-error-cleans-up ()
  (emacsvox-test--with-control-requests
    (set-process-sentinel speaker (lambda (&rest _) (error "Original sentinel failed")))
    (omnivox--send-control-request speaker '(:type "inventory")
                                   (lambda (_ response) (push response results)))
    (let ((sentinel (process-sentinel speaker)))
      ;; Mark the pipe dead without invoking Emacs's sentinel-error debugger.
      (set-process-sentinel speaker #'ignore)
      (delete-process speaker)
      (should-error (funcall sentinel speaker "closed")))
    (should (= (length results) 1))
    (should (zerop (hash-table-count (omnivox--pending-requests speaker))))
    (should (memq (car timers) cancelled))))

(ert-deftest emacsvox-tts-control-lifetime-navigation-stop-keeps-requests ()
  (emacsvox-test--with-control-requests
    (omnivox--send-control-request speaker '(:type "inventory")
                                   (lambda (_ response) (push response results)))
    (cl-letf (((symbol-function 'emacsvox-aural-delivery-send) #'ignore))
      (tts--interrupt-process speaker))
    (should-not results)
    (should (= (hash-table-count (omnivox--pending-requests speaker)) 1))
    (should-not cancelled)))

(ert-deftest emacsvox-tts-cleanup-rejects-empty-patterns-and-allows-removal ()
  "Match the reading menu and keep a way to remove a previously added entry."
  (let ((tts-cleanup-repeats (list "-")))
    (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "")))
      (should-error (call-interactively #'tts-add-cleanup-pattern) :type 'user-error))
    (should (equal tts-cleanup-repeats '("-")))
    (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) " ")))
      (call-interactively #'tts-add-cleanup-pattern))
    (should (equal tts-cleanup-repeats '(" " "-")))
    (push "" tts-cleanup-repeats)
    (let ((current-prefix-arg '(4)))
      (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "")))
        (call-interactively #'tts-add-cleanup-pattern)))
    (should (equal tts-cleanup-repeats '(" " "-")))))

(ert-deftest emacsvox-tts-stale-empty-repeat-cannot-break-later-speech ()
  "A bad entry must not stop the next valid pattern from taking effect."
  (let ((tts-cleanup-repeats '("" "-")))
    (dolist (mode '(all some none))
      (with-temp-buffer
        (insert "Ready ---")
        (tts-handle-repeating-patterns mode)
        (should (equal (string-trim (buffer-string))
                       (if (eq mode 'all) "Ready  aw 3 -" "Ready")))))))

(ert-deftest emacsvox-tts-repeat-cleanup-preserves-spoken-word-boundaries ()
  "Inspect the final queued text after repeat cleanup and chunking."
  (dolist (mode '(none some all))
    (dolist (case '(("18...25" "18 25" "18 aw 3 . 25")
                    ("one---two" "one two" "one aw 3 - two")
                    ("a. . . b" "a b" "a aw 3 . b")
                    ("one--two" "one--two" "one--two")))
      (ert-info ((format "%s %s" mode (car case)))
        (with-temp-buffer
          (let ((tts-punctuation-mode mode) (tts-cleanup-repeats '(". " "." "-"))
                (tts-stop-immediately nil) (tts-caps nil) (tts-handle-unicode nil)
                (emacsvox-pronounce-table nil) (emacsvox-use-icons nil)
                (tts-chunk-separator-syntax ".>)$\"") output)
            (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
                      ((symbol-function 'tts--protocol-dispatch) #'ignore)
                      ((symbol-function 'tts--protocol-queue-code) #'ignore)
                      ((symbol-function 'tts--protocol-queue-text)
                       (lambda (text) (push text output))))
              (tts--speak-transaction (car case)))
            (should (equal (apply #'concat (nreverse output))
                           (if (eq mode 'all) (nth 2 case) (cadr case))))))))))

(ert-deftest emacsvox-tts-default-preview-needs-its-own-speaker ()
  "A preview without a speech process cannot write or report success."
  (let ((tts-speaker-process nil)
        (tts-voice-preview-code-function (lambda (_) "sample-voice"))
        writes result)
    (cl-letf (((symbol-function 'tts--resolve-voice-preview-selector)
               (lambda (selector &optional _) selector))
              ((symbol-function 'tts-voice-reset-code) (lambda () "default"))
              ((symbol-function 'process-send-string)
               (lambda (process text) (push (list process text) writes))))
      (should-error
       (tts-default-voice-preview-sequence
        '((:text "test phrase" :selector (:kind exact :engine-id "outloud" :voice-id "paul")))
        (lambda (status) (setq result status)))
       :type 'user-error)
      (should-not result)
      (should-not writes))))

(ert-deftest emacsvox-tts-default-preview-stops-if-a-hook-replaces-the-speaker ()
  "Voice codes chosen before Stop must stay with the original adapter."
  (let* ((old (make-pipe-process :name "old-preview" :noquery t))
         (new (make-pipe-process :name "new-preview" :noquery t))
         (tts-speaker-process old)
         (tts-voice-preview-code-function (lambda (_) "old-voice"))
         (tts-stopped-hook (list (lambda (_) (setq tts-speaker-process new))))
         writes result)
    (unwind-protect
        (cl-letf (((symbol-function 'tts--resolve-voice-preview-selector)
                   (lambda (selector &optional _) selector))
                  ((symbol-function 'tts-voice-reset-code) (lambda () "default"))
                  ((symbol-function 'process-send-string)
                   (lambda (process text) (push (list process text) writes))))
          (should-error
           (tts-default-voice-preview-sequence
            '((:text "test phrase" :selector (:kind exact :engine-id "outloud" :voice-id "paul")))
            (lambda (status) (setq result status)))
           :type 'user-error)
          (should (eq tts-speaker-process new))
          (should-not result)
          (should (equal writes (list (list old "s\n")))))
      (delete-process old)
      (delete-process new))))

(provide 'emacsvox-tts-tests)
;;; emacsvox-tts-tests.el ends here
