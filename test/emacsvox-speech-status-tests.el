;;; emacsvox-speech-status-tests.el --- Local speech status checks -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tts-speak)
(require 'omnivox-voices)
(require 'emacsvox-speech-status)

(defun emacsvox-speech-status-test--reply (voice)
  "Return an ordinary speech status reply reporting VOICE."
  (let ((settings '(:channel "left" :punctuation "most" :rate 0.6 :profile "code"
                    :dictionaries_enabled t :application "emacs" :language "en-au"
                    :dictionaries ((:application "emacs" :language "en")
                                   (:application nil :language nil)))))
    (list :type "speech_diagnostics_v1" :server_version "1.20.0"
          :executable "/opt/omnivox/bin/omnivox" :audio_backend "pulse"
          :preferred_engine_id "clarus" :current settings
          :device '(:selection (:mode "system_default") :connected "pulse:sink")
          :recent (list (list :kind "timeline" :engine_id "clarus" :voice_id voice
                              :dispatch_id 81 :logical_voice_id "reading"
                              :selection '(:reason "language_tier" :tier_index 0)
                              :first_failure '(:engine_id "clarus" :cause "text_unsupported"
                                               :message "private engine error")
                              :text "private words"
                              :settings (plist-put (copy-sequence settings) :dictionaries
                                                   '((:application "emacs" :language "en"
                                                      :words "private replacement"))))
                        '(:kind "letter" :engine_id "espeak" :voice_id "en"
                          :settings (:dictionaries_enabled nil))))))

(defmacro emacsvox-speech-status-test--with-workers (&rest body)
  "Run BODY in an ordinary source with two fake workers and captured requests."
  (declare (indent 0))
  `(save-window-excursion
     (with-temp-buffer
       (let* ((main (make-pipe-process :name "status main" :noquery t))
              (notify (make-pipe-process :name "status notification" :noquery t))
              (tts-speaker-process main) (tts-notify-process notify)
              (tts-program "omnivox") (tts-notification-device "default")
              (emacsvox-aural-ui--inhibit-opening-feedback t)
              (omnivox-last-realized-routes (make-hash-table :test #'equal))
              (source (current-buffer)) requests report)
         (unwind-protect
             (cl-letf (((symbol-function 'omnivox--send-control-request)
                        (lambda (process request callback &optional timeout)
                          (should (and (numberp timeout) (<= 1 timeout 5)))
                          (push (list process request callback) requests))))
               (dolist (worker (list main notify))
                 (process-put worker 'omnivox--control-capabilities
                              '(:features ("speech_diagnostics_v1" "punctuation_most_v1"
                                           "audio_device_selection_v1"))))
               (setq-local tts-punctuation-mode-override 'most
                           emacsvox-reading-language "fr")
               (insert "private source contents")
               ,@body)
           (when (buffer-live-p report) (kill-buffer report))
           (dolist (process (list main notify))
             (when (process-live-p process) (delete-process process))))))))

(ert-deftest emacsvox-speech-status-compares-workers-without-leaking-source-or-errors ()
  (emacsvox-speech-status-test--with-workers
    (setq report (emacsvox-speech-status))
    (should (eq source emacsvox-aural-ui-source-buffer))
    (should buffer-read-only)
    (should (string-match-p "Punctuation most, buffer override" (buffer-string)))
    (should (string-match-p "Reading language +fr" (buffer-string)))
    (should (= 2 (length requests)))
    (dolist (entry requests)
      (should (equal (cadr entry) '(:type "speech_diagnostics_v1"))))
    (let ((main-callback (caddr (assq main requests)))
          (notification-callback (caddr (assq notify requests))))
      (funcall notification-callback notify '(:type "error" :message "private timeout"))
      (funcall main-callback main (emacsvox-speech-status-test--reply "zh-cn:adult-male-2")))
    (should (string-match-p "Notification +Status +Worker did not return" (buffer-string)))
    (should (string-match-p "Main +Last speech +clarus, zh-cn:adult-male-2" (buffer-string)))
    (should (string-match-p "Language match.*voice could not read" (buffer-string)))
    (should (string-match-p "Speech source +Structured speech. Named voice reading. Dispatch 81" (buffer-string)))
    (should (string-match-p "Dictionaries used +emacs en\n" (buffer-string)))
    (should (string-match-p "Eligible dictionaries +emacs en. Global" (buffer-string)))
    (should (string-match-p "Earlier speech 1.*Bypassed for character" (buffer-string)))
    (should (equal (cadar requests) '(:type "audio_devices_v1")))
    (should (emacsvox-aural-ui-goto-row '("Main" . "Why this voice")))
    (funcall (caddar requests) main
             '(:type "audio_devices_v1" :devices ((:id "pulse:sink" :name "Headset"))))
    (should (equal (tabulated-list-get-id) '("Main" . "Why this voice")))
    (should (string-match-p "System default, Headset" (buffer-string)))
    (should (string-match-p "Left channel. PulseAudio" (buffer-string)))
    (should-not (string-match-p "private" (buffer-string)))))

(ert-deftest emacsvox-speech-status-speaks-the-row-and-keeps-focus-on-refresh ()
  (emacsvox-speech-status-test--with-workers
    (setq report (emacsvox-speech-status))
    (funcall (caddr (assq main requests)) main (emacsvox-speech-status-test--reply "original"))
    (should (emacsvox-aural-ui-goto-row '("Main" . "Last speech")))
    (let (spoken)
      (cl-letf (((symbol-function 'emacsvox-aural-ui-speak)
                 (lambda (text) (setq spoken text))))
        (call-interactively (key-binding (kbd "<down>")))
        (should (string-match-p "Main. Why this voice. Language match" spoken))
        (setq spoken nil)
        (call-interactively (key-binding (kbd "SPC")))
        (should (string-match-p "Main. Why this voice. Language match" spoken))))
    (emacsvox-aural-ui-goto-tabulated-column 2)
    (call-interactively (key-binding (kbd "g")))
    (should-not (string-match-p "original" (buffer-string)))
    (should (equal (tabulated-list-get-id) '("Main" . "Why this voice")))
    (funcall (caddr (assq notify requests)) notify (emacsvox-speech-status-test--reply "notification"))
    (funcall (caddr (assq main requests)) main (emacsvox-speech-status-test--reply "updated"))
    (should (equal (tabulated-list-get-id) '("Main" . "Why this voice")))
    (should (= 2 (emacsvox-aural-ui-tabulated-column-index)))
    (should (string-match-p "clarus, updated" (buffer-string)))))

(ert-deftest emacsvox-speech-status-respects-old-remote-and-shared-workers ()
  (emacsvox-speech-status-test--with-workers
    (process-put main 'omnivox--control-capabilities '(:server_version "1.19.0"))
    (process-put notify 'omnivox-remote-managed t)
    (puthash "one" (list :process main :time '(1 0) :engine-id "klatter" :voice-id "en-us")
             omnivox-last-realized-routes)
    (puthash "two" (list :process notify :time '(2 0) :engine-id "remote" :voice-id "other")
             omnivox-last-realized-routes)
    (setq report (emacsvox-speech-status))
    (should-not requests)
    (should (string-match-p "using some, server lacks most" (buffer-string)))
    (should (string-match-p "Main +Last observed voice +klatter, en-us" (buffer-string)))
    (should (string-match-p "Notification +Status +Remote speech" (buffer-string)))
    (should (string-match-p "Omnivox 1.19.0. Executable path unavailable" (buffer-string)))
    (setq tts-notify-process main)
    (emacsvox-speech-status--refresh)
    (should (string-match-p "share the main worker" (buffer-string)))
    (should-not requests)
    (setq tts-notify-process nil tts-speaker-process nil)
    (emacsvox-speech-status--refresh)
    (should (string-match-p "No live worker" (buffer-string)))
    (should-not requests)))

(ert-deftest emacsvox-speech-status-matches-retained-voice-by-name-and-generation ()
  (emacsvox-speech-status-test--with-workers
    (process-put main 'omnivox--control-capabilities '(:server_version "1.20.0"))
    (process-put main 'tts--speech-process-generation 43)
    (dolist (record `(("right" ,main 43 1) ("replaced" ,main 42 2) ("other" ,notify 43 3)))
      (pcase-let ((`(,voice ,process ,generation ,stamp) record))
        (puthash voice (list :process-name (process-name process) :process-generation generation
                            :time (list stamp 0) :engine-id "espeak" :voice-id voice)
                 omnivox-last-realized-routes)))
    (setq report (emacsvox-speech-status))
    (should (string-match-p "Main +Last observed voice +espeak, right" (buffer-string)))
    (process-put main 'tts--speech-process-generation 44)
    (emacsvox-speech-status--refresh)
    (should (string-match-p "Main +Last observed voice +No playback observation" (buffer-string)))))

(ert-deftest emacsvox-speech-status-checks-the-original-frame-when-a-reply-arrives ()
  (require 'emacsvox-frame-speech)
  (emacsvox-speech-status-test--with-workers
    (let ((frame (selected-frame)))
      (should-not (emacsvox-frame-speech-endpoint frame))
      (unwind-protect
          (let ((owner (emacsvox-frame-speech-attach frame notify nil "omnivox")))
            (setq report (emacsvox-frame-speech-call owner #'emacsvox-speech-status))
            (should (= (length requests) 1))
            (should (eq tts-speaker-process main))
            (funcall (caddr (car requests)) notify (emacsvox-speech-status-test--reply "frame"))
            (should (string-match-p "Main +Last speech +clarus, frame" (buffer-string)))
            (emacsvox-frame-speech-detach frame)
            (funcall (caddr (car requests)) notify '(:type "audio_devices_v1"))
            (should (string-match-p "Worker changed or closed" (buffer-string))))
        (emacsvox-frame-speech-detach frame)))))

(ert-deftest emacsvox-speech-status-discards-late-replies-and-replaced-workers ()
  (emacsvox-speech-status-test--with-workers
    (setq report (emacsvox-speech-status))
    (let ((stale (caddr (assq main requests))))
      (with-current-buffer source (setq-local emacsvox-reading-language "ja"))
      (emacsvox-speech-status--refresh)
      (should (string-match-p "Reading language +ja" (buffer-string)))
      (funcall stale main (emacsvox-speech-status-test--reply "stale"))
      (should-not (string-match-p "stale" (buffer-string)))
      (let ((callback (caddr (assq main requests))))
        (setq tts-speaker-process notify)
        (funcall callback main (emacsvox-speech-status-test--reply "wrong-worker"))
        (should (string-match-p "Worker changed or closed" (buffer-string)))
        (should-not (string-match-p "wrong-worker" (buffer-string))))
      (kill-buffer report)
      (funcall (caddr (assq notify requests)) notify (emacsvox-speech-status-test--reply "late"))
      (should (= 4 (length requests))))))

(ert-deftest emacsvox-speech-status-bounds-and-validates-replies ()
  (emacsvox-speech-status-test--with-workers
    (setq report (emacsvox-speech-status))
    (let ((reply (emacsvox-speech-status-test--reply "voice\nprivate extra row")))
      (setf (plist-get reply :executable) (make-string 4097 ?x)
            (plist-get reply :current) (plist-put (copy-sequence (plist-get reply :current)) :channel "both")
            (plist-get reply :history_incomplete) t
            (plist-get reply :audio_backend) "null"
            (plist-get reply :device) nil)
      (funcall (caddr (assq main requests)) main reply)
      (should (string-match-p "voice not reported" (buffer-string)))
      (should (string-match-p "start was missed" (buffer-string)))
      (should (string-match-p "Both channels. Null output consumes audio silently" (buffer-string)))
      (should-not (string-match-p "private\\|xxx" (buffer-string)))
      (setf (plist-get reply :recent) (make-list 5 (car (plist-get reply :recent))))
      (funcall (caddr (assq notify requests)) notify reply)
      (should (string-match-p "Invalid speech status" (buffer-string))))))

(provide 'emacsvox-speech-status-tests)
;;; emacsvox-speech-status-tests.el ends here
