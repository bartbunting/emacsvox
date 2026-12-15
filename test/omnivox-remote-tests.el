;;; omnivox-remote-tests.el --- Remote transport checks -*- lexical-binding: t; -*-

;;; Commentary:
;; Transport policy, filter composition, and lifecycle regression checks.
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tts-speak)
(require 'omnivox-voices)
(require 'voice-setup)

(ert-deftest omnivox-remote-engine-acknowledgement-rejects-mixed-live-pairs ()
  (require 'omnivox-library)
  (let* ((speaker (make-pipe-process :name "remote ack main" :noquery t))
         (notification (make-pipe-process :name "remote ack notification" :noquery t))
         (tts-speaker-process speaker) (tts-notify-process nil)
         (identity "11111111-1111-4111-8111-111111111111"))
    (unwind-protect
        (progn
          (process-put speaker 'omnivox-remote-managed t)
          (process-put speaker 'omnivox-engine-activation identity)
          (dolist (match '(nil t))
            (cl-letf (((symbol-function 'omnivox-library--control)
                       (lambda (process request)
                         (should (eq process notification))
                         (if (equal (plist-get request :type) "capabilities")
                             '(:type "capabilities" :features ["engine_configuration_v1"])
                           (list :type "engine_configuration_status_v1"
                                 :activation_id (if match identity "22222222-2222-4222-8222-222222222222"))))))
              (if match
                  (omnivox-remote--acknowledge-engines notification)
                (should-error (omnivox-remote--acknowledge-engines notification))
                (should-not (process-get notification 'omnivox-engine-activation)))))
          (should (equal identity (process-get notification 'omnivox-engine-activation)))
          (should-not (process-get notification omnivox--control-capabilities-property))
          (should (process-live-p speaker)))
      (delete-process speaker) (delete-process notification))))

(ert-deftest omnivox-remote-engine-old-host-keeps-negotiation-path ()
  (require 'omnivox-library)
  (let ((process (make-pipe-process :name "old remote host" :noquery t)))
    (unwind-protect
        (cl-letf (((symbol-function 'omnivox-library--control)
                   (lambda (_process command)
                     (should (equal command '(:type "capabilities")))
                     '(:type "capabilities" :features ["engine_inventory"]))))
          (omnivox-remote--acknowledge-engines process)
          (should-not (process-get process 'omnivox-engine-activation)))
      (delete-process process))))

(ert-deftest omnivox-remote-explicit-activation-retires-both-before-new-session ()
  (let* ((speaker (make-pipe-process :name "remote activation main" :noquery t))
         (notification (make-pipe-process :name "remote activation notification" :noquery t))
         (tts-speaker-process speaker) (tts-notify-process notification)
         (omnivox-remote--session "old") (omnivox-remote--retry-timer nil) retired)
    (unwind-protect
        (progn
          (dolist (process (list speaker notification)) (process-put process 'omnivox-remote-managed t))
          (cl-letf (((symbol-function 'tts--retire-process)
                     (lambda (process)
                       (should (equal omnivox-remote--session "old"))
                       (should omnivox-remote--connecting)
                       (push process retired))))
            (omnivox-remote--begin-activation))
          (should-not omnivox-remote--session)
          (should (equal retired (list notification speaker)))
          (cl-letf (((symbol-function 'omnivox-remote-enabled-p) (lambda () t))
                    ((symbol-function 'omnivox-remote--retry) (lambda () (setq retired 'recovery)))
                    ((symbol-function 'tts-initialize) (lambda () (ert-fail "Recovery selected a fresh session"))))
            (tts--recover-speaker))
          (should (eq retired 'recovery)))
      (delete-process speaker) (delete-process notification))))

(ert-deftest omnivox-remote-token-is-private-bounded-and-not-echoed ()
  (let ((omnivox-remote-token-file (make-temp-file "omnivox-token-"))
        (secret (make-string 64 ?a)))
    (unwind-protect
        (progn
          (with-temp-file omnivox-remote-token-file (insert secret "\n"))
          (should (equal (omnivox-remote--token) secret))
          (unless (eq system-type 'windows-nt)
            (set-file-modes omnivox-remote-token-file #o644)
            (should-error (omnivox-remote--token))
            (set-file-modes omnivox-remote-token-file #o600))
          (with-temp-file omnivox-remote-token-file (insert secret "\nextra"))
          (let ((error (should-error (omnivox-remote--token))))
            (should-not (string-match-p secret (error-message-string error)))))
      (delete-file omnivox-remote-token-file))))

(ert-deftest omnivox-remote-resources-require-bundled-safe-identifiers ()
  (let* ((tts-program "omnivox")
         (omnivox-remote-host "127.0.0.1")
         (emacsvox-sounds-dir (make-temp-file "omnivox-sounds-" t))
         (icon (expand-file-name "button.ogg" emacsvox-sounds-dir))
         (outside (make-temp-file "omnivox-outside-")))
    (unwind-protect
        (progn
          (with-temp-file icon (insert "fixture"))
          (should (equal (omnivox-remote-resource icon) "omnivox-icon:button.ogg"))
          (should-error (omnivox-remote-resource outside))
          (unless (eq system-type 'windows-nt)
            (make-symbolic-link outside (expand-file-name "escape.ogg" emacsvox-sounds-dir))
            (should-error
             (omnivox-remote-resource (expand-file-name "escape.ogg" emacsvox-sounds-dir))))
          (let ((omnivox-remote-host nil))
            (should (equal (omnivox-remote-resource outside) outside))))
      (delete-directory emacsvox-sounds-dir t)
      (delete-file outside))))

(ert-deftest omnivox-remote-pongs-survive-composed-control-and-tracked-filters ()
  (let ((process (make-pipe-process :name "remote-filter-test" :noquery t)))
    (unwind-protect
        (progn
          (set-process-filter process #'omnivox-remote--filter)
          (tts--ensure-tracked-process-filter process)
          (omnivox--install-control-filter process)
          (funcall (process-filter process) process "OMNIVOX-REMOTE po")
          (should-not (process-get process 'omnivox-remote-pong))
          (funcall (process-filter process) process "ng\n")
          (should (numberp (process-get process 'omnivox-remote-pong))))
      (delete-process process))))

(ert-deftest omnivox-remote-intentional-retirement-does-not-reconnect ()
  (let ((process (make-pipe-process :name "remote-retire-test" :noquery t))
        handled)
    (process-put process 'omnivox-remote-managed t)
    (process-put process tts--speech-process-retiring-property t)
    (delete-process process)
    (cl-letf (((symbol-function 'tts--speech-process-sentinel)
               (lambda (&rest _) (setq handled t)))
              ((symbol-function 'omnivox-remote--schedule-retry)
               (lambda () (ert-fail "intentional retirement scheduled a reconnect"))))
      (omnivox-remote--sentinel process "closed\n"))
    (should handled)))

(ert-deftest omnivox-remote-disconnect-cleans-both-lanes-after-hook-error ()
  "Disconnect retires both lanes and their heartbeats despite a bad observer."
  (let* ((speaker (make-pipe-process :name "remote-disconnect-main" :noquery t))
         (notifier (make-pipe-process :name "remote-disconnect-notify" :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process notifier)
         (omnivox-remote--session "test-session")
         (omnivox-remote--suspended nil)
         (omnivox-remote--retry-timer nil)
         stopped
         (tts-stopped-hook
          (list (lambda (_) (error "observer broke"))
                (lambda (owner) (push owner stopped)))))
    (unwind-protect
        (progn
          (dolist (process (list speaker notifier))
            (process-put process 'omnivox-remote-managed t)
            (process-put process 'omnivox-remote-heartbeat
                         (run-at-time 3600 nil #'ignore))
            (set-process-sentinel process #'omnivox-remote--sentinel))
          (cl-letf (((symbol-function 'emacsvox-aural-delivery-send) #'ignore)
                    ((symbol-function 'omnivox-remote--schedule-retry)
                     (lambda () (ert-fail "Disconnect scheduled reconnect"))))
            (omnivox-remote-disconnect))
          (should omnivox-remote--suspended)
          (should-not omnivox-remote--session)
          (should (equal (nreverse stopped) (list speaker notifier)))
          (dolist (process (list speaker notifier))
            (should-not (process-live-p process))
            (should-not (process-get process 'omnivox-remote-heartbeat))))
      (dolist (process (list speaker notifier))
        (when-let* ((timer (process-get process 'omnivox-remote-heartbeat)))
          (cancel-timer timer))
        (when (process-live-p process) (delete-process process))))))

(defmacro omnivox-remote-tests--with-partial-startup (&rest body)
  "Run BODY with a failed first notifier connection and controlled retry."
  (declare (indent 0) (debug t))
  `(let* ((speaker (make-pipe-process :name "remote-start-main" :noquery t))
          (notifier (make-pipe-process :name "remote-start-notify" :noquery t))
          (tts-speaker-process nil) (tts-notify-process nil)
          (tts-program "omnivox") (tts-notification-device nil)
          (tts-stopped-hook nil)
          (omnivox-default-voice-id "")
          (omnivox-remote-host "127.0.0.1")
          (omnivox-remote-auto-reconnect t)
          (omnivox-remote--suspended nil)
          (omnivox-remote--connecting nil)
          (omnivox-remote--session "test-session")
          (omnivox-remote--retry-timer nil)
          (omnivox-remote--retry-delay 1)
          (omnivox-remote--last-error nil)
          (notify-attempts 0)
          (run-at-time-function (symbol-function 'run-at-time))
          starts configured negotiated synchronized timers)
     (unwind-protect
         (cl-letf
             (;; The local recovery case must not probe or start a real
              ;; voice-library service before creating the mocked workers.
              ((symbol-function 'omnivox-library--prepare-engines) #'ignore)
              ((symbol-function 'tts-make-process)
               (lambda (name)
                 (push name starts)
                 (if (equal name "Speaker") speaker
                   (if (= 1 (cl-incf notify-attempts))
                       (error "notification handshake failed")
                     notifier))))
              ((symbol-function 'voice-setup)
               (lambda () (push tts-speaker-process configured)))
              ((symbol-function 'omnivox--negotiate-process)
               (lambda (process) (push process negotiated)))
              ((symbol-function 'tts--protocol-sync)
               (lambda () (push tts-speaker-process synchronized)))
              ((symbol-function 'emacsvox-aural-delivery-send) #'ignore)
              ((symbol-function 'run-at-time)
               (lambda (seconds repeat function &rest arguments)
                 (if (eq function #'omnivox-remote--retry)
                     (let ((timer (timer-create)))
                       (timer-set-function timer function arguments)
                       (push timer timers)
                       timer)
                   (apply run-at-time-function seconds repeat function arguments)))))
           (process-put speaker 'omnivox-remote-managed t)
           (process-put notifier 'omnivox-remote-managed t)
           ,@body)
       (dolist (timer timers) (cancel-timer timer))
       (delete-process speaker)
       (delete-process notifier))))

(ert-deftest omnivox-remote-partial-startup-retries-only-missing-lane ()
  "Ordinary startup recovers its notifier without replacing working main speech."
  (omnivox-remote-tests--with-partial-startup
    (tts-initialize)
    (should (eq tts-speaker-process speaker))
    (should-not tts-notify-process)
    (should (timerp omnivox-remote--retry-timer))
    (should (equal omnivox-remote--last-error "notification handshake failed"))
    (omnivox-remote--schedule-retry)
    (should (= 1 (length timers)))
    ;; Speaking the warning can sync the main worker.  Check the retry
    ;; separately so it must sync exactly the replacement notifier.
    (should (cl-every (lambda (worker) (eq worker speaker)) synchronized))
    (setq synchronized nil)
    (funcall (timer--function omnivox-remote--retry-timer))
    (should (eq tts-speaker-process speaker))
    (should (eq tts-notify-process notifier))
    (should (equal (nreverse starts) '("Speaker" "Notify" "Notify")))
    (should (equal configured (list speaker)))
    (should (equal negotiated (list notifier)))
    (should (equal synchronized (list notifier)))
    (should-not omnivox-remote--retry-timer)
    (should-not omnivox-remote--last-error)
    (should (= 1 omnivox-remote--retry-delay))))

(ert-deftest omnivox-remote-protects-notification-errors-through-retry ()
  "Keep protected file details out of the warning and the later status."
  (omnivox-remote-tests--with-partial-startup
    (let ((secret (propertize "MangoSample" 'secret t))
          (reason "Opening configuration") warning)
      (cl-letf (((symbol-function 'tts-notify-initialize)
                 (lambda () (signal 'file-error (list reason secret))))
                ((symbol-function 'message)
                 (lambda (control &rest args)
                   (let ((text (apply #'format-message control args)))
                     (when (string-prefix-p "Notification speech" text)
                       (setq warning text))
                     text))))
        (omnivox-remote-connect)
        (should (eq tts-speaker-process speaker))
        (should (string-search "Opening configuration" warning))
        (should-not (string-search "MangoSample" warning))
        (should (string-search "hidden password" (omnivox-remote-status)))
        (setq reason "Retry failed")
        (funcall (timer--function omnivox-remote--retry-timer))
        (let ((status (omnivox-remote-status)))
          (should (string-search reason status))
          (should-not (string-search "MangoSample" status))
          (should-not (string-search "MangoSample" omnivox-remote--last-error)))))))

(ert-deftest omnivox-remote-protects-frame-errors-through-retry ()
  "A frame with failed workers can report an error without private text."
  (let* ((frame (selected-frame))
         (previous (frame-parameter frame 'omnivox-remote-connection))
         (omnivox-remote-auto-reconnect nil)
         (file (expand-file-name "unused-token" temporary-file-directory))
         (owner (make-omnivox-remote--frame
                 :frame frame :host "127.0.0.1" :port 6417 :token-file file
                 :endpoint (emacsvox-frame-speech--create :frame frame)))
         (secret (propertize "MangoSample" 'secret t))
         (reason "Opening configuration"))
    (unwind-protect
        (cl-letf (((symbol-function 'omnivox-remote--frame-open)
                   (lambda (_) (signal 'file-error (list reason secret)))))
          (set-frame-parameter frame 'omnivox-remote-connection owner)
          (let ((err (should-error (omnivox-remote-connect-frame "127.0.0.1" 6417 file)
                                   :type 'file-error)))
            (should (eq secret (caddr err))))
          (should (string-search "hidden password" (omnivox-remote-frame-status)))
          (setq reason "Frame retry failed")
          (omnivox-remote--frame-retry owner)
          (let ((status (omnivox-remote-frame-status)))
            (should (string-search reason status))
            (should-not (string-search "MangoSample" status))
            (should-not (string-search "MangoSample" (omnivox-remote--frame-error owner)))))
      (set-frame-parameter frame 'omnivox-remote-connection previous))))

(ert-deftest omnivox-remote-status-follows-the-current-connection ()
  "Manual recovery clears a stale error and records later startup failures."
  (omnivox-remote-tests--with-partial-startup
    (cl-letf (((symbol-function 'tts-make-process) (lambda (_) (error "Initial retry failed"))))
      (omnivox-remote--retry))
    ;; Speaking a status with no workers would itself retry the connection.
    (let ((inhibit-message t))
      (should (string-search "Initial retry failed" (omnivox-remote-status))))
    (setq notify-attempts 1)
    (call-interactively #'omnivox-remote-connect)
    (should (and (process-live-p tts-speaker-process) (process-live-p tts-notify-process)))
    (should-not (string-search "Initial retry failed" (omnivox-remote-status)))
    (let ((secret (propertize "MangoSample" 'secret t)))
      (cl-letf (((symbol-function 'tts-make-process)
                 (lambda (_) (signal 'file-error (list "New attempt failed" secret)))))
        (should-error (call-interactively #'omnivox-remote-connect) :type 'file-error))
      (let* ((inhibit-message t)
             (status (omnivox-remote-status)))
        (should (string-search "New attempt failed" status))
        (should-not (string-search "MangoSample" status))))))

(ert-deftest omnivox-remote-partial-startup-respects-recovery-settings ()
  "Partial startup cannot schedule remote recovery when it is disabled."
  (dolist (setting '(local no-auto suspended no-notifier))
    (omnivox-remote-tests--with-partial-startup
      (pcase setting
        ('local (setq omnivox-remote-host nil))
        ('no-auto (setq omnivox-remote-auto-reconnect nil))
        ('suspended (setq omnivox-remote--suspended t))
        ('no-notifier (setq tts-notification-device "")))
      (tts-initialize)
      (should (eq tts-speaker-process speaker))
      (should-not omnivox-remote--retry-timer)
      (should-not timers)
      (should (= notify-attempts (if (eq setting 'no-notifier) 0 1))))))

(ert-deftest omnivox-remote-disconnect-cancels-partial-startup-retry ()
  "Explicit disconnect suspends even a retry callback already dispatched."
  (omnivox-remote-tests--with-partial-startup
    (tts-initialize)
    (let ((retry omnivox-remote--retry-timer))
      (should (timerp retry))
      (omnivox-remote-disconnect)
      (should omnivox-remote--suspended)
      (should-not omnivox-remote--retry-timer)
      (should-not (process-live-p speaker))
      (funcall (timer--function retry))
      (should (= 1 notify-attempts))
      (should (equal (mapcar #'timer--function timers) '(omnivox-remote--retry))))))

(ert-deftest omnivox-remote-voice-discovery-uses-workstation-inventory ()
  (let ((tts-program "omnivox")
        (omnivox-remote-host "127.0.0.1")
        (tts-speaker-process (make-pipe-process :name "remote-inventory-test" :noquery t)))
    (unwind-protect
        (progn
          (process-put tts-speaker-process omnivox--control-inventory-property
                       '(:engines [(:id "dectalk" :voices
                                   [(:id (:voice_id "paul") :display_name "Paul"
                                     :language "en-US" :quality "compact")])]))
          (cl-letf (((symbol-function 'omnivox--server-program)
                     (lambda () (ert-fail "remote discovery launched a local executable"))))
            (should (equal (omnivox-query-voices) '(("paul" "Paul" "en-US" "compact"))))))
      (delete-process tts-speaker-process))))

(provide 'omnivox-remote-tests)
;;; omnivox-remote-tests.el ends here
