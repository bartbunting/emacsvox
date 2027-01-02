;;; emacsvox-message-tests.el --- Message advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated message advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defconst emacsvox-test--message-direct-advice
  '((momentary-string-display :around
     emacsvox--advice-momentary-string-display-around)
    (minibuffer-message :around
     emacsvox--advice-minibuffer-message-around)
    (set-minibuffer-message :around
     emacsvox--advice-set-minibuffer-message-around)
    (message :around emacsvox--advice-message-around)
    (display-message-or-buffer :around
     emacsvox--advice-display-message-or-buffer-around))
  "Message functions using individually defined native advice.")

(ert-deftest emacsvox-message-advice-is-directly-registered ()
  "Migrated message advice uses native advice directly."
  (dolist (entry emacsvox-test--message-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-message-background-command-confirms-a-live-job ()
  "Announce the job once without changing its output mode or sentinel."
  (skip-unless (and (executable-find "sh") (executable-find "sleep")))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (dolist (case '((async-shell-command nil t) (shell-command t nil)))
      (pcase-let* ((`(,cmd ,display ,speak) case)
                   (shell-command-buffer-name-async
                    (generate-new-buffer-name " *background test*"))
                   (default-directory temporary-file-directory)
                   (shell-file-name (executable-find "sh"))
                   (async-shell-command-display-buffer display)
                   (async-shell-command-mode #'fundamental-mode)
                   (emacsvox-speak-messages speak)
                   (inhibit-message nil)
                   (emacsvox-use-icons t))
        (unwind-protect
            (cl-letf (((symbol-function 'read-shell-command)
                       (lambda (&rest _)
                         (if display "exec sleep 5 &" "exec sleep 5"))))
              (let* ((out (emacsvox-test--command-output cmd))
                     (job (get-buffer-process shell-command-buffer-name-async))
                     (plans (cadr out)))
                (should (process-live-p job))
                (should (eq #'shell-command-sentinel (process-sentinel job)))
                (with-current-buffer (process-buffer job)
                  (should (eq major-mode 'fundamental-mode)))
                (should (= 1 (length plans)))
                (should (equal '(operation-started)
                               (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                          :events)))
                (should (string-search "progress" (car out)))
                (should-not (string-search "sleep" (car out)))
                (should (eq speak
                            (and (string-search "Asynchronous shell command started"
                                                (car out)) t)))))
          (when-let* ((buffer (get-buffer shell-command-buffer-name-async)))
            (when-let* ((job (get-buffer-process buffer)))
              (set-process-sentinel job #'ignore)
              (delete-process job))
            (kill-buffer buffer)))))))

(ert-deftest emacsvox-message-background-command-no-job-no-cue ()
  "A failed or cancelled start must leave the launch cue alone."
  (let ((ems--interactive-fn-name 'async-shell-command)
        (output (generate-new-buffer " *failed shell*"))
        started)
    (unwind-protect
        (cl-letf (((symbol-function 'start-process-shell-command)
                   (lambda (&rest _) (signal 'file-error '("Cannot start test shell"))))
                  ((symbol-function 'emacsvox--report-process-start)
                   (lambda (&rest _) (setq started t))))
          (should-error (async-shell-command "printf hello" output) :type 'file-error)
          (should (eq 'cancelled
                      (emacsvox--advice-shell-command-around
                       (lambda (&rest _) 'cancelled) "printf hello &")))
          (should-not started))
      (kill-buffer output))))

(ert-deftest emacsvox-message-graphical-questions-skip-restored-status ()
  "Read save questions but leave the previous compilation result alone."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (let ((y-or-n-p-use-read-key t)
        (use-dialog-box nil)
        (inhibit-message nil)
        (emacsvox-last-message nil)
        (emacsvox-speak-messages t))
    (dolist (files '(nil ("Orchard")))
      (let ((emacsvox-speak-messages nil))
        (message "Previous compilation finished"))
      (let* ((unread-command-events (when files (list ?n)))
             (out (emacsvox-test--command-output
                   (lambda ()
                     (interactive)
                     (should (zerop (map-y-or-n-p "Save %s? " #'ignore files))))))
             (wire (car out)))
        (should (equal (current-message) "Previous compilation finished"))
        (should-not (string-search "Previous compilation" wire))
        (when files (should (string-search "Orchard" wire)))))))

(ert-deftest emacsvox-message-advice-calls-original-once ()
  "A new message calls once, preserves its result, and emits ordered feedback."
  (let ((emacsvox-last-message nil)
        (emacsvox-speak-messages t)
        (ems--message-filter "\\`never-match\\'")
        (minibuffer-message-overlay nil)
        (inhibit-message nil)
        (tts-punctuation-mode 'all)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'current-message)
               (lambda () "  Hello world  "))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest args)
                 (push (list text (plist-get args :module)
                             (plist-get args :lane) (plist-get args :occasion)
                             (mapcar #'emacsvox-aural-compatibility-action-value
                                     (plist-get args :compatibility-actions)))
                       events))))
      (should
       (eq
        (emacsvox--advice-message-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push (list 'original arguments) events)
           'message-result)
         "Hello %s" "world")
        'message-result)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original ("Hello %s" "world"))
        ("Hello world" core notification notification (key)))))
    (should (equal emacsvox-last-message "Hello world"))))

(ert-deftest emacsvox-message-advice-throttles-duplicates ()
  "A duplicate message preserves the original call without repeated feedback."
  (dolist (previous '("Repeated" "Repeated " " \tRepeated\n"))
    (let ((emacsvox-last-message previous)
          (emacsvox-speak-messages t)
          (ems--message-filter "\\`never-match\\'")
          (minibuffer-message-overlay nil)
          (inhibit-message nil)
          (calls 0)
          feedback)
      (cl-letf (((symbol-function 'current-message)
                 (lambda () "Repeated"))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (setq feedback t))))
        (should
         (eq
          (emacsvox--advice-minibuffer-message-around
           (lambda (&rest _)
             (cl-incf calls)
             'message-result)
           "Repeated")
          'message-result)))
      (should (= calls 1))
      (should-not feedback))))

(ert-deftest emacsvox-message-advice-honors-suppression ()
  "Inhibited message speech calls the original without inspecting output."
  (let ((emacsvox-speak-messages t)
        (minibuffer-message-overlay nil)
        (inhibit-message t)
        (calls 0)
        inspected)
    (cl-letf (((symbol-function 'current-message)
               (lambda () (setq inspected t)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (setq inspected t))))
      (should
       (eq
        (emacsvox--advice-set-minibuffer-message-around
         (lambda (&rest _)
           (cl-incf calls)
           'message-result)
         "Quiet")
        'message-result)))
    (should (= calls 1))
    (should-not inspected)))

(ert-deftest emacsvox-message-pending-prefix-belongs-to-its-frame ()
  "Only the complete echo of a pending prefix belongs on the attached worker."
  (let* ((frame (selected-frame))
         (worker (make-pipe-process :name "prefix speech" :noquery t))
         (keys (kbd "C-e"))
         (overriding-local-map (make-sparse-keymap))
         (emacsvox-speak-messages t) (inhibit-message nil)
         (emacsvox-last-message nil) heard)
    (unwind-protect
        (progn
          (define-key overriding-local-map keys (make-sparse-keymap))
          (cl-letf (((symbol-function 'this-single-command-keys) (lambda () keys))
                    ((symbol-function 'emacsvox--announce-message)
                     (lambda (text &optional _)
                       (setq emacsvox-last-message text)
                       (push (list text (emacsvox-frame-speech--origin)) heard))))
            (let ((echo (help--append-keystrokes-help "C-e-")))
              (set-minibuffer-message echo)
              (should-not heard)
              (let ((endpoint (emacsvox-frame-speech-attach frame worker)))
                (set-minibuffer-message "C-e")
                (set-minibuffer-message "Unrelated message")
                (set-minibuffer-message "C-e- (another message)")
                (let ((emacsvox-speak-messages nil)) (set-minibuffer-message echo))
                (let ((inhibit-message t)) (set-minibuffer-message echo))
                (let ((emacsvox-frame-speech--command-owner 'desktop))
                  (set-minibuffer-message echo))
                (should-not heard)
                (should-not (set-minibuffer-message echo))
                (set-minibuffer-message echo)
                (should (equal heard (list (list echo endpoint))))
                (setq emacsvox-last-message nil heard nil)
                (set-minibuffer-message "C-e-")
                (should (equal heard (list (list "C-e-" endpoint))))
                (setq keys (kbd "a") heard nil)
                (set-minibuffer-message "a-")
                (should-not heard)))))
      (emacsvox-frame-speech-detach frame)
      (delete-process worker))))

(ert-deftest emacsvox-message-waits-for-its-notification-lane ()
  "A message displayed during registration can be announced normally later."
  (require 'omnivox-voices)
  (let* ((main (make-pipe-process :name "message-main" :noquery t))
         (notify (make-pipe-process :name "message-notify" :noquery t))
         (tts-speaker-process main) (tts-notify-process notify)
         (tts-notification-device "default") (tts-punctuation-mode 'all)
         (omnivox-initial-routing-ready-hook nil)
         (omnivox-logical-voice-registration nil)
         (emacsvox-speak-messages t) (inhibit-message nil)
         (emacsvox-last-message nil) events)
    (unwind-protect
        (cl-letf (((symbol-function 'current-message) (lambda () "Starting"))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text events))))
          (cl-flet ((show () (emacsvox--advice-message-around #'identity "Starting"))
                    (ack (lane)
                      (omnivox--accept-registration-response
                       lane '(:type "logical_voices_registered") 1 '(:definitions []))))
            (let ((tts--initializing t) (tts-speaker-process nil) (tts-notify-process nil))
              (should (equal (show) "Starting"))
              (should-not events))
            (process-put main omnivox--control-capabilities-property
                         '(:features ("logical_voice_registration")))
            (ack main)
            (emacsvox-aural-set-delivery-readiness notify 'pending)
            (should (equal (show) "Starting"))
            (process-put notify omnivox--control-capabilities-property
                         '(:features ("logical_voice_registration")))
            (emacsvox-aural-set-delivery-readiness notify 'ready)
            (should (equal (show) "Starting"))
            (should-not events)
            (should-not emacsvox-last-message)
            ;; Without a separate notifier the same message can use ready main speech.
            (let ((tts-notify-process nil) (emacsvox-last-message nil))
              (show)
              (should (equal events '("Starting"))))
            (setq events nil)
            (ack notify)
            (emacsvox-aural-set-delivery-readiness main 'pending)
            (show)
            (show)
            (should (equal events '("Starting")))))
      (delete-process notify)
      (delete-process main))))

(ert-deftest emacsvox-message-feedback-failure-preserves-the-caller ()
  "Speech failures leave the display result and previously spoken message intact."
  (let ((emacsvox-speak-messages t) (inhibit-message nil)
        (tts-notification-device "default") (tts-punctuation-mode 'all)
        (emacsvox-last-message "Previous") (calls 0))
    (dolist (failing '(icon notification))
      (cl-letf (((symbol-function 'current-message) (lambda () "Starting"))
                ((symbol-function 'emacsvox-aural-compatibility-icon)
                 (lambda (_) (when (eq failing 'icon) (error "Cue unavailable"))))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _)
                   (setq emacsvox-last-message text)
                   (error "Notification unavailable"))))
        (should (eq 'displayed
                    (emacsvox--advice-message-around
                     (lambda (&rest _) (cl-incf calls) 'displayed) "Starting")))
        (should (equal emacsvox-last-message "Previous"))))
    (should (= calls 2))
    (should-error (emacsvox--advice-message-around
                   (lambda () (signal 'args-out-of-range '(1 2))))
                  :type 'args-out-of-range)))

(ert-deftest emacsvox-command-quit-submits-one-replaceable-presentation ()
  "A command quit displays quietly and presents one bounded cue and message."
  (let ((emacsvox-last-message nil)
        (emacsvox-speak-messages t)
        (tts-speaker-process 'main-speaker)
        events
        submission)
    (cl-letf
        (((symbol-function 'message)
          (lambda (&rest arguments)
            (push
             (list 'message (apply #'format-message arguments)
                   emacsvox-speak-messages)
             events)))
         ((symbol-function 'tts-notify-process)
          (lambda () 'notification-speaker))
         ((symbol-function 'emacsvox-icon)
          (lambda (icon) (push (list 'standalone-icon icon) events)))
         ((symbol-function 'tts-notify)
          (lambda (text &rest _)
            (push (list 'standalone-notify text) events)))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (setq
             submission
             (list content arguments tts-speaker-process))
            (push 'submission events))))
      (emacsvox-error-handler '(quit) nil nil))
    (should
     (equal
      (nreverse events)
      '((message "Quit" nil) submission)))
    (pcase-let ((`(,content ,arguments ,speaker) submission))
      (should (equal content "Quit"))
      (should-not (plist-get arguments :facts))
      (should (eq (plist-get arguments :module) 'core))
      (should (eq (plist-get arguments :occasion) 'notification))
      (should (eq (plist-get arguments :delivery-policy) 'replaceable))
      (should (eq (plist-get arguments :replacement-key) 'command-quit))
      (should (eq speaker 'main-speaker))
      (should (eq (plist-get arguments :lane) 'notification))
      (let ((actions (plist-get arguments :compatibility-actions)))
        (should (= (length actions) 1))
        (should
         (eq
          (emacsvox-aural-compatibility-action-phase (car actions))
          'before))
        (should
         (eq
          (emacsvox-aural-compatibility-action-kind (car actions))
          'legacy-icon))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value (car actions))
          'warn-user))))
    (should (equal emacsvox-last-message "Quit"))))

(ert-deftest emacsvox-message-minibuffer-quit-is-a-cancellation ()
  "Cancelling a real prompt follows the same delivery policy as C-g elsewhere."
  (skip-unless (display-graphic-p))
  (let* ((speaker (make-pipe-process :name "prompt-quit" :noquery t))
         (tts-speaker-process speaker) (tts-notify-process nil)
         (tts-program "log-null") (tts-quiet nil) (tts-stopped-hook nil)
         (tts-notification-device "default") (emacsvox-use-icons nil)
         (emacsvox-speak-messages nil) (emacsvox-last-message nil)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (submit (symbol-function 'emacsvox-aural-submit))
         reports writes)
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (p packet) (when (eq p speaker) (push packet writes))))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest options)
                     (when (equal text "Quit") (push options reports))
                     (apply submit text options))))
          (let ((unread-command-events (list ?\C-g)))
            (condition-case data (read-string "Example: ")
              (quit
               (should (eq (car data) 'minibuffer-quit))
               (emacsvox-error-handler data nil nil))))
          (emacsvox-aural-flush-pending-deliveries speaker)
          (should (= (length reports) 1))
          (should (cl-some (lambda (packet) (string-search "Quit" packet)) writes))
          (should-not (plist-get (car reports) :facts))
          (should (eq (plist-get (car reports) :delivery-policy) 'replaceable))
          (should (eq (plist-get (car reports) :replacement-key) 'command-quit)))
      (delete-process speaker))))

(ert-deftest emacsvox-command-error-submits-operation-failure ()
  "A genuine command error carries failure semantics in one presentation."
  (let ((emacsvox-speak-messages t)
        (tts-speaker-process 'main-speaker)
        submission)
    (cl-letf
        (((symbol-function 'message) #'ignore)
         ((symbol-function 'tts-notify-process)
          (lambda () 'notification-speaker))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (setq
             submission
             (list content arguments tts-speaker-process)))))
      (emacsvox-error-handler '(user-error "Broken") nil nil))
    (pcase-let ((`(,content ,arguments ,speaker) submission))
      (should (equal content "Broken"))
      (should
       (equal
        (plist-get arguments :facts)
        '(:events (operation-failed))))
      (should (eq speaker 'main-speaker))
      (should (eq (plist-get arguments :lane) 'notification)))))

(ert-deftest emacsvox-repeated-command-quits-share-replacement-boundary ()
  "Repeated quits use one stable boundary that delivery can coalesce."
  (let ((emacsvox-speak-messages t)
        submissions)
    (cl-letf
        (((symbol-function 'message) #'ignore)
         ((symbol-function 'tts-notify-process)
          (lambda () 'notification-speaker))
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (_content &rest arguments)
            (push
             (list
              (plist-get arguments :delivery-policy)
              (plist-get arguments :replacement-key))
             submissions))))
      (dotimes (_ 10)
        (emacsvox-error-handler '(quit) nil nil)
        (emacsvox-error-handler '(minibuffer-quit) nil nil)))
    (should
     (equal
      submissions
      (make-list 20 '(replaceable command-quit))))))

(ert-deftest emacsvox-command-error-falls-back-to-plain-notification ()
  "A presentation failure retains spoken error feedback without another cue."
  (let ((emacsvox-speak-messages t)
        notifications)
    (cl-letf
        (((symbol-function 'message) #'ignore)
         ((symbol-function 'emacsvox-aural-submit)
          (lambda (&rest _) (error "Presentation failed")))
         ((symbol-function 'tts-notify)
          (lambda (text &optional mode)
            (push (list text mode) notifications))))
      (emacsvox-error-handler '(quit) nil nil))
    (should
     (equal notifications '(("Quit" dont-log))))))

(ert-deftest emacsvox-eldoc-matching-echo-does-not-interrupt-the-reading ()
  "Keep the actual ElDoc display and one explicit reading on each request."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (require 'eldoc)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((extra nil)
             (emacsvox--last-docs nil)
             (emacsvox-last-message nil)
             (eldoc-documentation-strategy #'eldoc-documentation-default)
             (eldoc-documentation-functions
              (list (lambda (callback &rest _)
                      (apply callback (concat "Red " (propertize "Pear" 'secret t) " Pie") extra)))))
        (dolist (emacsvox-speak-messages '(t t nil))
          (let* ((out (emacsvox-test--command-output #'eldoc-print-current-symbol-info))
                 (wire (car out)))
            (emacsvox-test--check-live-only out "Pear")
            (should-not (string-search "Pear" wire (1+ (string-search "Pear" wire))))
            (should (equal (current-message) "Red Pear Pie"))))
        (setq extra '(:echo "Brief orchard" :thing "Branch"))
        (let* ((emacsvox-speak-messages t)
               (out (emacsvox-test--command-output #'eldoc-print-current-symbol-info)))
          (emacsvox-test--check-live-only out "Pear")
          (should (string-search "Brief orchard" (car out)))
          (should (equal (current-message) "Branch: Brief orchard")))))))

(ert-deftest emacsvox-display-message-or-buffer-reads-a-marked-notice-once ()
  "A short notice already goes through `message'.  Keep one live reading."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (dolist (ending '("" "\n"))
    (let* ((emacsvox-last-message nil)
           (emacsvox-speak-messages t)
           (notice (concat "Red " (propertize "Pear" 'secret t) " Pie" ending))
           (out (emacsvox-test--command-output
                 (lambda () (interactive) (display-message-or-buffer notice)))))
      (emacsvox-test--check-live-only out "Pear")
      (should-not (string-search "Pear" (car out) (1+ (string-search "Pear" (car out)))))
      (should-not (string-search "Pear" emacsvox-last-message))
      (should (equal (current-message) "Red Pear Pie")))))

(ert-deftest emacsvox-display-message-or-buffer-follows-the-window ()
  "A long notice leaves the earlier echo-area text unrelated to the display."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let* ((name (generate-new-buffer-name "*Fruit Notices*"))
           (buffer (get-buffer-create name)) (emacsvox-last-message nil)
           (resize-mini-windows nil)
           result)
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "Red\nGreen\nBlue\n")
              (setq-local header-line-format (list (propertize "Fruit" 'secret t) " Notices")))
            (dolist (emacsvox-speak-messages '(t nil))
              (let ((emacsvox-speak-messages nil)) (message "Earlier notice"))
              (let ((out (emacsvox-test--command-output
                          (lambda () (interactive)
                            (setq result (display-message-or-buffer buffer))))))
                (should (eq (window-buffer result) buffer))
                (should-not (string-search "Earlier notice" (car out)))
                (if emacsvox-speak-messages
                    (emacsvox-test--check-live-only out "Fruit")
                  (should-not (nth 1 out))))))
        (kill-buffer buffer)))))

(ert-deftest emacsvox-display-message-or-buffer-announces-buffer-result ()
  "A displayed buffer is announced after one call and returned unchanged."
  (let ((buffer (generate-new-buffer " *emacsvox-message-result*"))
        (emacsvox-speak-messages t)
        (minibuffer-message-overlay nil)
        (inhibit-message t)
        (calls 0)
        events)
    (unwind-protect
        (cl-letf (((symbol-function 'tts-notify)
                   (lambda (text &rest _)
                     (push (list 'notify text) events))))
          (should
           (eq
            (emacsvox--advice-display-message-or-buffer-around
             (lambda (&rest arguments)
               (cl-incf calls)
               (push (list 'original arguments) events)
               buffer)
             "Long message" "*Long Message*")
            buffer))
          (should (= calls 1))
          (should
           (equal
            (nreverse events)
            '((original ("Long message" "*Long Message*"))
              (notify
               "Displayed message in buffer  *Long Message*")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-momentary-display-preserves-silenced-call ()
  "Momentary text is announced before one silenced original call."
  (let ((emacsvox-speak-messages t)
        (inhibit-message nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'tts-notify)
               (lambda (text &rest _)
                 (push
                  (list 'notify text emacsvox-speak-messages
                        inhibit-message)
                  events))))
      (should
       (eq
        (emacsvox--advice-momentary-string-display-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments
                  emacsvox-speak-messages inhibit-message)
            events)
           'momentary-result)
         "Help" 4 ?q "Exit")
        'momentary-result)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((notify "Help Press q to exit" nil t)
        (original ("Help" 4 113 "Exit") nil t))))
    (should emacsvox-speak-messages)
    (should-not inhibit-message)))

(ert-deftest emacsvox-message-notifications-retain-only-visible-text ()
  "Repeat and notification history must respect masked and folded text."
  (let ((emacsvox-notifications-buffer (generate-new-buffer " *notifications*"))
        (raw (concat "First " (propertize "folded" 'invisible t)
                     (propertize "MangoSample" 'eww-form '(:type "password"))
                     " Last"))
        (expected "First hidden password Last")
        (emacsvox-last-message nil)
        (tts-notify-process nil)
        (tts-speaker-process nil)
        (tts--initializing nil))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-speak) #'ignore))
          (dolist (send '(tts-notify emacsvox-aural-submit-notification
                          emacsvox--announce-message emacsvox-log-notification))
            (ert-info ((symbol-name send))
              (setq emacsvox-last-message nil)
              (with-current-buffer emacsvox-notifications-buffer (erase-buffer))
              (funcall send raw)
              (unless (eq send 'emacsvox-log-notification)
                (should (equal emacsvox-last-message expected)))
              (with-current-buffer emacsvox-notifications-buffer
                (should (equal (buffer-string) (concat expected "\n"))))))
          (should (equal raw "First foldedMangoSample Last")))
      (kill-buffer emacsvox-notifications-buffer))))

(ert-deftest emacsvox-command-error-preserves-literal-percent-signs ()
  "Display the full error once, including percent signs and format syntax."
  (dolist (text '("30%" "100% useful" "No column %s" "50%%"))
    (let ((emacsvox-last-message nil) spoken)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content (plist-get arguments :facts)) spoken))))
        (emacsvox-error-handler (list 'user-error text) nil nil))
      (should (equal spoken (list (list text '(:events (operation-failed))))))
      (should (equal emacsvox-last-message text)))
    (let ((ems--last-error-msg nil)
          (ems--lazy-msg-time 0)
          (ems--lazy-error-time nil)
          (emacsvox-use-icons nil)
          (emacsvox-speak-messages nil))
      (should (equal (emacsvox-fancy-error-handler (list 'user-error text) nil nil)
                     text)))))

(ert-deftest emacsvox-command-error-hides-private-expansion-input ()
  "A fold in the source leaves the error visible.  Passwords stay concealed."
  (require 'dabbrev)
  (require 'eww)
  (dolist (kind '(password hidden trailing marked plain))
    (with-temp-buffer
      (eww-form-text
       `(input ((type . ,(if (eq kind 'password) "password" "text"))
                (value . "MangoSample") (size . "20"))))
      (goto-char (+ (point-min) (length "MangoSample")))
      (when (eq kind 'hidden)
        (overlay-put (make-overlay (point-min) (point-max)) 'invisible t))
      (when (eq kind 'trailing)
        (overlay-put (make-overlay (point) (point-max)) 'invisible t))
      (when (eq kind 'marked)
        (overlay-put (make-overlay (point-min) (point-max)) 'secret t))
      (let ((dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
            (emacsvox-last-message nil) (emacsvox-use-icons nil)
            (emacsvox-speak-messages nil) (last-command nil)
            (this-command 'dabbrev-expand) display spoken)
        (let ((failure (should-error (call-interactively #'dabbrev-expand)
                                     :type 'user-error)))
          (should (string-search "MangoSample" (error-message-string failure)))
          (cl-letf (((symbol-function 'message)
                     (lambda (&rest args) (setq display (apply #'format-message args))))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (setq spoken (list content (plist-get arguments :facts))))))
            (emacsvox-error-handler failure nil this-command)))
        (if (eq kind 'marked)
            (should-not (string-search "MangoSample" emacsvox-last-message))
          (should (equal display emacsvox-last-message)))
        (should (equal spoken (list display '(:events (operation-failed)))))
        (if (not (eq kind 'password))
            (should (string-search "MangoSample" display))
          (should (equal display "Command failed in hidden input")))))))

(ert-deftest emacsvox-command-error-reads-the-visible-name-and-redacts-replay ()
  "The error retains the displayed filename and the repeat does not."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let ((name (concat "File Red " (propertize "Pear" 'secret t) " Jam.txt"))
          (emacsvox-last-message nil)
          (emacsvox-speak-messages nil))
      (dolist (data (list (list 'user-error name)
                          (list 'file-missing "Cannot open" name)
                          (list 'search-failed name)
                          (list 'wrong-type-argument 'symbolp name)))
        (let ((reading
               (emacsvox-test--command-output
                (lambda () (interactive) (emacsvox-error-handler data nil nil)))))
          (emacsvox-test--check-live-only reading "Pear")
          (should (string-search "File Red hidden password Jam.txt" emacsvox-last-message))
          (when (display-graphic-p)
            (should (equal (current-message)
                           (error-message-string
                            (if (eq (car data) 'search-failed)
                                (list 'search-failed (substring-no-properties name))
                              data))))))))))

(ert-deftest emacsvox-command-error-printed-tooltip-redacts-both-values ()
  "A wrong-type error can include a marked name and the text of its tooltip."
  (let* ((print-circle t)
         (name (concat "Red " (propertize "Pear" 'secret t) " Jam"))
         (label (propertize name 'help-echo (propertize "Blackberry" 'secret t)))
         (data (list 'wrong-type-argument 'symbolp label))
         (live (emacsvox--command-error-text data))
         (record (emacsvox-aural--replay-copy live)))
    (should (equal live (error-message-string data)))
    (should (string-search "Blackberry" live))
    (should-not (string-search "Blackberry" record))
    (should-not (string-search "Pear" record))))

(ert-deftest emacsvox-command-error-replays-public-words-beside-a-mark ()
  "Keep a verifiable marked span out of the replay, including at point."
  (require 'emacsvox-test-speech)
  (require 'dabbrev)
  (with-temp-buffer
    (insert "Blue" (propertize "Pear" 'secret t))
    (let* ((dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
           (this-command 'dabbrev-expand) last-command
           (emacsvox-last-message nil) (emacsvox-speak-messages nil)
           (failure (should-error (call-interactively #'dabbrev-expand) :type 'user-error)))
      (dolist (data (list failure '(search-failed "BluePear") '(quit "BluePear")
                          (list 'user-error (concat "Pear in " (propertize "Jam" 'secret t)))
                          (list 'user-error (concat "Pear in " (buffer-string)))
                          (list 'user-error (concat "PEAR in " (buffer-string)))
                          (list 'user-error (concat "Blue" (propertize "Pe" 'secret t) "ar"))))
        (let ((out (emacsvox-test--command-output
                    (lambda () (interactive) (emacsvox-error-handler data nil nil)))))
          (emacsvox-test--check-live-only out "Pear")
          (should-not (string-search "Pear" emacsvox-last-message))
          (should-not (string-search "PEAR" (upcase (prin1-to-string (cdr out)))))
          (should-not (string-search "Jam" (prin1-to-string (cdr out))))
          (when (eq data failure)
            (should (string-search "dynamic expansion" emacsvox-last-message))
            (should (string-search "Blue" emacsvox-last-message))))))))

(ert-deftest emacsvox-command-errors-beside-a-fold-keep-their-detail ()
  "Display the error even when the next newline begins a fold."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (insert "Heading")
    (save-excursion (insert "\nBody\n"))
    (overlay-put (make-overlay (point) (point-max)) 'invisible t)
    (let ((emacsvox-last-message nil) (emacsvox-speak-messages nil))
      (dolist (data '((user-error "No tags here")
                      (file-missing "Cannot open" "Peaches")
                      (quit "1 scheduled")))
        (let ((text (if (eq (car data) 'quit) "Quit, 1 scheduled"
                      (error-message-string data))))
          (emacsvox-test--command-output
           (lambda () (interactive) (emacsvox-error-handler data nil nil)))
          (should (equal text emacsvox-last-message))
          (when (display-graphic-p) (should (equal text (current-message))))))
      (should (invisible-p (point)))
      (should (equal (emacsvox-aural--feedback-error-text '(error "Other"))
                     "Error details hidden")))))

(ert-deftest emacsvox-command-errors-keep-safe-details ()
  "Fixed errors remain useful and copied error text respects its own masks."
  (with-temp-buffer
    (insert (propertize "a" 'eww-form '(:type "password")))
    (dolist (data '((quit) (end-of-buffer) (beginning-of-buffer)))
      (should (equal (emacsvox--command-error-text data)
                     (error-message-string data))))
    (should (equal (emacsvox--command-error-text '(minibuffer-quit "private"))
                   "Command failed in hidden input"))
    (erase-buffer)
    (let ((detail (concat "1 " (propertize "private " 'invisible t) "deleted")))
      (should (equal (emacsvox--command-error-text (list 'quit detail)) "Quit, 1 deleted")))
    (let ((text (concat "Missing " (propertize "private" 'invisible t) "file")))
      (should (equal (emacsvox--command-error-text (list 'user-error text))
                     "Missing file")))
    (let* ((field (propertize "private" 'eww-form '(:type "password")))
           (report (emacsvox--command-error-text
                    (list 'wrong-type-argument 'symbolp field))))
      (should (string-search "hidden password" report))
      (should-not (string-search "private" report)))))

(ert-deftest emacsvox-message-cue-and-speech-share-the-notification-process ()
  "A displayed message reaches one speaker and one Recent Feedback entry."
  (require 'emacsvox-aural-history)
  (let* ((main (make-pipe-process :name "message-main" :noquery t))
         (notify (make-pipe-process :name "message-notify" :noquery t))
         (tts-speaker-process main)
         (tts-program "log-null") (tts-quiet nil)
         (tts-notification-device "default") (tts-punctuation-mode 'all)
         (emacsvox-use-icons t) (emacsvox-play-program nil)
         (emacsvox-speak-messages t) (inhibit-message nil)
         (emacsvox-aural-presentation-history-limit 10))
    (unwind-protect
        (dolist (tts-notify-process (list notify nil))
          (dolist (tts-stop-immediately '(t nil))
            (let ((emacsvox-last-message nil)
                  (emacsvox-aural-presentation-history nil)
                  (target (or tts-notify-process main))
                  writes)
              (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                        ((symbol-function 'process-send-string)
                         (lambda (process packet) (push (cons process packet) writes)))
                        ((symbol-function 'current-message) (lambda () "Test message")))
                (dotimes (_ 2)
                  (emacsvox--advice-message-around #'identity "Test message")))
              (should (= (length writes) (if tts-stop-immediately 2 1)))
              (when tts-stop-immediately
                (should (equal (cdadr writes) "s\n")))
              (should (cl-every (lambda (write) (eq (car write) target)) writes))
              (should (cl-some (lambda (write)
                                 (and (string-search "key." (cdr write))
                                      (string-search "Test message" (cdr write))))
                               writes))
              (should (= (length emacsvox-aural-presentation-history) 1))
              (should (equal emacsvox-last-message "Test message")))))
      (delete-process notify)
      (delete-process main))))

(ert-deftest emacsvox-message-graphical-speech-failure-keeps-the-original-error ()
  "Report a failed write once and only speak it through a separate notifier."
  (skip-unless (display-graphic-p))
  (dolist (lane '(notification fallback main))
    (dolist (policy '(ordered replaceable))
      (ert-info ((format "%s %s" lane policy))
        (let* ((tts-speaker-process (make-pipe-process :name "test-main" :noquery t))
               (tts-notify-process
                (unless (eq lane 'fallback)
                  (make-pipe-process :name "test-notify" :noquery t)))
               (owner (if (eq lane 'notification) tts-notify-process tts-speaker-process))
               (tts-program "log-null") (tts-quiet nil)
               (tts-notification-device "default") (tts-punctuation-mode 'all)
               (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
               (emacsvox-aural-last-delivery-failure nil)
               (emacsvox-use-icons t) (emacsvox-play-program nil)
               (emacsvox-speak-messages t) (inhibit-message nil)
               (emacsvox-last-message nil)
               (failures nil)
               (emacsvox-aural-delivery-failed-hook
                (list (lambda (failure) (push failure failures))))
               failed writes)
          (unwind-protect
              (progn
                (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                          ((symbol-function 'process-send-string)
                           (lambda (process packet)
                             (when (string-search "MangoSample" packet) (setq failed t))
                             (when failed
                               (push (cons process packet) writes)
                               (when (eq process owner) (error "Test write failed"))))))
                  (emacsvox-aural-submit "MangoSample" :delivery-policy policy
                                        :lane (if (eq lane 'notification) 'notification 'main))
                  (emacsvox-aural-flush-pending-deliveries owner))
                (should failed)
                (should (= 1 (cl-count owner writes :key #'car)))
                (should (equal failures (list emacsvox-aural-last-delivery-failure)))
                (should (eq (plist-get (car failures) :reason) 'process-send-error))
                (should (string-search "Test write failed" (current-message)))
                (if (eq lane 'main)
                    (should (cl-some (lambda (write)
                                       (and (eq (car write) tts-notify-process)
                                            (string-search "Test write failed" (cdr write))))
                                     writes))
                  (should (= (length writes) 1))))
            (when tts-notify-process (delete-process tts-notify-process))
            (delete-process tts-speaker-process)))))))

(ert-deftest emacsvox-message-graphical-held-arrows-announce-boundaries-once ()
  "Run real commands and errors, including entry, repeats and reversal."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Az")
      (let* ((tts-speaker-process (make-pipe-process :name "arrow-main" :noquery t))
             (tts-notify-process (make-pipe-process :name "arrow-notify" :noquery t))
             (tts-program "log-null") (tts-quiet nil)
             (tts-punctuation-mode 'all) (tts-notification-device "default")
             (emacsvox-aural-module 'agent-shell)
             (emacsvox-use-icons nil) (emacsvox-speak-messages t)
             (emacsvox-delayed-phonetic-mode nil)
             (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
             (command-error-function #'emacsvox-error-handler)
             (overriding-terminal-local-map
              (let ((map (make-sparse-keymap)))
                (define-key map [f12] #'exit-recursive-edit)
                map))
             (unread-command-events
              '(right right right right left right right right
                      left left left left left f12))
             (original (symbol-function 'emacsvox-aural-submit))
             reports writes)
        (unwind-protect
            (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                      ((symbol-function 'process-send-string)
                       (lambda (p packet) (push (cons p packet) writes)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest options)
                         (push (list text (plist-get options :module)
                                     (plist-get options :occasion)
                                     (plist-get options :lane)
                                     (plist-get options :facts))
                               reports)
                         (apply original text options))))
              (recursive-edit)
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
              (should (= (point) (point-min)))
              (should (equal (nreverse reports)
                             '(("End of buffer" agent-shell navigation main
                                (:events (operation-failed)))
                               ("Beginning of buffer" agent-shell navigation main
                                (:events (operation-failed))))))
              (should-not (assq tts-notify-process writes))
              (should (cl-some (lambda (entry) (string-search "Beginning of buffer" (cdr entry)))
                               writes)))
          (emacsvox-aural-cancel-pending-deliveries tts-speaker-process)
          (delete-process tts-speaker-process)
          (delete-process tts-notify-process))))))

(ert-deftest emacsvox-message-navigation-boundaries-are-local-to-a-motion ()
  "Use a buffer's labels only for its named motion and boundary errors."
  (let ((this-command 'next-result)
        (emacsvox-last-message nil)
        spoken)
    (cl-letf (((symbol-function 'message) #'ignore)
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest options)
                 (push (list (substring-no-properties text)
                             (plist-get options :occasion)
                             (plist-get options :lane))
                       spoken))))
      (with-temp-buffer
        (setq-local emacsvox--navigation-boundary-messages
                    '((next-result "First result" "Last result")))
        (emacsvox-error-handler '(beginning-of-buffer) nil nil)
        (emacsvox-error-handler '(end-of-buffer) nil nil)
        (emacsvox-error-handler '(user-error "Search failed") nil nil)
        (let ((this-command 'next-line))
          (emacsvox-error-handler '(end-of-buffer) nil nil)))
      (with-temp-buffer
        (emacsvox-error-handler '(end-of-buffer) nil nil)))
    (should (equal (nreverse spoken)
                   '(("First result" navigation main)
                     ("Last result" navigation main)
                     ("Search failed" notification notification)
                     ("End of buffer" navigation main)
                     ("End of buffer" notification notification))))))

(ert-deftest emacsvox-message-navigation-boundary-rearms-after-a-pause-or-other-input ()
  "A growing transcript should not retrigger speech under a held arrow."
  (with-temp-buffer
    (let ((this-command 'right-char) current-prefix-arg
          (num-input-keys 100) (now 10.0)
          (emacsvox-last-message nil)
          (displayed 0) spoken)
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                ((symbol-function 'message) (lambda (&rest _) (cl-incf displayed)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (_ &rest options) (push (plist-get options :lane) spoken))))
        (dotimes (_ 6)
          (insert "More text\n")
          (cl-incf num-input-keys)
          (cl-incf now 0.26)
          (emacsvox-error-handler '(end-of-buffer) nil nil))
        (should (equal spoken '(main)))
        (cl-incf now 0.8)
        (cl-incf num-input-keys)
        (emacsvox-error-handler '(end-of-buffer) nil nil)
        (cl-incf num-input-keys 2)
        (emacsvox-error-handler '(end-of-buffer) nil nil)
        (let ((current-prefix-arg 2))
          (cl-incf num-input-keys)
          (emacsvox-error-handler '(end-of-buffer) nil nil))
        (should (equal spoken '(main main main main)))
        (should (= displayed 9))
        (let ((this-command 'kill-line))
          (emacsvox-error-handler '(end-of-buffer) nil nil)
          (should (eq (car spoken) 'notification)))))))

(ert-deftest emacsvox-message-graphical-minibuffer-status-tracks-the-current-message ()
  "Speak visible status once, even beside a fold.  Keep passwords quiet."
  (skip-unless (display-graphic-p))
  (dolist (kind '(plain marked password hidden))
    (let ((emacsvox-last-message nil) (emacsvox-speak-messages t)
          (inhibit-message nil) (ems--message-filter "Filtered")
          (minibuffer-message-timeout 0.01) (emacsvox-use-icons nil)
          (unread-command-events nil) events cache logged)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args)
                   (when (eq (plist-get args :lane) 'notification)
                     (push (substring-no-properties text) events)))))
        (minibuffer-with-setup-hook
            (lambda ()
              (pcase kind
                ((or 'marked 'password)
                 (put-text-property (minibuffer-prompt-end) (point-max)
                                    'emacsvox-aural--password-source
                                    (if (eq kind 'password) 'concealed t)))
                ('hidden (overlay-put (make-overlay (minibuffer-prompt-end) (point-max))
                                      'invisible t)))
              (setq events nil emacsvox-last-message nil)
              (minibuffer-message "No match")
              (minibuffer-message "Missing %s" "Mango")
              (minibuffer-message "Check %s" (propertize "Pear" 'secret ?*))
              (minibuffer-message "At 75%")
              (set-minibuffer-message "First result")
              (set-minibuffer-message "Second result")
              (message nil)
              (message "Echo %s" "Mango")
              (setq logged
                    (with-current-buffer (messages-buffer)
                      (save-excursion
                        (goto-char (point-max)) (forward-line -1)
                        (emacsvox-aural--feedback-copy (ems--this-line)))))
              (message "Next status")
              (minibuffer-message "Filtered")
              (minibuffer-message "Try again")
              (minibuffer-message "Try again")
              (setq cache emacsvox-last-message unread-command-events '(13)))
          (read-from-minibuffer "Pick: " "Mango")))
      (if (not (eq kind 'password))
          (progn
            (should (equal cache "Try again"))
            (should (equal logged (if (eq kind 'marked) "Echo hidden text" "Echo Mango")))
            (should (equal (nreverse events)
                           '("No match" "Missing Mango" "Check Pear"
                             "At 75%" "First result"
                             "Second result" "Echo Mango" "Next status" "Try again"))))
        (should (equal logged "Echo hidden text"))
        (should-not cache)
        (should-not events)))))

(ert-deftest emacsvox-message-graphical-inline-words-follow-the-status ()
  "Speak the visible status and carry marks into records even after formatting."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (let ((unread-command-events nil)
        (minibuffer-message-timeout 0.01)
        (ems--message-filter "Filtered")
        (inhibit-message nil) out logged cached)
    (minibuffer-with-setup-hook
        (lambda ()
          (let ((emacsvox-speak-messages t)
                (emacsvox-last-message nil)
                (start (+ 4 (minibuffer-prompt-end))))
            (put-text-property start (+ start 5) 'secret t)
            (setq out
                  (emacsvox-test--command-output
                   (lambda ()
                     (interactive)
                     (minibuffer-message "Check %s" (propertize "Indigo" 'secret t))
                     (minibuffer-message "Found %S" (propertize "Lime" 'secret t))
                     (minibuffer-message
                      "Masked %s" (propertize "Mango" 'emacsvox-aural--password-source 'concealed))
                     (set-minibuffer-message
                      (concat "Showing " (minibuffer-contents-no-properties)))
                     (message (concat "Echo " (minibuffer-contents-no-properties)))))
                  cached emacsvox-last-message
                  logged (with-current-buffer (messages-buffer)
                           (save-excursion
                             (goto-char (point-max)) (forward-line -1)
                             (ems--this-line)))))
          (setq unread-command-events '(13)))
      (read-from-minibuffer "Pick: " "Red Mango Jam"))
    (dolist (word '("Indigo" "Lime" "Mango"))
      (emacsvox-test--check-live-only out word))
    (should (string-search "Showing Red Mango Jam" (car out)))
    (should (string-search "Echo Red Mango Jam" (car out)))
    (should-not (string-search "Masked Mango" (car out)))
    (should (= 3 (length (split-string (car out) "Mango"))))
    (should (string-search "Red Mango Jam" logged))
    (dolist (record (list (emacsvox-aural--feedback-copy logged) cached))
      (should (string-search "Red " record))
      (should (string-search " Jam" record))
      (should-not (string-search "Mango" record)))))

(ert-deftest emacsvox-message-printed-values-stay-protected-during-replay ()
  "Keep actual password fields masked and visible printouts out of replay."
  (require 'emacsvox-speak-messages)
  (let* ((field (propertize "MangoSample" 'eww-form
                            '(:type "password" :value "PreviousSample")))
         (fold (propertize "FoldedSample" 'invisible t))
         (message-log-max 300) (inhibit-message nil)
         (emacsvox-speak-messages t) (emacsvox-last-message nil)
         (kill-ring nil) (interprogram-cut-function nil)
         (interprogram-paste-function nil)
         (table (make-hash-table))
         (command (lambda () (interactive) (insert field)))
         (compiled (byte-compile command))
         (label (concat "A " (propertize "label" 'help-echo field)))
         (button (propertize "Push" 'action command))
         (self (copy-sequence "Loop"))
         (cycle (list 'datum field)))
    (put-text-property 0 (length self) 'help-echo self self)
    (setcdr (last cycle) cycle)
    (puthash 'x (vector field) table)
    (dolist (case (list (list "Inspect %S" (list field) "Inspect hidden text")
                        (list "Label %S" (list label) "Label hidden text")
                        (list "Button %S" (list button) "Button hidden text")
                        (list "Visible %s" (list (list label)) "Visible (A label)")
                        (list "Loop %S" (list self)
                              (let ((print-circle t)) (format "Loop %S" self)))
                        (list "List %s." (list (list 'field field)) "List hidden text.")
                        (list "Hash %S" (list table) "Hash hidden text")
                        (list "Cycle %S" (list cycle) "Cycle hidden text")
                        (list "Command %S" (list command) "Command hidden text")
                        (list "Compiled %s" (list compiled) "Compiled hidden text")
                        (list "At %% %d %8.5S" (list 4 fold) "At % 4 hidden text")
                        (list "%2$s %1$S" (list (vector fold) "Found") "Found hidden text")
                        (list "Keep %S" (list '(a "b")) "Keep (a \"b\")")))
      (pcase-let ((`(,control ,args ,expected) case)
                  (print-circle t)
                  (spoken nil))
        (ert-info (control)
          (let ((raw (apply #'format-message control args)))
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _)
                         (push (emacsvox-aural--feedback-copy text) spoken))))
              (should (equal (apply #'message control args) raw)))
            (when (display-graphic-p)
              (should (equal spoken (list expected)))
              (should (equal emacsvox-last-message expected))))
          (cl-letf (((symbol-function 'called-interactively-p) (lambda (&rest _) t))
                    ((symbol-function 'tts-speak)
                     (lambda (text) (push text spoken))))
            (call-interactively #'emacsvox-speak-message-again))
          (should (equal (emacsvox-aural--replay-copy (car kill-ring)) expected))
          (if (or (eq fold (car (last args))) (equal control "%2$s %1$S"))
              (progn
                (should (equal (car spoken) (apply #'format-message control args)))
                (should (equal (car spoken) (car kill-ring))))
            (should (equal (car spoken) expected))
            (should-not (string-search "Sample" (prin1-to-string (list spoken (car kill-ring)))))))))
    (dolist (data (list table (vector fold) cycle command compiled
                        (list 'data field) (list label) (vector button)))
      (let* ((print-circle t)
             (report (emacsvox--command-error-text (list 'wrong-type-argument 'symbolp data))))
        (should (string-search "hidden text" report))
        (should-not (string-search "Sample" report))))))

(ert-deftest emacsvox-message-speech-errors-preserve-masked-input ()
  "Errors reporting an announcement or its delivery can quote private data."
  (let* ((file (make-temp-file "speech-failure-"))
         (emacsvox-aural-diagnostic-log-file file)
         (tts-speaker-process (make-pipe-process :name "report" :noquery t))
         (tts-notify-process tts-speaker-process)
         (tts-program "log-null") (tts-quiet nil)
         (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
         (emacsvox-aural-last-delivery-failure nil)
         (field (propertize "Amaryllis" 'secret t))
         (emacsvox-aural-delivery-failed-hook
          (list (lambda (_) (signal 'wrong-type-argument (list 'integerp field)))))
         (mark (with-current-buffer "*Messages*" (point-max-marker))))
    (unwind-protect
        (with-temp-buffer
          (insert field)
          (cl-letf (((symbol-function 'tts-notify)
                     (lambda (_) (error "Invalid entry %s" (substring-no-properties field)))))
            (emacsvox--announce-message "Test"))
          (erase-buffer)
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (&rest _) (signal 'wrong-type-argument (list 'integerp field)))))
            (emacsvox-aural--send-delivery-entries
             (list (emacsvox-aural--make-delivery-entry
                    :process tts-speaker-process :command "q {Report }\nd\n"))
             tts-speaker-process 23))
          (let ((messages (with-current-buffer "*Messages*"
                            (buffer-substring-no-properties mark (point-max))))
                (log (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should (string-search "message-feedback-error" log))
            (should (string-search "failure hook failed" messages))
            (should (eq 'wrong-type-argument
                        (plist-get emacsvox-aural-last-delivery-failure :condition)))
            (dolist (text (list messages log
                                (plist-get emacsvox-aural-last-delivery-failure :error-message)))
              (should-not (string-search "Amaryllis" text)))))
      (delete-file file)
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-message-replay-keeps-voice-without-private-properties ()
  "Copy the label and its voice without storing a password in its help."
  (require 'emacsvox-speak-messages)
  (let* ((field (propertize "MangoSample" 'secret t))
         (button (lambda () (insert field)))
         (label (concat (propertize "Go" 'help-echo "Open")
                        (propertize " here" 'personality 'voice-animate
                                    'help-echo field 'action button)))
         (emacsvox-notifications-buffer (generate-new-buffer " *notifications*"))
         (emacsvox-last-message nil)
         (kill-ring nil) (interprogram-cut-function nil)
         (interprogram-paste-function nil)
         (tts-notify-process nil) (tts-speaker-process nil)
         (tts--initializing nil) spoken)
    (unwind-protect
        (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text)))
                  ((symbol-function 'called-interactively-p) (lambda (&rest _) t)))
          (dolist (send '(tts-notify emacsvox-aural-submit-notification
                          emacsvox--announce-message))
            (ert-info ((symbol-name send))
              (with-current-buffer emacsvox-notifications-buffer (erase-buffer))
              (setq emacsvox-last-message nil)
              (funcall send label)
              (setq spoken nil kill-ring nil)
              (let ((current-prefix-arg '(4)))
                (call-interactively #'emacsvox-speak-message-again))
              (dolist (copy (list spoken (car kill-ring) emacsvox-last-message
                                  (with-current-buffer emacsvox-notifications-buffer
                                    (string-trim-right (buffer-string)))))
                (should (equal copy "Go here"))
                (should (eq (get-text-property 4 'personality copy) 'voice-animate))
                (should (equal (get-text-property 0 'help-echo copy) "Open"))
                (should-not (string-search "MangoSample" (prin1-to-string copy)))
                (should-not (get-text-property 4 'action copy)))))
          (should (eq (get-text-property 4 'help-echo label) field))
          (should (eq (get-text-property 4 'action label) button)))
      (kill-buffer emacsvox-notifications-buffer))))

(ert-deftest emacsvox-command-error-search-quotes-the-pattern-without-its-properties ()
  "Read a visible failed query as ordinary text, preserving marks after escapes."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (setq-local voice-lock-mode t)
    (let* ((query (concat "\\<Apple\""
                          (propertize "Pears" 'secret t 'help-echo "HiddenTooltip")
                          (propertize "Mute" 'personality 'inaudible) "\\>"))
           (data (list 'search-failed query))
           (plain (error-message-string (list 'search-failed (substring-no-properties query))))
           (live (emacsvox--command-error-text data))
           (emacsvox-last-message nil)
           (out (emacsvox-test--command-output
                 (lambda () (interactive) (emacsvox-error-handler data nil nil)))))
      (should (equal live plain))
      (should (string-search "Apple" (car out)))
      (should-not (string-match-p "HiddenTooltip\\|secret\\|inaudible\\|Mute" (car out)))
      (emacsvox-test--check-live-only out "Pears")
      (should (string-search "Apple" emacsvox-last-message))
      (should-not (string-search "Pears" emacsvox-last-message)))))

(provide 'emacsvox-message-tests)
;;; emacsvox-message-tests.el ends here
