;;; emacsvox-gnus-tests.el --- Gnus advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Gnus advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-gnus.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

;; Verify that advice survives definition of lazily loaded Gnus commands.
(require 'gnus-cus)
(require 'gnus-msg)
(require 'gnus-srvr)
(require 'gnus-topic)

(defconst emacsvox-test--gnus-startup-group-after-targets
  '(gnus-group-suspend gnus-group-quit gnus-group-exit gnus-server-exit
    gnus-group-post-news
    gnus-group-select-group gnus-group-first-unread-group
    gnus-group-read-group
    gnus-group-prev-group gnus-group-next-group
    gnus-group-prev-unread-group gnus-group-next-unread-group
    gnus-group-get-new-news-this-group
    gnus-group-unsubscribe-current-group gnus-group-catchup-current
    gnus-group-yank-group gnus-group-list-groups gnus-topic-mode
    gnus-group-list-all-groups gnus-group-list-all-matching
    gnus-group-list-killed gnus-group-list-matching
    gnus-group-list-zombies)
  "Gnus startup and group commands with direct after advice.")

(defconst emacsvox-test--gnus-startup-group-around-advice
  '((gnus emacsvox--advice-gnus-around)
    (gnus-group-get-new-news
     emacsvox--advice-gnus-group-get-new-news-around)
    (nnheader-message-maybe
     emacsvox--advice-nnheader-message-maybe-around))
  "Gnus startup commands with direct around advice.")

(ert-deftest emacsvox-gnus-startup-group-advice-is-directly-registered ()
  "Gnus startup and group advice uses native advice directly."
  (dolist (target emacsvox-test--gnus-startup-group-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (entry emacsvox-test--gnus-startup-group-around-advice)
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should
   (advice-member-p
    #'emacsvox--advice-gnus-group-customize-before
    'gnus-group-customize)))

(ert-deftest emacsvox-gnus-startup-calls-original-once ()
  "Gnus startup silences one original call and preserves its result."
  (let ((emacsvox-speak-messages t)
        (inhibit-message nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events))))
      (should
       (eq
        (emacsvox--advice-gnus-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments
                  emacsvox-speak-messages inhibit-message)
            events)
           'started)
         1 t 'child)
        'started)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((speak "Starting gnus")
        (original (1 t child) nil t)
        (icon news)
        (message "Gnus is ready "))))))

(ert-deftest emacsvox-gnus-mode-setup-uses-local-automatic-policy ()
  "Gnus setup preserves its preference without creating an override."
  (with-temp-buffer
    (setq major-mode 'gnus-summary-mode)
    (let ((emacsvox-gnus-punctuation-mode 'some)
          (tts-speaker-process nil))
      (cl-letf
          (((symbol-function 'emacsvox-pronounce-refresh-pronunciations)
            #'ignore))
        (emacsvox-gnus-mode-setup))
      (should (local-variable-p 'tts-punctuation-mode-policy-alist))
      (should
       (equal
        (tts-punctuation-mode-state)
        '(:mode some :source-kind mode-policy :source gnus-summary-mode)))
      (should-not tts-punctuation-mode-override)
      (tts-set-punctuations 'all)
      (emacsvox-gnus-mode-setup)
      (should (eq tts-punctuation-mode 'all))
      (should (eq tts-punctuation-mode-override 'all)))))

(ert-deftest emacsvox-gnus-refresh-calls-original-once ()
  "Refreshing Gnus silences one call and preserves its result."
  (let ((emacsvox-speak-messages t)
        (inhibit-message nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events))))
      (should
       (eq
        (emacsvox--advice-gnus-group-get-new-news-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments
                  emacsvox-speak-messages inhibit-message)
            events)
           'refreshed)
         2 t)
        'refreshed)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((speak "Getting new  gnus")
        (original (2 t) nil t)
        (message "Gnus is ready ")
        (icon news))))))

(ert-deftest emacsvox-gnus-group-movement-is-target-aware ()
  "Only matching interactive group movement cues and speaks."
  (let ((ems--interactive-fn-name 'gnus-group-next-group)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (emacsvox--advice-gnus-group-prev-group-after)
      (emacsvox--advice-gnus-group-next-group-after))
    (should
     (equal
      (nreverse events)
      '((icon select-object) speak-line)))))

(defun emacsvox-test--gnus-insert-rows (mark &rest subjects)
  "Populate the temporary summary with SUBJECTS bearing MARK."
  ;; Gnus inlines its subject and mark accessors in compiled callers.
  (setq-local gnus-newsgroup-data
              (cl-loop for subject in subjects
                       for number from 1
                       for start = (point)
                       do (insert (propertize (format "%d. %s\n" number subject)
                                             'gnus-number number))
                       collect (gnus-data-make
                                number mark start
                                (and subject (make-full-mail-header number subject))
                                0)))
  (goto-char (point-min)))

(ert-deftest emacsvox-gnus-message-facts-express-mail-state ()
  "Gnus maps portable marks and explicit operations to message facts."
  (dolist (pair `((,gnus-unread-mark unread)
                  (,gnus-replied-mark replied)
                  (,gnus-forwarded-mark forwarded)))
    (with-temp-buffer
      (emacsvox-test--gnus-insert-rows (car pair) "Subject")
      (should
       (equal (emacsvox-gnus-message-facts 'message-marked '(marked))
              (list :role 'message :events '(message-marked)
                    :states (list 'marked (cadr pair))))))))

(ert-deftest emacsvox-gnus-subject-feedback-uses-one-native-submission ()
  "Gnus subject content and cue share one semantic submission."
  (let ((subject (propertize "Subject" 'personality 'voice-lighten))
        calls)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (push (cons content arguments) calls)
            'submission)))
      (with-temp-buffer
        (emacsvox-test--gnus-insert-rows gnus-unread-mark subject)
        (emacsvox-gnus-present-subject
         'select-object 'navigation 'focus-entered)))
    (should (= (length calls) 1))
    (pcase-let* ((`(,content . ,arguments) (car calls))
                 (actions (plist-get arguments :compatibility-actions))
                 (action (car actions)))
      (should (equal content "Subject"))
      (should
       (eq (get-text-property 0 'personality content) 'voice-lighten))
      (should
       (equal
        (plist-get arguments :facts)
        '(:role message :events (focus-entered)
          :states (unread))))
      (should (eq (plist-get arguments :module) 'gnus))
      (should (eq (plist-get arguments :occasion) 'navigation))
      (should (= (length actions) 1))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value action)
        'select-object)))))

(ert-deftest emacsvox-gnus-missing-subject-keeps-legacy-fallback ()
  "A missing subject still cues before passing nil to legacy speech."
  (let (events)
    (cl-letf
        (((symbol-function 'emacsvox-icon)
          (lambda (icon) (push (list 'icon icon) events)))
         ((symbol-function 'tts-speak)
          (lambda (content) (push (list 'text content) events))))
      (with-temp-buffer
        (emacsvox-test--gnus-insert-rows gnus-unread-mark nil)
        (emacsvox-gnus-present-subject
         'select-object 'navigation 'focus-entered)))
    (should
     (equal
      (nreverse events) '((icon select-object) (text nil))))))

(ert-deftest emacsvox-gnus-native-subject-composes-mail-fragment-once ()
  "Unread subject policy composes once with its compatibility cue."
  (dolist (icons-enabled '(t nil))
    (let ((emacsvox-aural-active-scheme 'default)
          (emacsvox-aural-enabled-feature-fragments
           '(mail-message-status-cues))
          (emacsvox-aural-user-rules nil)
          (emacsvox-aural-session-rules nil)
          (emacsvox-aural-buffer-rules nil)
          (emacsvox-aural-presentation-history nil)
          (emacsvox-aural-presentation-history-limit 20)
          (emacsvox-aural--presentation-sequence 0)
          (emacsvox-aural--submission-sequence 0)
          (emacsvox-aural-plan-presented-hook nil)
          (emacsvox-use-icons icons-enabled)
          (emacsvox-aural-face-presentation-enabled t)
          (voice-lock-mode t)
          events
          submission)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (prepared)
              (with-temp-buffer
                (insert prepared)
                (tts-audio-format (point-min) (point-max)))))
           ((symbol-function 'emacsvox-queue-resource)
            (lambda (_resource) (push 'cue events)))
           ((symbol-function 'tts-voice-reset-code)
            (lambda () "RESET"))
           ((symbol-function 'tts--protocol-queue-code) #'ignore)
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text) (push (list 'text text) events)))
           ((symbol-function 'tts--protocol-silence) #'ignore))
        (with-temp-buffer
          (emacsvox-test--gnus-insert-rows
           gnus-unread-mark (propertize "Subject" 'personality 'voice-lighten))
          (setq
           submission
           (emacsvox-gnus-present-subject
            'select-object 'navigation 'focus-entered))))
      (should (emacsvox-aural-submission-p submission))
      (should
       (equal
        (nreverse events)
        (if icons-enabled
            '(cue cue (text "Subject"))
          '((text "Subject")))))
      (should (= (length emacsvox-aural-presentation-history) 1))
      (should
       (= (emacsvox-aural-presentation-record-transaction-id
           (emacsvox-aural-last-presentation))
          1))
      (let* ((plans (emacsvox-aural-submission-plans submission))
             (plan (car plans))
             (content (emacsvox-aural-concrete-plan-content plan)))
        (should (= (length plans) 1))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-cue
           (emacsvox-aural-concrete-plan-before plan))
          (and icons-enabled '(select-object mail-unread))))
        (should
         (eq
          (emacsvox-aural-concrete-content-voice-request content)
          'lighten))))))

(ert-deftest emacsvox-gnus-close-feedback-is-target-aware ()
  "Only the matching interactive Gnus exit emits close feedback."
  (let ((ems--interactive-fn-name 'gnus-group-exit)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-stop)
               (lambda (&rest _) (push 'stop events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'speak-mode-line events))))
      (emacsvox--advice-gnus-group-quit-after)
      (emacsvox--advice-gnus-group-exit-after))
    (should
     (equal
      (nreverse events)
      '((icon close-object) stop speak-mode-line)))))

(ert-deftest emacsvox-gnus-group-action-has-semantic-context ()
  "A Gnus group operation gives its cue and speech the same intent."
  (let ((ems--interactive-fn-name
         'gnus-group-unsubscribe-current-group)
        events)
    (cl-letf
        (((symbol-function 'emacsvox-icon)
          (lambda (icon)
            (push
             (list icon emacsvox-aural-submission-facts
                   emacsvox-aural-submission-occasion)
             events)))
         ((symbol-function 'emacsvox-speak-line)
          (lambda ()
            (push
             (list 'line emacsvox-aural-submission-facts)
             events))))
      (emacsvox--advice-gnus-group-unsubscribe-current-group-after))
    (should
     (equal
      (nreverse events)
      '((deselect-object
         (:role mail-group :mail-action-kind unsubscribe
          :events (operation-completed))
         state-change)
        (line
         (:role mail-group :mail-action-kind unsubscribe
          :events (operation-completed))))))))

(defconst emacsvox-test--gnus-summary-marking-around-targets
  '(gnus-summary-clear-mark-backward gnus-summary-clear-mark-forward
    gnus-summary-mark-as-dormant gnus-summary-mark-as-expirable
    gnus-summary-mark-as-processable
    gnus-summary-tick-article-backward
    gnus-summary-tick-article-forward)
  "Gnus summary marking commands with direct around advice.")

(defconst emacsvox-test--gnus-summary-navigation-around-targets
  '(gnus-summary-exit-no-update gnus-summary-exit
    gnus-summary-prev-subject gnus-summary-next-subject
    gnus-summary-prev-unread-subject
    gnus-summary-next-unread-subject
    gnus-summary-goto-subject)
  "Gnus summary navigation commands with direct around advice.")

(defconst emacsvox-test--gnus-summary-navigation-after-targets
  '(gnus-summary-unmark-as-processable gnus-summary-delete-article
    gnus-summary-catchup-to-here gnus-summary-catchup-from-here
    gnus-summary-select-article-buffer
    gnus-summary-catchup-and-exit
    gnus-summary-mark-as-read-forward
    gnus-summary-mark-as-read-backward
    gnus-summary-kill-same-subject-and-select
    gnus-summary-kill-same-subject
    gnus-summary-next-thread gnus-summary-prev-thread
    gnus-summary-up-thread gnus-summary-down-thread
    gnus-summary-kill-thread gnus-summary-hide-all-threads)
  "Gnus summary marking and navigation commands with direct after advice.")

(ert-deftest emacsvox-gnus-summary-navigation-advice-is-directly-registered ()
  "Gnus summary marking and navigation use native advice directly."
  (dolist
      (target
       (append
        emacsvox-test--gnus-summary-marking-around-targets
        emacsvox-test--gnus-summary-navigation-around-targets))
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--gnus-summary-navigation-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-gnus-does-not-create-removed-unread-commands ()
  "Loading the integration does not recreate removed Gnus mark commands."
  (should-not (fboundp 'gnus-summary-mark-as-unread-forward))
  (should-not (fboundp 'gnus-summary-mark-as-unread-backward)))

(ert-deftest emacsvox-gnus-summary-marking-calls-original-once ()
  "Summary marking preserves one original call, result, and feedback."
  (with-temp-buffer
    (emacsvox-test--gnus-insert-rows gnus-unread-mark "First" "Second subject")
    (let ((ems--interactive-fn-name 'gnus-summary-clear-mark-forward)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (_content &rest arguments)
                   (dolist
                       (action
                        (plist-get arguments :compatibility-actions))
                     (push
                      (list
                       'icon
                       (emacsvox-aural-compatibility-action-value action))
                      events))
                   (push 'speak-subject events))))
        (should
         (eq
          (emacsvox--advice-gnus-summary-clear-mark-forward-around
           (lambda (count)
             (cl-incf calls)
             (push (list 'original count (point)) events)
             (forward-line count)
             'marked)
           1)
          'marked)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((original 1 1) (icon mark-object) speak-subject))))))

(ert-deftest emacsvox-gnus-summary-subject-calls-original-once ()
  "Subject movement preserves one original call and its result."
  (with-temp-buffer
    (emacsvox-test--gnus-insert-rows gnus-unread-mark "First" "Second subject")
    (let ((ems--interactive-fn-name 'gnus-summary-next-subject)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (dolist
                       (action
                        (plist-get arguments :compatibility-actions))
                     (push
                      (list
                       'icon
                       (emacsvox-aural-compatibility-action-value action))
                      events))
                   (push
                    (list 'speak (substring-no-properties content))
                    events))))
        (should
         (eq
          (emacsvox--advice-gnus-summary-next-subject-around
           (lambda (count &optional unread)
             (cl-incf calls)
             (push (list 'original count unread (point)) events)
             (forward-line count)
             'moved)
           1 t)
          'moved)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((original 1 t 1)
          (icon select-object)
          (speak "Second subject")))))))

(ert-deftest emacsvox-gnus-summary-exit-calls-original-once ()
  "Summary exit captures the old group and preserves one original result."
  (let ((ems--interactive-fn-name 'gnus-summary-exit)
        (gnus-newsgroup-name "old.group")
        (calls 0)
        events)
    (cl-letf (((symbol-function 'gnus-group-group-name)
               (lambda () "next.group"))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-stop)
               (lambda (&rest _) (push 'stop events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (should
       (eq
        (emacsvox--advice-gnus-summary-exit-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments gnus-newsgroup-name)
            events)
           (setq gnus-newsgroup-name "new.group")
           'exited)
         t nil)
        'exited)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original (t nil) "old.group")
        (icon close-object) stop speak-line)))))

(ert-deftest emacsvox-gnus-summary-left-interrupts-subject-before-group ()
  "Returning to groups stops the subject without stopping notifications."
  (let* ((speaker (make-pipe-process :name "gnus-main-test" :noquery t))
         (notification
          (make-pipe-process :name "gnus-notification-test" :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process notification)
         (tts-quiet nil)
         (tts-stop-immediately t)
         (tts-stopped-hook nil)
         (tts--tracked-completion-function nil)
         (tts--marker-event-function nil)
         (tts-get-voice-command (lambda (_voice) ""))
         (tts-handle-unicode nil)
         (voice-lock-mode nil)
         (emacsvox-use-icons nil)
         (emacsvox-audio-indentation nil)
         (emacsvox-pronounce-table nil)
         (emacsvox-aural-presentation-history nil)
         (emacsvox-aural--pending-deliveries
          (make-hash-table :test #'equal))
         writes callbacks)
    (unwind-protect
        (progn
          (dolist (process (list speaker notification))
            (process-put
             process emacsvox-aural--structured-timeline-process-property 3)
            (process-put process tts--tracked-playback-completion-property t))
          (with-temp-buffer
            (insert "  5: inbox\n")
            (goto-char (point-min))
            (cl-letf
                (((symbol-function 'process-send-string)
                  (lambda (process command)
                    (push (list process command) writes)))
                 ((symbol-function 'tts-voice-reset-code) (lambda () ""))
                 ((symbol-function 'gnus-summary-catchup-and-exit)
                  (lambda (quiet all)
                    (should quiet)
                    (should all))))
              (tts-speak-tracked
               "An unfinished message subject"
               (lambda (_id status) (push (list 'subject status) callbacks)))
              (let ((tts-speaker-process notification))
                (tts-speak-tracked
                 "An independent notification"
                 (lambda (_id status)
                   (push (list 'notification status) callbacks))))
              (setq writes nil)
              (call-interactively
               #'emacsvox-gnus-summary-catchup-quietly-and-exit)
              (tts--dispatch-drain speaker)
              (tts--dispatch-drain notification)
              (should (equal callbacks '((subject cancelled))))
              (setq writes (nreverse writes))
              (should (equal (car writes) (list speaker "s\n")))
              (should (cl-every (lambda (write) (eq (car write) speaker))
                                writes))
              (let* ((wire (mapconcat #'cadr (cdr writes) ""))
                     (_ (should
                         (string-match
                          "emacsvox_timeline {\\([^}]+\\)}" wire)))
                     (payload
                      (decode-coding-string
                       (base64-decode-string (match-string 1 wire)) 'utf-8)))
                (should (string-match-p "5: inbox" payload))))))
      (dolist (process (list speaker notification))
        (tts--retire-process process)))))

(ert-deftest emacsvox-gnus-summary-thread-feedback-is-target-aware ()
  "Only matching interactive thread movement cues and speaks."
  (let ((ems--interactive-fn-name 'gnus-summary-down-thread)
        events)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (_content &rest arguments)
                 (dolist
                     (action
                      (plist-get arguments :compatibility-actions))
                   (push
                    (list
                     'icon
                     (emacsvox-aural-compatibility-action-value action))
                    events))
                 (push 'speak-subject events))))
      (with-temp-buffer
        (emacsvox-test--gnus-insert-rows gnus-unread-mark "Thread subject")
        (emacsvox--advice-gnus-summary-up-thread-after)
        (emacsvox--advice-gnus-summary-down-thread-after)))
    (should
     (equal
      (nreverse events)
      '((icon select-object) speak-subject)))))

(defconst emacsvox-test--gnus-summary-article-after-targets
  '(gnus-summary-show-article
    gnus-summary-beginning-of-article
    gnus-summary-end-of-article)
  "Gnus summary article-display commands with direct after advice.")

(ert-deftest emacsvox-gnus-summary-article-advice-is-directly-registered ()
  "Gnus summary article-display advice uses native advice directly."
  (dolist (target '(gnus-summary-read-group gnus-summary-show-article
                    gnus-summary-scroll-up gnus-summary-scroll-down
                    gnus-summary-next-page gnus-summary-prev-page
                    gnus-summary-prev-page-or-article gnus-mouse-pick-article
                    gnus-summary-prev-article gnus-summary-next-article
                    gnus-summary-next-unread-article
                    gnus-summary-prev-unread-article
                    gnus-summary-prev-same-subject
                    gnus-summary-next-same-subject
                    gnus-summary-first-unread-article
                    gnus-summary-goto-last-article))
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--gnus-summary-article-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  ;; Both differently named advice must coexist on this target.
  (should
   (advice-member-p
    #'emacsvox--advice-gnus-summary-show-article-around
    'gnus-summary-show-article))
  (should
   (advice-member-p
    #'emacsvox--advice-gnus-summary-show-article-after
    'gnus-summary-show-article)))

(ert-deftest emacsvox-gnus-summary-render-calls-original-once ()
  "Summary rendering disables external SHR renderers for one call."
  (let ((shr-external-rendering-functions '(external-renderer))
        (calls 0))
    (should
     (eq
      (emacsvox--advice-gnus-summary-show-article-around
       (lambda (&rest arguments)
         (cl-incf calls)
         (should-not shr-external-rendering-functions)
         (should (equal arguments '(4)))
         'rendered)
       4)
      'rendered))
    (should (= calls 1))
    (should
     (equal
      shr-external-rendering-functions
      '(external-renderer)))))

(defun emacsvox-test--gnus-output (reader)
  "Run READER with a speech pipe and return protocol output and plans."
  (let* ((speaker (make-pipe-process :name "gnus-body" :noquery t))
         (tts-speaker-process speaker)
         (tts-notify-process nil)
         (tts-program "log-null")
         (tts-stop-immediately t)
         (tts-stopped-hook nil)
         (tts-handle-unicode nil)
         (tts-get-voice-command (lambda (_voice) ""))
         (emacsvox-play-program nil)
         (emacsvox-speak-messages nil)
         (emacsvox-aural-presentation-history nil)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         writes plans
         (emacsvox-aural-plan-presented-hook
          (list (lambda (plan) (push plan plans)))))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (target text)
                     (when (eq speaker target) (push text writes)))))
          (funcall reader)
          (emacsvox-aural-flush-pending-deliveries speaker)
          (list (apply #'concat (nreverse writes)) (nreverse plans)))
      (delete-process speaker))))

(ert-deftest emacsvox-gnus-reads-through-the-line-limit-without-tracking ()
  "A short article can be read from the summary without tracked playback."
  (with-temp-buffer
    (let ((gnus-article-buffer (current-buffer)))
      (gnus-article-mode)
      (setq-local emacsvox-use-icons t)
      (let ((inhibit-read-only t))
        (insert "Subject: Header\n\nStart here.\nLast line.\n"))
      (dolist (emacsvox-gnus-large-article '(3 2))
        (with-temp-buffer
          (let* ((result
                  (emacsvox-test--gnus-output #'emacsvox-gnus-speak-article-body))
                 (wire (car result))
                 (plan (car (last (cadr result)))))
            (should-not (string-match-p "Header\\|large-movement" wire))
            (should (string-match-p "select-object" wire))
            (should (string-match-p "Start here" wire))
            (should (string-match-p "Last line" wire))
            (should
             (eq 'body (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                  :message-part-kind)))
            (let ((context (emacsvox-aural-concrete-plan-context plan)))
              (should (eq 'gnus (plist-get context :module)))
              (should (eq 'navigation (plist-get context :occasion))))))))))

(ert-deftest emacsvox-gnus-reads-only-the-first-screen-of-a-long-body ()
  "A tall header or a hidden article window cannot displace the body."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((summary (current-buffer))
            (window (split-window-below))
            (emacsvox-gnus-large-article 1))
        (with-temp-buffer
          (let ((gnus-article-buffer (current-buffer)))
            (setq-local emacsvox-use-icons t)
            (dotimes (_ (window-height window)) (insert "X-Test: Header\n"))
            (insert "\nFirst line.\n")
            (dotimes (_ (window-height)) (insert "Paragraph.\n"))
            (insert "Beyond.\n")
            (goto-char (point-min))
            (dolist (displayed '(t nil))
              (set-window-buffer window (if displayed gnus-article-buffer summary))
              (set-window-start window 1)
              (redisplay t)
              (with-current-buffer summary
                (let ((wire
                       (car (emacsvox-test--gnus-output
                             #'emacsvox-gnus-speak-article-body))))
                  (should (string-match-p "large-movement" wire))
                  (should (string-match-p "First line" wire))
                  (should-not (string-match-p "Header\\|Beyond" wire))
                  (should (eq summary (window-buffer))))))))))))

(ert-deftest emacsvox-gnus-body-reader-tolerates-an-absent-body ()
  "Do not mistake a header or an empty body for article text."
  (dolist (text '("Subject: Header" "Subject: Header\n\n"))
    (with-temp-buffer
      (let ((gnus-article-buffer (current-buffer)))
        (insert text)
        (let ((wire (car (emacsvox-test--gnus-output
                          #'emacsvox-gnus-speak-article-body))))
          (should-not (string-match-p "Header" wire)))))))

(ert-deftest emacsvox-gnus-summary-boundary-reads-the-line-outside-paging ()
  "Keep boundary line feedback outside a page command."
  (with-temp-buffer
    (let ((gnus-article-buffer (current-buffer))
          events)
      (cl-letf (((symbol-function 'emacsvox-speak-line)
                 (lambda () (push (current-buffer) events))))
        (emacsvox--advice-gnus-summary-beginning-of-article-after)
        (emacsvox--advice-gnus-summary-end-of-article-after))
      (should
       (equal events
              (list (current-buffer) (current-buffer)))))))

(ert-deftest emacsvox-gnus-fold-priority-keeps-voices-inside-a-citation ()
  "A visibility change must not reapply Gnus highlighting over a later voice."
  (require 'gnus-cite)
  (require 'emacsvox-hide)
  (with-temp-buffer
    (gnus-article-mode)
    (let ((gnus-article-buffer (current-buffer))
          (gnus-article-current (cons "example" 1))
          (voice-lock-mode t) (inhibit-read-only t)
          (emacsvox-speak-messages nil) (current-prefix-arg nil))
      (insert "From: example@example.invalid\nSubject: Example\n\nText\n"
              "> First\n>> Next Mute Quiet End\n> Third\nTail\n")
      (gnus-article-highlight-citation t t)
      (goto-char 1)
      (search-forward "First")
      (let ((start (line-beginning-position)))
        (search-forward "Mute")
        (should (cl-some (lambda (overlay) (overlay-get overlay 'face))
                         (overlays-at (match-beginning 0))))
        (put-text-property (match-beginning 0) (match-end 0) 'personality 'inaudible)
        (search-forward "Quiet")
        (put-text-property (match-beginning 0) (match-end 0) 'personality 'voice-smoothen)
        (goto-char start)
        (emacsvox-test--gnus-output (lambda () (emacsvox-hide--collapse-blocks t)))
        (let* ((this-command 'emacsvox-hide-speak-block-sans-prefix)
               review
               (output (emacsvox-test--gnus-output
                        (lambda () (setq review (call-interactively this-command))))))
          (should (string-match-p "Quiet" (car output)))
          (should-not (string-match-p "Mute" (car output)))
          ;; The presented hook sees only the final run of each quotation.
          (should (cl-loop for plan in (emacsvox-aural-submission-plans review)
                           for content = (emacsvox-aural-concrete-plan-content plan)
                           thereis (eq (emacsvox-aural-concrete-content-voice-request content)
                                       'smoothen))))
        (let ((this-command 'emacsvox-hide-or-expose-block))
          (call-interactively this-command))
        (should (eq (get-text-property (1- (search-forward "Mute")) 'personality)
                    'inaudible))
        (should (eq (get-text-property (1- (search-forward "Quiet")) 'personality)
                    'voice-smoothen))))))

(ert-deftest emacsvox-gnus-opening-keeps-its-cue-and-reads-the-body ()
  "Open a marked message from the summary and inspect its actual speech."
  (dolist (tracked '(nil t))
    (dolist (fold '(nil t))
      (with-temp-buffer
        (gnus-article-mode)
        (setq-local emacsvox-use-icons t)
        (let ((inhibit-read-only t))
          (insert "Subject: Header\n\nFirst sentence.\n")
          (when fold (insert "> Visible.\n> Folded.\n")))
        (let ((article (current-buffer))
              (emacsvox--tracked-reading-session nil))
          (with-temp-buffer
            (setq major-mode 'gnus-summary-mode)
            (insert (propertize "Subject: Test\n" 'gnus-number 1))
            (goto-char (point-min))
            (let* ((gnus-article-buffer article)
                   (gnus-summary-buffer (current-buffer))
                   (gnus-current-article 1)
                   (gnus-newsgroup-data
                    (list (gnus-data-make 1 gnus-ticked-mark 1 nil 0)))
                   (this-command 'gnus-summary-show-article)
                   (reader
                    (lambda ()
                      (when tracked
                        (process-put tts-speaker-process
                                     tts--tracked-playback-completion-property t))
                      (cl-letf (((symbol-function 'gnus-summary-select-article)
                                 (lambda (&rest _) 1)))
                        (unwind-protect (call-interactively this-command)
                          (emacsvox--tracked-reading-cancel)))))
                   (result (emacsvox-test--gnus-output reader))
                   (wire (car result))
                   (plans (cadr result))
                   (opened (emacsvox-aural-concrete-plan-facts (car plans)))
                   (body (emacsvox-aural-concrete-plan-facts (car (last plans)))))
              (should (buffer-local-value 'visual-line-mode article))
              (should (string-match "^s$" wire))
              (should (string-match "open-object" wire (match-end 0)))
              (should-not (string-match-p "^s$" wire (match-end 0)))
              (should (string-match "select-object" wire (match-end 0)))
              (should (string-match-p "First sentence" wire (match-end 0)))
              (should-not (string-match-p "Hid 0\\|Folded" wire))
              (when fold (should (string-match-p "Hid 1 block" wire)))
              (should (equal '(message-opened) (plist-get opened :events)))
              (should (memq 'flagged (plist-get opened :states)))
              (should (eq (plist-get body :role) 'message-part)))))))))

(ert-deftest emacsvox-gnus-noninteractive-show-does-not-start-reading ()
  "Programmatic display can be part of another navigation command."
  (with-temp-buffer
    (let ((gnus-article-buffer (current-buffer))
          (ems--interactive-fn-name 'gnus-summary-next-article))
      (insert "Subject: Test\n\nBody.")
      (should
       (equal '("" nil)
              (emacsvox-test--gnus-output
               #'emacsvox--advice-gnus-summary-show-article-after))))))

(ert-deftest emacsvox-gnus-explicit-folding-still-reports-zero ()
  "Only automatic folding omits the report when there are no blocks."
  (with-temp-buffer
    (insert "No quoted text.\n")
    (should (string-match-p
             "Hid 0 blocks"
             (car (emacsvox-test--gnus-output
                   #'emacsvox-hide-all-blocks-in-buffer))))))

(defun emacsvox-test--gnus-with-page (fn)
  "Call FN with the article window from a one-message Gnus summary."
  (save-window-excursion
    ;; A long ERT status message can occupy an extra row until the first key.
    (message nil)
    (redisplay t)
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq major-mode 'gnus-summary-mode)
      (use-local-map gnus-summary-mode-map)
      (insert (propertize "  1. Test\n" 'gnus-number 1))
      (goto-char (point-min))
      (let ((summary (current-buffer))
            ;; Keyboard macros leave their final prefix in the command loop.
            (prefix-arg nil)
            (current-prefix-arg nil)
            (window (split-window-below)))
        (with-temp-buffer
          (gnus-article-mode)
          (setq-local emacsvox-use-icons t)
          (let ((gnus-article-buffer (current-buffer))
                (gnus-summary-buffer summary)
                (gnus-newsgroup-name "test")
                (gnus-newsgroup-data
                 (list (gnus-data-make 1 gnus-ticked-mark 1 nil 0)))
                (gnus-current-article 1)
                (gnus-article-current (cons "test" 1))
                (gnus-auto-center-summary nil)
                (gnus-summary-stop-at-end-of-message t)
                (gnus-article-skip-boring nil)
                (gnus-article-over-scroll nil)
                (gnus-break-pages nil)
                (scroll-margin 0)
                (inhibit-read-only t))
            (insert "Subject: Test\n\n")
            (dotimes (n (* 4 (window-height window)))
              (insert (format "Line %d.\n" (+ 3 n))))
            (goto-char (point-min))
            (set-window-buffer window (current-buffer))
            (set-window-start window (point-min))
            (redisplay t)
            (with-current-buffer summary
              ;; Keep Gnus in this two-window layout and isolate its globals.
              (cl-letf (((symbol-function 'gnus-set-global-variables) #'ignore)
                        ((symbol-function 'gnus-configure-windows) #'ignore)
                        ((symbol-function 'gnus-summary-select-article)
                         (lambda (&rest _) 'old)))
                (funcall fn window)))))))))

(defun emacsvox-test--gnus-line-numbers (text)
  "Extract the numbered lines from a displayed or queued page in TEXT."
  (let ((start 0) numbers)
    (while (string-match "Line \\([0-9]+\\)" text start)
      (push (string-to-number (match-string 1 text)) numbers)
      (setq start (match-end 0)))
    (nreverse numbers)))

(ert-deftest emacsvox-gnus-summary-page-follows-the-window-in-both-directions ()
  "The article cursor can be near the bottom after scrolling backwards."
  (skip-unless (display-graphic-p))
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (dolist (key '("SPC" "SPC" "DEL" "C-u 1 SPC"))
       (let* ((old-start (window-start window))
              (result (emacsvox-test--gnus-output
                       (lambda () (execute-kbd-macro (kbd key)))))
              (wire (car result))
              (plan (car (last (cadr result)))))
         (redisplay t)
         (should-not (= old-start (window-start window)))
         (let ((visible (with-current-buffer (window-buffer window)
                          (buffer-substring-no-properties
                           (window-start window) (window-end window t)))))
           (should (equal (emacsvox-test--gnus-line-numbers wire)
                          (emacsvox-test--gnus-line-numbers visible))))
         (should (string-match "scroll" wire))
         (should-not (string-match-p "^s$" wire (match-end 0)))
         (should (eq 'page (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                      :message-part-kind)))
         (should (eq 'navigation
                     (plist-get (emacsvox-aural-concrete-plan-context plan)
                                :occasion))))))))

(ert-deftest emacsvox-gnus-paging-without-an-article-window-stays-quiet ()
  "A missing article window cannot scroll or interfere with other speech."
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (set-window-buffer window (current-buffer))
     (should (equal '("" nil)
                    (emacsvox-test--gnus-output
                     (lambda () (call-interactively #'gnus-summary-next-page))))))))

(ert-deftest emacsvox-gnus-picking-the-last-page-reads-the-first-page-once ()
  "Selecting the same article at its end wraps before window redisplay."
  (skip-unless (display-graphic-p))
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (with-selected-window window
       (goto-char (point-max))
       (recenter -3))
     (redisplay t)
     (let* ((gnus-summary-stop-at-end-of-message nil)
            (event (list 'mouse-2 (posn-at-point (point-min) (selected-window))))
            (wire (car (emacsvox-test--gnus-output
                        (lambda ()
                          (funcall-interactively 'gnus-mouse-pick-article event))))))
       (redisplay t)
       (should (= (window-start window) 1))
       (should (string-match-p "scroll" wire))
       (should (= 1 (cl-count "s" (split-string wire "\n") :test #'equal)))
       (should (= 2 (length (split-string wire "Subject"))))
       (let ((visible
              (with-current-buffer (window-buffer window)
                (buffer-substring-no-properties
                 (window-start window) (window-end window t)))))
         (should (equal (emacsvox-test--gnus-line-numbers wire)
                        (emacsvox-test--gnus-line-numbers visible))))))))

(ert-deftest emacsvox-gnus-paging-at-the-end-does-not-cut-off-the-boundary ()
  "Leave the end message intact and do not announce another page."
  (skip-unless (display-graphic-p))
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (with-selected-window window
       (goto-char (point-max))
       (recenter -3))
     (redisplay t)
     (let* ((start (window-start window))
            (wire (car (emacsvox-test--gnus-output
                        (lambda () (execute-kbd-macro (kbd "SPC")))))))
       (should (= start (window-start window)))
       (should (string-match "End of message" wire))
       (should-not (string-match-p "^s$" wire (match-end 0)))
       (should-not (string-match-p "scroll\\|Line " wire))))))

(ert-deftest emacsvox-gnus-article-navigation-needs-a-displayed-result ()
  "Read each fetched article once and leave stale bodies alone at the edge."
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (let* ((pos (save-excursion
                   (goto-char (point-max))
                   (prog1 (point)
                     (insert (propertize "  2. Next\n" 'gnus-number 2)))))
            (gnus-newsgroup-data
             (append gnus-newsgroup-data
                     (list (gnus-data-make 2 gnus-ticked-mark pos nil 0))))
            (gnus-newsgroup-data-reverse nil)
            (gnus-newsgroup-unreads nil)
            (gnus-newsgroup-unfetched nil)
            (gnus-auto-extend-newsgroup nil)
            (gnus-auto-select-next nil)
            (gnus-auto-select-same nil)
            (gnus-last-article nil)
            (gnus-group-buffer (current-buffer))
            (gnus-summary-display-article-function
             (lambda (id &rest _)
               (setq gnus-current-article id
                     gnus-article-current (cons "test" id))
               (with-current-buffer gnus-article-buffer
                 (let ((inhibit-read-only t))
                   (insert "Subject: Test\n\n"
                           (if (= id 2) "Second body.\n" "First body.\n"))))
               t)))
       (cl-letf (((symbol-function 'gnus-summary-jump-to-group) #'ignore)
                 ((symbol-function 'gnus-summary-search-group) #'ignore)
                 ((symbol-function 'gnus-summary-best-group) #'ignore)
                 ((symbol-function 'gnus-ephemeral-group-p) #'ignore))
         (let ((ems--interactive-fn-name 'gnus-summary-next-page))
           (should
            (equal '("" nil)
                   (emacsvox-test--gnus-output #'gnus-summary-next-article)))
           (should (= gnus-current-article 2))
           (should
            (equal '("" nil)
                   (emacsvox-test--gnus-output #'gnus-summary-prev-article)))
           (should (= gnus-current-article 1)))
         (dolist (step '((gnus-summary-next-article 2 "Second body")
                         (gnus-summary-next-article 2)
                         (gnus-summary-next-unread-article 2)
                         (gnus-summary-first-unread-article 2)
                         (gnus-summary-prev-article 1 "First body")
                         (gnus-summary-prev-article 1)
                         (gnus-summary-goto-last-article 1)))
           (pcase-let* ((`(,command ,number . ,expected) step)
                        (before (window-point window))
                        (wire
                         (car (emacsvox-test--gnus-output
                               (lambda () (call-interactively command))))))
             (should (= number gnus-current-article))
             (if expected
                 (should (string-match-p (car expected) wire))
               (should (= before (window-point window)))
               (should-not (string-match-p "body\\|select-object" wire))))))))))

(ert-deftest emacsvox-gnus-digest-exit-skips-hidden-parent-article ()
  "Leaving a digest can restore a live parent article without displaying it."
  (with-temp-buffer
    (insert "Subject: Digest\n\nOld digest body.\n")
    (let ((parent (current-buffer)))
      (emacsvox-test--gnus-with-page
       (lambda (window)
         (let ((ems--interactive-fn-name 'gnus-summary-next-unread-article))
           (should
            (equal '("" nil)
                   (emacsvox-test--gnus-output
                    (lambda ()
                      (emacsvox--advice-gnus-summary-next-unread-article-around
                       (lambda ()
                         (delete-window window)
                         (setq gnus-article-buffer parent)))))))))))))

(ert-deftest emacsvox-gnus-article-paging-stops-at-parent-summary ()
  "Page feedback belongs to the article, even when Space exits a digest."
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (let (events)
       (cl-letf (((symbol-function 'emacsvox-speak-current-window)
                  (lambda () (push major-mode events)))
                 ((symbol-function 'emacsvox-icon)
                  (lambda (icon) (push icon events)))
                 ((symbol-function 'sit-for) #'ignore))
         (with-selected-window window
           (let ((ems--interactive-fn-name 'gnus-article-goto-next-page))
             (emacsvox--advice-gnus-article-goto-next-page-after)))
         (should (equal events '(gnus-article-mode scroll)))
         (delete-window window)
         (let ((ems--interactive-fn-name 'gnus-article-goto-next-page))
           (emacsvox--advice-gnus-article-goto-next-page-after))
         (should (equal events '(gnus-article-mode scroll))))))))

(defconst emacsvox-test--gnus-article-after-targets
  '(gnus-article-show-summary
    gnus-article-next-page gnus-article-prev-page
    gnus-summary-button-forward gnus-summary-button-backward
    gnus-article-goto-prev-page gnus-article-goto-next-page)
  "Current Gnus article commands with direct after advice.")

(defconst emacsvox-test--gnus-server-after-targets
  '(gnus-server-edit-server
    gnus-group-enter-server-mode gnus-browse-exit)
  "Current Gnus server commands with direct after advice.")

(ert-deftest emacsvox-gnus-article-server-advice-is-directly-registered ()
  "Gnus article and server advice uses native advice directly."
  (dolist
      (target
       (append
        emacsvox-test--gnus-article-after-targets
        emacsvox-test--gnus-server-after-targets))
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should
   (advice-member-p
    #'emacsvox--advice-gnus-article-press-button-around
    'gnus-article-press-button))
  (should
   (advice-member-p
    #'emacsvox--advice-auth-source-do-debug-around
    'auth-source-do-debug)))

(ert-deftest emacsvox-gnus-does-not-create-obsolete-article-server-targets ()
  "Loading the integration does not recreate removed Gnus commands."
  (should-not (fboundp 'gnus-article-next-button))
  (should-not (fboundp 'gnus-server-edit-buffer)))

(ert-deftest emacsvox-gnus-summary-buttons-read-the-article-choice ()
  "Tab and Backtab read the reached article button once, even with messages off."
  (skip-unless (display-graphic-p))
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (let ((summary (selected-window)))
       (with-current-buffer (window-buffer window)
         (let ((inhibit-read-only t))
           (goto-char (point-max))
           (dolist (label '("Open Pear jam" "Apple pie"))
             (let ((start (point)))
               (insert label)
               (gnus-article-add-button start (point) #'ignore)
               (insert "\n")))
           (search-backward "Pear")
           (overlay-put (make-overlay (point) (+ 4 (point))) 'secret t)
           (goto-char (point-min))
           (set-window-point window (point))))
       (dolist (step '(("TAB" "Pear" nil) ("TAB" "Apple" t)
                       ("<backtab>" "Pear" nil)))
         (select-window summary)
         (let* ((emacsvox-speak-messages (nth 2 step))
                (out (emacsvox-test--command-output
                      (lambda () (interactive) (execute-kbd-macro (kbd (car step))))))
                (plan (car (cadr out)))
                (facts (emacsvox-aural-concrete-plan-facts plan)))
           (should (eq window (selected-window)))
           (should (= 1 (length (cadr out))))
           (should (equal '(large-movement)
                          (mapcar #'emacsvox-aural-concrete-action-cue
                                  (emacsvox-aural-concrete-plan-before plan))))
           (should (eq 'button (plist-get facts :message-part-kind)))
           (should (eq 'select (plist-get facts :mail-action-kind)))
           (if (equal (cadr step) "Pear")
               (emacsvox-test--check-live-only out "Pear")
             (should (string-search (cadr step) (car out))))))))))

(ert-deftest emacsvox-gnus-article-press-requires-a-callback ()
  "A successful callback can return nil.  On plain text there is no button."
  (with-temp-buffer
    (gnus-article-mode)
    (let ((inhibit-read-only t) (last-nonmenu-event nil)
          (emacsvox-speak-messages nil) (hits 0))
      (insert "Link plain")
      (gnus-article-add-button 1 5 (lambda (_) (cl-incf hits) nil))
      (goto-char 1)
      (let* ((out (emacsvox-test--command-output #'gnus-article-press-button))
             (plan (car (cadr out))))
        (should (= hits 1))
        (should (equal '(button)
                       (mapcar #'emacsvox-aural-concrete-action-cue
                               (emacsvox-aural-concrete-plan-before plan))))
        (should (equal '(operation-completed)
                       (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))
      (goto-char 7)
      (let* ((out (emacsvox-test--command-output #'gnus-article-press-button))
             (plan (car (cadr out))))
        (should (= hits 1))
        (should (string-search "No button here" (car out)))
        (should-not (emacsvox-aural-concrete-plan-before plan))
        (should (equal '(operation-failed)
                       (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))))))

(ert-deftest emacsvox-gnus-article-page-feedback-is-target-aware ()
  "Only matching article page movement speaks the current window."
  (let ((ems--interactive-fn-name 'gnus-article-prev-page)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-current-window)
               (lambda () (push 'speak-window events))))
      (emacsvox--advice-gnus-article-next-page-after)
      (emacsvox--advice-gnus-article-prev-page-after))
    (should (equal events '(speak-window)))))

(ert-deftest emacsvox-gnus-server-feedback-is-target-aware ()
  "Only matching interactive server navigation speaks the mode line."
  (let ((ems--interactive-fn-name 'gnus-server-edit-server)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'speak-mode-line events))))
      (emacsvox--advice-gnus-browse-exit-after)
      (emacsvox--advice-gnus-server-edit-server-after))
    (should (equal events '(speak-mode-line)))))

(ert-deftest emacsvox-gnus-auth-debug-calls-original-once ()
  "Auth-source debugging preserves one silenced call and its result."
  (let ((emacsvox-speak-messages t)
        (inhibit-message nil)
        (calls 0))
    (should
     (eq
      (emacsvox--advice-auth-source-do-debug-around
       (lambda (&rest arguments)
         (cl-incf calls)
         (should-not emacsvox-speak-messages)
         (should inhibit-message)
         (should (equal arguments '("debug")))
         'debugged)
       "debug")
      'debugged))
    (should (= calls 1))))

(ert-deftest emacsvox-gnus-xoauth-calls-original-once ()
  "XOAuth credential lookup preserves one quiet call and its result."
  (let ((emacsvox-speak-messages t)
        (calls 0))
    (should
     (eq
      (emacsvox--advice-auth-source-xoauth2--file-creds-around
       (lambda (&rest arguments)
         (cl-incf calls)
         (should-not emacsvox-speak-messages)
         (should (equal arguments '("host" "user")))
         'credentials)
       "host" "user")
      'credentials))
    (should (= calls 1))))

(ert-deftest emacsvox-gnus-xoauth-advice-is-deferred ()
  "Optional XOAuth advice is installed only after its package loads."
  (should-not (fboundp 'auth-source-xoauth2--file-creds))
  (unwind-protect
      (progn
        (fset 'auth-source-xoauth2--file-creds #'ignore)
        (emacsvox-gnus--setup-xoauth2-advice)
        (should
         (advice-member-p
          #'emacsvox--advice-auth-source-xoauth2--file-creds-around
          'auth-source-xoauth2--file-creds)))
    (advice-remove
     'auth-source-xoauth2--file-creds
     #'emacsvox--advice-auth-source-xoauth2--file-creds-around)
    (fmakunbound 'auth-source-xoauth2--file-creds)))

(ert-deftest emacsvox-gnus-quotation-voice-does-not-depend-on-other-depths ()
  "A lone triple quote is still level three, whatever face Gnus assigned."
  (require 'gnus-cite)
  (dolist (other '("" "> One\n> One more\n" "> One\n> One more\n>> Two\n>> Two more\n"))
    (with-temp-buffer
      (let ((gnus-article-buffer (current-buffer))
            (gnus-article-current (cons "example" 1))
            (inhibit-read-only t))
        (gnus-article-mode)
        (insert "Subject: A thread\n\n" other ">>> Oldest\n>>> Older\nReply\n")
        (gnus-article-highlight-citation t t)
        (goto-char (point-min))
        (search-forward "Oldest")
        (let* ((source (emacsvox-aural-source-substring (- (point) 6) (point)))
               (text (emacsvox-aural-prepare-text
                      source '(:role message-part :message-part-kind body :events (focus-entered))
                      (emacsvox-aural-capture-context 'gnus 'navigation)))
               (plan (get-text-property 0 emacsvox-aural-concrete-plan-property text))
               (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (equal (plist-get facts :level) 3))
          (should (equal (plist-get facts :events) '(focus-entered)))
          (should (eq (plist-get facts :message-part-kind) 'quotation))
          (should (eq (emacsvox-aural-concrete-content-voice-request
                       (emacsvox-aural-concrete-plan-content plan)) 'lighten-extra)))))))

(ert-deftest emacsvox-gnus-rendered-html-retains-nested-quote-depth ()
  "Render a MIME part and keep the outer depth after a nested quote."
  (skip-unless (libxml-available-p))
  (require 'mm-decode)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "<p>Opening</p><blockquote>First<blockquote>Second "
            "<strong>Strong</strong> <a href='https://example.invalid'>Link</a>"
            "</blockquote>Outer</blockquote><p>Reply</p>")
    (let ((handle (mm-make-handle (current-buffer) '("text/html" (charset . "utf-8")) '8bit)))
      (with-temp-buffer
        (let ((gnus-article-buffer (current-buffer))
              (gnus-article-current (cons "example" 1))
              (inhibit-read-only t) (shr-use-fonts nil) (mm-html-inhibit-images t))
          (gnus-article-mode)
          (insert "Subject: Replies\n\n")
          (mm-shr handle)
          (let* ((text (emacsvox-aural-source-substring (point-min) (point-max)))
                 (prepared (emacsvox-aural-prepare-text text))
                 (body (string-search "Second" prepared))
                 (object (get-text-property body emacsvox-aural-object-property prepared)))
            (should object)
            (dolist (case '(("Opening") ("First" 1) ("Second" 2) ("Strong" 2)
                            ("Link" 2) ("Outer" 1) ("Reply")))
              (let* ((pos (string-search (car case) prepared))
                     (plan (get-text-property pos emacsvox-aural-concrete-plan-property prepared))
                     (facts (emacsvox-aural-concrete-plan-facts plan)))
                (should (equal (plist-get facts :level) (cadr case)))
                (when (equal (cadr case) 2)
                  (should (eq object (emacsvox-aural-concrete-plan-object-id plan))))))))))))

(ert-deftest emacsvox-gnus-quoted-url-follows-the-button-or-the-quotation ()
  "A citation face must not displace a link or break the quotation voice."
  (with-temp-buffer
    (let ((gnus-article-buffer (current-buffer))
          (gnus-article-current (cons "example" 1))
          (inhibit-read-only t))
      (gnus-article-mode)
      (insert "From: test@example.invalid\nSubject: Thread\n"
              "Content-Type: text/plain; charset=utf-8\n\n"
              "Before https://top.invalid/link\n> First https://first.invalid/link\n"
              ">> Second https://second.invalid/link\n>>> Third https://third.invalid/link\n"
              "After reply\n")
      (gnus-article-prepare-display)
      (let ((original (buffer-string)))
        (dolist (enabled '(t nil))
          (let* ((voice-lock-mode enabled)
                 (source (emacsvox-aural-source-substring (point-min) (point-max)))
                 (text (emacsvox-aural-prepare-text
                        source nil (emacsvox-aural-capture-context 'gnus 'navigation))))
            (dolist (case '(("top.invalid" nil default) ("first.invalid" 1 bolden-medium)
                            ("second.invalid" 2 lighten) ("third.invalid" 3 lighten-extra)))
              (ert-info ((format "Voice Lock %S, %s" enabled (car case)))
                (let* ((pos (string-search (car case) text))
                       (plan (emacsvox-aural-concrete-plan-at pos text))
                       (facts (emacsvox-aural-concrete-plan-facts plan)))
                  (should (equal (plist-get facts :level) (cadr case)))
                  (should (eq (emacsvox-aural-concrete-content-voice-request
                               (emacsvox-aural-concrete-plan-content plan))
                              (if enabled 'bolden (nth 2 case)))))))))
        (goto-char (point-min))
        (search-forward "third.invalid")
        (let ((voice-lock-mode t)
              (emacsvox-aural-suppressed-personalities (make-hash-table :test #'equal)))
          (puthash (get-text-property (1- (point)) 'personality)
                   t emacsvox-aural-suppressed-personalities)
          (let* ((source (emacsvox-aural-source-substring (1- (point)) (point)))
                 (plan (emacsvox-aural-concrete-plan-at
                        0 (emacsvox-aural-prepare-text source))))
            (should (eq (emacsvox-aural-concrete-content-voice-request
                         (emacsvox-aural-concrete-plan-content plan)) 'inaudible))))
        (should (equal-including-properties (buffer-string) original))))))

(ert-deftest emacsvox-gnus-summary-line-scrolling-reads-only-new-text ()
  "Return and Meta Return follow the new edge even with a negative count."
  (skip-unless (display-graphic-p))
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (emacsvox-test--gnus-output (lambda () (execute-kbd-macro (kbd "SPC"))))
     (redisplay t)
     (dolist (key '("RET" "M-RET" "C-u 3 RET" "M-- 2 RET" "M-- 2 M-RET" "C-u 0 RET"))
       (ert-info (key)
         (let* ((start (window-start window))
                (end (window-end window t))
                (result (emacsvox-test--gnus-output
                         (lambda () (execute-kbd-macro (kbd key)))))
                (wire (car result)))
           (redisplay t)
           (if (equal key "C-u 0 RET")
               (should (equal result '("" nil)))
             (let* ((back (< (window-start window) start))
                    (text (with-current-buffer (window-buffer window)
                            (if back
                                (buffer-substring-no-properties (window-start window) start)
                              (buffer-substring-no-properties end (window-end window t)))))
                    (plan (should (car (cadr result))))
                    (facts (emacsvox-aural-concrete-plan-facts plan))
                    (context (emacsvox-aural-concrete-plan-context plan)))
               (should (emacsvox-test--gnus-line-numbers text))
               (should (equal (emacsvox-test--gnus-line-numbers text)
                              (emacsvox-test--gnus-line-numbers wire)))
               (should (string-match "scroll" wire))
               (should-not (string-match-p "^s$\\|scroll" wire (match-end 0)))
               (should (eq (plist-get context :module) 'gnus))
               (should (eq (plist-get context :occasion) 'navigation))
               (should (eq (plist-get facts :message-part-kind) 'page))
               (should (eq (plist-get facts :mail-action-kind) 'scroll))
               (should (equal (plist-get facts :events) '(focus-entered)))))))))))

(ert-deftest emacsvox-gnus-summary-boundaries-are-reported-once ()
  "At either edge, keep one status and never replay the unchanged page."
  (skip-unless (display-graphic-p))
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (dolist (end '(nil t))
       (when end
         (with-current-buffer (window-buffer window)
           (goto-char (point-max))
           (set-window-point window (point))
           (set-window-start window (line-beginning-position -4)))
         (redisplay t))
       (dolist (key (if end '("RET" "SPC" "M-- M-RET") '("DEL" "M-RET" "M-- RET")))
         (dolist (echo '(nil t))
           (ert-info ((format "%s with message speech %s" key echo))
             (let* ((before (window-start window))
                    (result
                     (emacsvox-test--gnus-output
                      (lambda ()
                        (let ((emacsvox-speak-messages echo)
                              (emacsvox-last-message nil)
                              (tts-notify-process tts-speaker-process)
                              (gnus-verbose 6))
                          (execute-kbd-macro (kbd key))))))
                    (wire (car result))
                    (notice (if end "End of message" "Beginning of message")))
               (should (= before (window-start window)))
               (should (string-match notice wire))
               (should-not (string-match-p notice wire (match-end 0)))
               (should-not (string-match-p "scroll\\|Line [0-9]" wire))
               (let* ((plan (car (last (cadr result))))
                      (context (emacsvox-aural-concrete-plan-context plan))
                      (facts (emacsvox-aural-concrete-plan-facts plan)))
                 (should (eq (plist-get context :module) 'gnus))
                 (should (eq (plist-get context :occasion) 'navigation))
                 (should (eq (plist-get facts :mail-action-kind) 'scroll))
                 (should (equal (plist-get facts :events) '(operation-failed))))))))))))

(ert-deftest emacsvox-gnus-summary-overscroll-exposes-no-new-lines ()
  "Moving the final lines upwards can leave the end of the article in view."
  (skip-unless (display-graphic-p))
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (with-selected-window window
       (goto-char (point-max))
       (recenter -4))
     (redisplay t)
     (let* ((gnus-article-over-scroll t)
            (start (window-start window))
            (wire (car (emacsvox-test--gnus-output
                        (lambda () (execute-kbd-macro (kbd "RET")))))))
       (should (< start (window-start window)))
       (should (string-match-p "End of message" wire))
       (should-not (string-match-p "scroll\\|Line " wire))))))

(ert-deftest emacsvox-gnus-summary-keeps-a-failed-article-search ()
  "Do not replace a failed move to another article with a page boundary."
  (skip-unless (display-graphic-p))
  (emacsvox-test--gnus-with-page
   (lambda (window)
     (with-selected-window window
       (goto-char (point-max))
       (recenter -3))
     (redisplay t)
     (let ((gnus-summary-stop-at-end-of-message nil)
           (gnus-paging-select-next t)
           (gnus-summary-goto-unread 'always)
           called)
       (cl-letf (((symbol-function 'gnus-summary-next-unread-article)
                  (lambda (&rest _) (setq called t) (message "No more articles"))))
         (let ((wire (car (emacsvox-test--gnus-output
                           (lambda ()
                             (let ((emacsvox-speak-messages t)
                                   (emacsvox-last-message nil)
                                   (tts-notify-process tts-speaker-process))
                               (call-interactively (key-binding (kbd "SPC")))))))))
           (should called)
           (should (string-match-p "No more articles" wire))
           (should-not (string-match-p "End of message\\|scroll\\|Line " wire))))))))

(ert-deftest emacsvox-gnus-gmail-search-confirms-only-a-selected-group ()
  "Keep the opening cue with the results and skip it for a failed search."
  (save-window-excursion
    (with-temp-buffer
      (let ((group (current-buffer))
            (user-mail-address "mail@example.invalid")
            (emacsvox-speak-messages nil))
        (with-temp-buffer
          (let ((results (current-buffer)))
            (rename-buffer (generate-new-buffer-name "Fruit results"))
            (dolist (hit '(nil t))
              (cl-letf (((symbol-function 'gnus-group-group-name) (lambda () "INBOX"))
                        ((symbol-function 'gnus-group-read-ephemeral-search-group)
                         (lambda (&rest _)
                           (when hit
                             (switch-to-buffer results)
                             "nnselect-fruit"))))
                (dolist (cmd '(emacsvox-gnus-personal-gmail-recent
                               emacsvox-gnus-personal-gmail-last-week))
                  (switch-to-buffer group)
                  (let ((wire (car (emacsvox-test--command-output cmd))))
                    (if hit
                        (let ((open (string-search "open-object" wire)))
                          (should open)
                          (should (string-search "Fruit results" wire open))
                          (should-not (string-search "\ns\n" wire open)))
                      (should (equal "" wire)))))))))))))

(ert-deftest emacsvox-gnus-html-quotation-in-a-message-reply ()
  "Message adds one depth to a quoted article, including indented HTML and links."
  (skip-unless (libxml-available-p))
  (require 'mm-decode)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "<p>Opening</p><blockquote>First<blockquote>Second "
            "<a href='https://example.invalid'>Link</a>"
            "</blockquote>Outer</blockquote><p>Ending</p>")
    (let ((handle (mm-make-handle (current-buffer) '("text/html" (charset . "utf-8")) '8bit)))
      (with-temp-buffer
        (let ((gnus-article-buffer (current-buffer))
              (gnus-article-current (cons "example" 1))
              (inhibit-read-only t) (shr-use-fonts nil) (mm-html-inhibit-images t))
          (gnus-article-mode)
          (insert "From: Author <author@example.invalid>\nSubject: Replies\n\n")
          (mm-shr handle)
          (dolist (plain '(nil t))
            (with-temp-buffer
              (let ((message-auto-save-directory nil)) (message-mode))
              (setq-local buffer-file-name nil message-kill-buffer-query nil
                          message-reply-buffer gnus-article-buffer
                          message-cite-function #'message-cite-original-without-signature
                          message-citation-line-function nil message-yank-prefix "> ")
              ;; The separator can be the first line of a draft.
              (insert mail-header-separator "\n")
              (message-yank-original plain)
              (goto-char (point-min))
              (pcase-dolist (`(,word ,level)
                             '(("Opening" 0) ("First" 1) ("Second" 2)
                               ("Link" 2) ("Outer" 1) ("Ending" 0)))
                (search-forward word)
                (let* ((expected (if plain (and (> level 0) level) (1+ level)))
                       (word-start (- (point) (length word)))
                       (text (emacsvox-aural-source-substring word-start (point))))
                  (should (equal (plist-get (get-text-property
                                             0 emacsvox-aural-facts-property text) :level)
                                 expected))
                  (unless plain
                    (let ((line (emacsvox-aural-source-substring
                                 (line-beginning-position) (point))))
                      (should (equal (plist-get (get-text-property
                                                 0 emacsvox-aural-facts-property line) :level)
                                     expected)))))))))))))

(ert-deftest emacsvox-gnus-gmail-search-keeps-quotes-and-backslashes ()
  "Pass one quoted Gmail expression through the Gnus search parser."
  (require 'gnus-search)
  (let ((gnus-group-marked nil)
        (emacsvox-speak-messages nil)
        (engine (gnus-search-imap))
        submitted)
    (cl-letf (((symbol-function 'gnus-group-group-name) (lambda () "INBOX"))
              ((symbol-function 'gnus-server-server-name) (lambda () nil))
              ((symbol-function 'gnus-group-native-p) (lambda (_) t))
              ((symbol-function 'gnus-group-server) (lambda (_) "nnimap:local"))
              ((symbol-function 'gnus-group-read-ephemeral-group)
               (lambda (_group _method _activate _quit _number _select params &rest _)
                 (let* ((spec (alist-get 'nnselect-specs params))
                        (args (alist-get 'nnselect-args spec))
                        (query (gnus-search-prepare-query (alist-get 'search-query-spec args))))
                   (setq submitted (gnus-search-make-query-string engine query))
                   nil))))
      (gm-nnir-group-make-gmail-group "subject:\"red pears\" filename:folder\\draft")
      (should (equal submitted
                     "X-GM-RAW \"subject:\\\"red pears\\\" filename:folder\\\\draft\""))
      (gm-nnir-group-make-gmail-group "subject:fruit")
      (should (equal submitted "X-GM-RAW \"subject:fruit\"")))))

(ert-deftest emacsvox-gnus-gmail-search-rejects-incomplete-command-lines ()
  "Reject a line break or null before selecting a group or submitting the query."
  (let (submitted)
    (cl-letf (((symbol-function 'gnus-group-group-name) (lambda () "INBOX"))
              ((symbol-function 'gnus-group-read-ephemeral-search-group)
               (lambda (&rest _) (setq submitted t))))
      (dolist (separator '("\r" "\n" "\r\n" "\0"))
        (let* ((query (concat "subject:PrivateName" separator "more"))
               (err (should-error (funcall-interactively #'gm-nnir-group-make-gmail-group query)
                                  :type 'user-error))
               (notice (error-message-string err)))
          (should (string-search "one line" notice))
          (should (string-search "null" notice))
          (should-not (string-search "PrivateName" notice))
          (should-not submitted))))))

(provide 'emacsvox-gnus-tests)
;;; emacsvox-gnus-tests.el ends here
