;;; emacsvox-calendar-tests.el --- Calendar advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Calendar advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'diary-lib)
(require 'holidays)
(require 'gmaps)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-calendar.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--calendar-advice
  '((calendar-exchange-point-and-mark :after
     emacsvox--advice-calendar-exchange-point-and-mark-after)
    (calendar-set-mark :after emacsvox--advice-calendar-set-mark-after)
    (diary-fancy-display :around
     emacsvox--advice-diary-fancy-display-around)
    (diary-simple-display :around
     emacsvox--advice-diary-simple-display-around)
    (diary-list-entries :around
     emacsvox--advice-diary-list-entries-around)
    (diary-add-to-list :around emacsvox--advice-diary-add-to-list-around)
    (diary-view-entries :around
     emacsvox--advice-diary-view-entries-around)
    (calendar-mark-visible-date :after
     emacsvox--advice-calendar-mark-visible-date-after)
    (calendar-unmark :after emacsvox-calendar--clear-mark-voices)
    (calendar :after emacsvox--advice-calendar-after)
    (calendar-goto-date :around emacsvox--advice-calendar-goto-date-around)
    (calendar-goto-today :around emacsvox--advice-calendar-goto-today-around)
    (calendar-backward-day :around
     emacsvox--advice-calendar-backward-day-around)
    (calendar-forward-day :around
     emacsvox--advice-calendar-forward-day-around)
    (calendar-backward-week :around
     emacsvox--advice-calendar-backward-week-around)
    (calendar-forward-week :around
     emacsvox--advice-calendar-forward-week-around)
    (calendar-backward-month :around
     emacsvox--advice-calendar-backward-month-around)
    (calendar-forward-month :around
     emacsvox--advice-calendar-forward-month-around)
    (calendar-backward-year :around
     emacsvox--advice-calendar-backward-year-around)
    (calendar-forward-year :around
     emacsvox--advice-calendar-forward-year-around)
    (calendar-beginning-of-week :around
     emacsvox--advice-calendar-beginning-of-week-around)
    (calendar-beginning-of-month :around
     emacsvox--advice-calendar-beginning-of-month-around)
    (calendar-beginning-of-year :around
     emacsvox--advice-calendar-beginning-of-year-around)
    (calendar-end-of-week :around
     emacsvox--advice-calendar-end-of-week-around)
    (calendar-end-of-month :around
     emacsvox--advice-calendar-end-of-month-around)
    (calendar-end-of-year :around
     emacsvox--advice-calendar-end-of-year-around)
    (calendar-scroll-left :around emacsvox--advice-calendar-scroll-left-around)
    (calendar-scroll-right :around emacsvox--advice-calendar-scroll-right-around)
    (calendar-other-month :around emacsvox--advice-calendar-other-month-around)

    (calendar-exit :after emacsvox--advice-calendar-exit-after)
    (calendar-read :around emacsvox--advice-calendar-read-around)
    (diary-mark-entries :around
     emacsvox--advice-diary-mark-entries-around)
    (appt-add :around emacsvox--advice-appt-add-around)
    (calendar-sunrise-sunset :around
     emacsvox--advice-calendar-sunrise-sunset-around))
  "Native advice registrations in the Calendar integration.")

(ert-deftest emacsvox-calendar-advice-is-directly-registered ()
  "Calendar advice uses current Emacs APIs and uses native advice directly."
  (dolist (entry emacsvox-test--calendar-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-calendar-marked-date-uses-the-active-palette ()
  "Marked dates use native speech and retain explicit user voice choices."
  (let ((emacsvox-aural-voice-palette-registry
         (copy-hash-table emacsvox-aural-voice-palette-registry))
        (emacsvox-aural-voice-palette-override 'calendar-test)
        (voice-lock-mode t))
    (emacsvox-aural-register-voice-palette-data
     '(:schema-version 3 :id calendar-test :summary "Calendar test voices"
       :parent acss-default :routing owned
       :entries ((bolden :personality voice-animate :choices nil))))
    (dolist (marked '(t nil))
      (dolist (personality '(voice-bolden voice-lighten nil))
        (let ((emacsvox-calendar-mark-personality personality)
              requests)
          (cl-letf (((symbol-function 'calendar-cursor-to-date)
                     (lambda (&rest _) '(9 8 2026)))
                    ((symbol-function 'calendar-date-string)
                     (lambda (_) "Tuesday"))
                    ((symbol-function 'emacsvox-calendar-entry-marked-p)
                     (lambda () marked))
                    ((symbol-function 'tts-speak-using-voice)
                     (lambda (&rest _) (ert-fail "Bypassed native speech")))
                    ((symbol-function 'tts-speak)
                     (lambda (text)
                       (should (equal text "Tuesday"))
                       (let* ((prepared (emacsvox-aural-prepare-text text))
                              (content (emacsvox-aural-concrete-plan-content
                                        (emacsvox-aural-concrete-plan-at
                                         0 prepared))))
                         (push (emacsvox-aural-concrete-content-voice-request
                                content) requests)))))
            (emacsvox-calendar-speak-date))
          (should (equal requests
                         (list (or (and marked
                                        (pcase personality
                                          ('voice-bolden 'bolden)
                                          ('voice-lighten 'lighten)
                                          (_ personality)))
                                   'default)))))))))

(ert-deftest emacsvox-calendar-movement-feedback-is-target-aware ()
  "Only the interactive movement reports the final date and a single cue."
  (emacsvox-test--with-calendar
   (lambda ()
     (calendar-set-mark nil)
     (calendar-forward-month 1)
     (let* ((result (emacsvox-test--command-output #'calendar-exchange-point-and-mark))
            (text (car result)))
       (should (equal (calendar-cursor-to-date) '(1 2 2025)))
       (should (string-search "January 2" text))
       (should (= (length (cadr result)) 2)))
     (let ((result (emacsvox-test--command-output #'calendar-forward-month 0)))
       (should (= (length (cadr result)) 1))
       (should (string-search "January 2" (car result)))))))

(ert-deftest emacsvox-calendar-scroll-announces-months-and-destination ()
  "Report a changed view even when scrolling keeps the selected date."
  (emacsvox-test--with-calendar
   (lambda ()
     (let ((last-nonmenu-event nil))
       (calendar-other-month 1 2025)
       (let ((text (car (emacsvox-test--command-output #'calendar-scroll-left))))
         (should (equal (calendar-cursor-to-date) '(1 2 2025)))
         (should (string-search "March 2025" text))
         (should (string-search "January 2" text)))
       (let* ((page (key-binding (kbd "C-v")))
              (text (car (emacsvox-test--command-output page)))
              (date (calendar-cursor-to-date)))
         (should-not (equal date '(1 2 2025)))
         (should (string-search (calendar-month-name (car date)) text)))))))

(ert-deftest emacsvox-calendar-read-calls-original-once-and-records-result ()
  "Calendar input is read once, cached, and returned unchanged."
  (let ((calls 0)
        (emacsvox-calendar-user-input nil))
    (should
     (eq
      'read-result
      (emacsvox--advice-calendar-read-around
       (lambda (&rest args)
         (cl-incf calls)
         (should (equal args '("Prompt: " acceptable "initial")))
         'read-result)
       "Prompt: " 'acceptable "initial")))
    (should (= calls 1))
    (should (eq emacsvox-calendar-user-input 'read-result))))

(ert-deftest emacsvox-calendar-diary-marking-calls-original-once-silenced ()
  "Diary marking runs once with speech messages inhibited."
  (let ((calls 0)
        observed-speech-state)
    (should
     (eq
      'mark-result
      (emacsvox--advice-diary-mark-entries-around
       (lambda (&rest args)
         (cl-incf calls)
         (setq observed-speech-state emacsvox-speak-messages)
         (should (equal args '(redraw)))
         'mark-result)
       'redraw)))
    (should (= calls 1))
    (should-not observed-speech-state)))

(ert-deftest emacsvox-calendar-diary-display-preserves-result-and-message-state ()
  "Diary display runs once with the intended interactive message state."
  (let ((calls 0)
        observed)
    (let ((ems--interactive-fn-name 'diary-fancy-display))
      (should
       (eq
        'display-result
        (emacsvox--advice-diary-fancy-display-around
         (lambda (&rest args)
           (cl-incf calls)
           (setq observed (list emacsvox-speak-messages args))
           'display-result)
         'entry))))
    (should (= calls 1))
    (should (equal observed '(nil (entry)))))
  (dolist (state '(nil t))
    (let ((emacsvox-speak-messages state) (observed 'unset))
      (emacsvox--advice-diary-fancy-display-around
       (lambda (&rest _)
         (setq observed emacsvox-speak-messages))
       'entry)
      (should (eq state observed)))))

(ert-deftest emacsvox-calendar-diary-view-uses-symbolic-punctuation ()
  "Diary speech uses symbolic punctuation and restores the prior mode."
  (let ((diary-buffer (generate-new-buffer "*Fancy Diary Entries*"))
        (ems--interactive-fn-name 'diary-view-entries)
        (tts-punctuation-mode 'all)
        (tts-speaker-process 'speaker)
        events)
    (unwind-protect
        (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
                  ((symbol-function 'tts--protocol-set-punctuations)
                   (lambda (setting)
                     (push (list 'punctuation setting) events)))
                  ((symbol-function 'emacsvox-speak-buffer)
                   (lambda ()
                     (push (list 'speak tts-punctuation-mode) events))))
          (emacsvox--advice-diary-view-entries-around
           (lambda () '(((1 2 2025) "Appointment")))))
      (kill-buffer diary-buffer))
    (should
     (equal
      (nreverse events)
      '((punctuation some) (speak some) (punctuation all))))
    (should (eq tts-punctuation-mode 'all))))

(ert-deftest emacsvox-calendar-mark-visible-date-uses-explicit-date ()
  "Calendar marking receives DATE directly."
  (let (seen)
    (cl-letf (((symbol-function 'calendar-date-is-valid-p)
               (lambda (date)
                 (setq seen date)
                 nil)))
      (emacsvox--advice-calendar-mark-visible-date-after '(7 23 2026)))
    (should (equal seen '(7 23 2026)))))

(ert-deftest emacsvox-calendar-appt-add-confirms-only-a-new-pending-alarm ()
  "Past and duplicate appointments do not set a new alarm."
  (let ((appt-timer t) (appt-time-msg-list nil)
        (now (decode-time (encode-time 0 0 12 2 1 2025)))
        (decode (symbol-function 'decode-time)))
    (cl-letf (((symbol-function 'decode-time)
               (lambda (&rest args) (if args (apply decode args) now))))
      (dolist (case '(("09:30" nil) ("13:30" t) ("13:30" nil)))
        (let ((answers (list (car case) "Standup" "")))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers))))
            (let ((out (emacsvox-test--command-output #'appt-add)))
              (should (eq (cadr case) (and (string-search "Set alarm" (car out)) t)))
              (when (cadr case)
                (should (string-search "Standup at 13:30" (car out))))))))
      (should (= (length appt-time-msg-list) 2)))))

(ert-deftest emacsvox-calendar-appointment-times-stay-with-their-messages ()
  "Match each appointment to its delay and preserve the visual display."
  (let ((appt-buffer-name (generate-new-buffer-name "*Test Appointments*"))
        (emacsvox-speak-messages nil) (inhibit-message nil) spoken)
    (save-window-excursion
      (unwind-protect
          (progn
            (let ((emacsvox--message-presenter
                   (lambda (_args text) (when (and (stringp text) (string-search "Orchard" text))
                                          (setq spoken text))
                     t)))
              (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
                (emacsvox-appt-speak-appointment
                 '("0" "7") "January 2" '("Orchard" "Study"))))
            (should (string-search "Appointment now. Orchard" spoken))
            (should (string-search "Appointment in 7 minutes. Study" spoken))
            (let ((out (emacsvox-test--command-output #'emacsvox-appt-repeat-announcement)))
              (should (string-search "Orchard" (car out)))
              (should (string-search "Study" (car out))))
            (emacsvox-appt-delete-display)
            (let ((out (emacsvox-test--command-output #'emacsvox-appt-repeat-announcement)))
              (should (string-search "No appointments" (car out)))
              (should-not (string-search "Study" (car out)))))
        (when (get-buffer appt-buffer-name) (kill-buffer appt-buffer-name))))))

(ert-deftest emacsvox-calendar-sunrise-programmatic-call-runs-original-once ()
  "Programmatic sunrise lookup preserves one original call and its result."
  (let ((calls 0)
        (gmaps-my-address "Sydney"))
    (should
     (eq
      'sun-result
      (emacsvox--advice-calendar-sunrise-sunset-around
       (lambda (&rest args)
         (cl-incf calls)
         (should (equal args '(argument)))
         'sun-result)
       'argument)))
    (should (= calls 1))))

(defun emacsvox-test--with-calendar (function)
  "Run FUNCTION in a fresh calendar with a temporary diary."
  (let ((diary-file (make-temp-file "diary-test" nil nil
                                    "1/2/2025 Orchard visit\n1/9/2025 Study time\n"))
        (calendar-buffer (generate-new-buffer-name "*Test Calendar*"))
        (diary-fancy-buffer (generate-new-buffer-name "*Test Diary*"))
        (calendar-date-style 'american)
        (calendar-view-diary-initially-flag nil)
        (calendar-mark-diary-entries-flag nil)
        (calendar-mark-holidays-flag nil)
        (calendar-view-holidays-initially-flag nil)
        (calendar-holidays nil)
        (calendar-mark-ring nil)
        (diary-display-function #'diary-fancy-display)
        (diary-list-include-blanks nil)
        (emacsvox-speak-messages nil))
    (unwind-protect
        (save-window-excursion
          (calendar)
          (switch-to-buffer calendar-buffer)
          (calendar-goto-date '(1 2 2025))
          (funcall function))
      (dolist (buffer (list (get-buffer calendar-buffer)
                            (get-buffer diary-fancy-buffer)
                            (find-buffer-visiting diary-file)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (set-buffer-modified-p nil)
            (kill-buffer))))
      (delete-file diary-file))))

(ert-deftest emacsvox-calendar-date-prompt-keeps-point-between-dates ()
  "Offer the nearest date without moving point, even on cancellation."
  (emacsvox-test--with-calendar
   (lambda ()
     (calendar-goto-date '(2 29 2024))
     (dolist (position (list (point) (pos-bol) (point-max)))
       (goto-char position)
       (pcase-let* ((`(,month ,day ,year) (save-excursion (calendar-cursor-to-nearest-date)))
                    (expected (format "%04d-%02d-%02d" year month day)))
         (cl-letf (((symbol-function 'read-from-minibuffer)
                    (lambda (_prompt initial &rest _) initial)))
           (should (equal (emacsvox-speak-year-month-date) expected)))
         (should (= (point) position))
         (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) (signal 'quit nil))))
           (should (eq (condition-case nil (emacsvox-speak-year-month-date)
                         (quit 'cancelled))
                       'cancelled)))
         (should (= (point) position)))))))

(ert-deftest emacsvox-calendar-diary-view-reads-only-this-date ()
  "Read each display's result even when the previous page still exists."
  (emacsvox-test--with-calendar
   (lambda ()
     (should (eq (key-binding "v") 'diary-view-entries))
     (dolist (display '(diary-fancy-display diary-simple-display))
       (let ((diary-display-function display))
         (dolist (case '(((1 2 2025) "Orchard" "Study")
                         ((1 3 2025) "No diary entries" "Orchard")
                         ((1 9 2025) "Study" "Orchard")
                         ((1 10 2025) "No diary entries" "Study" t)))
           (switch-to-buffer calendar-buffer)
           (calendar-goto-date (car case))
           (let* ((diary-list-include-blanks (nth 3 case))
                  (out (emacsvox-test--command-output #'diary-view-entries)))
             (should (string-search (cadr case) (car out)))
             (should-not (string-search (nth 2 case) (car out))))))))))

(ert-deftest emacsvox-calendar-diary-view-keeps-speech-marks-and-link ()
  "Preserve protected and silent words when listing and visiting an entry."
  (emacsvox-test--with-calendar
   (lambda ()
     (let ((source (find-file-noselect diary-file)))
       (with-current-buffer source
         (goto-char (point-min))
         (search-forward "Orchard")
         (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
         (search-forward "visit")
         (with-silent-modifications
           (put-text-property (match-beginning 0) (point) 'personality 'inaudible)))
       (cl-letf (((default-value 'voice-lock-mode) t))
         (dolist (display '(diary-simple-display diary-fancy-display))
           (switch-to-buffer calendar-buffer)
           (let* ((diary-display-function display)
                  (out (emacsvox-test--command-output #'diary-view-entries)))
             (emacsvox-test--check-live-only out "Orchard")
             (should-not (string-search "visit" (car out)))))
         (switch-to-buffer diary-fancy-buffer)
         (goto-char (point-min))
         (search-forward "Orchard")
         (backward-char)
         (emacsvox-test--check-live-only
          (emacsvox-test--command-output #'emacsvox-speak-line) "Orchard")
         (button-activate (button-at (point)))
         (should (eq (current-buffer) source))
         (should (looking-at-p "Orchard")))))))

(ert-deftest emacsvox-calendar-mark-keeps-point-and-restores-voice ()
  "Updating another date must neither select it nor leave its voice behind."
  (emacsvox-test--with-calendar
   (lambda ()
     (let ((emacsvox-calendar-mark-personality 'voice-lighten)
           (date '(1 9 2025))
           (original (point)))
       (save-excursion
         (calendar-goto-date date)
         (with-silent-modifications
           (put-text-property (point) (1+ (point)) 'personality 'voice-monotone)))
       (dolist (marker '(diary holiday "*" (:foreground "green")))
         (calendar-mark-visible-date date marker)
         (should (= (point) original))
         (save-excursion
           (calendar-goto-date date)
           (should (eq (get-text-property (point) 'personality) 'voice-lighten))
           (calendar-unmark)
           (should (eq (get-text-property (point) 'personality) 'voice-monotone))
           (should-not (get-text-property (1- (point)) 'personality))))))))

(ert-deftest emacsvox-calendar-day-counts-speak-once ()
  "Report native counts with message speech both on and off."
  (emacsvox-test--with-calendar
   (lambda ()
     (let ((calendar-mark-ring '((1 6 2025))))
       (dolist (enabled '(t nil))
         (let ((emacsvox-speak-messages enabled) (inhibit-message nil))
           (dolist (case '((calendar-count-days-region "5 days")
                           (calendar-print-day-of-year "363 days remaining")))
             (let ((out (emacsvox-test--command-output (car case))))
               (should (string-search (cadr case) (car out)))
               (should (= (length (cadr out)) 1))))
           (cl-letf (((symbol-function 'tts-speak)
                      (lambda (&rest _) (ert-fail "Noninteractive count spoke"))))
             (should (stringp (calendar-count-days-region))))))))))

(ert-deftest emacsvox-calendar-holidays-read-current-message-or-display ()
  "A long list, a short result and an empty search all have distinct feedback."
  (emacsvox-test--with-calendar
   (lambda ()
     (let ((holiday-buffer (generate-new-buffer-name "*Test Holidays*"))
           (last-nonmenu-event nil)
           (emacsvox-speak-messages t)
           (inhibit-message nil)
           (calendar-holidays
            (list (list 'holiday-fixed 1 2
                        (concat "Orchard festival" (make-string (frame-width) ?a)))
                  '(holiday-fixed 1 3 "Harvest day"))))
       (unwind-protect
           (progn
             (let ((out (emacsvox-test--command-output #'calendar-cursor-holidays)))
               (should (string-search "Orchard" (car out)))
               (should-not (string-search "Checking" (car out))))
             (switch-to-buffer calendar-buffer)
             (calendar-goto-date '(1 3 2025))
             (let ((out (emacsvox-test--command-output #'calendar-cursor-holidays)))
               (should (string-search "Harvest day" (car out)))
               (should (= (length (cadr out)) 1)))
             (let* ((calendar-holidays nil)
                    (out (emacsvox-test--command-output #'calendar-list-holidays)))
               (should-not (string-search "Orchard" (car out)))
               (should (string-search "none found" (car out)))))
         (when (get-buffer holiday-buffer) (kill-buffer holiday-buffer)))))))

(ert-deftest emacsvox-calendar-insert-announces-the-new-diary-entry ()
  "Read the actual diary line and the newly entered repeat interval."
  (emacsvox-test--with-calendar
   (lambda ()
     (let ((last-nonmenu-event nil)
           (emacsvox-calendar-user-input 999)
           (calendar-mark-ring '((1 6 2025))))
       (cl-letf (((symbol-function 'calendar-read-sexp) (lambda (&rest _) 11)))
         (dolist (case '((diary-insert-entry "2025")
                         (diary-insert-weekly-entry "Thursday")
                         (diary-insert-monthly-entry "Monthly diary entry for 2")
                         (diary-insert-yearly-entry "January 2")
                         (diary-insert-anniversary-entry "Anniversary entry")
                         (diary-insert-block-entry "January 6")
                         (diary-insert-cyclic-entry "every 11 days")))
           (switch-to-buffer calendar-buffer)
           (let ((out (emacsvox-test--command-output (car case))))
             (should (buffer-modified-p (find-buffer-visiting diary-file)))
             (should (string-search (cadr case) (car out)))
             (should (= (length (cadr out)) 2)))))))))

(ert-deftest emacsvox-calendar-refused-entry-has-no-open-cue ()
  "Do not announce an entry before the diary accepts it."
  (emacsvox-test--with-calendar
   (lambda ()
     (let (icons)
       (cl-letf (((symbol-function 'emacsvox-icon)
                  (lambda (icon &rest _) (push icon icons)))
                 ((symbol-function 'diary-make-entry)
                  (lambda (&rest _) (user-error "Refused"))))
         (should-error (call-interactively #'diary-insert-weekly-entry) :type 'user-error)
         (should-not icons))))))

(ert-deftest emacsvox-calendar-sunrise-uses-only-a-matching-address ()
  "Do not label another location's sunrise with the home address."
  (emacsvox-test--with-calendar
   (lambda ()
     (let* ((gmaps-my-address (propertize "Orchard" 'secret t))
            (gmaps-my-location (make-gmaps--location
                                :address gmaps-my-address
                                :lat-lng '((lat . 56.0) (lng . 7.0))))
            (calendar-latitude 15.0) (calendar-longitude 10.0)
            (calendar-time-zone 0) (calendar-location-name "Existing place")
            (last-nonmenu-event nil))
       (cl-letf (((symbol-function 'gmaps-address-geocode)
                  (lambda (&rest _) (ert-fail "Looked up a cached location"))))
         (let ((out (emacsvox-test--command-output #'calendar-sunrise-sunset)))
           (should (string-search "Existing place" (car out)))
           (should-not (string-search "Orchard" (car out))))
         (emacsvox-calendar-setup-sunrise-sunset)
         (should (= calendar-latitude 56.0))
         (should (= calendar-longitude 7.0))
         (let ((out (emacsvox-test--command-output #'calendar-sunrise-sunset)))
           (should-not (string-search "Existing place" (car out)))
           (emacsvox-test--check-live-only out "Orchard")))))))

(ert-deftest emacsvox-calendar-sunrise-request-respects-the-explicit-offset ()
  "An explicit offset and address take precedence over the home settings."
  (let ((calendar-location-name "Existing place")
        (calendar-daylight-savings-starts '(list 1 1 year))
        (calendar-daylight-savings-ends '(list 10 1 year))
        (calendar-daylight-time-zone-name "HomeDST")
        (address (propertize "Orchard" 'secret t)))
    (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) address))
              ((symbol-function 'gmaps-address-geocode)
               (lambda (_) '((lat . 56.0) (lng . 7.0))))
              ((symbol-function 'solar-get-number) (lambda (&rest _) 0))
              ((symbol-function 'calendar-current-date) (lambda () '(1 2 2025))))
      (let ((out (emacsvox-test--command-output #'emacsvox-calendar-sunrise-sunset)))
        (emacsvox-test--check-live-only out "Orchard")
        (should (string-search "UTC" (car out)))
        (should-not (string-search "HomeDST" (car out)))
        (should-not (string-search "Existing place" (car out)))))))

(provide 'emacsvox-calendar-tests)
;;; emacsvox-calendar-tests.el ends here
