;;; emacsvox-speak-command-tests.el --- Core reading command contracts -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Behavior coverage for commands extracted from the core reading library.

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'repeat)
(require 'emacsvox-advice)

(ert-deftest emacsvox-speak-help-graphical-new-window-has-content ()
  "Help speaks text immediately, before a new window has been redisplayed."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((old-help (get-buffer "*Help*"))
           (old-name (and old-help (with-current-buffer old-help
                                    (rename-buffer " *saved help*" t))))
           (help (get-buffer-create "*Help*"))
           spoken)
      (unwind-protect
          (progn
            (with-current-buffer help
              (insert "Review this complete explanation.\n")
              (help-mode))
            (cl-letf (((symbol-function 'tts-speak)
                       (lambda (text) (push (substring-no-properties text) spoken)))
                      ((symbol-function 'emacsvox-icon) #'ignore))
              (call-interactively #'emacsvox-speak-help))
            (should (eq (current-buffer) help))
            (should (cl-some (lambda (text)
                               (string-match-p "Review this complete explanation" text))
                             spoken)))
        (kill-buffer help)
        (when old-name (with-current-buffer old-help (rename-buffer "*Help*")))))))

(ert-deftest emacsvox-speak-completion-graphical-candidates-and-return ()
  "Read real completion candidates, navigate with Space and return with C-o."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((reference (generate-new-buffer " *reading completion reference*"))
          (previous-completions (get-buffer "*Completions*"))
          spoken)
      (unwind-protect
          (cl-letf (((symbol-function 'tts-speak)
                     (lambda (text) (push (substring-no-properties text) spoken)))
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-speak-line) #'ignore))
            (switch-to-buffer reference)
            (insert "draft")
            (with-output-to-temp-buffer "*Completions*"
              (display-completion-list '("alpha" "beta")))
            (let ((window (get-buffer-window "*Completions*")))
              (should (window-live-p window))
              (with-selected-window window
                (setq-local completion-reference-buffer nil)
                (goto-char (point-min))
                (next-completion 1)
                (should (equal (emacsvox-get-current-completion) "alpha"))
                (call-interactively (key-binding " "))
                (should (equal (emacsvox-get-current-completion) "beta"))
                (should (equal (car spoken) "beta"))
                (setq-local completion-reference-buffer reference)
                (should (eq (key-binding (kbd "C-o"))
                            #'emacsvox-switch-to-reference-buffer))
                (call-interactively (key-binding (kbd "C-o")))
                (should (eq (current-buffer) reference))
                (should (equal (buffer-string) "draft")))))
        (unless previous-completions
          (when (get-buffer "*Completions*") (kill-buffer "*Completions*")))
        (kill-buffer reference)))))

(ert-deftest emacsvox-speak-notification-history-retains-newest-lines ()
  "Keep the newest history entries and recreate a killed history buffer."
  (let ((emacsvox-notifications-buffer (generate-new-buffer " *history test*")))
    (unwind-protect
        (progn
          (dotimes (index (+ emacsvox-notifications-max 3))
            (emacsvox-log-notification (number-to-string index)))
          (emacsvox-notifications-truncate)
          (with-current-buffer emacsvox-notifications-buffer
            (should (= (count-lines (point-min) (point-max))
                       emacsvox-notifications-max))
            (should (string-prefix-p "3\n" (buffer-string))))
          (kill-buffer emacsvox-notifications-buffer)
          (cl-letf (((symbol-function 'emacsvox--notifications-init)
                     (lambda () (generate-new-buffer " *history replacement*"))))
            (emacsvox-log-notification "new history"))
          (with-current-buffer emacsvox-notifications-buffer
            (should (equal (buffer-string) "new history\n"))))
      (when (buffer-live-p emacsvox-notifications-buffer)
        (kill-buffer emacsvox-notifications-buffer)))))

(ert-deftest emacsvox-speak-message-cache-replay-preserves-text ()
  "Interactive cached replay also makes the text available for yanking."
  (let ((emacsvox-last-message "cached message")
        (current-prefix-arg '(4))
        (kill-ring nil)
        spoken)
    (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text)))
              ((symbol-function 'called-interactively-p) (lambda (&rest _) t)))
      (funcall-interactively #'emacsvox-speak-message-again t)
      (should (equal spoken "cached message"))
      (should (equal (car kill-ring) "cached message")))))

(ert-deftest emacsvox-speak-pip-uses-available-notification-service ()
  "Use Piper when loaded and the notification stream otherwise."
  (let ((original-featurep (symbol-function 'featurep))
        available spoken)
    (cl-letf (((symbol-function 'pip-speak)
               (lambda (text) (push (cons 'piper text) spoken)))
              ((symbol-function 'tts-notify)
               (lambda (text) (push (cons 'notification text) spoken)))
              ((symbol-function 'featurep)
               (lambda (feature &optional subfeature)
                 (if (eq feature 'pip) available
                   (funcall original-featurep feature subfeature)))))
      (emacsvox-pip "fallback")
      (setq available t)
      (emacsvox-pip "piper")
      (should (equal spoken '((piper . "piper") (notification . "fallback")))))))

(ert-deftest emacsvox-speak-date-collector-uses-calendar-date ()
  "Calendar date collection offers the selected date in each requested format."
  (with-temp-buffer
    (setq major-mode 'calendar-mode)
    (cl-letf (((symbol-function 'calendar-cursor-to-nearest-date)
               (lambda () '(2 29 2024)))
              ((symbol-function 'read-from-minibuffer)
               (lambda (_prompt initial &rest _) initial)))
      (should (equal (emacsvox-speak-read-date-year/month/date) "2024/02/29"))
      (should (equal (emacsvox-speak-date-YearMonthDate) "20240229"))
      (should (equal (emacsvox-speak-date-month/date) "02/29"))
      (should (equal (emacsvox-speak-year-month-date) "2024-02-29")))))

(ert-deftest emacsvox-speak-time-uses-main-stream-and-keeps-history ()
  "The time key uses main speech while preserving history and replay."
  (require 'emacsvox-keymap)
  (let ((emacsvox-speak-time-format "%H:%M on %Y-%m-%d")
        (process-environment (cons "TZ=UTC0" process-environment))
        (emacsvox-notifications-buffer (generate-new-buffer " *time history test*"))
        (emacsvox-last-message nil)
        (current-prefix-arg nil)
        events)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'current-time)
                     (lambda () (encode-time 0 34 12 28 10 2026 t)))
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts-speak)
                     (lambda (text) (push (list 'main text) events)))
                    ((symbol-function 'tts-notify)
                     (lambda (text &rest _) (push (list 'notification text) events))))
            (dotimes (_ 2)
              (call-interactively (lookup-key emacsvox-keymap (kbd "t")))))
          (should (equal (nreverse events)
                         '((main "12:34 on 2026-10-28")
                           (main "12:34 on 2026-10-28"))))
          (should (equal emacsvox-last-message "12:34 on 2026-10-28"))
          (with-current-buffer emacsvox-notifications-buffer
            (should (equal (buffer-string)
                           "12:34 on 2026-10-28\n12:34 on 2026-10-28\n"))))
      (kill-buffer emacsvox-notifications-buffer))))

(ert-deftest emacsvox-speak-time-prefix-keeps-world-clock ()
  "The time key still delegates prefix arguments to the world clock."
  (require 'emacsvox-keymap)
  (dolist (current-prefix-arg '((4) (16)))
    (let (prefix)
      (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'emacsvox-speak-world-clock)
                 (lambda () (interactive) (setq prefix current-prefix-arg))))
        (call-interactively (lookup-key emacsvox-keymap (kbd "t"))))
      (should (equal prefix current-prefix-arg)))))

(ert-deftest emacsvox-speak-scheduled-message-delivers-at-callback ()
  "Scheduling defers delivery and preserves the message and alarm cues."
  (let ((emacsvox-use-icons t) scheduled spoken cues tones)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (&rest arguments) (setq scheduled arguments)))
              ((symbol-function 'tts-notify) (lambda (text) (push text spoken)))
              ((symbol-function 'emacsvox-icon) (lambda (cue) (push cue cues)))
              ((symbol-function 'sox-tones) (lambda (&rest _) (setq tones t)))
              ((symbol-function 'message) #'ignore))
      (emacsvox-speak-message-at-time "5 min" "Take a break")
      (should (equal (seq-take scheduled 2) '("5 min" nil)))
      (should-not spoken)
      (apply (nth 2 scheduled) (nthcdr 3 scheduled))
      (should (equal spoken '("Take a break")))
      (should (equal cues '(alarm button)))
      (should tones))))

(ert-deftest emacsvox-speak-time-conversions-preserve-units ()
  "Duration parsing and epoch helpers retain their time units."
  (should (= (ems--duration-to-seconds "-01:02:03") -3723))
  (should (equal (ems--seconds-to-duration "3723") "01:02:03"))
  (should (equal (ems--format-clock 125) "02:05"))
  (let (seconds)
    (cl-letf (((symbol-function 'emacsvox-speak-seconds-since-epoch)
               (lambda (value) (push value seconds))))
      (emacsvox-speak-milliseconds-since-epoch 2000)
      (emacsvox-speak-microseconds-since-epoch 3000000)
      (should (equal seconds '(3 2))))))

(ert-deftest emacsvox-speak-windows-graphical-reading-preserves-focus ()
  "Read actual visible window bounds and preserve focus when reading elsewhere."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((first (generate-new-buffer " *reading first window*"))
          (second (generate-new-buffer " *reading second window*"))
          ranges spoken)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-speak-region)
                     (lambda (start end)
                       (push (list (current-buffer) start end) ranges)))
                    ((symbol-function 'tts-speak) (lambda (text) (setq spoken text)))
                    ((symbol-function 'sox-multiwindow) #'ignore)
                    ((symbol-function 'emacsvox-icon) #'ignore))
            (delete-other-windows)
            (switch-to-buffer first)
            (insert "first draft\n")
            (let* ((origin (selected-window))
                   (destination (split-window-below))
                   (saved-point (point)))
              (with-current-buffer second
                (dotimes (index 100) (insert (format "line %d\n" index)))
                (goto-char (point-min)))
              (set-window-buffer destination second)
              (redisplay t)
              (emacsvox-speak-current-window)
              (should (equal (car ranges)
                             (list first (window-start origin) (window-end origin t))))
              (emacsvox-speak-other-window)
              (should (equal (car ranges)
                             (list second (window-start destination)
                                   (window-end destination t))))
              (should (eq (selected-window) origin))
              (should (= (point) saved-point))
              (emacsvox-describe-tapestry t)
              (should (string-match-p "Displaying 2 windows" spoken))
              (should (string-match-p (regexp-quote (buffer-name second)) spoken))
              (should (string-match-p "with top left" spoken))))
        (kill-buffer first)
        (kill-buffer second)))))

(ert-deftest emacsvox-speak-status-graphical-header-and-mode-line ()
  "Format real status lines and preserve header routing and modification cues."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *reading status*")) spoken notified cues)
      (unwind-protect
          (cl-letf (((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'tts-speak) (lambda (text) (setq spoken text)))
                    ((symbol-function 'tts-notify) (lambda (text) (setq notified text)))
                    ((symbol-function 'emacsvox-icon) (lambda (cue) (push cue cues))))
            (delete-other-windows)
            (switch-to-buffer buffer)
            (insert "status sample\n")
            (setq-local emacsvox-mail-alert nil)
            (setq-local emacsvox-comint-autospeak nil)
            (setq-local header-line-format '("Header ready"))
            (emacsvox-speak-mode-line)
            (should (equal notified "Header ready"))
            (should-not spoken)
            (setq-local header-line-format nil)
            (setq-local global-mode-string '("Build READY"))
            (setq-local mode-line-format '("Status"))
            (setq-local buffer-file-name "/tmp/emacsvox-status-fixture")
            (setq-local vc-mode nil)
            (emacsvox-speak-mode-line)
            (should (string-match-p (regexp-quote (buffer-name buffer)) spoken))
            (should (string-match-p "build ready" spoken))
            (should (memq 'modified-object cues))
            (set-buffer-modified-p nil)
            (setq buffer-read-only t cues nil)
            (emacsvox-speak-mode-line)
            (should (memq 'unmodified-object cues)))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest emacsvox-speak-status-battery-crossing-alerts-once ()
  "A fall below ten percent off-line emits one low-battery cue."
  (let ((emacsvox-battery-prev '((?L . "off-line") (?p . "12"))) cues)
    (cl-letf (((symbol-function 'emacsvox-icon) (lambda (cue) (push cue cues))))
      (emacsvox-battery-alarm '((?L . "on-line") (?p . "8")))
      (should-not cues)
      (emacsvox-battery-alarm '((?L . "off-line") (?p . "8")))
      (emacsvox-battery-alarm '((?L . "off-line") (?p . "7")))
      (should (equal cues '(battery-low))))))

(ert-deftest emacsvox-speak-status-network-report-can-be-yanked ()
  "Report the first non-loopback interface and retain its identity for yanking."
  (let ((kill-ring nil))
    (cl-letf (((symbol-function 'network-interface-list)
               (lambda (&optional full family)
                 (should-not full)
                 (should-not family)
                 '(("lo" . [127 0 0 1 0]) ("wlan0" . [192 0 2 1 0]))))
              ((symbol-function 'network-interface-info)
               (lambda (device)
                 (should (equal device "wlan0"))
                 '([192 0 2 1 0])))
              ((symbol-function 'shell-command-to-string)
               (lambda (command)
                 (should (equal command "iwgetid --raw")) "Test network\n")))
      (emacsvox-speak-net-id)
      (should (equal (car kill-ring) "Test network: 192.0.2.1")))))

(ert-deftest emacsvox-speak-navigation-mark-reader-restores-buffer ()
  "Mark speech highlights its text without changing point or buffer properties."
  (with-temp-buffer
    (insert "one\ntwo\n")
    (put-text-property 2 3 'personality 'voice-bolden)
    (set-mark 2)
    (goto-char 6)
    (set-buffer-modified-p nil)
    (let ((buffer-read-only t) spoken)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
        (emacsvox-speak-current-mark 1)
        (should (equal (substring-no-properties spoken) "mark 0 one"))
        (should (eq (get-text-property 8 'personality spoken) 'voice-animate))
        (should (eq (get-text-property 2 'personality) 'voice-bolden))
        (should (= (point) 6))
        (should-not (buffer-modified-p))))))

(ert-deftest emacsvox-speak-navigation-mark-ring-rotates-backward ()
  "Backward mark navigation preserves the current position and rotates history."
  (with-temp-buffer
    (insert "abcdef")
    (set-mark 2)
    (setq mark-ring (list (copy-marker 3) (copy-marker 5)))
    (goto-char 6)
    (emacsvox-mark-backward-mark)
    (should (= (point) 5))
    (should (= (mark) 6))
    (should (equal (mapcar #'marker-position mark-ring) '(2 3)))))

(ert-deftest emacsvox-speak-navigation-fields-speak-destination ()
  "Field navigation reads the destination in both directions."
  (with-temp-buffer
    (insert "_" (propertize "one" 'field 'first)
            (propertize "two" 'field 'second) "tail")
    (goto-char 3)
    (let (spoken)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push (substring-no-properties text) spoken))))
        (emacsvox-speak-next-field)
        (should (= (point) 5))
        (emacsvox-speak-previous-field)
        (should (= (point) 2))
        (should (equal spoken '("one" "two")))))))

(ert-deftest emacsvox-speak-navigation-fields-reach-buffer-start ()
  "Backward navigation reaches a field starting at the accessible beginning."
  (dolist (narrow '(nil t))
    (with-temp-buffer
      (insert (propertize "first" 'field 'first)
              (propertize "second" 'field 'second))
      (when narrow (narrow-to-region 3 (point-max)))
      (goto-char 6)
      (let (spoken)
        (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
          (emacsvox-speak-previous-field)
          (should (= (point) (point-min)))
          (should (equal spoken (if narrow "rst" "first"))))))))

(ert-deftest emacsvox-speak-navigation-fields-stop-at-ends ()
  "Missing fields give user errors without moving point or submitting speech."
  (dolist (text '("" "only field"))
    (with-temp-buffer
      (insert (propertize text 'field 'only))
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (&rest _) (ert-fail "Unexpected field speech"))))
        (goto-char (point-min))
        (should-error (emacsvox-speak-previous-field) :type 'user-error)
        (should (= (point) (point-min)))
        (should-error (emacsvox-speak-next-field) :type 'user-error)
        (should (= (point) (point-min)))
        (goto-char (point-max))
        (should-error (emacsvox-speak-next-field) :type 'user-error)
        (should (= (point) (point-max)))))))

(ert-deftest emacsvox-speak-navigation-fields-read-single-characters ()
  "Read the character at a boundary, retaining properties and buffer state."
  (with-temp-buffer
    (insert (propertize "a" 'field 'first)
            (propertize "b" 'field 'second 'personality 'voice-bolden))
    (set-buffer-modified-p nil)
    (let ((buffer-read-only t) spoken)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
        (goto-char 2)
        (emacsvox-speak-field)
        (should (equal spoken "b"))
        (should (eq (get-text-property 0 'personality spoken) 'voice-bolden))
        (should (= (point) 2))
        (goto-char (point-max))
        (emacsvox-speak-field)
        (should (equal spoken "b"))
        (should (= (point) (point-max)))
        (should-not (buffer-modified-p))))))

(ert-deftest emacsvox-speak-navigation-fields-read-empty-buffer ()
  "Reading an empty accessible buffer does not look outside its bounds."
  (with-temp-buffer
    (let (spoken)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
        (emacsvox-speak-field)
        (should (equal spoken ""))))))

(ert-deftest emacsvox-speak-navigation-repeat-feedback-follows-transitions ()
  "Repeat entry, continuation and exit retain their distinct cues."
  (let ((emacsvox-repeat-was-active nil) (repeat-in-progress nil) cues)
    (cl-letf (((symbol-function 'emacsvox-icon) (lambda (cue) (push cue cues))))
      (emacsvox-repeat-check-hook)
      (setq repeat-in-progress t)
      (emacsvox-repeat-check-hook)
      (emacsvox-repeat-check-hook)
      (setq repeat-in-progress nil)
      (emacsvox-repeat-check-hook)
      (emacsvox-repeat-check-hook)
      (should (equal cues '(repeat-end repeat-active repeat-start))))))

(ert-deftest emacsvox-speak-navigation-graphical-percentage-jump ()
  "Percentage navigation saves the mark and displays the destination."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *reading percentage*")) spoken)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-speak-line)
                     (lambda (&rest _) (setq spoken (point)))))
            (switch-to-buffer buffer)
            (insert (make-string 1000 ?x))
            (goto-char 10)
            (emacsvox-goto-percent 50)
            (redisplay t)
            (should (= (mark) 10))
            (should (= (point) 501))
            (should (= spoken 501))
            (should (pos-visible-in-window-p (point))))
        (kill-buffer buffer)))))

(ert-deftest emacsvox-speak-navigation-graphical-wrapped-row-identity ()
  "Rendered rows have the same identity from either direction and column."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *wrapped row identity*")))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (insert (mapconcat #'identity (make-list 120 "readable words") " ") "\nshort\n")
            (visual-line-mode 1)
            (goto-char (point-min))
            (redisplay t)
            (let ((source-end (line-end-position)) rows)
              (while (< (point) source-end)
                (let ((start (point)))
                  (end-of-visual-line)
                  (push (list start (point)) rows))
                (beginning-of-visual-line 2))
              (setq rows (nreverse rows))
              (should (> (length rows) 2))
              (dolist (order (list rows (reverse rows)))
                (dolist (row order)
                  (dolist (position (list (car row) (max (car row) (1- (cadr row)))))
                    (goto-char position)
                    (let ((orig (point)) start end)
                      (save-excursion
                        (beginning-of-visual-line) (setq start (point))
                        (end-of-visual-line) (setq end (point)))
                      (should (= (point) orig))
                      (should (eq (plist-get (emacsvox-speak--visual-row start end) :type)
                                  (cond ((equal row (car rows)) 'first)
                                        ((equal row (car (last rows))) 'last)
                                        (t 'middle))))))))
              (goto-char (point-max)) (forward-line -1)
              (should (eq 'complete
                          (plist-get (emacsvox-speak--visual-row
                                      (line-beginning-position) (line-end-position)) :type)))))
        (kill-buffer buffer)))))

(ert-deftest emacsvox-speak-navigation-graphical-hard-wrap-and-transform ()
  "Join hard-wrapped payloads exactly and transform only complete lines."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (visual-line-mode 1)
      (let ((source (apply #'concat (make-list 20 "abcdefghijklmnopqrstuvwxyz")))
            (emacsvox-speak--reading-transform-function
             (lambda (text _start _end unit)
               (if (eq unit 'line) (concat "Complete " text) text)))
            rows)
        (insert source "\nHeading\n")
        (goto-char (point-min))
        (redisplay t)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push (substring-no-properties text) rows))))
          (while (<= (point) (length source))
            (emacsvox-speak-visual-line)
            (should (= (vertical-motion 1) 1)))
          (should (> (length rows) 1))
          (should (equal (apply #'concat (nreverse rows)) source))
          (emacsvox-speak-visual-line)
          (should (equal (car rows) "Complete Heading")))))))

(provide 'emacsvox-speak-command-tests)
;;; emacsvox-speak-command-tests.el ends here
