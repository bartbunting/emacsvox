;;; emacsvox-button-tests.el --- Button advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Test button navigation, reading and activation through the speech queue.

;;; Code:

(require 'ert)
(require 'emacsvox-advice)

(defun emacsvox-button-test--command (command &optional prefix event)
  "Run COMMAND with PREFIX and EVENT and capture output and return value."
  (let* ((speaker (make-pipe-process :name "button-test" :noquery t))
         (tts-speaker-process speaker) (tts-notify-process nil)
         (tts-program "log-null") (tts-quiet nil) (tts-stopped-hook nil)
         (tts-stop-immediately t) (tts-handle-unicode nil)
         (tts-get-voice-command (lambda (_voice) ""))
         (emacsvox-play-program nil) (emacsvox-use-icons t)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (emacsvox-aural-presentation-history nil)
         (emacsvox-aural-diagnostic-log-file (make-temp-file "button-command"))
         (current-prefix-arg prefix) (this-command command) (real-this-command command)
         (last-command-event (or event ?\r))
         writes plans result
         (emacsvox-aural-plan-presented-hook (list (lambda (plan) (push plan plans)))))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (process text) (when (eq process speaker) (push text writes)))))
          (setq result (call-interactively command))
          (emacsvox-aural-flush-pending-deliveries speaker)
          (list (apply #'concat (nreverse writes)) (nreverse plans)
                (prin1-to-string emacsvox-aural-presentation-history)
                (with-temp-buffer
                  (insert-file-contents emacsvox-aural-diagnostic-log-file)
                  (buffer-string)) result))
      (delete-process speaker)
      (delete-file emacsvox-aural-diagnostic-log-file))))

(ert-deftest emacsvox-button-navigation-identifies-the-actual-destination ()
  "The label and one movement cue belong to the button Emacs reached."
  (dolist (kind '(overlay text string))
    (with-temp-buffer
      (insert "Start ")
      (if (eq kind 'string)
          (insert (make-text-button "First" nil 'action #'ignore))
        (insert "First")
        (funcall (if (eq kind 'text) #'make-text-button #'make-button)
                 7 12 'action #'ignore))
      (insert " then ")
      (insert-text-button "Second" 'action #'ignore)
      (insert " end")
      (goto-char 1)
      (dolist (step '((forward-button nil "First") (forward-button 0 "First")
                      (backward-button nil "Second") (forward-button 2 "Second")
                      (forward-button -1 "First") (backward-button -1 "Second")))
        (ert-info ((format "%s %S" kind step))
          (pcase-let* ((`(,command ,prefix ,label) step)
                       (`(,wire ,plans ,history ,_ ,result)
                        (emacsvox-button-test--command command prefix))
                       (plan (car plans))
                       (facts (emacsvox-aural-concrete-plan-facts plan))
                       (context (emacsvox-aural-concrete-plan-context plan)))
            (should (equal label (button-label result)))
            (should (= (point) (button-start result)))
            (should (= 1 (1- (length (split-string wire "/large-movement\\.")))))
            (should-not (string-search "/button." wire))
            (should (< (string-search "/large-movement." wire)
                       (string-search label wire)))
            (should (= 1 (length plans)))
            (should (eq 'core (plist-get context :module)))
            (should (eq 'navigation (plist-get context :occasion)))
            (should (eq 'button (plist-get facts :role)))
            (should (memq 'focus-entered (plist-get facts :events)))
            (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                           (list 'button (point) (button-end result))))
            (should (string-search label history))
            (should (string-search "focus-entered" history))))))))

(ert-deftest emacsvox-button-navigation-preserves-label-protection ()
  "One cue precedes the public words even if the label spans a secret."
  (dolist (kind '(property overlay))
    (with-temp-buffer
      (insert "Start ")
      (insert-text-button "Public PrivateWord After" 'action #'ignore)
      (if (eq kind 'overlay)
          (overlay-put (make-overlay 14 25) 'secret ?*)
        (put-text-property 14 25 'secret ?*))
      (goto-char 1)
      (pcase-let ((`(,wire ,plans ,history ,diagnostics ,_)
                   (emacsvox-button-test--command #'forward-button)))
        (should (= 1 (1- (length (split-string wire "/large-movement\\.")))))
        (should-not (string-search "/button." wire))
        (should (string-search "hidden password" wire))
        (dolist (text (list wire history diagnostics))
          (should (string-search "Public" text))
          (should (string-search "After" text))
          (should-not (string-search "PrivateWord" text)))
        (should (= 1 (length plans)))
        (should (equal '(button 7 31)
                       (emacsvox-aural-concrete-plan-object-id (car plans))))))))

(ert-deftest emacsvox-button-navigation-follows-folds-and-muted-voices ()
  "The movement sound survives even when the whole label is silent."
  (dolist (kind '(hidden muted))
    (with-temp-buffer
      (setq-local voice-lock-mode t)
      (insert "Start ")
      (insert-text-button "First" 'action #'ignore)
      (if (eq kind 'hidden)
          (overlay-put (make-overlay 7 12) 'invisible t)
        (put-text-property 7 12 'personality 'inaudible))
      (goto-char 1)
      (pcase-let ((`(,wire ,plans ,history ,diagnostics ,_)
                   (emacsvox-button-test--command #'forward-button)))
        (should (= (point) 7))
        (should (= 1 (1- (length (split-string wire "/large-movement\\.")))))
        (should-not (string-search "First" wire))
        (should (= 1 (length plans)))
        (when (eq kind 'hidden)
          (should-not (string-search "First" history))
          (should-not (string-search "First" diagnostics)))))))

(ert-deftest emacsvox-button-navigation-preserves-errors-and-programmatic-movement ()
  "Calling the movement function from Lisp adds no navigation speech."
  (with-temp-buffer
    (insert "Start ")
    (should-error (emacsvox-button-test--command #'forward-button) :type 'user-error)
    (insert-text-button "First" 'action #'ignore)
    (goto-char 1)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (ert-fail "Unexpected interactive speech"))))
      (should (equal "First" (button-label (forward-button 1))))
      (should-not (forward-button 1 nil nil t)))))

(defconst emacsvox-test--button-direct-advice
  '((make-button :after emacsvox--advice-make-button-after)
    (make-text-button :after
     emacsvox--advice-make-text-button-after)
    (button-activate :before emacsvox--advice-button-activate-before)
    (push-button :around emacsvox--advice-push-button-around))
  "Button functions using individually named native advice.")

(ert-deftest emacsvox-button-advice-is-directly-registered ()
  "Button commands use native advice directly."
  (dolist (entry emacsvox-test--button-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-button-advice-marks-explicit-range ()
  "Button creation feedback marks the native start and end range."
  (with-temp-buffer
    (insert "abcdef")
    (emacsvox--advice-make-button-after 2 5)
    (should (eq (get-text-property 2 'auditory-icon) 'button))
    (should-not (get-text-property 5 'auditory-icon))))

(ert-deftest emacsvox-button-advice-silently-ignores-invalid-range ()
  "The button marker preserves the legacy silent error handling."
  (with-temp-buffer
    (insert "abcdef")
    (should-not
     (emacsvox--advice-make-text-button-after "button" nil))
    (should-not (get-text-property 1 'auditory-icon))))

(ert-deftest emacsvox-push-button-reports-an-absent-target ()
  "An empty target has no success sound, even on an explicit repeat."
  (with-temp-buffer
    (insert "Plain text")
    (goto-char 1)
    (let ((emacsvox-speak-messages nil))
      (dotimes (_ 2)
        (pcase-let* ((`(,wire ,plans ,history ,_ ,result)
                      (emacsvox-button-test--command #'push-button))
                     (plan (car plans))
                     (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should-not result)
          (should (= 1 (point)))
          (should (string-search "No button here" wire))
          (should-not (string-search "/button." wire))
          (should (= 1 (length plans)))
          (should (eq (plist-get facts :role) 'button))
          (should (memq 'operation-failed (plist-get facts :events)))
          (should (string-search "operation-failed" history)))))))

(ert-deftest emacsvox-push-button-follows-the-action ()
  "An action can speak, delegate and open a new buffer before returning nil."
  (save-window-excursion
    (with-temp-buffer
      (let ((destination (current-buffer)))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let ((source (current-buffer)) (calls 0))
            (insert "Start ")
            (insert-text-button
             "Open" 'action
             (lambda (_)
               (cl-incf calls)
               (push-button 1)
               (switch-to-buffer destination)
               (tts-speak "Opened")
               nil))
            (goto-char 7)
            (pcase-let* ((`(,wire ,plans ,_ ,_ ,result)
                          (emacsvox-button-test--command #'push-button))
                         (plan (car (last plans)))
                         (facts (emacsvox-aural-concrete-plan-facts plan))
                         (context (emacsvox-aural-concrete-plan-context plan)))
              (should (eq result t))
              (should (= 1 calls))
              (should (eq destination (current-buffer)))
              (should (= 1 (1- (length (split-string wire "/button\\.")))))
              (should (< (string-search "Opened" wire) (string-search "/button." wire)))
              (should-not (string-search "No button here" wire))
              (should-not (string-match-p "^s$" wire (string-search "Opened" wire)))
              (should (eq 'core (plist-get context :module)))
              (should (equal (buffer-name source) (plist-get context :source-buffer-name)))
              (should (= 7 (plist-get context :source-position)))
              (should (eq 'state-change (plist-get context :occasion)))
              (should (eq 'button (plist-get facts :role)))
              (should (memq 'operation-completed (plist-get facts :events))))))))))

(ert-deftest emacsvox-push-button-distinguishes-pointer-results ()
  "A header action can return nil.  A cancelled tap should remain quiet."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Target")
      (let* ((calls 0)
             (action (lambda (_) (cl-incf calls) nil))
             (label (make-text-button "Go" nil 'mouse-action action))
             (window (selected-window))
             (click (list 'mouse-2 (list window 'header-line '(8 . 2) 1 (cons label 0))))
             (touch (list 'touchscreen-down (list window 1 '(8 . 2) 1))))
        (pcase-let ((`(,wire ,_ ,_ ,_ ,result)
                     (emacsvox-button-test--command #'push-button nil click)))
          (should-not result)
          (should (= calls 1))
          (should-not (string-search "No button here" wire))
          (should (= 1 (1- (length (split-string wire "/button\\."))))))
        (make-button 1 7 'action action)
        (cl-letf (((symbol-function 'touch-screen-track-tap) #'ignore))
          (pcase-let ((`(,wire ,plans ,_ ,_ ,result)
                       (emacsvox-button-test--command #'push-button nil touch)))
            (should-not result)
            (should (= calls 1))
            (should-not plans)
            (should (string-empty-p wire))))))))

(ert-deftest emacsvox-push-button-preserves-errors-and-quiet-lisp-calls ()
  "Direct calls keep their result and errors have no success confirmation."
  (with-temp-buffer
    (insert-button "Go" 'action #'ignore)
    (goto-char 1)
    (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest _) (ert-fail "Unexpected activation sound"))))
      (should (push-button))
      (button-put (button-at 1) 'action (lambda (_) (user-error "Stopped")))
      (should-error (emacsvox-button-test--command #'push-button) :type 'user-error))))

(provide 'emacsvox-button-tests)
;;; emacsvox-button-tests.el ends here
