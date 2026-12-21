;;; emacsvox-tooltip-tests.el --- Tooltip advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated tooltip advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'tooltip)
(require 'emacsvox-advice)

(defconst emacsvox-test--tooltip-direct-advice
  '((tooltip-show-help :around
     emacsvox--advice-tooltip-show-help-around)
    (tooltip-show-help-non-mode :around
     emacsvox--advice-tooltip-show-help-non-mode-around)
    (tooltip-show-help-non-mode :after
     emacsvox--advice-tooltip-show-help-non-mode-after)
    (tooltip-sho :after emacsvox--advice-tooltip-sho-after))
  "Tooltip functions using individually named native advice.")

(ert-deftest emacsvox-tooltip-advice-is-directly-registered ()
  "Migrated tooltip advice uses native advice directly."
  (dolist (entry emacsvox-test--tooltip-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-tooltip-around-preserves-one-silenced-call ()
  "Tooltip around advice calls once, quietly, then speaks and returns."
  (let ((emacsvox-speak-tooltips t)
        (emacsvox-speak-messages t)
        (tooltip-functions nil)
        (timer (timer-create))
        (inhibit-message nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (should
       (eq
        (emacsvox--advice-tooltip-show-help-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments
                  emacsvox-speak-messages inhibit-message)
            events)
           timer)
         "Tooltip text")
        timer)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((original ("Tooltip text") nil t)
        (speak "Tooltip text"))))
    (should emacsvox-speak-messages)
    (should-not inhibit-message)))

(ert-deftest emacsvox-tooltip-legacy-entry-keeps-the-final-help-cue ()
  "The legacy entry point presents the same Help cue as the echo area."
  (let ((emacsvox-speak-tooltips t)
        events)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest options)
                 (let ((cue (car (plist-get options :compatibility-actions))))
                   (push (list text
                               (emacsvox-aural-compatibility-action-phase cue)
                               (emacsvox-aural-compatibility-action-value cue))
                         events)))))
      (emacsvox--advice-tooltip-sho-after "Tooltip text"))
    (should (equal events '(("Tooltip text" after help))))))

(ert-deftest emacsvox-tooltip-echo-area-presents-one-protected-tip ()
  "A real echo-area tip has one presentation and one final Help cue."
  (let ((emacsvox-speak-tooltips t)
        (emacsvox-speak-messages t)
        (tooltip-help-message nil)
        (tooltip-previous-message nil)
        (cursor-in-echo-area nil)
        (tip (concat "Open " (propertize "private" 'secret ?*) " link"))
        events)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest options)
                 (push (cons text options) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speech text) events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should (equal (tooltip-show-help-non-mode tip) tip))
      (should (equal tooltip-help-message tip))
      (should (= 1 (length events)))
      (pcase-let* ((`(,text . ,options) (car events))
                   (actions (plist-get options :compatibility-actions)))
        (should (equal text tip))
        (should (equal (emacsvox-aural--replay-copy text) "Open hidden password link"))
        (should (eq (plist-get options :module) 'core))
        (should (eq (plist-get options :occasion) 'inspection))
        (should (= 1 (length actions)))
        (should (eq (emacsvox-aural-compatibility-action-value (car actions)) 'help))
        (should (eq (emacsvox-aural-compatibility-action-phase (car actions)) 'after)))
      (dolist (tip (list nil "" "  \n" (propertize "folded" 'invisible t)))
        (tooltip-show-help-non-mode tip))
      (let ((emacsvox-speak-tooltips nil))
        (tooltip-show-help-non-mode "Ignored"))
      (should (= 1 (length events))))))

(ert-deftest emacsvox-tooltip-popup-and-terminal-speak-once ()
  "The echo-area fallback owns speech on text displays."
  (dolist (graphic '(t nil))
    (let ((emacsvox-speak-tooltips t)
          (tooltip-help-message nil)
          (tooltip-previous-message nil)
          (tooltip-timeout-id nil)
          (tooltip-mode t)
          (tooltip-functions '(tooltip-help-tips))
          (cursor-in-echo-area nil)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options)
                   (push (cons text (plist-get options :compatibility-actions))
                         events)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push (list text) events)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list icon) events)))
                ((symbol-function 'display-graphic-p) (lambda (&rest _) graphic))
                ((symbol-function 'tooltip-hide) #'tooltip-cancel-delayed-tip))
        (unwind-protect
            (progn
              (tooltip-show-help "Next page")
              (if graphic
                  (progn
                    (tooltip-show-help "Next page")
                    (should (equal events '(("Next page")))))
                (when (timerp tooltip-timeout-id)
                  (should-not events)
                  (tooltip-cancel-delayed-tip)
                  (tooltip-timeout nil))
                (should (equal (mapcar #'car events) '("Next page")))
                (should (eq (emacsvox-aural-compatibility-action-value
                             (cadar events)) 'help)))
              (tooltip-show-help nil)
              (should (= 1 (length events))))
          (tooltip-cancel-delayed-tip))))))

(provide 'emacsvox-tooltip-tests)
;;; emacsvox-tooltip-tests.el ends here
