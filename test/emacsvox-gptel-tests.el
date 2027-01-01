;;; emacsvox-gptel-tests.el --- GPTel advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'package)
(package-initialize)
(require 'gptel)
(require 'gptel-transient)
(load (expand-file-name "../lisp/integrations/emacsvox-gptel.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-gptel-advice-is-current-and-direct ()
  "Current GPTel targets use native advice directly."
  (dolist (entry emacsvox-gptel--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-gptel-feedback-is-target-aware ()
  "Only the matching interactive GPTel command produces feedback."
  (let ((ems--interactive-fn-name 'gptel-menu)
        (gptel-model "test-model")
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (emacsvox--advice-gptel-send-after)
      (emacsvox--advice-gptel-menu-after))
    (should
     (equal (nreverse events)
            '((icon open-object)
              (speak "gptel menu, model test-model"))))))

(ert-deftest emacsvox-gptel-speech-keeps-response-marks ()
  "Read visible answers and keep marked words out of the notification log."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((voice-lock-mode t)
            (emacsvox-notifications-buffer (generate-new-buffer " *gptel notifications*"))
            (emacsvox-gptel--last-response-buffer nil)
            (emacsvox-gptel--last-response-start nil)
            (emacsvox-gptel--last-response-end nil)
            (emacsvox-last-message nil)
            (feature-check (symbol-function 'featurep))
            piper spoken)
        (cl-letf (((symbol-function 'featurep)
                   (lambda (feature &optional subfeature)
                     (if (eq feature 'pip) piper
                       (funcall feature-check feature subfeature))))
                  ((symbol-function 'pip-speak) (lambda (text) (setq spoken text))))
          (unwind-protect
              (progn
                (insert "Question\n")
                (let ((beg (point)))
                  (insert "Apple Pears Mute Fold Apricots Cherry")
                  (overlay-put (make-overlay (+ beg 6) (+ beg 11)) 'secret t)
                  (put-text-property (+ beg 12) (+ beg 16) 'personality 'inaudible)
                  (overlay-put (make-overlay (+ beg 17) (+ beg 21)) 'invisible t)
                  (put-text-property (+ beg 22) (+ beg 30)
                                     'emacsvox-aural--password-source 'concealed)
                  (dolist (command (list (lambda () (interactive)
                                           (emacsvox-gptel-post-response beg (point-max)))
                                         #'emacsvox-gptel-speak-response))
                    (let* ((out (emacsvox-test--command-output command))
                           (wire (car out)))
                      (should (and (string-search "Apple" wire) (string-search "Cherry" wire)))
                      (should-not (string-match-p "Question\\|Mute\\|Fold\\|Apricots" wire))
                      (emacsvox-test--check-live-only out "Pears")
                      (should-not (string-search "Pears" (prin1-to-string emacsvox-last-message)))))
                  (with-current-buffer emacsvox-notifications-buffer
                    (should (string-search "Cherry" (buffer-string)))
                    (should-not (string-match-p "Pears\\|Apricots\\|Fold" (buffer-string))))
                  (setq piper t)
                  (emacsvox-test--command-output
                   (lambda () (interactive) (emacsvox-gptel-post-response beg (point-max))))
                  (should (string-search "Pears" spoken))
                  (should-not (string-match-p "Mute\\|Fold\\|Apricots" spoken))))
            (kill-buffer emacsvox-notifications-buffer)))))))

(provide 'emacsvox-gptel-tests)
;;; emacsvox-gptel-tests.el ends here
