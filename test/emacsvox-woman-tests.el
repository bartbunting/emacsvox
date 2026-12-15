;;; emacsvox-woman-tests.el --- WoMan advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'woman)
(require 'emacsvox-man)
(load
 (expand-file-name "../lisp/integrations/emacsvox-woman.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-woman-keeps-man-overstrike-voice ()
  "Opening WoMan leaves the voice on a Man page unchanged."
  (let* ((diagnostic (voice-setup-face-mapping-diagnostic 'Man-overstrike))
         (voice-lock-mode t) (emacsvox-use-icons nil))
    (with-temp-buffer
      (insert "    Compare S\bSt\btr\bro\bon\bng\bg with plain\n")
      (Man-fontify-manpage)
      (Man-mode)
      (let* ((prepared (emacsvox-aural-prepare-text
                        (emacsvox-aural-source-substring (point-min) (point-max))))
             (start (string-search "Strong" prepared))
             (plan (get-text-property start emacsvox-aural-concrete-plan-property prepared)))
        (should (eq (emacsvox-aural-concrete-content-voice-request
                     (emacsvox-aural-concrete-plan-content plan))
                    'bolden-medium))))
    (should-not (plist-get diagnostic :conflict))
    (should (eq (plist-get (car (plist-get diagnostic :declarations)) :origin)
                'emacsvox-man))))

(ert-deftest emacsvox-woman-voices-vertical-motion-markers ()
  "Hear the caret and underscore inserted by the WoMan formatter."
  (with-temp-buffer
    (let ((voice-lock-mode t) (emacsvox-use-icons nil)
          (emacsvox-speak-messages nil) (woman-show-log nil))
      (insert ".TH DEMO 1\n.SH NAME\nArea x\\u2\\d and subscript x\\d2\\u.\n")
      (woman-decode-buffer)
      (woman-mode)
      (let ((prepared (emacsvox-aural-prepare-text
                       (emacsvox-aural-source-substring (point-min) (point-max)))))
        (dolist (marker '("^2" "_2"))
          (let* ((start (string-search marker prepared))
                 (plan (get-text-property start emacsvox-aural-concrete-plan-property prepared)))
            (should (eq (emacsvox-aural-concrete-content-voice-request
                         (emacsvox-aural-concrete-plan-content plan))
                        'bolden-medium))))))))

(ert-deftest emacsvox-woman-advice-is-directly-registered ()
  (dolist (target '(WoMan-next-manpage WoMan-previous-manpage))
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (commandp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-woman-feedback-is-target-aware ()
  (let ((ems--interactive-fn-name 'WoMan-previous-manpage) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events))))
      (emacsvox--advice-WoMan-next-manpage-after)
      (emacsvox--advice-WoMan-previous-manpage-after))
    (should
     (equal (nreverse events) '(select-object mode-line)))))

(provide 'emacsvox-woman-tests)
