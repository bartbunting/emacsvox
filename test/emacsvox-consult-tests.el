;;; emacsvox-consult-tests.el --- Consult advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'consult)
(require 'consult-compile)
(load (expand-file-name "../lisp/integrations/emacsvox-consult.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-consult-advice-is-current-and-direct ()
  "Current Consult targets use native advice directly."
  (dolist (target emacsvox-consult--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-consult-feedback-is-target-aware ()
  "Only the matching interactive Consult command speaks."
  (let ((ems--interactive-fn-name 'consult-buffer-other-window)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events))))
      (emacsvox--advice-consult-buffer-other-frame-after)
      (emacsvox--advice-consult-buffer-other-window-after))
    (should (equal (nreverse events) '(open-object mode-line)))))

(ert-deftest emacsvox-consult-graphical-async-indicator-voices ()
  "Resolve the glyph that Consult actually displays in the minibuffer."
  (skip-unless (display-graphic-p))
  (let ((sink (funcall (consult--async-indicator) #'ignore))
        (unread-command-events (list ?\r))
        (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
        indicators)
    (minibuffer-with-setup-hook
        (lambda ()
          (funcall sink 'setup)
          (unwind-protect
              (dolist (state '(running finished failed))
                (funcall sink (vector 'indicator state))
                (push (get-char-property (- (minibuffer-prompt-end) 2) 'display)
                      indicators))
            (funcall sink 'destroy)))
      (read-from-minibuffer "Search: "))
    (let ((voice-lock-mode t))
      (should
       (equal
        (mapcar
         (lambda (glyph)
           (let* ((text (emacsvox-aural-prepare-text glyph))
                  (plan (get-text-property 0 emacsvox-aural-concrete-plan-property text)))
             (emacsvox-aural-concrete-content-voice-request
              (emacsvox-aural-concrete-plan-content plan))))
         (nreverse indicators))
        '(animate monotone lighten))))))

(provide 'emacsvox-consult-tests)
;;; emacsvox-consult-tests.el ends here
