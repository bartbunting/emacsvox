;;; emacsvox-combobulate-tests.el --- Combobulate advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'combobulate)
(load (expand-file-name "../lisp/integrations/emacsvox-combobulate.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-combobulate-advice-is-current-and-direct ()
  "Current Combobulate targets use native advice directly."
  (dolist (target emacsvox-combobulate--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (removed '(combobulate-navigate-backward
                     combobulate-navigate-down-list-maybe
                     combobulate-navigate-forward
                     combobulate-navigate-up-list-maybe))
    (should-not (fboundp removed))))

(ert-deftest emacsvox-combobulate-feedback-is-target-aware ()
  "Only the matching interactive Combobulate command speaks."
  (let ((ems--interactive-fn-name 'combobulate-navigate-next)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-combobulate-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-combobulate-navigate-previous-after)
      (emacsvox--advice-combobulate-navigate-next-after))
    (should (equal (nreverse events) '(select-object line)))))

(ert-deftest emacsvox-combobulate-active-indicator-voice ()
  "The current level gets a distinct voice in a real indicator."
  (let* ((voice-lock-mode t)
         (indicator (combobulate-display-indicator 1 3 nil nil "Here" "Other"))
         (prepared (emacsvox-aural-prepare-text indicator)))
    (dolist (sample '(("Here" animate) ("Other" bolden)))
      (let* ((pos (string-search (car sample) prepared))
             (plan (get-text-property pos emacsvox-aural-concrete-plan-property prepared)))
        (should (eq (emacsvox-aural-concrete-content-voice-request
                     (emacsvox-aural-concrete-plan-content plan))
                    (cadr sample)))))))

(provide 'emacsvox-combobulate-tests)
;;; emacsvox-combobulate-tests.el ends here
