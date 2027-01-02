;;; emacsvox-combobulate-tests.el --- Combobulate advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'combobulate)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-combobulate.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-combobulate-advice-is-current-and-direct ()
  "Current Combobulate targets use native advice directly."
  (dolist (target emacsvox-combobulate--advice-targets)
    (should (commandp target))
    (should (advice-member-p 'emacsvox target)))
  (dolist (removed '(combobulate-navigate-backward
                     combobulate-navigate-down-list-maybe
                     combobulate-navigate-forward
                     combobulate-navigate-up-list-maybe))
    (should-not (fboundp removed))))

(ert-deftest emacsvox-combobulate-feedback-is-target-aware ()
  "Read an interactive move to the next sibling once and stop at the last node."
  (with-temp-buffer
    (insert "First\nA " (propertize "Pear" 'secret t) " tree")
    (goto-char (point-min))
    (let ((node (combobulate-proxy-node-make-from-range 7 (point-max)))
          (emacsvox-speak-messages nil))
      (cl-letf (((symbol-function 'combobulate--navigate-next)
                 (lambda () (when (bobp) node))))
        (let* ((out (emacsvox-test--command-output #'combobulate-navigate-next))
               (wire (car out)))
          (should (= (point) 7))
          (emacsvox-test--check-live-only out "Pear")
          (should (< (string-search "/select-object." wire) (string-search "Pear" wire)))
          (should (length= (nth 1 out) 1)))
        (should-not (nth 1 (emacsvox-test--command-output #'combobulate-navigate-next)))
        (goto-char (point-min))
        (should-not (nth 1 (emacsvox-test--command-output
                            (lambda () (interactive) (combobulate-navigate-next 1)))))
        (should (= (point) 7))))))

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
