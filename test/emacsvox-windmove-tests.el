;;; emacsvox-windmove-tests.el --- Windmove advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Windmove advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'windmove)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-windmove.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--windmove-after-targets
  '(windmove-left windmove-right windmove-up windmove-down)
  "Windmove commands using generated native after advice.")

(ert-deftest emacsvox-windmove-advice-is-directly-registered ()
  "Migrated Windmove advice uses native advice directly."
  (dolist (target emacsvox-test--windmove-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-windmove-feedback-is-target-aware ()
  "Only the matching interactive Windmove command produces feedback."
  (let ((ems--interactive-fn-name 'windmove-right)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'speak-mode-line events))))
      (emacsvox--advice-windmove-left-after)
      (emacsvox--advice-windmove-right-after))
    (should
     (equal
      (nreverse events)
      '((icon select-object) speak-mode-line)))))

(ert-deftest emacsvox-windmove-announces-the-selected-window-once ()
  "Identify the destination even when movement wraps to the opposite edge."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format "Draft" header-line-format nil)
      (split-window-right)
      (let ((windmove-wrap-around t) speech)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'sox-gen-cmd) #'ignore)
                  ((symbol-function 'tts-speak) (lambda (text &rest _) (push text speech))))
          (call-interactively #'windmove-right)
          (call-interactively #'windmove-right)
          (windmove-right)
          (should (equal (nreverse speech) '("Right window draft" "Left window draft"))))))))

(provide 'emacsvox-windmove-tests)
;;; emacsvox-windmove-tests.el ends here
