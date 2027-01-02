;;; emacsvox-windmove-tests.el --- Windmove advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Windmove advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-test-speech)
(require 'windmove)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-windmove.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-windmove-advice-is-directly-registered ()
  "Register movement, swapping and deletion in each direction."
  (dolist (direction '(left right up down))
    (dolist (prefix '("windmove-" "windmove-delete-" "windmove-swap-states-"))
      (let ((command (intern (format "%s%s" prefix direction))))
        (should (commandp command))
        (should (advice-member-p 'emacsvox command))))))

(ert-deftest emacsvox-windmove-feedback-is-target-aware ()
  "A programmatic call cannot consume a different move or signal selection."
  (save-window-excursion
    (delete-other-windows)
    (select-window (split-window-right))
    (let ((ems--interactive-fn-name 'windmove-right))
      (cl-letf (((symbol-function 'emacsvox-speak--window-destination)
                 (lambda (&rest _) (ert-fail "Unexpected selection feedback"))))
        (windmove-left)
        (should (eq ems--interactive-fn-name 'windmove-right))))))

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
                  ((symbol-function 'tts-speak) (lambda (text &rest _) (push text speech))))
          (call-interactively #'windmove-right)
          (call-interactively #'windmove-right)
          (windmove-right)
          (should (equal (nreverse speech) '("Right window draft" "Left window draft"))))))))

(ert-deftest emacsvox-windmove-swap-and-delete ()
  "Announce real swaps and closes, including a prefix that moves focus."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format "Draft" header-line-format nil)
      (let ((left (selected-window)) (right (split-window-right))
            (windmove-wrap-around nil) (windmove-create-window nil))
        (with-temp-buffer
          (setq-local mode-line-format "Review" header-line-format nil)
          (set-window-buffer right (current-buffer))
          (select-window left)
          (set-window-parameter right 'delete-window 'ignore)
          (should-not (cadr (emacsvox-test--command-output 'windmove-delete-right)))
          (should (window-live-p right))
          (set-window-parameter right 'delete-window nil)
          (let ((wire (car (emacsvox-test--command-output 'windmove-swap-states-right))))
            (should (eq (selected-window) right))
            (should (< (string-search "/task-done." wire) (string-search "Swapped windows" wire)
                       (string-search "right window" wire) (string-search "draft" wire))))
          (let ((wire (car (emacsvox-test--command-output 'windmove-delete-left 0))))
            (should (eq (selected-window) left))
            (should-not (window-live-p right))
            (should (< (string-search "/close-object." wire) (string-search "review" wire)))
            (should-not (string-search "/select-object." wire)))
          (setq right (split-window-right))
          (should (string-search "/close-object."
                                 (car (emacsvox-test--command-output 'windmove-delete-right))))
          (should-not (window-live-p right))
          (let ((windmove-create-window (lambda (&rest _) (selected-window))))
            (should-not (cadr (emacsvox-test--command-output 'windmove-right)))))))))

(provide 'emacsvox-windmove-tests)
;;; emacsvox-windmove-tests.el ends here
