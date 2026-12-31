;;; emacsvox-ace-window-tests.el --- Ace Window advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'ace-window)
(load (expand-file-name "../lisp/integrations/emacsvox-ace-window.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-ace-window-advice-is-current-and-direct ()
  "Install native advice on the available selection and action commands."
  (dolist (target emacsvox-ace-window--advice-targets)
    (should (commandp target))
    (should (advice-member-p 'emacsvox target)))
  (should-not (fboundp 'ace-maximize-window)))

(ert-deftest emacsvox-ace-window-selection-is-target-aware ()
  "Do not consume another command's request or confirm an unchanged window."
  (save-window-excursion
    (delete-other-windows)
    (let ((ems--interactive-fn-name 'ace-window)
          (aw-scope 'frame) (aw-ignore-on nil) (aw-action nil)
          (aw--window-ring (make-ring 10)) (aw-dispatch-always nil))
      (ace-select-window)
      (should (eq ems--interactive-fn-name 'ace-window))
      (dolist (cmd '(ace-window ace-swap-window ace-delete-other-windows))
        (should-not (cadr (emacsvox-test--command-output cmd)))))))

(ert-deftest emacsvox-ace-window-graphical-actions ()
  "Check the destination of the direct command, prefixes and a refused deletion."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format "Draft" header-line-format nil)
      (let ((left (selected-window)) (right (split-window-right))
            (aw-scope 'frame) (aw-ignore-on nil) (aw-ignore-current nil)
            (aw--window-ring (make-ring 10)) (aw-dispatch-always nil)
            (aw-dispatch-when-more-than 2) (aw-action nil) (aw-swap-invert nil))
        (with-temp-buffer
          (setq-local mode-line-format "Review" header-line-format nil)
          (set-window-buffer right (current-buffer))
          (select-window left)
          (cl-labels
              ((check (command prefix window icon text)
                 (let* ((out (emacsvox-test--command-output command prefix))
                        (wire (car out)) (cue (string-search icon wire)))
                   (should (eq window (selected-window)))
                   (should (< (string-search "s\n" wire) cue (string-search text wire)))
                   (should-not (string-search icon wire (1+ cue)))
                   (should-not (string-match "^s$" wire cue)))))
            (check 'ace-select-window nil right "/select-object." "Right window")
            (check 'aw-flip-window nil left "/select-object." "Left window")
            (check 'ace-window '(4) right "/task-done." "Swapped windows")
            (should (equal mode-line-format "Draft"))
            (set-window-parameter left 'delete-window 'ignore)
            (should-not (cadr (emacsvox-test--command-output 'ace-delete-window)))
            (should (window-live-p left))
            (set-window-parameter left 'delete-window nil)
            (check 'ace-window '(16) right "/close-object." "Deleted window")
            (should-not (window-live-p left))
            (split-window-below)
            (let ((unread-command-events '(7)) (aw-dispatch-always t))
              (should-not (string-search "/select-object."
                                         (car (emacsvox-test--command-output 'ace-window)))))))))))

(provide 'emacsvox-ace-window-tests)
;;; emacsvox-ace-window-tests.el ends here
