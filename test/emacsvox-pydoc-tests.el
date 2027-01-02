;;; emacsvox-pydoc-tests.el --- Pydoc advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'pydoc)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-pydoc.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-pydoc-current-target-contract ()
  "Pydoc retains its current single-name argument."
  (should (equal (help-function-arglist 'pydoc t) '(name))))

(ert-deftest emacsvox-pydoc-advice-is-directly-registered ()
  "Pydoc commands share the advice that follows the displayed result."
  (dolist (target '(pydoc pydoc-at-point pydoc-at-point-no-jedi pydoc-at-point-jedi))
    (should (advice-member-p #'emacsvox--advice-pydoc-around target))))

(ert-deftest emacsvox-pydoc-feedback-is-target-aware ()
  "No result from this lookup means no feedback, even beside earlier Help."
  (save-window-excursion
    (with-temp-buffer
      (pydoc-mode)
      (switch-to-buffer (current-buffer))
      (let ((ems--interactive-fn-name 'other-command)
            (pydoc-after-finish-hook nil)
            calls)
        (cl-letf (((symbol-function 'emacsvox-pydoc--present-buffer)
                   (lambda () (push (current-buffer) calls))))
          (emacsvox--advice-pydoc-around #'run-hooks 'pydoc-after-finish-hook)
          (setq ems--interactive-fn-name 'pydoc-at-point)
          (should (eq 'miss (emacsvox--advice-pydoc-around (lambda () 'miss))))
          (should-not calls)
          (setq ems--interactive-fn-name 'pydoc-at-point)
          (emacsvox--advice-pydoc-around #'run-hooks 'pydoc-after-finish-hook))
        (should (equal calls (list (current-buffer))))))))

(ert-deftest emacsvox-pydoc-follows-help-in-either-window ()
  "Read the new Help buffer once, leaving the source and its draft alone."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (dolist (select '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (delete-other-windows)
        (let ((source (current-buffer))
              (doc (generate-new-buffer " *pydoc-test*"))
              (help-window-select select)
              (emacsvox-speak-messages nil))
          (insert "Draft only\nPears")
          (if select
              (put-text-property (- (point) 5) (point) 'personality 'inaudible)
            (overlay-put (make-overlay (- (point) 5) (point)) 'secret t))
          (backward-char 2)
          (unwind-protect
              (cl-letf (((symbol-function 'pydoc-buffer) (lambda () (buffer-name doc)))
                        ((symbol-function 'call-process-shell-command)
                         (lambda (_cmd &rest _)
                           (princ "Help on built-in function Pears in module builtins:\n\n")
                           (princ "Pears(obj, /)\n    Return the fruit count.\n")
                           0)))
                (let* ((out (emacsvox-test--command-output #'pydoc-at-point-no-jedi))
                       (wire (car out)))
                  (should (eq (window-buffer) (if select doc source)))
                  (should-not (string-search "Draft only" wire))
                  (should (string-search "Return the fruit count" wire))
                  (should (= (length (split-string wire "Return the fruit count")) 2))
                  (if select
                      (should-not (string-search "Pears" wire))
                    (emacsvox-test--check-live-only out "Pears"))))
            (kill-buffer doc)))))))

(ert-deftest emacsvox-pydoc-buffer-is-one-native-submission ()
  "Pydoc content, documentation facts, and help cue are submitted together."
  (with-temp-buffer
    (insert
     (propertize
      "Python documentation" 'face 'pydoc-example-leader-face))
    (let (submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox-pydoc--present-buffer))
      (pcase-let* ((`(,content . ,arguments) submission)
                   (action
                    (car
                     (plist-get arguments :compatibility-actions))))
        (should (equal content "Python documentation"))
        (should
         (eq
          (get-text-property 0 'face content)
          'pydoc-example-leader-face))
        (should
         (equal
          (plist-get arguments :facts)
          '(:role code-construct :events (focus-entered)
            :syntax-role documentation)))
        (should (eq (plist-get arguments :module) 'python))
        (should (eq (plist-get arguments :occasion) 'navigation))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value action)
          'help))))))

(ert-deftest emacsvox-pydoc-face-map-covers-current-interface ()
  "Every Pydoc face mapped to a voice exists in the installed package."
  (dolist (entry emacsvox-pydoc--face-voice-map)
    (should (facep (car entry)))))

(ert-deftest emacsvox-pydoc-mode-enables-python-aural-context ()
  "Pydoc buffers identify themselves with the shared Python module."
  (with-temp-buffer
    (emacsvox-pydoc-enable-aural-context)
    (should (eq emacsvox-aural-module 'python))))

(provide 'emacsvox-pydoc-tests)
;;; emacsvox-pydoc-tests.el ends here
