;;; emacsvox-vterm-tests.el --- Vterm advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)

;; Loading the Elisp interface does not need to compile the optional native
;; module.  Supply only the module entry point advised by Emacsvox.
(unless (featurep 'vterm-module)
  (defun vterm--redraw (&rest _))
  (provide 'vterm-module))
(require 'vterm)
(load (expand-file-name "../lisp/integrations/emacsvox-vterm.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-vterm-advice-is-current-and-direct ()
  "Current Vterm targets use native advice directly."
  (dolist (entry emacsvox-vterm--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-vterm-snapshot-captures-buffer-state ()
  "VTerm snapshots cache the current buffer position and character."
  (with-temp-buffer
    (insert "first\nsecond")
    (goto-char (point-max))
    (let ((expected-row (1+ (count-lines (point-min) (point))))
          (expected-column (current-column))
          (expected-point (point))
          (expected-char (preceding-char)))
      (emacsvox-vterm-snapshot)
      (should (= ems--vterm-row expected-row))
      (should (= ems--vterm-column expected-column))
      (should (= ems--vterm-opoint expected-point))
      (should (= ems--vterm-char expected-char)))))

(ert-deftest emacsvox-vterm-redraw-speaks-without-a-key-and-on-arrows ()
  "Startup and arrow keys reach line speech with debugging on or off."
  (dolist (debugging '(nil t))
    (with-temp-buffer
      (insert "first\nsecond\nthird")
      (let ((emacsvox-vterm-debug debugging)
            (last-command-event nil)
            lines)
        (setq-local emacsvox-comint-autospeak nil)
        (cl-letf (((symbol-function 'emacsvox-speak-line)
                   (lambda () (push (thing-at-point 'line t) lines))))
          (emacsvox-vterm-snapshot)
          (goto-char (point-min))
          (emacsvox--advice-vterm--redraw-after)
          (dolist (key '(down up))
            (setq last-command-event key)
            (emacsvox-vterm-snapshot)
            (forward-line (if (eq key 'down) 1 -1))
            (emacsvox--advice-vterm--redraw-after)))
        (should (equal (nreverse lines) '("first\n" "second\n" "first\n")))))))

(ert-deftest emacsvox-vterm-redraw-before-input-and-after-resize ()
  "Read the current line when there is no valid range of new output."
  (with-temp-buffer
    (let ((last-command-event nil)
          lines)
      (setq-local emacsvox-comint-autospeak t)
      (cl-letf (((symbol-function 'emacsvox-speak-line)
                 (lambda () (push (thing-at-point 'line t) lines)))
                ((symbol-function 'tts-speak)
                 (lambda (&rest _) (ert-fail "Stale output range"))))
        (insert "first\nready")
        (emacsvox--advice-vterm--redraw-after)
        (emacsvox-vterm-snapshot)
        (erase-buffer)
        (insert "new")
        (emacsvox--advice-vterm--redraw-after))
      (should (equal (nreverse lines) '("ready" "new"))))))

(ert-deftest emacsvox-vterm-redraw-preserves-shell-output ()
  "Autospeak reads the completed output between the command and prompt."
  (with-temp-buffer
    (let ((last-command-event 'return)
          speech)
      (setq-local emacsvox-comint-autospeak t)
      (insert "$ example")
      (emacsvox-vterm-snapshot)
      (insert "\nfirst\nsecond\n$ ")
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push text speech))))
        (emacsvox--advice-vterm--redraw-after))
      (should (equal speech '("first\nsecond"))))))

(ert-deftest emacsvox-vterm-redraw-presents-detected-deletion-in-order ()
  "A one-column backspace redraw presents deletion before its character."
  (with-temp-buffer
    (insert "ab")
    (goto-char (point-max))
    (emacsvox-vterm-snapshot)
    (delete-char -1)
    (let ((last-command-event 127)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-speak-edit-operation)
            (lambda (operation)
              (push (list 'edit operation) events)))
           ((symbol-function 'emacsvox-speak-this-char)
            (lambda (character)
              (push (list 'character character) events))))
        (emacsvox--advice-vterm--redraw-after))
      (should
       (equal
        (nreverse events)
        '((edit deletion) (character 98)))))))

(provide 'emacsvox-vterm-tests)
;;; emacsvox-vterm-tests.el ends here
