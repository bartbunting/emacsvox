;;; emacsvox-smartparens-tests.el --- Smartparens advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(mapc #'require '(smartparens smartparens-html smartparens-ruby))
(load (expand-file-name "../lisp/integrations/emacsvox-smartparens.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-smartparens-advice-is-current-and-direct ()
  "Current Smartparens targets use native advice directly."
  (dolist (entry emacsvox-smartparens--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-smartparens-backspace-reports-the-edit ()
  "Use the strict DEL binding, including paired and protected text."
  (dolist (case '(("abcXYZ" 4 -1 "abcYZ" "X")
                  ("abcXYZ" 4 2 "aXYZ" "bc")
                  ("abcXYZ" 4 0 "abXYZ" "c")
                  ("a()b" 3 nil "ab" "()")
                  ("a()b" 3 nil "ab" "dot" pair)
                  ("a?b" 3 nil "ab" "question mark")
                  ("aQb" 3 nil "ab" "dot" secret)
                  ("aQb" 3 nil "ab" "Deleted hidden text" fold)
                  ("aQb" 3 nil "ab" muted mute)))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (emacs-lisp-mode)
        (smartparens-strict-mode 1)
        (setq-local tts-punctuation-mode 'none voice-lock-mode t)
        (insert (car case))
        (goto-char (nth 1 case))
        (pcase (nth 5 case)
          ('secret (overlay-put (make-overlay 2 3) 'secret ?*))
          ('pair (overlay-put (make-overlay 3 4) 'secret ?*))
          ('fold (overlay-put (make-overlay 2 3) 'invisible t))
          ('mute (put-text-property 2 3 'personality 'inaudible)))
        (let* ((command (key-binding (kbd "DEL")))
               (facts (emacsvox-test--check-deletion
                       'smartparens command (nth 2 case) (nth 3 case) (nth 4 case))))
          (should (eq command 'sp-backward-delete-char))
          (should (eq 'delete-character (plist-get facts :code-edit-kind))))))))

(ert-deftest emacsvox-smartparens-backspace-keeps-balanced-delimiters ()
  "Moving past or stopping at a parenthesis does not delete it."
  (dolist (case '((5 4) (2 2)))
    (with-temp-buffer
      (emacs-lisp-mode)
      (smartparens-strict-mode 1)
      (insert "(ab)")
      (goto-char (car case))
      (pcase-let ((`(,wire ,plans . ,_)
                   (emacsvox-test--command-output (key-binding (kbd "DEL")))))
        (should (= (point) (cadr case)))
        (should (equal "(ab)" (buffer-string)))
        (should-not (string-search "delete-object" wire))
        (dolist (plan plans)
          (should-not (eq (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                     :edit-operation)
                          'deletion)))))))

(ert-deftest emacsvox-smartparens-delete-calls-original-once ()
  "Keep the return value and buffer boundary error without a deletion cue."
  (with-temp-buffer
    (emacs-lisp-mode)
    (smartparens-strict-mode 1)
    (let (calls feedback)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (push 'speech feedback)))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest _) (push 'cue feedback)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push icon feedback))))
        (should-error (call-interactively (key-binding (kbd "DEL")))
                      :type 'beginning-of-buffer)
        (let ((ems--interactive-fn-name 'sp-backward-delete-char))
          (should (eq 'result
                      (emacsvox--advice-sp-backward-delete-char-around
                       (lambda (arg) (push arg calls) 'result) -1))))
        (should (equal calls '(-1)))
        (should-not feedback)))))

(provide 'emacsvox-smartparens-tests)
;;; emacsvox-smartparens-tests.el ends here
