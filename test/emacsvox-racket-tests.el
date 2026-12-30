;;; emacsvox-racket-tests.el --- Racket advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(mapc #'require '(racket-mode racket-collection racket-profile
                  racket-xp))
(load (expand-file-name "../lisp/integrations/emacsvox-racket.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-racket-advice-is-current-and-direct ()
  "Current Racket targets use native advice directly."
  (dolist (entry emacsvox-racket--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-racket-source-follows-the-destination ()
  "Speak real definition, use and tail moves, including a protected use."
  (with-temp-buffer
    (racket-mode)
    (insert "Apple\nBanana\nPears\nBerry\n")
    (put-text-property 1 6 'racket-xp-def '(local "Apple" ((14 19) (20 25))))
    (put-text-property 7 13 'racket-xp-def '(local "Banana" nil))
    (put-text-property 1 2 'racket-xp-tail-target (list (copy-marker 14) (copy-marker 20)))
    (dolist (pos '(14 20))
      (put-text-property pos (+ pos 5) 'racket-xp-use '(1 6))
      (put-text-property pos (1+ pos) 'racket-xp-tail-position (copy-marker 1)))
    (overlay-put (make-overlay 14 19) 'secret t)
    (goto-char 1)
    (dolist (step '((racket-xp-next-use 14 "Pears")
                    (racket-xp-previous-use 20 "Berry")
                    (racket-xp-tail-up 1 "Apple")
                    (racket-xp-tail-down 14 "Pears")
                    (racket-xp-tail-next-sibling 20 "Berry")
                    (racket-xp-tail-previous-sibling 14 "Pears")
                    (racket-xp-tail-up 1 "Apple")
                    (racket-xp-next-definition 7 "Banana")
                    (racket-xp-next-definition 7 nil)
                    (racket-xp-next-use 7 nil)))
      (ert-info ((format "%S" step))
        (pcase-let* ((`(,cmd ,pos ,word) step)
                     (out (emacsvox-test--command-output cmd)))
          (should (= (point) pos))
          (if word
              (progn
                (should (= (length (cadr out)) 1))
                (should (string-search "/large-movement." (car out)))
                (should (string-search word (car out)))
                (when (= pos 14) (emacsvox-test--check-live-only out word)))
            (should-not (cadr out))))))))

(ert-deftest emacsvox-racket-delimiters-follow-typing-echo ()
  "Echo the chosen delimiter and lambda without reading the whole line."
  (with-temp-buffer
    (racket-mode)
    (racket-smart-open-bracket-mode 1)
    (let ((post-self-insert-hook '(emacsvox-post-self-insert-hook))
          (electric-pair-mode nil) (emacsvox-word-echo nil))
      (dolist (case '(("[" ?\() ("]" ?\)) ("C-M-y" ?λ)))
        (let* ((keys (kbd (car case))) (cmd (key-binding keys))
               (last-command-event (aref keys 0)) (last-input-event last-command-event))
          (dolist (emacsvox-character-echo '(nil t))
            (erase-buffer)
            (insert "(Apple ")
            (let ((out (emacsvox-test--command-output cmd)))
              (should (eq (char-before) (cadr case)))
              (should-not (string-search "Apple" (car out)))
              (should-not (string-search "large-movement" (car out)))
              (should (= (length (cadr out))
                         (if (and (not noninteractive) emacsvox-character-echo) 1 0))))))))))

(ert-deftest emacsvox-racket-indent-reads-only-a-changed-line ()
  "Repeat indentation after reaching the expected column."
  (with-temp-buffer
    (racket-mode)
    (insert "(define (foo x)\n(+ x 5))")
    (goto-char 17)
    (let ((out (emacsvox-test--command-output #'racket-indent-line)))
      (should (= (current-column) 2))
      (should (string-search "x 5" (car out)))
      (should-not (string-search "large-movement" (car out))))
    (should-not (cadr (emacsvox-test--command-output #'racket-indent-line)))))

(provide 'emacsvox-racket-tests)
;;; emacsvox-racket-tests.el ends here
