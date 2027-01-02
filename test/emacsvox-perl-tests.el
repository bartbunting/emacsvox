;;; emacsvox-perl-tests.el --- Perl advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'perl-mode)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-perl.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-perl-advice-is-directly-registered ()
  (dolist
      (target
       '(perl-mark-function
         mark-perl-function
         perl-beginning-of-function
         perl-end-of-function))
    (should (commandp target))
    (should (advice-member-p 'emacsvox target)))
  (should-not (fboundp 'electric-perl-terminator))
  (should (fboundp 'emacsvox--advice-perl-electric-terminator-after))
  (if (memq 'emacsvox-post-self-insert-hook post-self-insert-hook)
      (should-not
       (advice-member-p
        #'emacsvox--advice-perl-electric-terminator-after
        'perl-electric-terminator))
    (should
     (advice-member-p
      #'emacsvox--advice-perl-electric-terminator-after
      'perl-electric-terminator))))

(ert-deftest emacsvox-perl-navigation-feedback-is-target-aware ()
  "Read each destination once, including the line after a Perl definition."
  (with-temp-buffer
    (perl-mode)
    (insert "sub " (propertize "Pears" 'secret t) " {\n return 1;\n}\nsub apple {\n return 3;\n}\n")
    (goto-char (point-min))
    (should-not (nth 1 (emacsvox-test--command-output #'perl-beginning-of-function)))
    (forward-line)
    (let* ((out (emacsvox-test--command-output #'perl-beginning-of-function))
           (wire (car out)))
      (emacsvox-test--check-live-only out "Pears")
      (should (= 1 (length (nth 1 out))))
      (should (< (string-search "/large-movement." wire) (string-search "Pears" wire))))
    (forward-line)
    (let* ((out (emacsvox-test--command-output #'perl-end-of-function))
           (wire (car out)))
      (should (looking-at "sub apple"))
      (should (string-search "apple" wire))
      (should (= 1 (length (nth 1 out)))))
    (goto-char (point-max))
    (should-not (nth 1 (emacsvox-test--command-output #'perl-end-of-function)))
    (should-not (nth 1 (emacsvox-test--command-output
                        (lambda () (interactive) (perl-beginning-of-function)))))))

(ert-deftest emacsvox-perl-mark-reports-both-command-names ()
  "The current command and its legacy alias report the actual selection."
  (dolist (cmd '(perl-mark-function mark-perl-function))
    (with-temp-buffer
      (perl-mode)
      (insert "sub pears {\n return 1;\n}\n\nsub apple {\n return 3;\n}\n")
      (goto-char (point-min))
      (forward-line)
      (let ((out (emacsvox-test--command-output cmd)))
        (should (= 3 (count-lines (point) (mark t))))
        (should (string-search "Marked procedure containing 3 lines" (car out)))
        (should (= 1 (length (nth 1 out))))))))

(ert-deftest emacsvox-perl-electric-feedback-uses-current-target ()
  (let ((ems--interactive-fn-name 'perl-electric-terminator)
        (last-input-event ?\;)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-this-char)
               (lambda (char) (push char events))))
      (emacsvox--advice-perl-electric-terminator-after))
    (should (equal events '(?\;)))))

(provide 'emacsvox-perl-tests)
