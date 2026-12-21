;;; emacsvox-bbdb-tests.el --- BBDB advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'bbdb)
(require 'bbdb-com)
(require 'bbdb-mua)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-bbdb.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-bbdb-advice-is-current-and-direct ()
  "Current BBDB targets use native advice directly."
  (dolist (entry emacsvox-bbdb--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (obsolete '(bbdb-delete-current-field-or-record
                      bbdb-edit-current-field
                      bbdb-send-mail
                      bbdb-bury-buffer
                      bbdb-elide-record
                      bbdb/vm-show-sender
                      bbdb/rmail-show-sender
                      bbdb/mh-show-sender))
    (should-not (fboundp obsolete))))

(ert-deftest emacsvox-bbdb-completion-calls-original-once ()
  "Completion advice preserves the result without repeating the command."
  (with-temp-buffer
    (insert "bar")
    (let ((ems--interactive-fn-name 'bbdb-complete-mail)
          (calls 0)
          spoken)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (setq spoken text))))
        (should
         (eq 'completed
             (emacsvox--advice-bbdb-complete-mail-around
              (lambda (&rest _)
                (cl-incf calls)
                (insert "t")
                'completed))))
        (should (= calls 1))
        (should (equal spoken "t"))))))

(defun emacsvox-bbdb-test--draft (text check)
  "Complete TEXT in a disposable draft and call CHECK with the speech output."
  (let* ((directory (make-temp-file "bbdb-draft-" t))
         (bbdb-file (expand-file-name "records" directory))
         (bbdb-file-remote nil) (bbdb-buffer nil)
         (bbdb-hashtable (make-hash-table :test 'equal))
         (bbdb-records nil) (bbdb-complete-mail-hook nil)
         (bbdb-completion-display-record nil)
         (bbdb-complete-mail-allow-cycling t)
         (emacsvox-speak-messages nil))
    (unwind-protect
        (save-window-excursion
          (let ((tts-quiet t))
            (bbdb-records)
            (dolist (contact '(("Orchard North" "north@example.invalid" "n@e.invalid")
                               ("Orchard South" "south@example.invalid")
                               ("Blake West" "west@example.invalid")))
              (bbdb-create-internal :name (car contact) :mail (cdr contact))))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq-local voice-lock-mode t)
            (insert "To: " text "\nSubject: Unrelated\n\n")
            (goto-char (+ 5 (length text)))
            (funcall check (emacsvox-test--command-output #'bbdb-complete-mail))))
      (when (buffer-live-p bbdb-buffer)
        (with-current-buffer bbdb-buffer (set-buffer-modified-p nil))
        (kill-buffer bbdb-buffer))
      (delete-directory directory t))))

(ert-deftest emacsvox-bbdb-completion-reads-the-replaced-address ()
  "Read the new address even if it is shorter than the original."
  (dolist (entry '(("Bla" "Blake West" "west@example.invalid")
                   ("Orchar" "orchard")
                   ("Orchard North <north@example.invalid>" "Orchard North" "n@e.invalid")))
    (emacsvox-bbdb-test--draft
     (car entry)
     (lambda (out)
       (dolist (word (cdr entry)) (should (string-search word (car out))))
       (should-not (string-search "Unrelated" (car out)))))))

(ert-deftest emacsvox-bbdb-completion-keeps-typed-address-marks ()
  "Adding a display name keeps voices and redaction on the address."
  (emacsvox-bbdb-test--draft
   (concat (propertize "north" 'secret t) "@"
           (propertize "example" 'personality 'inaudible) ".invalid")
   (lambda (out)
     (dolist (response (list out (emacsvox-test--command-output #'emacsvox-speak-line)))
       (emacsvox-test--check-live-only response "north")
       (should (string-search "Orchard North" (car response)))
       (should-not (string-search "example" (car response)))))))

(ert-deftest emacsvox-bbdb-completion-keeps-the-name-through-choice ()
  "Check a separate list of choices, Return and subsequent draft review."
  (skip-unless (display-graphic-p))
  (emacsvox-bbdb-test--draft
   (concat (propertize "O" 'personality 'inaudible) (propertize "rchard" 'secret t) " ")
   (lambda (out)
     (should (derived-mode-p 'completion-list-mode))
     (let ((accepted (emacsvox-test--command-output
                      (lambda () (interactive) (execute-kbd-macro (kbd "RET"))))))
       (should (looking-back "Orchard North <north@example.invalid>" (point-min)))
       (dolist (response (list out accepted (emacsvox-test--command-output #'emacsvox-speak-line)))
         (emacsvox-test--check-live-only response "rchard")
         (should-not (string-search "Orchard" (car response)))
         (should (string-search "North" (car response))))))))

(provide 'emacsvox-bbdb-tests)
;;; emacsvox-bbdb-tests.el ends here
