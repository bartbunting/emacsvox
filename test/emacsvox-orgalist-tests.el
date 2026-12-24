;;; emacsvox-orgalist-tests.el --- Orgalist advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'orgalist)
(let ((file (expand-file-name
             (if (equal (getenv "EMACSVOX_ORG_TEST_LOAD") "compiled")
                 "../lisp/integrations/emacsvox-orgalist.elc"
               "../lisp/integrations/emacsvox-orgalist.el")
             (file-name-directory (or load-file-name buffer-file-name)))))
  (load file nil t t)
  (unless (file-equal-p file (symbol-file 'emacsvox-orgalist--install-advice 'defun))
    (error "Orgalist tests loaded the wrong implementation")))

(ert-deftest emacsvox-orgalist-advice-is-current-and-direct ()
  "Current Orgalist targets use native advice directly."
  (dolist (target emacsvox-orgalist--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-orgalist-checkbox-without-org-activation ()
  "Report the changed item without installing the Org desktop integration."
  (let ((form
         `(progn
            (load ,(symbol-file 'orgalist-mode 'defun) nil t t)
            (load ,(symbol-file 'emacsvox-orgalist--install-advice 'defun) nil t t)
            (with-temp-buffer
              (text-mode)
              (orgalist-mode 1)
              (insert "- [ ] Pear")
              (let (spoken)
                (cl-letf (((symbol-function 'emacsvox-aural-submit)
                           (lambda (text &rest _) (push text spoken))))
                  (call-interactively #'orgalist-check-item))
                (unless (equal spoken '("Checked Pear"))
                  (error "Unexpected checkbox speech %S" spoken))))
            (when (or (featurep 'emacsvox-org)
                      (advice-member-p 'emacsvox--advice-org-toggle-checkbox-around
                                       'org-toggle-checkbox))
              (error "Orgalist activated Org commands")))))
    (with-temp-buffer
      (unless (zerop (call-process
                      (expand-file-name invocation-name invocation-directory) nil t nil
                      "-Q" "--batch" "-L" emacsvox-lisp-directory
                      "--eval" "(setq load-prefer-newer t)" "-l" "emacsvox-preamble"
                      "--eval" (prin1-to-string form)))
        (ert-fail (buffer-string))))))

(defun emacsvox-test--orgalist-words (wire)
  "Return the words in text packets on WIRE."
  (cl-loop for line in (split-string wire "\n")
           when (string-match "\\`q {\\(.*\\)}\\'" line)
           append (split-string (match-string 1 line))))

(defun emacsvox-test--orgalist-checkbox ()
  "Exercise the checkbox commands at the end of the current buffer."
  (insert "- [x] Cherries")
  (let ((tts-punctuation-mode 'none) (emacsvox-speak-messages nil))
    (should (eq (key-binding (kbd "C-c C-c")) 'orgalist-check-item))
    (dolist (step '((nil unchecked "Unchecked Cherries" t)
                    (nil checked "Checked Cherries" t)
                    ((16) partial "Partial Cherries" t)
                    ((16) partial "Partial Cherries" nil)
                    ((4) absent "Checkbox removed Cherries" t)
                    (nil absent "No checkbox" nil)
                    ((4) unchecked "Unchecked Cherries" t)))
      (pcase-let* ((`(,prefix ,state ,words ,changed) step)
                   (out (emacsvox-test--command-output 'orgalist-check-item prefix))
                   (plan (caadr out))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (equal (emacsvox-test--orgalist-words (car out)) (split-string words)))
        (should (eq (and (string-search "/button." (car out)) t) changed))
        (should (= 1 (length (cadr out))))
        (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                    'orgalist))
        (should (eq (plist-get facts :role) 'org-item))
        (should (eq (plist-get facts :org-checkbox-state) state))
        (should (eq (plist-get facts :org-action) (and changed 'checkbox-toggled)))
        (should (string-search ":org-checkbox-state" (nth 2 out)))))))

(ert-deftest emacsvox-orgalist-checkbox-in-text-and-mail ()
  "Confirm one state per command, including repeated and missing boxes."
  (dolist (mode '(text-mode message-mode))
    (with-temp-buffer
      (funcall mode)
      (orgalist-mode 1)
      (when (eq mode 'message-mode)
        (insert "Subject: Supplies\n" mail-header-separator "\n"))
      (unwind-protect
          (emacsvox-test--orgalist-checkbox)
        (set-buffer-modified-p nil)))))

(ert-deftest emacsvox-orgalist-item-presentation-and-rules ()
  "Use Orgalist rules and preserve the visible parts of a description."
  (with-temp-buffer
    (text-mode)
    (orgalist-mode 1)
    (insert "- Parent\n- [ ] Fruit :: Fresh " (propertize "Melon" 'secret ?*)
            " " (propertize "Grapes" 'personality 'inaudible) " Pear")
    (let ((emacsvox-aural-user-rules
           '((:id quiet-checked-box
              :match (:role org-item :module orgalist :org-checkbox-state checked
                      :legacy-cue button)
              :render (:before (:remove (legacy-cue)))))))
      (dolist (command '(orgalist-check-item orgalist-indent-item))
        (let* ((out (emacsvox-test--command-output command))
               (words (emacsvox-test--orgalist-words (car out))))
          (should (equal (car words) (if (eq command 'orgalist-check-item)
                                         "Checked" "Indent")))
          (dolist (word '("Fruit" "Fresh" "Pear")) (should (member word words)))
          (should-not (member "Grapes" words))
          (dolist (record (cddr out)) (should-not (string-search "Melon" record)))
          (should-not (string-search "/button." (car out)))
          (should (string-search "Melon Grapes" (buffer-string))))))))

(ert-deftest emacsvox-orgalist-indent-and-cycle ()
  "Read the column after individual and tree edits, including an empty item."
  (with-temp-buffer
    (text-mode)
    (orgalist-mode 1)
    (insert "- Parent\n- Peaches")
    (dolist (step '(("M-<right>" 2) ("M-<left>" 0)
                    ("M-S-<right>" 2) ("M-S-<left>" 0)))
      (let* ((command (key-binding (kbd (car step))))
             (out (emacsvox-test--command-output command)))
        (should (= (current-indentation) (cadr step)))
        (should (equal (emacsvox-test--orgalist-words (car out))
                       (list "Indent" (number-to-string (cadr step)) "Peaches")))
        (should (= 1 (length (cadr out))))))
    (insert "\n- ")
    (let ((last-command nil))
      (dolist (indent '(2 0))
        (let ((command (key-binding (kbd "TAB"))))
          (should (eq command 'orgalist--cycle-indentation))
          (should (equal (emacsvox-test--orgalist-words
                          (car (emacsvox-test--command-output command)))
                         (list "Indent" (number-to-string indent))))
          (should (= (current-indentation) indent))
          (setq last-command command))))))

(provide 'emacsvox-orgalist-tests)
;;; emacsvox-orgalist-tests.el ends here
