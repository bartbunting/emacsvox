;;; emacsvox-sgml-mode-tests.el --- SGML advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'sgml-mode)
(load
 (expand-file-name "../lisp/integrations/emacsvox-sgml-mode.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-sgml-advice-is-directly-registered ()
  (dolist
      (entry
       '((sgml-skip-tag-forward :after)
         (sgml-skip-tag-backward :after)
         (sgml-slash :around)
         (sgml-delete-tag :after)
         (sgml-name-char :around)
         (sgml-tags-invisible :after)))
    (pcase-let ((`(,target ,where) entry))
      (let ((function
             (intern (format "emacsvox--advice-%s-%s"
                             target (substring (symbol-name where) 1)))))
        (should (commandp target))
        (should (advice-member-p function target))))))

(ert-deftest emacsvox-sgml-navigation-feedback-is-target-aware ()
  (let ((ems--interactive-fn-name 'sgml-skip-tag-backward) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-sgml-skip-tag-forward-after)
      (emacsvox--advice-sgml-skip-tag-backward-after))
    (should (equal (nreverse events) '(large-movement line)))))

(ert-deftest emacsvox-sgml-name-char-asks-once ()
  "The native prompt and inserted entity remain audible with messages off."
  (require 'emacsvox-test-speech)
  (dolist (mode '(html-mode sgml-mode))
    (dolist (enabled '(t nil))
      (with-temp-buffer
        (funcall mode)
        (insert "Orange ")
        (let* ((emacsvox-speak-messages enabled) (inhibit-message nil)
               (emacsvox-last-message nil) (unread-command-events (list ?&))
               (out (emacsvox-test--command-output (key-binding (kbd "C-c C-n"))))
               (wire (car out))
               (plan (car (last (cadr out))))
               (context (emacsvox-aural-concrete-plan-context plan)))
          (should (equal "Orange &amp;" (buffer-string)))
          (should-not (string-search "Type the char" wire))
          (should (< (string-search "Enter char" wire) (string-search "&amp;" wire)))
          (should-not (string-search "Orange" wire))
          (should (eq 'sgml-mode (plist-get context :module)))
          (should (eq 'edit (plist-get context :occasion)))
          (should (memq 'object-changed
                        (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))))))

(ert-deftest emacsvox-sgml-programmatic-name-char-runs-once-quietly ()
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (sgml-mode)
    (let ((out (emacsvox-test--command-output
                (lambda () (interactive) (sgml-name-char ?&)))))
      (should (equal "&amp;" (buffer-string)))
      (should-not (cadr out)))))

(ert-deftest emacsvox-sgml-no-op-edits-are-quiet ()
  "Do not echo the preceding letter or confirm a deletion on nonpositive counts."
  (require 'emacsvox-test-speech)
  (dolist (mode '(html-mode sgml-mode))
    (with-temp-buffer
      (funcall mode)
      (let ((kill-ring nil) (interprogram-cut-function nil)
            (interprogram-paste-function nil) (sgml-quick-keys 'close))
        (insert "Orange")
        (dolist (count '(0 -2))
          (dolist (command '(sgml-slash sgml-delete-tag))
            (let ((out (emacsvox-test--command-output command count)))
              (should-not (car (cadr out)))
              (should (string-empty-p (car out)))
              (should (equal (buffer-string) "Orange")))))
        (insert "<")
        (let ((out (emacsvox-test--command-output #'sgml-slash)))
          (should (equal (buffer-string) "Orange"))
          (should (string-empty-p (car out))))
        (should (string-search "slash" (car (emacsvox-test--command-output #'sgml-slash))))
        (should (equal (buffer-string) "Orange/"))
        (erase-buffer)
        (insert "<p>Fruit</p>")
        (goto-char 1)
        (let* ((out (emacsvox-test--command-output (key-binding (kbd "C-c C-d"))))
               (plan (car (cadr out))))
          (should (equal (buffer-string) "Fruit"))
          (should (string-search "/delete-object." (car out)))
          (should (eq 'sgml-delete-tag
                      (plist-get (emacsvox-aural-concrete-plan-facts plan) :code-edit-kind))))))))

(ert-deftest emacsvox-sgml-copies-the-enclosing-tags-speech-marks ()
  "Leave the first name public and protect only the generated inner copy."
  (require 'emacsvox-test-speech)
  (dolist (mode '(sgml-mode html-mode))
    (dolist (command '(sgml-close-tag sgml-slash))
      (with-temp-buffer
        (funcall mode)
        (setq-local voice-lock-mode t sgml-quick-keys 'close)
        (insert "<leafpearjam><" (propertize "leaf" 'personality 'voice-animate)
                "pear" (propertize "jam" 'personality 'inaudible)
                " title=\"fruit\">Orange")
        (save-excursion
          (search-backward "pear")
          (overlay-put (make-overlay (point) (+ 4 (point))) 'secret t))
        (when (eq command 'sgml-slash) (insert "<"))
        (let* ((last-command-event ?/)
               (out (emacsvox-test--command-output command))
               (end (1- (point)))
               (review (emacsvox-test--command-output
                        (lambda () (interactive)
                          (emacsvox-speak-region (- end 11) end)))))
          (should (string-suffix-p "Orange</leafpearjam>" (buffer-string)))
          (should (eq (get-text-property (- end 11) 'personality) 'voice-animate))
          (should (string-search "leaf" (car review)))
          (should (string-search "hidden password" (car review)))
          (dolist (result (list review out))
            (should-not (string-search "jam" (car result)))
            (dolist (part (list (car result) (nth 2 result) (nth 3 result)))
              (should-not (string-search "pear" part))))
          (should-not (get-text-property 6 'emacsvox-aural--password-source)))))))

(provide 'emacsvox-sgml-mode-tests)
