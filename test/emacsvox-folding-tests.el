;;; emacsvox-folding-tests.el --- Folding advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'emacsvox-test-speech)
(require 'folding)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-folding.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-folding-current-targets-exist ()
  "Every advised Folding target exists in the installed package."
  (dolist (target emacsvox-folding--advice-targets)
    (should (fboundp target))))

(ert-deftest emacsvox-folding-advice-is-directly-registered ()
  "Folding advice uses native advice directly."
  (dolist (target emacsvox-folding--advice-targets)
    (let* ((suffix (if (memq target emacsvox-folding--around-targets)
                       "around" "after"))
           (function (intern (format "emacsvox--advice-%s-%s" target suffix))))
      (should (advice-member-p function target)))))

(defun emacsvox-test--folding-output (command icon word &optional prefix)
  "Check COMMAND with PREFIX for one ICON before WORD.  Return the output."
  (let* ((out (emacsvox-test--command-output command prefix))
         (wire (car out))
         (sound (concat "/" icon "."))
         (pos (string-search sound wire)))
    (should pos)
    (should-not (string-search sound wire (1+ pos)))
    (should-not (string-search "\ns\n" wire pos))
    (should (< pos (string-search word wire)))
    (should-not (string-search "Berries" (prin1-to-string out)))
    (should-not (string-search "Folding buffer" wire))
    (should-not (string-search "Unfolding buffer" wire))
    out))

(ert-deftest emacsvox-folding-new-fold-cue-survives-its-hint ()
  "Queue the opening cue with the naming hint when messages are spoken."
  (dolist (emacsvox-speak-messages '(t nil))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacs-lisp-mode)
        (insert ";; Note\n;; End\n")
        (goto-char (point-min))
        (cl-letf (((get 'folding-mode 'font-lock) '(emacs-lisp-mode)))
          (folding-mode 1))
        (push-mark 9 t t)
        (let* ((emacsvox-last-message nil)
               (wire (car (emacsvox-test--command-output 'folding-fold-region)))
               (icon (string-search "/open-object." wire)))
          (should (buffer-narrowed-p))
          (should icon)
          (should-not (string-search "\ns\n" wire icon))
          ;; Batch Emacs has no echo-area message for the reader.
          (should (eq (and emacsvox-speak-messages (not noninteractive))
                      (and (string-search "Specify a meaningful name" wire icon)
                           t))))))))

(ert-deftest emacsvox-folding-commands-follow-the-displayed-fold ()
  "Change the view, then repeat the same command without a false cue."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacs-lisp-mode)
      (insert ";;{{{ Apple\n  (list \"Berries\")\n;;}}}\n\n;;{{{ "
              (propertize "Vines" 'secret t) " "
              (propertize "Garden" 'personality 'inaudible)
              "\n  (list \"White\")\n;;}}}\n")
      (goto-char (point-min))
      (let ((folding-allow-overlays nil) (folding-folding-on-startup t)
            (emacsvox-speak-messages t) (voice-lock-mode t))
        ;; Don't install Folding's keywords in every Emacs Lisp buffer.
        (cl-letf (((get 'folding-mode 'font-lock) '(emacs-lisp-mode)))
          (folding-mode 1))
        (should (eq selective-display t))
        (dolist (step '((folding-open-buffer "open-object")
                        (folding-whole-buffer "close-object")
                        (folding-show-current-subtree "open-object")
                        (folding-show-current-subtree "close-object" (4))))
          (pcase-let ((`(,command ,icon . ,prefix) step))
            (emacsvox-test--folding-output command icon "Apple" (car prefix))
            (should (equal "" (car (emacsvox-test--command-output
                                    command (car prefix)))))))
        (let ((emacsvox-speak-messages nil))
          (forward-line 1)
          (let ((out (emacsvox-test--folding-output
                      'folding-next-visible-heading "large-movement" "Vines")))
            (emacsvox-test--check-live-only out "Vines")
            (should-not (string-search "Garden" (car out))))
          (should (equal "" (car (emacsvox-test--command-output
                                  'folding-next-visible-heading))))
          (emacsvox-test--folding-output
           'folding-previous-visible-heading "large-movement" "Apple")
          (forward-char 2)
          (should (equal "" (car (emacsvox-test--command-output
                                  'folding-previous-visible-heading)))))
        (emacsvox-test--folding-output 'folding-toggle-show-hide "button" "Apple")
        (emacsvox-test--folding-output 'folding-toggle-show-hide "button" "Apple")))))

(ert-deftest emacsvox-folding-region-and-narrowing ()
  "Report actual region and narrowing changes, including a quiet nested call."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacs-lisp-mode)
      (insert ";;{{{ Apple\n\n;; Berries\n\n;;}}}\n;; Tail\n")
      (goto-char (point-min))
      (let ((folding-allow-overlays nil) (folding-folding-on-startup t)
            (folding-narrow-by-default t) (emacsvox-speak-messages nil))
        (cl-letf (((get 'folding-mode 'font-lock) '(emacs-lisp-mode)))
          (folding-mode 1))
        (push-mark (point-max) t t)
        (emacsvox-test--folding-output 'folding-region-open-close "button" "Apple")
        (should (equal "" (car (emacsvox-test--command-output
                                'folding-region-open-close))))
        (emacsvox-test--folding-output
         'folding-region-open-close "button" "Apple" '(4))
        (deactivate-mark)
        (emacsvox-test--folding-output 'folding-shift-in "open-object" "Apple")
        (should (buffer-narrowed-p))
        (emacsvox-test--folding-output 'folding-show-all "open-object" "Apple")
        (should-not (buffer-narrowed-p))
        (should (equal "" (car (emacsvox-test--command-output 'folding-show-all))))
        (should (equal "" (car (emacsvox-test--command-output
                                (lambda () (interactive) (folding-open-buffer))))))
        (should-not (search-forward "\r" nil t))))))

(ert-deftest emacsvox-folding-graphical-mode-and-rejected-subtree ()
  "Read the final mode and keep the package's own interactive refusal."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacs-lisp-mode)
      (insert ";;{{{ Apple\n;; Berries\n;;}}}\n;; Tail\n")
      (goto-char (point-min))
      (let ((folding-allow-overlays nil) (folding-folding-on-startup t)
            (emacsvox-speak-messages t) (emacsvox-last-message nil))
        (setq header-line-format "Fruit notes")
        (let ((wire (cl-letf (((get 'folding-mode 'font-lock) '(emacs-lisp-mode)))
                      (car (emacsvox-test--folding-output
                            'folding-mode "button" "Fruit notes")))))
          (should folding-mode)
          (should (string-search "/ellipses." wire)))
        (goto-char (point-max))
        (let ((wire (car (emacsvox-test--command-output
                          'folding-show-current-subtree))))
          (should (string-match-p "not at fold beginning" wire))
          (should-not (string-search "/open-object." wire)))
        (let ((wire (car (emacsvox-test--folding-output
                          'folding-mode "button" "Fruit notes"))))
          (should-not folding-mode)
          (should-not (string-search "/ellipses." wire)))))))

(provide 'emacsvox-folding-tests)
;;; emacsvox-folding-tests.el ends here
