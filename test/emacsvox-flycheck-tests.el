;;; emacsvox-flycheck-tests.el --- Flycheck advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'flycheck)
(require 'emacsvox-test-speech)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-flycheck.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-flycheck-current-targets-exist ()
  "Every advised Flycheck target exists."
  (dolist (entry emacsvox-flycheck--advice)
    (should (fboundp (car entry)))))

(ert-deftest emacsvox-flycheck-advice-is-directly-registered ()
  "Flycheck advice uses native advice directly."
  (dolist (entry emacsvox-flycheck--advice)
    (pcase-let ((`(,target ,function) entry))
      (should (advice-member-p function target))))
  (dolist (command '(flycheck-next-error flycheck-previous-error flycheck-first-error))
    (should (commandp command))
    (should (advice-member-p 'emacsvox command))))

(defun emacsvox-flycheck-test--setup (&optional long)
  "Show two local diagnostics, with a LONG first message if requested."
  (switch-to-buffer (current-buffer))
  (rename-buffer (generate-new-buffer-name "FruitSource"))
  (text-mode)
  (insert "Orchard.\nA " (propertize "Pear" 'secret t) " tree.\nA Red apple.\n")
  (goto-char (point-min))
  (let ((flycheck-check-syntax-automatically nil)) (flycheck-mode 1))
  (flycheck-report-current-errors
   (list (flycheck-error-new-at
          2 3 'warning
          (concat "Check " (and long (make-string (+ 10 (frame-width)) ?z))
                  " " (propertize "Lime" 'secret t)))
         (flycheck-error-new-at 3 3 'error "Wrong fruit."))))

(ert-deftest emacsvox-flycheck-navigation-is-target-aware ()
  "A nested command leaves the interactive navigation to its caller."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-flycheck-test--setup)
      (let ((ems--interactive-fn-name 'flycheck-previous-error)
            (flycheck-display-errors-function nil))
        (cl-letf (((symbol-function 'emacsvox--present-diagnostic-line)
                   (lambda (&rest _) (ert-fail "Nested move"))))
          (flycheck-next-error)
          (should (= (point) 12))
          (should (eq ems--interactive-fn-name 'flycheck-previous-error)))))))

(ert-deftest emacsvox-flycheck-error-and-line-are-ordered ()
  "Keep the selected diagnostic and then the line in the same speech queue."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-flycheck-test--setup)
      (let ((emacsvox-speak-messages t) (emacsvox-last-message nil)
            (inhibit-message nil)
            (flycheck-display-errors-function #'flycheck-display-error-messages))
        (dolist (cmd '(flycheck-next-error flycheck-previous-error flycheck-first-error))
          (let* ((out (emacsvox-test--command-output cmd))
                 (wire (car out)))
            (should (= (point) 12))
            (emacsvox-test--check-live-only out "Lime")
            (emacsvox-test--check-live-only out "Pear")
            (should-not (string-search "Lime" emacsvox-last-message))
            (should (< (string-search "/large-movement." wire)
                       (string-search "Lime" wire) (string-search "Pear" wire)))
            (should-not (string-match "^s$" wire (string-search "/large-movement." wire)))
            (should (= 2 (length (cadr out)))))
          (goto-char 25))
        (should-error (emacsvox-test--command-output #'flycheck-next-error)
                      :type 'user-error)
        (dolist (emacsvox-speak-messages '(nil t))
          (goto-char (point-min))
          (let* ((ems--message-filter (if emacsvox-speak-messages "Lime" "Other"))
                 (out (emacsvox-test--command-output #'flycheck-next-error)))
            (should-not (string-search "Lime" (car out)))
            (emacsvox-test--check-live-only out "Pear")))))))

(ert-deftest emacsvox-flycheck-explicit-eldoc-stays-with-the-destination ()
  "An explicit ElDoc request keeps the diagnostic even with messages off."
  (skip-unless (fboundp 'flycheck-display-errors-via-eldoc))
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-flycheck-test--setup t)
      (let ((flycheck-display-errors-function #'flycheck-display-errors-via-eldoc)
            (eldoc-echo-area-use-multiline-p nil)
            (emacsvox--last-docs nil))
        (dolist (emacsvox-speak-messages '(t nil))
          (goto-char (point-min))
          (let* ((out (emacsvox-test--command-output #'flycheck-next-error))
                 (wire (car out)))
            (emacsvox-test--check-live-only out "Pear")
            (emacsvox-test--check-live-only out "Lime")
            (should (< (string-search "/large-movement." wire)
                       (string-search "Lime" wire) (string-search "Pear" wire)))
            (should-not (string-match "^s$" wire (string-search "/large-movement." wire)))
            (should-not (string-search "Lime" wire (1+ (string-search "Lime" wire))))))))))

(provide 'emacsvox-flycheck-tests)
;;; emacsvox-flycheck-tests.el ends here
