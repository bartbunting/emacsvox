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
    (pcase-let ((`(,target ,function . ,_) entry))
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

(ert-deftest emacsvox-flycheck-only-signals-a-completed-check ()
  "Check the actual status of explicit, automatic and interrupted checks."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (text-mode)
      (insert "Orchard.\n")
      (let* ((checker (make-symbol "fruit-check"))
             (flycheck-checkers (list checker))
             (flycheck-check-syntax-automatically nil)
             (flycheck-auto-display-errors-after-checking nil)
             (emacsvox-speak-messages nil)
             callback immediate
             (finish (lambda () (interactive) (funcall callback 'finished nil))))
        (flycheck-define-generic-checker
         checker "Report a synthetic status."
         :start (lambda (_ cb)
                  (setq callback cb)
                  (pcase immediate
                    ('finished (funcall cb 'finished nil))
                    ('errored (funcall cb 'errored "Check failed"))))
         :interrupt #'ignore :modes '(text-mode))
        (flycheck-mode 1)
        (let* ((flycheck-checkers nil)
               (out (emacsvox-test--command-output #'flycheck-buffer)))
          (should (eq flycheck-last-status-change 'no-checker))
          (should-not (string-match-p "/task-done\\.\\|Checking buffer" (car out))))
        (let ((wire (car (emacsvox-test--command-output #'flycheck-buffer))))
          (should (flycheck-running-p))
          (should (string-search "Checking buffer" wire))
          (should-not (string-search "/task-done." wire)))
        (should (string-search "/task-done." (car (emacsvox-test--command-output finish))))
        (should (eq flycheck-last-status-change 'finished))
        (emacsvox-test--command-output #'flycheck-buffer)
        (flycheck-stop)
        (flycheck-buffer)
        (should-not (string-search "/task-done." (car (emacsvox-test--command-output finish))))
        (emacsvox-test--command-output #'flycheck-buffer)
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (should-not (string-search "/task-done." (car (emacsvox-test--command-output finish))))))
        (dolist (status '(finished errored))
          (setq immediate status)
          (let ((wire (car (emacsvox-test--command-output #'flycheck-buffer))))
            (should (eq flycheck-last-status-change status))
            (should-not (string-search "Checking buffer" wire))
            (should (eq (eq status 'finished) (and (string-search "/task-done." wire) t)))))))))

(ert-deftest emacsvox-flycheck-completion-follows-the-requested-check ()
  "Wait for an explicit recheck queued behind a running checker."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer (generate-new-buffer-name "FruitSource"))
      (text-mode)
      (let* ((checker (make-symbol "fruit-check"))
             (flycheck-checkers (list checker))
             (flycheck-check-syntax-automatically nil)
             (flycheck-interrupt-running-checks nil)
             (flycheck-auto-display-errors-after-checking nil)
             (emacsvox-speak-messages nil)
             callback
             (finish (lambda () (interactive) (funcall callback 'finished nil))))
        (flycheck-define-generic-checker
         checker "Wait for a result."
         :start (lambda (_ cb) (setq callback cb))
         :modes '(text-mode))
        (flycheck-mode 1)
        (dolist (first '(explicit automatic cancelled refused))
          (if (eq first 'explicit)
              (emacsvox-test--command-output #'flycheck-buffer)
            (flycheck-buffer))
          (let ((previous callback))
            (emacsvox-test--command-output #'flycheck-buffer)
            (should (flycheck-deferred-check-p))
            (if (eq first 'cancelled)
                (flycheck-clear t)
              (let ((buffer-read-only (eq first 'refused)))
                (should-not (string-search "/task-done."
                                           (car (emacsvox-test--command-output finish))))))
            (when (memq first '(cancelled refused))
              (should-not (flycheck-running-p))
              (flycheck-buffer))
            (should (flycheck-running-p))
            (should-not (eq callback previous))
            (let ((wire (car (emacsvox-test--command-output finish))))
              (should (= (if (memq first '(cancelled refused)) 1 2)
                         (length (split-string wire "/task-done\\.")))))))))))

(ert-deftest emacsvox-flycheck-clear-reports-an-actual-change ()
  "Keep the sound and words together only on a real clear."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-flycheck-test--setup)
      (let ((out (emacsvox-test--command-output #'flycheck-clear)))
        (should-not flycheck-current-errors)
        (should (= 1 (length (nth 1 out))))
        (should (string-search "/task-done." (car out)))
        (should (string-search "Cleared errors" (car out))))
      (should-not (nth 1 (emacsvox-test--command-output #'flycheck-clear))))))

(ert-deftest emacsvox-flycheck-list-respects-the-display-action ()
  "Distinguish an error list in this window, another window and no window."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-flycheck-test--setup)
      (let ((source (current-buffer))
            (flycheck-error-list-buffer (generate-new-buffer-name "*Fruit Errors*")))
        (unwind-protect
            (dolist (flycheck-error-list-display-buffer-action
                     '((display-buffer-same-window)
                       (display-buffer-no-window (allow-no-window . t))
                       (display-buffer-pop-up-window)))
              (switch-to-buffer source)
              (delete-other-windows)
              (let* ((wire (car (emacsvox-test--command-output #'flycheck-list-errors)))
                     (window (get-buffer-window flycheck-error-list-buffer)))
                (if window
                    (progn
                      (should (string-search "Displayed error listing" wire))
                      (should (eq (not (eq window (selected-window)))
                                  (and (string-search "other window" wire) t))))
                  (should-not (string-match-p "Displayed error listing\\|/task-done\\." wire)))))
          (when-let* ((list-buffer (get-buffer flycheck-error-list-buffer)))
            (kill-buffer list-buffer)))))))

(provide 'emacsvox-flycheck-tests)
;;; emacsvox-flycheck-tests.el ends here
