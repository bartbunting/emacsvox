;;; emacsvox-flymake-tests.el --- Flymake advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Flymake advice.

;;; Code:

(require 'cl-lib)
(require 'ert)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-flymake.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(require 'emacsvox-advice)
(require 'emacsvox-test-speech)

(ert-deftest emacsvox-flymake-advice-is-directly-registered ()
  "Current Flymake navigation uses native advice without loading the legacy backend."
  (dolist (command '(flymake-goto-next-error flymake-goto-prev-error
                     flymake-goto-diagnostic flymake-show-diagnostic))
    (should (advice-member-p 'emacsvox command)))
  (unless (featurep 'flymake-proc)
    (should-not (fboundp 'flymake-compile))
    (should-not (fboundp 'flymake-proc-compile))))

(defun emacsvox-flymake-test--report (report &rest _)
  "Give REPORT two diagnostics in the current buffer."
  (funcall report
           (list (flymake-make-diagnostic
                  (current-buffer) 8 12 :warning (concat "Check " (propertize "Melon" 'secret t)))
                 (flymake-make-diagnostic (current-buffer) 21 25 :error "Expected punctuation"))))

(defun emacsvox-flymake-test--setup ()
  "Use a local backend and synchronous checks on three lines of text."
  ;; Flymake formats help text in the selected window's buffer.
  (switch-to-buffer (current-buffer))
  (insert "First.\nPineapple.\nA Kiwi branch.\n")
  (goto-char (point-min))
  (let ((tts-quiet t))
    (setq-local flymake-diagnostic-functions '(emacsvox-flymake-test--report))
    (flymake-mode 1)
    (flymake-start nil t))
  (should (= 2 (length (flymake-diagnostics)))))

(ert-deftest emacsvox-flymake-navigation-keeps-diagnostic-and-line ()
  "Moving in either direction must not stop the cue or diagnostic."
  (with-temp-buffer
    (emacsvox-flymake-test--setup)
    (let ((emacsvox-speak-messages t)
          (emacsvox-last-message nil)
          (inhibit-message nil))
      (dolist (cmd '(flymake-goto-next-error flymake-goto-prev-error))
        (let* ((out (emacsvox-test--command-output cmd))
               (wire (car out)))
          (should (= (point) 8))
          (emacsvox-test--check-live-only out "Melon")
          (should-not (string-search "Melon" emacsvox-last-message))
          (should (< (string-search "/large-movement." wire)
                     (string-search "Melon" wire)
                     (string-search "Pineapple" wire)))
          (should-not (string-match "^s$" wire (string-search "/large-movement." wire)))
          (should (= 2 (length (cadr out)))))
        (goto-char 21)))))

(ert-deftest emacsvox-flymake-navigation-honours-message-settings ()
  "Both filtering and disabling notices leave source navigation intact."
  (with-temp-buffer
    (emacsvox-flymake-test--setup)
    (dolist (emacsvox-speak-messages '(nil t))
      (goto-char (point-min))
      (let* ((ems--message-filter (if emacsvox-speak-messages "Melon" "Other"))
             (wire (car (emacsvox-test--command-output #'flymake-goto-next-error))))
        (should (string-search "Pineapple" wire))
        (should-not (string-search "Melon" wire))))
    (let ((ems--interactive-fn-name 'flymake-goto-prev-error)
          (emacsvox-speak-messages nil))
      (cl-letf (((symbol-function 'emacsvox--present-diagnostic-line) (lambda (&rest _) (ert-fail "Nested move"))))
        (flymake-goto-next-error)
        (should (= (point) 21))
        (should (eq ems--interactive-fn-name 'flymake-goto-prev-error))))))

(ert-deftest emacsvox-flymake-navigation-empty-diagnostic ()
  "Even an empty help result leaves the destination line readable."
  (with-temp-buffer
    (emacsvox-flymake-test--setup)
    (let ((emacsvox-speak-messages t) (inhibit-message nil) (flymake-wrap-around nil))
      (dolist (ov (overlays-at 8))
        (when (overlay-get ov 'flymake-diagnostic)
          (overlay-put ov 'help-echo (lambda (&rest _) ""))))
      (let ((out (emacsvox-test--command-output #'flymake-goto-next-error)))
        (should (= (length (cadr out)) 1))
        (should (string-search "Pineapple" (car out))))
      (goto-char (point-max))
      (should-error (emacsvox-test--command-output #'flymake-goto-next-error)
                    :type 'user-error))))

(ert-deftest emacsvox-flymake-list-reads-source-on-return ()
  "Return reads the destination with the movement sound once."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-flymake-test--setup)
      (let ((source (current-buffer))
            (emacsvox-speak-messages nil))
        (flymake-show-buffer-diagnostics)
        (let ((list (get-buffer (flymake--diagnostics-buffer-name))))
          (unwind-protect
              (progn
                (select-window (get-buffer-window list))
                (goto-char (point-min))
                (let* ((out (emacsvox-test--command-output #'flymake-goto-diagnostic))
                       (wire (car out)))
                  (should (eq source (current-buffer)))
                  (should (= (length (cadr out)) 1))
                  (should (< (string-search "/large-movement." wire)
                             (string-search "Pineapple" wire)))))
            (when (buffer-live-p list) (kill-buffer list))))))))

(ert-deftest emacsvox-flymake-preview-reads-the-displayed-source ()
  "A preview reads the chosen source window and leaves the list selected."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (emacsvox-flymake-test--setup)
      (overlay-put (make-overlay 8 17) 'secret t)
      (let ((source (current-buffer)) (name (flymake--diagnostics-buffer-name))
            (emacsvox-speak-messages nil) (next-error-last-buffer nil))
        (unwind-protect
            (progn
              (flymake-show-buffer-diagnostics)
              (select-window (get-buffer-window name))
              (goto-char (point-min))
              (split-window (get-buffer-window source) nil 'right)
              (let* ((list-window (selected-window))
                     (windows (get-buffer-window-list source))
                     (preview (cadr windows))
                     (display-buffer-overriding-action
                      (list (lambda (buf _alist) (when (eq buf source) preview)))))
                (set-window-point (car windows) 1)
                (set-window-point preview 1)
                (let* ((out (emacsvox-test--command-output (key-binding (kbd "SPC"))))
                       (wire (car out)))
                  (should (eq (selected-window) list-window))
                  (should (= (point) (point-min)))
                  (should (= (window-point preview) 8))
                  (should (= (window-point (car windows)) 1))
                  (emacsvox-test--check-live-only out "Pineapple")
                  (should-not (string-match-p "First\\|Melon" wire))
                  (should (< (string-search "Pineapple" wire)
                             (string-search "/select-object." wire)))
                  (should (length= (nth 1 out) 1)))))
          (when (get-buffer name) (kill-buffer name)))))))

(ert-deftest emacsvox-flymake-list-skips-unreachable-diagnostics ()
  "A stale position can leave point on an unrelated line at the buffer end."
  (require 'emacsvox-compile)
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-flymake-test--setup)
      (let ((name (flymake--diagnostics-buffer-name))
            (emacsvox-speak-messages nil) (next-error-last-buffer nil)
            (next-error-verbose nil))
        (unwind-protect
            (progn
              (flymake-show-buffer-diagnostics)
              (narrow-to-region 1 6)
              (dolist (cmd '(flymake-show-diagnostic flymake-goto-diagnostic
                             next-error-this-buffer-no-select))
                (when (commandp cmd)
                  (select-window (get-buffer-window name))
                  (goto-char (point-min))
                  (let ((out (emacsvox-test--command-output cmd)))
                    (should-not (string-search "First" (car out)))
                    (should-not (nth 1 out))))))
          (when (get-buffer name) (kill-buffer name)))))))

(ert-deftest emacsvox-flymake-compile-does-not-announce-early-success ()
  "Let the compilation hooks own the launch and outcome."
  (require 'flymake-proc)
  (let (started)
    (cl-letf (((symbol-function 'compile) (lambda () (interactive) (setq started t)))
              ((symbol-function 'flymake-proc-stop-all-syntax-checks) #'ignore))
      (let ((out (emacsvox-test--command-output #'flymake-proc-compile)))
        (should started)
        (should-not (string-search "/task-done." (car out)))))))

(provide 'emacsvox-flymake-tests)
;;; emacsvox-flymake-tests.el ends here
