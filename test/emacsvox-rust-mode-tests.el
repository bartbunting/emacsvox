;;; emacsvox-rust-mode-tests.el --- Rust advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'rust-mode)
(require 'rustic)
(load (expand-file-name "../lisp/integrations/emacsvox-rust-mode.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-rust-mode-advice-is-current-and-direct ()
  "Every retained Rust target exists and uses native advice directly."
  (dolist (target emacsvox-rust-mode--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (should-not (fboundp 'rustic-end-of-string)))

(ert-deftest emacsvox-rust-mode-navigation-follows-point ()
  "Read each actual Rust or Rustic movement with its cue."
  (with-temp-buffer
    (let ((rust-always-locate-project-on-open nil)
          (emacsvox-speak-messages nil))
      (rust-mode)
      (insert "fn orange() {\n    println!(\"fruit\");\n}\nfn apple() {}\n")
      (dolist (cmd '(rust-beginning-of-defun rustic-beginning-of-defun
                     rust-end-of-defun rustic-end-of-defun))
        (should (advice-member-p 'emacsvox cmd))
        (let ((forward (memq cmd '(rust-end-of-defun rustic-end-of-defun))))
          (goto-char (if forward (point-max) (point-min)))
          (should-not (nth 1 (emacsvox-test--command-output cmd)))
          (goto-char (if forward (point-min) (point-max)))
          (let ((out (emacsvox-test--command-output cmd)))
            (should (= 1 (length (nth 1 out))))
            (should (string-search "large-movement" (car out)))
            (if forward
                (should (= (line-number-at-pos) 3))
              (should (string-search "apple" (car out)))))))
      (let ((out (emacsvox-test--command-output
                  (lambda () (interactive) (goto-char (point-max))
                    (rust-beginning-of-defun)))))
        (should-not (nth 1 out))
        (should (looking-at "fn apple"))))))

(ert-deftest emacsvox-rust-mode-format-miss-keeps-the-message ()
  "Leave rustfmt's own report audible if there is no error buffer."
  (with-temp-buffer
    (let ((rust-rustfmt-buffername (generate-new-buffer-name "*no rustfmt*"))
          (inhibit-message nil) (emacsvox-speak-messages t))
      (insert "fn orange() {}\n")
      (goto-char (point-min))
      (let ((wire (car (emacsvox-test--command-output #'rust-goto-format-problem))))
        (should-not (string-search "large-movement" wire))
        (should-not (string-search "orange" wire))
        (when (display-graphic-p)
          (should (string-search "no problems" wire)))))))

(ert-deftest emacsvox-rust-mode-reports-only-interactive-formatting ()
  "Do not add an interactive completion cue to automatic formatting."
  (with-temp-buffer
    (let ((rust-format-on-save t)
          (rust-rustfmt-buffername (generate-new-buffer-name "*no rustfmt*"))
          (emacsvox-speak-messages nil))
      (cl-letf (((symbol-function 'rust--format-call) #'ignore)
                ((symbol-function 'executable-find) (lambda (&rest _) "rustfmt")))
        (should-not (nth 1 (emacsvox-test--command-output
                            (lambda () (interactive) (rust-before-save-method)))))
        (should (string-search "task-done"
                               (car (emacsvox-test--command-output #'rust-format-buffer))))))))

(ert-deftest emacsvox-rust-mode-cargo-dispatch-is-not-completion ()
  "Wait for the compilation result before reporting success."
  (with-temp-buffer
    (let ((rust-buffer-project (expand-file-name "Cargo.toml"))
          (emacsvox-speak-messages nil)
          launches)
      (cl-letf (((symbol-function 'compile)
                 (lambda (command &rest _) (push command launches) (current-buffer))))
        (dolist (cmd '(rust-compile rust-test rust-run rust-run-clippy))
          (let ((out (emacsvox-test--command-output cmd)))
            (should (pop launches))
            (should-not (string-search "task-done" (car out)))))))))

(ert-deftest emacsvox-rust-mode-protects-rustfmt-copies ()
  "Keep source marks in the diagnostic buffer and its optional echo."
  (let ((rust-rustfmt-buffername (generate-new-buffer-name "*test rustfmt*"))
        (rust-format-show-buffer nil)
        (emacsvox-speak-messages t)
        (inhibit-message nil))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq-local voice-lock-mode t)
        (let ((name (buffer-name)) (source (current-buffer)))
          (insert "fn main() {\n  let Mute = 12 Pears;\n}\n")
          (goto-char (point-min))
          (search-forward "Mute")
          (put-text-property (- (point) 4) (point) 'personality 'inaudible)
          (search-forward "Pears")
          (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
          (goto-char (point-min))
          (with-temp-buffer
            (rename-buffer rust-rustfmt-buffername)
            (insert "error: expected expression, found `Pears`\n"
                    " --> <stdin>:2:17\n  |\n2 |   let Mute = 12 Pears;\n")
            (rust--format-fix-rustfmt-buffer name)
            (should (looking-at "2:17"))
            (save-excursion
              (goto-char (point-min))
              (dotimes (_ 2)
                (search-forward "Pears")
                (should (emacsvox-aural--password-at-p (1- (point)))))
              (search-backward "Mute")
              (should (eq 'inaudible (get-text-property (point) 'personality))))
            (with-current-buffer source
              (should (= (point) (point-min)))
              (let* ((out (emacsvox-test--command-output #'rust-goto-format-problem))
                     (wire (car out)))
                (should (looking-at "Pears"))
                (should-not (string-search "Mute" wire))
                (should (string-search "large-movement" wire))
                (when (display-graphic-p)
                  (should (string-search "expression" wire))
                  (emacsvox-test--check-live-only out "Pears"))))))))))

(ert-deftest emacsvox-rust-mode-skips-stale-rustfmt-copies ()
  "Leave changed excerpts and unrelated tokens at the same column alone."
  (with-temp-buffer
    (insert (propertize "Pears" 'secret t) " + 1;\n")
    (let ((name (buffer-name))
          (rust-rustfmt-buffername (generate-new-buffer-name "*test rustfmt*")))
      (with-temp-buffer
        (rename-buffer rust-rustfmt-buffername)
        (insert "error: found `Pears`\n --> <stdin>:1:1\n1 | Pears + 2;\n"
                "error: found `Apple`\n --> <stdin>:1:1\n1 | Pears + 1;\n")
        (rust--format-fix-rustfmt-buffer name)
        (goto-char (point-max))
        (search-backward "Pears")
        (should (emacsvox-aural--password-at-p (point)))
        (should-not (text-property-not-all
                     (point-min) (point) 'emacsvox-aural--password-source nil))))))

(provide 'emacsvox-rust-mode-tests)
;;; emacsvox-rust-mode-tests.el ends here
