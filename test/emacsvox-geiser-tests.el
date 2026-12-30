;;; emacsvox-geiser-tests.el --- Geiser advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(mapc #'require '(geiser geiser-compile geiser-doc geiser-edit geiser-mode
                  geiser-repl geiser-xref))
(load (expand-file-name "../lisp/integrations/emacsvox-geiser.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-geiser-advice-is-current-and-direct ()
  "Current Geiser targets use native advice directly."
  (dolist (entry emacsvox-geiser--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defun emacsvox-test--geiser-repl ()
  "Start an isolated Geiser buffer with a Comint prompt and a local pipe."
  (let ((geiser-repl-superparen-mode-p nil) (geiser-repl-autoeval-mode-p nil))
    (geiser-repl-mode))
  (setq-local geiser-impl--implementation 'guile
              geiser-repl--connection nil
              geiser-repl-send-on-return-p t
              comint-prompt-regexp "^fruit> ")
  (let ((process (make-pipe-process :name "geiser-test" :buffer (current-buffer)
                                    :noquery t)))
    (set-marker (process-mark process) (point))
    (comint-output-filter process "fruit> ")
    (goto-char (point-max))
    process))

(ert-deftest emacsvox-geiser-import-reports-only-the-command-sent ()
  "Use the interpreter's input limits across a switch from a longer source."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--geiser-repl)
      (let ((repl (current-buffer)) (emacsvox-speak-messages t)
            (inhibit-message nil) sent)
        (setq-local comint-input-sender (lambda (_process text) (push text sent)))
        (dolist (pending '(nil t))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq-local geiser-impl--implementation 'guile)
            (insert "Unrelated" (make-string 1000 ?x))
            (cl-letf (((symbol-function 'geiser-completion--read-module)
                       (lambda (&rest _) "fruit"))
                      ((symbol-function 'geiser-repl--import-cmd)
                       (lambda (&rest _) "(use-modules (fruit))"))
                      ((symbol-function 'geiser-repl--switch-to-repl)
                       (lambda () (switch-to-buffer repl)))
                      ((symbol-function 'geiser-eval--pending-requests-p) (lambda () pending)))
              (let* ((out (emacsvox-test--command-output #'geiser-repl-import-module))
                     (wire (car out)))
                (should (equal sent '("(use-modules (fruit))")))
                (should (eq (current-buffer) repl))
                (should-not (string-search "Unrelated" wire))
                (if pending
                    (progn
                      (should-not (string-search "task-done" wire))
                      (should-not (string-search "modules" wire))
                      (when (display-graphic-p)
                        (should (string-search "Waiting for scheme process" wire))))
                  (should (string-search "task-done" wire))
                  (should (string-search "modules" wire))
                  (should (string-search "fruit" wire)))))))))))

(ert-deftest emacsvox-geiser-return-follows-actual-input ()
  "Check both names for Return with complete, recalled and incomplete input."
  (dolist (command '(geiser-repl-maybe-send geiser-repl--maybe-send))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((process (emacsvox-test--geiser-repl)) (emacsvox-speak-messages nil)
              (inhibit-message nil) sent)
          (should (eq (key-binding (kbd "RET")) 'geiser-repl-maybe-send))
          (setq-local comint-input-sender (lambda (_process text) (push text sent)))
          (insert "(list Pears " (propertize "Mute" 'personality 'inaudible) ")")
          (setq-local voice-lock-mode t)
          (save-excursion
            (search-backward "Pears")
            (overlay-put (make-overlay (point) (+ 5 (point))) 'secret t))
          (let* ((out (emacsvox-test--command-output command)) (wire (car out)))
            (should (equal sent '("(list Pears Mute)")))
            (should (string-search "close-object" wire))
            (should-not (string-search "Pears" wire))
            (should (= 1 (length (nth 1 out)))))
          (comint-output-filter process "Result\nfruit> ")
          (goto-char (point-max))
          (search-backward "Pears")
          (let ((out (emacsvox-test--command-output command)))
            (should (equal (buffer-substring-no-properties (process-mark process) (point-max))
                           "(list Pears Mute)"))
            (should-not (string-search "close-object" (car out)))
            (should-not (string-search "Mute" (car out)))
            (emacsvox-test--check-live-only out "Pears")
            (emacsvox-test--check-live-only
             (emacsvox-test--command-output #'emacsvox-speak-line) "Pears"))
          (delete-region (process-mark process) (point-max))
          (insert "(+ 12")
          (let ((wire (car (emacsvox-test--command-output command))))
            (should-not (string-search "close-object" wire))
            (should (= 1 (length sent)))
            (should (string-search "\n" (buffer-substring-no-properties
                                          (process-mark process) (point-max))))))))))

(ert-deftest emacsvox-geiser-exit-requires-an-exit-request ()
  "A declined or busy exit leaves the interpreter open."
  (with-temp-buffer
    (let ((proc (emacsvox-test--geiser-repl))
          (geiser-repl-query-on-exit-p t) (emacsvox-speak-messages nil) sent)
      (setq-local comint-input-sender (lambda (_process text) (push text sent)))
      (dolist (kind '(cancel busy send force))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (not (eq kind 'cancel))))
                  ((symbol-function 'geiser-eval--pending-requests-p) (lambda () (eq kind 'busy)))
                  ((symbol-function 'geiser-repl--exit-cmd) (lambda (&rest _) "(quit)"))
                  ((symbol-function 'comint-kill-subjob) (lambda () proc)))
          (let ((wire (car (emacsvox-test--command-output
                            #'geiser-repl-exit (and (eq kind 'force) '(4))))))
            (if (memq kind '(cancel busy))
                (progn
                  (should-not sent)
                  (should-not (string-search "close-object" wire)))
              (should (equal sent '("(quit)")))
              (should (string-search "close-object" wire)))))))))

(ert-deftest emacsvox-geiser-prompt-and-error-movement-follows-point ()
  "Read real prompt and error destinations with one movement cue."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((proc (emacsvox-test--geiser-repl)) (emacsvox-speak-messages nil))
        (setq-local comint-input-sender #'ignore)
        (insert "(list " (propertize "Pears" 'secret t) ")")
        (comint-send-input)
        (comint-output-filter proc "file.scm:1:2: error: Plum\nfile.scm:2:2: error: Apple\nfruit> ")
        (goto-char (point-max))
        (should-not (nth 1 (emacsvox-test--command-output #'geiser-repl-next-prompt)))
        (let ((out (emacsvox-test--command-output #'geiser-repl-previous-prompt)))
          (should (= 1 (length (nth 1 out))))
          (emacsvox-test--check-live-only out "Pears"))
        (should-not (nth 1 (emacsvox-test--command-output #'geiser-repl-previous-prompt 0)))
        (goto-char (point-min))
        (dolist (pair '((geiser-repl-tab-dwim . "Plum") (geiser-repl-tab-dwim . "Apple")
                        (geiser-repl--previous-error . "Plum")))
          (let ((out (emacsvox-test--command-output (car pair))))
            (should (string-search (cdr pair) (car out)))
            (should (string-search "large-movement" (car out)))
            (should (= 1 (length (nth 1 out))))))))))

(ert-deftest emacsvox-geiser-tab-uses-completion-and-indentation-feedback ()
  "In editable input, report the inserted symbol or a change in indentation."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--geiser-repl)
      (let ((emacsvox-speak-messages nil) (calls 0))
        (insert "App")
        (let* ((completion-at-point-functions
                (list (lambda () (cl-incf calls)
                        (list (- (point) 3) (point) '("Apple")))))
               (out (emacsvox-test--command-output #'geiser-repl-tab-dwim)))
          (should (= calls 1))
          (should (looking-back "Apple" (point-min)))
          (should (string-search "Apple" (car out)))
          (should-not (string-search "large-movement" (car out))))
        (insert "\n   (list\n              Orange)")
        (let* ((completion-at-point-functions '(ignore))
               (old (current-indentation))
               (out (emacsvox-test--command-output #'geiser-repl-tab-dwim)))
          (should (/= old (current-indentation)))
          (should (string-search (format "Column %d" (current-column)) (car out)))
          (should-not (string-search "large-movement" (car out)))
          (should-not (nth 1 (emacsvox-test--command-output #'geiser-repl-tab-dwim))))))))

(provide 'emacsvox-geiser-tests)
;;; emacsvox-geiser-tests.el ends here
