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

(ert-deftest emacsvox-geiser-around-advice-calls-original-once ()
  "Geiser REPL advice preserves the result without duplicate sends."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'geiser-repl--maybe-send)
          (calls 0))
      (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'emacsvox-speak-region) #'ignore))
        (should
         (eq 'sent
             (emacsvox--advice-geiser-repl--maybe-send-around
              (lambda ()
                (cl-incf calls)
                'sent))))
        (should (= calls 1))))))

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

(provide 'emacsvox-geiser-tests)
;;; emacsvox-geiser-tests.el ends here
