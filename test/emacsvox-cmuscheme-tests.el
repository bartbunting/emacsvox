;;; emacsvox-cmuscheme-tests.el --- CMU Scheme advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated CMU Scheme advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'cmuscheme)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-cmuscheme.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--cmuscheme-after-targets
  '(inferior-scheme-mode
    scheme-send-region
    scheme-send-definition
    scheme-send-last-sexp
    scheme-compile-region
    scheme-compile-definition
    switch-to-scheme
    scheme-send-region-and-go
    scheme-send-definition-and-go
    scheme-compile-region-and-go
    scheme-compile-definition-and-go
    scheme-load-file
    scheme-compile-file)
  "Current Emacs 31 CMU Scheme targets using direct after advice.")

(ert-deftest emacsvox-cmuscheme-advice-is-directly-registered ()
  "CMU Scheme advice is attached directly to current Emacs 31 targets."
  (should (advice-member-p 'emacsvox--advice-run-scheme-around 'run-scheme))
  (dolist (target emacsvox-test--cmuscheme-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-cmuscheme-launch-distinguishes-existing-process ()
  "Confirm a new Scheme process, then read its status when returning to it."
  (skip-when (get-buffer "*scheme*"))
  (let ((scheme-program-name "guile --no-auto-compile")
        (scheme-buffer nil) (emacsvox-speak-messages t)
        (inhibit-message nil) (emacsvox-last-message nil) process)
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (let ((source (current-buffer)))
              (cl-letf (((symbol-function 'make-comint)
                         (lambda (name &rest _)
                           (let ((buffer (get-buffer-create (format "*%s*" name))))
                             (setq process (make-pipe-process
                                            :name "scheme-test" :buffer buffer :noquery t))
                             buffer))))
                (let ((wire (car (emacsvox-test--command-output #'run-scheme))))
                  (should (string-search "task-done" wire))
                  (when (display-graphic-p)
                    (should (string-search "Launched scheme guile" wire))))
                (switch-to-buffer source)
                (let ((wire (car (emacsvox-test--command-output #'run-scheme))))
                  (should (eq process (get-buffer-process (current-buffer))))
                  (should (string-search "select-object" wire))
                  (should (string-search "scheme" wire))
                  (should-not (string-search "task-done" wire))
                  (should-not (string-search "Launched" wire)))))))
      (when (and process (process-live-p process)) (delete-process process))
      (when-let* ((buffer (get-buffer "*scheme*"))) (kill-buffer buffer)))))

(ert-deftest emacsvox-cmuscheme-region-feedback-uses-native-bounds ()
  "Scheme region feedback uses explicit start and end positions."
  (with-temp-buffer
    (insert "(one)\n(two)\n(three)\n")
    (let ((ems--interactive-fn-name 'scheme-compile-region)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push (apply #'format format-string arguments) events))))
        (emacsvox--advice-scheme-send-region-after
         (point-min) (point-max))
        (emacsvox--advice-scheme-compile-region-after
         (point-min) (point-max)))
      (should
       (equal
        (nreverse events)
        '((icon select-object)
          "Compiling  3 lines to scheme. "))))))

(ert-deftest emacsvox-cmuscheme-file-feedback-uses-native-name ()
  "Scheme file feedback reports the file-name argument."
  (let ((ems--interactive-fn-name 'scheme-load-file)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push (apply #'format format-string arguments) events))))
      (emacsvox--advice-scheme-compile-file-after "wrong.scm")
      (emacsvox--advice-scheme-load-file-after "right.scm"))
    (should
     (equal
      (nreverse events)
      '((icon select-object) "loaded scheme file right.scm")))))

(ert-deftest emacsvox-cmuscheme-switch-feedback-follows-the-interpreter ()
  "Announce each Scheme send or compile that selects the interpreter once."
  (save-window-excursion
    (with-temp-buffer
      (let ((scheme-buffer (current-buffer))
            (emacsvox-speak-messages nil))
        (rename-buffer "SchemeOutput" t)
        (insert "Ready\n")
        (with-temp-buffer
          (let ((source (current-buffer)) (scheme-mode-hook nil))
            (scheme-mode)
            (insert "(define (orange n)\n  (+ n 1))\n")
            (cl-letf (((symbol-function 'scheme-proc) #'ignore)
                      ((symbol-function 'comint-send-string) #'ignore)
                      ((symbol-function 'comint-send-region) #'ignore))
              (dolist (command '(switch-to-scheme scheme-send-region-and-go
                                 scheme-send-definition-and-go scheme-compile-region-and-go
                                 scheme-compile-definition-and-go))
                (switch-to-buffer source)
                (goto-char (point-min))
                (set-mark (point-max))
                (let* ((out (emacsvox-test--command-output command)) (wire (car out)))
                  (should (eq (current-buffer) scheme-buffer))
                  (should (string-search "SchemeOutput" wire))
                  (should-not (string-search "orange" wire))
                  (should (= 1 (1- (length (split-string wire "select-object")))))
                  (should (< (string-search "select-object" wire)
                             (string-search "SchemeOutput" wire))))))))))))

(provide 'emacsvox-cmuscheme-tests)
;;; emacsvox-cmuscheme-tests.el ends here
