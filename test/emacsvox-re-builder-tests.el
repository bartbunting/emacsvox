;;; emacsvox-re-builder-tests.el --- Re Builder advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Re Builder advice.

;;; Code:

(require 'ert)
(require 're-builder)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-re-builder.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--re-builder-after-targets
  '(re-builder
    reb-quit
    reb-next-match
    reb-prev-match
    reb-toggle-case
    reb-copy
    reb-enter-subexp-mode
    reb-quit-subexp-mode
    reb-auto-update)
  "Current Emacs 31 Re Builder targets using direct after advice.")

(ert-deftest emacsvox-re-builder-advice-is-directly-registered ()
  "Re Builder advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--re-builder-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-re-builder-lifecycle-feedback-is-target-aware ()
  "Only the matching Re Builder lifecycle command produces feedback."
  (let ((ems--interactive-fn-name 'reb-enter-subexp-mode)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-reb-quit-after)
      (emacsvox--advice-reb-enter-subexp-mode-after)
      (emacsvox--advice-reb-quit-subexp-mode-after))
    (should (equal events '((icon open-object))))))

(ert-deftest emacsvox-re-builder-match-feedback-uses-target-buffer ()
  "Match navigation speaks the target buffer with point highlighted."
  (let ((target (generate-new-buffer " *emacsvox-re-builder-target*"))
        (ems--interactive-fn-name 'reb-next-match)
        events)
    (unwind-protect
        (progn
          (with-current-buffer target
            (insert "matching line"))
          (let ((reb-target-buffer target))
            (cl-letf (((symbol-function 'emacsvox-speak-line)
                       (lambda ()
                         (push
                          (list 'line (current-buffer) emacsvox-show-point)
                          events)))
                      ((symbol-function 'emacsvox-icon)
                       (lambda (icon) (push (list 'icon icon) events))))
              (emacsvox--advice-reb-next-match-after)
              (emacsvox--advice-reb-prev-match-after)))
          (should
           (equal
            (nreverse events)
            `((line ,target t) (icon large-movement)))))
      (kill-buffer target))))

(ert-deftest emacsvox-re-builder-toggle-reports-target-case-state ()
  "Case toggling reports the target buffer's resulting state."
  (let ((target (generate-new-buffer " *emacsvox-re-builder-case*"))
        (ems--interactive-fn-name 'reb-toggle-case)
        events)
    (unwind-protect
        (progn
          (with-current-buffer target
            (setq-local case-fold-search nil))
          (let ((reb-target-buffer target))
            (cl-letf (((symbol-function 'emacsvox-icon)
                       (lambda (icon) (push icon events))))
              (emacsvox--advice-reb-toggle-case-after)))
          (should (equal events '(off))))
      (kill-buffer target))))

(ert-deftest emacsvox-re-builder-auto-update-remains-unconditional ()
  "Automatic updates mark overlays and repeat their status message."
  (let ((target (generate-new-buffer " *emacsvox-re-builder-update*"))
        events
        overlay)
    (unwind-protect
        (progn
          (with-current-buffer target
            (insert "match")
            (setq overlay (make-overlay (point-min) (point-max)))
            (setq-local reb-overlays (list overlay)))
          (let ((reb-target-buffer target))
            (cl-letf (((symbol-function 'emacsvox-speak-message-again)
                       (lambda () (push 'message events))))
              (emacsvox--advice-reb-auto-update-after)))
          (should (eq (overlay-get overlay 'auditory-icon) 'item))
          (should (equal events '(message))))
      (kill-buffer target))))

(defun emacsvox-test--with-re-builder (syntax run)
  "Open a disposable RE Builder in SYNTAX and call RUN inside it."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let ((reb-buffer (generate-new-buffer-name "*RE-Builder test*"))
          (reb-target-buffer nil) (reb-target-window nil)
          (reb-window-config nil) (reb-subexp-mode nil)
          (reb-subexp-displayed nil) (reb-re-syntax syntax)
          (reb-blink-delay 0) (emacsvox-speak-messages nil)
          (kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil)
          (save-interprogram-paste-before-kill nil))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (text-mode)
        (insert "Red Pears\nGreen Peaches\nGold Pears again\n")
        (goto-char 1)
        (unwind-protect
            (progn
              (emacsvox-test--command-output #'re-builder)
              (funcall run))
          (when (get-buffer reb-buffer) (kill-buffer reb-buffer)))))))

(ert-deftest emacsvox-re-builder-preserves-explicit-marks-on-copy-and-reopen ()
  "Emacs may print the pattern without the speech marks of its source."
  (skip-unless (display-graphic-p))
  (dolist (syntax '(read string))
    (dolist (kind '(secret overlay public))
      (ert-info ((format "%s %s" syntax kind))
        (emacsvox-test--with-re-builder
         syntax
         (lambda ()
           (emacsvox-test--command-output
            (lambda () (interactive) (insert "Red Pears")))
           (let ((start (- (point) 5)))
             (pcase kind
               ('secret (put-text-property start (point) 'secret t))
               ('overlay (overlay-put (make-overlay start (point)) 'secret t))
               ('public (overlay-put (make-overlay start (point)) 'invisible t))))
           (let* ((kill-transform-function #'substring-no-properties)
                  (copy (emacsvox-test--command-output #'reb-copy))
                  (message (emacsvox-test--command-output #'emacsvox-speak-message-again)))
             (should (equal (reb-target-value 'reb-regexp) "Red Pears"))
             (should (equal (cadr kill-ring) "\"Red Pears\""))
             (should (string-search "Red" (car message)))
             (if (eq kind 'public)
                 (should (string-search "Pears" (car message)))
               (should-not (string-search "Pears" (prin1-to-string copy)))
               (should-not (string-search "Pears" (prin1-to-string message)))
               (should (string-search "hidden password"
                                      (emacsvox-aural--describe-passwords (cadr kill-ring))))))
           (emacsvox-test--command-output #'reb-quit)
           (let ((out (emacsvox-test--command-output #'re-builder)))
             (should (string-search "Red" (car out)))
             (if (eq kind 'public)
                 (should (string-search "Pears" (car out)))
               (should-not (string-search "Pears" (prin1-to-string out)))
               (should (string-search "hidden password" (car out)))))))))))

(ert-deftest emacsvox-re-builder-rechecks-overlays-before-quitting ()
  "An overlay can appear after the last update without editing the query."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-re-builder
   'string
   (lambda ()
     (emacsvox-test--command-output (lambda () (interactive) (insert "Pears")))
     (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
     (emacsvox-test--command-output #'reb-quit)
     (let ((out (emacsvox-test--command-output #'re-builder)))
       (should-not (string-search "Pears" (prin1-to-string out)))
       (should (string-search "hidden password" (car out)))))))

(ert-deftest emacsvox-re-builder-protects-converted-patterns ()
  "Quoting or compiling a pattern can change the offsets in a copy."
  (skip-unless (display-graphic-p))
  (dolist (syntax '(string rx))
    (emacsvox-test--with-re-builder
     syntax
     (lambda ()
       (let ((term (propertize "Pears" 'secret t)))
         (emacsvox-test--command-output
          (lambda ()
            (interactive)
            (if (eq syntax 'rx)
                (progn (erase-buffer) (insert "'(seq \"Red \" \"" term "\")"))
              (insert "R\\(ed\\) " term)))))
       (emacsvox-test--command-output #'reb-copy)
       (should (string-search "Pears" (car kill-ring)))
       (should-not (string-search "Pears" (emacsvox-aural--describe-passwords (car kill-ring))))
       (let ((out (emacsvox-test--command-output #'emacsvox-speak-message-again)))
         (should-not (string-search "Pears" (prin1-to-string out))))
       (emacsvox-test--command-output #'reb-quit)
       (let ((out (emacsvox-test--command-output #'re-builder)))
         (should-not (string-search "Pears" (prin1-to-string out)))
         (should (string-search "hidden password" (car out))))))))

(provide 'emacsvox-re-builder-tests)
;;; emacsvox-re-builder-tests.el ends here
