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
  '(reb-quit
    reb-toggle-case
    reb-enter-subexp-mode
    reb-quit-subexp-mode)
  "Current Emacs 31 Re Builder targets using direct after advice.")

(ert-deftest emacsvox-re-builder-advice-is-directly-registered ()
  "Re Builder advice is attached directly to current Emacs 31 targets."
  (should (advice-member-p #'emacsvox-re-builder--show-around 'reb-show-subexp))
  (should (advice-member-p #'emacsvox-re-builder--copy-around 'reb-copy))
  (dolist (step '(reb-next-match reb-prev-match))
    (should (advice-member-p #'emacsvox-re-builder--step step)))
  (should (advice-member-p #'emacsvox--advice-re-builder-around 're-builder))
  (should (advice-member-p #'emacsvox--advice-reb-auto-update-around 'reb-auto-update))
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
  "Report only actual matches, with the pattern editor still selected."
  (skip-unless (display-graphic-p))
  (dolist (kind '(public protected))
    (emacsvox-test--with-re-builder
     'read
     (lambda ()
       (let ((builder (current-buffer)))
         (emacsvox-test--command-output (lambda () (interactive) (insert "Pears")))
         (when (eq kind 'protected)
           (overlay-put (make-overlay (- (point) 5) (point)) 'secret t))
         (dolist (step '(("C-c C-s" 3 "Gold") ("C-c C-s" 3 nil)
                         ("C-c C-s" 3 nil)
                         ("C-c C-r" 1 "Red") ("C-c C-r" 1 nil) ("C-c C-r" 1 nil)))
           (pcase-let* ((`(,keys ,line ,word) step)
                        (out (emacsvox-test--command-output
                              (lambda () (interactive) (execute-kbd-macro (kbd keys)))))
                        (wire (car out)))
             (should (eq builder (current-buffer)))
             (with-selected-window reb-target-window
               (should (= (line-number-at-pos) line)))
             (when (eq kind 'protected)
               (should-not (string-search "Pears" (prin1-to-string out))))
             (if (not word)
                 (progn
                   (should-not (string-search "/large-movement." wire))
                   (should-not (string-search "Pears" wire))
                   (should-not (string-search "Hidden match" wire))
                   (should (= 2 (length (split-string wire "No more matches")))))
               (let* ((plan (car (nth 1 out)))
                      (context (emacsvox-aural-concrete-plan-context plan)))
                 (should (eq 're-builder (plist-get context :module)))
                 (should (eq 'navigation (plist-get context :occasion)))
                 (should (memq 'focus-entered (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                         :events)))
                 (should (equal (list 're-builder 'match (- (window-point reb-target-window) 5))
                                (emacsvox-aural-concrete-plan-object-id plan)))
                 (should (string-search "/large-movement." wire))
                 (if (eq kind 'protected)
                     (should (string-search (format "line %d" line) wire))
                   (should (string-search word wire))
                   (should (string-search "Pears" wire))))))))))))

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

(ert-deftest emacsvox-re-builder-reports-only-the-current-update ()
  "Read the fresh count once even if Messages logs a repetition count."
  (skip-unless (display-graphic-p))
  (dolist (speak '(nil t))
    (emacsvox-test--with-re-builder
     'read
     (lambda ()
       (setq-local emacsvox-speak-messages speak)
       (let ((out (emacsvox-test--command-output
                   (lambda () (interactive) (execute-kbd-macro (kbd "P e a r s"))))))
         (should (string-search "2 matches" (car out)))
         (should-not (string-search "times" (car out)))
         (should (= 1 (length (nth 1 out))))
         (should (eq 're-builder (plist-get (emacsvox-aural-concrete-plan-context
                                             (car (nth 1 out))) :module)))
         (with-current-buffer reb-target-buffer
           (should (= 2 (length reb-overlays)))
           (dolist (overlay reb-overlays)
             (should (eq (overlay-get overlay 'auditory-icon) 'item)))))
       (let ((emacsvox-speak-messages nil)) (message "Unrelated old note"))
       (let ((out (emacsvox-test--command-output
                   (lambda () (interactive) (execute-kbd-macro (kbd "["))))))
         (should-not (string-empty-p reb-valid-string))
         (should-not (string-search "Unrelated" (prin1-to-string out)))
         (should-not (string-search "2 matches" (car out)))
         (should (= 2 (length (split-string (car out) "Invalid regexp")))))
       (let ((again (emacsvox-test--command-output
                     (lambda () (interactive) (insert "z")))))
         (should-not (string-empty-p reb-valid-string))
         (should-not (string-search "Invalid regexp" (car again))))
       (let ((valid (emacsvox-test--command-output
                     (lambda () (interactive) (insert "]")))))
         (should (string-empty-p reb-valid-string))
         (should (string-search "No matches" (car valid))))
       (should (string-search "Invalid regexp"
                              (car (emacsvox-test--command-output
                                    (lambda () (interactive) (insert "["))))))))))

(ert-deftest emacsvox-re-builder-match-sounds-survive-refresh-and-group-selection ()
  "Check the new overlays on both the whole match and its capture."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-re-builder
   'string
   (lambda ()
     (insert "P\\(ear\\)s")
     (dolist (group '(nil 1))
       (if group (reb-display-subexp group) (reb-force-update))
       (with-current-buffer reb-target-buffer
         (should (= (length reb-overlays) (if group 2 4)))
         (dolist (overlay reb-overlays)
           (should (eq (overlay-get overlay 'auditory-icon) 'item))
           (when group
             (should (equal "ear" (buffer-substring-no-properties
                                   (overlay-start overlay) (overlay-end overlay)))))))))))

(ert-deftest emacsvox-re-builder-open-reflects-the-window ()
  "Play Open once for a new editor and keep the pattern after its cue."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-re-builder
   'read
   (lambda ()
     (emacsvox-test--command-output (lambda () (interactive) (insert "Green")))
     (emacsvox-test--command-output #'reb-quit)
     (let* ((out (emacsvox-test--command-output #'re-builder))
            (wire (car out))
            (cue (string-search "/open-object." wire)))
       (should cue)
       (should (string-search "Green" wire))
       (should-not (string-match-p "^s$" (substring wire cue)))
       (should-not (string-search "matches" wire)))
     (let ((out (emacsvox-test--command-output #'re-builder)))
       (should-not (string-search "/open-object." (car out)))))))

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
             (should (string-search "/mark-object." (car copy)))
             (should (string-search "Red" (car copy)))
             (should-not (string-search "/yank-object." (car copy)))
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

(ert-deftest emacsvox-re-builder-copy-reports-the-accepted-value ()
  "Speech and the log must agree with the copy filter."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-re-builder
   'read
   (lambda ()
     (insert "Pears")
     (dolist (speak '(t nil))
       (let ((emacsvox-speak-messages speak)
             (kill-ring (list "Unrelated"))
             (interprogram-paste-function (lambda () (ert-fail "Read the clipboard"))))
         (dolist (accepted '(nil "Apples"))
           (let* ((kill-transform-function (lambda (_) accepted))
                  (out (emacsvox-test--command-output 'reb-copy))
                  (wire (car out))
                  (result (or accepted "Nothing copied")))
             (should (equal (car kill-ring) (or accepted "Unrelated")))
             (should (= 2 (length (split-string wire result))))
             (should (eq (and accepted t) (and (string-search "/mark-object." wire) t)))
             (should-not (string-match-p "Unrelated\\|Pears\\|/yank-object" wire))
             (with-current-buffer (messages-buffer)
               (save-excursion
                 (goto-char (point-max))
                 (forward-line -1)
                 (should (search-forward result (pos-eol) t)))))))))))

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
