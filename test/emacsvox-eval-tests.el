;;; emacsvox-eval-tests.el --- Evaluation advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated evaluation advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defconst emacsvox-test--eval-direct-advice
  '((eval-last-sexp :filter-return
     emacsvox--advice-eval-last-sexp-filter-return)
    (eval-expression :filter-return
     emacsvox--advice-eval-expression-filter-return)
    (eval-expression :around emacsvox--protect-eval-expression)
    (elisp--eval-last-sexp-print-value :after emacsvox--protect-eval-output)
    (last-sexp-setup-props :after emacsvox--protect-last-sexp-display))
  "Evaluation commands using individually named native advice.")

(ert-deftest emacsvox-eval-advice-is-directly-registered ()
  "Migrated evaluation advice uses native advice directly."
  (dolist (entry emacsvox-test--eval-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-eval-result-feedback-is-target-aware ()
  "Only the matching evaluation command speaks and returns its result."
  (let ((ems--interactive-fn-name 'eval-last-sexp)
        (tts-punctuation-mode 'all)
        events)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text)
                 (push
                  (list 'speak text
                        tts-punctuation-mode
                        tts-chunk-separator-syntax)
                  events))))
      (should
       (eq
        (emacsvox--advice-eval-expression-filter-return
         'wrong-result)
        'wrong-result))
      (should
       (equal
        (emacsvox--advice-eval-last-sexp-filter-return '(a b))
        '(a b))))
    (should
     (equal
      events
      '((speak "(a b)" all " .<>()$\"'"))))))

(ert-deftest emacsvox-eval-result-is-quiet-programmatically ()
  "A programmatic evaluation result is returned without speech."
  (let ((ems--interactive-fn-name nil)
        feedback)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (&rest _) (setq feedback t))))
      (should
       (eq
        (emacsvox--advice-eval-expression-filter-return
         'evaluation-result)
        'evaluation-result)))
    (should-not feedback)))

(defvar emacsvox-test--eval-value)

(ert-deftest emacsvox-eval-protects-the-returned-value-before-formatting ()
  "Read the returned value once and keep private fields out of saved feedback."
  (dolist (command '(eval-last-sexp eval-expression))
    (dolist (kind '(nested secret hidden inactive metadata public))
      (ert-info ((format "%s %s" command kind))
        (with-temp-buffer
          (emacs-lisp-mode)
          (insert "emacsvox-test--eval-value")
          (setq-local buffer-invisibility-spec '(fold))
          (let* ((private (propertize "draft" 'secret ?*))
                 (emacsvox-test--eval-value
                  (pcase kind
                    ('public '(a b))
                    ('secret (concat "Open " private))
                    ('nested (list 'first (vector (list private))))
                    ('hidden (list (propertize "draft" 'invisible 'fold)))
                    ('inactive (list (propertize "draft" 'invisible 'other)))
                    ('metadata (propertize "link" 'help-echo private))))
                 (this-command command)
                 (current-prefix-arg nil)
                 (tts-punctuation-mode 'all)
                 (message-log-max nil)
                 (values nil)
                 events)
            (cl-letf (((symbol-function 'tts-speak)
                       (lambda (text)
                         (push (list text
                                     emacsvox-aural-submission-module
                                     emacsvox-aural-submission-occasion)
                               events))))
              (should
               (eq (if (eq command 'eval-last-sexp)
                       (call-interactively command)
                     (funcall-interactively command 'emacsvox-test--eval-value))
                   emacsvox-test--eval-value)))
            (should (equal events
                           (list (list (pcase kind
                                         ('public "(a b)")
                                         ('secret "Open draft")
                                         ('nested "(first [(draft)])")
                                         ('metadata "link")
                                         (_ "(draft)"))
                                       'core 'inspection))))
            (when (memq kind '(secret nested hidden metadata))
              (should-not (string-search
                           "draft" (prin1-to-string
                                    (emacsvox-aural--replay-copy (caar events))))))))))))

(ert-deftest emacsvox-eval-graphical-reading-follows-the-print-prefix ()
  "Use the actual prefix from each evaluation command, including a bare minus."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (keys '("C-x C-e" "M-:"))
      (pcase-dolist (`(,prefix ,value ,expected)
                     '((nil (one two three four) "(one two three ...)")
                       ("C-u" (one (two (three))) "(one (two ...))")
                       ("C-0" (one two three four) "(one two three four)")
                       (nil "" "Empty string")
                       (nil " " "Whitespace, 1 character")
                       (nil " \t\n  " "Whitespace, 5 characters")
                       (nil #("   " 0 3 (secret 42)) "Whitespace, 3 characters")
                       (nil 65 "65")
                       ("C-u" 65 "65")
                       ("C-0" 65 "65 (#o101, #x41, ?A)")
                       ("M--" 65 "65 (#o101, #x41, ?A)")
                       ("C-- 1" 65 "65 (#o101, #x41, ?A)")))
        (ert-info ((format "%s %s for %S" prefix keys value))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacs-lisp-mode)
            (let* ((emacsvox-test--eval-value value)
                   (eval-expression-print-length 3) (eval-expression-print-level 2)
                   (eval-expression-print-maximum-character 127)
                   (current-prefix-arg nil) (prefix-arg nil) (last-prefix-arg nil)
                   (values nil) (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
                   (expression "emacsvox-test--eval-value")
                   (submit (symbol-function 'emacsvox-aural-submit))
                   results)
              (insert expression)
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest options)
                           (if (and (eq (plist-get options :module) 'core)
                                    (eq (plist-get options :occasion) 'inspection))
                               (push text results)
                             (apply submit text options)))))
                (execute-kbd-macro
                 (vconcat (and prefix (kbd prefix)) (kbd keys)
                          (when (equal keys "M-:") (vconcat expression (kbd "RET"))))))
              (should (equal results (list expected)))
              (when (and (stringp value) (get-text-property 0 'secret value))
                (should (equal "hidden text" (emacsvox-aural--feedback-copy (car results)))))
              (when (and prefix (not (equal prefix "M--")))
                (should (equal (buffer-string) (concat expression expected)))))))))))

(ert-deftest emacsvox-eval-printed-result-stays-private-in-messages ()
  "Keep the original mark in Messages and redact the copy made for replay."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-speak-messages)
  (dolist (command '(eval-last-sexp eval-expression))
    (ert-info ((symbol-name command))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "emacsvox-test--eval-value")
        (let* ((emacsvox-test--eval-value
                (list (propertize "draft" 'secret ?*)))
               (values nil) (message-log-max t)
               (emacsvox-speak-messages nil)
               (kill-ring nil) (kill-ring-yank-pointer nil)
               (interprogram-cut-function nil)
               (tts-quiet t) (emacsvox-use-icons nil)
               (current-prefix-arg nil) (this-command command))
          (message "Checking %s" command)
          (message nil)
          (let ((start (with-current-buffer (messages-buffer) (point-max))))
            (dotimes (_ 2)
              (if (eq command 'eval-last-sexp)
                  (call-interactively command)
                (funcall-interactively command 'emacsvox-test--eval-value)))
            (with-current-buffer (messages-buffer)
              (should (string-search "draft" (buffer-substring-no-properties start (point-max))))
              (should-not
               (string-search "draft" (emacsvox-aural--feedback-copy
                                       (emacsvox-aural-source-substring start (point-max)))))))
          (let ((this-command 'emacsvox-speak-message-again))
            (call-interactively this-command))
          (should (stringp (car kill-ring)))
          (should (string-search "draft" (car kill-ring)))
          (should-not (string-search "draft" (emacsvox-aural--replay-copy (car kill-ring)))))))))

(ert-deftest emacsvox-eval-protects-only-the-inserted-result ()
  "An expression may edit the buffer before Emacs prints its value."
  (dolist (command '(eval-last-sexp eval-expression eval-print-last-sexp))
    (ert-info ((symbol-name command))
      (with-temp-buffer
        (emacs-lisp-mode)
        (let ((emacsvox-test--eval-value (propertize "draft" 'secret ?*))
              (values nil) (tts-quiet t) (emacsvox-use-icons nil)
              (current-prefix-arg '(4)) (this-command command)
              (expression '(progn (insert "before ") emacsvox-test--eval-value)))
          (insert (prin1-to-string expression))
          (let ((start (point)))
            (if (eq command 'eval-expression)
                (funcall-interactively command expression t)
              (call-interactively command))
            (insert " after")
            (should (string-search "draft" (buffer-substring-no-properties start (point))))
            (let ((spoken (emacsvox-aural--feedback-copy
                           (emacsvox-aural-source-substring start (point)))))
              (should (string-search "before " spoken))
              (should (string-search " after" spoken))
              (should-not (string-search "draft" spoken)))))))))

(ert-deftest emacsvox-eval-read-only-a-verified-public-abbreviation ()
  "Read the public part in speech and Messages, including nested lists."
  (skip-unless (display-graphic-p))
  (let ((private (propertize "draft" 'secret ?*)))
    (dolist (command '(eval-expression eval-last-sexp))
      (pcase-dolist
          (`(,value ,limit ,expected)
           (list (list (list 1 2 private) 2 "(1 2 ...)")
                 (list (vector 1 2 private) 2 "[1 2 ...]")
                 (list (cons 1 (cons 2 (cons 3 private))) 2 "(1 2 ...)")
                 (list (list 1 (list 2 3 private)) 2 "(1 (2 3 ...))")
                 (list (list 1 (list 2 (list private))) 2 "(1 (2 ...))")
                 (list (list 1 private 3) 2 "hidden text")
                 ;; Emacs can print the quoted argument even at length one.
                 (list (list 'quote private) 1 "hidden text")))
        (ert-info ((format "%s %S" command value))
          (with-temp-buffer
            (emacs-lisp-mode)
            (insert "emacsvox-test--eval-value")
            (let ((emacsvox-test--eval-value value)
                  (eval-expression-print-length limit) (eval-expression-print-level 2)
                  (print-quoted t) (message-log-max t) (values nil)
                  (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
                  (current-prefix-arg nil) (this-command command) spoken)
              (message "Check abbreviated %s" command)
              (message nil)
              (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text spoken))))
                (should
                 (eq value (if (eq command 'eval-last-sexp)
                               (call-interactively command)
                             (funcall-interactively command 'emacsvox-test--eval-value)))))
              (should (equal (mapcar #'emacsvox-aural--feedback-copy spoken) (list expected)))
              (when (equal expected "hidden text")
                (should (string-search "draft" (car spoken))))
              (with-current-buffer (messages-buffer)
                (save-excursion
                  (goto-char (point-max))
                  (let ((line (emacsvox-aural-source-substring
                               (line-beginning-position) (point))))
                    (should (equal expected (emacsvox-aural--replay-copy line)))))))))))))

(ert-deftest emacsvox-eval-expanding-an-abbreviation-keeps-the-mask ()
  "Return can expose a protected member beyond the initial print limit."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "emacsvox-test--eval-value")
    (let ((emacsvox-test--eval-value (list 1 2 (propertize "draft" 'secret ?*)))
          (values nil) (eval-expression-print-length 2)
          (tts-quiet t) (emacsvox-use-icons nil)
          (current-prefix-arg '(4)) (this-command 'eval-last-sexp)
          (start (point)))
      (call-interactively this-command)
      (insert " after")
      (goto-char start)
      (should (equal "(1 2 ...) after" (emacsvox-aural--replay-copy
                                       (emacsvox-aural-source-substring start (point-max)))))
      (let ((current-prefix-arg nil)
            (this-command (key-binding (kbd "RET"))))
        (should (eq this-command 'elisp-last-sexp-toggle-display))
        (dotimes (i 2)
          (call-interactively this-command)
          (let ((raw (buffer-substring-no-properties start (point-max)))
                (review (emacsvox-aural--feedback-copy
                         (emacsvox-aural-source-substring start (point-max)))))
            (if (zerop i) (should (string-search "draft" raw))
              (should (equal review "(1 2 ...) after")))
            (should (string-suffix-p " after" review))
            (should-not (string-search "draft" review))))))))

(provide 'emacsvox-eval-tests)
;;; emacsvox-eval-tests.el ends here
