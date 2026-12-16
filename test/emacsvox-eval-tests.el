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
     emacsvox--advice-eval-expression-filter-return))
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
  "Evaluate the actual object once and keep private fields out of speech."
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
                         (push (list (substring-no-properties text)
                                     emacsvox-aural-submission-module
                                     emacsvox-aural-submission-occasion)
                               events))))
              (should
               (eq (if (eq command 'eval-last-sexp)
                       (call-interactively command)
                     (funcall-interactively command 'emacsvox-test--eval-value))
                   emacsvox-test--eval-value)))
            (should
             (equal events
                    (list (list (pcase kind
                                  ('public "(a b)")
                                  ('secret "Open hidden password")
                                  ('inactive "(draft)")
                                  ('metadata "link")
                                  (_ "hidden text"))
                                'core 'inspection))))))))))

(provide 'emacsvox-eval-tests)
;;; emacsvox-eval-tests.el ends here
