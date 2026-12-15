;;; emacsvox-formatting-tests.el --- Formatting advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated formatting advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defconst emacsvox-test--formatting-direct-advice
  '((center-line :after emacsvox--advice-center-line-after)
    (center-region :around emacsvox--advice-center-region-around)
    (center-paragraph :after
     emacsvox--advice-center-paragraph-after)
    (fill-paragraph :after emacsvox--advice-fill-paragraph-after)
    (lisp-fill-paragraph :after
     emacsvox--advice-lisp-fill-paragraph-after)
    (fill-region :around emacsvox--advice-fill-region-around)
    (cycle-spacing :after emacsvox--advice-cycle-spacing-after)
    (just-one-space :after emacsvox--advice-just-one-space-after))
  "Formatting commands using individually named native advice.")

(ert-deftest emacsvox-formatting-advice-is-directly-registered ()
  "Migrated formatting advice uses native advice directly."
  (dolist (entry emacsvox-test--formatting-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-center-line-feedback-is-target-aware ()
  "Only an interactive `center-line' invocation announces completion."
  (let ((ems--interactive-fn-name 'center-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events))))
      (emacsvox--advice-center-paragraph-after)
      (emacsvox--advice-center-line-after))
    (should
     (equal
      (nreverse events)
      '((icon center) (message "Centered current line"))))))

(ert-deftest emacsvox-fill-paragraph-feedback-is-target-aware ()
  "Paragraph filling announces only the matching interactive command."
  (let ((ems--interactive-fn-name 'lisp-fill-paragraph)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events))))
      (emacsvox--advice-fill-paragraph-after)
      (emacsvox--advice-lisp-fill-paragraph-after))
    (should
     (equal
      (nreverse events)
      '((icon fill-object)
        (message "Filled current paragraph"))))))

(ert-deftest emacsvox-spacing-feedback-is-target-aware ()
  "Only the matching spacing command speaks the line and then whitespace."
  (let ((ems--interactive-fn-name 'just-one-space)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events)))
              ((symbol-function 'emacsvox-speak-spaces)
               (lambda () (push 'speak-spaces events))))
      (emacsvox--advice-cycle-spacing-after)
      (emacsvox--advice-just-one-space-after))
    (should
     (equal
      (nreverse events)
      '(speak-line speak-spaces)))))

(ert-deftest emacsvox-format-region-counts-lines-before-reformatting ()
  "Shortening the selection must not leave speech counting past its end."
  (dolist (test '((fill-region ";; abc\n;; de\n;; f\n" "Filled 3 selected lines")
                  (center-region "                     a\n                     b\n"
                                 "Centered 2 selected lines")
                  (center-region "a\nb\nc\nd\n" "Centered 4 selected lines")
                  (center-region "a\n" "Centered 1 selected line")))
    (pcase-let ((`(,command ,input ,result) test))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert input)
        (set-marker (mark-marker) nil)
        (let ((fill-column 20) (emacsvox-use-icons nil) spoken)
          (cl-letf (((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'tts--speak)
                     (lambda (text) (push text spoken))))
            (funcall-interactively command (point-min) (point-max))
            (should-not (equal (buffer-string) input))
            (should (equal spoken (list result)))
            (funcall command (point-min) (point-max))
            (should (equal spoken (list result)))))))))

(ert-deftest emacsvox-format-region-does-not-confirm-empty-or-failed-edits ()
  "Empty regions and failed changes do not get the formatting cue."
  (dolist (command '(center-region fill-region))
    (with-temp-buffer
      (let ((fill-column 20) (emacsvox-use-icons nil) spoken icons)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'tts--speak)
                   (lambda (text) (push text spoken)))
                  ((symbol-function 'emacsvox-aural-compatibility-icon)
                   (lambda (icon) (push icon icons))))
          (funcall-interactively command 1 1)
          (should (equal spoken '("No change")))
          (insert "   one\ntwo\n")
          (let ((buffer-read-only t))
            (should-error (funcall-interactively command 1 (point-max))
                          :type 'buffer-read-only))
          (should (equal spoken '("No change")))
          (should-not icons))))))

(provide 'emacsvox-formatting-tests)
;;; emacsvox-formatting-tests.el ends here
