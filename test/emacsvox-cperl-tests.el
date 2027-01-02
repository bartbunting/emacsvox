;;; emacsvox-cperl-tests.el --- CPerl advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated CPerl advice.

;;; Code:

(require 'ert)
(require 'cperl-mode)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-cperl.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--cperl-after-targets
  '(cperl-indent-exp
    cperl-info-on-current-command
    cperl-info-on-command
    cperl-invert-if-unless
    cperl-indent-command
    cperl-fill-paragraph
    cperl-switch-to-doc-buffer
    cperl-find-bad-style)
  "Current Emacs 31 CPerl targets using direct after advice.")

(ert-deftest emacsvox-cperl-advice-is-directly-registered ()
  "CPerl advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--cperl-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist
      (target '(cperl-electric-backspace cperl-linefeed cperl-comment-region
                cperl-uncomment-region cperl-indent-region))
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-cperl-backspace-reports-one-removal ()
  "Check DEL with untabifying and with delegated interactive deletion."
  (dolist (untabify '(t nil))
    (ert-info ((format "Untabify %s" untabify))
      (let ((cperl-electric-backspace-untabify untabify))
        (emacsvox-test--backspace-cases #'cperl-mode 'cperl)))))

(ert-deftest emacsvox-cperl-backspace-electric-whitespace ()
  "Use the whole electric range, including text after point."
  (with-temp-buffer
    (cperl-mode)
    (insert "a  b")
    (goto-char 3)
    (overlay-put (make-overlay 3 4) 'secret ?*)
    (let ((last-command 'cperl-electric-lbrace) (cperl-auto-newline t))
      (emacsvox-test--check-deletion 'cperl (key-binding (kbd "DEL")) nil "ab" "Column 1"))))

(ert-deftest emacsvox-cperl-backspace-failure-and-programmatic ()
  "Keep errors, return values and arguments without an extra edit cue."
  (with-temp-buffer
    (cperl-mode)
    (let ((cperl-electric-backspace-untabify nil) calls feedback)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (push 'speech feedback)))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest _) (push 'cue feedback)))
                ((symbol-function 'emacsvox-speak-edit-operation)
                 (lambda (&rest _) (push 'edit feedback)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (&rest _) (push 'letter feedback))))
        (should-error (call-interactively #'cperl-electric-backspace)
                      :type 'beginning-of-buffer)
        (insert "ab")
        (cperl-electric-backspace 1)
        (should (equal "a" (buffer-string)))
        (should (eq 'result
                    (emacsvox--advice-cperl-electric-backspace-around
                     (lambda (count) (push count calls) 'result) 2)))
        (should (equal calls '(2)))
        (should-not feedback)))))

(ert-deftest emacsvox-cperl-linefeed-calls-original-once ()
  "CPerl linefeed cues indentation before one original call."
  (with-temp-buffer
    (insert "  code")
    (let ((ems--interactive-fn-name 'cperl-linefeed)
          (emacsvox-line-echo nil)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text)
                   (push (list 'speech (get-text-property 0 'personality text)
                               (substring-no-properties text)) events)))
                ((symbol-function 'tts--protocol-dispatch)
                 (lambda () (push 'speak events))))
        (should
         (eq
          'result
          (emacsvox--advice-cperl-linefeed-around
           (lambda ()
             (setq calls (1+ calls))
             (push 'original events)
             (insert "\n")
             'result)))))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((speech voice-annotate "indent 6") original))))))

(ert-deftest emacsvox-cperl-comment-feedback-uses-native-region ()
  "Count the selected lines before changing their length in either direction."
  (with-temp-buffer
    (cperl-mode)
    (insert "a;\nb;\nc;\nd;\n")
    (let ((plain (buffer-string)))
      (dolist (item '((cperl-comment-region nil "Commented")
                      (cperl-uncomment-region nil "Uncommented")
                      (cperl-uncomment-region nil "No change")
                      (cperl-uncomment-region -1 "Commented")
                      (cperl-comment-region -1 "Uncommented")))
        (goto-char (point-min))
        (push-mark (point-max) t t)
        (let* ((action (nth 2 item))
               (out (emacsvox-test--command-output (car item) (nth 1 item))))
          (should (= 1 (length (nth 1 out))))
          (should (string-search action (car out)))
          (unless (equal action "No change")
            (should (string-search "4 selected lines" (car out))))
          (if (equal action "Commented")
              (should (looking-at "#"))
            (should (equal (buffer-string) plain))))))))

(ert-deftest emacsvox-cperl-indentation-can-shorten-the-region ()
  "Report the indentation of the original selection once."
  (with-temp-buffer
    (cperl-mode)
    (insert "sub apple {\n                 print 1;\n}\n")
    (let ((end (point-max)))
      (goto-char 1)
      (push-mark end t t)
      (let ((out (emacsvox-test--command-output #'cperl-indent-region)))
        (should (< (point-max) end))
        (should (string-search "Indented 3 selected lines" (car out)))
        (should (= 1 (length (nth 1 out))))))
    (goto-char 1)
    (push-mark (point-max) t t)
    (let ((wire (car (emacsvox-test--command-output #'cperl-indent-region))))
      (should (string-search "No change" wire))
      (should-not (string-search "/fill-object." wire)))))

(ert-deftest emacsvox-cperl-feedback-is-target-aware ()
  "Only the matching CPerl command produces feedback."
  (let ((ems--interactive-fn-name 'cperl-find-bad-style)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-cperl-switch-to-doc-buffer-after)
      (emacsvox--advice-cperl-find-bad-style-after))
    (should
     (equal
      (nreverse events)
      '(mode-line (icon task-done))))))

(provide 'emacsvox-cperl-tests)
;;; emacsvox-cperl-tests.el ends here
