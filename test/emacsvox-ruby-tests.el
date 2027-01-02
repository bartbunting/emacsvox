;;; emacsvox-ruby-tests.el --- Ruby advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Ruby advice.

;;; Code:

(require 'ert)
(require 'ruby-mode)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-ruby.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--ruby-movement-targets
  '(ruby-beginning-of-defun
    ruby-end-of-defun
    ruby-beginning-of-block
    ruby-end-of-block
    ruby-forward-sexp
    ruby-backward-sexp)
  "Ruby navigation commands with direct speech advice.")

(ert-deftest emacsvox-ruby-advice-is-directly-registered ()
  "Ruby advice is attached directly to callable Emacs 31 targets."
  (dolist (target emacsvox-test--ruby-movement-targets)
    (should (commandp target))
    (should (advice-member-p 'emacsvox target)))
  (dolist (target '(ruby-indent-line ruby-indent-exp))
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (commandp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ruby-does-not-recreate-removed-commands ()
  "Loading the integration does not create obsolete Ruby commands."
  (dolist
      (target
       '(ruby-mark-defun
         ruby-insert-end
         ruby-reindent-then-newline-and-indent
         ruby-electric-brace))
    (should-not (fboundp target))))

(ert-deftest emacsvox-ruby-defers-external-inferior-ruby-advice ()
  "Absent inf-ruby commands are not created as advice placeholders."
  (dolist
      (target
       '(ruby-run
         switch-to-ruby
         ruby-send-region-and-go
         ruby-send-block-and-go
         ruby-send-definition-and-go))
    (should-not (fboundp target))
    (should
     (fboundp
      (intern (format "emacsvox--advice-%s-after" target))))))

(ert-deftest emacsvox-ruby-navigation-feedback-is-target-aware ()
  "Keep the paragraph cue after the destination and stay quiet at the edge."
  (with-temp-buffer
    (ruby-mode)
    (insert "def " (propertize "Pears" 'secret t) "\n  puts 17\nend\n")
    (dolist (cmd '(ruby-beginning-of-defun ruby-beginning-of-block ruby-backward-sexp))
      (goto-char (point-min))
      (should-not (nth 1 (emacsvox-test--command-output cmd)))
      (forward-line)
      (forward-char 2)
      (let* ((out (emacsvox-test--command-output cmd))
             (wire (car out)))
        (emacsvox-test--check-live-only out "Pears")
        (should (= 1 (length (nth 1 out))))
        (should (< (string-search "Pears" wire) (string-search "/paragraph." wire)))))
    (goto-char (point-min))
    (let ((out (emacsvox-test--command-output #'ruby-end-of-block)))
      (should (string-search "end" (car out)))
      (should (= 1 (length (nth 1 out)))))
    (goto-char (point-max))
    (dolist (cmd '(ruby-forward-sexp ruby-end-of-block))
      (should-not (nth 1 (emacsvox-test--command-output cmd))))))

(ert-deftest emacsvox-ruby-indent-feedback-is-target-aware ()
  "Ruby expression indentation retains its distinct auditory icon."
  (let ((ems--interactive-fn-name 'ruby-indent-exp)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-ruby-indent-line-after)
      (emacsvox--advice-ruby-indent-exp-after))
    (should
     (equal
      (nreverse events)
      '(line (icon fill-object))))))

(ert-deftest emacsvox-ruby-programmatic-advice-is-quiet ()
  "Ruby advice emits no feedback outside interactive dispatch."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (with-temp-buffer
        (ruby-mode)
        (insert "def garden\n  puts 3\nend\n")
        (ruby-beginning-of-defun)
        (should (bobp)))
      (emacsvox--advice-ruby-indent-exp-after))
    (should-not events)))

(provide 'emacsvox-ruby-tests)
;;; emacsvox-ruby-tests.el ends here
