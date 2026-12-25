;;; gweb-tests.el --- Gweb advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'ido)
(load (expand-file-name "../lisp/core/gweb.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest gweb-google-query-stays-in-the-originating-buffer ()
  "Offer the word at point and keep the encoded query in this buffer."
  (with-temp-buffer
    (insert "river bank")
    (set-mark (point-min))
    (goto-char 3)
    (let ((mark-active t)
          (gweb-history nil)
          initial)
      (cl-letf (((symbol-function 'tts-stop) #'ignore)
                ((symbol-function 'completing-read)
                 (lambda (_prompt _table _predicate _match input &rest _)
                   (setq initial input)
                   "river bank")))
        (should (equal "river+bank" (gweb-google-autocomplete)))
        (should (equal "river" initial))
        (should (local-variable-p 'emacsvox-google-query))
        (should (equal "river+bank" emacsvox-google-query))))))

(ert-deftest gweb-completion-advice-is-current-and-direct ()
  "Current completion targets use native Gweb advice directly."
  (dolist (entry gweb--completion-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest gweb-completion-advice-calls-original-once ()
  "Leave ordinary completion and its feedback to the original command."
  (dolist (entry gweb--completion-advice)
    (let ((calls 0)
          (gweb-completion-flag nil))
      (cl-letf (((symbol-function 'emacsvox-speak-word)
                 (lambda () (ert-fail "Unexpected word echo"))))
        (should (eq 'completed
                    (funcall (nth 2 entry)
                             (lambda (arg) (cl-incf calls) arg)
                             'completed))))
      (should (= calls 1)))))

(ert-deftest gweb-graphical-space-keeps-the-completion-result ()
  "Space in a normal prompt leaves the completion result audible."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (let ((completion-auto-help nil) (completion-show-inline-help t)
        (completion-styles '(basic)) (completion-cycle-threshold nil)
        (minibuffer-message-timeout 0.01) (emacsvox-speak-messages t))
    (pcase-dolist (`(,input ,expected ,spoken ,event)
                   '(("zz" "zz" "No match" operation-failed)
                     ("b" "blue" "lue" completion-input-updated)))
      (let* ((unread-command-events nil) answer
             (output
              (emacsvox-test--command-output
               (lambda ()
                 (interactive)
                 (let ((emacsvox-use-icons nil))
                   (minibuffer-with-setup-hook
                       (lambda () (setq unread-command-events '(32 13)))
                     (setq answer (completing-read "Pick: " '("amber" "blue")
                                                   nil nil input)))))))
             (words (seq-filter (lambda (line) (string-prefix-p "q " line))
                                (split-string (car output) "\n")))
             (plan (car (last (cadr output)))))
        (should (equal answer expected))
        (should (equal (car (last words)) (format "q {%s }" spoken)))
        (should (eq 'completion
                    (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
        (should (equal (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)
                       (list event)))))))

(ert-deftest gweb-completion-advice-inserts-space-without-original ()
  "Google completion inserts a space without invoking normal completion."
  (with-temp-buffer
    (let ((calls 0)
          (spoken 0)
          (gweb-completion-flag t))
      (cl-letf (((symbol-function 'emacsvox-speak-word)
                 (lambda () (cl-incf spoken))))
        (should-not
         (gweb--advice-ido-complete-space-around
          (lambda ()
            (cl-incf calls)
            'unexpected))))
      (should (equal (buffer-string) " "))
      (should (zerop calls))
      (should (= spoken 1)))))

(provide 'gweb-tests)
;;; gweb-tests.el ends here
