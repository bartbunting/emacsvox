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

(ert-deftest gweb-unavailable-suggestions-leave-queries-usable ()
  "Return no candidates for missing or failed responses and honour quit."
  (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t)))
    (dolist (result '(nil [] ["Pears" nil] user-error file-error json-parse-error quit))
      (cl-letf (((symbol-function 'g-json-from-url)
                 (lambda (_url)
                   (if (and result (symbolp result)) (signal result nil) result))))
        (if (eq result 'quit)
            (should (eq 'cancelled
                        (condition-case nil (gweb-suggest-completer "Pe" nil t)
                          (quit 'cancelled))))
          (should-not (gweb-suggest-completer "Pe" nil t)))))
    (cl-letf (((symbol-function 'g-json-from-url) (lambda (_url) ["" [nil 3 "Pears"]])))
      (should (equal '("Pears") (gweb-suggest-completer "Pe" nil t))))))

(ert-deftest gweb-graphical-search-preserves-speech-marks-through-return ()
  "Keep a word protected when accepting it, pasting or completing it."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (let ((interprogram-paste-function nil)
        (completion-auto-help nil) (minibuffer-message-timeout 0.01))
    (cl-letf (((symbol-function 'g-json-from-url)
               (lambda (_) ["Pears" ["Pears tree"]]))
              ((symbol-function 'sit-for) (lambda (&rest _) t)))
      (dolist (kind '(secret overlay yank complete))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "Pears")
            (if (eq kind 'overlay)
                (overlay-put (make-overlay 1 6) 'secret t)
              (put-text-property 1 6 'secret t))
            (set-mark 1)
            (goto-char 4)
            (let* ((mark-active (memq kind '(secret overlay)))
                   (gweb-history nil)
                   (kill-ring (list (propertize "Pears" 'secret t)))
                   (kill-ring-yank-pointer kill-ring)
                   (unread-command-events nil)
                   value
                   (out (emacsvox-test--command-output
                         (lambda ()
                           (interactive)
                           (minibuffer-with-setup-hook
                               (lambda ()
                                 (setq unread-command-events
                                       (pcase kind ('yank '(25 13))
                                              ('complete '(25 9 13)) (_ '(13)))))
                             (setq value (gweb-google-autocomplete)))
                           (emacsvox-aural-submit value)))))
              (should (equal value (if (eq kind 'complete) "Pears+tree" "Pears")))
              (emacsvox-test--check-live-only out "Pears"))))))))

(provide 'gweb-tests)
;;; gweb-tests.el ends here
