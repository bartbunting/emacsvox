;;; emacsvox-calc-tests.el --- Calc advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'calc)
(require 'calc-aent)
(require 'calc-prog)
(require 'calc-trail)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-calc.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-calc-advice-is-directly-registered ()
  (dolist
      (entry
       '((calc :around emacsvox-calc--window)
         (calc-quit :around emacsvox-calc--window)
         (calc-call-last-kbd-macro
          :around emacsvox--advice-calc-call-last-kbd-macro-around)
         (calc-do :around emacsvox--advice-calc-do-around)
         (calc-trail-here :around emacsvox-calc--trail)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defmacro emacsvox-calc-test--with-stack (&rest body)
  "Run BODY in a disposable Calc stack with a separate trail."
  (declare (indent 0))
  `(save-window-excursion
     (let ((calc-buffer-list nil) (calc-trail-pointer nil)
           (calc-settings-file nil) (calc-display-trail nil)
           (calc-stack (list (list 'top-of-stack 1 nil)))
           (calc-trail-buffer (generate-new-buffer " *Test Calc Trail*"))
           (emacsvox-speak-messages nil))
       (unwind-protect
           (with-temp-buffer
             (switch-to-buffer (current-buffer))
             (calc-mode)
             (let ((stack (current-buffer)))
               (with-current-buffer calc-trail-buffer
                 (calc-trail-mode)
                 (setq-local calc-main-buffer stack))
               ,@body))
         (when (buffer-live-p calc-trail-buffer)
           (kill-buffer calc-trail-buffer))))))

(ert-deftest emacsvox-calc-reads-the-result-from-the-right-buffer ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(37 5))
    (calc-renumber-stack)
    (with-temp-buffer
      (insert "Unrelated draft\nHere")
      (setq-local calc-main-buffer stack)
      (let ((out (emacsvox-test--command-output #'calc-plus)))
        (should (equal 42 (with-current-buffer stack (calc-top))))
        (should (= 1 (length (cadr out))))
        (should (string-search "42" (car out)))
        (should-not (string-search "Unrelated" (prin1-to-string out)))
        (should (= (point-max) (point)))))))

(ert-deftest emacsvox-calc-reads-both-parts-of-a-fraction ()
  (emacsvox-calc-test--with-stack
    (let ((calc-language 'big))
      (calc-push-list '((frac 11 13)))
      (calc-renumber-stack)
      (let ((out (emacsvox-test--command-output #'calc-change-sign)))
        (should (= 1 (length (cadr out))))
        (should (string-search "-11:13" (car out)))))))

(ert-deftest emacsvox-calc-completes-a-macro-once ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(38))
    (calc-renumber-stack)
    (let* ((last-kbd-macro "nnn")
           (out (emacsvox-test--command-output #'calc-call-last-kbd-macro)))
      (should (= -38 (calc-top)))
      (should (= 1 (length (cadr out))))
      (should (string-search "-38" (car out)))
      (should (string-search "task-done" (car out)))
      (should-not (string-search "select-object" (car out))))
    (let* ((last-kbd-macro "\177")
           (out (emacsvox-test--command-output #'calc-call-last-kbd-macro)))
      (should (zerop (calc-stack-size)))
      (should (= 1 (length (cadr out))))
      (should (string-search "Stack empty" (car out))))
    (should-error (emacsvox-test--command-output #'calc-pop))))

(ert-deftest emacsvox-calc-lisp-calls-are-quiet ()
  (emacsvox-calc-test--with-stack
    (let ((out (emacsvox-test--command-output
                (lambda ()
                  (interactive)
                  (calc-do (lambda () (calc-push-list '(12 30))))
                  (calc-plus nil)))))
      (should (= 42 (calc-top)))
      (should-not (cadr out)))))

(ert-deftest emacsvox-calc-do-runs-once ()
  (let ((calls 0))
    (should
     (eq 'result
         (emacsvox--advice-calc-do-around
          (lambda (&rest args)
            (setq calls (1+ calls))
            (should (equal args '(body t)))
            (should-not emacsvox-speak-messages)
            'result)
          'body t)))
    (should (= calls 1))))

(ert-deftest emacsvox-calc-programmatic-kbd-macro-runs-once-quietly ()
  (let ((calls 0) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (&rest args) (push args events))))
      (should
       (eq 'result
           (emacsvox--advice-calc-call-last-kbd-macro-around
            (lambda () (setq calls (1+ calls)) 'result)))))
    (should (= calls 1))
    (should-not events)))

(ert-deftest emacsvox-calc-keeps-a-protected-result-live-only ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(972531))
    (calc-renumber-stack)
    (let ((overlay (make-overlay (point-min) (point-max) nil nil t)))
      (overlay-put overlay 'secret t)
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output #'calc-enter) "972531"))))

(ert-deftest emacsvox-calc-yank-protects-the-copied-entry-through-refresh ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(459861))
    (calc-renumber-stack)
    (calc-record 459861 "xyz")
    (let ((overlay (with-current-buffer calc-trail-buffer
                     (make-overlay 6 (1- (point-max))))))
      (overlay-put overlay 'secret t)
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output #'calc-trail-yank) "459861")
      (delete-overlay overlay))
    (with-current-buffer calc-trail-buffer
      (goto-char (point-max))
      (forward-line -1)
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output #'emacsvox-speak-line) "459861"))
    (calc-refresh)
    (calc-cursor-stack-index 1)
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'emacsvox-speak-line) "459861")
    (calc-cursor-stack-index 2)
    (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
      (should (string-search "459861" (nth 2 out))))))

(ert-deftest emacsvox-calc-yank-respects-the-requested-trail-line ()
  (emacsvox-calc-test--with-stack
    (calc-record 325178 "abc")
    (calc-record 990143 "xyz")
    (with-current-buffer calc-trail-buffer
      (overlay-put (make-overlay 6 12) 'personality 'inaudible)
      (goto-char (point-min))
      (forward-line 1)
      (calc-trail-here))
    (let ((voice-lock-mode t))
      (let ((out (emacsvox-test--command-output #'calc-trail-yank 1)))
        (should (= 325178 (calc-top)))
        (should-not (string-search "325178" (car out))))
      (calc-refresh)
      (calc-cursor-stack-index 1)
      (should-not
       (string-search "325178" (car (emacsvox-test--command-output #'emacsvox-speak-line)))))))

(ert-deftest emacsvox-calc-copies-protection-in-stack-order ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(970316 521770 970316))
    (calc-renumber-stack)
    (overlay-put (make-overlay 5 11) 'secret t)
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-enter -3) "970316")
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-enter) "970316")
    (let ((out (emacsvox-test--command-output #'calc-enter 3)))
      (should (= 8 (calc-stack-size)))
      (emacsvox-test--check-live-only out "970316"))
    (calc-refresh)
    (calc-cursor-stack-index 3)
    (should (string-search "970316" (nth 2 (emacsvox-test--command-output #'emacsvox-speak-line))))))

(ert-deftest emacsvox-calc-rolls-protected-values-without-marking-neighbours ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(970316 63552 11775))
    (calc-renumber-stack)
    (overlay-put (make-overlay 5 11) 'secret t)
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-roll-down 0) "970316")
    (let ((out (emacsvox-test--command-output #'calc-roll-down)))
      (should (= 63552 (calc-top)))
      (should (string-search "63552" (nth 2 out))))
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-roll-up 2) "970316")))

(ert-deftest emacsvox-calc-undo-redo-and-last-arguments-keep-marks ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(970316 63552))
    (calc-renumber-stack)
    (overlay-put (make-overlay 5 11) 'secret t)
    (emacsvox-test--command-output #'calc-roll-down)
    (emacsvox-test--command-output #'calc-undo)
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-redo) "970316")
    (emacsvox-test--command-output #'calc-pop)
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-undo) "970316")
    (emacsvox-test--command-output #'calc-redo)
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-last-args) "970316")
    (with-current-buffer calc-trail-buffer
      (goto-char (point-max))
      (forward-line -1)
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output #'emacsvox-speak-line) "970316"))))

(ert-deftest emacsvox-calc-last-arguments-restores-a-macro-deletion-privately ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(985372))
    (calc-renumber-stack)
    (overlay-put (make-overlay 5 11) 'secret t)
    (let ((last-kbd-macro "\177"))
      (emacsvox-test--command-output #'calc-call-last-kbd-macro))
    (should (zerop (calc-stack-size)))
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-last-args) "985372")))

(ert-deftest emacsvox-calc-macro-copies-protection-to-the-stack-and-trail ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(985372))
    (calc-renumber-stack)
    (calc-record 985372 "old")
    (overlay-put (make-overlay 5 11) 'secret t)
    (let ((last-kbd-macro "\r"))
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output #'calc-call-last-kbd-macro) "985372"))
    (with-current-buffer calc-trail-buffer
      (goto-char (point-min))
      (should (string-search "985372" (nth 2 (emacsvox-test--command-output #'emacsvox-speak-line))))
      (forward-line 1)
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output #'emacsvox-speak-line) "985372"))))

(ert-deftest emacsvox-calc-trail-reads-the-selected-line-and-stack-once ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(775621))
    (calc-renumber-stack)
    (calc-record 891123 "log")
    (calc-record 599112 "log")
    (calc-trail-display t)
    (with-current-buffer calc-trail-buffer
      (overlay-put (make-overlay 6 12) 'secret t)
      (goto-char (point-max))
      (calc-trail-here))
    (should-not (cadr (emacsvox-test--command-output #'calc-trail-next)))
    (let ((out (emacsvox-test--command-output #'calc-trail-previous)))
      (should (= 1 (length (cadr out))))
      (emacsvox-test--check-live-only out "891123"))
    (should-not (cadr (emacsvox-test--command-output #'calc-trail-previous)))
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-trail-in) "891123")
    (should (eq (current-buffer) calc-trail-buffer))
    (let ((out (emacsvox-test--command-output #'calc-trail-out)))
      (should (eq (current-buffer) stack))
      (should (= 1 (length (cadr out))))
      (should (string-search "775621" (car out))))))

(ert-deftest emacsvox-calc-trail-window-and-delete-require-a-change ()
  (emacsvox-calc-test--with-stack
    (let ((kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil))
      (calc-record 32791 "log")
      (let ((out (emacsvox-test--command-output #'calc-trail-display 1)))
        (should (= 1 (length (cadr out))))
        (should (string-search "open-object" (car out))))
      (should-not (cadr (emacsvox-test--command-output #'calc-trail-display 1)))
      (let ((out (emacsvox-test--command-output #'calc-trail-kill)))
        (should (= 1 (length (cadr out))))
        (should (string-search "delete-object" (car out)))
        (should (string-search "32791" (car kill-ring))))
      (should-not (cadr (emacsvox-test--command-output #'calc-trail-kill)))
      (let ((out (emacsvox-test--command-output #'calc-trail-display 0)))
        (should (= 1 (length (cadr out))))
        (should (string-search "close-object" (car out)))))))

(ert-deftest emacsvox-calc-trail-recording-is-quiet ()
  (emacsvox-calc-test--with-stack
    (calc-trail-display t)
    (let ((out (emacsvox-test--command-output
                (lambda ()
                  (interactive)
                  (calc-record 41703 "log")
                  (with-current-buffer calc-trail-buffer
                    (calc-trail-here))))))
      (should-not (cadr out)))))

(ert-deftest emacsvox-calc-dispatch-reports-the-window-that-changed ()
  (emacsvox-calc-test--with-stack
    (let ((calc-dispatch-map (copy-keymap calc-dispatch-map))
          (calc-full-mode nil) (calc-standalone-flag nil)
          (calc-make-windows-dedicated nil) (calc-said-hello nil)
          ;; Keep Quit from saving test values as default settings.
          (calc-local-var-list nil) (calc-window-height 6))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (delete-other-windows)
        (cl-letf (((symbol-function 'calc-create-buffer)
                   (lambda () (set-buffer stack))))
          ;; Dispatch remembers previously used key sequences as aliases.
          (define-key calc-dispatch-map "!" nil)
          (clear-this-command-keys)
          (let ((unread-command-events '(?!)))
            (should-not (cadr (emacsvox-test--command-output #'calc-dispatch))))
          (should-not (cadr (emacsvox-test--command-output #'calc 0)))
          (save-current-buffer
            (should-not (cadr (emacsvox-test--command-output #'calc-quit))))
          (let* ((unread-command-events '(?c))
                 (out (emacsvox-test--command-output #'calc-dispatch)))
            (should (eq stack (window-buffer)))
            (should (string-search "open-object" (car out)))
            (should (string-search "Stack empty" (car out)))
            (should (= 1 (length (cadr out)))))
          (calc-push-list '(467801))
          (calc-renumber-stack)
          (let* ((unread-command-events '(?x))
                 (out (emacsvox-test--command-output #'calc-dispatch)))
            (should-not (get-buffer-window stack))
            (should (string-search "close-object" (car out)))
            (should-not (string-search "open-object" (car out))))
          (setq calc-said-hello nil)
          (let ((out (emacsvox-test--command-output #'full-calc)))
            (should (eq stack (window-buffer)))
            (should (string-search "467801" (car out))))
          (let ((out (emacsvox-test--command-output #'calc)))
            (should-not (get-buffer-window stack))
            (should (string-search "close-object" (car out)))))))))

(ert-deftest emacsvox-calc-closing-one-stack-can-reveal-another ()
  (emacsvox-calc-test--with-stack
    (delete-other-windows)
    (with-temp-buffer
      (calc-mode)
      (calc-push-list '(891250))
      (calc-renumber-stack)
      (let ((other (current-buffer)) (calc-local-var-list nil) (calc-standalone-flag nil))
        (set-window-buffer (split-window-below) other)
        (with-current-buffer stack
          (let ((out (emacsvox-test--command-output #'calc-quit)))
            (should (eq (window-buffer) other))
            (should (string-search "close-object" (car out)))
            (should (string-search "891250" (car out)))
            (should-not (string-search "open-object" (car out)))))))))

(defmacro emacsvox-calc-test--with-quick (&rest body)
  "Run BODY outside the Calc stack with a private clipboard."
  (declare (indent 0))
  `(emacsvox-calc-test--with-stack
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (let* ((kill-ring (list "Prior copy")) (kill-ring-yank-pointer kill-ring)
              (kill-transform-function nil) (interprogram-cut-function nil)
              (interprogram-paste-function nil) (calc-quick-prev-results nil)
              (calc-quick-calc-history nil))
         (cl-letf (((symbol-function 'calc-create-buffer)
                    (lambda () (set-buffer stack))))
           ,@body)))))

(ert-deftest emacsvox-calc-quick-reads-the-result-once-independently-of-the-clipboard ()
  (emacsvox-calc-test--with-quick
    (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "6*7")))
      (dolist (emacsvox-speak-messages '(nil t))
        (let ((inhibit-message nil) (calls 0))
          (dolist (filter (list #'identity #'ignore (lambda (_) "Transformed")))
            (let* ((kill-transform-function
                    (lambda (text) (cl-incf calls) (funcall filter text)))
                   (out (emacsvox-test--command-output #'quick-calc)))
              (should (= 1 (length (cadr out))))
              (should (string-search "42" (car out)))
              (should-not (string-search "Result" (car out)))
              (should-not (string-search "Transformed" (car out)))))
          (should (= calls 3))
          (should (equal (car kill-ring) "Transformed"))
          (should-not
           (cadr (emacsvox-test--command-output
                  (lambda () (interactive) (quick-calc)))))))
      (let ((out (emacsvox-test--command-output #'quick-calc '(4))))
        (should (equal (buffer-string) "42"))
        (should (= 1 (length (cadr out))))
        (should (string-search "42" (car out)))))))

(ert-deftest emacsvox-calc-quick-keeps-input-protection-in-answers ()
  (skip-unless (display-graphic-p))
  (emacsvox-calc-test--with-quick
    (let ((inhibit-message nil) (emacsvox-speak-messages t) (voice-lock-mode t))
      (cl-labels ((run (input &optional property value insert)
                    (let ((unread-command-events '(13)))
                      (minibuffer-with-setup-hook
                          (lambda ()
                            (insert input)
                            (when property
                              (overlay-put
                               (make-overlay (minibuffer-prompt-end) (point-max))
                               property value)))
                        (emacsvox-test--command-output #'quick-calc insert)))))
        (emacsvox-test--check-live-only (run "715209" 'secret t) "715209")
        (should (emacsvox-aural--marked-string-p (car kill-ring)))
        (should (emacsvox-aural--marked-string-p (car calc-quick-calc-history)))
        (with-current-buffer (messages-buffer)
          (save-excursion
            (goto-char (point-max))
            (should (search-backward "715209" nil t))
            (should (emacsvox-aural--marked-at-p (point)))))
        (emacsvox-test--check-live-only (run "$+1" nil nil '(4)) "715210")
        (should (emacsvox-aural--marked-string-p (buffer-string)))
        (should-not (string-search "213985" (car (run "213985" 'personality 'inaudible))))
        (should (string-search "42" (car (run "6*7"))))
        (should-not (emacsvox-aural--marked-string-p (car kill-ring)))))))

(ert-deftest emacsvox-calc-keeps-a-result-private-only-when-it-uses-marked-operands ()
  (emacsvox-calc-test--with-stack
    (calc-push-list '(914372 213879))
    (calc-renumber-stack)
    (calc-cursor-stack-index 1)
    (overlay-put (make-overlay (+ (point) 4) (pos-eol)) 'secret t)
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-change-sign) "-213879")
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output #'calc-plus) "700493")
    (with-current-buffer calc-trail-buffer
      (goto-char (point-max))
      (forward-line -1)
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output #'emacsvox-speak-line) "700493"))
    (calc-push-list '(35112 11122))
    (calc-renumber-stack)
    (let ((out (emacsvox-test--command-output #'calc-plus)))
      (should (= 46234 (calc-top)))
      (should (string-search "46234" (nth 2 out))))))

(ert-deftest emacsvox-calc-keeps-digit-and-algebraic-prompts-private ()
  (skip-unless (display-graphic-p))
  (emacsvox-calc-test--with-stack
    (let ((minibuffer-history nil) (calc-alg-entry-history nil)
          (voice-lock-mode t) (inhibit-message nil))
      (cl-labels ((run (command input &optional property value)
                    (let ((unread-command-events '(13)) (last-command-event ?9))
                      (minibuffer-with-setup-hook
                          (lambda ()
                            (insert input)
                            (when property
                              (overlay-put
                               (make-overlay (minibuffer-prompt-end) (point-max))
                               property value)))
                        (emacsvox-test--command-output command)))))
        (emacsvox-test--check-live-only (run #'calcDigit-start "14372" 'secret t) "914372")
        (should (= (calc-top) 914372))
        (emacsvox-test--check-live-only (run #'quick-calc "$+1") "914373")
        (should (emacsvox-aural--marked-string-p (car calc-alg-entry-history)))
        (with-current-buffer calc-trail-buffer
          (goto-char (point-max))
          (forward-line -1)
          (emacsvox-test--check-live-only
           (emacsvox-test--command-output #'emacsvox-speak-line) "914373"))
        (let ((out (run #'calc-algebraic-entry "213985" 'personality 'inaudible)))
          (should (= 213985 (calc-top)))
          (should-not (string-search "213985" (car out))))
        (should (string-search "12761" (car (run #'calc-algebraic-entry "12760+1"))))))))

(provide 'emacsvox-calc-tests)
