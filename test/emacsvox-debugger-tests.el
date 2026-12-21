;;; emacsvox-debugger-tests.el --- Debugger advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Debugger advice.

;;; Code:

(require 'cl-lib)
(require 'ert)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-debugger.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--debugger-advice
  '((debugger-continue :around emacsvox--advice-debugger-exit-around)
    (backtrace--print-to-string :around emacsvox-debugger--protect-backtrace-value)
    (backtrace--expand-ellipsis :around emacsvox-debugger--protect-expansion)
    (backtrace-forward-frame
     :after emacsvox--advice-backtrace-forward-frame-after)
    (backtrace-backward-frame
     :after emacsvox--advice-backtrace-backward-frame-after)
    (debugger-eval-expression
     :around
     emacsvox--advice-debugger-eval-expression-around)
    (debugger-list-functions
     :after emacsvox--advice-debugger-list-functions-after)
    (debugger-quit :around emacsvox--advice-debugger-exit-around))
  "Native advice registrations in the Debugger integration.")

(ert-deftest emacsvox-debugger-advice-is-directly-registered ()
  "Debugger advice uses native advice directly."
  (dolist (entry emacsvox-test--debugger-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-debugger-navigation-feedback-is-target-aware ()
  "Present one frame and its cue on n and p, with no feedback on failure."
  (require 'debug)
  (require 'emacsvox-advice)
  (with-temp-buffer
    (backtrace-mode)
    (let ((backtrace-frames
           (list (backtrace-make-frame :fun 'before :args '(one) :evald t)
                 (backtrace-make-frame :fun 'after :args '(two) :evald t)))
          (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
          (submit (symbol-function 'emacsvox-aural-submit)) calls)
      (backtrace-print)
      (cl-letf (((symbol-function 'tts--speak) #'ignore)
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest args)
                   (let ((result (apply submit args)))
                     (push result calls)
                     result))))
        (backtrace-forward-frame)
        (backtrace-backward-frame)
        (should-not calls)
        (pcase-dolist (`(,key ,index ,word)
                       '(("n" 1 "after") ("p" 0 "before")))
          (call-interactively (key-binding key))
          (should (= index (backtrace-get-index)))
          (should (length= calls 1))
          (let* ((entry (pop calls))
                 (context (emacsvox-aural-submission-context entry))
                 (facts (emacsvox-aural-submission-facts entry)))
            (should (string-search word (emacsvox-aural-submission-content entry)))
            (should (eq (plist-get context :module) 'debugger))
            (should (eq (plist-get context :occasion) 'navigation))
            (should (equal (plist-get facts :events) '(focus-entered)))
            (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                                   (emacsvox-aural-submission-compatibility-actions entry))
                           '(large-movement))))
          (should-error (call-interactively (key-binding key)) :type 'user-error)
          (should-not calls))))))

(defvar tts-default-voice)

(ert-deftest emacsvox-debugger-exit-feedback-follows-the-real-command ()
  "Leave an actual recursive edit, retaining the cue only on success."
  (skip-unless (display-graphic-p))
  (require 'debug)
  (require 'emacsvox-advice)
  (let* ((tts-speaker-process (make-pipe-process :name "debugger-exit" :noquery t))
         (tts-notify-process nil) (tts-default-voice 'neutral)
         (tts-program "log-null") (tts-quiet nil) (emacsvox-play-program nil)
         (debugger-bury-or-kill 'kill) (debug-on-error nil) (debug-on-quit nil)
         (use-dialog-box nil) (current-prefix-arg nil) (inhibit-message nil)
         (emacsvox-last-message nil) events)
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (process packet)
                     (when (eq process tts-speaker-process)
                       (dolist (line (split-string packet "\n" t))
                         (cond ((equal line "s") (push 'stop events))
                               ((string-search "/close-object." line) (push 'close events))
                               ((string-search "/task-done." line) (push 'done events))
                               ((string-search "/key." line) (push 'key events))
                               ((string-search "Continuing" line) (push 'text events))))))))
          (dolist (key '("q" "c" "c"))
            (dolist (messages '(t nil))
              (let* ((unread-command-events nil)
                     (debugger-may-continue t)
                     (debugger-mode-hook
                      (list
                       (lambda ()
                         (setq-local emacsvox-speak-messages messages)
                         (setq-local emacsvox-use-icons t)
                         (local-set-key
                          [f12] (lambda ()
                                  (interactive)
                                  (setq events nil)
                                  (call-interactively (key-binding key))))
                         (setq unread-command-events '(f12 ?q)))))
                     (result (catch 'top-level (debug nil "Example pause") 'continued)))
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                (if (equal key "q")
                    (progn
                      (should-not result)
                      (should (equal (remove 'stop events) '(close))))
                  (should (eq result 'continued))
                  (should (equal (remove 'stop (reverse events))
                                 (if messages '(done text) '(done))))
                  (when messages (should (equal emacsvox-last-message "Continuing.")))))))
          (dolist (debugger-may-continue '(nil t))
            (setq events nil)
            (let ((emacsvox-speak-messages t) (emacsvox-use-icons t))
              (should-error (call-interactively #'debugger-continue)))
            (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
            (should-not events)))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-debugger-private-frame-and-local ()
  "Read visible frame arguments and keep marked values out of history."
  (require 'debug)
  (require 'emacsvox-advice)
  (require 'emacsvox-aural-history)
  (with-temp-buffer
    (backtrace-mode)
    (let* ((secret (propertize "PrivateSample" 'secret ?*))
           (backtrace-line-length 150)
           (backtrace-frames
            (list (backtrace-make-frame :evald t :fun 'previous :args '(one))
                  (backtrace-make-frame
                   :evald t :fun 'example :args (list "Visible" secret 672)
                   :locals (list (cons 'label "ordinary") (cons 'token secret)))))
           (backtrace-view '(:show-locals t))
           (tts-speaker-process (make-pipe-process :name "debugger-test" :noquery t))
           (tts-program "log-null") (tts-notify-process nil) (tts-quiet nil)
           (tts-default-voice 'neutral)
           (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
           (emacsvox-aural-presentation-history-limit 20)
           (emacsvox-aural-presentation-history nil)
           (queue (symbol-function 'tts--protocol-queue-text)) packets)
      (unwind-protect
          (cl-letf (((symbol-function 'process-send-string) #'ignore)
                    ((symbol-function 'tts--protocol-queue-text)
                     (lambda (text) (push text packets) (funcall queue text))))
            (backtrace-print)
            (should (string-search "PrivateSample" (buffer-string)))
            (should (eq secret (nth 1 (backtrace-frame-args (cadr backtrace-frames)))))
            (call-interactively (key-binding "n"))
            (should (equal (backtrace-get-index) 1))
            (while (< (point) (point-max))
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
              (forward-line)
              (when (< (point) (point-max)) (emacsvox-speak-line)))
            (let ((spoken (apply #'concat (nreverse packets))))
              (dolist (word '("example" "Visible" "672" "label" "ordinary" "token"))
                (should (string-search word spoken)))
              (should (string-search "PrivateSample" spoken))
              (should-not (string-search "PrivateSample"
                                         (prin1-to-string emacsvox-aural-presentation-history)))))
        (delete-process tts-speaker-process)))))

(ert-deftest emacsvox-debugger-private-frame-with-shortened-argument ()
  "A short display limit can omit the properties of just one argument."
  (require 'debug)
  (require 'emacsvox-advice)
  (with-temp-buffer
    (backtrace-mode)
    (let* ((secret (propertize "PrivateSample" 'secret ?*))
           (backtrace-line-length 32)
           (backtrace-frames
            (list (backtrace-make-frame
                   :evald t :fun 'example :args (list "Visible" secret 672)))))
      (backtrace-print)
      (should (text-property-not-all (point-min) (point-max) 'cl-print-ellipsis nil))
      (let ((review (emacsvox-aural--feedback-copy
                     (emacsvox-aural-source-substring (point-min) (point-max)))))
        (should (string-search "Visible" review))
        (should (string-search "672" review))
        (should-not (string-search "Private" review)))
      (backtrace-expand-ellipses t)
      (let ((review (emacsvox-aural--feedback-copy
                     (emacsvox-aural-source-substring (point-min) (point-max)))))
        (should (string-search "Visible" review))
        (should (string-search "672" review))
        (should-not (string-search "Private" review))))))

(ert-deftest emacsvox-debugger-private-frame-after-expansion ()
  "Expanding a shortened argument must keep the rest of its value protected."
  (require 'debug)
  (require 'emacsvox-advice)
  (with-temp-buffer
    (backtrace-mode)
    (let* ((secret (propertize (concat (make-string 84 ?x) "PrivateTail") 'secret ?*))
           (backtrace-line-length 45)
           (plain (concat (make-string 84 ?y) "PublicTail"))
           (backtrace-frames
            (list (backtrace-make-frame :evald t :fun 'example :args (list secret))
                  (backtrace-make-frame :evald t :fun 'second :args (list plain)))))
      (backtrace-print)
      (should-not (string-search "PrivateTail" (buffer-string)))
      (backtrace-expand-ellipses t)
      (should (string-search "PrivateTail" (buffer-string)))
      (backtrace-forward-frame)
      (backtrace-expand-ellipses t)
      (let ((review (emacsvox-aural--feedback-copy
                     (emacsvox-aural-source-substring (point-min) (point-max)))))
        (should (string-search "example" review))
        (should (string-search "PublicTail" review))
        (should-not (string-search "PrivateTail" review))))))

(defvar debugger-outer-match-data)
(defvar cl-print-readably)
(defvar emacsvox-test--debugger-count 0)

(defun emacsvox-test--debugger-eval (form &optional programmatic)
  "Evaluate FORM in this real stack frame, optionally PROGRAMMATIC."
  (let ((debugger-args '(:backtrace-base emacsvox-test--debugger-eval))
        (debugger-outer-match-data (match-data))
        (debug-allow-recursive-debug nil))
    (if programmatic
        (debugger-eval-expression form 0)
      (funcall-interactively #'debugger-eval-expression form 0))))

(ert-deftest emacsvox-debugger-eval-during-startup ()
  "A debugger entered before core command advice is ready can still read a value."
  (let ((emacs (expand-file-name invocation-name invocation-directory))
        (lisp (file-name-directory (symbol-file 'ems-interactive-p)))
        (tests (symbol-file 'emacsvox-test--debugger-eval)))
    (with-temp-buffer
      (let ((status
             (call-process
              emacs nil t nil "-Q" "--batch" "-L" lisp "-l" tests "-l" "debug"
              "--eval"
              (prin1-to-string
               '(let ((debugger-print-function 'cl-prin1)
                      (emacsvox-speak-messages nil) spoken)
                  (cl-letf (((symbol-function 'tts-speak) (lambda (s) (push s spoken))))
                    (emacsvox-test--debugger-eval 65)
                    (emacsvox-test--debugger-eval "")
                    (emacsvox-test--debugger-eval
                     (propertize "private" 'secret ?*)))
                  (unless (and (not (featurep 'emacsvox-advice))
                               (equal (car spoken) "private")
                               (equal (mapcar #'emacsvox-aural--feedback-copy spoken)
                                      '("hidden password" "Empty string" "65")))
                    (error "Unexpected startup feedback %S" spoken)))))))
        (unless (eq status 0) (ert-fail (buffer-string)))))))

(ert-deftest emacsvox-debugger-eval-speaks-the-value-once ()
  "The default printer can return a delimiter or nil after printing."
  (require 'emacsvox-advice)
  (require 'debug)
  (let ((print-length nil) (print-level nil)
        (eval-expression-print-length 2)
        (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
        (current-prefix-arg nil) spoken)
    (dolist (debugger-print-function '(cl-prin1 prin1))
      (pcase-dolist
          (`(,value ,expected)
           (list (list '(one two three four) "(one two three four)")
                 (list [4 5] "[4 5]")
                 (list nil "nil") (list 65 "65") (list 'ready "ready")
                 (list "" "Empty string") (list "   " "Whitespace, 3 characters")
                 (list "ordinary" "ordinary")
                 (list (propertize "private" 'secret ?*) "hidden password")
                 (list (list 'draft (propertize "private" 'secret ?*)) "hidden text")))
        (ert-info ((format "%s %S" debugger-print-function value))
          (let ((form (list 'progn '(cl-incf emacsvox-test--debugger-count)
                            (list 'quote value)))
                (emacsvox-test--debugger-count 0))
            (setq spoken nil)
            (cl-letf (((symbol-function 'tts-speak)
                       (lambda (text)
                         (push (list text emacsvox-aural-submission-module
                                     emacsvox-aural-submission-occasion)
                               spoken))))
              (let ((result (emacsvox-test--debugger-eval form)))
                (should (= emacsvox-test--debugger-count 1))
                (should (equal (cdar spoken) '(debugger inspection)))
                (should (equal (mapcar (lambda (entry)
                                         (emacsvox-aural--feedback-copy (car entry))) spoken)
                               (list expected)))
                (when (string-prefix-p "hidden" expected)
                  (should (string-search "private" (caar spoken))))
                (setq spoken nil)
                (should (equal result (emacsvox-test--debugger-eval form t)))
                (should-not spoken)))))))))

(ert-deftest emacsvox-debugger-eval-follows-the-printer-even-without-logging ()
  "The printer can display different text and return an unrelated value."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (require 'debug)
  (let* ((message-log-max nil) (emacsvox-speak-messages nil)
         (calls 0) spoken
         (debugger-print-function
          (lambda (value stream)
            (cl-incf calls)
            (princ (if (eq value 'planet) "Orbital value" "Different output") stream)
            'printer-return)))
    (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text spoken))))
      (message nil)
      (should (eq 'printer-return (emacsvox-test--debugger-eval ''planet)))
      (should (eq 'printer-return (emacsvox-test--debugger-eval ''star))))
    (should (= calls 2))
    (should (equal spoken '("Different output" "Orbital value")))))

(ert-deftest emacsvox-debugger-eval-keeps-the-entire-custom-printout ()
  "A printer may use the debugger to print each member separately."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (require 'debug)
  (let ((emacsvox-speak-messages nil)
        (debugger-print-function
         (lambda (value stream)
           (if (consp value)
               (progn (princ "Result " stream)
                      (debugger--print (car value) stream))
             (prin1 value stream))))
        spoken)
    (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text spoken))))
      (message nil)
      (emacsvox-test--debugger-eval ''(omega))
      (should (equal spoken '("Result omega"))))))

(ert-deftest emacsvox-debugger-eval-follows-displayed-length ()
  "Respect shortened strings, readable printing and the displayed list length."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (require 'debug)
  (require 'cl-print)
  (let ((emacsvox-speak-messages nil)
        (debugger-print-function 'cl-prin1)
        (print-length 2) (print-level nil)
        (cl-print-string-length 4) spoken)
    (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text spoken))))
      (message nil)
      (emacsvox-test--debugger-eval "example")
      (let ((cl-print-readably t))
        (emacsvox-test--debugger-eval "example"))
      (emacsvox-test--debugger-eval
       (list 'quote (list 'one 'two (propertize "private" 'secret ?*))))
      (should (equal (nreverse spoken) '("exam..." "example" "(one two ...)"))))))

(ert-deftest emacsvox-debugger-eval-protects-the-printed-value-on-replay ()
  "Read the displayed value live and keep a redacted copy for replay."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (require 'emacsvox-speak-messages)
  (require 'emacsvox-test-speech)
  (require 'debug)
  (let ((emacsvox-speak-messages nil) (emacsvox-use-icons nil)
        (message-log-max t)
        (kill-ring nil) (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil) (current-prefix-arg nil))
    (dolist (debugger-print-function '(cl-prin1 prin1))
      (message "Check %s output" debugger-print-function)
      (message nil)
      (let* ((start (with-current-buffer (messages-buffer) (point-max)))
             (spoken (emacsvox-test--command-output
                      (lambda ()
                        (interactive)
                        (emacsvox-test--debugger-eval
                         (list 'quote (list (propertize "PlumSample" 'secret t))))))))
        (with-current-buffer (messages-buffer)
          (should (string-search "PlumSample" (buffer-substring-no-properties start (point-max)))))
        (dolist (out (list spoken (emacsvox-test--command-output #'emacsvox-speak-message-again)))
          (should (string-search "PlumSample" (car out)))
          (should-not (string-search "PlumSample" (prin1-to-string (cdr out)))))
        (should (string-search "PlumSample" (car kill-ring)))
        (should (equal (emacsvox-aural--replay-copy (car kill-ring)) "hidden text"))
        (message "Next public message")
        (emacsvox-test--command-output #'emacsvox-speak-message-again)
        (should (equal (car kill-ring) "Next public message"))))))

(provide 'emacsvox-debugger-tests)
;;; emacsvox-debugger-tests.el ends here
