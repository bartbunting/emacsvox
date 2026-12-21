;;; emacsvox-kmacro-tests.el --- Kmacro advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Kmacro advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'kmacro)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-kmacro.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--kmacro-advice
  '((kmacro-start-macro :around
                        emacsvox--advice-kmacro-start-macro-around)
    (kmacro-start-macro-or-insert-counter
     :around emacsvox--advice-kmacro-start-macro-or-insert-counter-around)
    (kmacro-end-macro :around emacsvox--advice-kmacro-end-macro-around)
    (kmacro-end-or-call-macro
     :around emacsvox--advice-kmacro-end-or-call-macro-around)
    (kmacro-end-or-call-macro-repeat
     :around emacsvox--advice-kmacro-end-or-call-macro-repeat-around)
    (kmacro-edit-macro-repeat
     :after emacsvox--advice-kmacro-edit-macro-repeat-after)
    (kmacro-call-ring-2nd-repeat
     :before emacsvox--advice-kmacro-call-ring-2nd-repeat-before)
    (kmacro-call-macro :around
                       emacsvox--advice-kmacro-call-macro-around)
    (call-last-kbd-macro :around
                         emacsvox--advice-kmacro-call-last-kbd-macro-around))
  "Current Emacs 31 Kmacro targets and their direct native advice.")

(ert-deftest emacsvox-kmacro-advice-is-directly-registered ()
  "Kmacro advice is attached directly to current Emacs 31 targets."
  (dolist (entry emacsvox-test--kmacro-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(defun emacsvox-test--kmacro-output (command &optional prefix expected-error)
  "Capture COMMAND with PREFIX even on an EXPECTED-ERROR."
  (when (display-graphic-p) (redisplay t))
  (let* ((emacsvox-speak-messages t)
         (emacsvox-last-message nil)
         failure
         (out
          (emacsvox-test--command-output
           (lambda ()
             (interactive)
             (let ((this-command command) (real-this-command command))
               (condition-case err (call-interactively command)
                 (error (setq failure err)))))
           prefix)))
    (should (eq (car failure) expected-error))
    (car out)))

(ert-deftest emacsvox-kmacro-refused-calls ()
  "An unavailable macro cannot be played or extended."
  (skip-when (or defining-kbd-macro executing-kbd-macro))
  (let ((kmacro-ring nil) (last-kbd-macro nil) (kmacro-repeat-no-prefix nil))
    (dolist (command '(kmacro-end-or-call-macro kmacro-end-or-call-macro-repeat))
      (let ((out (emacsvox-test--kmacro-output command nil 'error)))
        (should-not (string-match-p "Calling\\|/open-object\\|/select-object" out))))
    (let ((out (emacsvox-test--kmacro-output 'kmacro-start-macro '(4)
                                             'wrong-type-argument)))
      (should-not (string-match-p "Defining\\|/open-object" out)))
    (dolist (last-kbd-macro '(nil "a"))
      (dolist (command '(kmacro-end-or-call-macro kmacro-end-or-call-macro-repeat
                         kmacro-call-ring-2nd-repeat))
        (let ((out (emacsvox-test--kmacro-output command '(4))))
          (should-not (string-match-p "Calling\\|/open-object\\|/select-object" out))
          (when (display-graphic-p)
            (should (string-search (if last-kbd-macro "Only one keyboard macro"
                                     "No keyboard macro") out))))))))

(ert-deftest emacsvox-kmacro-record-and-insert-counter ()
  "Only a real start gets the recording cue. Ending never announces playback."
  (skip-when (or defining-kbd-macro executing-kbd-macro))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((kmacro-ring nil) (last-kbd-macro nil) (kmacro-repeat-no-prefix nil)
            (kmacro-call-repeat-key t) (kmacro-counter 0)
            (kmacro-initial-counter-value nil) (kmacro-last-counter nil)
            (kmacro-counter-format "%d") (kmacro-default-counter-format "%d")
            (kmacro-counter-value-start nil) (kmacro-counter-format-start nil))
        (unwind-protect
            (progn
              (let ((out (emacsvox-test--kmacro-output 'kmacro-start-macro)))
                (should defining-kbd-macro)
                (should (string-search "/open-object." out))
                (should (string-search "Recording keyboard macro" out)))
              (let ((out (emacsvox-test--kmacro-output 'kmacro-start-macro)))
                (should-not (string-match-p "/open-object\\|Defining new" out))
                (when (display-graphic-p)
                  (should (string-search "Already defining" out))))
              (let ((out (emacsvox-test--kmacro-output
                          'kmacro-start-macro-or-insert-counter)))
                (should (equal (buffer-string) "0"))
                (should-not (string-match-p "/yank-object\\|Defining" out)))
              (let ((out (emacsvox-test--kmacro-output 'kmacro-end-or-call-macro-repeat)))
                (should-not defining-kbd-macro)
                (should-not (string-match-p "/open-object\\|Calling macro" out)))
              (setq last-kbd-macro "a")
              (let ((out (emacsvox-test--kmacro-output
                          'kmacro-start-macro-or-insert-counter '(4))))
                (should (eq defining-kbd-macro 'append))
                (should (string-search "/open-object." out))
                (should (string-search "Appending to keyboard macro" out))
                (should-not (string-search "Recording keyboard macro" out)))
              (let ((out (emacsvox-test--kmacro-output 'kmacro-end-or-call-macro)))
                (should-not defining-kbd-macro)
                (should (string-search "/close-object." out))
                (should-not (string-search "Calling macro" out))))
          (when defining-kbd-macro (end-kbd-macro)))))))

(ert-deftest emacsvox-kmacro-recording-cues-follow-real-state ()
  "Ending an empty recording may restore a prior macro from the ring."
  (skip-when (or defining-kbd-macro executing-kbd-macro))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((kmacro-ring nil) (last-kbd-macro "a") (kmacro-repeat-no-prefix nil)
            (kmacro-execute-before-append nil)
            (kmacro-counter 0) (kmacro-last-counter nil)
            (kmacro-counter-format "%d") (kmacro-default-counter-format "%d")
            (kmacro-counter-value-start nil) (kmacro-counter-format-start nil))
        (unwind-protect
            (dolist (messages '(t nil))
              (dolist (pair '(("<f3>" "<f4>") ("<f13>" "<f14>") ("C-x (" "C-x )")))
                (let ((emacsvox-speak-messages messages)
                      (kmacro-call-repeat-key (equal (car pair) "<f4>")))
                  (pcase-dolist (`(,key ,cue ,text)
                                 (list (list (car pair) "/open-object." "Recording keyboard macro")
                                       (list (cadr pair) "/close-object." "Empty macro ignored")))
                    (let* ((cmd (key-binding (kbd key)))
                           (out (emacsvox-test--command-output cmd))
                           (wire (car out)))
                      (should (string-search cue wire))
                      (should (= 1 (length (cadr out))))
                      (should (eq messages (and (string-search text wire) t)))
                      (should-not (string-match-p
                                   "/key\\.\\|/yank-object\\.\\|Finished defining\\|Ignore empty" wire))))
                  (should-not defining-kbd-macro)
                  (should (equal (append last-kbd-macro nil) '(?a))))))
          (when defining-kbd-macro (end-kbd-macro)))))))

(ert-deftest emacsvox-kmacro-repeat-announces-one-call ()
  "Run the right macro and give just the command's own cue."
  (skip-when (or defining-kbd-macro executing-kbd-macro))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((last-kbd-macro "b") (kmacro-ring nil)
            (kmacro-call-repeat-key nil) (kmacro-repeat-no-prefix nil))
        (kmacro-push-ring)
        (setq last-kbd-macro "a")
        (let ((out (emacsvox-test--kmacro-output 'kmacro-end-or-call-macro-repeat 2)))
          (should (equal (buffer-string) "aa"))
          (should (string-search "/select-object." out))
          (should-not (string-search "/open-object." out))
          (when (display-graphic-p)
            (should (= 2 (length (split-string out "Calling macro"))))))
        (let ((out (emacsvox-test--kmacro-output 'kmacro-end-or-call-macro '(4))))
          (should (equal (buffer-string) "aab"))
          (should (string-search "/open-object." out)))
        (let ((out (emacsvox-test--kmacro-output 'kmacro-call-ring-2nd-repeat)))
          (should (equal (buffer-string) "aabb"))
          (when (display-graphic-p)
            (should (string-search "second macro" out))))))))

(ert-deftest emacsvox-kmacro-call-macro-runs-once-with-silenced-messages ()
  "Calling a Kmacro invokes the original once with message speech off."
  (let ((calls 0)
        events)
    (should
     (eq
      'result
      (emacsvox--advice-kmacro-call-macro-around
       (lambda (&rest arguments)
         (setq calls (1+ calls))
         (push (list arguments emacsvox-speak-messages) events)
         'result)
       3 t nil "macro")))
    (should (= calls 1))
    (should
     (equal events '(((3 t nil "macro") nil))))))

(ert-deftest emacsvox-kmacro-last-macro-runs-once-with-spoken-messages ()
  "Calling the last macro invokes the original once with message speech on."
  (let ((calls 0)
        events)
    (should
     (eq
      'result
      (emacsvox--advice-kmacro-call-last-kbd-macro-around
       (lambda (&rest arguments)
         (setq calls (1+ calls))
         (push (list arguments emacsvox-speak-messages) events)
         'result)
       2 #'ignore)))
    (should (= calls 1))
    (should
     (equal events `(((2 ,#'ignore) t))))))

(provide 'emacsvox-kmacro-tests)
;;; emacsvox-kmacro-tests.el ends here
