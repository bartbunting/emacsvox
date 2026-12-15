;;; emacsvox-mark-tests.el --- Mark advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated mark advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defconst emacsvox-test--mark-direct-advice
  '((push-mark :around emacsvox--advice-push-mark-around)
    (set-mark-command :after
     emacsvox--advice-set-mark-command-after)
    (push-mark-command :after emacsvox--advice-push-mark-command-after)
    (pop-to-mark-command :after
     emacsvox--advice-pop-to-mark-command-after)
    (pop-global-mark :after
     emacsvox--advice-pop-global-mark-after)
    (mark-defun :after emacsvox--advice-mark-defun-after)
    (mark-whole-buffer :after
     emacsvox--advice-mark-whole-buffer-after)
    (mark-paragraph :after
     emacsvox--advice-mark-paragraph-after)
    (mark-page :after emacsvox--advice-mark-page-after)
    (mark-word :after emacsvox--advice-mark-word-after)
    (mark-sexp :after emacsvox--advice-mark-sexp-after)
    (mark-end-of-sentence :after
     emacsvox--advice-mark-end-of-sentence-after))
  "Mark commands using individually named native advice.")

(ert-deftest emacsvox-mark-advice-is-directly-registered ()
  "Migrated mark advice uses native advice directly."
  (dolist (entry emacsvox-test--mark-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-push-mark-remains-silenced ()
  "Push-mark calls its original once with messages silenced."
  (let ((emacsvox-speak-messages t)
        (inhibit-message nil)
        (calls 0)
        observed-state)
    (should
     (eq
      (emacsvox--advice-push-mark-around
       (lambda (&rest arguments)
         (cl-incf calls)
         (setq observed-state
               (list arguments emacsvox-speak-messages inhibit-message))
         'push-result)
       4 t nil)
      'push-result))
    (should (= calls 1))
    (should (equal observed-state '((4 t nil) nil t)))
    (should emacsvox-speak-messages)
    (should-not inhibit-message)))

(ert-deftest emacsvox-mark-ring-feedback-tracks-activation-and-movement ()
  "Repeat the native mark command, then jump through the local ring."
  (dolist (command '(set-mark-command push-mark-command))
    (with-temp-buffer
      (insert "first\nsecond\nthird")
      (goto-char 2)
      (let ((last-command nil) (transient-mark-mode t)
            (global-mark-ring nil) (mark-ring nil) (set-mark-command-repeat-pop t)
            (emacsvox-show-point nil) (emacsvox-show-point-presentation 'voice)
            (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
            (submit (symbol-function 'emacsvox-aural-submit))
            reports)
        (cl-letf (((symbol-function 'tts--speak) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest args) (car (push (apply submit args) reports)))))
          (cl-labels
              ((check
                (cmd arg expected event occasion cue)
                (let ((this-command cmd) (current-prefix-arg arg))
                  (setq reports nil)
                  (call-interactively cmd)
                  (setq last-command this-command)
                  (should (length= reports 1))
                  (let* ((report (car reports))
                         (text (emacsvox-aural-submission-content report))
                         (context (emacsvox-aural-submission-context report)))
                    (should (equal text expected))
                    (should (eq 'core (plist-get context :module)))
                    (should (eq occasion (plist-get context :occasion)))
                    (should (memq event (plist-get (emacsvox-aural-submission-facts report) :events)))
                    (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                                           (emacsvox-aural-submission-compatibility-actions report))
                                   (list cue)))
                    (should (memq 'point-located
                                  (plist-get (get-text-property (current-column)
                                                                emacsvox-aural-facts-property text)
                                             :events)))))))
            (check command nil "first" 'state-changed 'state-change 'mark-object)
            (should (region-active-p))
            (when (eq command 'set-mark-command)
              (check command nil "first" 'selection-cleared 'state-change 'deselect-object)
              (should-not (region-active-p))
              (check command nil "first" 'state-changed 'state-change 'mark-object)
              (should (region-active-p)))
            (goto-char 8)
            (check 'set-mark-command '(16) "second" 'state-changed 'state-change 'mark-object)
            (goto-char 16)
            (check 'set-mark-command '(4) "second" 'focus-entered 'navigation 'mark-object)
            (should-not (region-active-p))
            (check 'set-mark-command nil "first" 'focus-entered 'navigation 'mark-object)
            (check 'pop-to-mark-command nil "second" 'focus-entered 'navigation 'mark-object)
            (should-not emacsvox-show-point)
            (setq reports nil)
            (pop-to-mark-command)
            (should-not reports)))))))

(ert-deftest emacsvox-global-mark-feedback-identifies-repeated-destinations ()
  "Direct and delegated global jumps name the target even on identical lines."
  (save-window-excursion
    (let* ((one (generate-new-buffer "mark first"))
           (two (generate-new-buffer "mark second"))
           (set-mark-command-repeat-pop t) (last-command nil)
           (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
           (tts-speaker-process (make-pipe-process :name "mark-main" :noquery t))
           (tts-notify-process (make-pipe-process :name "mark-name" :noquery t))
           (tts-program "log-null") (tts-quiet nil)
           (submit (symbol-function 'emacsvox-aural-submit))
           reports packets)
      (unwind-protect
          (let ((global-mark-ring
                 (mapcar (lambda (buffer)
                           (with-current-buffer buffer
                             (insert "before\nshared row\n")
                             (copy-marker 10)))
                         (list one two))))
            (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (&rest args) (car (push (apply submit args) reports))))
                      ((symbol-function 'tts--protocol-queue-text)
                       (lambda (text &rest _) (push (cons tts-speaker-process text) packets))))
              (dolist (target (list one two one))
                (let ((this-command (if last-command 'set-mark-command 'pop-global-mark))
                      (current-prefix-arg nil))
                  (setq reports nil packets nil)
                  (call-interactively this-command)
                  (setq last-command this-command)
                  (should (eq this-command 'pop-global-mark))
                  (should (eq (current-buffer) target))
                  (should (= (point) 10))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                  (emacsvox-aural-flush-pending-deliveries tts-notify-process)
                  (should (equal (mapcar #'emacsvox-aural-submission-content reports)
                                 (list (buffer-name target) "shared row")))
                  (should (equal (mapcar #'emacsvox-aural-submission-lane reports)
                                 '(notification main)))
                  (dolist (report reports)
                    (let ((context (emacsvox-aural-submission-context report)))
                      (should (eq (plist-get context :module) 'core))
                      (should (eq (plist-get context :occasion) 'navigation))))
                  (should (eq (plist-get (emacsvox-aural-submission-facts (car reports)) :role)
                              'buffer-entry))
                  (should (memq 'focus-entered
                                (plist-get (emacsvox-aural-submission-facts (cadr reports)) :events)))
                  (should (equal (cdr (assq tts-notify-process packets)) (buffer-name target)))
                  (should (equal (mapconcat #'cdr
                                            (seq-filter (lambda (entry)
                                                          (eq (car entry) tts-speaker-process))
                                                        (reverse packets)))
                                 "shared row"))))))
        (delete-process tts-speaker-process)
        (delete-process tts-notify-process)
        (kill-buffer one)
        (kill-buffer two)))))

(ert-deftest emacsvox-marked-lines-feedback-is-target-aware ()
  "Only the matching object-mark command reports its marked line count."
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (goto-char 1)
    (set-mark 9)
    (let ((ems--interactive-fn-name 'mark-paragraph)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push
                    (list 'message
                          (apply #'format format-string arguments))
                    events))))
        (emacsvox--advice-mark-defun-after)
        (emacsvox--advice-mark-paragraph-after))
      (should
       (equal
        (nreverse events)
        '((icon mark-object)
          (message "Marked paragraph containing 2 lines")))))))

(ert-deftest emacsvox-mark-word-announces-post-command-range ()
  "Interactive word marking reports the text between point and mark."
  (with-temp-buffer
    (insert "hello")
    (goto-char 1)
    (set-mark 6)
    (let ((ems--interactive-fn-name 'mark-word)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push
                    (list 'message
                          (apply #'format format-string arguments))
                    events))))
        (emacsvox--advice-mark-word-after))
      (should
       (equal
        (nreverse events)
        '((icon mark-object) (message "Word hello marked")))))))

(ert-deftest emacsvox-mark-sexp-announces-character-count ()
  "A single-line marked S-expression reports its character count."
  (with-temp-buffer
    (insert "abc")
    (goto-char 1)
    (set-mark 4)
    (let ((ems--interactive-fn-name 'mark-sexp)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'message)
                 (lambda (text &rest _)
                   (push (list 'message text) events))))
        (emacsvox--advice-mark-sexp-after))
      (should
       (equal
        (nreverse events)
        '((icon mark-object)
          (message "marked S expression containing 3 characters")))))))

(ert-deftest emacsvox-mark-word-preserves-effective-visibility-in-both-directions ()
  "Marking a range should never copy folded text into the echo area."
  (require 'org)
  (dolist (prefix '(3 -3))
    (dolist (kind '(overlay text visible))
      (with-temp-buffer
        (let ((org-mode-hook nil)) (org-mode))
        (insert "First folded Last")
        (setq-local buffer-invisibility-spec '(example))
        (if (eq kind 'overlay)
            (overlay-put (make-overlay 7 13) 'invisible 'example)
          (put-text-property 7 13 'invisible (if (eq kind 'visible) 'other 'example)))
        (goto-char (if (> prefix 0) (point-min) (point-max)))
        (let ((current-prefix-arg prefix) (last-command nil) reports)
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (unless inhibit-message
                         (push (apply #'format format-string args) reports)))))
            (call-interactively 'mark-word))
          (should (= (region-beginning) (point-min)))
          (should (= (region-end) (point-max)))
          (should (equal (car reports)
                         (if (eq kind 'visible)
                             "Word First folded Last marked"
                           "Word First  Last marked"))))))))

(ert-deftest emacsvox-mark-word-distinguishes-hidden-and-empty-selections ()
  "An empty mark should not sound like a successfully marked hidden word."
  (dolist (position '(1 6))
    (with-temp-buffer
      (insert (propertize "alpha" 'invisible t))
      (goto-char position)
      (let ((last-command nil) events)
        (cl-letf (((symbol-function 'emacsvox-icon)
                   (lambda (icon) (push icon events)))
                  ((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (unless inhibit-message
                       (push (apply #'format format-string args) events)))))
          (call-interactively 'mark-word))
        (should (equal (nreverse events)
                       (if (= position 1)
                           '(mark-object "Marked hidden text")
                         '("No word marked"))))))))

(ert-deftest emacsvox-mark-repeated-activation-interrupts-obsolete-lines ()
  "Changing the selection should keep only the last pending line."
  (with-temp-buffer
    (insert "current row")
    (goto-char 1)
    (let* ((last-command nil) (this-command 'set-mark-command)
           (current-prefix-arg nil) (global-mark-ring nil) (transient-mark-mode t)
           (emacsvox-show-point-presentation 'none)
           (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
           (tts-speaker-process (make-pipe-process :name "mark-main" :noquery t))
           (tts-notify-process (make-pipe-process :name "mark-name" :noquery t))
           (tts-program "log-null") (tts-quiet nil) (tts-stop-immediately nil)
           (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
           writes)
      (unwind-protect
          (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                    ((symbol-function 'process-send-string)
                     (lambda (proc packet)
                       (when (eq proc tts-speaker-process) (push packet writes)))))
            (emacsvox-aural-submit "obsolete navigation" :occasion 'navigation)
            (setq writes nil)
            (dotimes (_ 3)
              (call-interactively #'set-mark-command)
              (setq last-command this-command))
            (should (region-active-p))
            (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
            (should-not (string-search "obsolete navigation" (apply #'concat writes)))
            (should (member "s\n" writes))
            (should (= 1 (cl-count-if (lambda (packet) (string-search "current row" packet))
                                      writes))))
        (emacsvox-aural-cancel-pending-deliveries tts-speaker-process)
        (delete-process tts-speaker-process)
        (delete-process tts-notify-process)))))

(provide 'emacsvox-mark-tests)
;;; emacsvox-mark-tests.el ends here
