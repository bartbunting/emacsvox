;;; emacsvox-region-tests.el --- Region editing advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated region-editing advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defconst emacsvox-test--region-direct-advice
  '((kill-ring-save :around
     emacsvox--advice-kill-ring-save-around)
    (delete-region :around
     emacsvox--advice-delete-region-around)
    (kill-region :around
     emacsvox--advice-kill-region-around)
    (completion-kill-region :around
     emacsvox--advice-completion-kill-region-around)
    (downcase-region :around
     emacsvox--advice-downcase-region-around)
    (capitalize-region :around
     emacsvox--advice-capitalize-region-around)
    (upcase-region :around
     emacsvox--advice-upcase-region-around))
  "Region-editing commands using individually named native advice.")

(ert-deftest emacsvox-region-advice-is-directly-registered ()
  "Migrated region advice uses native advice directly."
  (dolist (entry emacsvox-test--region-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-region-deletion-calls-original-once ()
  "Interactive deletion counts first, calls once, and preserves its result."
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((ems--interactive-fn-name 'delete-region)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options)
                   (push (list 'submit text
                               (mapcar #'emacsvox-aural-compatibility-action-value
                                       (plist-get options :compatibility-actions)))
                         events)))
                ((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push
                    (list 'message
                          (apply #'format format-string arguments))
                    events))))
        (should
         (eq
          (emacsvox--advice-delete-region-around
           (lambda (beginning end)
             (cl-incf calls)
             (push (list 'original beginning end) events)
             (delete-region beginning end)
             'delete-result)
           (point-min) (point-max))
          'delete-result)))
      (should (= calls 1))
      (should (= (point-min) (point-max)))
      (should
       (equal
        (nreverse events)
        '((original 1 15)
          (message "Deleted region containing 3 lines")
          (submit "Deleted region containing 3 lines" (delete-object))))))))

(ert-deftest emacsvox-kill-region-preserves-optional-argument ()
  "Interactive kill advice passes its optional argument through unchanged."
  (let ((ems--interactive-fn-name 'kill-region)
        (calls 0)
        observed-arguments)
    (cl-letf (((symbol-function 'tts-speak) #'ignore)
              ((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'message) #'ignore)
              ((symbol-function 'count-lines)
               (lambda (beginning end)
                 (should (= beginning 2))
                 (should (= end 7))
                 1)))
      (should
       (eq
        (emacsvox--advice-kill-region-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (setq observed-arguments arguments)
           'kill-result)
         2 7 'region)
        'kill-result)))
    (should (= calls 1))
    (should (equal observed-arguments '(2 7 region)))))

(ert-deftest emacsvox-region-deletion-is-quiet-programmatically ()
  "Programmatic region deletion calls once without feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'tts-speak)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'message)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'count-lines)
               (lambda (&rest _)
                 (setq feedback t)
                 1)))
      (should
       (eq
        (emacsvox--advice-completion-kill-region-around
         (lambda (&rest _)
           (cl-incf calls)
           'completion-result)
         1 2)
        'completion-result)))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-region-kill-ring-results-reach-rules-and-review ()
  "A rule can distinguish saving text from deleting it without saving."
  (require 'emacsvox-test-speech)
  (pcase-dolist
      (`(,key ,rejected ,result ,event)
       '(("M-w" nil copy operation-completed)
         ("M-w" t copy-declined operation-failed)
         ("C-w" nil cut object-changed)
         ("C-w" t cut-declined object-changed)))
    (ert-info ((symbol-name result))
      (with-temp-buffer
        (let* ((transient-mark-mode t) (select-active-regions nil)
               (interprogram-cut-function nil) (interprogram-paste-function nil)
               (kill-ring (list "one")) (kill-ring-yank-pointer kill-ring)
               (kill-do-not-save-duplicates t) (last-command 'ignore)
               (kill-transform-function (and rejected #'ignore))
               (emacsvox-speak-messages nil))
          (insert "one")
          (push-mark (point-min) t t)
          (let* ((output (emacsvox-test--command-output (key-binding (kbd key))))
                 (wire (car output)) (plans (cadr output)))
            (should (= 1 (length plans)))
            (let* ((plan (car plans))
                   (facts (emacsvox-aural-concrete-plan-facts plan))
                   (context (emacsvox-aural-concrete-plan-context plan))
                   (rule (emacsvox-aural-compile-rule
                          (list :id 'copy-result
                                :match (list :kill-ring-result result :event event)
                                :render '(:content (:voice bolden)))
                          'user)))
              (should (emacsvox-aural-rule-matches-p
                       rule (emacsvox-aural-normalize-input facts context)))
              (should (string-search (format ":kill-ring-result %s" result)
                                     (nth 2 output)))
              (should (equal (plist-get context :occasion)
                             (if (equal key "C-w") 'edit 'state-change)))
              (if (equal key "C-w")
                  (progn
                    (should (eq (plist-get facts :edit-operation) 'deletion))
                    (should (string-match-p "^t [0-9]" wire))
                    (should (string-search "delete-object" wire)))
                (should-not (string-match-p "^t [0-9]" wire))
                (unless rejected
                  (should (string-search "mark-object" wire))
                  (should (string-search "1 line copied" wire)))))))))))

(ert-deftest emacsvox-region-filter-can-refuse-copies-and-cuts ()
  "A declined cut deletes text without putting it on the kill ring."
  (require 'emacsvox-test-speech)
  (dolist (case '(("M-w" nil "one" "Nothing copied")
                  ("M-w" nil "one\ntwo\n" "Nothing copied")
                  ("C-w" nil "one" "Deleted 1 line. Not copied")
                  ("C-w" nil "one\ntwo\n" "Deleted 2 lines. Not copied")
                  ("C-w" t "one\ntwo\n" "Read only. Nothing copied")))
    (dolist (messages '(nil t))
      (ert-info ((format "%S with message speech %s" case messages))
        (with-temp-buffer
          (insert (nth 2 case))
          (let* ((transient-mark-mode t) (select-active-regions nil)
                 (kill-ring (list "Older")) (kill-ring-yank-pointer kill-ring)
                 (buffer-read-only (cadr case)) (kill-read-only-ok t)
                 (emacsvox-speak-messages messages) (emacsvox-last-message nil)
                 (interprogram-cut-function nil) (interprogram-paste-function nil)
                 (last-command 'ignore) (calls 0)
                 (kill-transform-function (lambda (_text) (cl-incf calls) nil))
                 (removed (string-prefix-p "Deleted" (nth 3 case))))
            (push-mark (point-min) t t)
            (let* ((command (key-binding (kbd (car case))))
                   (out (emacsvox-test--command-output command))
                   (wire (car out)) (plans (cadr out)))
              (should (= calls 1))
              (should (equal kill-ring '("Older")))
              (should (equal (buffer-string) (if removed "" (nth 2 case))))
              (let ((start 0))
                (dolist (part (split-string (nth 3 case) "\\. "))
                  (setq start (+ (should (string-search part wire start)) (length part)))))
              (should-not (string-search "copied to kill ring" wire))
              (should-not (string-search "mark-object" wire))
              (should (eq (not (string-search "delete-object" wire)) (not removed)))
              (should (= (length plans) 1))
              (should (eq (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                      :edit-operation)
                          (and removed 'deletion)))
              (when removed
                (let ((kill-transform-function nil))
                  (yank)
                  (should (equal (buffer-string) "Older")))))))))))

(ert-deftest emacsvox-region-kill-and-copy-use-main-speech ()
  "Kill and copy replace main speech once without notification duplicates."
  (dolist (command '(kill-region kill-ring-save))
    (with-temp-buffer
      (insert "one\ntwo\nthree\n")
      (goto-char (point-min))
      (set-mark (point-max))
      (let ((ems--interactive-fn-name command)
            (emacsvox-speak-messages t)
            (kill-ring nil)
            (interprogram-cut-function nil)
            (select-active-regions nil)
            spoken notifications displayed policies)
        (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'tts--speak)
                   (lambda (text)
                     (should emacsvox-aural-submission-controls-interruption)
                     (push text spoken)
                     (push (list emacsvox-aural-submission-lane
                                 emacsvox-aural-submission-delivery-policy
                                 emacsvox-aural-submission-replacement-key
                                 emacsvox-aural-submission-interruption-policy)
                           policies)))
                  ((symbol-function 'tts-notify)
                   (lambda (&rest args) (push args notifications)))
                  ((symbol-function 'message)
                   (lambda (format-string &rest arguments)
                     (setq displayed (apply #'format format-string arguments))
                     (when emacsvox-speak-messages
                       (tts-notify displayed)))))
          (funcall-interactively command (point-min) (point-max)))
        (should (equal spoken
                       (list (if (eq command 'kill-region)
                                 "Killed region containing 3 lines"
                               "region containing 3 lines copied to kill ring "))))
        (should (equal displayed (car spoken)))
        (should-not notifications)
        (should (equal policies '((main replaceable speaker lane))))
        (should (equal (car kill-ring) "one\ntwo\nthree\n"))
        (should (equal (buffer-string)
                       (if (eq command 'kill-region) "" "one\ntwo\nthree\n")))))))

(ert-deftest emacsvox-copy-stops-before-visual-feedback ()
  "Copy interrupts immediately, skips blinking and silences copy messages."
  (let ((ems--interactive-fn-name 'kill-ring-save)
        (emacsvox-speak-messages t)
        (copy-region-blink-delay 1)
        (interprogram-cut-function nil) (interprogram-paste-function nil)
        (kill-ring nil) (kill-ring-yank-pointer nil)
        events)
    (cl-letf (((symbol-function 'tts-stop)
               (lambda (&optional all)
                 (should-not all)
                 (push 'stop events))))
      (should
       (eq (emacsvox--advice-kill-ring-save-around
            (lambda (&rest args)
              (should (equal args '(1 8 region)))
              (should-not emacsvox-speak-messages)
              (should (zerop copy-region-blink-delay))
              (push 'copy-and-visual-feedback events)
              (kill-new "sample")
              'copied)
            1 8 'region)
           'copied)))
    (should (equal (nreverse events) '(stop copy-and-visual-feedback)))
    (should emacsvox-speak-messages)
    (should (= copy-region-blink-delay 1))))

(ert-deftest emacsvox-copy-programmatic-call-does-not-interrupt ()
  "Programmatic copying preserves message speech and does not stop audio."
  (let ((ems--interactive-fn-name nil)
        (emacsvox-speak-messages t))
    (cl-letf (((symbol-function 'tts-stop)
               (lambda (&rest _) (ert-fail "Unexpected interruption"))))
      (should
       (eq (emacsvox--advice-kill-ring-save-around
            (lambda (&rest _)
              (should emacsvox-speak-messages)
              'copied)
            1 8)
           'copied)))))

(ert-deftest emacsvox-copy-graphical-feedback-stops-first ()
  "Visible and off-screen copy feedback cannot delay or duplicate speech."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (offscreen '(nil t))
      (with-temp-buffer
        (dotimes (_ (if offscreen 200 3)) (insert "sample line\n"))
        (goto-char (point-min))
        (set-mark (point-max))
        (set-window-buffer (selected-window) (current-buffer))
        (set-window-start (selected-window) (point-min))
        (redisplay t)
        (should (eq (not (pos-visible-in-window-p (mark))) offscreen))
        (let ((emacsvox-speak-messages t)
              (emacsvox-last-message nil)
              (kill-ring nil) (kill-ring-yank-pointer nil)
              (interprogram-cut-function nil)
              (select-active-regions nil)
              (transient-mark-mode nil)
              (copy-region-blink-predicate #'always)
              (copy-region-blink-delay 1)
              started count-time events notifications)
          (let ((probe (lambda (original &rest args)
                         (should-not emacsvox-speak-messages)
                         (push 'visual-feedback events)
                         (apply original args))))
            (advice-add 'indicate-copied-region :around probe)
            (unwind-protect
                (cl-letf (((symbol-function 'tts-stop)
                           (lambda (&rest _) (push 'stop events)))
			  ((symbol-function 'emacsvox-icon) #'ignore)
			  ((symbol-function 'tts-notify)
			   (lambda (&rest args) (push args notifications)))
			  ((symbol-function 'emacsvox-aural--submit-content)
			   (lambda (_text _actions)
                             (setq count-time (float-time))
                             (push 'count events) nil)))
		  (setq started (float-time))
                  (call-interactively #'kill-ring-save))
              (advice-remove 'indicate-copied-region probe)))
          (should-not notifications)
          (should (= copy-region-blink-delay 1))
          (let ((emacsvox-speak-messages nil))
            (message "Copy feedback (%s): %.1f ms"
                     (if offscreen "off-screen" "visible")
                     (* 1000 (- count-time started))))
          (should (< (- count-time started) 0.5))
          (should (equal (nreverse events)
                         '(stop visual-feedback count))))))))

(ert-deftest emacsvox-copy-graphical-marked-sample-stays-protected-in-messages ()
  "Review the off-screen end of a selection after M-w in either direction."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (dolist (backwards '(nil t))
      (dolist (kind '(public overlay property folded))
        (ert-info ((format "Off-screen sample %S, backwards %S" kind backwards))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (let* ((kill-ring nil) (kill-ring-yank-pointer nil)
                   (last-command nil) (transient-mark-mode t)
                   (interprogram-paste-function nil) (interprogram-cut-function nil)
                   (select-active-regions nil) (message-log-max 1000)
                   (sample (format "Before HiddenWord After %s" kind))
                   (lines (make-string 200 ?\n)))
              (insert (if backwards (concat sample lines) (concat lines sample)))
              (goto-char 1)
              (search-forward "HiddenWord")
              (let ((start (match-beginning 0)))
                (pcase kind
                  ('overlay (overlay-put (make-overlay start (point)) 'secret ?*))
                  ('property (put-text-property start (point) 'secret ?*))
                  ('folded (overlay-put (make-overlay start (point)) 'invisible t))))
              (goto-char (if backwards (point-max) (point-min)))
              (push-mark (if backwards (point-min) (point-max)) t t)
              (recenter)
              (redisplay t)
              (should-not (pos-visible-in-window-p (mark)))
              (emacsvox-test--command-output (key-binding (kbd "M-w")))
              (should (equal (car kill-ring) (buffer-string)))
              (with-current-buffer (messages-buffer)
                (save-excursion
                  (goto-char (point-max))
                  (should (search-backward sample nil t))
                  (let* ((output (emacsvox-test--command-output 'emacsvox-speak-line))
                         (wire (car output)))
                    (should (string-search "Before" wire))
                    (should (string-search "After" wire))
                    (if (memq kind '(public folded))
                        (should (string-search "HiddenWord" wire))
                      (dolist (text (cons wire (cddr output)))
                        (should-not (string-search "HiddenWord" text))))))))))))))

(defvar kill-region-dwim)

(ert-deftest emacsvox-region-kill-without-a-region-follows-the-word-option ()
  "An absent or stale mark must not prevent or misreport a word kill."
  (skip-unless (boundp 'kill-region-dwim))
  (dolist (kind '(emacs-word unix-word))
    (dolist (old-mark '(nil 1))
      (with-temp-buffer
        (insert "alpha\nbeta\nlime-juice")
        (when old-mark (set-mark old-mark))
        (let ((transient-mark-mode t) (mark-active nil)
              (last-command nil) (this-command 'kill-region)
              (kill-region-dwim kind)
              (kill-ring nil) (interprogram-cut-function nil)
              (expected (if (eq kind 'emacs-word) "juice" "lime-juice"))
              events)
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts--speak)
                     (lambda (text)
                       (push (list text
                                   (plist-get emacsvox-aural-submission-facts
                                              :edit-operation)
                                   emacsvox-aural-submission-occasion)
                             events))))
            (call-interactively 'kill-region))
          (should (equal (buffer-string)
                         (if (eq kind 'emacs-word) "alpha\nbeta\nlime-" "alpha\nbeta\n")))
          (should (equal (car kill-ring) expected))
          (should (equal events (list (list expected 'deletion 'edit)))))))))

(ert-deftest emacsvox-region-deletion-distinguishes-deleting-killing-and-copying ()
  "Confirm the actual change once, and never announce a deletion after a copy."
  (dolist (action '(read-only empty delete kill))
    (with-temp-buffer
      (insert "one\ntwo\n")
      (goto-char (point-min))
      (set-mark (if (eq action 'empty) (point-min) (point-max)))
      (let ((kill-read-only-ok t)
            (buffer-read-only (eq action 'read-only))
            (emacsvox-speak-messages nil)
            (transient-mark-mode t)
            (kill-ring nil) (last-command nil)
            (interprogram-cut-function nil)
            (interprogram-paste-function nil) events)
        (cl-letf (((symbol-function 'emacsvox-icon)
                   (lambda (icon) (push icon events)))
                  ((symbol-function 'tts--speak)
                   (lambda (text)
                     (push (list text
                                 (plist-get emacsvox-aural-submission-facts
                                            :edit-operation)
                                 emacsvox-aural-submission-occasion)
                           events))))
          (call-interactively (if (eq action 'delete) 'delete-region 'kill-region)))
        (should (equal (buffer-string)
                       (if (memq action '(kill delete)) "" "one\ntwo\n")))
        (when (memq action '(read-only kill))
          (should (equal (car kill-ring) "one\ntwo\n")))
        (when (eq action 'delete) (should-not kill-ring))
        (should (equal events
                       (pcase action
                         ('kill '(("Killed region containing 2 lines" deletion edit)))
                         ('delete '(("Deleted region containing 2 lines" deletion edit)))
                         (_ nil))))))))

(ert-deftest emacsvox-region-case-counts-the-original-selection ()
  "An expanding conversion reports the input lines and one editing operation."
  (dolist (test '((upcase-region upcase-dwim "ßßßß\na\nb\nc" "SSSSSSSS\nA\nB\nC"
                                uppercase "Upcased")
                  (downcase-region downcase-dwim "A\nB\nC\nD" "a\nb\nc\nd"
                                   lowercase "Downcased")
                  (capitalize-region capitalize-dwim "abc\nd\ne\nf" "Abc\nD\nE\nF"
                                     capitalize "Capitalized")))
    (pcase-let ((`(,region ,dwim ,input ,output ,operation ,action) test))
      (dolist (command (list region dwim))
        (with-temp-buffer
          (insert input)
          (let ((transient-mark-mode t) events)
            (cl-letf (((symbol-function 'tts--speak)
                       (lambda (text)
                         (push (list text emacsvox-aural-submission-occasion
                                     (plist-get emacsvox-aural-submission-facts
                                                :edit-operation))
                               events))))
              (if (eq command region)
                  (progn
                    (set-marker (mark-marker) nil)
                    (funcall-interactively command 1 (point-max)))
                (set-mark 1)
                (activate-mark)
                (call-interactively command))
              (should (equal (buffer-string) output))
              (should (equal events (list (list (concat action " 4 selected lines")
                                                'edit operation))))
              (setq events nil)
              (funcall-interactively region 1 (point-max))
              (should (equal events '(("No change" state-change nil))))
              (setq events nil)
              (funcall region 1 (point-max))
              (should-not events))))))))

(ert-deftest emacsvox-region-case-dwim-delegates-word-feedback ()
  "Without a selection the case commands review the word they changed."
  (dolist (test '((upcase-dwim uppercase "XYZ")
                  (downcase-dwim lowercase "xyz")
                  (capitalize-dwim capitalize "Xyz")))
    (with-temp-buffer
      (insert "abc xYz")
      (let ((transient-mark-mode t) (current-prefix-arg -1) speech edits)
        (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                   (lambda (operation) (push operation edits)))
                  ((symbol-function 'tts--speak)
                   (lambda (text) (push text speech))))
          (call-interactively (car test)))
        (should (equal (buffer-string) (concat "abc " (nth 2 test))))
        (should (equal edits (list (cadr test))))
        (should (equal speech (list (nth 2 test))))))))

(provide 'emacsvox-region-tests)
;;; emacsvox-region-tests.el ends here
