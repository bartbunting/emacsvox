;;; emacsvox-file-tests.el --- File operation advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated file operation advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defconst emacsvox-test--file-direct-advice
  '((byte-compile-file :around
     emacsvox--advice-byte-compile-file-around)
    (not-modified :after emacsvox--advice-not-modified-after)
    (save-buffer :around emacsvox--advice-save-buffer-around)
    (save-some-buffers :around emacsvox--advice-save-some-buffers-around)
    (find-file :after emacsvox--advice-find-file-after)
    (revert-buffer-quick :around
     emacsvox--advice-revert-buffer-quick-around)
    (ask-user-about-lock :around
     emacsvox--advice-ask-user-about-lock-around))
  "File functions using individually defined native advice.")

(ert-deftest emacsvox-file-advice-is-directly-registered ()
  "Migrated file advice uses native advice directly."
  (dolist (entry emacsvox-test--file-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-byte-compile-advice-calls-original-once ()
  "Interactive compilation is silenced, announced, and called exactly once."
  (let ((ems--interactive-fn-name 'byte-compile-file)
        (emacsvox-speak-messages t)
        (inhibit-message nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest _) (push (list 'speak text) events))))
      (should
       (eq
        (emacsvox--advice-byte-compile-file-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list 'original arguments
                  emacsvox-speak-messages inhibit-message)
            events)
           'compile-result)
         "example.el" 'load)
        'compile-result)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((speak "Byte compiling")
        (original ("example.el" load) nil t)
        (speak "Byte compiled and loaded"))))
    (should emacsvox-speak-messages)
    (should-not inhibit-message)))

(ert-deftest emacsvox-byte-compile-advice-is-quiet-programmatically ()
  "Programmatic compilation calls once without speech feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (setq feedback t)))
              ((symbol-function 'emacsvox-icon)
               (lambda (&rest _) (setq feedback t))))
      (should
       (eq
        (emacsvox--advice-byte-compile-file-around
         (lambda (&rest _)
           (cl-incf calls)
           'compile-result)
         "example.el")
        'compile-result)))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-not-modified-feedback-reflects-argument ()
  "The modified-state icon reflects `not-modified's optional argument."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (let ((ems--interactive-fn-name 'not-modified))
        (emacsvox--advice-not-modified-after nil))
      (let ((ems--interactive-fn-name 'not-modified))
        (emacsvox--advice-not-modified-after t)))
    (should (equal (nreverse events)
                   '(unmodified-object modified-object)))))

(ert-deftest emacsvox-file-visit-feedback-is-target-aware ()
  "Visiting and reverting announce only the matching interactive command."
  (let ((ems--interactive-fn-name 'find-file)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events))))
      (should (emacsvox--advice-revert-buffer-quick-around (lambda () t)))
      (emacsvox--advice-find-file-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) mode-line)))))

(ert-deftest emacsvox-lock-question-advice-calls-original-once ()
  "An interactive lock question preserves call order, arguments, and result."
  (let ((ems--interactive-fn-name 'ask-user-about-lock)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should-not
       (emacsvox--advice-ask-user-about-lock-around
        (lambda (&rest arguments)
          (cl-incf calls)
          (push (list 'original arguments) events)
          nil)
        "example.el" "other-user")))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((icon ask-short-question)
        (original ("example.el" "other-user"))
        (icon n-answer))))))

(ert-deftest emacsvox-lock-question-advice-is-quiet-programmatically ()
  "A programmatic lock question calls once without auditory feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (&rest _) (setq feedback t))))
      (should
       (eq
        (emacsvox--advice-ask-user-about-lock-around
         (lambda (&rest _)
           (cl-incf calls)
           'lock-result)
         "example.el" "other-user")
        'lock-result)))
    (should (= calls 1))
    (should-not feedback)))

(defvar emacsvox-test--byte-loaded nil)

(ert-deftest emacsvox-byte-compile-feedback-reflects-real-output ()
  "Distinguish a load, compilation, skipped file and a syntax error."
  (require 'bytecomp)
  (save-window-excursion
    (dolist (case '((nil valid t "Byte compiled" operation-completed task-done)
                    ((4) valid t "Byte compiled and loaded" operation-completed task-done)
                    (nil skipped no-byte-compile "Byte compilation skipped" activity-ended nil)
                    (nil invalid nil "Byte compilation failed" operation-failed warn-user)))
      (pcase-let* ((`(,prefix ,kind ,value ,status ,event ,cue) case)
                   (file (make-temp-file
                          "test-byte" nil ".el"
                          (pcase kind
                            ('skipped ";;; -*- no-byte-compile: t; -*-\n")
                            ('invalid ";;; -*- lexical-binding: t; -*-\n(unclosed\n")
                            (_ (concat ";;; -*- lexical-binding: t; -*-\n"
                                       "(defvar emacsvox-test--byte-loaded)\n"
                                       "(setq emacsvox-test--byte-loaded t)\n")))))
                   (target (byte-compile-dest-file file))
                   (log (generate-new-buffer-name " *Test Byte Compiler*"))
                   (emacsvox-test--byte-loaded nil)
                   (this-command 'byte-compile-file) (current-prefix-arg prefix)
                   (emacsvox-use-icons nil) (byte-compile-log-buffer log)
                   (submit (symbol-function 'emacsvox-aural-submit))
                   (reports nil))
        (unwind-protect
            (ert-info ((format "%S" case))
              (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) file))
                        ((symbol-function 'tts--speak) #'ignore)
                        ((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest args)
                           (let ((facts (plist-get args :facts)))
                             (push (list text (plist-get args :module)
                                         (plist-get args :occasion)
                                         (plist-get facts :code-operation-kind)
                                         (plist-get facts :events)
                                         (mapcar #'emacsvox-aural-compatibility-action-value
                                                 (plist-get args :compatibility-actions)))
                                   reports))
                           (apply submit text args))))
                (should (eq (call-interactively this-command) value)))
              (should (eq (file-exists-p target) (eq kind 'valid)))
              (should (eq emacsvox-test--byte-loaded (and prefix t)))
              (should (equal (nreverse reports)
                             `(("Byte compiling" core state-change byte-compile-file
                                (operation-started) nil)
                               (,status core state-change byte-compile-file
                                (,event) ,(and cue (list cue)))))))
          (when (get-buffer log) (kill-buffer log))
          (when (file-exists-p target) (delete-file target))
          (delete-file file))))))

(ert-deftest emacsvox-save-feedback-requires-a-completed-save ()
  "Check real writes and the resulting cue, including an unchanged buffer."
  (let ((make-backup-files nil) (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
        (submit (symbol-function 'emacsvox-aural-submit-actions)))
    (dolist (case '(changed unchanged missing indirect failed post-edit internal))
      (let* ((path (make-temp-file "save-check" nil ".txt" "original\n"))
             (base (find-file-noselect path))
             (written (not (memq case '(unchanged failed))))
             (feedback (and written (not (eq case 'internal))))
             (this-command 'save-buffer) (current-prefix-arg (and (eq case 'changed) '(4)))
             reports legacy)
        (unwind-protect
            (ert-info ((symbol-name case))
              (with-current-buffer base
                (when (eq case 'missing) (delete-file path))
                (unless (memq case '(unchanged missing)) (insert "new "))
                (when (eq case 'failed)
                  (setq-local write-contents-functions (list (lambda () (user-error "No write")))))
                (when (eq case 'post-edit)
                  (setq-local after-save-hook (list (lambda () (insert "after ")))))
                (let ((hooks (copy-sequence after-save-hook))
                      (local (local-variable-p 'after-save-hook)))
                  (with-current-buffer
                      (if (eq case 'indirect)
                          (make-indirect-buffer base (generate-new-buffer-name "indirect-save") t)
                        base)
                    (cl-letf (((symbol-function 'emacsvox-icon)
                               (lambda (icon) (when (eq icon 'save-object) (push icon legacy))))
                              ((symbol-function 'emacsvox-aural-submit-actions)
                               (lambda (&rest args) (car (push (apply submit args) reports)))))
                      (pcase case
                        ('internal (save-buffer))
                        ('failed (should-error (call-interactively this-command) :type 'user-error))
                        (_ (call-interactively this-command)))))
                  (should (equal hooks after-save-hook))
                  (should (eq local (local-variable-p 'after-save-hook))))
                (should (eq (buffer-modified-p) (and (memq case '(failed post-edit)) t))))
              (should (equal (with-temp-buffer (insert-file-contents path) (buffer-string))
                             (if (memq case '(failed missing unchanged)) "original\n" "new original\n")))
              (should-not legacy)
              (should (= (length reports) (if feedback 1 0)))
              (when feedback
                (let ((report (car reports)))
                  (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                                         (emacsvox-aural-submission-compatibility-actions report))
                                 '(save-object)))
                  (should (eq (plist-get (emacsvox-aural-submission-context report) :module) 'core))
                  (should (eq (plist-get (emacsvox-aural-submission-context report) :occasion)
                              'state-change))
                  (should (equal (plist-get (emacsvox-aural-submission-facts report) :events)
                                 '(operation-completed))))))
          (when (buffer-live-p base)
            (with-current-buffer base (set-buffer-modified-p nil) (kill-buffer base)))
          (when (file-exists-p path) (delete-file path)))))))

(ert-deftest emacsvox-save-graphical-batch-confirms-only-actual-writes ()
  "Answer the real save questions and check for one success per command."
  (skip-unless (display-graphic-p))
  (let ((save-some-buffers-functions nil)
        (make-backup-files nil) (use-dialog-box nil) (y-or-n-p-use-read-key t)
        (emacsvox-use-icons nil) (emacsvox-speak-messages nil))
    (dolist (case '(none refuse accept mixed prefix automatic))
      (let* ((paths (list (make-temp-file "save-one" nil ".txt" "old\n")
                          (make-temp-file "save-two" nil ".txt" "old\n")))
             (buffers (mapcar #'find-file-noselect paths))
             (save-some-buffers-default-predicate (lambda () (memq (current-buffer) buffers)))
             (current-prefix-arg (and (eq case 'prefix) '(4)))
             (last-nonmenu-event ?s)
             (unread-command-events (pcase case
                                      ('refuse (list ?n ?n)) ('mixed (list ?y ?n))
                                      ('accept (list ?y ?y))))
             (expected (pcase case ((or 'none 'refuse) 0) ('mixed 1) (_ 2)))
             cues)
        (unwind-protect
            (ert-info ((symbol-name case))
              (dolist (buffer buffers)
                (with-current-buffer buffer
                  (unless (eq case 'none) (insert "new "))
                  (when (eq case 'automatic) (setq-local buffer-save-without-query t))))
              (cl-letf (((symbol-function 'emacsvox-icon)
                         (lambda (icon) (when (eq icon 'save-object) (push icon cues))))
                        ((symbol-function 'emacsvox-aural-submit-actions)
                         (lambda (&rest args)
                           (dolist (action (plist-get args :compatibility-actions))
                             (let ((icon (emacsvox-aural-compatibility-action-value action)))
                               (when (eq icon 'save-object) (push icon cues)))))))
                (call-interactively #'save-some-buffers))
              (should-not unread-command-events)
              (should (= expected
                         (cl-count "new old\n" paths :test #'equal
                                   :key (lambda (path)
                                          (with-temp-buffer
                                            (insert-file-contents path) (buffer-string))))))
              (should (equal cues (and (> expected 0) '(save-object)))))
          (dolist (buffer buffers)
            (when (buffer-live-p buffer)
              (with-current-buffer buffer (set-buffer-modified-p nil) (kill-buffer buffer))))
          (mapc #'delete-file paths))))))

(ert-deftest emacsvox-file-graphical-quick-revert-checks-the-outcome ()
  "Read the mode line after reloading, never after declining the prompt."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (case '(refuse accept clean refresh))
      (let* ((path (make-temp-file "revert-check" nil ".txt" "saved\n"))
             (source (find-file-noselect path))
             (use-dialog-box nil) (last-nonmenu-event ?g)
             (revert-buffer-quick-short-answers t) (y-or-n-p-use-read-key t)
             (revert-without-query nil)
             (current-prefix-arg nil) (this-command 'revert-buffer-quick)
             (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
             (unread-command-events (pcase case ('accept (list ?y)) ('refuse (list ?n))))
             events)
        (unwind-protect
            (ert-info ((symbol-name case))
              (switch-to-buffer source)
              (unless (eq case 'clean) (insert "new "))
              (when (eq case 'refresh)
                (setq-local buffer-file-name nil
                            revert-buffer-function
                            (lambda (&rest _) (erase-buffer) (insert "refresh") nil)))
              (cl-letf (((symbol-function 'emacsvox-icon)
                         (lambda (icon) (when (eq icon 'open-object) (push icon events))))
                        ((symbol-function 'emacsvox-speak-mode-line)
                         (lambda () (push (buffer-string) events))))
                (let ((result (call-interactively this-command)))
                  (should (eq (not result) (and (memq case '(refuse refresh)) t)))))
              (should (equal (buffer-string)
                             (pcase case ('refuse "new saved\n") ('refresh "refresh") (_ "saved\n"))))
              (should (equal events (unless (eq case 'refuse)
                                      (list (buffer-string) 'open-object)))))
          (when (buffer-live-p source)
            (with-current-buffer source (set-buffer-modified-p nil) (kill-buffer source)))
          (delete-file path))))))

(provide 'emacsvox-file-tests)
;;; emacsvox-file-tests.el ends here
