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
    (find-file :after emacsvox--advice-find-file-after)
    (revert-buffer-quick :after
     emacsvox--advice-revert-buffer-quick-after)
    (ask-user-about-lock :around
     emacsvox--advice-ask-user-about-lock-around))
  "File functions using individually defined native advice.")

(defconst emacsvox-test--file-after-targets
  '(save-buffer save-some-buffers)
  "File commands using generated native after advice.")

(ert-deftest emacsvox-file-advice-is-directly-registered ()
  "Migrated file advice uses native advice directly."
  (dolist (target emacsvox-test--file-after-targets)
    (let ((function (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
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

(ert-deftest emacsvox-save-feedback-is-target-aware ()
  "Only the interactive save command emits its completion icon."
  (let ((ems--interactive-fn-name 'save-some-buffers)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-save-buffer-after)
      (emacsvox--advice-save-some-buffers-after))
    (should (equal events '(save-object)))))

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
      (emacsvox--advice-revert-buffer-quick-after)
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

(provide 'emacsvox-file-tests)
;;; emacsvox-file-tests.el ends here
