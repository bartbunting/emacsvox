;;; emacsvox-compile-tests.el --- Compilation advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated compilation advice.

;;; Code:

(require 'cl-lib)
(require 'ert)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-compile.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--compile-navigation-targets
  '(compilation-next-file compilation-previous-file compilation-next-error-function
    compile-goto-error compile-mouse-goto-error
    compilation-next-error compilation-previous-error)
  "Compilation navigation commands using generated native after advice.")

(defconst emacsvox-test--compile-direct-advice
  '((next-error :around emacsvox--advice-next-error-around)
    (compilation-handle-exit :around emacsvox-compile--exit-around))
  "Compilation functions using individually named native advice.")

(ert-deftest emacsvox-compile-advice-is-directly-registered ()
  "Migrated compilation advice uses native advice directly."
  (should (memq #'emacsvox-compile--started compilation-start-hook))
  (dolist (target emacsvox-test--compile-navigation-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (entry emacsvox-test--compile-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(defun emacsvox-test--compile-check-navigation (command text preview)
  "Run COMMAND and check TEXT and its jump or PREVIEW cue.
Expect a navigation failure with no submission when TEXT is nil."
  (let ((this-command command) (emacsvox-use-icons nil)
        (emacsvox-speak-messages nil)
        (submit (symbol-function 'emacsvox-aural-submit)) results stops)
    (cl-letf (((symbol-function 'tts--speak) #'ignore)
              ((symbol-function 'tts-stop)
               (lambda (&optional scope) (push scope stops)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest args) (car (push (apply submit args) results)))))
      (if (not text)
          (progn
            (should-error (call-interactively command) :type 'user-error)
            (should-not results))
        (call-interactively command)
        (unless preview (should (memq 'all stops)))
        (should (length= results 1))
        (let* ((result (car results))
               (context (emacsvox-aural-submission-context result))
               (actions (emacsvox-aural-submission-compatibility-actions result)))
          (should (equal (emacsvox-aural-submission-content result) text))
          (should (eq (plist-get context :module) 'compile))
          (should (eq (plist-get context :occasion) 'navigation))
          (should (memq 'focus-entered
                        (plist-get (emacsvox-aural-submission-facts result) :events)))
          (should (equal (mapcar #'emacsvox-aural-compatibility-action-value actions)
                         (list (if preview 'select-object 'large-movement))))
          (should (eq (emacsvox-aural-compatibility-action-phase (car actions))
                      (if preview 'after 'before))))))))

(ert-deftest emacsvox-compile-review-identifies-inspection ()
  "Reading the current error leaves point in place and reports an inspection."
  (with-temp-buffer
    (insert "sample.txt:2:3: error: main issue")
    (goto-char 7)
    (let (spoken)
      (cl-letf (((symbol-function 'tts--speak)
                 (lambda (text)
                   (push (list text emacsvox-aural-submission-module
                               emacsvox-aural-submission-occasion) spoken))))
        (call-interactively #'emacsvox-compilation-speak-error))
      (should (= (point) 7))
      (should (equal spoken (list (list (buffer-string) 'compile 'inspection)))))))

(ert-deftest emacsvox-compile-graphical-next-error-follows-source ()
  "Check visits and previews from the log and a third, unrelated buffer."
  (skip-unless (display-graphic-p))
  (require 'compile)
  (let ((file (make-temp-file "compile-source" nil ".txt"
                              "line one\ncorrect destination\nthird example\n"))
        (next-error-last-buffer nil) (next-error-verbose nil)
        (next-error-highlight nil) (next-error-highlight-no-select nil))
    (unwind-protect
        (save-window-excursion
          (dolist (case `((next-error 0 2 3) (previous-error 3 1 2)
                          (first-error 3 1 2) (next-error 3 -1 2)
                          (next-error-no-select 0 1 2 preview)
                          (previous-error-no-select 3 1 2 preview)
                          ,@(when (>= emacs-major-version 31)
                              '((next-error-this-buffer-no-select 0 1 2 preview log)
                                (previous-error-this-buffer-no-select 3 1 2 preview log)))
                          (compilation-display-error 3 nil 3 preview log)
                          (compile-goto-error 3 nil 3 nil log)
                          (compilation-next-error-function 0 1 2 nil log)
                          (next-error 3 1 nil)))
            (delete-other-windows)
            (pcase-let ((`(,command ,start ,count ,line ,preview ,log) case))
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (setq next-error-last-buffer (current-buffer))
                (insert "Build output\nseries\n"
                        file ":2:3: error: first\n" file ":3:1: warning: second\n")
                (compilation-mode)
                (goto-char (point-min))
                (forward-line start)
                (setq compilation-current-error (point))
                (with-temp-buffer
                  (if log
                      (switch-to-buffer next-error-last-buffer)
                    (switch-to-buffer (current-buffer))
                    (insert "unrelated original text"))
                  (let ((current-prefix-arg count) (last-input-event nil))
                    (ert-info ((format "%S" case))
                      (emacsvox-test--compile-check-navigation
                       command (pcase line (2 "correct destination") (3 "third example"))
                       preview)
                      (when line
                        (let ((window (get-buffer-window (get-file-buffer file))))
                          (should window)
                          (should (= (with-current-buffer (window-buffer window)
                                       (line-number-at-pos (window-point window)))
                                     line))))
                      (when (and log preview)
                        (should (eq (window-buffer) next-error-last-buffer))))))))))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (delete-file file))))

(ert-deftest emacsvox-compile-row-selection-and-file-jumps ()
  "Retain the cue order and focus event for the actual compilation row."
  (require 'compile)
  (let ((first "sample.txt:2:3: error: main issue")
        (second "other.txt:3:1: warning: other issue")
        (next-error-last-buffer nil))
    (with-temp-buffer
      (insert "Build output\nseries\n" first "\n" second "\n")
      (compilation-mode)
      (goto-char (point-min))
      (dolist (case `((compilation-next-error ,first preview)
                      (compilation-next-file ,second)
                      (compilation-previous-error ,first preview)
                      (compilation-next-error ,second preview)
                      (compilation-previous-file ,first)
                      (compilation-previous-error nil preview)))
        (ert-info ((format "%S" case))
          (emacsvox-test--compile-check-navigation
           (car case) (cadr case) (nth 2 case))
          (should (equal (buffer-substring-no-properties
                          (line-beginning-position) (line-end-position))
                         (or (cadr case) first))))))))

(ert-deftest emacsvox-compile-delegated-build-starts-once ()
  "Require a running job before acknowledging a delegated build."
  (require 'compile)
  (require 'emacsvox-test-speech)
  (let ((job (make-pipe-process :name "test-build" :noquery t))
        (emacsvox-speak-messages t)
        (inhibit-message nil))
    (unwind-protect
        (dolist (command '(projectile-compile-project projectile-test-project
                           projectile-run-project projectile-test-subproject
                           rust-compile rust-test rust-run rust-run-clippy))
          (let* ((out (emacsvox-test--command-output
                       (lambda ()
                         (interactive)
                         (let ((ems--interactive-fn-name command))
                           (emacsvox-compile--started nil)
                           (should (eq ems--interactive-fn-name command))
                           (emacsvox-compile--started job)
                           (emacsvox-compile--started job)))))
                 (plans (cadr out)))
            (should (= 1 (length plans)))
            (should (equal '(operation-started)
                           (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                      :events)))
            (should (string-search "Launched compilation" (car out)))))
      (delete-process job))))

(ert-deftest emacsvox-compile-graphical-announces-start-and-outcome-once ()
  "Check real success, failure and termination, including calls to finish hooks."
  (skip-unless (and (display-graphic-p) (executable-find "sh") (executable-find "sleep")))
  (require 'compile)
  (require 'emacsvox-speak-messages)
  (save-window-excursion
    (let* ((default-directory temporary-file-directory)
           (shell-file-name (executable-find "sh"))
           (next-error-last-buffer nil)
           (compilation-read-command nil)
           (compilation-mode-hook (list (lambda () (setq-local emacsvox-speak-messages t))))
           (compilation-save-buffers-predicate #'ignore)
           (compilation-buffer-name-function
            (lambda (_) (generate-new-buffer-name "*Test Compilation*")))
           (old-directory (default-value 'compilation-directory))
           (compilation-finish-functions (list (lambda (&rest _) (message "Hook ran"))))
           (submit (symbol-function 'emacsvox-aural-submit))
           (emacsvox-last-message nil)
           (emacsvox-use-icons nil) (emacsvox-speak-messages t))
      (unwind-protect
          (dolist (case '(("exit 0" operation-completed task-done "finished")
                          ("exit 3" operation-failed warn-user "code 3")
                          ("exec sleep 3" activity-ended close-object "killed")))
            (let ((compile-command (car case)) (this-command 'compile)
                  buffer process reports)
              (unwind-protect
                  (cl-letf (((symbol-function 'tts--speak) #'ignore)
                            ((symbol-function 'emacsvox-aural-submit)
                             (lambda (text &rest args)
                               (when (string-match-p "[Cc]ompilation\\|Hook ran" text)
                                 (push (list (string-trim text) (plist-get args :module)
                                             (plist-get args :occasion)
                                             (plist-get args :lane)
                                             (plist-get (plist-get args :facts) :events)
                                             (mapcar #'emacsvox-aural-compatibility-action-value
                                                     (plist-get args :compatibility-actions)))
                                       reports))
                               (apply submit text args))))
                    (setq buffer (call-interactively 'compile)
                          process (get-buffer-process buffer))
                    (when (eq (cadr case) 'activity-ended) (kill-process process))
                    (with-timeout (5 (ert-fail "Compilation did not finish"))
                      (while (memq process compilation-in-progress)
                        (accept-process-output nil 0.05)))
                    (setq reports (nreverse reports))
                    (ert-info ((format "%S, %S" case reports))
                      (should (length= reports 3))
                      (should (equal (car reports)
                                     '("Launched compilation" compile state-change main
                                       (operation-started) (progress))))
                      (should (string-match-p (nth 3 case) (car (cadr reports))))
                      (should (equal (cdadr reports)
                                     (list 'compile 'notification 'notification
                                           (list (cadr case)) (list (nth 2 case)))))
                      (should (equal (car (nth 2 reports)) "Hook ran"))))
                (when (and process (process-live-p process)) (delete-process process))
                (when (buffer-live-p buffer) (kill-buffer buffer)))))
        (setq-default compilation-directory old-directory)))))

(ert-deftest emacsvox-compile-reports-grep-results-and-respects-message-preferences ()
  "Use Grep's formatter and keep cues when the result text is muted."
  (require 'grep)
  (dolist (case '((1 nil t operation-completed "Grep finished with no matches found")
                  (0 2 t operation-completed "Grep finished with 2 matches found")
                  (2 0 t operation-failed "Grep failed")
                  (2 0 nil operation-failed nil)))
    (pcase-let ((`(,code ,matches ,enabled ,event ,expected) case))
      (with-temp-buffer
        (grep-mode)
        (setq-local compilation--start-time (float-time)
                    emacsvox-speak-messages enabled
                    compilation-exit-message-function #'grep-exit-message
                    grep-num-matches-found (or matches 0))
        (set-buffer-modified-p matches)
        (let ((compilation-finish-functions nil) results)
          (cl-letf (((symbol-function 'emacsvox-aural-submit-notification)
                     (lambda (text &rest args)
                       (push (list text (plist-get args :module)
                                   (plist-get (plist-get args :facts) :events)) results))))
            (compilation-handle-exit 'exit code "failed\n"))
          (should (equal results (list (list expected 'grep (list event))))))))))

(ert-deftest emacsvox-compile-delivery-failure-does-not-prevent-finish-hooks ()
  "A broken notification lane must leave Emacs free to finish the job."
  (require 'compile)
  (with-temp-buffer
    (compilation-mode)
    (setq-local compilation--start-time (float-time))
    (let* ((done nil)
           (compilation-finish-functions
            (list (lambda (_ reason) (setq done reason)))))
      (cl-letf (((symbol-function 'emacsvox-aural-submit-notification)
                 (lambda (&rest _) (error "Test notification failure"))))
        (compilation-handle-exit 'exit 0 "finished\n"))
      (should (equal done "finished\n")))))

(provide 'emacsvox-compile-tests)
;;; emacsvox-compile-tests.el ends here
