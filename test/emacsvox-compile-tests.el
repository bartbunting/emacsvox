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
  '((next-error :after emacsvox--advice-next-error-after)
    (compile :after emacsvox--advice-compile-after)
    (compilation-sentinel :after
     emacsvox--advice-compilation-sentinel-after))
  "Compilation functions using individually named native advice.")

(ert-deftest emacsvox-compile-advice-is-directly-registered ()
  "Migrated compilation advice uses native advice directly."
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

(ert-deftest emacsvox-compile-launch-feedback-is-target-aware ()
  "An interactive compilation reports launch before its completion cue."
  (let ((ems--interactive-fn-name 'compile)
        events)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-compile-after))
    (should
     (equal
      (nreverse events)
      '((message "Launched compilation") (icon task-done))))))

(ert-deftest emacsvox-compilation-sentinel-uses-explicit-arguments ()
  "The compilation sentinel reports its explicit process and status."
  (let (events)
    (cl-letf (((symbol-function 'process-name)
               (lambda (process)
                 (should (eq process 'test-process))
                 "compiler"))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message
                        (apply #'format format-string arguments))
                  events))))
      (emacsvox--advice-compilation-sentinel-after
       'test-process "finished\n"))
    (should
     (equal
      (nreverse events)
      '((icon task-done)
        (message "process compiler finished\n"))))))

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

(provide 'emacsvox-compile-tests)
;;; emacsvox-compile-tests.el ends here
