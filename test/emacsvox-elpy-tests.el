;;; emacsvox-elpy-tests.el --- Elpy advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'elpy)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-elpy.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-elpy-advice-is-current-and-direct ()
  "Current Elpy targets use native advice directly."
  (dolist (target emacsvox-elpy--advice-targets)
    (should (fboundp target))
    (should (advice-member-p 'emacsvox target)))
  (dolist (target emacsvox-elpy--removed-targets)
    (should-not (fboundp target))))

(ert-deftest emacsvox-elpy-feedback-is-target-aware ()
  "Only an interactive command which moved reads its destination."
  (with-temp-buffer
    (insert "def Orchard():\n    pass\n")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'elpy-nav-forward-block))
      (elpy-nav-forward-indent)
      (should (eq ems--interactive-fn-name 'elpy-nav-forward-block)))
    (goto-char (point-min))
    (should-not (cadr (emacsvox-test--command-output 'elpy-nav-backward-indent)))
    (let ((out (emacsvox-test--command-output 'elpy-nav-forward-indent)))
      (should (= (point) 4))
      (should (string-search "Orchard" (car out)))
      (should (= (length (cadr out)) 1)))))

(ert-deftest emacsvox-elpy-reads-definitions-and-assignments ()
  "Read a jump at the same offset in another buffer or window once."
  (save-window-excursion
    (with-temp-buffer
      (let ((dest (current-buffer)) (elpy-rpc--jedi-available t))
        (insert "def Pears():\n    pass\n")
        (overlay-put (make-overlay 5 10) 'secret t)
        (cl-letf (((symbol-function 'elpy-rpc-get-definition) (lambda () '("orchard.py" 0)))
                  ((symbol-function 'elpy-rpc-get-assignment) (lambda () '("orchard.py" 0)))
                  ((symbol-function 'find-file-noselect) (lambda (&rest _) dest))
                  ((symbol-function 'xref-push-marker-stack) #'ignore))
          (dolist (cmd '(elpy-goto-definition elpy-goto-definition-other-window
                         elpy-goto-assignment elpy-goto-assignment-other-window))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (delete-other-windows)
              (let ((out (emacsvox-test--command-output cmd)))
                (should (eq dest (current-buffer)))
                (should (= (point) 1))
                (emacsvox-test--check-live-only out "Pears")
                (should (= 1 (length (cadr out))))))))))))

(ert-deftest emacsvox-elpy-flymake-keeps-the-diagnostic-before-the-line ()
  "Do not stop Elpy's echoed diagnostic when speaking the line."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "First\nOrchard\nLast\n")
      (goto-char 1)
      (setq-local flymake-diagnostic-functions
                  (list (lambda (report &rest _)
                          (funcall report (list (flymake-make-diagnostic
                                                 (current-buffer) 7 14 :warning "Spelling"))))))
      (flymake-mode 1)
      (flymake-start nil t)
      (let ((emacsvox-speak-messages t) (inhibit-message nil))
        (dolist (cmd '(elpy-flymake-next-error elpy-flymake-previous-error))
          (let ((wire (car (emacsvox-test--command-output cmd))))
            (should (< (string-search "/large-movement." wire)
                       (string-search "Spelling" wire)
                       (string-search "Orchard" wire)))
            (should-not (string-match "^s$" wire (string-search "Spelling" wire))))
          (goto-char (point-max)))))))

(ert-deftest emacsvox-elpy-selection-reports-the-marked-lines ()
  "A block selection can leave point where it started."
  (with-temp-buffer
    (insert "def fruit():\n    pass\n")
    (goto-char 1)
    (let ((out (emacsvox-test--command-output 'elpy-nav-expand-to-indentation)))
      (should (= (point) 1))
      (should (= (mark) (point-max)))
      (should (string-search "Marked block containing 2 lines" (car out))))))

(ert-deftest emacsvox-elpy-uses-current-statement-command ()
  "The current Elpy statement-and-step command receives advice."
  (should (memq 'elpy-shell-send-statement-and-step
                emacsvox-elpy--task-targets))
  (should-not (memq 'elpy-shell-send-current-statement
                    emacsvox-elpy--task-targets)))

(ert-deftest emacsvox-elpy-shell-returns-to-the-source-in-this-window ()
  "Read the actual source buffer after leaving the shell without splitting."
  (save-window-excursion
    (with-temp-buffer
      (let ((source (current-buffer))
            (elpy--shell-last-py-buffer (buffer-name)))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let* ((window (selected-window))
                 (out (emacsvox-test--command-output
                       'elpy-shell-switch-to-buffer-in-current-window)))
            (should (eq window (selected-window)))
            (should (eq source (current-buffer)))
            (should (string-search "/open-object." (car out)))
            (should (= (length (cadr out)) 1))))))))

(ert-deftest emacsvox-elpy-started-and-completed-operations-are-distinct ()
  "Elpy does not claim asynchronous checks or submissions have completed."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'elpy-check) submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args)
                   (let ((facts (plist-get args :facts)))
                     (push (list text (plist-get facts :code-operation-kind)
                                 (plist-get facts :events))
                           submissions)))))
        (emacsvox--advice-elpy-check-after)
        (setq ems--interactive-fn-name 'elpy-autopep8-fix-code)
        (emacsvox--advice-elpy-autopep8-fix-code-after))
      (should (equal (nreverse submissions)
                     `((,(buffer-name) elpy-check (operation-started))
                       (,(buffer-name) elpy-autopep8-fix-code (operation-completed))))))))

(ert-deftest emacsvox-elpy-destination-includes-the-buffer-and-header ()
  "Announce the selected buffer and its header in one navigation event."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'elpy-find-file)
          (header-line-format "Project overview")
          submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args) (push (cons text args) submissions))))
        (emacsvox--advice-elpy-find-file-after))
      (should (= 1 (length submissions)))
      (pcase-let ((`(,text . ,args) (car submissions)))
        (should (string-search (buffer-name) text))
        (should (string-search "Project overview" text))
        (should (eq 'navigation (plist-get args :occasion)))
        (should (eq 'destination (plist-get (plist-get args :facts) :syntax-role)))))))

(ert-deftest emacsvox-elpy-edit-feedback-carries-direction ()
  "Ignore unchanged indentation and report the actual shift direction."
  (with-temp-buffer
    (let ((python-indent-offset 4))
      (insert "    Orchard\n")
      (goto-char 5)
      (should-not (cadr (emacsvox-test--command-output 'elpy-nav-indent-shift-right 0)))
      (dolist (case '((elpy-nav-indent-shift-right -2 2 "left")
                      (elpy-nav-indent-shift-right 2 4 "right")
                      (elpy-nav-indent-shift-left nil 0 "left")))
        (pcase-let* ((`(,cmd ,count ,col ,cue) case)
                     (out (emacsvox-test--command-output cmd count)))
          (should (= col (current-indentation)))
          (should (string-search (concat "/" cue ".") (car out)))
          (should (string-search "Orchard" (car out)))
          (should (= (length (cadr out)) 1)))))))

(ert-deftest emacsvox-elpy-enable-feedback-is-one-native-message ()
  "Enabling Elpy submits its state and compatibility cue together."
  (let ((ems--interactive-fn-name 'elpy-enable)
        submission)
    (cl-letf
        (((symbol-function 'emacsvox-elpy--submit-message)
          (lambda (&rest arguments)
            (setq submission arguments))))
      (emacsvox--advice-elpy-enable-after))
    (should
     (equal
      submission
      '("Enabled Elpy"
        (:role code-operation :events (state-changed)
         :code-operation-kind elpy-enable)
        state-change on)))))

(ert-deftest emacsvox-elpy-policy-cues-navigation-and-editing ()
  "Shared Python policy preserves Elpy navigation and shift cues."
  (dolist
      (case
       '(((:role code-construct :events (focus-entered)
           :syntax-role construct :code-navigation-kind elpy)
          navigation large-movement)
         ((:role code-construct :events (object-changed)
           :syntax-role block :code-edit-kind shift-left)
          edit left)))
    (pcase-let* ((`(,facts ,occasion ,cue) case)
                 (context
                  (list
                   :module 'python :mode 'python-mode
                   :mode-lineage '(python-mode prog-mode)
                   :occasion occasion :icons-enabled t))
                 (plan (emacsvox-aural-resolve-active facts context)))
      (should
       (memq
        cue
        (mapcar
         #'emacsvox-aural-action-cue
         (emacsvox-aural-render-plan-before plan)))))))

(provide 'emacsvox-elpy-tests)
;;; emacsvox-elpy-tests.el ends here
