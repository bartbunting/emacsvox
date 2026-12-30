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

(ert-deftest emacsvox-elpy-documentation-follows-the-real-window ()
  "Keep the selected window and protect names when reading Help again."
  (save-window-excursion
    (with-temp-buffer
      (let ((source (current-buffer))
            (emacsvox-speak-messages nil))
        (insert "a.Pears(item)")
        (overlay-put (make-overlay 3 8) 'secret t)
        (cl-letf (((symbol-function 'elpy-rpc-get-docstring)
                   (lambda ()
                     (and (<= (point) 8)
                          "Pears(number)\nOne a.Pears item.\nOr Pearsauce."))))
          (dolist (help-window-select '(nil t))
            (switch-to-buffer source)
            (delete-other-windows)
            (goto-char (if help-window-select 11 4))
            (let* ((out (emacsvox-test--command-output 'elpy-doc))
                   (doc (get-buffer-window "*Python Doc*")))
              (unwind-protect
                  (progn
                    (should (window-live-p doc))
                    (should (string-search "/help." (car out)))
                    (should (string-search
                             (if (eq doc (selected-window)) "Python Doc" "other window")
                             (car out)))
                    (with-selected-window doc
                      (goto-char 1)
                      (emacsvox-test--check-live-only
                       (emacsvox-test--command-output 'emacsvox-speak-line) "Pears")
                      (forward-line 1)
                      (emacsvox-test--check-live-only
                       (emacsvox-test--command-output 'emacsvox-speak-line) "Pears")
                      (search-forward "Pearsauce")
                      (should-not (emacsvox-aural--password-at-p (match-beginning 0)))))
                (kill-buffer "*Python Doc*")))))))))

(ert-deftest emacsvox-elpy-definitions-report-results-without-the-regexp ()
  "Keep the exact match count and the selected result's marks."
  (save-window-excursion
    (with-temp-buffer
      (let ((source (current-buffer)) (emacsvox-speak-messages t) (inhibit-message nil))
        (pcase-dolist (`(,text ,expected)
                       '(("def Pears():\n    pass\nclass Apple:\n    pass\n" "2 matches")
                         ("x = 1\n" "no matches")))
          (switch-to-buffer source)
          (erase-buffer)
          (insert text)
          (goto-char 1)
          (when (search-forward "Pears" nil t)
            (overlay-put (make-overlay (- (point) 5) (point)) 'secret t))
          (let ((out (emacsvox-test--command-output 'elpy-occur-definitions)))
            (unwind-protect
                (progn
                  (should (string-search expected (car out)))
                  (should-not (string-search "async" (car out)))
                  (should-not (string-search "/progress." (car out)))
                  (when (string-prefix-p "def " text)
                    (should (string-search "/open-object." (car out)))
                    (goto-char (text-property-not-all 1 (point-max) 'occur-target nil))
                    (emacsvox-test--check-live-only
                     (emacsvox-test--command-output 'emacsvox-speak-line) "Pears")))
              (kill-buffer "*Occur*"))))))))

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

(defun emacsvox-elpy-test--send (command)
  "Run COMMAND with Elpy's own echo and capture the input to Python."
  (let* ((shell (generate-new-buffer " *Elpy echo*"))
         (proc (make-pipe-process :name "elpy-test" :buffer shell :noquery t))
         (elpy-shell-display-buffer-after-send nil)
         (elpy-shell-add-to-shell-history nil)
         (elpy-shell-echo-input t) (elpy-shell-echo-output nil)
         (emacsvox-speak-messages t) (emacsvox-last-message nil)
         (inhibit-message nil) sent)
    (unwind-protect
        (cl-letf (((symbol-function 'elpy-shell-get-or-create-process) (lambda (&rest _) proc))
                  ((symbol-function 'elpy-shell--ensure-shell-running) (lambda () proc))
                  ((symbol-function 'python-shell-get-process-or-error) (lambda (&rest _) proc))
                  ((symbol-function 'python-shell-send-string)
                   (lambda (code &rest _) (push code sent))))
          (with-current-buffer shell
            (compilation-shell-minor-mode 1)
            (set-marker (process-mark proc) (point)))
          (list (emacsvox-test--command-output command) sent
                (with-current-buffer shell (buffer-string))))
      (delete-process proc)
      (kill-buffer shell))))

(ert-deftest emacsvox-elpy-statement-and-empty-step ()
  "Only an actual submission starts work.  Protect its echo and status."
  (with-temp-buffer
    (let ((python-indent-guess-indent-offset nil)) (python-base-mode))
    (insert "# heading\nPears = Mute\n")
    (overlay-put (make-overlay 11 16) 'secret t)
    (overlay-put (make-overlay 19 23) 'personality 'inaudible)
    (goto-char 11)
    (pcase-let ((`(,out ,sent ,echo)
                 (emacsvox-elpy-test--send 'elpy-shell-send-statement-and-step)))
      (should (= (length sent) 1))
      (should (string-search "Pears = Mute" (car sent)))
      (should-not (emacsvox-aural--marked-string-p (car sent)))
      (should (string-search "/progress." (car out)))
      (unless noninteractive
        (emacsvox-test--check-live-only out "Pears")
        (should-not (string-search "Mute" (car out))))
      (with-temp-buffer
        (insert echo)
        (goto-char 1)
        (setq-local voice-lock-mode t)
        (let ((line (emacsvox-test--command-output 'emacsvox-speak-line)))
          (emacsvox-test--check-live-only line "Pears")
          (should-not (string-search "Mute" (car line))))))
    (should (eobp))
    (pcase-let ((`(,out ,sent ,_)
                 (emacsvox-elpy-test--send 'elpy-shell-send-statement-and-step)))
      (should-not sent)
      (should-not (cadr out)))))

(ert-deftest emacsvox-elpy-whole-buffer-echo-keeps-the-right-copy ()
  "Report a buffer once and keep the marked line across abbreviation."
  (with-temp-buffer
    (let ((python-indent-guess-indent-offset nil)) (python-base-mode))
    (insert "Pears = 1\nskip = 2\nPears = 1\n")
    (overlay-put (make-overlay 1 6) 'secret t)
    (dolist (elpy-shell-echo-input-cont-prompt '(nil t))
      (let ((elpy-shell-echo-input-lines-head 1) (elpy-shell-echo-input-lines-tail 1))
        (goto-char 1)
        (pcase-let ((`(,out ,sent ,echo)
                     (emacsvox-elpy-test--send 'elpy-shell-send-region-or-buffer)))
          (should (= (length sent) 1))
          (should (string-search "skip = 2" (car sent)))
          (should-not (string-search "skip" echo))
          (unless noninteractive
            (emacsvox-test--check-live-only out "Pears")
            (should (= (length (split-string (car out) "Sent:")) 2)))
          (with-temp-buffer
            (insert echo)
            (goto-char 1)
            (search-forward "Pears")
            (emacsvox-test--check-live-only
             (emacsvox-test--command-output 'emacsvox-speak-line) "Pears")
            (search-forward "Pears")
            (let ((line (emacsvox-test--command-output 'emacsvox-speak-line)))
              (should (string-search "Pears" (car line)))
              (should (string-search "Pears" (nth 2 line))))))))))

(ert-deftest emacsvox-elpy-nested-statement-and-indented-region ()
  "Read a delegated statement once and keep marks past the Python wrapper."
  (dolist (case '(("apple = 5; Pears = 1\n" elpy-shell-send-top-statement-and-step)
                  ("    Pears = 1\n    apple = 2\n" elpy-shell-send-region-or-buffer)))
    (with-temp-buffer
      (let ((python-indent-guess-indent-offset nil)) (python-base-mode))
      (insert (car case))
      (goto-char 1)
      (search-forward "Pears")
      (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
      (goto-char 1)
      (when (eq (cadr case) 'elpy-shell-send-region-or-buffer)
        (push-mark (point-max) t t))
      (let ((transient-mark-mode t))
        (pcase-let ((`(,out ,sent ,echo) (emacsvox-elpy-test--send (cadr case))))
          (should (= (length sent) 1))
          (should (string-search "Pears" (car sent)))
          (unless noninteractive
            (emacsvox-test--check-live-only out "Pears")
            (should (= (length (split-string (car out) "Sent:")) 2)))
          (with-temp-buffer
            (insert echo)
            (goto-char 1)
            (search-forward "Pears")
            (emacsvox-test--check-live-only
             (emacsvox-test--command-output 'emacsvox-speak-line) "Pears")))))))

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
