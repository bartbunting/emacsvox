;;; emacsvox-eat-tests.el --- Eat advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'eat)
(let ((lisp-directory
       (expand-file-name
        "../lisp/"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Load every implementation explicitly.  Requiring the facade alone could
  ;; otherwise select stale internal byte-code during source test runs.
  (dolist (file '("terminal/emacsvox-eat-screen.el"
                  "terminal/emacsvox-eat-layout.el"
                  "terminal/emacsvox-eat-session.el"
                  "terminal/emacsvox-eat-capture.el"
                  "terminal/emacsvox-eat-clock.el"
                  "terminal/emacsvox-eat-action.el"
                  "terminal/emacsvox-eat-output.el"
                  "terminal/emacsvox-eat-question.el"
                  "terminal/emacsvox-eat-prompt.el"
                  "terminal/emacsvox-eat-pager.el"
                  "terminal/emacsvox-eat-shell.el"
                  "terminal/emacsvox-eat-focus.el"
                  "terminal/emacsvox-eat-feedback.el"
                  "terminal/emacsvox-eat-render.el"
                  "terminal/emacsvox-eat-finder.el"
                  "terminal/emacsvox-eat-mixer.el"
                  "terminal/emacsvox-eat-dialogue.el"
                  "terminal/emacsvox-eat-patch.el"
                  "terminal/emacsvox-eat-presentation.el"
                  "terminal/emacsvox-eat-repl.el"
                  "terminal/emacsvox-eat-activity.el"
                  "terminal/emacsvox-eat-editing.el"
                  "terminal/emacsvox-eat-completion.el"
                  "terminal/emacsvox-eat-deletion.el"
                  "terminal/emacsvox-eat-tmux.el"
                  "terminal/emacsvox-eat-gnu-screen.el"
                  "terminal/emacsvox-eat-mux.el"
                  "terminal/emacsvox-eat-interaction.el"
                  "terminal/emacsvox-eat-decision.el"
                  "terminal/emacsvox-eat-scheduler.el"
                  "terminal/emacsvox-eat-core.el"
                  "terminal/emacsvox-eat-vim-display.el"
                  "terminal/emacsvox-eat-vim.el"
                  "terminal/emacsvox-eat-editor.el"
                  "terminal/emacsvox-eat-input.el"
                  "terminal/emacsvox-eat-review.el"
                  "terminal/emacsvox-eat.el"))
    (load (expand-file-name
           (if (equal (getenv "EMACSVOX_EAT_TEST_LOAD") "compiled")
               (concat file "c")
             file)
           lisp-directory)
          nil nil t)))
(require 'emacsvox-eat-reader-tests)
(require 'emacsvox-aural-provider-workflows)

(defun emacsvox-eat-test--screen (text &optional width generation)
  "Return a minimal public-screen fixture ending at the cursor in TEXT."
  (let ((rows (emacsvox-eat--split-screen-rows text)))
    (list :generation (or generation 1)
          :text text
          :rows rows
          :styles nil
          :cursor-offset (length text)
          :cursor-row (1- (length rows))
          :cursor-column (string-width (car (last rows)))
          :cursor-type :block
          :size (cons (or width 80) 24)
          :alternate-screen nil
          :title nil
          :cwd "/tmp/")))

(defun emacsvox-eat-test--wait-until (process predicate &optional timeout)
  "Wait for PROCESS output and timers until PREDICATE or TIMEOUT seconds."
  (let ((deadline (+ (float-time) (or timeout 3.0))))
    (while (and (not (funcall predicate))
                (< (float-time) deadline)
                (or (null process) (process-live-p process)))
      (when process (accept-process-output process 0.03))
      (sleep-for 0.01))
    (funcall predicate)))

(defun emacsvox-eat-test--screen-text ()
  "Return the current EAT fixture's visible text."
  (or (plist-get (emacsvox-eat--capture-screen) :text) ""))

(defun emacsvox-eat-test--traits-for-text (snapshot text)
  "Return normalized style traits for the first run equal to TEXT."
  (let ((screen-text (plist-get snapshot :text)))
    (seq-some
     (lambda (run)
       (when (equal (substring screen-text (car run) (cadr run)) text)
         (plist-get (caddr run) :traits)))
     (plist-get snapshot :styles))))

(defun emacsvox-eat-test--stop-process (process)
  "Stop disposable test PROCESS without touching any other terminal."
  (when (and process (process-live-p process))
    (process-send-string process "exit\n")
    (accept-process-output process 0.2)
    (when (process-live-p process) (delete-process process))))

(defun emacsvox-eat-test--finish-screen-burst ()
  "Synchronously finish the current deterministic screen-update burst."
  (when emacsvox-eat--quiescence-timer
    (when (timerp emacsvox-eat--quiescence-timer)
      (cancel-timer emacsvox-eat--quiescence-timer))
    (emacsvox-eat--finish-quiescence
     (current-buffer) emacsvox-eat--generation
     emacsvox-eat--update-serial)))

(defun emacsvox-eat-test--process-chunks (chunks)
  "Render CHUNKS as one queued update in the current test terminal."
  ;; In a live process the next filter call or the sentinel cancels
  ;; the prompt annotation timer.  Synthetic updates bypass both.
  (let ((eat--shell-prompt-annotation-correction-timer nil))
    (setq eat--pending-output-chunks (reverse chunks))
    (unwind-protect
        (eat--process-output-queue (current-buffer))
      (when (timerp eat--shell-prompt-annotation-correction-timer)
        (cancel-timer eat--shell-prompt-annotation-correction-timer)))))

(defun emacsvox-eat-test--deliver-screen (terminal output &optional event)
  "Deliver OUTPUT through TERMINAL and synchronously observe it.
When EVENT is non-nil, record it through EAT's real input-advice path first."
  (when event
    (emacsvox--advice-eat-self-input-before 1 event))
  (eat-term-process-output terminal output)
  (eat-term-redisplay terminal)
  (emacsvox-eat-update-hook)
  (emacsvox-eat-test--finish-screen-burst))

(defun emacsvox-eat-test--prompt-before-string (face)
  "Return an EAT-shaped margin annotation using public FACE."
  (let ((indicator (propertize "X" 'face (list face 'default))))
    (propertize
     " " 'display (list '(margin left-margin) indicator))))

(ert-deftest emacsvox-eat-readers-without-terminal-or-speech ()
  "Run the display examples in an isolated Emacs without any adapter."
  (let* ((lisp (file-name-directory (locate-library "emacsvox-preamble")))
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACSLOADPATH" nil)
    (with-temp-buffer
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory) nil t nil
              "-Q" "--batch" "-L" (expand-file-name "terminal" lisp)
              "--eval" "(setq load-prefer-newer t)"
              "-l" (expand-file-name "../test/emacsvox-eat-reader-tests.el" lisp)
              "--eval"
              (prin1-to-string
               '(dolist (feature '(eat emacsvox-eat emacsvox-eat-capture emacsvox-eat-presentation
                                       emacsvox-eat-clock emacsvox-eat-editor emacsvox-eat-input
                                       emacsvox-preamble emacsvox-aural-schemes tts-speak))
                  (when (featurep feature) (error "Display readers loaded %s" feature))))
              "-f" "ert-run-tests-batch-and-exit")))
        (unless (eq status 0) (ert-fail (buffer-string)))))))

(ert-deftest emacsvox-eat-observers-compiled-before-eat-installation ()
  "A build without optional EAT must still attach to a later terminal."
  (let* ((directory (make-temp-file "eat-compile-" t))
         (source (expand-file-name "emacsvox-eat-core.el" directory))
         (lisp (file-name-directory (locate-library "emacsvox-preamble")))
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (with-temp-buffer
          (copy-file (expand-file-name "terminal/emacsvox-eat-core.el" lisp) source)
          (setenv "EMACSLOADPATH" nil)
          (let ((status
                 (call-process
                  (expand-file-name invocation-name invocation-directory) nil t nil
                  "-Q" "--batch" "-L" lisp "-l" "emacsvox-preamble"
                  "--eval" (prin1-to-string
                            `(progn
                               (when (locate-library "eat") (error "EAT already present"))
                               (byte-compile-file ,source)))
                  "-L" (file-name-directory (locate-library "compat"))
                  "-l" (symbol-file 'eat-term-make)
                  "-l" (concat source "c")
                  "--eval"
                  (prin1-to-string
                   '(with-temp-buffer
                      (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
                        (unwind-protect
                            (progn
                              (emacsvox-eat--install-bell-observer)
                              (unless (and (eq (eat-term-parameter eat-terminal 'ui-command-function)
                                               #'emacsvox-eat--prompt-ui-command)
                                           (eq (eat-term-parameter eat-terminal 'ring-bell-function)
                                               #'emacsvox-eat--ring-bell))
                                (error "Missing EAT observer")))
                          (eat-term-delete eat-terminal))))))))
            (unless (eq status 0) (ert-fail (buffer-string)))))
      (delete-directory directory t))))

(ert-deftest emacsvox-eat-advice-is-current-and-direct ()
  "Current Eat targets use native advice directly."
  (dolist (target emacsvox-eat--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (should-not
   (advice-member-p
    #'emacsvox--advice-eat-self-input-before 'eat-self-input))
  (should-not
   (advice-member-p
    #'emacsvox--advice-eat-self-input-after 'eat-self-input))
  (dolist (entry emacsvox-eat--before-advice)
    (should (advice-member-p (cdr entry) (car entry))))
  (dolist (entry emacsvox-eat--around-advice)
    (should (advice-member-p (cdr entry) (car entry))))
  (should (memq #'emacsvox-eat--process-started eat-exec-hook))
  (should (memq #'emacsvox-eat--process-exited eat-exit-hook))
  (should (memq #'emacsvox-eat-update-hook eat-eshell-update-hook))
  (should
   (memq #'emacsvox-eat--eshell-process-started eat-eshell-exec-hook))
  (should
   (memq #'emacsvox-eat--eshell-process-exited eat-eshell-exit-hook)))

(ert-deftest emacsvox-eat-state-facts-use-registered-vocabulary ()
  "EAT lifecycle and mode facts satisfy the native semantic contract."
  (dolist
      (case
       (list
        (cons
         (emacsvox-eat--facts 'command-interaction 'operation-started)
         'state-change)
        (cons
         (emacsvox-eat--facts 'command-interaction 'operation-completed)
         'state-change)
        (cons
         (emacsvox-eat--facts 'command-interaction 'operation-failed)
         'notification)
        (cons
         (emacsvox-eat--facts 'command-interaction 'state-changed)
         'state-change)
        (cons
         (emacsvox-eat--facts
          'command-input 'object-changed nil
          '(:command-input-origin copied))
         'edit)
        (cons
         (emacsvox-eat--facts
          'command-input 'focus-entered 'command-navigation
          '(:command-input-origin current))
         'navigation)
        (cons
         (append
          (emacsvox-eat--facts
           'command-input 'object-changed nil
           '(:command-input-origin current))
          '(:edit-operation deletion))
         'edit)
        (cons
         (emacsvox-eat--facts 'command-interaction 'object-changed)
         'notification)))
    (should
     (emacsvox-aural-normalize-input
      (car case)
      (list :module 'eat :mode 'eat-mode :occasion (cdr case))))))

(ert-deftest emacsvox-eat-verbosity-is-buffer-local ()
  "Terminal verbosity defaults to normal and may differ by buffer."
  (should (eq (default-value 'emacsvox-eat-verbosity) 'normal))
  (with-temp-buffer
    (should (eq emacsvox-eat-verbosity 'normal))
    (setq-local emacsvox-eat-verbosity 'verbose)
    (should (eq emacsvox-eat-verbosity 'verbose))
    (with-temp-buffer
      (should (eq emacsvox-eat-verbosity 'normal)))))

(ert-deftest emacsvox-eat-background-monitoring-is-buffer-local-and-explicit ()
  "Background monitoring defaults off and its command clears old counts."
  (should-not
   (default-value 'emacsvox-eat-monitor-background-output))
  (with-temp-buffer
    (let ((major-mode 'eat-mode)
          submissions)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (should (emacsvox-eat-toggle-background-monitoring))
        (should emacsvox-eat-monitor-background-output)
        (setq emacsvox-eat--unread-output-count 4
              emacsvox-eat--background-output-pending-p t)
        (should-not (emacsvox-eat-toggle-background-monitoring -1)))
      (should-not emacsvox-eat-monitor-background-output)
      (should (= emacsvox-eat--unread-output-count 0))
      (should-not emacsvox-eat--background-output-pending-p)
      (should
       (equal
        (mapcar #'car (nreverse submissions))
        '("Background terminal monitoring enabled"
          "Background terminal monitoring disabled")))
      (with-temp-buffer
        (should-not emacsvox-eat-monitor-background-output)))))

(ert-deftest emacsvox-eat-mode-setup-installs-selection-monitor ()
  "EAT buffers observe selection changes for deferred unread reports."
  (with-temp-buffer
    (let (eat-terminal)
      (emacsvox-eat-mode-setup)
      (should
       (local-variable-p 'window-selection-change-functions))
      (should
       (memq #'emacsvox-eat--window-selection-changed
             window-selection-change-functions)))))

(ert-deftest emacsvox-eat-yank-feedback-is-target-aware ()
  "A nested EAT yank cannot duplicate its interactive xterm paste feedback."
  (let ((ems--interactive-fn-name 'eat-xterm-paste)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-compatibility-icon)
               (lambda (icon) (list 'icon icon)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (push (list content arguments) submissions))))
      ;; `eat-xterm-paste' can call `eat-yank' internally.  Only the outer
      ;; command owns the interactive marker and may announce the operation.
      (emacsvox--advice-eat-yank-after "never speak this secret")
      (should (eq ems--interactive-fn-name 'eat-xterm-paste))
      (emacsvox--advice-eat-xterm-paste-after
       '(xterm-paste "never speak this secret")))
    (should
     (equal
      submissions
      '(("Pasted clipboard input"
         (:facts
          (:role command-input
           :command-interaction-kind shell
           :events (object-changed)
           :command-input-origin copied)
          :module eat
          :occasion edit
          :compatibility-actions ((icon yank-object)))))))
    (should-not
     (string-match-p "never speak this secret"
                     (format "%S" submissions)))))

(ert-deftest emacsvox-eat-keyboard-yank-speaks-yanked-content ()
  "An interactive EAT keyboard yank presents the text sent to EAT once."
  (let ((ems--interactive-fn-name 'eat-yank)
        (eat-terminal 'terminal)
        submission)
    (cl-letf (((symbol-function 'emacsvox-aural-compatibility-icon)
               (lambda (icon) (list 'icon icon)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (setq submission (list content arguments)))))
      (emacsvox--advice-eat-term-send-string-as-yank-after
       eat-terminal (propertize "echo first\necho second" 'face 'bold))
      (emacsvox--advice-eat-yank-after))
    (should
     (equal
      submission
      '("echo first\necho second"
        (:facts
         (:role command-input
          :command-interaction-kind shell
          :events (object-changed)
          :command-input-origin copied)
         :module eat
         :occasion edit
         :compatibility-actions ((icon yank-object))))))))

(ert-deftest emacsvox-eat-line-bracketed-paste-confirms-only-an-insertion ()
  "Handle the actual line-mode binding without speaking or sending the draft."
  (dolist (keep '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (eat-mode)
        (setq-local buffer-read-only nil
                    eat-terminal (eat-term-make (current-buffer) (point-min)))
        (let ((xterm-store-paste-on-kill-ring keep)
              (kill-ring nil) (kill-ring-yank-pointer nil)
              (interprogram-cut-function nil)
              (event '(xterm-paste "private\nlines")) sent spoken)
          (unwind-protect
              (progn
                (eat-line-mode)
                (eat-term-set-parameter eat-terminal 'input-function
                                        (lambda (_ data) (push data sent)))
                (goto-char (point-max))
                (insert "before after")
                (backward-char 5)
                (cl-letf (((symbol-function 'emacsvox-aural-submit)
                           (lambda (text &rest _) (push text spoken))))
                  (let ((target (key-binding [xterm-paste])))
                    (pcase target
                      ('ignore
                       (funcall-interactively target event)
                       (should (equal (buffer-string) "before after"))
                       (should-not spoken))
                      ('xterm-paste
                       (funcall-interactively target event)
                       (should (equal (buffer-string) "before private\nlinesafter"))
                       (should (equal spoken '("Pasted into terminal draft")))
                       (setq spoken nil)
                       (funcall target event)
                       (should-not spoken)
                       (let ((yank-transform-functions (list (lambda (_) ""))))
                         (funcall-interactively target event)
                         (should-not spoken))
                       (let ((buffer-read-only t))
                         (should-error (funcall-interactively target event))
                         (should-not spoken)))
                      (_ (ert-fail (format "Unexpected paste command %S" target)))))
                  (should-not sent)))
            (emacsvox-eat--clear-transient-state)
            (let ((inhibit-read-only t)) (eat-term-delete eat-terminal))))))))

(ert-deftest emacsvox-eat-keyboard-yank-presents-only-transported-text ()
  "Match the text EAT sent after yank transformations, including bracketed paste."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let ((kill-ring (list "original clipboard"))
            (interprogram-paste-function nil)
            (yank-transform-functions (list (lambda (_) "public replacement")))
            sent speech)
        (unwind-protect
            (let ((kill-ring-yank-pointer kill-ring))
              (eat-term-set-parameter eat-terminal 'input-function
                                      (lambda (_ text) (push text sent)))
              (eat-term-process-output eat-terminal "\e[?2004h")
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _) (push text speech))))
                (call-interactively #'eat-yank)
                (should (equal sent '("\e[200~public replacement\e[201~")))
                (should (equal speech '("public replacement")))
                ;; Xterm paste can call eat-yank.  Only the outer command speaks.
                (let ((xterm-store-paste-on-kill-ring t)
                      (ems--interactive-fn-name 'eat-xterm-paste))
                  (eat-xterm-paste '(xterm-paste "nested clipboard")))
                (should (equal speech '("Pasted clipboard input" "public replacement")))))
          (emacsvox-eat--clear-transient-state)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-paste-feedback-covers-every-public-entry-point ()
  "Keyboard, kill-ring, xterm, and mouse paste paths have human labels."
  (dolist (target emacsvox-eat--yank-targets)
    (let ((expected (alist-get target emacsvox-eat--yank-labels))
          (ems--interactive-fn-name target)
          (kill-ring-yank-pointer nil)
          content)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (setq content text))))
        (funcall
         (intern (format "emacsvox--advice-%s-after" target))))
      (should (stringp expected))
      (should (equal content expected)))))

(defun emacsvox-eat-test--paste-output (paste updates &optional keyboard earlier)
  "Send PASTE and return the speech from it and the rendered UPDATES.
Each string is one settled update.  A list groups chunks in one update.
A list starting with `away' delivers any following chunks in the
background.  A list starting with `paste' sends another clipboard
paste.  The symbol `mute' turns speech off and on.  Other symbols
are keys sent to EAT.
With KEYBOARD, use an ordinary keyboard yank instead of xterm paste.
Leave any EARLIER output pending when the paste arrives."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let* ((kill-ring (list paste))
             (kill-ring-yank-pointer kill-ring)
             (interprogram-paste-function nil)
             (interprogram-cut-function nil)
             (yank-transform-functions nil)
             (xterm-store-paste-on-kill-ring nil)
             speech)
        (unwind-protect
            (progn
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (eat-semi-char-mode)
              (eat-term-resize eat-terminal 32 8)
              (emacsvox-eat-test--deliver-queued-output "\e[?2004h$ ")
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _) (push text speech)))
                        ((symbol-function 'tts-stop) #'ignore))
                (when earlier
                  (emacsvox-eat-test--process-chunks (list earlier)))
                (if keyboard
                    (call-interactively #'eat-yank)
                  (funcall-interactively #'eat-xterm-paste (list 'xterm-paste paste)))
                (dolist (event updates)
                  (cond
                   ((stringp event) (emacsvox-eat-test--deliver-queued-output event))
                   ((eq (car-safe event) 'paste)
                    (funcall-interactively #'eat-xterm-paste
                                           (list 'xterm-paste (cadr event))))
                   ((eq event 'mute)
                    (emacsvox-eat-toggle-autospeak 0)
                    (emacsvox-eat-toggle-autospeak 1))
                   ((eq (car-safe event) 'away)
                    (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                               (lambda () nil)))
                      (emacsvox-eat--check-foreground)
                      (dolist (chunk (cdr event))
                        (emacsvox-eat-test--deliver-queued-output chunk)))
                    (emacsvox-eat--check-foreground))
                   ((consp event)
                    (emacsvox-eat-test--process-chunks event)
                    (emacsvox-eat-test--finish-screen-burst))
                   (t (eat-self-input 1 event))))
                (nreverse speech)))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-paste-echo-is-not-a-progress-update ()
  "Status words in echoed input stay quiet while real progress still speaks."
  (dolist (updates '(("sample 20%") ("sample" " failed")))
    (let* ((text (apply #'concat updates))
           (events (append updates '(return "\r\nProgress 40%" "\rProgress 100%"))))
      (dolist (keyboard '(nil t))
        (should (equal (emacsvox-eat-test--paste-output text events keyboard)
                       (list (if keyboard text "Pasted clipboard input")
                             "Progress 40%" "Progress 100%")))))))

(ert-deftest emacsvox-eat-multiline-paste-echo-stays-out-of-output ()
  "Only a visible match can exclude further pasted lines from output."
  (dolist (keyboard '(nil t))
    (dolist (text '("one\ntwo\nthree" "one\n\nthree" "界\ncafé\n語"
                    "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\nten"
                    "one\na long row that goes past the right edge\nthree"))
      (let ((echo (string-replace "\n" "\r\n" text)))
        (should (equal (emacsvox-eat-test--paste-output
                        text (list echo 'return "\r\ntwo\r\nthree\r\n") keyboard)
                       (list (if keyboard
                                 (emacsvox-eat--bounded-output (split-string text "\n"))
                               "Pasted clipboard input")
                             "two\nthree"))))))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '(("one\r\n" "two\r\nthr" "ee")))
                 '("Pasted clipboard input")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '("one\r\ntwo\r\nthree\r\nresult\r\n"))
                 '("Pasted clipboard input" "result")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '("one\r\ntwo\r\nother\r\n"))
                 '("Pasted clipboard input" "two\nother")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo" '(return "one\r\ntwo\r\nfirst\r\nsecond\r\n"))
                 '("Pasted clipboard input" "first\nsecond")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '(("one\r\ntwo\r\n" "three\r\nresult\r\n"))
                  nil "\r\nprevious\r\n")
                 '("Pasted clipboard input" "previous\nresult")))
  ;; A reply can begin with the exact last line of the paste.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo" '("one\r\ntwo commands remain\r\n"))
                 '("Pasted clipboard input" "two commands remain")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo" '("\r\ntwo\r\n"))
                 '("Pasted clipboard input" "two"))))

(ert-deftest emacsvox-eat-paste-partial-echo-stays-quiet-across-bursts ()
  "A pause at any cell of a matching multiline echo does not disclose input."
  (dolist (data '(("one\ntwo\nthree" "one\ntwo\nthree")
                  ("one\n\nthree\n" "one\n\nthree\n")
                  ("界\ncafé\n語" "界\ncafé\n語")
                  ("one\n\ttwo\n" "one\n        two\n")
                  ("one\na line that will wrap at the right margin\nlast"
                   "one\na line that will wrap at the right margin\nlast")))
    (let* ((input (car data))
           (echo (cadr data))
           (chunks (mapcar (lambda (ch) (if (eq ch ?\n) "\r\n" (string ch))) echo)))
      (dolist (keyboard '(nil t))
        (let ((confirmation (if keyboard (string-replace "\t" " " input)
                              "Pasted clipboard input")))
          (should (equal (emacsvox-eat-test--paste-output
                          input (append chunks '(return "\r\nanswer\r\n")) keyboard)
                         (list confirmation "answer")))))
      (dotimes (index (1- (length chunks)))
        (let ((cut (1+ index)))
          (ert-info ((format "Split at %d of %d" cut (length chunks)))
            (should
             (equal (emacsvox-eat-test--paste-output
                     input (list (apply #'concat (seq-take chunks cut))
                                 (concat (apply #'concat (nthcdr cut chunks)) "\r\nanswer\r\n")))
                    '("Pasted clipboard input" "answer")))))))))

(ert-deftest emacsvox-eat-paste-partial-echo-preserves-independent-output ()
  "Keep earlier replies, prompts, errors and confirmed results in order."
  (dolist (entry '((("one\r\ntw" "o\r\nthree\r\nresult\r\n") "result")
                   (("one\r\nt" "imeout: ") "timeout: ")
                   (("one\r\n" "Which? ") "Which? ")
                   (("one\r\ntw" "o\r\nother\r\n") "two\nother")
                   (("one\r\ntwo\r\n" "three" return "\r\nreply\r\n") "reply")
                   (("one\r\ntw" (away) "o\r\nthree\r\nreply\r\n") "reply")))
    (should (equal (emacsvox-eat-test--paste-output "one\ntwo\nthree" (car entry)
                                          nil "\r\nprevious\r\n")
                   (list "Pasted clipboard input" "previous" (cadr entry)))))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '((away "one\r\nt") "w" "o\r\nthree\r\nreply\r\n"))
                 '("Pasted clipboard input" "reply"))))

(ert-deftest emacsvox-eat-paste-echo-is-not-a-question-or-menu ()
  "Never treat echoed prompts as questions, even across separate updates."
  (dolist (content '("? Private:" "Reading 44%"
                     "? Private › - Use arrow-keys. Return to submit.\n❯   First\n    Second\n"))
    (let* ((paste (concat "one\n" content))
           (echo (string-replace "\n" "\r\n" paste)))
      (should (equal (emacsvox-eat-test--paste-output paste (list echo))
                     '("Pasted clipboard input")))
      (should (equal (emacsvox-eat-test--paste-output
                      (concat paste "more")
                      (list echo "more" 'return "\r\n? Real question: "))
                     '("Pasted clipboard input" "Real question:"))))))

(ert-deftest emacsvox-eat-paste-echo-with-an-early-key ()
  "A key arriving during the paste must not expose its continuation."
  (dolist (updates '(("one\r\ntw" return "o\r\nthree\r\nanswer")
                     ("one\r\ntw" ?x "o\r\nth" "reex\r\nanswer")
                     ("one\r\ntw" ?\C-c "^C\r\nanswer")))
    (should (equal (emacsvox-eat-test--paste-output "one\ntwo\nthree" updates)
                   '("Pasted clipboard input" "answer")))))

(ert-deftest emacsvox-eat-paste-echo-survives-scrollback-trimming ()
  "Do not replay trimmed paste fragments or lose the following result."
  (let ((eat-term-scrollback-size 16))
    (dolist (last '("" "\n"))
      (let* ((line "wide 界 text that wraps in a narrow terminal")
             (paste (concat (string-join (make-list 15 line) "\n") last))
             (echo (mapcar (lambda (s) (string-replace "\n" "\r\n" s))
                           (seq-partition paste 17)))
             (reply (if (string-empty-p last) "\r\nresult\r\n" "result\r\n")))
        (should (equal (emacsvox-eat-test--paste-output paste (append echo (list 'return reply)))
                       '("Pasted clipboard input" "result")))))))

(ert-deftest emacsvox-eat-paste-echo-cannot-satisfy-a-completion ()
  "Tab during an echo stays quiet.  The next normal completion still speaks."
  (dolist (key '(tab 9 up backspace))
    (should (equal (emacsvox-eat-test--paste-output
                    "one\ntwo\nthree"
                    (list "one\r\ntw" key "o\r\nthree" 'return
                          "\r\n$ cd sr" 'tab "c/"))
                   '("Pasted clipboard input" "$ cd sr" "src/"))))
  ;; A navigation key adds no input to the blank row after a final newline.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\n" '("one\r\ntw" tab "o\r\n" return "answer\r\n"))
                 '("Pasted clipboard input" "answer"))))

(ert-deftest emacsvox-eat-overlapping-paste-echoes ()
  "Keep successive pastes private across a split echo and preserve the reply."
  (dolist (updates '(((paste "X\nY") "one\r\ntwo\r\nthreeX\r\nY" return "\r\nresult")
                     ("one\r\ntw" (paste "X\nY") "o\r\nthree" "X\r\nY" return "\r\nresult")
                     ("one\r\ntw" (paste "X\n? Private:")
                      "o\r\nth" "reeX\r\n" "? Pri" "vate:" return "\r\nresult")
                     ("one\r\ntw" (paste "X\nY\n") "o\r\nthreeX\r\nY\r\n" return "result")))
    (should (equal (emacsvox-eat-test--paste-output "one\ntwo\nthree" updates)
                   '("Pasted clipboard input" "Pasted clipboard input" "result"))))
  (should (equal
           (emacsvox-eat-test--paste-output
            "one\ntwo\nthree"
            '("one\r\ntw" (paste "X\nY") (paste "Z\nlast")
              "o\r\nthreeX\r\n" "YZ\r\nlast\r\nresult"))
           '("Pasted clipboard input" "Pasted clipboard input" "Pasted clipboard input" "result"))))

(ert-deftest emacsvox-eat-paste-echo-with-tab-stops ()
  "Recognise tabs expanded at the prompt and on subsequent rows."
  (dolist (keyboard '(nil t))
    (dolist (pair '(("\tone\ntwo\n" "      one\r\ntwo\r\n")
                    ("one\n\ttwo\n" "one\r\n        two\r\n")
                    ("echo\tone\necho\ttwo\n" "echo  one\r\necho    two\r\n")
                    ("a\t\tb\n界\tc\n" "a             b\r\n界      c\r\n")))
      (let* ((text (car pair))
             (echo (cadr pair))
             (expected (list (if keyboard
                                 (string-replace "\t" " " text)
                               "Pasted clipboard input")
                             "first\nlast")))
        (dolist (chunks (list echo (list (substring echo 0 -2) "\r\n")))
          (should (equal (emacsvox-eat-test--paste-output
                          text (list chunks 'return "first\r\nlast\r\n") keyboard)
                         expected))))))
  ;; Similar spacing alone does not prove this was an echo.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\n\ttwo\n" '("one\r\n       two\r\n"))
                 '("Pasted clipboard input" "       two"))))

(ert-deftest emacsvox-eat-paste-echo-after-an-interruption ()
  "Keep only the verified paste out of speech when automatic feedback resumes."
  (dolist (pause '((away) mute (away "one\r\ntw") (away "one\r\n" "tw")))
    (let* ((echo (if (cdr-safe pause) "o\r\nthree" "one\r\ntwo\r\nthree"))
           (events (list pause (concat echo "\r\nreply\r\n"))))
      (ert-info ((format "Pause %S" pause))
        (should (equal (emacsvox-eat-test--paste-output
                        "one\ntwo\nthree" events)
                       (append '("Pasted clipboard input")
                               (when (eq pause 'mute)
                                 '("Terminal automatic feedback disabled"
                                   "Terminal automatic feedback enabled"))
                               '("reply")))))))
  ;; Do not restore a discarded line count when the paste matches.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '((away) "one\r\ntwo\r\nthree\r\nreply\r\n")
                  nil "\r\nolder\r\n")
                 '("Pasted clipboard input" "reply")))
  ;; A different reply and background results must keep their usual treatment.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '((away) "one\r\ntwo\r\nother\r\n"))
                 '("Pasted clipboard input" "two\nother")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo" '((away "one\r\ntwo\r\nolder\r\n") "reply\r\n"))
                 '("Pasted clipboard input" "reply"))))

(ert-deftest emacsvox-eat-paste-result-after-an-interruption ()
  "Return can still start a reply on the empty row after switching terminals."
  (dolist (echo '(("one\r\ntwo\r\n" (away)) ((away "one\r\ntwo\r\n"))
                  ("one\r\ntwo\r\n" mute) ((away) "one\r\ntwo\r\n")))
    (ert-info ((format "Sequence %S" echo))
      (should (equal (car (last (emacsvox-eat-test--paste-output
                                 "one\ntwo\n"
                                 (append echo '(return "first\r\nlast\r\n")))))
                     "first\nlast"))))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\n" '("one\r\ntwo\r\n" (away "new> ")
                                 return "input\r\nreply\r\n"))
                 '("Pasted clipboard input" "reply"))))

(ert-deftest emacsvox-eat-paste-ending-in-newline-keeps-first-reply ()
  "Return after the empty final row of a paste can start a result there."
  (dolist (keyboard '(nil t))
    (dolist (text '("echo ok\n" "echo first\necho next\n" "echo ok\n\n"))
      (let ((result (if (string-match-p "next" text) "first\nnext" "ok")))
        (should (equal
                 (cdr (emacsvox-eat-test--paste-output
                       text (list (string-replace "\n" "\r\n" text) 'return
                                  (concat (string-replace "\n" "\r\n" result)
                                          "\r\n$ "))
                       keyboard))
                 (list (concat result "\n$ ")))))))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\n" '("one\r\n" "\e]0;title\a" return "answer\r\n"))
                 '("Pasted clipboard input" "answer")))
  ;; New input on that row still belongs to the command.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\n" '("one\r\n" ?x return "x\r\nanswer\r\n"))
                 '("Pasted clipboard input" "answer")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\n" '("one\r\n" "new prompt " return "input\r\nanswer\r\n"))
                 '("Pasted clipboard input" "new prompt " "answer"))))

(ert-deftest emacsvox-eat-paste-redraw-keeps-the-following-results ()
  "Bash can repaint a submitted paste in pieces before printing results."
  (dolist (text '("one\ntwo\nthree" "one\ntwo\n"))
    (let* ((echo (string-replace "\n" "\r\n" text))
           (redraw (concat "\e[2A\r$ " echo
                           (unless (string-suffix-p "\n" text) "\r\n")
                           "first\r\nlast\r\n$ ")))
      (dolist (split '(4 8 12 14 17))
        (ert-info ((format "Redraw of %S split at %d" text split))
          (should (equal (emacsvox-eat-test--paste-output
                          text (list echo 'return
                                     (list (substring redraw 0 split)
                                           (substring redraw split))))
                         '("Pasted clipboard input" "first\nlast\n$ ")))))
      ;; For a long paste Bash can clear the screen and move the prompt
      ;; before drawing the command again. The first result is still new.
      (should (equal (emacsvox-eat-test--paste-output
                      text (list (list "\e[2J$ one\r\n" (substring echo 5))
                                 'return (list (substring redraw 0 8)
                                               (substring redraw 8)))
                      nil "\r\nprevious\r\n$ ")
                     '("Pasted clipboard input" "first\nlast\n$ ")))
      ;; An unrelated replacement never proves that the input row is empty.
      (should (equal (emacsvox-eat-test--paste-output
                      text '("\e[2Jother\r\n" return "input\r\nanswer\r\n"))
                     '("Pasted clipboard input" "answer")))
      ;; Clearing or resetting the screen still loses the old boundary.
      (dolist (clear '("\e[2J\e[H" "\ec"))
        (should (equal (emacsvox-eat-test--paste-output
                        text (list echo 'return
                                   (list "\e[2A" clear "new\r\nmenu\r\n$ ")))
                       '("Pasted clipboard input")))))))

(ert-deftest emacsvox-eat-paste-redraw-pads-shorter-lines ()
  "Bash can move up through a blank row before repainting a paste."
  (dolist (example '(("one\n\nthree" "\e[A\e[A\r$ one\r\n\r\n\rthree\r\n")
                     ("one\nverylonglast" "\e[A\r$ one\r\nverylonglast\r\n")))
    (let* ((text (car example))
           (echo (string-replace "\n" "\r\n" text))
           (paint (concat (cadr example) "first\r\nlast\r\n$ ")))
      (dolist (split '(0 3 6 10 14))
        (ert-info ((format "Redraw of %S split at %d" text split))
          (let ((chunks (if (zerop split) paint
                          (list (substring paint 0 split) (substring paint split)))))
            (should (equal (emacsvox-eat-test--paste-output
                            text (list echo 'return chunks))
                           '("Pasted clipboard input" "first\nlast\n$ "))))))))
  ;; A new screen can also move the old boundary by inserting text.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\nverylonglast"
                  '("one\r\nverylonglast" return
                    "\e[A\r$ changed\r\nverylonglast\r\nmenu\r\n$ "))
                 '("Pasted clipboard input"))))

(ert-deftest emacsvox-eat-mouse-paste-protects-the-clicked-terminal ()
  "Select the destination before excluding a mouse paste from output speech."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let* ((destination (current-buffer))
             (event (list 'mouse-2 (list (selected-window) 1 '(1 . 1) 0)))
             (other (split-window-below))
             sent speech)
        (unwind-protect
            (cl-letf (((symbol-function 'gui-get-primary-selection)
                       (lambda () "sample"))
                      ((symbol-function 'gui-get-selection)
                       (lambda (&rest _) "sample"))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text speech))))
              (eat-term-set-parameter eat-terminal 'input-function
                                      (lambda (_ text) (push text sent)))
              (eat-semi-char-mode)
              (emacsvox-eat-test--deliver-queued-output "$ ")
              (dolist (target '(eat-mouse-yank-primary eat-mouse-yank-secondary))
                (with-temp-buffer
                  (set-window-buffer other (current-buffer))
                  (select-window other)
                  (let ((origin (current-buffer)))
                    (setq sent nil speech nil)
                    (funcall-interactively target event)
                    (should (eq destination (current-buffer)))
                    (should (equal sent '("sample")))
                    (emacsvox-eat-test--deliver-queued-output "sample")
                    (should (equal speech
                                   (list (alist-get target emacsvox-eat--yank-labels))))
                    (should-not (buffer-local-value
                                 'emacsvox-eat--output-skip-row-p origin))
                    (emacsvox-eat-test--deliver-queued-output "\r\nreply\r\n")
                    (should (equal (car speech) "reply"))))))
          (emacsvox-eat--clear-transient-state)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-paste-invalidates-completion-before-content-is-sent ()
  "Any terminal paste clears stale completion and character echo state."
  (with-temp-buffer
    (let ((eat-terminal 'terminal)
          (emacsvox-eat--completion-snapshot
           '(:screen (:text "private candidate")))
          (emacsvox-eat--completion-timer (run-at-time 60 nil #'ignore))
          (emacsvox-eat--recent-input '(0 ?x 9999999999.0)))
      (emacsvox-eat--before-terminal-paste eat-terminal "never speak this secret")
      (should-not emacsvox-eat--completion-snapshot)
      (should-not emacsvox-eat--completion-timer)
      (should-not emacsvox-eat--recent-input))))

(ert-deftest emacsvox-eat-line-history-navigation-is-native-and-target-aware ()
  "Explicit EAT line-history movement presents bounded editable input once."
  (with-temp-buffer
    (insert "prompt> ")
    (let ((input-start (point))
          (eat-terminal 'terminal)
          (selected-p t)
          submissions)
      (insert "git status")
      (cl-letf (((symbol-function 'eat-term-end)
                 (lambda (_terminal) input-start))
                ((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () selected-p))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox--advice-eat-line-previous-input-after)
        (should-not submissions)
        (setq ems--interactive-fn-name 'eat-line-previous-input)
        (emacsvox--advice-eat-line-previous-input-after)
        (should (= (length submissions) 1))
        (should (equal (caar submissions) "git status"))
        (should
         (equal
          (plist-get (cadar submissions) :facts)
          '(:role command-input
            :command-interaction-kind shell
            :events (focus-entered)
            :command-operation history-navigation
            :command-input-origin history)))
        (should (eq (plist-get (cadar submissions) :occasion) 'navigation))
        (should
         (eq (plist-get (cadar submissions) :delivery-policy) 'replaceable))
        (setq selected-p nil
              ems--interactive-fn-name 'eat-line-previous-input)
        (emacsvox--advice-eat-line-previous-input-after)
        (should (= (length submissions) 1))))))

(ert-deftest emacsvox-eat-history-counter-does-not-compete-with-input ()
  "Real history commands speak recalled input without a counter notification."
  (require 'emacsvox-advice)
  (with-temp-buffer
    (insert "prompt> ")
    (let ((input-start (point))
          (eat-terminal 'terminal)
          (eat--line-input-ring (make-ring 3))
          (eat--line-input-ring-index nil)
          (eat--line-stored-incomplete-input nil)
          (emacsvox-speak-messages t)
          (emacsvox-last-message nil)
          (ems--message-filter "\\`unrelated filtered message\\'")
          (inhibit-message nil)
          (last-command nil)
          message-text spoken notifications)
      (insert "unfinished command")
      (ring-insert eat--line-input-ring "older command")
      (ring-insert eat--line-input-ring "newer command")
      (cl-letf (((symbol-function 'eat-term-end)
                 (lambda (_terminal) input-start))
                ((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'current-message)
                 (lambda () message-text))
                ((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (emacsvox--message-around
                    (lambda ()
                      (setq message-text
                            (apply #'format-message format-string arguments)))
                    nil)))
                ((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-notify)
                 (lambda (text &rest _) (push text notifications)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest options)
                   (if (eq (plist-get options :lane) 'notification)
                       (push content notifications)
                     (push content spoken)))))
        (dolist (command '(eat-line-previous-input eat-line-previous-input
                           eat-line-next-input eat-line-next-input))
          (let ((ems--interactive-fn-name command))
            (funcall command 1)))
        (should (equal (nreverse spoken)
                       '("newer command" "older command" "newer command"
                         "unfinished command")))
        (should-not notifications)
        ;; The counter remains visible, and ordinary messages are still spoken.
        (should (equal message-text "Input restored"))
        (message "Unrelated message")
        (should (equal notifications '("Unrelated message")))
        (setq eat--line-input-ring (make-ring 1))
        (should-error (eat-line-previous-matching-input "." 1)
                      :type 'user-error)))))

(ert-deftest emacsvox-eat-history-isearch-presents-only-when-it-ends ()
  "EAT input-history Isearch defers feedback until its public end hook."
  (with-temp-buffer
    (insert "prompt> ")
    (let ((input-start (point))
          (eat-terminal 'terminal)
          (ems--interactive-fn-name 'eat-line-history-isearch-backward)
          submissions)
      (insert "selected history")
      (cl-letf (((symbol-function 'eat-term-end)
                 (lambda (_terminal) input-start))
                ((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox--advice-eat-line-history-isearch-backward-after)
        (should-not submissions)
        (should (memq #'emacsvox-eat--history-isearch-ended
                      isearch-mode-end-hook))
        (emacsvox-eat--history-isearch-ended)
        (should (equal (mapcar #'car submissions) '("selected history")))
        (should-not
         (memq #'emacsvox-eat--history-isearch-ended
               isearch-mode-end-hook))))))

(ert-deftest emacsvox-eat-prompt-navigation-presents-reached-line-once ()
  "Explicit EAT prompt navigation presents its reached buffer line."
  (with-temp-buffer
    (insert "old prompt> command\nresult\nnew prompt> ")
    (goto-char (point-min))
    (let ((eat-terminal 'terminal)
          (ems--interactive-fn-name 'eat-previous-shell-prompt)
          (selected-p t)
          submissions)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () selected-p))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox--advice-eat-previous-shell-prompt-after)
        (should (equal (mapcar #'car submissions)
                       '("old prompt> command")))
        (should
         (equal
          (plist-get (cadar submissions) :facts)
          '(:role command-prompt
            :command-interaction-kind shell
            :events (focus-entered)
            :command-operation prompt-navigation)))
        (should (eq (plist-get (cadar submissions) :occasion) 'navigation))
        (emacsvox--advice-eat-previous-shell-prompt-after)
        (should (= (length submissions) 1))
        (setq selected-p nil
              ems--interactive-fn-name 'eat-previous-shell-prompt)
        (emacsvox--advice-eat-previous-shell-prompt-after)
        (should (= (length submissions) 1))))))

(ert-deftest emacsvox-eat-reset-and-reload-feedback-is-semantic ()
  "Successful explicit reset and reload feedback use native transactions."
  (dolist (case
           '((eat-reset emacsvox--advice-eat-reset-after "Reset EAT")
             (eat-reload emacsvox--advice-eat-reload-after "Reloaded EAT")))
    (pcase-let ((`(,target ,advice ,expected) case))
      (let ((ems--interactive-fn-name target)
            submissions)
        (cl-letf (((symbol-function 'emacsvox-eat--install-advice) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest arguments)
                     (push (list content arguments) submissions))))
          (funcall advice)
          (should (equal (mapcar #'car submissions) (list expected)))
          (should
           (equal
            (plist-get (cadar submissions) :facts)
            '(:role command-interaction
              :command-interaction-kind shell
              :events (operation-completed))))
          (should (eq (plist-get (cadar submissions) :occasion)
                      'state-change)))))))

(ert-deftest emacsvox-eat-password-command-never-presents-secret-content ()
  "Protected EAT input clears snapshots and reports only its outcome."
  (with-temp-buffer
    (let ((eat-terminal 'test-terminal)
          (ems--interactive-fn-name 'eat-send-password)
          (secret "terminal-secret-sentinel")
          (emacsvox-eat--screen-snapshot
           '(:text "terminal-secret-sentinel"))
          (emacsvox-eat--last-screen-diff
           '(:text-change "terminal-secret-sentinel"))
          (emacsvox-eat--last-changed-screen
           '(:text "terminal-secret-sentinel"))
          (emacsvox-eat--last-likely-focus
           '(:kind highlight :text "terminal-secret-sentinel"))
          (emacsvox-eat--last-focus-presentation-identity
           '(highlight "terminal-secret-sentinel"))
          (emacsvox-eat--completion-snapshot
           '(:screen (:text "terminal-secret-sentinel")))
          (emacsvox-eat--deletion-intent
           '(:generation 0 :serial 1 :transported t
             :screen (:text "terminal-secret-sentinel")))
          (emacsvox-eat--deletion-timer
           (run-at-time 60 nil #'ignore))
          (emacsvox-eat--last-completion-output
           '(:rows ("terminal-secret-sentinel")))
          (emacsvox-eat--last-status-text "terminal-secret-sentinel")
          transported
          return-input
          submissions)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'read-passwd)
                 (lambda (&rest _)
                   (should emacsvox-eat--secure-input-active-p)
                   (should-not emacsvox-eat--screen-snapshot)
                   (should-not emacsvox-eat--completion-snapshot)
                   (should-not emacsvox-eat--deletion-intent)
                   (should-not emacsvox-eat--deletion-timer)
                   secret))
                ((symbol-function 'eat-term-send-string)
                 (lambda (terminal content)
                   (setq transported (list terminal content))))
                ((symbol-function 'eat-self-input)
                 (lambda (count event)
                   (setq return-input (list count event))))
                ((symbol-function 'emacsvox-aural-compatibility-icon)
                 (lambda (icon) (list 'icon icon)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (eat-send-password))
      (should (equal transported (list 'test-terminal secret)))
      (should (equal return-input '(1 return)))
      (should-not emacsvox-eat--secure-input-active-p)
      (should-not emacsvox-eat--screen-snapshot)
      (should-not emacsvox-eat--last-screen-diff)
      (should-not emacsvox-eat--last-changed-screen)
      (should-not emacsvox-eat--last-likely-focus)
      (should-not emacsvox-eat--last-focus-presentation-identity)
      (should-not emacsvox-eat--completion-snapshot)
      (should-not emacsvox-eat--deletion-intent)
      (should-not emacsvox-eat--deletion-timer)
      (should-not emacsvox-eat--last-completion-output)
      (should-not emacsvox-eat--last-status-text)
      (should
       (equal
        submissions
        '(("Secure terminal input sent"
           (:facts
            (:role command-interaction
             :command-interaction-kind shell
             :events (operation-completed))
            :module eat
            :occasion state-change
            :compatibility-actions ((icon task-done)))))))
      (should-not (string-match-p secret (format "%S" submissions))))))

(ert-deftest emacsvox-eat-password-resumes-with-fresh-output-once ()
  "Only the reply below the protected input row is automatic output."
  (dolist (case '((("\r\naccepted\r\nNext? ") ("accepted\nNext? "))
                   (("\r\nAgain? ") ("Again? "))
                   (("sample" "-input" "\r\ntry again\r\n") ("try again"))
                   (("sample-input\r\naccepted\r\n") ("accepted"))
                   (("sample-input" "\r\nnext\r\n") ("next"))
                   (("1" " 2%" "\r\nreply\r\n") ("reply"))
                   (("1" left " 2%" " 3%" "\r\nreply\r\n") ("reply") 40)
                   (("1" tab " 2%" " 3%" "\r\nreply\r\n") ("reply"))
                   (("sample" backspace "-input" "\r\nretry\r\n") ("retry"))
                   (("1" away " 2%" back " 3%" "\r\nreply\r\n") ("reply"))
                   ((away "sample\r\nreply\r\n" back) nil)
                   (("\e]51;e;B\e\\home$ \e]51;e;C\e\\") ("home$ "))
                   (("\r\n\e[8mhidden\e[0m\r\nanswer\r\n") ("      \nanswer"))))
    (with-temp-buffer
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let ((ems--interactive-fn-name 'eat-send-password)
            (foreground t)
            speech)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () foreground))
                      ((symbol-function 'emacsvox-eat--selected-buffer-p) #'always)
                      ((symbol-function 'emacsvox-eat--following-live-p) #'always)
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text speech)))
                      ((symbol-function 'read-passwd) (lambda (&rest _) "sample-input"))
                      ((symbol-function 'eat-term-send-string) #'ignore)
                      ((symbol-function 'tts-stop) #'ignore))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (setq-local emacsvox-eat-prompt-feedback 'text
                          eat-enable-shell-prompt-annotation nil
                          eat-enable-auto-line-mode nil
                          eat-query-before-killing-running-terminal nil)
              (setf (eat-term-parameter eat-terminal 'ui-command-function) #'eat--handle-uic)
              (emacsvox-eat--install-prompt-observer)
              (eat-term-resize eat-terminal (or (nth 2 case) 20) 5)
              ;; Use the queue so EAT applies the terminal field between
              ;; updates, including halfway through a wrapped echo.
              (emacsvox-eat-test--deliver-queued-output "Secure input> ")
              (setq speech nil)
              (eat-send-password)
              (should-not emacsvox-eat--screen-snapshot)
              (should (equal speech '("Secure terminal input sent")))
              (setq speech nil)
              (dolist (chunk (car case))
                (pcase chunk
                  ('away (setq foreground nil) (emacsvox-eat--check-foreground))
                  ('back (setq foreground t))
                  ((or 'left 'tab 'backspace)
                   (eat-self-input 1 chunk)
                   (should-not emacsvox-eat--completion-snapshot)
                   (should-not emacsvox-eat--deletion-intent))
                  (_ (emacsvox-eat-test--deliver-queued-output chunk))))
              (should (equal (nreverse speech) (cadr case)))
              (setq speech nil)
              (emacsvox-eat-test--deliver-queued-output "\r\nmore\r\n")
              (should (equal speech '("more"))))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-protect-unfinished-input-on-alternate-screen ()
  "An editing key must not speak a protected echo inside a multiplexer."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-eat--alternate-screen-editing t
                  emacsvox-character-echo t)
      (let (speech)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text speech)))
                      ((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char speech)))
                      ((symbol-function 'read-passwd) (lambda (&rest _) "sample"))
                      ((symbol-function 'tts-stop) #'ignore))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (eat-semi-char-mode)
              (eat-term-resize eat-terminal 40 5)
              (emacsvox-eat-test--deliver-queued-output "\e[?1049hEnter: ")
              (call-interactively #'eat-send-password)
              (setq speech nil)
              (emacsvox-eat-test--deliver-queued-output "sample")
              (eat-self-input 1 ?\C-w)
              (emacsvox-eat-test--deliver-queued-output "\e[6D\e[K")
              (should-not speech)
              (should-not emacsvox-eat--screen-snapshot)
              (emacsvox-eat-test--deliver-queued-output "\r\nnext> ")
              (eat-self-input 1 ?a)
              (emacsvox-eat-test--deliver-queued-output "a")
              (should (equal speech '(?a)))
              ;; Leaving the application is a boundary even without a newline.
              (call-interactively #'eat-send-password)
              (emacsvox-eat-test--deliver-queued-output "\e[?1049l")
              (should emacsvox-eat--screen-snapshot)
              (should-not (plist-get emacsvox-eat--screen-snapshot :alternate-screen)))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-password-cancellation-clears-secure-state ()
  "A quit from protected input is re-signalled after content-free cleanup."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'eat-send-password)
          (emacsvox-eat--screen-snapshot '(:text "stale secret"))
          submissions
          quit-seen)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-eat--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (condition-case nil
            (emacsvox--advice-eat-send-password-around
             (lambda ()
               (should emacsvox-eat--secure-input-active-p)
               (signal 'quit nil)))
          (quit (setq quit-seen t))))
      (should quit-seen)
      (should-not emacsvox-eat--secure-input-active-p)
      (should-not emacsvox-eat--screen-snapshot)
      (should
       (equal
        submissions
        '(("Secure terminal input cancelled"
           (:role command-interaction
            :command-interaction-kind shell
            :events (state-changed))
           state-change close-object)))))))

(ert-deftest emacsvox-eat-secure-input-suppresses-screen-observation ()
  "Terminal updates during protected input cannot capture or speak content."
  (with-temp-buffer
    (let ((emacsvox-eat--secure-input-active-p t)
          (emacsvox-eat--screen-snapshot '(:text "stale secret"))
          (emacsvox-eat--recent-input '(0 ?s 9999999999.0)))
      (cl-letf (((symbol-function 'emacsvox-eat--install-bell-observer)
                 #'ignore)
                ((symbol-function 'emacsvox-eat--observe-screen)
                 (lambda () (ert-fail "secure update captured the screen")))
                ((symbol-function 'emacsvox-eat--speak-input-correlated-update)
                 (lambda (&rest _)
                   (ert-fail "secure update reached input speech"))))
        (emacsvox-eat-update-hook))
      (should emacsvox-eat--secure-input-active-p)
      (should-not emacsvox-eat--screen-snapshot)
      (should-not emacsvox-eat--recent-input))))

(ert-deftest emacsvox-eat-terminal-selection-policy-never-speaks-payloads ()
  "Real EAT OSC 52 policy stays independent from speech and screen retention."
  (skip-unless (executable-find "cat"))
  (should (default-value 'eat-enable-kill-from-terminal))
  (should-not (default-value 'eat-enable-yank-to-terminal))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-selection*"))
        (remote-text "emacsvox-remote-selection-sentinel")
        (local-text "emacsvox-local-kill-sentinel")
        process terminal outgoing submissions)
    (unwind-protect
        (with-current-buffer buffer
          (eat-mode)
          (eat-exec
           buffer "emacsvox-eat-selection" (executable-find "cat") nil nil)
          (setq process (get-buffer-process buffer)
                terminal eat-terminal)
          ;; Preserve EAT's configured selection callback while capturing only
          ;; bytes that a permitted OSC 52 read sends back to the peer.
          (eat-term-set-parameter
           terminal 'input-function
           (lambda (_terminal text) (push text outgoing)))
          (let ((inhibit-read-only t))
            (eat-term-process-output terminal "$ ready")
            (eat-term-redisplay terminal))
          (setq emacsvox-eat--screen-snapshot
                (emacsvox-eat--capture-screen))
          (let ((kill-ring '("original kill"))
                (kill-ring-yank-pointer nil))
            (setq kill-ring-yank-pointer kill-ring)
            (cl-labels
                ((deliver
                  (payload)
                  (let ((inhibit-read-only t))
                    (eat-term-process-output terminal payload)
                    (eat-term-redisplay terminal))
                  (emacsvox-eat-update-hook)))
              (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                         (lambda () t))
                        ((symbol-function 'emacsvox-eat--following-live-p)
                         (lambda () t))
                        ((symbol-function 'emacsvox-aural-submit)
                         (lambda (content &rest arguments)
                           (push (list content arguments) submissions))))
                (let ((eat-enable-kill-from-terminal nil))
                  (deliver
                   (format
                    "\e]52;c;%s\e\\"
                    (base64-encode-string remote-text t)))
                  (should (equal kill-ring '("original kill"))))
                (let ((eat-enable-kill-from-terminal t))
                  (deliver
                   (format
                    "\e]52;c;%s\e\\"
                    (base64-encode-string remote-text t)))
                  (should (equal (car kill-ring) remote-text)))
                (setq outgoing nil)
                (let ((eat-enable-yank-to-terminal nil))
                  (deliver "\e]52;c;?\e\\")
                  (should (equal outgoing '("\e]52;c;\e\\"))))
                (kill-new local-text)
                (setq outgoing nil)
                (let ((eat-enable-yank-to-terminal t))
                  (deliver "\e]52;c;?\e\\")
                  (should
                   (equal
                    outgoing
                    (list
                     (format
                      "\e]52;c;%s\e\\"
                      (base64-encode-string local-text t))))))))
            (should-not submissions)
            (let ((retained
                   (format
                    "%S"
                    (list emacsvox-eat--screen-snapshot
                          emacsvox-eat--last-screen-diff
                          emacsvox-eat--last-changed-screen
                          emacsvox-eat--last-completion-output
                          emacsvox-eat--last-status-text))))
              (should-not (string-match-p (regexp-quote remote-text) retained))
              (should-not (string-match-p (regexp-quote local-text) retained)))
            (should-not
             (string-match-p
              (regexp-opt (list remote-text local-text))
              (buffer-substring-no-properties (point-min) (point-max))))))
      (when (and process (process-live-p process))
        (delete-process process)
        (accept-process-output process 0.1))
      (when (and terminal (eat-term-live-p terminal))
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (eat-term-delete terminal))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-mode-feedback-is-human-and-semantic ()
  "Eat mode feedback describes the resulting input mode without Lisp names."
  (let ((ems--interactive-fn-name 'eat-line-mode)
        submission)
    (cl-letf (((symbol-function 'emacsvox-aural-compatibility-icon)
               (lambda (icon) (list 'icon icon)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (setq submission (list content arguments)))))
      (emacsvox--advice-eat-line-mode-after))
    (should
     (equal
      submission
      '("Line input mode"
        (:facts
         (:role command-interaction
          :command-interaction-kind shell
          :events (state-changed))
         :module eat
         :occasion state-change
         :compatibility-actions ((icon button))))))))

(ert-deftest emacsvox-eat-toggle-mode-feedback-includes-resulting-state ()
  "EAT feature toggles say whether their human-readable state is enabled."
  (let ((ems--interactive-fn-name 'eat-blink-mode)
        (eat-blink-mode t)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest _)
                 (push content submissions))))
      (emacsvox--advice-eat-blink-mode-after)
      (setq eat-blink-mode nil
            ems--interactive-fn-name 'eat-blink-mode)
      (emacsvox--advice-eat-blink-mode-after))
    (should
     (equal
      (nreverse submissions)
      '("Terminal blinking enabled" "Terminal blinking disabled")))))

(ert-deftest emacsvox-eat-speaks-same-line-directory-completion ()
  "A quiesced terminal completion speaks its final path component."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions)
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output eat-terminal "$ ~/sr")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--capture-completion
             (eat-term-display-cursor eat-terminal))
            (let ((old
                   (plist-get emacsvox-eat--completion-snapshot :screen)))
              (eat-term-process-output eat-terminal "\r$ ~/src/")
              (eat-term-redisplay eat-terminal)
              (let* ((new (emacsvox-eat--capture-screen))
                     (diff (emacsvox-eat--screen-diff old new)))
                (cl-letf (((symbol-function 'emacsvox-aural-submit)
                           (lambda (content &rest arguments)
                             (push (list content arguments) submissions))))
                  (emacsvox-eat--screen-quiesced diff new))))
            (should-not emacsvox-eat--completion-snapshot)
            (should-not emacsvox-eat--completion-timer)
            (should (equal (caar submissions) "src/"))
            (should
             (equal (plist-get (cadar submissions) :facts)
                    '(:role candidate
                      :events (completion-input-updated)))))
        (emacsvox-eat--cancel-completion)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-multiline-completion-defers-to-quiesced-output ()
  "A candidate listing does not trigger arbitrary immediate cursor speech."
  (with-temp-buffer
    (insert "$ ~/sr")
    (let ((eat-terminal 'terminal)
          events)
      (cl-letf (((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) (point-marker)))
                ((symbol-function 'emacsvox-eat--capture-screen)
                 (lambda () '(:generation 0 :rows ("$ ~/sr"))))
                ((symbol-function 'emacsvox-eat--observe-screen) #'ignore)
                ((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push (list 'speak text) events)))
                ((symbol-function 'emacsvox-speak-line)
                 (lambda () (push '(line) events)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (char) (push (list 'char char) events))))
        (emacsvox--advice-eat-self-input-before 1 ?\t)
        (erase-buffer)
        (insert "src/ source/\n$ ~/src/")
        (emacsvox-eat-update-hook))
      (should emacsvox-eat--completion-snapshot)
      (should (timerp emacsvox-eat--completion-timer))
      (should-not events)
      (emacsvox-eat--cancel-completion))))

(defun emacsvox-eat-test--type (initial event reply &optional quiet reviewing)
  "Return character feedback for EVENT and REPLY on a real INITIAL display.
REPLY can be a list of separate updates.  The symbol expire advances
past the echo deadline.  QUIET disables typing echo.  REVIEWING leaves
point in scrollback."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-character-echo (not quiet)
                  emacsvox-word-echo nil)
      (let (speech)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char speech)))
                      ((symbol-function 'emacsvox-aural-submit) #'ignore))
              (eat-term-resize eat-terminal 10 4)
              (eat-term-process-output eat-terminal initial)
              (eat-term-redisplay eat-terminal)
              (goto-char (eat-term-display-cursor eat-terminal))
              (setq emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
              (emacsvox--advice-eat-self-input-before 1 event)
              (dolist (update (if (stringp reply) (list reply) reply))
                (if (eq update 'expire)
                    (when emacsvox-eat--recent-input
                      (setf (nth 2 emacsvox-eat--recent-input) 0))
                  (eat-term-process-output eat-terminal update)
                  (eat-term-redisplay eat-terminal)
                  (goto-char (if reviewing (point-min) (eat-term-display-cursor eat-terminal)))
                  (emacsvox-eat-update-hook)
                  (emacsvox-eat-test--finish-screen-burst)))
              (emacsvox-eat-update-hook)
              (should-not emacsvox-eat--recent-input)
              (nreverse speech))
          (emacsvox-eat--clear-transient-state)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-input-correlates-immediate-cursor-feedback ()
  "Read only visible matching echoes, once, including the last column."
  (dolist (case '(("$ " ?x "x") ("$ " ?Z "Z") ("$ " ?界 "界")
                  ("123456789" ?Z "Z") ("12345678" ?界 "界")
                  ("1234567890" ?x "x") ("abc\e[D" ?b "\e[@b")))
    (ert-info ((format "Echo %S" case))
      (should (equal (apply #'emacsvox-eat-test--type case) (list (cadr case)))))))

(ert-deftest emacsvox-eat-input-waits-through-nonprinting-updates ()
  "A title, partial escape or cursor shape can arrive before the real echo."
  (dolist (reply '(("\e]0;working\a" "x")
                   ("\e]" "0;working\a" "x")
                   ("\e[?25l" "\e[?25hx")))
    (should (equal (emacsvox-eat-test--type "$ " ?x reply) '(?x))))
  (dolist (reply '(("\e]0;working\a" expire "x")
                   ("\e[D" "x")
                   ("z" "x")
                   ("\e[?1049h" "\e[?1049lx")))
    (should-not (emacsvox-eat-test--type "$ " ?x reply))))

(ert-deftest emacsvox-eat-input-skips-unrelated-changes ()
  "A redraw, movement or different response is insufficient evidence of echo."
  (dolist (case '(("$ x" ?x ("\e]0;title\a" expire)) ("$ xy" ?x "\e[D")
                  ("$ x" ?x "\e7\e[2;1Hasync\e8")
                  ("$ " ?x "Z") ("$ " f2 "menu")
                  ("$ " ?x "x" nil t) ("\e[?1049hApp" ?x "x")))
    (ert-info ((format "Unmatched %S" case))
      (should-not (apply #'emacsvox-eat-test--type case)))))

(ert-deftest emacsvox-eat-input-respects-disabled-character-echo ()
  "Typing preferences apply independently of automatic output."
  (should-not (emacsvox-eat-test--type "$ " ?x "x" t)))

(ert-deftest emacsvox-eat-space-speaks-only-the-character ()
  "A correlated Space never falls back to speaking the prompt and line."
  (cl-letf (((symbol-function 'emacsvox-speak-line)
             (lambda () (ert-fail "Space spoke the whole line"))))
    (should (equal (emacsvox-eat-test--type "$ a" ?\s " ") '(32)))
    (should (equal (emacsvox-eat-test--type "prompt> a" ?\s " ") '(32)))))

(defun emacsvox-eat-test--echo-space (prompt input chars words &optional reply keys)
  "Capture feedback after INPUT following PROMPT in a ten-column terminal.
INPUT is a rendered string or a sequence of (EVENT . RESPONSE) pairs.
CHARS and WORDS select the independent echo preferences.  KEYS defaults
to one Space.  REPLY overrides the rendered response to KEYS with
one string or a list of separate updates.  Numbers in the list advance
the simulated clock by that many seconds."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-character-echo chars
                  emacsvox-word-echo words)
      ;; A busy test runner must not turn an immediate echo into a late reply.
      (let ((clock (symbol-function 'float-time)) (now (float-time)) speech)
        (unwind-protect
            (cl-letf (((symbol-function 'float-time)
                       (lambda (&optional time) (if time (funcall clock time) now)))
                      ((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char speech)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text speech))))
              (eat-term-resize eat-terminal 10 5)
              (eat-term-process-output eat-terminal prompt)
              (eat-term-redisplay eat-terminal)
              (goto-char (eat-term-display-cursor eat-terminal))
              (setq emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (dolist (step (cond ((listp input) input)
                                  ((> (length input) 0)
                                   (list (cons (aref input 0) input)))))
                (eat-self-input 1 (car step))
                (emacsvox-eat-test--deliver-queued-output (cdr step)))
              (setq speech nil)
              (mapc (lambda (key) (eat-self-input 1 key)) (or keys " "))
              (dolist (update (if (consp reply) reply (list (or reply keys " "))))
                (if (numberp update)
                    (cl-incf now update)
                  (emacsvox-eat-test--deliver-queued-output update)))
              (nreverse speech))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-input-tracks-wrapped-words-after-scrolling ()
  "Keep the prompt out of word echo as typing scrolls earlier rows away."
  (let ((prompt "1\r\n2\r\n3\r\n4\r\n$ "))
    (dolist (eat-term-scrollback-size '(131072 28))
      (dolist (case '(("xxxxxxxx build" "build")
                      ("xxxx wrapped_word" "wrapped_word")
                      ("xxxxxxxx build next" "next")
                      ("xxxxxx界 build" "build")))
        (ert-info ((format "Scrollback %S, input %s" eat-term-scrollback-size (car case)))
          (should (equal
                   (emacsvox-eat-test--echo-space prompt (car case) nil t)
                   (cdr case)))))
      (should (equal
               (emacsvox-eat-test--echo-space prompt "xxxx " nil t nil "build ")
               '("build")))
      (should-not
       (emacsvox-eat-test--echo-space prompt "xxxx " nil t "wrong " "build ")))
    ;; Trimming the entire scrolled row preserves the old display position.
    (let ((eat-term-scrollback-size 23))
      (should (equal (emacsvox-eat-test--echo-space prompt "xxxxxxxx build" nil t)
                     '("build"))))
    ;; More text leaves than arrives in this single grouped echo.
    (let ((eat-term-scrollback-size 20))
      (should (equal (emacsvox-eat-test--echo-space
                      "123456789\r\n2\r\n3\r\n4\r\n$ " "xxxx " nil t nil "build ")
                     '("build"))))
    ;; Insufficient retained text cannot confirm where input began.
    (let ((eat-term-scrollback-size 5))
      (should-not (emacsvox-eat-test--echo-space prompt "xxxxxxxx build" nil t)))))

(ert-deftest emacsvox-eat-wrapped-word-echo-requires-a-timely-space ()
  "Keep the last word through a scroll, but reject a late Space."
  (let ((eat-term-scrollback-size 28)
        (prompt "1\r\n2\r\n3\r\n4\r\n$ "))
    (should (equal (emacsvox-eat-test--echo-space
                    prompt "xxxxxxxx build next" nil t '(0.5 " "))
                   '("next")))
    (should-not (emacsvox-eat-test--echo-space
                 prompt "xxxxxxxx build next" nil t '(0.51 " ")))))

(ert-deftest emacsvox-eat-typing-recovers-after-interrupt ()
  "An interrupted command can end without Return and leave a new prompt."
  (dolist (prompt '("$ " "1\r\n2\r\n3\r\n4\r\n$ "))
    (let ((steps '((?o . "old") (?\C-c . "^C\r\nnew> "))))
      (should (equal (emacsvox-eat-test--echo-space
                      prompt (append steps '((?g . "go"))) nil t)
                     '("go")))
      (should (equal (emacsvox-eat-test--echo-space prompt steps nil t nil "go ")
                     '("go")))
      (should (equal (emacsvox-eat-test--echo-space prompt steps t nil nil "abc")
                     '("abc")))))
  ;; Another program might ignore the interrupt and keep the same input.
  (should (equal (emacsvox-eat-test--echo-space
                  "$ " '((?g . "go") (?\C-c . "\e]0;title\a")) nil t)
                 '("go"))))

(ert-deftest emacsvox-eat-input-echo-at-an-immediate-wrap ()
  "The last echoed cell can precede a wrap and a cursor at column zero."
  (dolist (case '(("123456789" ?x "x \r") ("12345678" ?界 "界 \r")))
    (should (equal (apply #'emacsvox-eat-test--type case) (list (cadr case)))))
  (should (equal (emacsvox-eat-test--echo-space "$ " "command" nil t "  \r")
                 '("command")))
  (should (equal (emacsvox-eat-test--echo-space "$ " "com" nil t "mand  \r" "mand ")
                 '("command")))
  (should-not (emacsvox-eat-test--type "123456789" ?x "x\r\n"))
  (should-not (emacsvox-eat-test--type "123456789" ?x "\e[8mx\e[0m \r"))
  (should-not (emacsvox-eat-test--echo-space "$ " "command" nil t " \r\n")))

(ert-deftest emacsvox-eat-space-completes-a-word-on-a-wrapped-blank ()
  "Bash can prefill a blank and then move over it in response to Space."
  (dolist (chars '(nil t))
    (should (equal (emacsvox-eat-test--echo-space "$ " "go build \r" chars t)
                   '("build"))))
  ;; Neither a hard break nor a move through the middle of the row
  ;; confirms a word, even when both forms of typing echo are enabled.
  (dolist (case '(("go build\r\n \r" t t)
                  ("build \e[D" t t)
                  ("go build \r" t nil)
                  ("go build  \r" t t "\e[2C")
                  ("go build \r" t t "\e[C" "x")
                  ("go build \r" t t "\e[C" "x ")
                  ("go build\e[8m \e[0m\r" t t "\e[C")
                  ("go build \r" t t "\e[C" "  ")))
    (should-not (apply #'emacsvox-eat-test--echo-space "$ " case))))

(ert-deftest emacsvox-eat-space-echoes-only-a-visible-input-word ()
  "Word echo has precedence at a verified Space and works without key echo."
  (dolist (case '(("$ " "build" t t ("build"))
                  ("Name" "build" nil t ("build"))
                  ("$ " "build" t nil (32))
                  ("$ " "build" nil nil nil)
                  ("$ " "café" t t ("café"))
                  ("$ " "界" t t ("界"))
                  ("$ " "file_id" t t ("file_id"))
                  ("$ " "wrap_here" t t ("wrap_here"))
                  ("$ " "12345678" t t ("12345678"))
                  ("1234567890" "build" nil t ("build"))
                  ("1234567890\r\n$ " "build" nil t ("build"))
                  ("$ " "123456界" nil t ("123456界"))
                  ("$ " "wrapped_word" nil t ("wrapped_word"))
                  ("$ " "two words" t t ("words"))
                  ("Name" "" t t (32))
                  ("$ " "build " t t (32))
                  ("$ " "build!" t t (32))
                  ("$ " "\e[8mhidden\e[0m" nil t nil)
                  ("$ " "a\e[8mb\e[0mc" t t (32))))
    (pcase-let ((`(,prompt ,input ,chars ,words ,expected) case))
      (ert-info ((format "Echo case %S" case))
        (should (equal (emacsvox-eat-test--echo-space prompt input chars words)
                       expected))))))

(ert-deftest emacsvox-eat-space-never-echoes-an-unrelated-response ()
  "An unrelated reply ending in a space is not a completed input word."
  (should-not (emacsvox-eat-test--echo-space "Name" "" nil t "other "))
  (should-not (emacsvox-eat-test--echo-space "$ " "12345678" nil t "\r\n "))
  (should-not (emacsvox-eat-test--echo-space "$ " "build" nil t " response "))
  (should-not (emacsvox-eat-test--echo-space "$ " "build" nil t "\r$ wrong ")))

(ert-deftest emacsvox-eat-input-groups-only-matching-visible-echoes ()
  "Combine rapid echoed keys once, with independent word and character echo."
  (dolist (case '(("" "abc" t nil ("abc"))
                  ("" "abc" nil t nil)
                  ("" "abc" nil nil nil)
                  ("" "   " t nil ("3 spaces"))
                  ("" "build " nil t ("build"))
                  ("" "bee dee " nil t ("bee dee"))
                  ("" "bee dee " t t ("bee dee"))
                  ("" "bee dee" nil t ("bee"))
                  ("bu" "ild " nil t ("build")) ; codespell:ignore bu
                  ("bu" "ild go" t t ("build go")) ; codespell:ignore bu
                  ("bu" "ild go" t nil ("ild go")) ; codespell:ignore bu
                  ("" "two   words " nil t ("two words"))
                  ("" "café 界 " nil t ("café 界"))
                  ("" "wrapped_word " nil t ("wrapped_word"))
                  ("" "abc " nil t nil "xyz ")
                  ("" "abc " nil t nil "ab ")
                  ("" "abc " nil t nil "\e[8mabc\e[0m ")
                  ("" "abc" t nil nil "\e[8mabc\e[0m")
                  ;; A real line break starts output of its own.
                  ("" "abc " nil t ("c ") "ab\r\nc ")
                  ("bu" "ild --flag " t t ("build --flag")) ; codespell:ignore bu
                  ("a" "-b " t t ("-b"))))
    (pcase-let ((`(,prior ,keys ,chars ,words ,expected . ,reply) case))
      (ert-info ((format "Echo group %S" case))
        (should (equal
                 (emacsvox-eat-test--echo-space "$ " prior chars words (car reply) keys)
                 expected))))))

(ert-deftest emacsvox-eat-grouped-input-survives-separate-screen-updates ()
  "A split echo can confirm all pending keys without repeating a prefix."
  (dolist (case '(("build " ("build" " ") nil t ("build"))
                  ("bee dee " ("bee " "dee" " ") nil t ("bee dee"))
                  ("abc" ("a" "b" "c") t nil ("abc"))
                  ("aba" ("a" "ba") t nil ("aba"))
                  ("café 界 " ("caf" "é 界" " ") nil t ("café 界")) ; codespell:ignore caf
                  ("wrapped_word " ("wrap" "ped_" "word ") nil t ("wrapped_word"))
                  ("echo " ("ec" "\e]0;title\a" "ho ") nil t ("echo"))
                  ("echo " ("ac" "ho ") nil t nil)
                  ("echo " ("\e[8mec\e[0m" "ho ") nil t nil)))
    (pcase-let ((`(,keys ,updates ,chars ,words ,expected) case))
      (ert-info ((format "Echo updates %S" case))
        (should (equal (emacsvox-eat-test--echo-space "$ " "" chars words updates keys)
                       expected))))))

(ert-deftest emacsvox-eat-input-concealed-echo-stays-silent ()
  "Do not disclose a concealed echo or announce a redacted blank as input."
  (should-not (emacsvox-eat-test--type "$ " ?Z "\e[8mZ\e[0m"))
  (should-not (emacsvox-eat-test--type "$ " ?\s "\e[8m \e[0m")))

(ert-deftest emacsvox-eat-prompt-navigation-reads-only-visible-text ()
  "A prompt reached in scrollback cannot disclose concealed cells."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (ems--interactive-fn-name 'eat-previous-shell-prompt)
          speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p) #'always)
                    ((symbol-function 'emacsvox-eat--submit)
                     (lambda (text &rest _) (push text speech))))
            (eat-term-resize eat-terminal 40 2)
            (eat-term-process-output
             eat-terminal "A界> \e[8mHIDDEN\e[0m end\r\none\r\ntwo\r\n")
            (eat-term-redisplay eat-terminal)
            (goto-char (point-min))
            (should (< (point) (eat-term-display-beginning eat-terminal)))
            (emacsvox--advice-eat-previous-shell-prompt-after)
            (should (equal speech '("A界>        end"))))
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-asynchronous-update-has-no-immediate-cursor-speech ()
  "Process output without recent input waits for semantic quiesced delivery."
  (with-temp-buffer
    (insert "background result")
    (let ((eat-terminal 'terminal)
          (emacsvox-eat--pending-screen-diff '(:changes (text)))
          events)
      (cl-letf (((symbol-function 'emacsvox-eat--observe-screen) #'ignore)
                ((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) (point-marker)))
                ((symbol-function 'emacsvox-speak-line)
                 (lambda () (push '(line) events)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (char) (push (list 'char char) events))))
        (emacsvox-eat-update-hook))
      (should-not events))))

(ert-deftest emacsvox-eat-input-recording-excludes-submit-and-completion ()
  "Raw actions and Tab clear echo state; printable input remains correlated."
  (with-temp-buffer
    (let ((eat-terminal 'terminal))
      (emacsvox--advice-eat-self-input-before 1 ?x)
      (should (= (cadr emacsvox-eat--recent-input) ?x))
      (dolist (event
               `(8 10 11 13 127 linefeed return backspace delete deletechar
                 ,(aref (kbd "M-d") 0)))
        (setq emacsvox-eat--recent-input '(0 ?x 9999999999.0))
        (emacsvox--advice-eat-self-input-before 1 event)
        (should-not emacsvox-eat--recent-input))
      (cl-letf (((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) nil)))
        (emacsvox--advice-eat-self-input-before 1 ?\t))
      (should-not emacsvox-eat--recent-input))))

(ert-deftest emacsvox-eat-raw-input-actions-normalize-without-content ()
  "Return and deletion events normalize without retaining their raw event."
  (dolist (event '(10 13 linefeed return))
    (should (eq (emacsvox-eat--raw-input-action event) 'submit)))
  (dolist (event '(127 backspace C-backspace))
    (should (eq (emacsvox-eat--raw-input-action event) 'backspace)))
  (dolist (event '(?\C-w ?\C-u ?\M-\d M-backspace))
    (should (eq (emacsvox-eat--raw-input-action event) 'backward-kill)))
  (should (eq (emacsvox-eat--raw-input-action ?\C-d) 'delete-or-eof))
  (dolist (event '(delete deletechar C-delete M-deletechar))
    (should (eq (emacsvox-eat--raw-input-action event) 'delete)))
  (dolist (event `(11 ,(aref (kbd "C-k") 0) ,(aref (kbd "M-d") 0)))
    (should (eq (emacsvox-eat--raw-input-action event) 'kill)))
  (dolist (event '(nil 8 tab escape ?x))
    (should-not (emacsvox-eat--raw-input-action event))))

(ert-deftest emacsvox-eat-raw-input-parses-fresh-key-symbols ()
  "Raw input actions do not depend on a previously parsed key event."
  (dolist (case '(("return" . submit) ("C-backspace" . backspace)
                  ("M-deletechar" . delete) ("tab" . nil)))
    (ert-info ((car case))
      (should (eq (emacsvox-eat--raw-input-action (make-symbol (car case)))
                  (cdr case))))))

(ert-deftest emacsvox-eat-raw-deletion-cannot-speak-adjacent-screen-text ()
  "A deletion key clears the legacy character-correlation path."
  (with-temp-buffer
    (insert "secret-adjacent-text")
    (let ((emacsvox-eat--generation 3)
          (emacsvox-eat--pending-screen-diff '(:changes (text)))
          events)
      (emacsvox--advice-eat-self-input-before 1 'backspace)
      (cl-letf (((symbol-function 'emacsvox-speak-line)
                 (lambda () (push 'line events)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (character) (push character events))))
        (emacsvox-eat--speak-input-correlated-update (point) nil emacsvox-eat--pending-screen-diff))
      (should-not emacsvox-eat--recent-input)
      (should-not events))))

(ert-deftest emacsvox-eat-ambiguous-deletion-is-action-only-and-semantic ()
  "An ambiguous rendered deletion produces a replaceable tone transaction."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 7)
          (emacsvox-eat--deletion-intent
           '(:generation 7 :serial 3 :action backspace
             :transported t :deadline 9999999999.0))
          submission)
      (cl-letf (((symbol-function 'emacsvox-eat--raw-input-feedback-eligible-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-eat--expire-deletion (current-buffer) 7 3))
      (should-not emacsvox-eat--deletion-intent)
      (should-not emacsvox-eat--deletion-timer)
      (should
       (equal
        (plist-get submission :facts)
        '(:role command-input
          :command-interaction-kind shell
          :events (object-changed)
          :command-input-origin current
          :edit-operation deletion)))
      (should (eq (plist-get submission :module) 'eat))
      (should (eq (plist-get submission :occasion) 'edit))
      (should (eq (plist-get submission :delivery-policy) 'replaceable))
      (let ((key (plist-get submission :replacement-key)))
        (should (eq (car key) 'eat))
        (should (eq (cadr key) 'deletion))
        (should (integerp (nth 2 key)))
        (should (= (nth 3 key) 7)))
      (setq emacsvox-eat--deletion-intent
            '(:generation 7 :serial 4 :action delete
              :transported t :deadline 9999999999.0)
            submission nil)
      (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-eat--expire-deletion (current-buffer) 7 3))
      (should (= (plist-get emacsvox-eat--deletion-intent :serial) 4))
      (should-not submission)
      (emacsvox-eat--cancel-deletion))))

(ert-deftest emacsvox-eat-alternate-editing-follows-verified-terminal-input ()
  "Opt in for one shell inside an application display without enabling output."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-character-echo t
                  emacsvox-word-echo t)
      (let (feedback)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char feedback)))
                      ((symbol-function 'emacsvox-speak-edit-operation)
                       (lambda (operation) (push operation feedback)))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest _) (push 'cue feedback)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text feedback))))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (eat-semi-char-mode)
              (eat-term-resize eat-terminal 40 5)
              (cl-labels
                  ((send (keys output)
                     (setq feedback nil)
                     (mapc (lambda (key) (eat-self-input 1 key)) keys)
                     (when output (emacsvox-eat-test--deliver-queued-output output))
                     (emacsvox-eat--expire-deletion
                      (current-buffer) emacsvox-eat--generation emacsvox-eat--deletion-serial)
                     (nreverse feedback)))
                (send nil "\e[?1049h\e[5;1H[session]\e[H$ ")
                (should-not (send "a" "a"))
                (should-not (send [left] "\b"))
                (should-not (send [delete] "\e[K"))
                (should (emacsvox-eat-toggle-alternate-screen-editing))
                (should (equal (send "bee" "bee") '("bee")))
                (should (equal (send " " " ") '("bee")))
                (should (equal (send "x" "x") '(?x)))
                (should (equal (send [left] "\b") '("x")))
                (should (equal (send [right] "\e[C") '("End of terminal row")))
                (should (equal (send [left] "\b") '("x")))
                (should (equal (send (kbd "M-b") "\e[4D") '("bee")))
                (should (equal (send (kbd "M-f") "\e[3C") '("bee")))
                (should (equal (send [right] "\e[C") '("x")))
                (should (equal (send [delete] "\e[K") '(deletion ?x)))
                (should (equal (send "\C-w" "\e[4D\e[K") '("bee ")))
                (should-not (send [backspace] nil))
                (should-not (send [delete] "\e[5;1HUpdated\e[1;3H"))
                (should-not (send "x" "extra x"))
                (should-not (send "y" "\e[8my\e[m"))
                (should-not (send nil "\r\nquiet output\r\n$ "))
                (eat-self-input 1 ?z)
                (should-not (emacsvox-eat-toggle-alternate-screen-editing 0))
                (should-not (send nil "z"))
                (should (emacsvox-eat-toggle-alternate-screen-editing 1))
                (let ((emacsvox-eat-application-profile 'vim))
                  (should-not (emacsvox-eat--raw-input-feedback-eligible-p)))
                (let ((emacsvox-eat--secure-input-active-p t))
                  (should-not (emacsvox-eat--raw-input-feedback-eligible-p)))
                (emacsvox-eat--advance-generation)
                (should (eq emacsvox-eat--alternate-screen-editing 'automatic))))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(defun emacsvox-eat-test--alternate-output (before &rest steps)
  "Render BEFORE in EAT and return speech from input and output STEPS.
Each string is a separately settled reply.  Other steps act in the terminal."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-eat--alternate-screen-output t)
      (let (events)
        (unwind-protect
            (cl-letf (((symbol-function 'tts-stop) #'ignore)
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest args)
                         (when (eq (plist-get args :module) 'eat)
                           (push 'cue events))))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args)
                         (when (eq (plist-get args :module) 'eat)
                           (push text events)))))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (eat-semi-char-mode)
              (eat-term-resize eat-terminal 40 6)
              (emacsvox-eat-test--deliver-queued-output
               (concat "\e[?1049h\e[6;1H[session]\e[H" before))
              (setq events nil)
              (dolist (step steps)
                (cond ((stringp step) (emacsvox-eat-test--deliver-queued-output step))
                      ((eq step 'return) (eat-self-input 1 ?\r))
                      (t (funcall step))))
              (nreverse events))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-alternate-output-needs-enter-and-the-returning-prompt ()
  "Read the reply followed by the prompt once, even on a split redraw."
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ echo hello" 'return "\r\nhello\r\nhost$ ")
                 '("hello" "host$ ")))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ " 'return "\r\nhost$ ")
                 '("host$ ")))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ " 'return "echo fast\r\nfirst" "\r\nsecond\r\nho" "st$ "
                  "\e[6;1H[updated]\e[4;7H" "\r\nunrelated\r\nhost$ ")
                 '("first\nsecond" "host$ ")))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ echo hello" "\r\nhello\r\nhost$ "))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ cat" 'return "\r\nwaiting for input\r\n"))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ vim" 'return "\r\nsome file\r\nother$ ")))

(ert-deftest emacsvox-eat-alternate-output-after-clear ()
  "Announce the returning prompt once, even when clear erases its own echo."
  (let ((emacsvox-eat--alternate-screen-editing t)
        (submit-line (lambda ()
                       (eat-line-mode)
                       (goto-char (point-max))
                       (insert "clear")
                       (eat-line-send-input))))
    (dolist (history '("" "earlier\r\n"))
      (should (equal (emacsvox-eat-test--alternate-output
                      (concat history "host$ clear") 'return
                      "\e[H\e[2K\e[2;1H\e[K\e[H" "host$" " "
                      "\e[6;1H[updated]\e[1;7H")
                     '("host$ ")))
      (should (equal (emacsvox-eat-test--alternate-output
                      (concat history "host$ ") submit-line
                      "\e[H\e[2K\e[2;1H\e[K\e[Hhost$ ")
                     '("host$ ")))))
  (should (equal (emacsvox-eat-test--alternate-output
                  "$ clear" (lambda () (setq emacsvox-eat-prompt-feedback 'earcon))
                  'return "\e[H\e[J$ ")
                 '(cue)))
  (pcase-dolist (`(,input ,reply)
                 '(("host$ run" "host$ ")
                   ("host$ echo clear" "host$ ")
                   ("host$ clear" "other$ ")
                   ("host$ ask\r\nAmount> clear" "Amount> ")
                   ("host$ clear" "host$ \r\nother pane\e[1;7H")))
    (should-not (emacsvox-eat-test--alternate-output
                 input 'return (concat "\e[H\e[J" reply)))))

(ert-deftest emacsvox-eat-alternate-inline-completion ()
  "Read a field extended by Tab at a shell prompt, without the prompt."
  (let ((enable (lambda () (setq emacsvox-eat--alternate-screen-editing t)))
        (tab (lambda () (eat-self-input 1 ?\t))))
    (should (equal (emacsvox-eat-test--alternate-output
                    "host$ cd sr" enable tab "c/")
                   '("src/")))
    (should (equal (emacsvox-eat-test--alternate-output
                    "host$ cd ~/sr" enable tab "c/")
                   '("src/")))
    (should-not (emacsvox-eat-test--alternate-output "host$ cd sr" tab "c/"))
    (should-not (emacsvox-eat-test--alternate-output "Search: sr" enable tab "c/"))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ cd sr" enable tab "\e[6;1H[updated]\e[1;12H"))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ cd sr" enable tab "\r\nanother row"))))

(defun emacsvox-eat-test--check-outcome (result)
  "Check a terminal reader RESULT before presentation can discard it."
  (when result
    (let ((items (plist-get result :results)))
      (pcase (plist-get result :outcome)
        ((or 'waiting 'quiet) (should-not items))
        ('results
         (should (consp items))
         (pcase-dolist (`(,type ,reason ,value) items)
           (should (and reason (symbolp reason)))
           (should
            (pcase type
              ((or 'prompt 'line) (stringp value))
              ((or 'output 'rows) (and (consp value) (cl-every #'stringp value)))
              ('selection
               (or (stringp value) (stringp (plist-get value :text))
                   (and (consp (plist-get value :rows))
                        (cl-every #'stringp (plist-get value :rows)))))))))
        (_ (ert-fail (list 'unknown-reader-outcome result))))))
  result)

(defun emacsvox-eat-test--replay (width height steps)
  "Replay synthetic terminal STEPS on a WIDTH by HEIGHT display.
Strings are chunks sent by the application.  Advance the clock explicitly
in milliseconds.  Check speech, icons and input since the last corresponding
expectation.  Functions can change the environment between updates."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (eat-semi-char-mode)
      (eat-term-resize eat-terminal width height)
      (let ((clock (symbol-function 'float-time))
            (schedule (symbol-function 'run-at-time))
            (cancel (symbol-function 'cancel-timer))
            (resolve (symbol-function 'emacsvox-eat--resolve-activity))
            (now (float-time))
            timers speech icons input)
        (eat-term-set-parameter eat-terminal 'input-function
                                (lambda (_ bytes) (push bytes input)))
        (cl-letf (((symbol-function 'emacsvox-eat--resolve-activity)
                   (lambda (screen) (emacsvox-eat-test--check-outcome (funcall resolve screen))))
                  ((symbol-function 'float-time)
                   (lambda (&optional time) (if time (funcall clock time) now)))
                  ((symbol-function 'run-at-time)
                   (lambda (delay repeat fn &rest args)
                     (if (and (numberp delay) (not repeat) (symbolp fn)
                              (string-prefix-p "emacsvox-eat--" (symbol-name fn)))
                         (let ((timer (timer-create)))
                           (push (list timer (+ now delay) fn args) timers)
                           timer)
                       (apply schedule delay repeat fn args))))
                  ((symbol-function 'cancel-timer)
                   (lambda (timer)
                     (if (assq timer timers)
                         (setq timers (assq-delete-all timer timers))
                       (funcall cancel timer))))
                  ((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-icon)
                   (lambda (icon &rest _) (push icon icons)))
                  ((symbol-function 'emacsvox-speak-this-char)
                   (lambda (char) (push char speech)))
                  ((symbol-function 'emacsvox-speak-edit-operation)
                   (lambda (operation) (push operation speech)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args)
                     (when (eq (plist-get args :module) 'eat)
                       (dolist (action (plist-get args :compatibility-actions))
                         (push (emacsvox-aural-compatibility-action-value action) icons))
                       (push text speech))))
                  ((symbol-function 'emacsvox-aural-submit-actions)
                   (lambda (&rest args)
                     (when (eq (plist-get args :module) 'eat)
                       (push (pcase (plist-get args :occasion)
                               ('continuous 'ready)
                               ('navigation 'blank)
                               ('notification 'bell)
                               (other other))
                             speech)))))
          (unwind-protect
              (dolist (step steps)
                (ert-info ((format "Replay step %S" step))
                  (pcase step
                    ((pred stringp)
                     (emacsvox-eat-test--process-chunks (list step)))
                    (`(:key ,key) (eat-self-input 1 key))
                    (`(:wait ,ms)
                     (let ((end (+ now (/ ms 1000.0))))
                       (while (and timers
                                   (progn
                                     (setq timers (sort timers :key #'cadr))
                                     (<= (cadar timers) end)))
                         (pcase-let ((`(,_ ,time ,fn ,args) (pop timers)))
                           (setq now time)
                           (apply fn args)))
                       (setq now end)))
                    (`(:speech . ,expected)
                     (should (equal (reverse speech) expected))
                     (setq speech nil))
                    (`(:icons . ,expected)
                     (should (equal (reverse icons) expected))
                     (setq icons nil))
                    (`(:sent ,expected)
                     (should (equal (apply #'concat (reverse input)) expected))
                     (setq input nil))
                    ((pred functionp) (funcall step))
                    (_ (error "Unknown replay step %S" step)))))
            (emacsvox-eat--clear-transient-state)
            (let ((inhibit-read-only t)) (eat-term-delete eat-terminal))))))))

(defun emacsvox-eat-test--status-row (status)
  "Render a tmux STATUS or a full-width inverse GNU Screen caption."
  (if (string-prefix-p "[" status) status
    (concat "\e[7m" (format "%-40s" status) "\e[m")))

(defun emacsvox-eat-test--shell-start (command status &optional top)
  "Return steps showing COMMAND at a shell prompt with optional outer STATUS.
Nil is direct entry.  An empty string hides the status row.  TOP moves
the status above the shell."
  (append
   (when status
     (list (lambda () (setq emacsvox-eat--alternate-screen-output t))))
   (list (concat (when status "\e[?1049h")
                 (when (and status (not (string-empty-p status)))
                   (let ((row (emacsvox-eat-test--status-row status)))
                     (if top (concat row "\r\n") (concat "\e[6;1H" row "\e[H"))))
                 "host$ " command)
         '(:wait 100) (if status '(:speech) (list :speech (concat "host$ " command))))))

(defun emacsvox-eat-test--repl (primary continuation)
  "Return a test reader for a known PRIMARY and CONTINUATION prompt pair.
The fixture supplies the caller.  It need not guess the running program."
  (cl-labels
      ((launch (screen _input)
         (when-let* ((row (plist-get screen :cursor-row))
                     (line (nth row (plist-get screen :rows)))
                     ((or (string-prefix-p primary line) (string-prefix-p continuation line))))
           (let ((direct (not (plist-get screen :alternate-screen))))
             (list :operation 'submit :track t :origin screen :timeout 'completion
                   :before (list :kind 'sample-repl :direct direct
                                 :area (emacsvox-eat--application-area screen direct))))))
       (resolve (action screen _now)
         (let* ((before (plist-get action :before))
                (origin (plist-get action :origin))
                (start (plist-get origin :cursor-row))
                (returning (eq (plist-get action :operation) 'return))
                (rows (plist-get screen :rows))
                (end (plist-get screen :cursor-row))
                (line (and end (nth end rows))))
           (when (emacsvox-eat--same-area-p (plist-get before :area)
                               (emacsvox-eat--application-area screen (plist-get before :direct)))
             (when (or returning (equal (nth start rows) (nth start (plist-get origin :rows))))
               (if (and (emacsvox-eat--visible-cursor-p screen)
                        (or (equal line primary) (equal line continuation))
                        (= (string-width line) (plist-get screen :cursor-column))
                        (or returning (< start end)))
                   (let ((results (list (if (equal line primary)
                                            (list 'prompt 'ready line)
                                          '(selection continuation "Continuation")))))
                     (when (and (not returning) (< (1+ start) end))
                       (push (list 'output 'collected-output
                                   (emacsvox-eat--list-slice rows (1+ start) end))
                             results))
                     (list :outcome 'results :results results))
                 '(:outcome waiting)))))))
    (list 'sample-repl :selective t :launch #'launch :resolve #'resolve)))

(ert-deftest emacsvox-eat-sample-repl-replies ()
  "Distinguish Python and psql continuations, reply text and ready prompts."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (dolist (sample '((">>> " "... " "if True:" "NameError: missing")
                      ("db=> " "db-> " "SELECT" "ERROR: syntax")))
      (pcase-let* ((`(,primary ,continuation ,command ,failure) sample)
                   (emacsvox-eat--readers
                    (cons (emacsvox-eat-test--repl primary continuation) emacsvox-eat--readers))
                   (emacsvox-eat-prompt-feedback 'text)
                   (input (concat primary command))
                   (echo (concat primary "example")))
        (emacsvox-eat-test--replay
         40 8
         (list (concat (when status
                         (concat "\e[?1049h\e[8;1H" (emacsvox-eat-test--status-row status) "\e[H"))
                       input)
               '(:wait 100) (if status '(:speech) (list :speech input))
               '(:key 13) (concat "\r\n" continuation) '(:wait 100) '(:speech "Continuation")
               '(:key 13) (concat "\r\n" primary) '(:wait 100) (list :speech primary)
               (lambda () (setq emacsvox-eat-prompt-feedback 'earcon))
               '(:key ?x) "x" '(:speech ?x)
               '(:key 13) (concat "\r\n" failure "\r\n") '(:wait 120) '(:speech)
               primary '(:wait 1100) (list :speech failure 'ready)
               (lambda () (setq emacsvox-eat-prompt-feedback 'silent))
               '(:key ?y) "y" '(:speech ?y)
               '(:key 13) (concat "\r\n" echo "\r\n" primary)
               '(:wait 1100) (list :speech echo) '(:sent "\r\rx\ry\r")))))))

(ert-deftest emacsvox-eat-sample-repl-pager ()
  "Follow a query through the existing pager and back to the same prompt."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (let* ((emacsvox-eat--readers (cons (emacsvox-eat-test--repl "db=> " "db-> ") emacsvox-eat--readers))
           (emacsvox-eat-prompt-feedback 'text)
           (input "db=> SELECT * FROM sample;")
           (first "one\ntwo\nthree\nfour")
           (next "five\nsix\nseven\neight"))
      (emacsvox-eat-test--replay
       40 (if status 6 5)
       (list (concat (when status
                       (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row status) "\e[H"))
                     input)
             '(:wait 100) (if status '(:speech) (list :speech input))
             '(:key 13) (concat (unless status "\r\n\e[?1049h")
                                "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\n:")
             '(:wait 100) (list :speech first)
             #'emacsvox-eat-speak-active-area (list :speech first)
             '(:key 32) "\e[Hfive\r\nsix\r\nseven\r\neight\r\n(END)"
             '(:wait 100) (list :speech next)
             #'emacsvox-eat-speak-active-area (list :speech next)
             '(:key ?q) (if status
                            (concat "\e[H" input "\r\ndb=> \e[K\e[3;1H\e[K"
                                    "\e[4;1H\e[K\e[5;1H\e[K\e[2;6H")
                          "\e[?1049ldb=> ")
             '(:wait 1100) (if status '(:speech "db=> ")
                             '(:speech "Terminal application screen exited" "db=> "))
             '(:sent "\r q"))))))

(defun emacsvox-eat-test--interpreter (status command steps &optional height)
  "Submit COMMAND with optional STATUS and replay STEPS at HEIGHT."
  (let ((height (or height 16)))
    (emacsvox-eat-test--replay
     40 height
     (append
      (list (concat (when status
                      (concat (format "\e[?1049h\e[%d;1H" height)
                              (emacsvox-eat-test--status-row status) "\e[H"))
                    "host$ " command)
            '(:wait 100) (if status '(:speech) (list :speech (concat "host$ " command)))
            '(:key 13))
      steps))))

(ert-deftest emacsvox-eat-interpreter-replies ()
  "Recognise the interpreter, answer and caller even with a visible shell above."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (pcase-dolist (`(,command ,primary ,more ,name ,failure)
                   '(("python3" ">>> " "... " "Python" "NameError: missing")
                     ("psql -X" "lab=> " "lab-> " "psql, lab" "ERROR:  syntax")
                     ("psql lab" "lab=# " "lab(# " "psql, lab" "ERROR:  syntax")))
      (ert-info ((format "%s in %s" command status))
        (let ((echo (concat primary "example")))
          (emacsvox-eat-test--interpreter
           status command
           (list (concat "\r\nWelcome\r\n" primary) '(:wait 120) (list :speech "Welcome" name)
                 '(:key ?x) "x" '(:wait 100) '(:speech ?x)
                 '(:key 13) (concat "\r\n" more) '(:wait 150) '(:speech "Continuation")
                 '(:key 13) (concat "\r\n" primary) '(:wait 150) (list :speech name)
                 '(:key ?y) "y" '(:wait 100) '(:speech ?y)
                 '(:key 13) (concat "\r\n" failure "\r\n" primary)
                 '(:wait 140) (list :speech failure name)
                 (lambda () (setq-local emacsvox-eat-prompt-feedback 'earcon))
                 '(:key ?z) "z" '(:wait 100) '(:speech ?z)
                 '(:key 13) (concat "\r\n" echo "\r\n" primary)
                 '(:wait 140) (list :speech echo 'ready)
                 (lambda () (setq-local emacsvox-eat-prompt-feedback 'silent))
                 '(:key 13) (concat "\r\nanswer\r\n" primary) '(:wait 140) '(:speech "answer")
                 (lambda () (setq-local emacsvox-eat-prompt-feedback 'text))
                 '(:key 13) "\r\nhost$ " '(:wait 140) '(:speech "host$ ")
                 '(:sent "\rx\r\ry\rz\r\r\r"))))))))

(ert-deftest emacsvox-eat-interpreter-delayed-output ()
  "Completed rows can arrive in several bursts before a new prompt."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "python3 -q"
     '("\r\n>>> " (:wait 120) (:speech "Python")
       (:key ?x) "x" (:wait 100) (:speech ?x) (:key 13)
       "\r\nfirst\r\n" (:wait 400) (:speech "first")
       "second\r\n" (:wait 400) (:speech "second")
       (:wait 5000) ">>> " (:wait 300) (:speech "Python")
       (:sent "\rx\r")))))

(ert-deftest emacsvox-eat-interpreter-question ()
  "Leave a field to question feedback, then resume the interpreter."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "python3 -q"
     (list "\r\n>>> " '(:wait 120) '(:speech "Python")
           '(:key ?x) "x" '(:wait 100) '(:speech ?x) '(:key 13)
           "\r\nName: " '(:wait 400) (list :speech (if status "Name:" "Name: "))
           '(:key 13) "\r\nhello\r\n>>> " '(:wait 200)
           '(:speech "hello" "Python") '(:sent "\rx\r\r")))))

(ert-deftest emacsvox-eat-interpreter-connect ()
  "Learn a new database name only after a visible connection command."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "psql -X"
     '("\r\nlab=> " (:wait 120) (:speech "psql, lab")
       (:key up) "\\connect other" (:wait 110) (:speech "\\connect other")
       (:key 13) "\r\nconnected\r\nother=> " (:wait 150)
       (:speech "connected" "psql, other")
       (:key 13) "\r\nother=*> " (:wait 150) (:speech "psql, other")
       (:key 13) "\r\nother-*> " (:wait 150) (:speech "Continuation")
       (:key 13) "\r\nERROR:  query\r\nother=!> " (:wait 150)
       (:speech "ERROR:  query" "psql, other") (:sent "\r\e[A\r\r\r\r")))))

(ert-deftest emacsvox-eat-interpreter-window-return ()
  "A new window cannot inherit the old field. Recover it from visible history."
  (emacsvox-eat-test--replay
   40 8
   '("\e[?1049h\e[8;1H[0] 0:work*\e[Hhost$ python3" (:wait 120) (:speech)
     (:key 13) "\r\n>>> " (:wait 120) (:speech "Python")
     (:key ?x) "x" (:wait 110) (:speech ?x)
     (:key 13) "\r\none\r\n>>> " (:wait 150) (:speech "one" "Python")
     "\e[2J\e[Hhost$ \e[8;1H[0] 0:work- 1:test*\e[1;7H" (:wait 310)
     (:speech "Window 1, test")
     "\e[2J\e[Hhost$ python3\r\n>>> x\r\none\r\n>>> \e[8;1H[0] 0:work* 1:test-\e[4;5H"
     (:wait 320) (:speech "Window 0, work") (:key up) "x" (:wait 150) (:speech "x")
     (:key 13) "\r\none\r\n>>> " (:wait 150) (:speech "one" "Python")
     (:sent "\rx\r\e[A\r"))))

(ert-deftest emacsvox-eat-interpreter-pager ()
  "Read query pages, then recognise the database and the next reply."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "psql"
     (list "\r\nlab=> " '(:wait 120) '(:speech "psql, lab")
           '(:key ?x) "x" '(:wait 120) '(:speech ?x) '(:key 13)
           (concat (unless status "\r\n\e[?1049h")
                   "\e[Hone\e[K\r\ntwo\e[K\r\nthree\r\nfour\r\n:")
           '(:wait 140) '(:speech "one\ntwo\nthree\nfour")
           #'emacsvox-eat-speak-active-area '(:speech "one\ntwo\nthree\nfour")
           '(:key 32) "\e[Hfive\r\nsix\r\nseven\r\neight\r\n:"
           '(:wait 110) '(:speech "five\nsix\nseven\neight")
           '(:key 13) "\e[Hsix\e[K\r\nseven\r\neight\r\nnine\e[K\r\n(END)"
           '(:wait 110) '(:speech "nine")
           #'emacsvox-eat-speak-active-area '(:speech "six\nseven\neight\nnine")
           '(:key ?q) (if status
                          (concat "\e[Hhost$ psql\r\nlab=> x\r\nlab=> \e[K"
                                  "\e[4;1H\e[K\e[5;1H\e[K\e[3;7H")
                        "\e[?1049llab=> ")
           '(:wait 200) (if status '(:speech "psql, lab")
                          '(:speech "Terminal application screen exited" "psql, lab"))
           '(:key ?y) "y" '(:wait 110) '(:speech ?y)
           '(:key 13) "\r\nanswer\r\nlab=> " '(:wait 150)
           '(:speech "answer" "psql, lab") '(:sent "\rx\r \rqy\r"))
     (if status 6 5))))

(ert-deftest emacsvox-eat-interpreter-pager-return-in-another-window ()
  "A similar prompt in another window cannot answer the pager's quit key."
  (dolist (delay '(0 30 120 1500))
    (dolist (other '("host$ " "lab=> "))
      (ert-info ((format "Switch to %S after %d ms" other delay))
        (emacsvox-eat-test--interpreter
         "[0] 0:work*" "psql"
         (list "\r\nlab=> " '(:wait 120) '(:speech "psql, lab")
               '(:key ?x) "x" '(:wait 120) '(:speech ?x) '(:key 13)
               "\e[Hone\e[K\r\ntwo\e[K\r\nthree\r\nfour\r\n:"
               '(:wait 140) '(:speech "one\ntwo\nthree\nfour")
               '(:key ?q) (list :wait delay) '(:speech)
               (concat "\e[2J\e[H" other "\e[6;1H[0] 0:work- 1:test*\e[1;7H")
               '(:wait 360) '(:speech "Window 1, test")
               (lambda ()
                 (should-not (plist-get emacsvox-eat--screen-snapshot :reader-field))
                 (should-not (plist-get emacsvox-eat--screen-snapshot :activity)))
               '(:wait 4000) '(:speech) '(:sent "\rx\rq"))
         6)))))

(ert-deftest emacsvox-eat-interpreter-pager-early-key ()
  "An early page turn keeps the caller without retaining the query or page."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "psql"
     (list "\r\nlab=> " '(:wait 120) '(:speech "psql, lab")
           '(:key up) "select example" '(:wait 120) '(:speech "select example")
           '(:key 13) (concat (unless status "\r\n\e[?1049h")
                              "\e[Hone\e[K\r\ntwo\e[K\r\nthree\r\nfour\r\n:")
           '(:wait 5) '(:key 32) "\e[Hfive\r\nsix\r\nseven\r\neight\r\n(END)"
           '(:wait 150) '(:speech "five\nsix\nseven\neight")
           (lambda ()
             (let* ((activity (plist-get emacsvox-eat--screen-snapshot :activity))
                    (caller (plist-get activity :return-to)))
               (should-not (plist-get emacsvox-eat--screen-snapshot :reader-field))
               (should (eq (plist-get caller :kind) 'repl))
               (should-not (string-match-p (rx (or "example" "three" "seven"))
                                           (prin1-to-string caller)))))
           '(:key ?q) (if status
                          (concat "\e[Hhost$ psql\r\nlab=> select example\r\nlab=> \e[K"
                                  "\e[4;1H\e[K\e[5;1H\e[K\e[3;7H")
                        "\e[?1049llab=> ")
           '(:wait 200) (if status '(:speech "psql, lab")
                          '(:speech "Terminal application screen exited" "psql, lab"))
           '(:sent "\r\e[A\r q"))
     (if status 6 5))))

(ert-deftest emacsvox-eat-interpreter-launch-fallback ()
  "Keep the shell reply on a failed launch.  A script can print a prompt."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "python3"
     '("\r\nlaunch failed\r\nhost$ " (:wait 200) (:speech "launch failed" "host$ ")
       (:sent "\r")))
    (emacsvox-eat-test--interpreter
     status "python3 calc.py"
     (list "\r\n>>> \r\nhost$ " '(:wait 220)
           (if status '(:speech ">>> " "host$ ") '(:speech ">>> \nhost$ ")) '(:sent "\r")))))

(ert-deftest emacsvox-eat-interpreter-safe-interruption ()
  "No pending reply can claim later pages after Stop, a failed key or mute."
  (dolist (status '("[0] 0:work*" "0 work"))
    (dolist (event '(stop failure mute))
      (ert-info ((format "%s in %s" event status))
        (emacsvox-eat-test--interpreter
         status "python3"
         (append '("\r\n>>> " (:wait 120) (:speech "Python")
                   (:key ?x) "x" (:wait 120) (:speech ?x))
                 (pcase event
                   ('stop (list '(:key 13)
                                (lambda () (let ((this-command 'tts-stop))
                                             (emacsvox-eat--before-command)))))
                   ('failure (list (lambda ()
                                     (eat-term-set-parameter
                                      eat-terminal 'input-function (lambda (&rest _) (error "Failed send")))
                                     (should-error (eat-self-input 1 13)))))
                   ('mute (list '(:key 13) (lambda () (emacsvox-eat--set-alternate-policy 'output nil)))))
                 (list "\r\nprivate result\r\n>>> " '(:wait 150)
                       '(:speech) (lambda () (emacsvox-eat--set-alternate-policy 'output 'automatic))
                       '(:wait 3500) '(:speech) (list :sent (if (eq event 'failure) "\rx" "\rx\r")))))))))

(ert-deftest emacsvox-eat-interpreter-hidden-field ()
  "Redact hidden output.  A concealed prompt cannot confirm an interpreter."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "python3"
     '("\r\n>>> " (:wait 120) (:speech "Python")
       (:key ?x) "x" (:wait 120) (:speech ?x)
       (:key 13) "\r\nvisible \e[8mSECRET\e[0m end\r\n>>> "
       (:wait 200) (:speech "visible        end" "Python") (:sent "\rx\r")))
    (emacsvox-eat-test--interpreter
     status "python3"
     (list "\r\n\e[8m>>> \e[0m" '(:wait 350) '(:speech)
           (lambda () (should-not (plist-get emacsvox-eat--screen-snapshot :reader-field)))
           '(:sent "\r")))))

(ert-deftest emacsvox-eat-interpreter-late-echo ()
  "An echo arriving after Return can confirm a simple launch in the same area."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (pcase-dolist (`(,prefix ,suffix ,prompt ,label)
                   '(("" "python3 -q" ">>> " "Python")
                     ("ps" "ql -X" "lab=> " "psql, lab")))
      (let ((start (concat "host$ " prefix)))
        (emacsvox-eat-test--replay
         40 8
         (append (list (concat (when status
                                 (concat "\e[?1049h\e[8;1H"
                                         (emacsvox-eat-test--status-row status) "\e[H"))
                               start)
                       '(:wait 100) (if status '(:speech) (list :speech start)))
                 (mapcar (lambda (key) (list :key key)) suffix)
                 (list '(:key 13) (concat suffix "\r\n" prompt)
                       '(:wait 200) (list :speech label)
                       '(:key ?x) '(:key 13) (concat "x\r\nanswer\r\n" prompt)
                       '(:wait 200) (list :speech "answer" label)
                       (list :sent (concat suffix "\rx\r")))))))))

(ert-deftest emacsvox-eat-interpreter-late-echo-keeps-the-deadline ()
  "A late command echo cannot restart the two-second identification timer."
  (emacsvox-eat-test--replay
   40 6
   (list "\e[?1049h\e[6;1H[0] 0:work*\e[Hhost$ pytho" '(:wait 100) '(:speech)
         '(:key ?n) '(:key 13) '(:wait 1500) "n\r\n"
         '(:wait 700) ">>> " '(:wait 120) '(:speech)
         (lambda () (should-not (plist-get emacsvox-eat--screen-snapshot :reader-field)))
         '(:sent "n\r"))))

(ert-deftest emacsvox-eat-interpreter-late-script-name ()
  "The full command echo can disprove an apparent interactive launch."
  (emacsvox-eat-test--interpreter
   "[0] 0:work*" "python3"
   (list " script.py\r\n>>> " '(:wait 150) '(:speech)
         (lambda () (should-not (plist-get emacsvox-eat--screen-snapshot :reader-field)))
         "\r\nhost$ " '(:wait 150) '(:speech ">>> " "host$ ") '(:sent "\r"))))

(ert-deftest emacsvox-eat-interpreter-cancel-and-exit ()
  "Read the prompt after an interrupt and the shell after an empty EOF."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (pcase-dolist (`(,command ,primary ,more ,name)
                   '(("python3" ">>> " "... " "Python")
                     ("psql" "lab=> " "lab-> " "psql, lab")))
      (emacsvox-eat-test--interpreter
       status command
       (list (concat "\r\n" primary) '(:wait 120) (list :speech name)
             '(:key ?x) "x" '(:wait 100) '(:speech ?x)
             '(:key 13) (concat "\r\n" more) '(:wait 150) '(:speech "Continuation")
             '(:key 3) (concat "\r\ncancelled\r\n" primary)
             '(:wait 160) (list :speech "cancelled" name)
             '(:key ?y) "y" '(:wait 100) '(:speech ?y)
             '(:key 13) (concat "\r\nanswer\r\n" primary)
             '(:wait 150) (list :speech "answer" name)
             '(:key 4) "\r\nhost$ " '(:wait 250) '(:speech "host$ ")
             '(:sent "\rx\r\C-cy\r\C-d"))))))

(ert-deftest emacsvox-eat-interpreter-interrupt-running-output ()
  "Control-C can end a running reply without replaying its earlier output."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "python3"
     '("\r\n>>> " (:wait 120) (:speech "Python")
       (:key ?x) "x" (:wait 110) (:speech ?x) (:key 13)
       "\r\nworking\r\n" (:wait 350) (:speech "working")
       (:key 3) "KeyboardInterrupt\r\n>>> " (:wait 220)
       (:speech "KeyboardInterrupt" "Python")
       (:key ?y) "y" (:wait 100) (:speech ?y) (:key 13)
       "\r\nanswer\r\n>>> " (:wait 150) (:speech "answer" "Python")
       (:sent "\rx\r\C-cy\r")))))

(ert-deftest emacsvox-eat-interpreter-control-d-with-input ()
  "Keep ordinary deletion feedback when Control-D removes a character."
  (emacsvox-eat-test--interpreter
   "[0] 0:work*" "python3"
   (list "\r\n>>> " '(:wait 120) '(:speech "Python")
         '(:key ?x) "x" '(:wait 100) '(:speech ?x)
         '(:key left) "\e[D" '(:wait 140) '(:speech "x")
         '(:key 4) "\e[K" '(:wait 150) '(:speech deletion ?x)
         (lambda () (should-not emacsvox-eat--activity-action))
         '(:sent "\rx\e[D\C-d"))))

(ert-deftest emacsvox-eat-interpreter-nonpager ()
  "A colon on the last line after a submitted expression is not a page."
  (emacsvox-eat-test--interpreter
   "[0] 0:work*" "python3"
   (list "\r\n>>> " '(:wait 120) '(:speech "Python")
         '(:key ?x) "x" '(:wait 120) '(:speech ?x)
         '(:key 13) "\r\nwaiting\r\n:" '(:wait 300) '(:speech "waiting")
         (lambda () (should-not (plist-get emacsvox-eat--screen-snapshot :activity)))
         '(:sent "\rx\r"))
   5))

(ert-deftest emacsvox-eat-failed-keys-do-not-claim-a-redraw ()
  "Ignore a matching later repaint if the terminal failed to send the key."
  (let ((emacsvox-character-echo t) (emacsvox-word-echo nil))
    (dolist (example '((?\t "c/") (?x "x") (left "\e[D")))
      (ert-info ((format "Key %S" (car example)))
        (emacsvox-eat-test--replay
         40 6
         (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ cd sr"
               '(:wait 100) '(:speech)
               (lambda ()
                 (eat-term-set-parameter
                  eat-terminal 'input-function (lambda (&rest _) (error "Failed send")))
                 (should-error (eat-self-input 1 (car example))))
               (cadr example) '(:wait 150) '(:speech) '(:sent "")))))))

(ert-deftest emacsvox-eat-failed-line-does-not-claim-a-reply ()
  "A failed line submission cannot identify a reply on a later redraw."
  (emacsvox-eat-test--replay
   40 6
   (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ " '(:wait 100) '(:speech)
         (lambda ()
           (eat-line-mode)
           (goto-char (point-max))
           (insert "clear")
           (let ((eat-line-input-send-function (lambda () (error "Failed send"))))
             (should-error (eat-line-send-input))))
         "\e[H\e[Khost$ " '(:wait 110) '(:speech) '(:sent ""))))

(ert-deftest emacsvox-eat-automatic-speech-follows-recognised-windows ()
  "Fresh terminals need no switch for editing, replies or document navigation."
  (dolist (status '("[0] 0:bash*" "1 shell"))
    (ert-info ((format "Status %s" status))
      (let ((emacsvox-character-echo t))
        (emacsvox-eat-test--replay
         40 6
         (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row status) "\e[Hhost$ ")
               '(:wait 100) '(:speech)
               '(:key ?x) "x" '(:wait 100) '(:speech ?x)
               '(:key left) "\b" '(:wait 100) '(:speech "x")
               '(:key delete) "\e[K" '(:wait 100) '(:speech deletion ?x)
               "cd sr" '(:wait 100) '(:key ?\t) "c/" '(:wait 100) '(:speech "src/")
               "\rhost$ clear\e[K" '(:wait 100) '(:key ?\r) "\rhost$ \e[K" '(:wait 100) '(:speech "host$ ")
               "less file" '(:wait 100) '(:key ?\r) "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\n:"
               '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
               '(:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:"
               '(:wait 100) '(:speech "five") '(:sent "x\e[D\e[3~\t\r\r\r")))))))

(ert-deftest emacsvox-eat-shell-padded-command-row ()
  "After a dialogue the shell may reuse a row of full-width spaces."
  (dolist (status '("0 work" "[0] 0:work*"))
    (let ((start (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row status)
                         "\e[H" (make-string 40 ?\s) "\rhost$ ")))
      (ert-info ((format "Status %s" status))
        (emacsvox-eat-test--replay
         40 6
         (list (concat start "clear") '(:wait 100) '(:speech)
               '(:key ?\r) "\e[H\e[Khost$ " '(:wait 100) '(:speech "host$ ")
               '(:sent "\r")))
        (emacsvox-eat-test--replay
         40 6
         (list (concat start "cd sr") '(:wait 100) '(:speech)
               '(:key ?\t) "c/" '(:wait 100) '(:speech "src/") '(:sent "\t")))
        (emacsvox-eat-test--replay
         40 6
         (list (concat start "echo hi") '(:wait 100) '(:speech)
               '(:key ?\r) "\r\nhi\r\nhost$ " '(:wait 100) '(:speech "hi" "host$ ")
               '(:sent "\r")))))))

(ert-deftest emacsvox-eat-shell-padded-command-scrolls ()
  "Match the displayed column of a wide prompt after the command scrolls."
  (let ((padding (make-string 40 ?\s)))
    (emacsvox-eat-test--replay
     40 6
     (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "0 work")
                   "\e[Hone\r\ntwo\r\nthree\r\nfour\r\n" padding "\r本$ echo hi")
           '(:wait 100) '(:speech) '(:key ?\r)
           (concat "\e[Hthree\r\nfour\r\n" padding "\r本$ echo hi\r\nhi\e[K\r\n本$ \e[K")
           '(:wait 100) '(:speech "hi" "本$ ") '(:sent "\r")))))

(ert-deftest emacsvox-eat-shell-padded-output-budget ()
  "Display padding must not force a truncation notice for eight short lines."
  (let* ((lines '("  1" "2" "3" "4" "5" "6" "7" "8"))
         (padded (mapcar (lambda (line) (format "%-153s" line)) lines))
         (response (mapconcat (lambda (s) (concat "\r\n" s)) padded "")))
    (dolist (running '(nil t))
      (emacsvox-eat-test--replay
       153 12
       (append
        (list "\e[?1049h\e[12;1H[0] 0:work*\e[Hhost$ seq 8"
              '(:wait 110) '(:speech) '(:key ?\r))
        (if running
            (list (concat response "\r\n") '(:wait 300)
                  (list :speech (string-join lines "\n"))
                  "host$ " '(:wait 100) '(:speech "host$ "))
          (list (concat response "\r\nhost$ ") '(:wait 110)
                (list :speech (string-join lines "\n") "host$ ")))
        (list (lambda ()
                (should (equal (seq-subseq (plist-get emacsvox-eat--screen-snapshot :rows) 1 9)
                               padded)))
              '(:sent "\r")))))))

(ert-deftest emacsvox-eat-shell-padded-command-boundary ()
  "Keep real input, a concealed tail and cells after the cursor significant."
  (dolist (extra '(" " " x\e[1;12H" "\e[8mx\e[0m\e[1;12H" " │\e[1;12H"))
    (emacsvox-eat-test--replay
     40 6
     (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "0 work")
                   "\e[H" (make-string 40 ?\s) "\rhost$ clear" extra)
           '(:wait 100) '(:speech) '(:key ?\r) "\e[H\e[Khost$ "
           '(:wait 100) '(:speech) '(:sent "\r")))))

(ert-deftest emacsvox-eat-automatic-requires-a-window-and-an-editable-field ()
  "A clock, hidden caption or non-shell application cannot enable raw echo."
  (let ((emacsvox-character-echo t))
    (dolist (status '("" "[demo]" "[demo]  12:15 12-Mar-26"))
      (emacsvox-eat-test--replay
       40 6
       (list (concat "\e[?1049h\e[6;1H" status "\e[Hhost$ ")
             '(:wait 100) '(:speech)
             '(:key ?x) "x" '(:wait 100) '(:speech)
             '(:key ?\r) "\r\nhidden\r\nhost$ " '(:wait 100) '(:speech)
             '(:sent "x\r"))))
    (emacsvox-eat-test--replay
     40 6
     '("\e[?1049h\e[6;1H[demo] 0:vim*\e[Hfile text" (:wait 100) (:speech)
       (:key ?j) "j" (:wait 100) (:speech) (:sent "j")))))

(ert-deftest emacsvox-eat-automatic-overrides-are-independent ()
  "Change each policy separately. Recheck it on the next window."
  (let ((emacsvox-character-echo t))
    (emacsvox-eat-test--replay
     40 6
     (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ " '(:wait 100) '(:speech)
           (lambda () (emacsvox-eat--set-alternate-policy 'editing nil))
           '(:key ?x) "x" '(:wait 100) '(:speech)
           '(:key ?\r) "\r\nreply\r\nhost$ " '(:wait 100) '(:speech "reply" "host$ ")
           (lambda () (emacsvox-eat--set-alternate-policy 'editing 'automatic)
             (emacsvox-eat--set-alternate-policy 'output nil))
           '(:key ?y) "y" '(:wait 100) '(:speech ?y)
           '(:key ?\r) "\r\nquiet\r\nhost$ " '(:wait 100) '(:speech)
           "\e[2J\e[Hhost$ " '(:wait 100)
           '(:key ?z) "z" '(:wait 100) '(:speech)
           (lambda () (emacsvox-eat--set-alternate-policy 'editing t)
             (emacsvox-eat--set-alternate-policy 'output t))
           '(:key ?a) "a" '(:wait 100) '(:speech ?a)
           '(:key ?\r) "\r\nreply\r\nhost$ " '(:wait 100) '(:speech "reply" "host$ ")
           '(:sent "x\ry\rza\r")))))

(ert-deftest emacsvox-eat-tmux-top-status-precedes-application ()
  "A status row can arrive before there is an application row to check."
  (emacsvox-eat-test--replay
   40 6
   '("\e[?1049h[0] 0:bash*" (:wait 100) (:speech)
     "\r\nhost$ echo done" (:wait 100)
     (:key ?\r) "\r\ndone\r\nhost$ " (:wait 100) (:speech "done" "host$ ")
     (:sent "\r"))))

(ert-deftest emacsvox-eat-alternate-shell-top-bar ()
  "Read the reply, clear and completion without a changing top status line."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "echo done" "[0] 0:bash* 12:00" t)
    '((:key ?\r) "\e[H[0] 0:bash* 12:01\e[3;1Hdone\r\nhost$ "
      (:wait 100) (:speech "done" "host$ ")
      "clear" (:wait 100) (:key ?\r) "\e[2;1H\e[Jhost$" (:wait 100) (:speech)
      " " (:wait 100) (:speech "host$ ") "cd sr" (:wait 100))
    (list (lambda () (setq emacsvox-eat--alternate-screen-editing t)))
    '((:key ?\t) "\e[H[0] 0:bash* 12:02\e[2;12Hc/"
      (:wait 100) (:speech "src/") (:sent "\r\r\t")))))

(ert-deftest emacsvox-eat-alternate-shell-edit-refresh ()
  "A status refresh can arrive with the edit or ahead of it."
  (dolist (top '(t nil))
    (dolist (separate '(nil t))
      (ert-info ((format "Top %s, separate %s" top separate))
        (cl-labels
            ((edit (key time column reply expected)
               (let ((refresh (format "\e[%d;1H[0] 0:bash* %s\e[K\e[%d;%dH"
                                      (if top 1 6) time (if top 2 1) column)))
                 (append (list (list :key key))
                         (if separate (list refresh '(:wait 100) '(:speech) reply)
                           (list (concat refresh reply)))
                         (list '(:wait 100) expected)))))
          (emacsvox-eat-test--replay
           40 6
           (append
            (emacsvox-eat-test--shell-start "" "[0] 0:bash* 12:00" top)
            (list (lambda ()
                    (setq-local emacsvox-eat--alternate-screen-editing t
                                emacsvox-character-echo t)))
            (edit ?x "12:01" 7 "x" '(:speech ?x))
            (edit 'left "12:02" 8 "\b" '(:speech "x"))
            (edit 'delete "12:03" 7 "\e[K" '(:speech deletion ?x))
            '((:sent "x\e[D\e[3~")))))))))

(ert-deftest emacsvox-eat-alternate-shell-edit-switch ()
  "Never treat the same character on a different window as a typing echo."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "" "[0] 0:bash*")
    (list (lambda ()
            (setq-local emacsvox-eat--alternate-screen-editing t
                        emacsvox-character-echo t)))
    '((:key ?x) "\e[6;1H[0] 1:bash*\e[1;7Hx" (:wait 100) (:speech "Window 1, bash")
      (:key ?y) "y" (:wait 100) (:speech ?y)
      "\e[6;1H[0] 2:bash*\e[H$ \e[K" (:wait 100) (:speech "Window 2, bash")
      (:key ?z) "z" (:wait 100) (:speech ?z) (:sent "xyz")))))

(ert-deftest emacsvox-eat-alternate-shell-window-change ()
  "A different window cannot answer Return or Tab, even at the same prompt."
  (dolist (pair '(("[0] 0:bash*" "[0] 1:bash*" (:speech "Window 1, bash"))
                  ("0 bash" "1 bash" (:speech "Window 1, bash"))))
    (dolist (tab '(nil t))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--shell-start (if tab "cd sr" "run") (car pair))
        (list (lambda () (setq emacsvox-eat--alternate-screen-editing t))
              (if tab '(:key ?\t) '(:key ?\r))
              (concat "\e[6;1H" (emacsvox-eat-test--status-row (cadr pair))
                      (if tab "\e[1;12Hc/" "\e[2;1Hother window\r\nhost$ "))
              '(:wait 100) (nth 2 pair) (if tab '(:sent "\t") '(:sent "\r"))))))))

(ert-deftest emacsvox-eat-alternate-shell-clear-checks-last-row ()
  "A display with no outer status needs an empty final row after clear."
  (dolist (row '("other application" "0 downloads left"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "clear" "")
      (list '(:key ?\r) (concat "\e[H\e[Jhost$ \e[6;1H" row "\e[1;7H")
            '(:wait 100) '(:speech) '(:sent "\r"))))))

(ert-deftest emacsvox-eat-direct-shell-clear ()
  "Read the prompt once after clear with or without EAT prompt markers."
  (dolist (prompt '("host$ " "\e]51;e;J\e\\\e]51;e;B\e\\host$ \e]51;e;C\e\\"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "clear" nil)
      (list '(:key ?\r) (concat "\r\n\e[H\e[J" prompt)
            '(:wait 100) '(:speech "host$ ") '(:sent "\r"))))))

(ert-deftest emacsvox-eat-direct-shell-clear-after-newline ()
  "Wait through separate newline, erase and prompt updates after clear."
  (pcase-dolist (`(,preference . ,result) '((text "host$ ") (earcon ready) (silent)))
    (let ((emacsvox-eat-prompt-feedback preference))
      (dolist (delay '(0 180))
        (emacsvox-eat-test--replay
         40 6
         (append
          (emacsvox-eat-test--shell-start "clear" nil)
          (list '(:key ?\r) "\r\n\e[?2004l\r" '(:wait 180) '(:speech)
                "\e[H\e[2J" (list :wait delay) '(:speech)
                "\e[?2004hhos" (list :wait delay) '(:speech)
                "t$" (list :wait delay) '(:speech)
                " " '(:wait 100) (cons :speech result)
                "\rhost$ " '(:wait 100) '(:speech) '(:sent "\r"))))))))

(ert-deftest emacsvox-eat-direct-shell-clear-unrelated-prefix ()
  "Keep the prefix when a partial prompt turns out to be ordinary output."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "clear" nil)
    '((:key ?\r) "\r\n" (:wait 180) (:speech)
      "\e[H\e[2J" (:wait 100) (:speech)
      "host" (:wait 100) (:speech)
      " unreachable" (:wait 100) (:speech "host unreachable")
      "\r\n" (:wait 100) (:speech) (:sent "\r")))))

(ert-deftest emacsvox-eat-direct-shell-clear-abandons-unrelated-output ()
  "A command that reports an error cannot claim a later prompt redraw."
  (let ((emacsvox-eat-prompt-feedback 'earcon))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "clear" nil)
      '((:key ?\r) "\r\n" (:wait 180) (:speech)
        "clear failed\r\n" (:wait 100) (:speech "clear failed")
        "\e[H\e[2Jhost$ " (:wait 100) (:speech) (:sent "\r"))))))

(ert-deftest emacsvox-eat-ssh-remote-prompt-after-local-command ()
  "Read completion, a reply and a cleared remote prompt with local history."
  (dolist (status '("[0] 0:ssh*" "0 shell"))
    (ert-info ((format "Status %s" status))
      (emacsvox-eat-test--replay
       40 8
       (list (concat "\e[?1049h\e[8;1H" (emacsvox-eat-test--status-row status)
                     "\e[Hlocal$ pwd\r\n/tmp\r\nlocal$ ssh -p 2222 demo\r\nWelcome\r\nremote$ cd sr")
             '(:wait 100) '(:speech)
             '(:key ?\t) '(:wait 175) "c/" '(:wait 100) '(:speech "src/")
             '(:key ?\r) "\r\nreply\r\nremote$ " '(:wait 100) '(:speech "reply" "remote$ ")
             "clear" '(:wait 100) '(:key ?\r)
             (concat "\e[2J\e[8;1H" (emacsvox-eat-test--status-row status) "\e[H")
             '(:wait 100) '(:speech) "remote$ " '(:wait 100)
             '(:speech "remote$ ") '(:sent "\t\r\r"))))))

(ert-deftest emacsvox-eat-ssh-main-clear-after-local-command ()
  "Give prompt feedback once after clearing an ordinary SSH terminal."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "ssh tester@demo" nil)
    (list (lambda () (setq-local emacsvox-character-echo t emacsvox-word-echo nil)))
    '((:key ?\r) "\r\nremote$ " (:wait 100) (:speech "remote$ ")
      (:key ?c) "c" (:key ?l) "l" (:key ?e) "e" (:key ?a) "a" (:key ?r) "r"
      (:wait 100) (:speech ?c ?l ?e ?a ?r) (:key ?\r) "\r\n\e[H\e[Jremote$ "
      (:wait 100) (:speech "remote$ ") (:sent "\rclear\r")))))

(ert-deftest emacsvox-eat-ssh-question-before-shell-return ()
  "Read the whole visible warning once while the connection awaits an answer."
  (let* ((warning '("The authenticity of host 'demo' can't be established."
                    "ED25519 key fingerprint is SHA256:DemoKey0123456789."
                    "This host key is known by the following other names/addresses:"
                    "    known_hosts:3: [hashed name]"
                    "    known_hosts:9: [hashed name]"))
         (question "Are you sure you want to continue connecting (yes/no/[fingerprint])?"))
    (dolist (status (list "[0] 0:bash*" (format "%-90s" "0 shell")))
      (ert-info ((format "Status %s" status))
        (emacsvox-eat-test--replay
         90 12
         (list (concat "\e[?1049h\e[12;1H" (emacsvox-eat-test--status-row status)
                       "\e[Hhost$ pwd\r\n/tmp\r\nhost$ ssh demo")
               '(:wait 100) '(:speech) '(:key ?\r)
               (concat "\r\n" (string-join (seq-take warning 3) "\r\n"))
               '(:wait 175) '(:speech)
               (concat "\r\n" (string-join (nthcdr 3 warning) "\r\n") "\r\n" question " ")
               '(:wait 175) (list :speech (string-join (append warning (list question)) "\n"))
               '(:icons ask-question)
               "\e[12;28H\e[7m12:45\e[m\e[9;70H" '(:wait 500) '(:speech) '(:icons) '(:sent "\r")))))))

(ert-deftest emacsvox-eat-alternate-program-question ()
  "Ask about a pending command without requiring a particular program."
  (dolist (question '("Continue? " "Replace file? [y/N] " "Your name: "))
    (should (equal (emacsvox-eat-test--alternate-output
                    "host$ check" 'return "\r\nReview the changes\r\n" question)
                   (list (concat "Review the changes\n" (string-trim-right question))))))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ check" 'return "\r\nReady? \r\nhost$ ")
                 '("Ready? " "host$ ")))
  (dolist (text '("Ready? answered" "Ready? \e[?25l" "Ready? \e[2D"
                  "Changes:" "Price$ " "Amount> " "…"))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ check" 'return (concat "\r\n" text))))
  (should-not (emacsvox-eat-test--alternate-output "host$ check" "\r\nReady? "))
  (should-not (emacsvox-eat-test--alternate-output "Notes" 'return "\r\nReady? "))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ check" (lambda () (setq emacsvox-eat--alternate-screen-output nil))
               'return "\r\nReady? ")))

(ert-deftest emacsvox-eat-alternate-question-review ()
  "Review a waiting question even when no automatic reply is pending."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 8
     (list (concat "\e[?1049h\e[8;1H" (emacsvox-eat-test--status-row status)
                   "\e[Hhost$ old\r\nProceed? earlier answer\r\nhost$ check"
                   "\r\nInformation\r\nContinue? ")
           '(:wait 150) '(:speech) #'emacsvox-eat-speak-active-area
           '(:speech "Information\nContinue?") '(:sent "")))))

(ert-deftest emacsvox-eat-alternate-question-follow-up ()
  "A second question and the final result each exclude the previous answer."
  (emacsvox-eat-test--replay
   40 8
   '("\e[?1049h\e[8;1H[0] 0:shell*\e[Hhost$ check" (:wait 100) (:speech)
      (:key ?\r) "\r\nReview\r\nContinue? [Y/n] " (:wait 150)
      (:speech "Review\nContinue? [Y/n]") (:icons ask-question)
      (:key ?y) "y" (:wait 130) (:key ?\r) "\r\nYour name: " (:wait 150)
      (:speech "Your name:") (:icons ask-question)
      (:key ?a) "a" (:wait 100) emacsvox-eat-speak-active-area (:speech "Your name:")
      (:key ?\r) "\r\nDone\r\nhost$ " (:wait 150)
      (:speech "Done" "host$ ") (:icons) (:sent "\ry\ra\r"))))

(defun emacsvox-eat-test--running-shell (height status mode steps)
  "Submit a command in a terminal of HEIGHT rows and replay STEPS.
Use the default output policy with a multiplexer STATUS or ordinary
EAT when nil.  MODE selects a running output choice, or nil for the default."
  (ert-info ((format "Status %s, running output %s" status mode))
    (emacsvox-eat-test--replay
     40 height
     (append
      (list (concat (when status
                      (concat (format "\e[?1049h\e[%d;1H" height)
                              (emacsvox-eat-test--status-row status) "\e[H"))
                    "host$ build")
            '(:wait 100) (if status '(:speech) '(:speech "host$ build"))
            (lambda () (when mode (setq-local emacsvox-eat-running-output mode)))
            '(:key ?\r))
      steps))))

(ert-deftest emacsvox-eat-running-output-after-answer ()
  "Read each finished group once during a job, even above a progress bar."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (emacsvox-eat-test--running-shell
     9 status nil
     (list "\r\nThree targets\r\nContinue? [Y/n] " '(:wait 150)
           (list :speech (concat "Three targets\nContinue? [Y/n]" (unless status " ")))
           '(:key ?\r) "\r\nPreparing\r\n" '(:wait 400) '(:speech "Preparing")
           "\e7\e[8;1HProgress: [ 12%] [##.........]\e8" '(:wait 400) '(:speech)
           "Building a\r\nBuilding b\r\n\e7\e[8;1HProgress: [ 55%] [#####......]\e8"
           '(:wait 400) '(:speech "Building a\nBuilding b")
           "\e7\e[8;1HProgress: [ 74%] [########...]\e8" '(:wait 400) '(:speech)
           "\e7\e[8;1H\e[K\e8Done\r\nhost$ " '(:wait 200)
           (if status '(:speech "Done" "host$ ") '(:speech "Done\nhost$ ")) '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-running-output-choices ()
  "The same burst can be bounded, sampled or queued in every shell."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (dolist (mode '(groups latest all))
      (emacsvox-eat-test--running-shell
       18 status mode
       (list "\r\n1\r\n2\r\n3\r\n4\r\n5\r\n6\r\n7\r\n8\r\n9\r\n10\r\n"
             '(:wait 400)
             (pcase mode
               ('groups '(:speech "1\n2\n3\n4\n5\n6\n7\n8\n2 additional lines not spoken"))
               ('latest '(:speech "10"))
               ('all '(:speech "1\n2\n3\n4\n5\n6\n7\n8" "9\n10")))
             "11\r\n" '(:wait 400) (if (eq mode 'latest) '(:speech) '(:speech "11"))
             '(:wait 1600) "12\r\n" '(:wait 400) '(:speech "12")
             "Finished\r\nhost$ " '(:wait 200)
             (if status '(:speech "Finished" "host$ ") '(:speech "Finished\nhost$ "))
             '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-ninth-row-needs-prompt-evidence ()
  "Only an identified ready prompt has a budget separate from eight rows."
  (let ((rows "\r\n1\r\n2\r\n3\r\n4\r\n5\r\n6\r\n7\r\n8\r\n")
        (spoken "1\n2\n3\n4\n5\n6\n7\n8"))
    (emacsvox-eat-test--running-shell
     14 nil 'groups
     (list (concat rows "host$ ") '(:wait 400)
           (list :speech (concat spoken "\n1 additional line not spoken"))
           '(:sent "\r")))
    (dolist (status '(nil "[0] 0:shell*" "0 shell"))
      (emacsvox-eat-test--running-shell
       14 status 'groups
       (list (concat rows (if status "host$ " "\e]51;e;B\e\\host$ \e]51;e;C\e\\"))
             '(:wait 400) (list :speech spoken "host$ ") '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-keeps-a-question-after-long-output ()
  "Omitting lines or sampling a burst must not displace a waiting question."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (dolist (mode '(groups latest))
      (emacsvox-eat-test--running-shell
       14 status mode
       (list "\r\n1\r\n2\r\n3\r\n4\r\n5\r\n6\r\n7\r\n8\r\n9\r\nContinue? "
             '(:wait 400)
             (list :speech (concat "1\n2\n3\n4\n5\n6\n7\n8\n1 additional line not spoken\nContinue?"
                                   (unless status " ")))
             '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-question-with-meter ()
  "An update can finish with a question in the same burst as a bar."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (dolist (mode '(groups latest all))
      (emacsvox-eat-test--running-shell
       9 status mode
       (append
        (list "\r\nWorking\r\n" '(:wait 400) '(:speech "Working")
              "80% [####.]\r\n100% [#####]\r\nReboot needed\r\nRestart now? " '(:wait 400)
              (list :speech (concat "Reboot needed\nRestart now?" (unless status " ")))
              '(:sent "\r"))
        (when status
          '(emacsvox-eat-speak-active-area
            (:speech "80% [####.]\n100% [#####]\nReboot needed\nRestart now?"))))))))

(ert-deftest emacsvox-eat-running-output-respects-mute ()
  "Turning off alternate output also discards the pending group."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--running-shell
     9 status 'all
     (list "\r\nStarted\r\n" '(:wait 400) '(:speech "Started")
           "Pending\r\n" (lambda () (emacsvox-eat--set-alternate-policy 'output nil))
           '(:wait 400) '(:speech) "Muted\r\n" '(:wait 400) '(:speech)
           (lambda () (emacsvox-eat--set-alternate-policy 'output 'automatic))
           "host$ " '(:wait 300) '(:speech) '(:sent "\r")))))

(ert-deftest emacsvox-eat-running-output-keeps-question-on-progress-row ()
  "A waiting question takes priority over a progress indicator."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" status)
             (list '(:key ?\r) "\r\n90% [###..] Resume? " '(:wait 400)
                   (list :speech (concat "90% [###..] Resume?" (unless status " ")))
                   '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-meter-replacement ()
  "Ignore changing bars without losing the text printed over them."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" status)
             '((:key ?\r) "\r\n 10% [###        ]" (:wait 400) (:speech)
               "\r 50% [######     ]" (:wait 1800) (:speech)
               "\r\e[KDownloaded\r\n" (:wait 400) (:speech "Downloaded")
               "Compiled 100% [lib]\r\n" (:wait 400) (:speech "Compiled 100% [lib]") (:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-reserved-bottom-row ()
  "A program can reserve the bottom row in the first redraw of a full pane."
  (emacsvox-eat-test--replay
   40 6
   '("\e[?1049h\e[6;1H[0] 0:shell*\e[Ha\r\nb\r\nc\r\nd\r\nhost$ build"
     (:wait 100) (:speech) (:key ?\r)
     "\e[Hd\e[K\r\nhost$ build\e[K\r\nFirst\e[K\r\n\e[K\r\n50% [###...]\e[K\e[4;1H"
     (:wait 400) (:speech "First")
     "Second\r\nhost$ \e[K" (:wait 100) (:speech "Second" "host$ ") (:sent "\r"))))

(ert-deftest emacsvox-eat-running-output-with-status-on-top ()
  "Follow new lines when a top caption leaves an unallocated tail."
  (emacsvox-eat-test--replay
   40 6
   (append (emacsvox-eat-test--shell-start "build" "[0] 0:shell*" t)
           '((:key ?\r) "\r\none\r\n" (:wait 300) (:speech "one")
             "two\r\nend\r\nhost$ " (:wait 150) (:speech "two\nend" "host$ ") (:sent "\r")))))

(ert-deftest emacsvox-eat-running-output-restores-last-row ()
  "A final scroll can clear the meter and leave the cursor one row up."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 6
     (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row status)
                   "\e[Ha\r\nb\r\nc\r\nd\r\nhost$ build")
           '(:wait 100) '(:speech) '(:key ?\r)
           "\e[Hd\e[K\r\nhost$ build\e[K\r\nFirst\e[K\r\n\e[K\r\n50% [###...]\e[K\e[4;1H"
           '(:wait 400) '(:speech "First")
           "\e[Hhost$ build\e[K\r\nFirst\e[K\r\nLast\e[K\r\nhost$ \e[K\e7\e[5;1H\e[K\e8"
           '(:wait 300) '(:speech "Last" "host$ ") '(:sent "\r")))))

(ert-deftest emacsvox-eat-running-output-fast-return ()
  "A short job can reserve and clear its last row in the same redraw."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 9
     (list (concat "\e[?1049h\e[9;1H" (emacsvox-eat-test--status-row status)
                   "\e[Ha\r\nb\r\nc\r\nd\r\ne\r\nf\r\nhost$ build")
           '(:wait 100) '(:speech) '(:key ?\r) "\r\nContinue? " '(:wait 300)
           '(:speech "Continue?") '(:key ?\r)
           (concat "\e[Hd\e[K\r\ne\e[K\r\nf\e[K\r\nhost$ build\e[K\r\n"
                   "Continue? \e[K\r\nDone\e[K\r\nhost$ \e[K\e[8;1H\e[K\e[7;7H")
           '(:wait 300) '(:speech "Done" "host$ ") '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-running-output-verbosity-and-prompt ()
  "Terse skips the running lines, preserving questions and prompt preferences."
  (dolist (mode '(groups latest all))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" "[0] 0:shell*")
             (list (lambda () (setq-local emacsvox-eat-verbosity 'terse
                                          emacsvox-eat-prompt-feedback 'earcon
                                          emacsvox-eat-running-output mode)))
             '((:key ?\r) "\r\nChecking\r\n" (:wait 400) (:speech)
               "Continue? " (:wait 100) (:speech "Continue?") (:icons ask-question)
               (:key ?\r) "\r\nDone\r\nhost$ " (:wait 150) (:speech ready) (:sent "\r\r"))))))

(ert-deftest emacsvox-eat-running-output-no-echo-or-stale-rows ()
  "Leaked input, an old row and a hidden cursor cannot prove new output."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (dolist (change '("\r\n\e[?25lprivate\r\n" "\r\nhost$ secret\r\n"
                      "\e[Hother command\e[K\r\nprivate\r\n"))
      (emacsvox-eat-test--replay
       40 6
       (append (emacsvox-eat-test--shell-start "build" status)
               (list '(:key ?\r) change '(:wait 500) '(:speech) '(:sent "\r")))))))

(ert-deftest emacsvox-eat-running-output-scrolls ()
  "Follow the same scrolling shell after the command has left its pane."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "watch-log" status)
      '((:key ?\r) "\e[1;4r\e[1;16H\r\none\r\ntwo\r\n\e7\e[5;1H[10%] [#.........]\e8"
        (:wait 400) (:speech "one\ntwo")
        "three\r\nfour\r\n" (:wait 400) (:speech "three\nfour")
        "five\r\n" (:wait 400) (:speech "five")
        "\e7\e[5;1H\e[K\e8\e[r\e[4;1Hsix\r\nhost$ " (:wait 200)
        (:speech "six" "host$ ") (:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-rapid-scroll ()
  "Read small groups before rapid scrolling erases the entire display."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" status)
             '((:key ?\r) "\e[1;5r\e[1;12H\r\none\r\n" (:wait 15)
               "two\r\n" (:wait 15) "three\r\n" (:wait 15) "four\r\n" (:wait 15)
               "five\r\n" (:wait 15) "six\r\n" (:wait 15) "seven\r\n" (:wait 300)
               (:speech "one\ntwo" "three\nfour" "five\nsix" "seven")
               "host$ " (:wait 150) (:speech "host$ ") (:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-holds-the-cursor-row ()
  "Wait briefly for a question, then read only the completed lines."
  (emacsvox-eat-test--replay
   40 6
   (append (emacsvox-eat-test--shell-start "build" "[0] 0:shell*")
           '((:key ?\r) "\r\none\r\ntw" (:wait 300) (:speech "one")
             "o\r\nthree\r\nhost$ " (:wait 150) (:speech "two\nthree" "host$ ") (:sent "\r")))))

(ert-deftest emacsvox-eat-running-output-before-another-question ()
  "A new question includes just its unspoken context, without losing its answer boundary."
  (emacsvox-eat-test--replay
   40 9
   '("\e[?1049h\e[9;1H[0] 0:shell*\e[Hhost$ build" (:wait 100) (:speech)
     (:key ?\r) "\r\nCompiling\r\n" (:wait 400) (:speech "Compiling")
     "Only two left\r\nContinue? " (:wait 200) (:speech "Only two left\nContinue?") (:icons ask-question)
     (:key ?y) "y" (:wait 100) (:key ?\r) "\r\nLinking\r\n" (:wait 400) (:speech "Linking")
     "host$ " (:wait 200) (:speech "host$ ") (:sent "\ry\r"))))

(ert-deftest emacsvox-eat-running-output-needs-continuity ()
  "A repaint, a switch or another key ends automatic tracking."
  (dolist (event '("\e[H\e[2Jprivate\r\ntext\r\nmore\r\n"
                   "\e[6;1H[0] 1:other*\e[3;1Hprivate\r\n"
                   (:key ?x)))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" "[0] 0:shell*")
             (list '(:key ?\r) "\r\nWorking\r\n" '(:wait 400) '(:speech "Working")
                   event '(:wait 400)
                   (if (and (stringp event) (string-match-p "other" event))
                       '(:speech "Window 1, other") '(:speech))
                   "private\r\nhost$ " '(:wait 200) '(:speech))))))

(ert-deftest emacsvox-eat-alternate-question-retry ()
  "A retry can follow an empty answer but a status update cannot repeat it."
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ check" 'return "\r\nProceed? " 'return
                  "\r\nPlease type yes or no: "
                  "\e[6;1H[updated]\e[3;24H"
                  (lambda () (eat-self-input 1 ?n)) "n" 'return "\r\nCancelled\r\nhost$ ")
                 '("Proceed?" "Please type yes or no:" "Cancelled" "host$ "))))

(ert-deftest emacsvox-eat-alternate-question-wraps ()
  "Do not break a fingerprint or lose the question to the output limit."
  (let ((key (concat "SHA256:" (make-string 44 ?A)))
        (question "Do you want to keep working on this document?"))
    (should (equal (emacsvox-eat-test--alternate-output
                    "host$ check" 'return (concat "\r\n" key "\r\n" question " "))
                   (list (concat key "\n" question))))
    (emacsvox-eat-test--replay
     40 15
     (list "\e[?1049h\e[15;1H[0] 0:shell*\e[Hhost$ check"
           '(:wait 100) '(:speech) '(:key ?\r)
           (concat (apply #'concat (make-list 9 "\r\nNotice")) "\r\n" question " ")
           '(:wait 150)
           (list :speech (concat (apply #'concat (make-list 8 "Notice\n"))
                                 "1 additional line not spoken\n" question))
           '(:icons ask-question) '(:sent "\r")))))

(ert-deftest emacsvox-eat-alternate-question-at-right-margin ()
  "Keep the end of a question across a wrap at any point in a choice."
  (dolist (text '("Are you sure you want to continue connecting (yes/no/[fingerprint])?"
                  "Proceed to the next section? [Y/n]"))
    (cl-loop for width from (- (length text) 7) to (+ (length text) 2) do
             (ert-info ((format "Width %d" width))
               (emacsvox-eat-test--replay
                width 8
                (list "\e[?1049h\e[8;1H[0] 0:shell*\e[Hhost$ check"
                      '(:wait 100) '(:speech) '(:key ?\r)
                      (concat "\r\n" text " ") '(:wait 150)
                      (list :speech text) #'emacsvox-eat-speak-active-area (list :speech text)
                      '(:icons ask-question) '(:sent "\r")))))))

(ert-deftest emacsvox-eat-alternate-question-answer-wrap ()
  "Keep a wrapped answer out of review and follow the next question."
  (let ((question "Please confirm this change?"))
    (dolist (width (list (1+ (length question)) (+ 3 (length question))))
      (emacsvox-eat-test--replay
       width 8
       (list "\e[?1049h\e[8;1H[0] 0:shell*\e[Hhost$ check"
             '(:wait 100) '(:speech) '(:key ?\r)
             (concat "\r\n" question " ") '(:wait 150) (list :speech question)
             '(:key ?a) '(:key ?b) '(:key ?c) "abc" '(:wait 130) '(:speech)
             #'emacsvox-eat-speak-active-area (list :speech question)
             '(:key ?\r) "\r\nTry again? " '(:wait 150) '(:speech "Try again?")
             '(:sent "\rabc\r"))))))

(ert-deftest emacsvox-eat-alternate-question-scope ()
  "Respect output policy, interruption, concealment and the owning program."
  (dolist (mode (list (lambda () (setq emacsvox-eat-autospeak nil))
                      (lambda () (setq emacsvox-eat--alternate-screen-output nil))
                      (lambda () (setq emacsvox-eat--secure-input-active-p t))
                      (lambda () (setq emacsvox-eat--interpretation-paused t))))
    (should-not (emacsvox-eat-test--alternate-output "host$ check" mode 'return "\r\nReady? ")))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ check" 'return #'emacsvox-eat--interrupt-interaction "\r\nReady? "))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ check" 'return "\r\nReady? \e[8mhidden\e[m"))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ check" 'return "\r\nhost$ second\r\nReady? "))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ less file" 'return "\r\nChapter\r\nReady? "))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ check" (lambda () (setq emacsvox-eat-prompt-feedback 'silent))
                  'return "\r\nReady? ")
                 '("Ready?"))))

(ert-deftest emacsvox-eat-alternate-question-timeout ()
  "A program can give up and report a result without waiting for a keystroke."
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ check" 'return "\r\nContinue? " "\r\nTimed out\r\nhost$ ")
                 '("Continue?" "Timed out" "host$ "))))

(ert-deftest emacsvox-eat-main-question-stays-ordinary-output ()
  "The main-screen collector reads a question once without an extra cue."
  (emacsvox-eat-test--replay
   40 6
   (append (emacsvox-eat-test--shell-start "check" nil)
           '((:key ?\r) "\r\nContinue? " (:wait 250) (:speech "Continue? ")
             (:icons) (:sent "\r")))))

(ert-deftest emacsvox-eat-ssh-repeated-questions-are-not-prompts ()
  "A login command cannot turn a question into a ready cue."
  (dolist (history '("local$ ssh demo\r\nremote$ ask"
                     "local$ ssh demo ask" "local$ echo ssh demo"))
    (dolist (question '("Price$ " "Amount> " "> "))
      (should-not
       (emacsvox-eat-test--alternate-output
        (concat history "\r\n" question "12") 'return
        (concat "\r\n" question))))))

(ert-deftest emacsvox-eat-direct-shell-clear-waits-for-marker ()
  "If shell integration starts a prompt, wait for its end marker."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "clear" nil)
    '((:key ?\r) "\r\n\e[H\e[J\e]51;e;B\e\\host$ "
      (:wait 120) (:speech) "\e]51;e;C\e\\" (:wait 100) (:speech "host$ ")
      (:sent "\r")))))

(defun emacsvox-eat-test--pager-start (status &optional top)
  "Open a four-row document with optional STATUS at the bottom or TOP."
  (append
   (emacsvox-eat-test--shell-start "less notes.org" status top)
   (list '(:key ?\r)
         (concat (unless status "\r\n\e[?1049h")
                 (if top "\e[2;1H" "\e[H") "one\e[K\r\ntwo\r\nthree\r\nfour\r\n:")
         '(:wait 100)
         '(:speech "one\ntwo\nthree\nfour"))))

(ert-deftest emacsvox-eat-pager-return-to-confirmed-shell ()
  "A pager can restore a matching shell without leaving the alternate screen."
  (dolist (status '("[0] 0:work*" "0 work"))
    (dolist (prompt '("host$ " "other$ "))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--pager-start status)
        (list '(:key ?q)
              (concat "\e[Hhost$ less notes.org\r\n" prompt "\e[K"
                      "\e[3;1H\e[K\e[4;1H\e[K\e[5;1H\e[K"
                      (format "\e[2;%dH" (1+ (length prompt))))
              '(:wait 200)
              (if (equal prompt "host$ ") '(:speech "host$ ") '(:speech))
              '(:sent "\rq")))))))

(ert-deftest emacsvox-eat-pager-replay-slow-open ()
  "Wait for the whole opening page, even across the screen transition."
  (dolist (status '(nil "" "[0] 0:bash*" "0 bash"))
    (emacsvox-eat-test--replay
     40 (if (or (null status) (string-empty-p status)) 5 6)
     (append
      (emacsvox-eat-test--shell-start "less notes.org" status)
      (list '(:key ?\r)
            (concat (unless status "\r\n\e[?1049h") "\e[Hone\e[K\r\ntwo")
            '(:wait 120) '(:speech))
      '("\r\nthree\r\nfour\r\nnotes.org" (:wait 100) (:speech "one\ntwo\nthree\nfour")
        (:wait 3000) (:speech) (:sent "\r"))))))

(ert-deftest emacsvox-eat-direct-entry-orientation ()
  "Announce an unknown screen once, even if the predicted document never appears."
  (emacsvox-eat-test--replay
   40 5
   (append (emacsvox-eat-test--shell-start "less notes.org" nil)
           '((:key ?\r) "\r\n\e[?1049h\e[Hpartial" (:wait 130) (:speech)
             (:wait 2500) (:speech "Terminal application screen entered")
             emacsvox-eat-explain-speech
             (:speech "Terminal profile. Unidentified alternate screen. Interaction uncertain. Page incomplete at the deadline")
             (:wait 2500) (:speech) (:sent "\r"))))
  (emacsvox-eat-test--replay
   40 5
   (append (emacsvox-eat-test--shell-start "other" nil)
           '((:key ?\r) "\r\n\e[?1049h\e[Hunknown program"
             (:wait 100) (:speech "Terminal application screen entered")
             (:wait 2500) (:speech) (:sent "\r"))))
  (emacsvox-eat-test--replay
   40 5
   (append (emacsvox-eat-test--shell-start "less file" nil)
           (list (lambda () (setq-local emacsvox-eat-verbosity 'terse)))
           '((:key ?\r) "\r\n\e[?1049h\e[Hone\r\ntwo\r\nthree\r\nfour\r\n:"
             (:wait 100) (:speech "Terminal application screen entered")
             (:wait 2500) (:speech) (:sent "\r")))))

(ert-deftest emacsvox-eat-direct-entry-cancel-stays-quiet ()
  "Never announce delayed screen entry after stop, pause, review or exit."
  (dolist (stop '(stop pause review exit))
    (emacsvox-eat-test--replay
     40 5
     (append (emacsvox-eat-test--shell-start "less notes.org" nil)
             '((:key ?\r) "\r\n\e[?1049h\e[Hpartial" (:wait 130) (:speech))
             (pcase stop
               ('stop (list (lambda () (let ((this-command 'tts-stop)) (emacsvox-eat--before-command)))))
               ('pause (list #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech paused")))
               ('review (list #'emacsvox-eat-speak-current-row '(:speech "Current terminal row 1 of 1: partial")))
               ('exit '("\e[?1049l" (:wait 100) (:speech "Terminal application screen exited"))))
             '((:wait 2500) (:speech) (:sent "\r"))))))

(ert-deftest emacsvox-eat-pager-replay-short-file ()
  "Recognise the filename with the end marker and skip empty padding."
  (dolist (prompt '("notes.org (END)" "dir/notes.org (END)" "other.org (END)"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "less dir/notes.org" "0 bash")
      (list '(:key ?\r) (concat "\e[H\e[K\e[3;1Hone\r\ntwo\r\n" prompt)
            '(:wait 100) (if (equal prompt "other.org (END)") '(:speech) '(:speech "one\ntwo"))
            '(:sent "\r"))))))

(ert-deftest emacsvox-eat-pager-replay-short-file-below-history ()
  "GNU Screen can keep earlier output and the less command above a short file."
  (dolist (lines '("old four\r\nhost$ less tiny\r\none\r\ntwo"
                   "host$ less tiny\r\none\r\n\r\ntwo"))
    (let ((expected (if (string-prefix-p "old" lines) "one\ntwo" "one\n\ntwo")))
      (emacsvox-eat-test--replay
       40 6
       (list
        (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "0 bash")
                "\e[Hold one\r\nold two\r\nold three\r\nold four\r\nhost$ less tiny")
        '(:wait 100) '(:speech) '(:key ?\r)
        (concat "\e[H\e[J" lines "\r\ntiny (END)\e[6;1H" (emacsvox-eat-test--status-row "0 less")
                "\e[5;11H")
        '(:wait 100) (list :speech expected)
        (concat "\e[6;1H" (emacsvox-eat-test--status-row "0 less 12:02") "\e[5;11H")
        '(:wait 100) '(:speech)
        #'emacsvox-eat-speak-active-area (list :speech expected)
        '(:key ?\s) "\r\e[K(END)" '(:wait 1100) '(:speech)
        #'emacsvox-eat-speak-active-area (list :speech expected) '(:sent "\r "))))))

(ert-deftest emacsvox-eat-pager-replay-short-file-review ()
  "Active review skips the same padding as the opening page."
  (emacsvox-eat-test--replay
   40 5
   (append
    (emacsvox-eat-test--shell-start "less tiny" nil)
    '((:key ?\r) "\r\n\e[?1049h\e[3;1Hone\r\ntwo\r\ntiny (END)"
      (:wait 100) (:speech "one\ntwo")
      emacsvox-eat-speak-active-area (:speech "one\ntwo") (:sent "\r")))))

(ert-deftest emacsvox-eat-pager-replay-replaced-action ()
  "A superseded timeout cannot discard the next key or its opening bounds."
  (let (earlier)
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--pager-start "[0] 0:bash*")
      (list '(:key ?\s)
            (lambda ()
              (setq earlier emacsvox-eat--activity-action)
              (should earlier)
              (should-not emacsvox-eat--alternate-submission))
            '(:key ?\s)
            (lambda ()
              (should-not (eq earlier emacsvox-eat--activity-action))
              (emacsvox-eat--expire-activity-action
               (current-buffer) emacsvox-eat--generation earlier #'ert-fail)
              (emacsvox-eat--expire-activity-action
               (current-buffer) (1- emacsvox-eat--generation) emacsvox-eat--activity-action #'ert-fail)))
      '("\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
        (:wait 100) (:speech "five\nsix\nseven\neight")
        (:wait 2000) (:speech) (:sent "\r  "))))))

(ert-deftest emacsvox-eat-pager-replay-failed-launch ()
  "A failed launch is a shell reply.  A later colon cannot revive it."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "less missing" "[0] 0:bash*")
    '((:key ?\r) "\r\nmissing: No such file\r\nhost$ "
      (:wait 100) (:speech "missing: No such file" "host$ ")
      "\e[Hone\e[K\r\ntwo\e[K\r\nthree\e[K\r\nfour\r\n:" (:wait 100) (:speech)
      (:sent "\r")))))

(ert-deftest emacsvox-eat-pager-replay-key-before-announcement ()
  "A quick second key uses the opening page without reading it twice."
  (dolist (status '("[0] 0:bash*" "0 bash"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "less notes.org" status)
      '((:key ?\r) "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\n:"
        (:wait 10) (:speech) (:key ?\s)
        "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
        (:wait 100) (:speech "five\nsix\nseven\neight")
        (:wait 2500) (:speech) (:sent "\r "))))))

(ert-deftest emacsvox-eat-pager-replay-failed-delivery ()
  "A failed Space cannot own a later page-shaped repaint."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--pager-start "[0] 0:bash*")
    (list (lambda ()
            (eat-term-set-parameter
             eat-terminal 'input-function
             (lambda (&rest _)
               (should-not emacsvox-eat--activity-action)
               (error "Failed send")))
            (should-error (eat-self-input 1 ?\s))
            (should-not emacsvox-eat--activity-action)))
    '("\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
      (:wait 2500) (:speech) (:sent "\r")))))

(ert-deftest emacsvox-eat-pager-replay-page-and-arrows ()
  "Read the same document with a status bar, without one and directly."
  (dolist (status '(nil "" "[0] 0:less*" "0 less" "   0 bash"))
    (ert-info ((format "Status %S" status))
      (emacsvox-eat-test--replay
       40 (if (or (null status) (string-empty-p status)) 5 6)
       (append
        (emacsvox-eat-test--pager-start status)
        '((:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
          (:wait 100) (:speech "five\nsix\nseven\neight")
          (:key down) "\e[Hsix\e[K\r\nseven\e[K\r\neight\e[K\r\nnine\e[K\r\n:"
          (:wait 100) (:speech "nine")
          (:key up) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
          (:wait 100) (:speech "five")
          (:sent "\r \e[B\e[A")))))))

(ert-deftest emacsvox-eat-pager-replay-enter ()
  "Enter in less reads the one line exposed, just like the Down arrow."
  (dolist (status '(nil "" "[0] 0:less*" "   0 bash"))
    (ert-info ((format "Status %S" status))
      (emacsvox-eat-test--replay
       40 (if (or (null status) (string-empty-p status)) 5 6)
       (append
        (emacsvox-eat-test--pager-start status)
        '((:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:"
          (:wait 100) (:speech "five")
          (:key return) "\e[Hthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n\e[K\r\n:"
          (:wait 100) (:speech blank)
          (:key ?\r) "\e[Hred\e[K\r\ngreen\e[K\r\nblue\e[K\r\nwhite\e[K\r\n:"
          (:wait 100) (:speech)
          (:key ?\r) (:wait 1200) "\e[Hgreen\e[K\r\nblue\e[K\r\nwhite\e[K\r\ngold\e[K\r\n:"
          (:wait 100) (:speech) (:sent "\r\r\r\r\r")))))))

(ert-deftest emacsvox-eat-pager-replay-end ()
  "Enter reads the last line once and preserves the bell at end of file."
  (emacsvox-eat-test--replay
   40 5
   (append
    (emacsvox-eat-test--pager-start nil)
    '((:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n(END)"
      (:wait 100) (:speech "five")
      (:key ?\r) "\a\r(END)" (:wait 1200) (:speech bell)
      (:key up) "\e[Hone\e[K\r\ntwo\e[K\r\nthree\e[K\r\nfour\e[K\r\n:\e[K"
      (:wait 100) (:speech "one") (:sent "\r\r\r\e[A")))))

(ert-deftest emacsvox-eat-pager-replay-visual-bell ()
  "A visual bell can cover the prompt or caption until the next key.
Recover scrolling only in the original window.  A restored caption
can have adjacent runs with different styles."
  (dolist (layout '(caption hidden switch))
    (ert-info ((format "Layout %S" layout))
      (let ((hidden (eq layout 'hidden))
            (switch (eq layout 'switch)))
        (emacsvox-eat-test--replay
         40 (if hidden 5 6)
         (append
          (emacsvox-eat-test--pager-start (if hidden "" "0 shell"))
          '((:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n(END)"
            (:wait 100) (:speech "five") (:key ?\r))
          (list (concat (if hidden "\e[5;1H" "\e[6;1H")
                        "\e[7m  Limit  \e[m  \e[2D")
                '(:wait 1200) '(:speech) '(:key up))
          (unless hidden
            (list (concat "\e[6;1H\e[7m" (if switch "1" "0") " shell"
                          "\e[1m" (make-string 33 ?\s) "\e[m\e[5;6H")))
          (list "\e[Hone\e[K\r\ntwo\e[K\r\nthree\e[K\r\nfour\e[K\r\n:\e[K"
                '(:wait 100) (if switch '(:speech) '(:speech "one"))
                '(:key ?\r)
                "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n(END)"
                '(:wait 100) (if switch '(:speech) '(:speech "five"))
                '(:sent "\r\r\r\e[A\r"))))))))

(ert-deftest emacsvox-eat-pager-replay-page-after-notice ()
  "Restoring the prompt under a visual bell cannot confirm a partial page."
  (emacsvox-eat-test--replay
   40 5
   (append
    (emacsvox-eat-test--pager-start "")
    '((:key up) "\r\e[7m  Limit  \e[m" (:wait 100) (:speech)
      (:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\e[5;1H:\e[K" (:wait 100) (:speech)
      "\e[3;1Hseven\e[K\r\neight\e[K\e[5;2H" (:wait 100)
      (:speech "five\nsix\nseven\neight") (:sent "\r\e[A ")))))

(ert-deftest emacsvox-eat-pager-replay-notice-needs-unchanged-document ()
  "A message on a changed display must not preserve the old pager."
  (emacsvox-eat-test--replay
   40 5
   (append
    (emacsvox-eat-test--pager-start "")
    '((:key ?\r) "\e[Hother\e[K\e[5;1H\e[7m  Notice  \e[m" (:wait 100) (:speech)
      (:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:\e[K"
      (:wait 100) (:speech) (:sent "\r\r\r")))))

(ert-deftest emacsvox-eat-pager-replay-search ()
  "Search input owns Space and Enter until the navigation prompt returns.
Even a one-line search result is not a request to read the bottom line."
  (dolist (status '(nil "" "[0] 0:less*" "   0 bash"))
    (ert-info ((format "Status %S" status))
      (emacsvox-eat-test--replay
       40 (if (or (null status) (string-empty-p status)) 5 6)
       (append
        (emacsvox-eat-test--pager-start status)
        '((:key ?/) "\r/\e[K" (:wait 100) (:key ?\s) " " (:wait 100) (:speech)
          (:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:\e[K"
          (:wait 100) (:speech)
          (:key ?\r) "\e[Hthree\e[K\r\nfour\e[K\r\nfive\e[K\r\nsix\e[K\r\n:"
          (:wait 100) (:speech "six")
          (:key ??) "\r?\e[K" (:wait 100) (:key ?x) "x" (:wait 100)
          (:key ?\r) "\rPattern not found  (press RETURN)" (:wait 100) (:speech)
          (:key ?\r) "\r:\e[K" (:wait 100) (:speech)
          (:key ?\s) "\e[Hseven\e[K\r\neight\e[K\r\nnine\e[K\r\nten\e[K\r\n:"
          (:wait 100) (:speech "seven\neight\nnine\nten") (:sent "\r/ \r\r?x\r\r ")))))))

(ert-deftest emacsvox-eat-pager-replay-search-before-echo ()
  "A quick search can complete before its field is drawn."
  (emacsvox-eat-test--replay
   40 5
   (append
    (emacsvox-eat-test--pager-start nil)
    '((:key ?/) (:key ?x) (:key ?\r)
      "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:"
      (:wait 100) (:speech) (:sent "\r/x\r")))))

(ert-deftest emacsvox-eat-pager-replay-split-line ()
  "A delayed second part of a one-line scroll must finish the original action."
  (dolist (delay '(10 120))
    (dolist (key '(?\r down))
      (dolist (erase '(t nil))
        (ert-info ((format "Delay %s, key %S, erase %s" delay key erase))
          (emacsvox-eat-test--replay
           40 5
           (append
            (emacsvox-eat-test--pager-start nil)
            (list (list :key key)
                  (concat (when erase "\r\e[K") "\e[Htwo\e[K\r\nthree\e[K\e[5;2H")
                  (list :wait delay) '(:speech)
                  "\e[3;1Hfour\e[K\r\nfive\e[K\r\n:"
                  '(:wait 100) '(:speech "five")
                  (list :sent (if (eq key 'down) "\r\e[B" "\r\r"))))))))))

(ert-deftest emacsvox-eat-pager-replay-numbered-rows ()
  "Only a styled caption can displace a numbered document row."
  (dolist (top '(nil t))
    (emacsvox-eat-test--replay
     40 (if top 6 5)
     (append
      (emacsvox-eat-test--shell-start "less notes.org" (if top "   0 bash" "") top)
      (list '(:key ?\r) (concat (if top "\e[2;1H" "\e[H")
                                "1 first\e[K\r\n2 second\r\n3 third\r\n4 fourth\r\n:")
            '(:wait 100) '(:speech "1 first\n2 second\n3 third\n4 fourth")
            '(:sent "\r"))))))

(defun emacsvox-eat-test--review-text ()
  "Return the redacted text offered by explicit screen review."
  (let (result)
    (cl-letf (((symbol-function 'emacsvox-eat--submit-review)
               (lambda (text &rest _) (setq result text))))
      (emacsvox-eat-speak-visible-screen))
    result))

(ert-deftest emacsvox-eat-pager-replay-divided-screen ()
  "A caption inside a document or a shared caption means multiple regions.
Keep the full redacted display for review without reading the other region."
  (dolist (stacked '(t nil))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start
       "less notes.org" (if stacked "   1 bash" "   0 bash              1 bash"))
      (list '(:key ?\r)
            (if stacked
                (concat "\e[HINACTIVE\e[K\r\n" (emacsvox-eat-test--status-row "   0 bash")
                        "\e[3;1Hone\r\ntwo\r\n:")
              "\e[HINACTIVE\e[7m \e[mone\e[K\r\ntwo\r\nthree\r\nfour\r\n:")
            '(:wait 100) '(:speech)
            (lambda ()
              (should (string-match-p "\nINACTIVE" (emacsvox-eat-test--review-text)))))
      '((:key ?\s) "\e[3;1Hfive\e[K\r\nsix\e[K\r\n:" (:wait 100) (:speech)
        (:sent "\r "))))))

(defun emacsvox-eat-test--pane (layout active neighbor &optional second)
  "Draw ACTIVE and NEIGHBOR in LAYOUT and put the cursor after ACTIVE.
SECOND selects the bottom or right region.  Each region has five rows."
  (let* ((vertical (memq layout '(tmux-v screen-v)))
         (gnu (memq layout '(screen-h screen-v)))
         (width (if vertical 20 41))
         (other (list (concat "INACTIVE " neighbor) "more text" "remote$ " "" ":"))
         (top (if second other active))
         (bottom (if second active other))
         (bar (if gnu "\e[7m \e[m" "│"))
         (caption (lambda (title) (concat "\e[7m" (format "%-41s" title) "\e[m")))
         (rows
          (if vertical
              (cl-loop for i below 5
                       collect (concat (format "%-20s" (or (nth i top) "")) bar
                                       (or (nth i bottom) "")))
            (append (seq-take (append top (make-list 5 "")) 5)
                    (list (if gnu (funcall caption "   0 shell") (make-string 41 ?─)))
                    (seq-take (append bottom (make-list 5 "")) 5))))
         (status (funcall caption
                          (cond ((not gnu) "[0] 0:bash*")
                                (vertical "   0 shell              1 shell")
                                (t "   1 shell")))))
    (concat (cl-loop for line in (append rows (list status))
                     for n from 1 concat (format "\e[%d;1H\e[2K%s" n line))
            (format "\e[%d;%dH" (+ (length active) (if (and second (not vertical)) 6 0))
                    (+ 1 (string-width (car (last active)))
                       (if (and second vertical) (1+ width) 0))))))

(ert-deftest emacsvox-eat-running-output-scrolled-empty-answer ()
  "Screen can trim the space for an empty answer as the question scrolls."
  (cl-labels ((view (rows) (emacsvox-eat-test--pane 'screen-h rows "other" t)))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (view '("1" "2" "3" "4" "host$ run")))
           '(:wait 100) '(:speech) '(:key ?\r)
           (view '("2" "3" "4" "host$ run" "Continue? ")) '(:wait 150) '(:speech "Continue?")
           '(:key ?\r) (view '("4" "host$ run" "Continue?" "Working" ""))
           '(:wait 400) '(:speech "Working")
           (view '("host$ run" "Continue?" "Working" "Done" "host$ "))
           '(:wait 150) '(:speech "Done" "host$ ") '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-running-output-only-in-active-pane ()
  "Changing text next door cannot enter a running command's reply."
  (dolist (layout '(tmux-v tmux-h screen-v screen-h))
    (dolist (second '(nil t))
      (ert-info ((format "Layout %s, second %s" layout second))
        (cl-labels ((view (rows neighbor) (emacsvox-eat-test--pane layout rows neighbor second)))
          (emacsvox-eat-test--replay
           41 (if (memq layout '(tmux-v screen-v)) 6 12)
           (list (concat "\e[?1049h" (view '("host$ run") "one"))
                 '(:wait 100) '(:speech) '(:key ?\r)
                 (view '("host$ run" "Started" "") "two") '(:wait 400) '(:speech "Started")
                 (view '("host$ run" "Started" "") "three") '(:wait 400) '(:speech)
                 (view '("host$ run" "Started" "Done" "host$ ") "four")
                 '(:wait 150) '(:speech "Done" "host$ ") '(:sent "\r"))))))))

(ert-deftest emacsvox-eat-pager-replay-full-width-filename ()
  "Read long paths on both sides of a split, even at the last cell."
  (dolist (layout '(tmux-v screen-v))
    (dolist (right '(nil t))
      (dolist (end '(nil t))
        (ert-info ((format "%s right=%S end=%S" layout right end))
          (let* ((full (if end "example/a/file (END)" "directoryname/a/file"))
                 (path (substring full 0 (when (eq layout 'screen-v) -1)))
                 (start (if right 22 1))
                 (column (+ start (if (or right (eq layout 'screen-v)) 19 20))))
            (cl-labels ((view (rows) (emacsvox-eat-test--pane layout rows "other" right)))
              (emacsvox-eat-test--replay
               41 6
               (list
                (concat "\e[?1049h" (view '("host$ less ~/a/file"))) '(:wait 100) '(:speech)
                '(:key ?\r)
                (concat (view (if end '("one" "two" "~" "~") '("one" "two" "three" "four")))
                        (format "\e[5;%dH\e[7m%s\e[m\e[5;%dH" start path column))
                '(:wait 100) (if end '(:speech "one\ntwo") '(:speech "one\ntwo\nthree\nfour"))
                #'emacsvox-eat-speak-active-area
                (if end '(:speech "one\ntwo") '(:speech "one\ntwo\nthree\nfour"))
                '(:key ?\s) (view '("five" "six" "seven" "eight" ":"))
                '(:wait 100) '(:speech "five\nsix\nseven\neight") '(:sent "\r "))))))))))

(ert-deftest emacsvox-eat-pager-replay-clipped-filename-needs-evidence ()
  "A partial name alone cannot identify the opening page."
  (dolist (case '(short plain cursor mismatch tmux-v))
    (let ((layout (if (eq case 'tmux-v) case 'screen-v)))
      (cl-labels ((view (rows) (emacsvox-eat-test--pane layout rows "other" t)))
        (emacsvox-eat-test--replay
         41 6
         (list
          (concat "\e[?1049h" (view '("host$ less ~/a/file"))) '(:wait 100) '(:speech)
          '(:key ?\r)
          (concat (view '("one" "two" "three" "four")) "\e[5;22H"
                  (unless (eq case 'plain) "\e[7m")
                  (pcase case ('short "a/fil") ('mismatch "directoryname/a/fix") (_ "directoryname/a/fil"))
                  "\e[m" (if (eq case 'cursor) "\e[5;40H" ""))
          '(:wait 100) '(:speech) '(:sent "\r")))))))

(ert-deftest emacsvox-eat-pager-replay-divider-needs-full-highlight ()
  "A cursor on a plain divider does not identify the pane on its left."
  (emacsvox-eat-test--replay
   41 6
   (list
    (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-v '("host$ less ~/a/file") "other"))
    '(:wait 100) '(:speech) '(:key ?\r)
    (emacsvox-eat-test--pane 'tmux-v '("one" "two" "three" "four" "directoryname/a/file") "other")
    '(:wait 100) '(:speech) #'emacsvox-eat-speak-active-area
    '(:speech "Active area uncertain. Use row or frozen screen review") '(:sent "\r"))))

(ert-deftest emacsvox-eat-panes-read-just-the-active-document ()
  "A busy neighbour cannot delay a page, become document text or own a key."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (dolist (second '(nil t))
      (ert-info ((format "%s second=%S" layout second))
        (cl-labels ((view (rows counter)
                      (emacsvox-eat-test--pane layout rows counter second)))
          (emacsvox-eat-test--replay
           41 (if (memq layout '(tmux-h screen-h)) 12 6)
           (list
            (lambda () (setq emacsvox-eat--alternate-screen-output t))
            (concat "\e[?1049h" (view '("host$ less file") "A")) '(:wait 100) '(:speech)
            '(:key ?\r) (view '("one" "two" "three" "four" ":") "B")
            '(:wait 35) (view '("one" "two" "three" "four" ":") "B2")
            '(:wait 35) '(:speech "one\ntwo\nthree\nfour")
            '(:key ?\s) (view '("one" "two" "three" "four" ":") "C")
            '(:wait 100) '(:speech)
            (view '("five" "six" "seven" "eight" ":") "D")
            '(:wait 100) '(:speech "five\nsix\nseven\neight")
            '(:key ?\r) (view '("six" "seven" "eight" "nine" ":") "E")
            '(:wait 100) '(:speech "nine")
            '(:key up) (view '("five" "six" "seven" "eight" ":") "F")
            '(:wait 100) '(:speech "five") '(:sent "\r \r\e[A")
            (lambda ()
              (should-not (string-match-p "INACTIVE" (prin1-to-string emacsvox-eat--last-screen-diff)))
              (should (string-match-p "INACTIVE F" (emacsvox-eat-test--review-text)))))))))))

(ert-deftest emacsvox-eat-panes-read-shell-results ()
  "Read completion, command output and the prompt from the active region."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (dolist (second '(nil t))
      (ert-info ((format "%s second=%S" layout second))
        (cl-labels ((view (rows counter)
                      (emacsvox-eat-test--pane layout rows counter second)))
          (emacsvox-eat-test--replay
           41 (if (memq layout '(tmux-h screen-h)) 12 6)
           (list
            (lambda () (setq emacsvox-eat--alternate-screen-editing t
                             emacsvox-eat--alternate-screen-output t))
            (concat "\e[?1049h" (view '("host$ cd sr") "A")) '(:wait 100) '(:speech)
            '(:key ?\t) (view '("host$ cd sr") "B") '(:wait 100) '(:speech)
            (view '("host$ cd src/") "C") '(:wait 100) '(:speech "src/")
            (view '("host$ echo hi") "D") '(:wait 100) '(:speech)
            '(:key ?\r) (view '("host$ echo hi" "hi" "host$ ") "E") '(:wait 100)
            '(:speech "hi" "host$ ")
            (view '("host$ echo hi" "hi" "host$ clear") "F") '(:wait 100) '(:speech)
            '(:key ?\r) (view '("host$ ") "G") '(:wait 100)
            '(:speech "host$ ") '(:sent "\t\r\r"))))))))

(ert-deftest emacsvox-eat-tmux-split-and-select-panes ()
  "Speak the destination once, even when both shells have the same prompt."
  (dolist (vertical '(nil t))
    (let ((height (if vertical 6 12))
          (key (if vertical ?% ?\"))
          (first (if vertical "Left pane" "Top pane"))
          (second (if vertical "Right pane" "Bottom pane"))
          (other (if vertical "\e[1;28H" "\e[7;7H")))
      (emacsvox-eat-test--replay
       41 height
       (list (format "\e[?1049h\e[%d;1H[0] 0:bash*\e[Hhost$ " height)
             '(:wait 100) '(:speech)
             '(:key ?\C-b) (list :key key)
             (emacsvox-eat-test--pane (if vertical 'tmux-v 'tmux-h) '("host$ ") "private" t)
             '(:wait 15) "\e[Hhost$ " other
             '(:wait 100) (list :speech (concat "Split, " (downcase second)))
             '(:key ?\C-b) '(:key ?o) "\e[1;7H"
             '(:wait 100) (list :speech (concat first ", bash"))
             '(:key ?\C-b) '(:key ?o) other
             '(:wait 100) (list :speech (concat second ", bash"))
             "\e[2;1Hnew text" other '(:wait 100) '(:speech)
             (list :sent (concat "\C-b" (string key) "\C-bo\C-bo")))))))

(ert-deftest emacsvox-eat-tmux-repeated-splits-and-resizes ()
  "Count a new divider once. Moving one or unzooming is not a split."
  (let ((rule (make-string 41 ?─)))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ ") "other" t))
           '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?\")
           (concat "\e[9;1H" rule "\e[10;1Hhost$ ") '(:wait 100) '(:speech "Split, bottom pane")
           '(:key ?\C-b) '(:key ?o) "\e[1;7H" '(:wait 100) '(:speech "Top pane, bash")
           '(:key ?\C-b) '(:key ?o) "\e[7;7H" '(:wait 100) '(:speech "Middle pane, bash")
           (concat "\e[6;1H\e[2K\e[5;1H" rule "\e[7;7H") '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?z) "\e[2J\e[12;1H[0] 0:bash*Z\e[Hhost$ " '(:wait 100)
           '(:speech "Zoomed, middle pane, bash")
           '(:key ?\C-b) '(:key ?z) (emacsvox-eat-test--pane 'tmux-h '("host$ ") "other" t)
           '(:wait 100) '(:speech "Zoom off, bottom pane, bash") '(:sent "\C-b\"\C-bo\C-bo\C-bz\C-bz")))))

(ert-deftest emacsvox-eat-tmux-window-and-pane-position ()
  "Window changes include the position when returning to a split window."
  (let ((split (emacsvox-eat-test--pane 'tmux-h '("host$ ") "private")))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?n)
           "\e[2J\e[Hhost$ \e[12;1H[0] 0:bash- 12:build*\e[1;7H"
           '(:wait 100) '(:speech "Window 12, build")
           "\e[12;1H[0] 0:bash- 12:edit* 12:00\e[1;7H"
           '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?p) split '(:wait 100) '(:speech "Window 0, bash, top pane")
           '(:sent "\C-bn\C-bp")))))

(ert-deftest emacsvox-eat-tmux-selected-window-name ()
  "Use only the current name, omitting other windows, flags and clock."
  (emacsvox-eat-test--replay
   80 6
   (list "\e[?1049h\e[6;1H[session] 0:bash* 1:logs-\e[Hhost$ "
         '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?n)
         "\e[6;1H[session] 0:bash- 1:starting* 2:neighbour   host 12:01\e[1;7H"
         '(:wait 10) "\e[6;1H[session] 0:bash- 1:build logs*Z 2:neighbour   host 12:01\e[1;7H"
         '(:wait 100) '(:speech "Window 1, build logs, zoomed")
         "\e[6;1H[session] 0:bash- 1:renamed* 2:neighbour   host 12:02\e[K\e[1;7H"
         '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?p) "\e[6;1H[session] 0:shell* 1:renamed-\e[K\e[1;7H"
         '(:wait 100) '(:speech "Window 0, shell") '(:sent "\C-bn\C-bp"))))

(ert-deftest emacsvox-eat-tmux-hidden-window-name ()
  "A concealed name must not leak its visible fragments or a neighbour."
  (emacsvox-eat-test--replay
   80 6
   (list "\e[?1049h\e[6;1H[example] 0:work*\e[Hhost$ "
         '(:wait 100) '(:speech) '(:key ?\C-b) '(:key ?n)
         "\e[6;1H[example] 0:work- 1:part\e[8mSECRET\e[0mrest* 2:other\e[1;7H"
         '(:wait 100) '(:speech "Window 1")
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. tmux window 1. Shell. tmux position selected for speech")
         #'emacsvox-eat-describe-layout '(:speech "tmux window 1. One pane.")
         '(:sent "\C-bn"))))

(ert-deftest emacsvox-eat-screen-numbered-windows ()
  "Read a switch from a confirmed caption, even at identical shell prompts."
  (dolist (top '(nil t))
    (cl-labels ((draw (title)
                  (concat (if top "\e[H" "\e[6;1H")
                          (emacsvox-eat-test--status-row title)
                          (if top "\e[2;1H" "\e[H") "host$ ")))
      (emacsvox-eat-test--replay
       40 6
       (list (concat "\e[?1049h" (draw "   0 bash")) '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?n) (draw "  12 build logs") '(:wait 100)
             '(:speech "Window 12, build logs")
             (draw "  12 other name") '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?p) (draw "   0 bash") '(:wait 100)
             '(:speech "Window 0, bash")
             (lambda () (setq emacsvox-eat--alternate-screen-output nil))
             (draw "   1 quiet") '(:wait 100) '(:speech)
             '(:sent "\C-an\C-ap"))))))

(ert-deftest emacsvox-eat-screen-region-titles ()
  "The focused region can change windows while its neighbour stays put."
  (dolist (vertical '(nil t))
    (let ((initial (emacsvox-eat-test--pane
                    (if vertical 'screen-v 'screen-h) '("host$ ") "private")))
      (emacsvox-eat-test--replay
       41 (if vertical 6 12)
       (list (concat "\e[?1049h" initial) '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?n)
             (string-replace "0 shell" "2 build" initial) '(:wait 100)
             (list :speech (if vertical "Window 2, build, left region" "Window 2, build, top region"))
             (string-replace "1 shell" "3 other" (string-replace "0 shell" "2 build" initial))
             '(:wait 100) '(:speech) '(:sent "\C-an"))))))

(defun emacsvox-eat-test--gnu-caption (&optional caption)
  "Draw CAPTION under a shell in a 60 by 6 Screen terminal."
  (format "\e[5;1H\e[K\e[6;1H\e[7m%-60s\e[m\e[1;7H" (or caption "   0 shell")))

(defun emacsvox-eat-test--gnu-message (message)
  "Overlay MESSAGE on the old caption, including Screen's two-space gap."
  (format "\e[6;1H\e[7m%s\e[m  \b\b" message))

(ert-deftest emacsvox-eat-gnu-screen-questions ()
  "Only a complete visible question invites an answer."
  (dolist (spec '((?k "Really kill this window [y/n]" "Kill this window? y for yes, n for no.")
                  (?\\ "Really quit and kill all your windows [y/n]"
                       "Quit Screen and kill all windows? y for yes, n for no.")
                  (?D "D" "Power detach can log you out. Capital D to continue, n to cancel.")))
    (let ((bar (emacsvox-eat-test--gnu-caption)))
      (emacsvox-eat-test--replay
       60 6
       (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
             '(:key ?\C-a) (list :key (car spec)) (concat "\e[5;1H\e[7m" (cadr spec) "\e[m")
             '(:wait 100) (list :speech (nth 2 spec)) '(:icons ask-question)
             (lambda () (should (equal (emacsvox-eat--active-review-text) (nth 2 spec))))
             '(:key ?n) bar '(:wait 100) '(:speech "Cancelled") '(:icons n-answer)
             (list :sent (string ?\C-a (car spec) ?n)))))))

(ert-deftest emacsvox-eat-gnu-screen-title ()
  "Read the prefilled title, edits, and the result from the new caption."
  (emacsvox-eat-test--replay
   60 6
   (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
         '(:key ?\C-a) '(:key ?A) "\e[5;1H\e[7mSet window's title to: shell" '(:wait 100)
         '(:speech "Window title, shell") '(:icons ask-question)
         '(:key left) "\b" '(:wait 100) '(:speech ?l)
         '(:key ?X) "Xl\b" '(:wait 100) '(:speech ?X)
         '(:key ?\r) "\e[m" (emacsvox-eat-test--gnu-caption "   0 shelXl")
         '(:wait 100) '(:speech "Window 0, shelXl") '(:icons select-object))))

(ert-deftest emacsvox-eat-gnu-screen-notices ()
  "Use the real message extent. Keep orientation until the caption returns."
  (let ((bar (emacsvox-eat-test--gnu-caption "   0 private title")))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?r) (emacsvox-eat-test--gnu-message "-wrap")
           '(:wait 100) '(:speech "Wrap off") '(:icons item)
           '(:key ?\C-a) '(:key ?n) (emacsvox-eat-test--gnu-message "No other window.")
           '(:wait 100) '(:speech "No other window.") '(:icons warn-user)
           '(:key ?\C-a) '(:key ?p) (emacsvox-eat-test--gnu-message "No other window.")
           '(:wait 100) '(:speech "No other window.") '(:icons warn-user)
           '(:key ?\C-a) '(:key ?c) (emacsvox-eat-test--gnu-caption "   1 editor")
           '(:wait 100) '(:speech "Window 1, editor") '(:icons open-object)
           '(:key ?\C-a) '(:key ?N) (emacsvox-eat-test--gnu-message "This is window 1 (editor).")
           '(:wait 100) '(:speech "Window 1, editor")
           (emacsvox-eat-test--gnu-caption "   1 editor") '(:wait 100) '(:speech)))))

(ert-deftest emacsvox-eat-gnu-screen-requests ()
  "Report requests without promising a result or reading replaced text."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?l) '(:wait 110) '(:speech "Redisplay requested")
           '(:key ?\C-a) '(:key ?\t) '(:wait 110) '(:speech "Only one region")
           '(:key ?\C-a) '(:key ?\]) "\e[1;7Hprivate paste" '(:wait 110) '(:speech "Paste requested")
           '(:key ?\C-a) '(:key ?m) (emacsvox-eat-test--gnu-message "private message")
           '(:wait 110) '(:speech "Last message requested")
           bar '(:wait 110) '(:speech)
           '(:key ?\C-a) '(:key ?l) #'emacsvox-eat--interrupt-interaction '(:wait 110) '(:speech)
           (lambda () (setq emacsvox-eat--alternate-screen-output nil))
           '(:key ?\C-a) '(:key ?l) '(:wait 110) '(:speech)))))

(ert-deftest emacsvox-eat-gnu-screen-page-review ()
  "Announce the page and keys.  Keep both forms of explicit review available."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list
      (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
      '(:key ?\C-a) '(:key ??)
      (concat "\e[H  Screen key bindings, page 1 of 2.\r\n  Command key:  ^A   Literal ^A:  a\r\n"
              "  next   ^N sp n       copy     ^[\r\n[Press Space for next page; Return to end.]\r\n")
      '(:wait 110)
      '(:speech "Screen help, page 1 of 2. Space for next page, Return to close. Control e q b for bindings, control e q r to browse.")
      '(:icons help)
      #'emacsvox-eat-describe-layout '(:speech "GNU Screen controls cover the layout.")
      '(:key down) '(:wait 100) '(:speech)
      #'emacsvox-eat-speak-active-area '(:speech "After control a\nnext, control n or Space or n. copy, Escape")
      (lambda ()
        (let ((source (current-buffer)) (window (selected-window)))
          (cl-letf (((symbol-function 'emacsvox-eat--submit) #'ignore))
            (emacsvox-eat-review-screen)
            (should (eq (selected-window) window))
            (should (looking-at-p "  Screen key bindings"))
            (should (string-search "Literal ^A" (buffer-string)))
            (emacsvox-eat-review-quit)
            (should (eq (current-buffer) source)))))
      '(:key ?\s) "\e[H  Screen key bindings, page 2 of 2.\e[K\r\n\e[K\r\n:kB: focus prev\e[K"
      "\r\n[Press Space or Return to end.]\e[K\r\n"
      '(:wait 100) '(:speech "Screen help, page 2 of 2. Space or Return to close.") '(:icons scroll)
      #'emacsvox-eat-speak-active-area '(:speech "After control a\nShift Tab, focus prev")
      '(:key ?\r) (concat "\e[2J" bar) '(:wait 110) '(:speech "Screen help closed") '(:icons close-object)))))

(ert-deftest emacsvox-eat-gnu-screen-chooser-order ()
  "A change of order can leave the same window selected."
  (let ((heading (format "\e[H%-55sFlags" " Num Name"))
        (selected (format "\e[7m%4d %-55s\e[m" 1 "logs")))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\")
           (concat (emacsvox-eat-test--gnu-caption "  --") heading
                   "\e[3;1H   0 shell\e[4;1H" selected "\r")
           '(:wait 110) '(:speech "Windows. Window 1, logs. Return to select.")
           '(:key ?m) (concat "\e[3;1H" selected "\e[4;1H\e[K   0 shell\e[3;1H")
           '(:wait 110) '(:speech "Window order changed. Window 1, logs")
           '(:key ?g) '(:wait 110) '(:speech "Group nesting toggle requested")
           '(:key ?a) '(:wait 110) '(:speech "All windows requested")
           '(:key ?\C-g) (concat "\e[2J" (emacsvox-eat-test--gnu-caption))
           '(:wait 110) '(:speech "Cancelled")))))

(ert-deftest emacsvox-eat-gnu-screen-choices ()
  "Follow the selected window, nested question and final caption."
  (cl-labels ((item (number name) (format "\e[7m%4d %-55s\e[m" number name)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\")
           (concat (emacsvox-eat-test--gnu-caption "  --")
                   (format "\e[H%-55sFlags" " Num Name") "\e[3;1H" (item 0 "shell")
                   "\e[4;1H   1 build logs\e[3;1H")
           '(:wait 100) '(:speech "Windows. Window 0, shell. Return to select.") '(:icons open-object)
           '(:key down) (concat "\e[3;1H\e[K   0 shell\e[4;1H" (item 1 "build logs") "\r")
           '(:wait 110) '(:speech "Window 1, build logs") '(:icons select-object)
           '(:key ?K) "\e[5;1H\e[7mReally kill window 1 (build logs) [y/n]\e[m"
           '(:wait 100) '(:speech "Kill window 1, build logs? y for yes, n for no.") '(:icons ask-question)
           '(:key ?n) "\e[5;1H\e[K\e[4;1H" '(:wait 100)
           '(:speech "Cancelled. Window 1, build logs") '(:icons n-answer)
           '(:key ?/) "\e[5;1H\e[7mSearch: \e[m" '(:wait 110) '(:speech "Find window")
           '(:key ?\C-g) "\e[5;1H\e[K\e[4;1H" '(:wait 100) '(:speech "Window 1, build logs")
           '(:key ?\r) (concat "\e[2J" (emacsvox-eat-test--gnu-caption "   1 build logs"))
           '(:wait 100) '(:speech "Window 1, build logs")))))

(ert-deftest emacsvox-eat-gnu-screen-copy-notices ()
  "Changing join and append options and checking margins must leave copy motion active."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar "\e[Hfirst row\r\nsecond word\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\[)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 3, column 7")
           '(:key ?J) (emacsvox-eat-test--gnu-message "Lines joined with blanks") '(:wait 100)
           '(:speech "Lines joined with blanks")
           '(:key ?a) (emacsvox-eat-test--gnu-message ":set append") '(:wait 110) '(:speech "Append on")
           '(:key ?\C-g) (emacsvox-eat-test--gnu-message "Column 7(1..30) Line 3(+1024)")
           '(:wait 110) '(:speech "Row 3, column 7, margins 1 to 30")
           '(:key up) (concat bar "\e[2;1H") '(:wait 100) '(:speech "second word")
           '(:key ?w) "\e[2;8H" '(:wait 100) '(:speech "word")
           '(:key ?B) "\e[2;7H" '(:wait 100) '(:speech "word")
           '(:key ?E) "\e[2;12H" '(:wait 100) '(:speech "word")
           '(:key ?b) "\e[2;1H" '(:wait 100) '(:speech "second")
           '(:key ?f) '(:wait 110) '(:speech "Find forward, press a character")
           '(:key ?o) "\e[2;4H" '(:wait 100) '(:speech ?o)
           '(:key ?v) (emacsvox-eat-test--gnu-message ":set nu") '(:wait 100) '(:speech "Skip line numbers")
           '(:key ?V) (emacsvox-eat-test--gnu-message ":set nonu") '(:wait 100) '(:speech "Include line numbers")
           '(:key ?0) (concat bar "\e[2;1H") '(:wait 100) '(:speech ?s)
           '(:key ?q) (emacsvox-eat-test--gnu-message "Copy mode aborted") '(:wait 100)
           '(:speech "Copy mode cancelled")))))

(ert-deftest emacsvox-eat-gnu-screen-copy-highlight ()
  "Read the new row or word while extending a visible mark, never the copied range."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar "\e[Hfirst row\r\nsecond word\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\[)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 3, column 7") '(:icons open-object)
           '(:key up) (concat bar "\e[2;1H") '(:wait 100) '(:speech "second word")
           '(:key ?y) "\r\e[7msecond word\e[m\r" '(:wait 100) '(:speech "Line selected") '(:icons mark-object)
           '(:key ?k) "\e[1;1H\e[7mfirst row\e[m\r" '(:wait 100) '(:speech "first row") '(:icons mark-object)
           '(:key ?w) "\rfirst \e[7mrow\e[m\e[1;7H" '(:wait 100) '(:speech "row") '(:icons mark-object)
           '(:key ?\s) (emacsvox-eat-test--gnu-message "Copied 15 characters into buffer") '(:wait 100)
           '(:speech "Copied 15 characters") '(:icons save-object)))))

(ert-deftest emacsvox-eat-gnu-screen-copy-incremental-search ()
  "The field can change while the cursor stays on the document match."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar "\e[Hbegin\r\nbeta\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\[)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 3, column 7")
           '(:key ?\C-r) (concat bar "\e[5;1H\e[7mI-search backward: \e[m\e[3;7H") '(:wait 100)
           '(:speech "Incremental search backward")
           '(:key ?b) "\e[5;20H\e[7mb\e[m\e[2;1H" '(:wait 100) '(:speech ?b)
           '(:key ?e) "\e[5;21H\e[7me\e[m\e[2;1H" '(:wait 100) '(:speech ?e)
           '(:key ?\C-r) "\e[1;1H" '(:wait 100) '(:speech "begin")
           '(:key ?\C-r) "\e[5;1H\e[7mfailing I-search backward: be\e[m\e[1;1H"
           '(:wait 100) '(:speech "Pattern not found")
           '(:key ?\C-g) "\e[5;1H\e[K\e[3;7H" '(:wait 100) '(:speech "Cancelled")
           '(:key up) "\e[2;1H" '(:wait 100) '(:speech "beta")
           '(:key ?\C-s) "\e[5;1H\e[7mI-search: \e[m\e[2;1H"
           '(:wait 100) '(:speech "Incremental search forward")
           '(:key ?w) "\e[5;11H\e[7mw\e[m\e[3;1H" '(:wait 100) '(:speech ?w)
           ;; Screen waits for an Escape sequence and clears the field
           ;; with spaces. The next arrow can also clear the exit notice.
           '(:key escape) '(:wait 310) '(:speech)
           (concat "\e[5;1H" (make-string 60 ?\s) "\e[3;1H") '(:wait 100) '(:speech "work$")
           '(:key right) "\e[3;2H" '(:wait 100) '(:speech ?o)
           '(:key ?q) (emacsvox-eat-test--gnu-message "Copy mode aborted")
           '(:wait 110) '(:speech "Copy mode cancelled")
           '(:key up) (concat "\e[6;1H\e[7m" (format "%-60s" "   0 shell") "\e[m\e[3;7Hecho first")
           '(:wait 110) '(:speech "echo first")))))

(ert-deftest emacsvox-eat-gnu-screen-resume-vim ()
  "A motion can dismiss a copy notice and move the Vim cursor in one redraw."
  (dolist (nested '(nil t))
    (let ((bar (emacsvox-eat-test--gnu-caption)))
      (emacsvox-eat-test--replay
       60 (if nested 7 6)
       (list (concat "\e[?1049h" (when nested "\e[7;1H[lab] 0:ssh*")
                     bar "\e[Halpha\r\nbeta\r\ngamma\e[5;1H3,1 All\e[3;1H")
             '(:wait 100) '(:speech)
             (lambda () (emacsvox-eat--set-application-profile 'vim))
             '(:key ?\C-a) '(:key ?\[)
             (emacsvox-eat-test--gnu-message "Copy mode - Column 1 Line 3(+100)")
             '(:wait 110) (list :speech (concat (when nested "Screen. ") "Copy mode. Row 3, column 1"))
             '(:key up) (concat bar "\e[5;1H3,1 All\e[2;1H") '(:wait 110) '(:speech "beta")
             '(:key ?q) (emacsvox-eat-test--gnu-message "Copy mode aborted")
             '(:wait 110) '(:speech "Copy mode cancelled")
             '(:key ?k) (concat bar "\e[5;1H2,1 All\e[2;1H") '(:wait 110) '(:speech "beta")
             '(:sent "\C-a[\e[Aqk"))))))

(ert-deftest emacsvox-eat-gnu-screen-resume-history ()
  "Respect the restored window when an arrow dismisses a status message."
  (dolist (change '(same redraw switch delayed changed interrupted))
    (ert-info ((format "Restoring %s" change))
      (emacsvox-eat-test--replay
       60 6
       (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption) "\e[Hhost$ ")
             '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?n)
             (concat (when (eq change 'changed) "\e[2;1Hother output")
                     (emacsvox-eat-test--gnu-message "No other window."))
             '(:wait 110) '(:speech "No other window.")
             '(:key up)
             (pcase change
               ('delayed '(:wait 5000))
               ('redraw (emacsvox-eat-test--gnu-message "No other window."))
               ('interrupted #'emacsvox-eat--interrupt-interaction)
               (_ '(:wait 5)))
             '(:wait 100) '(:speech)
             (concat (emacsvox-eat-test--gnu-caption (when (eq change 'switch) "   1 files"))
                     "\e[1;7Hecho history")
             '(:wait 110)
             (pcase change
               ((or 'same 'redraw) '(:speech "echo history"))
               ('switch '(:speech "Window 1, files"))
               (_ '(:speech)))
             '(:sent "\C-an\e[A"))))))

(ert-deftest emacsvox-eat-gnu-screen-resume-region ()
  "A message at the bottom can obscure the focus in any region."
  (dolist (layout '(screen-h screen-v))
    (dolist (second '(nil t))
      (ert-info ((format "Restoring %s second=%s" layout second))
        (cl-labels ((draw (input)
                      (emacsvox-eat-test--pane layout (list "first" (concat "host$ " input))
                                                "PRIVATE" second)))
          (let ((row (if (eq layout 'screen-h) 12 6)))
            (emacsvox-eat-test--replay
             41 row
             (list (concat "\e[?1049h" (draw "")) '(:wait 100) '(:speech)
                   '(:key ?\C-a) '(:key ?r)
                   (format "\e[%d;1H\e[7m-wrap\e[m  \b\b" row)
                   '(:wait 110) '(:speech "Wrap off")
                   '(:key up) (draw "echo hi") '(:wait 110) '(:speech "echo hi")
                   '(:key down) (draw "") '(:wait 110) '(:speech "Empty terminal input")
                   '(:key ?\C-a) '(:key ?r)
                   (format "\e[%d;1H\e[7m+wrap\e[m  \b\b" row)
                   '(:wait 110) '(:speech "Wrap on")
                   '(:key up) (emacsvox-eat-test--pane layout '("first" "host$ PRIVATE") "B" (not second))
                   '(:wait 110)
                   (list :speech (if (eq layout 'screen-h)
                                     (if second "Window 0, shell, top region" "Window 1, shell, bottom region")
                                   (if second "Window 0, shell, left region" "Window 1, shell, right region")))
                   '(:sent "\C-ar\e[A\e[B\C-ar\e[A")))))))))

(ert-deftest emacsvox-eat-gnu-screen-copy-append ()
  "A completed append, even in the title, speaks the count and releases copy mode."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (dolist (title '(nil t))
      (emacsvox-eat-test--replay
       60 6
       (list (concat "\e[?1049h" bar "\e[Hsecret\r\nwork$ ") '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?\[)
             (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 2(+1024) (60,5)")
             '(:wait 110) '(:speech "Copy mode. Row 2, column 7") '(:icons open-object)
             '(:key ?A)
             (if title (concat bar "\e]2;Appended 6 characters to buffer\e\\")
               (emacsvox-eat-test--gnu-message "Appended 6 characters to buffer"))
             '(:wait 110) '(:speech "Appended 6 characters") '(:icons save-object)
             '(:key ?\C-a) bar '(:key ?A) "\e[5;1H\e[7mSet window's title to: shell"
             '(:wait 110) '(:speech "Window title, shell"))))))

(ert-deftest emacsvox-eat-gnu-screen-copy ()
  "Read cursor motion after the notice clears. Never quote copied or pasted text."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar "\e[Hfirst\r\nsecond\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\[)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 3, column 7") '(:icons open-object)
           '(:key up) (concat bar "\e[2;7H") '(:wait 100) '(:speech "second")
           '(:key left) "\b" '(:wait 100) '(:speech ?d)
           '(:key ?/) "\e[5;1H\e[7m/\e[m" '(:wait 100) '(:speech "Search forward") '(:icons ask-question)
           '(:key ?\r) (emacsvox-eat-test--gnu-message "Pattern not found") '(:wait 100)
           '(:speech "Pattern not found") '(:icons warn-user)
           '(:key ?\s) (emacsvox-eat-test--gnu-message "First mark set - Column 6 Line 2") '(:wait 110)
           '(:speech "First mark set. Row 2, column 6") '(:icons mark-object)
           '(:key up) (concat bar "\e[1;6H") '(:wait 100) '(:speech "first")
           '(:key ?\r) (emacsvox-eat-test--gnu-message "Copied 7 characters into buffer") '(:wait 100)
           '(:speech "Copied 7 characters") '(:icons save-object)
           '(:key ?\C-a) '(:key ?\]) (concat bar "\e[3;7HPRIVATE") '(:wait 110) '(:speech "Paste requested")))))

(ert-deftest emacsvox-eat-gnu-screen-status-privacy ()
  "Report results without a host, device or exchange path."
  (emacsvox-eat-test--replay
   60 6
   (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
         '(:key ?\C-a) '(:key ?t) (emacsvox-eat-test--gnu-message "13:08:03 Jan  2 PRIVATE 1.0 2.0 3.0")
         '(:wait 100) '(:speech "13:08:03") '(:icons time)
         '(:key ?\C-a) '(:key ?>) (emacsvox-eat-test--gnu-message "Copybuffer written to \"PRIVATE\".")
         '(:wait 110) '(:speech "Exchange file written")
         '(:key ?\C-a) '(:key ?H) (emacsvox-eat-test--gnu-message "Appending to logfile \"PRIVATE\".")
         '(:wait 110) '(:speech "Logging on")
         '(:key ?\C-a) '(:key ?H) (emacsvox-eat-test--gnu-message "Logfile \"PRIVATE\" closed.")
         '(:wait 110) '(:speech "Logging off")
         '(:key ?\C-a) '(:key ?*) (emacsvox-eat-test--gnu-caption)
         "\e[Hterm-type   size         user interface      window\r\n----------\r\n"
         "\e[7m eat-trueco  60x6        PRIVATE@/dev/pts/5   0(editor)\e[m"
         "\e[5;1H[Press Space to refresh; Return to end.]\e[3;1H"
         '(:wait 100) '(:speech "Displays. Display 1, 60 columns, 6 rows. Space to refresh, Return to close.")
         '(:key ?\r) (concat "\e[2J" (emacsvox-eat-test--gnu-caption))
         '(:wait 100) '(:speech "Displays closed"))))

(ert-deftest emacsvox-eat-gnu-screen-escape-and-lock-delay ()
  "Wait for Escape decoding. Fold a quick lock round trip into one request."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key escape) '(:wait 300) '(:speech)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 1(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 1, column 7")
           '(:key ?q) (emacsvox-eat-test--gnu-message "Copy mode aborted")
           '(:wait 110) '(:speech "Copy mode cancelled")
           '(:key ?\C-a) bar '(:wait 120) '(:speech) '(:key ?x)
           "\e[?1049l" '(:wait 10) (concat "\e[?1049h" bar)
           '(:wait 100) '(:speech "Lock requested")))))

(ert-deftest emacsvox-eat-gnu-screen-blank-regions ()
  "Follow empty regions after the last numbered window leaves the display."
  (let* ((blank (concat "\e[2J\e[12;1H\e[7m" (format "%-41s" "  --") "\e[m\e[H"))
         (two (concat blank "\e[6;1H\e[7m" (format "%-41s" "  --") "\e[m\e[H")))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (string-replace "1 shell" "--     "
                                               (emacsvox-eat-test--pane 'screen-h '("host$ ") "")))
           '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?X) blank '(:wait 100) '(:speech "Region removed. Empty region")
           #'emacsvox-eat-describe-layout '(:speech "GNU Screen. One region, empty.")
           '(:key ?\C-a) '(:key ?S) two '(:wait 100) '(:speech "Split, top region")
           #'emacsvox-eat-describe-layout
           '(:speech "GNU Screen. 2 regions. Top region, empty, selected. Bottom region, empty.")
           '(:key ?\C-a) '(:key ?\t) "\e[7;1H" '(:wait 100) '(:speech "Bottom region, empty")
           '(:key ?\C-a) '(:key ?Q) blank '(:wait 100) '(:speech "One region. Empty region")
           '(:key ?\C-a) '(:key ?X) '(:wait 120) '(:speech "Only one region")
           '(:key ?\C-a) '(:key ?c) (string-replace "  --    " "  1 work" blank)
           '(:wait 100) '(:speech "Window 1, work")))))

(ert-deftest emacsvox-eat-gnu-screen-split-in-one-column ()
  "Follow a T-shaped split without including the full-height neighbour."
  (let* ((start (concat "\e[?1049h\e[HPRIVATE\e[1;22Hwork$ "
                        (mapconcat (lambda (i) (format "\e[%d;21H\e[7m \e[m" i)) (number-sequence 1 11) "")
                        "\e[12;1H\e[7m" (format "%-21s%-20s" "   0 shell" "   1 build") "\e[m\e[1;28H"))
         (cut (concat "\e[6;22H\e[7m" (format "%-20s" "   1 build")
                      "\e[12;22H" (format "%-20s" "  --") "\e[m\e[1;28H")))
    (emacsvox-eat-test--replay
     41 12
     (list start '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?S) cut '(:wait 100) '(:speech "Split, top right region")
           (lambda ()
             (let* ((locations (emacsvox-eat--window-locations
                                emacsvox-eat--screen-snapshot emacsvox-eat--outer-screen 'layout))
                    (regions (nth 5 (car locations))))
               (should (equal (mapcar #'car regions) '((0 0 11 20) (0 21 5 41) (6 21 11 41))))
               (should (equal (string-trim (emacsvox-eat--active-review-text)) "work$"))))
           '(:key ?\C-a) '(:key ?\t) "\e[7;22H" '(:wait 110) '(:speech "Bottom right region, empty")
           '(:key ?\C-a) '(:key ?c) (concat "\e[12;22H\e[7m" (format "%-20s" "   2 editor") "\e[m\e[7;22H")
           '(:wait 100) '(:speech "Window 2, editor, bottom right region")))
    ;; With the other column empty, only part of a row above the two
    ;; empty captions still identifies the visible window.
    (emacsvox-eat-test--replay
     41 12
     (list (string-replace "PRIVATE" "       " (string-replace "0 shell" "--     " start))
           '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?S) cut '(:wait 100) '(:speech "Split, top right region")
           '(:key ?\C-a) '(:key ?\t) "\e[7;22H" '(:wait 110) '(:speech "Bottom right region, empty")
           '(:key ?\C-a) '(:key ?\t) "\e[H" '(:wait 110) '(:speech "Left region, empty")
           '(:key ?\C-a) '(:key ?\t) "\e[1;28H" '(:wait 110) '(:speech "Window 1, build, top right region")))))

(ert-deftest emacsvox-eat-gnu-screen-hardstatus ()
  "Follow a delayed status in the terminal title without reading unrelated titles."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?n) "\e]2;No other window.\e\\" '(:wait 110)
           '(:speech "No other window.") '(:icons warn-user)
           '(:key ?\C-a) '(:key ?9) '(:wait 840) '(:speech) "\e]2;0* shell\e\\"
           '(:wait 110) '(:speech "Window 9 not selected. Current window 0, shell") '(:icons warn-user)
           '(:key ?\C-a) '(:key ?\[) "\e]2;Copy mode - Column 7 Line 1(+100) (60,5)\e\\"
           '(:wait 110) '(:speech "Copy mode. Row 1, column 7")
           '(:key down) "\e[2;1Hsecond" '(:wait 110) '(:speech "second")
           '(:key ?\s) '(:wait 750) '(:speech) "\e]2;First mark set - Column 7 Line 2\e\\"
           '(:wait 110) '(:speech "First mark set. Row 2, column 7")
           '(:key ?q) "\e]2;Copy mode aborted\e\\" '(:wait 120) '(:speech "Copy mode cancelled")
           '(:key ?\C-a) '(:key ?c) '(:wait 790) '(:speech)
           (emacsvox-eat-test--gnu-caption "   1 build") '(:wait 120) '(:speech "Window 1, build")
           '(:key ?\C-a) '(:key ?f) "\e]2;This is window 5 (PRIVATE).\e\\" '(:wait 110)
           '(:speech "Flow control requested") "\e]2;PRIVATE\e\\" '(:wait 120) '(:speech)
           '(:key ?\C-a) '(:key ?H) "\e]2;Appending to logfile \"PRIVATE\".\e\\"
           '(:wait 110) '(:speech "Logging on")))))

(ert-deftest emacsvox-eat-gnu-screen-narrow-region ()
  "A width error is not a question. The display list can end in a plain dollar sign."
  (emacsvox-eat-test--replay
   47 8
   (list (concat "\e[?1049h\e[H"
                 (mapconcat (lambda (i) (format "\e[%d;24H\e[7m \e[m" i)) (number-sequence 1 7) "")
                 "\e[8;1H\e[7m" (format "%-24s%-23s" "   0 shell" "  --") "\e[m\e[H")
         '(:wait 100) '(:speech)
         '(:key ?\C-a) '(:key ?k) "\e[8;1H\e[7mWidth 7 chars too small\e[m  \b\b"
         '(:wait 100) '(:speech "Region too narrow by 7 columns") '(:icons warn-user)
         '(:key ?\C-a) '(:key ?*)
         (concat "\e[8;1H\e[7m" (format "%-24s%-23s" "   0 shell" "  --") "\e[m"
                 "\e[Hterm-type   size      $\e[2;1H---------- ------- ---$"
                 "\e[3;1H\e[7m eat-trueco  47x8     \e[m$\e[7;1H[Press Space to refres\e[3;1H")
         '(:wait 100) '(:speech "Displays. Display 1, 47 columns, 8 rows. Space to refresh, Return to close."))))

(ert-deftest emacsvox-eat-gnu-screen-question-evidence ()
  "An incomplete or hidden row cannot invite a destructive answer."
  (dolist (line '("\e[7mReally kill this window [y" "Really kill this window [y/n]"
                  "\e[7;48;2;12;24;36;8mReally kill this window [y/n]" "\e[7mReally quit and kill all your windows [y/n]"))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?k) (concat "\e[5;1H" line "\e[m")
           '(:wait 110) '(:speech "Window confirmation requested") '(:icons)
           '(:sent "\C-ak")))))

(ert-deftest emacsvox-eat-gnu-screen-edit-and-output ()
  "Keep prompt speech and field echo independent in Screen."
  (dolist (output '(nil t))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           (lambda () (setq emacsvox-eat--alternate-screen-output output
                            emacsvox-eat--alternate-screen-editing (not output)))
           '(:key ?\C-a) '(:key ?A) "\e[5;1H\e[7mSet window's title to: notes" '(:wait 110)
           (if output '(:speech "Window title, notes") '(:speech))
           #'emacsvox-eat-speak-active-area '(:speech "Window title, notes")
           '(:key left) "\b" '(:wait 110) (if output '(:speech) '(:speech ?s))
           '(:key ?x) "xs\b" '(:wait 110) (if output '(:speech) '(:speech ?x))
           '(:key ?\C-g) "\e[m" (emacsvox-eat-test--gnu-caption) '(:wait 100)
           (if output '(:speech "Cancelled") '(:speech))))))

(ert-deftest emacsvox-eat-gnu-screen-exit ()
  "Keep detach and suspension speech free of command arguments."
  (dolist (example '((?d "[detached from 101.PRIVATE]" "Screen detached")
                     (?z "[1]+  Stopped  screen -S PRIVATE" "Screen suspended")))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           '(:key ?\C-a) (list :key (car example))
           (concat "\e[?1049l" (cadr example) "\r\nwork$ ") '(:wait 110)
           (list :speech (nth 2 example)) '(:icons close-object)))))

(ert-deftest emacsvox-eat-screen-empty-region ()
  "An empty Screen region has a position and cannot read its neighbour."
  (dolist (vertical '(nil t))
    (let* ((split (emacsvox-eat-test--pane (if vertical 'screen-v 'screen-h) '("host$ ") "private"))
           (empty (string-replace "1 shell" "--     " split))
           (move (if vertical "\e[1;22H" "\e[7;1H")))
      (emacsvox-eat-test--replay
       41 (if vertical 6 12)
       (list (concat "\e[?1049h" empty) '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?\t) move '(:wait 100)
             (list :speech (if vertical "Right region, empty" "Bottom region, empty"))
             '(:key ?\C-a) '(:key ?1) (concat split move) '(:wait 100)
             (list :speech (if vertical "Window 1, shell, right region" "Window 1, shell, bottom region"))
             '(:sent "\C-a\t\C-a1"))))))

(ert-deftest emacsvox-eat-screen-nested-window-name ()
  "Announce the level that changed when Screen is running in tmux."
  (emacsvox-eat-test--replay
   40 7
   (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "0 old")
                 "\e[7;1H[outer] 0:ssh*\e[Hhost$ ")
         '(:wait 100) '(:speech) '(:key ?\C-a) '(:key ?n)
         (concat "\e[6;1H" (emacsvox-eat-test--status-row "2 build") "\e[1;7H")
         '(:wait 100) '(:speech "Screen. Window 2, build")
         '(:key ?\C-b) '(:key ?p) "\e[7;1H[outer] 3:shell*\e[1;7H"
         '(:wait 100) '(:speech "tmux. Window 3, shell") '(:sent "\C-an\C-bp"))))

(ert-deftest emacsvox-eat-tmux-top-bar-and-mixed-splits ()
  "A partial horizontal divider inside a column uses terminal coordinates."
  (emacsvox-eat-test--replay
   41 8
   (list (lambda () (setq emacsvox-eat-verbosity 'terse
                          emacsvox-eat--alternate-screen-editing nil))
         (concat "\e[?1049h[0] 0:bash*"
                 (cl-loop for row from 2 to 8 concat (format "\e[%d;21H│" row))
                 "\e[2;1Hhost$ \e[2;22Hother$ \e[2;7H")
         '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?\") (concat "\e[5;1H" (make-string 20 ?─) "┤\e[6;1Hhost$ ")
         '(:wait 100) '(:speech "Split, bottom left pane")
         '(:key ?\C-b) '(:key ?o) "\e[2;29H" '(:wait 100) '(:speech "Right pane, bash")
         #'emacsvox-eat-describe-layout
         '(:speech "tmux window 0, bash. 3 panes. Top left pane. Right pane, selected. Bottom left pane.")
         '(:key ?\C-b) '(:key ?o) "\e[2;7H" '(:wait 100) '(:speech "Top left pane, bash")
         (lambda () (emacsvox-eat-describe-layout t))
         '(:speech "tmux window 0, bash. 3 panes. Top left pane, selected, rows 2 through 4, columns 1 through 20. Right pane, rows 2 through 8, columns 22 through 41. Bottom left pane, rows 6 through 8, columns 1 through 20.")
         (lambda ()
           (let ((description (emacsvox-eat--explain-view)))
             (should (string-match-p "tmux window 0, top left pane" description))
             (should (string-match-p "tmux position" description))))
         '(:sent "\C-b\"\C-bo\C-bo"))))

(defun emacsvox-eat-test--tmux-question (question &optional row)
  "Put QUESTION on a coloured 41-column tmux status ROW and move the cursor."
  (format "\e[%d;1H\e[30;43m%-41s\e[m\e[%d;%dH" (or row 6) question
          (or row 6) (+ (string-width question) 2)))

(ert-deftest emacsvox-eat-tmux-nested-screen-questions ()
  "Use Screen's own reader under tmux, including a field, copy mode and an outer switch."
  (let* ((outer "\e[7;1H[outer] 0:ssh*")
         (caption (concat "\e[6;1H" (emacsvox-eat-test--status-row "0 work")))
         (home (concat caption "\e[5;1H\e[K\e[3;7H")))
    (emacsvox-eat-test--replay
     40 7
     (list (concat "\e[?1049h" outer caption "\e[Hfirst row\r\nsecond row\r\nwork$ ")
           '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?k) "\e[5;1H\e[7mReally kill this window [y/n]\e[m"
           '(:wait 110) '(:speech "Screen. Kill this window? y for yes, n for no.") '(:icons ask-question)
           '(:key ?\C-b) '(:key ?o) '(:wait 110) '(:speech "Only one pane, ssh") '(:icons select-object)
           '(:key ?n) home '(:wait 110) '(:speech "Cancelled") '(:icons n-answer)
           '(:key ?\C-a) '(:key ?A) "\e[5;1H\e[7mSet window's title to: work"
           '(:wait 110) '(:speech "Screen. Window title, work")
           '(:key ?s) "s" '(:wait 110) '(:speech ?s)
           '(:key ?\C-g) (concat "\e[m" home) '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-a) '(:key ?\[) (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+100)")
           '(:wait 110) '(:speech "Screen. Copy mode. Row 3, column 7")
           '(:key up) (concat caption "\e[2;7H") '(:wait 110) '(:speech "second row")
           '(:key ?\C-b) '(:key ?\C-b) "\e[Hprevious page\e[1;7H"
           '(:wait 110) '(:speech "previous page")
           '(:key down) "\e[2;7H" '(:wait 110) '(:speech "second row")
           '(:key ?\C-b) '(:key ?n) "\e[2J\e[7;1H[outer] 1:local*\e[HPRIVATE$ "
           '(:wait 110) '(:speech "tmux. Window 1, local")
           '(:sent "\C-ak\C-bon\C-aAs\C-g\C-a[\e[A\C-b\C-b\e[B\C-bn")))))

(ert-deftest emacsvox-eat-gnu-screen-nested-tmux ()
  "A covered inner bar keeps its identity through a confirmation and a prompt."
  (let ((bar "\e[6;1H[lab] 0:logs*\e[K\e[1;7H")
        (caption (format "\e[7;1H\e[7m%-41s\e[m" "  0 outer")))
    (emacsvox-eat-test--replay
     41 7
     (list (concat "\e[?1049h" caption "\e[Hwork$ " bar) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)")
           '(:wait 110) '(:speech "tmux. Kill pane 0? Lowercase y for yes, n for no.") '(:icons ask-short-question)
           '(:key ?\C-a) '(:key ?\t) '(:wait 110) '(:speech "Only one region") '(:icons warn-user)
           '(:key ?n) bar '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-b) '(:key ?$) (emacsvox-eat-test--tmux-field "(rename-session) lab")
           '(:wait 110) '(:speech "tmux. Rename session, lab")
           '(:key ?\C-a) '(:key ?a) (emacsvox-eat-test--tmux-field "(rename-session) lab" 17)
           '(:wait 110) '(:speech ?l)
           '(:key end) (emacsvox-eat-test--tmux-field "(rename-session) lab")
           '(:wait 110) '(:speech "End of field")
           '(:key ?s) (emacsvox-eat-test--tmux-field "(rename-session) labs")
           '(:wait 110) '(:speech ?s)
           '(:key ?\C-g) bar '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-b) '(:key ?n)
           "\e[6;1H[lab] 0:logs- 1:build*\e[K\e[1;7H" '(:wait 120) '(:speech "tmux. Window 1, build")
           '(:key ?\C-b) '(:key ?o) '(:wait 120) '(:speech "Only one pane, build")
           '(:sent "\C-bx\C-a\tn\C-b$\C-aa\e[Fs\C-g\C-bn\C-bo")))))

(ert-deftest emacsvox-eat-tmux-nested-screen-split ()
  "Bound inner input to the active pane, including a title next to private text."
  (let* ((neighbour "PRIVATE")
         (body (emacsvox-eat-test--pane 'tmux-h '("work$ ") neighbour t))
         (caption (format "\e[11;1H\e[7m%-41s\e[m\e[7;7H" "  0 build"))
         (prompt "\e[10;1H\e[7mSet window's title to: build\e[m"))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" body caption) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?A) prompt '(:wait 110) '(:speech "Screen. Window title, build")
           (lambda () (should (equal (emacsvox-eat--active-review-text) "Window title, build")))
           '(:key ?\C-g) (concat body caption) '(:wait 100) '(:speech "Cancelled")
           '(:key ?\C-a) '(:key ?A) (concat prompt "\e[1;4H")
           '(:wait 110) '(:speech "Top pane, bash")
           "\e[1;1H\e[7mSet window's title to: PRIVATE\e[m" '(:wait 110) '(:speech)))))

(ert-deftest emacsvox-eat-tmux-nested-screen-empty ()
  "A numbered Screen caption confirms the neighbouring empty region under tmux."
  (let ((blank (emacsvox-eat-test--status-row "  --"))
        (shell (emacsvox-eat-test--status-row "  0 work")))
    (emacsvox-eat-test--replay
     40 9
     (list (concat "\e[?1049h\e[9;1H[lab] 0:outer*\e[8;1H" shell "\e[Hwork$ ")
           '(:wait 110) '(:speech)
           '(:key ?\C-a) '(:key ?S) (concat "\e[4;1H" shell "\e[8;1H" blank "\e[1;7H")
           '(:wait 110) '(:speech "Split, top region")
           '(:key ?\C-a) '(:key ?\t) "\e[5;1H" '(:wait 110) '(:speech "Bottom region, empty")
           '(:key ?\C-a) '(:key ?c) '(:wait 130) '(:speech)
           (concat "\e[8;1H" (emacsvox-eat-test--status-row "  1 logs") "\e[5;1Hwork$ ")
           '(:wait 110) '(:speech "Screen. Window 1, logs, bottom region")
           '(:key ?\C-b) '(:key ?n) "\e[2J\e[9;1H[lab] 1:local*\e[Hwork$ "
           '(:wait 110) '(:speech "tmux. Window 1, local")
           '(:key ?\C-b) '(:key ?p) (concat "\e[9;1H[lab] 0:outer*\e[8;1H" shell "\e[1;7H")
           '(:wait 110) '(:speech "tmux. Window 0, outer")))))

(ert-deftest emacsvox-eat-tmux-nested-screen-blank-review ()
  "Keep the verified outer window and describe only the inner empty region."
  (let ((shell (emacsvox-eat-test--status-row "  0 work")))
    (emacsvox-eat-test--replay
     40 7
     (list (concat "\e[?1049h\e[7;1H[lab] 0:outer*\e[6;1H" shell "\e[Hwork$ ")
           '(:wait 110) '(:speech)
           '(:key ?\C-a) '(:key ?-) (concat "\e[2J\e[7;1H[lab] 0:outer*\e[6;1H"
                                            (emacsvox-eat-test--status-row "  --") "\e[H")
           '(:wait 110) '(:speech "Screen. Empty region")
           (lambda ()
             (let ((text (emacsvox-eat--layout-description emacsvox-eat--outer-screen t)))
               (should (string-match-p "tmux window 0, outer" text))
               (should (string-match-p "Inside, GNU Screen" text))
               (should (string-match-p "empty" (downcase text)))))
           '(:key ?\C-a) '(:key ?c)
           (concat "\e[6;1H" (emacsvox-eat-test--status-row "  1 logs") "\e[Hwork$ ")
           '(:wait 110) '(:speech "Screen. Window 1, logs")))))

(ert-deftest emacsvox-eat-gnu-screen-nested-tmux-opposite-bars ()
  "Distinguish the two nesting orders when the final display is identical."
  (let* ((tmux "\e[H[lab] 0:logs*\e[K")
         (caption (format "\e[7;1H\e[7m%-41s\e[m" "  0 outer"))
         (both (concat tmux caption "\e[2;1Hwork$ ")))
    (dolist (inside '(screen tmux))
      (let ((screen (eq inside 'screen)))
        (emacsvox-eat-test--replay
         41 7
         (list (concat "\e[?1049h" (if screen tmux caption) "\e[2;1Hwork$ ")
               '(:wait 110) '(:speech)
               both '(:wait 110) '(:speech)
               (lambda ()
                 (should (equal (mapcar #'caar (emacsvox-eat--window-locations
                                                  emacsvox-eat--screen-snapshot emacsvox-eat--outer-screen))
                                (if screen '(tmux screen) '(screen tmux)))))
               '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)" 1)
               '(:wait 110) (list :speech (concat (unless screen "tmux. ")
                                                   "Kill pane 0? Lowercase y for yes, n for no."))
               '(:key ?n) both '(:wait 110) '(:speech "Cancelled")
               '(:key ?\C-a) '(:key ?k) "\e[6;1H\e[7mReally kill this window [y/n]\e[m"
               '(:wait 110) (list :speech (concat (when screen "Screen. ")
                                                   "Kill this window? y for yes, n for no."))
               '(:key ?n) (concat "\e[6;1H\e[K" both) '(:wait 110) '(:speech "Cancelled")))))))

(ert-deftest emacsvox-eat-tmux-nested-forward-prefix ()
  "Route a repeated prefix once, and forget it when the outer window changes."
  (let* ((inner "\e[6;1H[remote] 0:work*\e[K\e[1;7H")
         (outer "\e[7;1H[lab] 0:ssh*\e[K")
         (both (concat outer inner)))
    (emacsvox-eat-test--replay
     41 7
     (list (concat "\e[?1049h\e[Hwork$ " both) '(:wait 110) '(:speech)
           '(:key ?\C-b) '(:key ?\C-b) '(:wait 110) '(:speech)
           '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)")
           '(:wait 110) '(:speech "tmux. Kill pane 0? Lowercase y for yes, n for no.")
           '(:key ?n) inner '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 1? (y/n)" 7)
           '(:wait 110) '(:speech "Kill pane 1? Lowercase y for yes, n for no.")
           '(:key ?n) both '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-b) '(:key ?\C-b)
           "\e[7;1H[lab] 1:other*\e[K\e[1;7H" '(:wait 110) '(:speech "tmux. Window 1, other")
           '(:key ?x) '(:wait 110) '(:speech)
           '(:sent "\C-b\C-bxn\C-bxn\C-b\C-bx")))))

(ert-deftest emacsvox-eat-tmux-nested-screen-redraw ()
  "A redraw preserves the inner field. An outer question can cover it temporarily."
  (let* ((outer "\e[7;1H[lab] 0:ssh*\e[K")
         (caption (format "\e[6;1H\e[7m%-41s\e[m" "  0 work"))
         (field "\e[5;1H\e[7mSet window's title to: work")
         (redraw (concat outer caption field)))
    (emacsvox-eat-test--replay
     41 7
     (list (concat "\e[?1049h" outer caption "\e[Hwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?A) field '(:wait 110) '(:speech "Screen. Window title, work")
           '(:key ?\C-b) '(:key ?r) (concat "\e[m" redraw)
           '(:wait 110) '(:speech "Refresh requested")
           '(:key ?s) "s" '(:wait 110) '(:speech ?s)
           '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)" 7)
           '(:wait 110) '(:speech "Kill pane 0? Lowercase y for yes, n for no.")
           (lambda ()
             (should-not (string-match-p "works" (prin1-to-string emacsvox-eat--screen-snapshot))))
           '(:key ?n) (concat redraw "s") '(:wait 110) '(:speech "Cancelled")
           '(:key ?x) "x" '(:wait 110) '(:speech ?x)
           '(:key ?\C-g) (concat "\e[m\e[5;1H\e[K" caption "\e[Hwork$ ")
           '(:wait 110) '(:speech "Cancelled")))))

(ert-deftest emacsvox-eat-gnu-screen-nested-tmux-redraw ()
  "Read the response to each question at its own level after Screen redraws."
  (let* ((caption (format "\e[7;1H\e[7m%-41s\e[m" "  0 outer"))
         (bar "\e[6;1H[lab] 0:logs*\e[K\e[1;7H")
         (question (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)")))
    (emacsvox-eat-test--replay
     41 7
     (list (concat "\e[?1049h" caption "\e[Hwork$ " bar) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?x) question '(:wait 110)
           '(:speech "tmux. Kill pane 0? Lowercase y for yes, n for no.")
           '(:key ?\C-a) '(:key ?l) (concat caption question)
           '(:wait 110) '(:speech "Redisplay requested")
           '(:key ?\C-a) '(:key ?k) "\e[6;1H\e[7mReally kill this window [y/n]\e[m"
           '(:wait 110) '(:speech "Kill this window? y for yes, n for no.")
           '(:key ?n) question '(:wait 110) '(:speech "Cancelled") '(:icons ask-short-question ask-question n-answer)
           '(:key ?n) bar '(:wait 110) '(:speech "Cancelled") '(:icons n-answer)))))

(ert-deftest emacsvox-eat-tmux-window-startup ()
  "Give a new shell time to start. Still acknowledge a missing response."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[lab] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?c) '(:wait 130) '(:speech)
         "\e[6;1H[lab] 0:logs- 1:shell*\e[1;7H"
         '(:wait 100) '(:speech "Window 1, shell") '(:icons open-object)
         '(:key ?\C-b) '(:key ?c) '(:wait 350) '(:speech "New window requested"))))

(ert-deftest emacsvox-eat-tmux-confirm-and-cancel ()
  "Read a question once, support review and never supply its answer."
  (dolist (profile '(terminal vim))
    (dolist (top '(nil t))
      (let* ((bar (if top "\e[H[0] 0:build logs*\e[K\e[2;7H"
                    "\e[6;1H[0] 0:build logs*\e[K\e[1;7H"))
             (prompt (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)" (if top 1 6))))
        (emacsvox-eat-test--replay
         41 6
         (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
               (lambda () (setq emacsvox-eat-application-profile profile))
               '(:key ?\C-b) '(:key ?x) prompt
               '(:wait 100) '(:speech "Kill pane 0? Lowercase y for yes, n for no.")
               prompt '(:wait 100) '(:speech) '(:icons ask-short-question)
               #'emacsvox-eat-speak-active-area '(:speech "Kill pane 0? Lowercase y for yes, n for no.")
               '(:sent "\C-bx") '(:key ?n) bar '(:wait 100) '(:speech "Cancelled")
               '(:icons n-answer)
               '(:key ?\C-b) '(:key ?&) (emacsvox-eat-test--tmux-question
                                          "kill-window build logs? (y/n)" (if top 1 6))
               '(:wait 100) '(:speech "Kill window build logs? Lowercase y for yes, n for no.")
               '(:icons ask-short-question)
               '(:sent "n\C-b&")))))))

(ert-deftest emacsvox-eat-tmux-confirm-split ()
  "The question replaces the whole bar even when the cursor leaves a split."
  (let ((split (emacsvox-eat-test--pane 'tmux-h '("host$ ") "PRIVATE" t)))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 1? (y/n)" 12)
           '(:wait 100) '(:speech "Kill pane 1? Lowercase y for yes, n for no.")
           '(:key ?y) "\e[2J\e[12;1H[0] 0:bash*\e[Hhost$ "
           '(:wait 100) '(:speech "Pane closed. One pane, bash")
           '(:icons ask-short-question y-answer) '(:sent "\C-bxy")))))

(ert-deftest emacsvox-eat-tmux-confirm-evidence ()
  "Never read a hidden, partial or unrelated question.  Honour speech controls."
  (dolist (case '(other hidden partial wrong-row hidden-cursor off pause stop focus))
    (ert-info ((format "%s" case))
      (emacsvox-eat-test--replay
       41 6
       (list (concat "\e[?1049h\e[6;1H" (if (eq case 'other) "plain" "[0] 0:code*") "\e[Hwork$ ")
             '(:wait 100) '(:speech)
             (lambda ()
               (pcase case
                 ('off (setq emacsvox-eat--alternate-screen-output nil))
                 ('pause (setq emacsvox-eat--interpretation-paused t))))
             '(:key ?\C-b) '(:key ?x)
             (concat (when (eq case 'hidden-cursor) "\e[?25l")
                     (emacsvox-eat-test--tmux-question
                      (pcase case ('partial "kill-pane 0? (y/")
                             ('hidden "kill-window \e[8msecret\e[28m? (y/n)")
                             (_ "kill-pane 0? (y/n)"))
                      (if (eq case 'wrong-row) 4 6)))
             (pcase case
               ('stop #'emacsvox-eat--interrupt-interaction)
               ('focus (lambda ()
                         (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () nil)))
                           (emacsvox-eat--check-foreground))))
               (_ '(:wait 10)))
             '(:wait 140) '(:speech) '(:icons) '(:sent "\C-bx"))))))

(ert-deftest emacsvox-eat-tmux-single-pane ()
  "Cycling a zoomed pane cannot establish the total number of panes."
  (dolist (profile '(terminal vim))
    (emacsvox-eat-test--replay
     41 6
     (list "\e[?1049h\e[6;1H[0] 0:build logs*\e[Hhost$ " '(:wait 100) '(:speech)
           (lambda () (setq emacsvox-eat-application-profile profile))
           '(:key ?o) '(:wait 120) '(:speech)
           '(:key ?\C-b) '(:key ?o) '(:wait 120) '(:speech "Only one pane, build logs")
           '(:key ?\C-b) '(:key ?o) "\e[1;7H" '(:wait 120) '(:speech "Only one pane, build logs")
           '(:key ?\C-b) '(:key ?o) '(:key ?\C-b) '(:key ?n)
           "\e[6;1H[0] 1:next*Z\e[K\e[1;7H" '(:wait 120)
           (list :speech (if (eq profile 'vim) "Window 1, next, zoomed, Shell" "Window 1, next, zoomed"))
           '(:key ?\C-b) '(:key ?o) '(:wait 120) '(:speech "Next pane requested")
           '(:sent "o\C-bo\C-bo\C-bo\C-bn\C-bo")))))

(ert-deftest emacsvox-eat-tmux-single-pane-guards ()
  "Do not guess at another pane after a context change or in other applications."
  (dolist (case '(other hidden off focus stop pause double-prefix changed interrupted))
    (ert-info ((format "%s" case))
      (emacsvox-eat-test--replay
       41 6
       (list (concat "\e[?1049h\e[6;1H" (pcase case ('other "not tmux") ('hidden "[0]") (_ "[0] 0:bash*"))
                     "\e[Hhost$ ")
             '(:wait 100) '(:speech)
             (lambda ()
               (pcase case
                 ('off (setq emacsvox-eat--alternate-screen-output nil))
                 ('pause (setq emacsvox-eat--interpretation-paused t))))
             '(:key ?\C-b) (if (eq case 'double-prefix) '(:key ?\C-b) '(:wait 20))
             '(:key ?o)
             (pcase case
               ('changed "o")
               ('interrupted '(:key ?x))
               ('stop #'emacsvox-eat--interrupt-interaction)
               ('focus (lambda ()
                         (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () nil)))
                           (emacsvox-eat--check-foreground))))
               (_ '(:wait 10)))
             '(:wait 130) (if (eq case 'changed) '(:speech ?o) '(:speech)))))))

(defun emacsvox-eat-test--tmux-field (text &optional column)
  "Render a 41-column status prompt with TEXT and cursor at zero-based COLUMN."
  (format "\e[6;1H\e[30;43m%-41s\e[m\e[6;%dH" text (1+ (or column (string-width text)))))

(ert-deftest emacsvox-eat-tmux-prompt-fields ()
  "Name each prompt and confirm cancellation without treating the pane as a reply."
  (dolist (entry '((?: ":" "tmux command") (?, "(rename-window) my work" "Rename window, my work")
                   (?$ "(rename-session) main" "Rename session, main") (?' "index " "Window index")
                   (?. "(move-window) " "Move window") (?f "(find-window) " "Find window")
                   (?/ "key " "Key help, press a key")))
    (let ((bar "\e[6;1H[main] 0:my work*\e[K\e[1;7H"))
      (emacsvox-eat-test--replay
       41 6
       (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
             '(:key ?\C-b) (list :key (car entry)) (emacsvox-eat-test--tmux-field (cadr entry))
             '(:wait 110) (list :speech (nth 2 entry)) '(:icons ask-question)
             '(:key ?\C-g) bar '(:wait 110) '(:speech "Cancelled") '(:icons close-object))))))

(ert-deftest emacsvox-eat-tmux-edit-field-and-submit ()
  "Echo only verified edits, announce the resulting name, and read a key lookup once."
  (dolist (profile '(terminal vim))
    (emacsvox-eat-test--replay
     41 6
     (list "\e[?1049h\e[6;1H[main] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
           (lambda () (setq emacsvox-eat-application-profile profile))
           '(:key ?\C-b) '(:key ?,) (emacsvox-eat-test--tmux-field "(rename-window) logs")
           '(:wait 110) '(:speech "Rename window, logs")
           '(:key ?x) (emacsvox-eat-test--tmux-field "(rename-window) logsx")
           '(:wait 110) '(:speech ?x)
           '(:key left) (emacsvox-eat-test--tmux-field "(rename-window) logsx" 20)
           '(:wait 110) '(:speech ?x)
           '(:key delete) (emacsvox-eat-test--tmux-field "(rename-window) logs")
           '(:wait 110) '(:speech deletion ?x)
           '(:key ?2) (emacsvox-eat-test--tmux-field "(rename-window) logs2")
           '(:wait 110) '(:speech ?2)
           '(:key ?\r) "\e[6;1H[main] 0:logs2*\e[K\e[1;7H" '(:wait 110) '(:speech "Window 0, logs2")
           '(:key ?\C-b) '(:key ?/) (emacsvox-eat-test--tmux-field "key ")
           '(:wait 110) '(:speech "Key help, press a key")
           '(:key ?x) (concat "\e[?25l\e[6;1H" (format "%-41s" "C-b x    Kill the active pane") "\e[1;7H")
           '(:wait 110) '(:speech "control b x, Kill the active pane")))))

(ert-deftest emacsvox-eat-tmux-session-rename ()
  "Name the existing session, read a burst once and confirm only a displayed new name."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[work] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?$) (emacsvox-eat-test--tmux-field "(rename-session) work")
         '(:wait 100) '(:speech "Rename session, work")
         '(:key ?4) '(:key ?2) (emacsvox-eat-test--tmux-field "(rename-session) work42")
         '(:wait 110) '(:speech "42")
         '(:key ?\r) "\e[6;1H[work42] 0:logs*\e[K\e[1;7H"
         '(:wait 110) '(:speech "Session work42, window 0")
         '(:key ?\C-b) '(:key ?$) (emacsvox-eat-test--tmux-field "(rename-session) work42")
         '(:wait 100) '(:speech "Rename session, work42")
         '(:key ?5) (emacsvox-eat-test--tmux-field "(rename-session) work425")
         '(:wait 100) '(:speech ?5)
         '(:key ?\r) "\e[6;1H[work42] 0:logs*\e[K\e[1;7H"
         '(:wait 100) '(:speech "Rename session requested"))))

(ert-deftest emacsvox-eat-tmux-field-with-output-off ()
  "Turning off alternate output still allows verified field editing."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
         (lambda () (setq emacsvox-eat--alternate-screen-output nil))
         '(:key ?\C-b) '(:key ?$) (emacsvox-eat-test--tmux-field "(rename-session) 0")
         '(:wait 100) '(:speech) '(:icons)
         '(:key ?x) (emacsvox-eat-test--tmux-field "(rename-session) 0x")
         '(:wait 100) '(:speech ?x))))

(ert-deftest emacsvox-eat-tmux-command-errors-and-echo-off ()
  "With editing off keep the prompt and visible errors, without speaking typed text."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
         (lambda () (setq emacsvox-eat--alternate-screen-editing nil))
         '(:key ?\C-b) '(:key ?:) (emacsvox-eat-test--tmux-field ":")
         '(:wait 100) '(:speech "tmux command")
         '(:key ?z) (emacsvox-eat-test--tmux-field ":z") '(:wait 100) '(:speech)
         '(:key ?\r) (concat "\e[?25l\e[6;1H" (format "%-41s" "Unknown command: z") "\e[1;7H")
         '(:wait 110) '(:speech "Unknown command: z") '(:icons ask-question warn-user))))

(defun emacsvox-eat-test--tmux-heading (text marker &optional row)
  "Render TEXT and the right-aligned tmux scroll MARKER at ROW of a 41-column pane."
  (format "\e[%d;1H%s\e[30;43m%s\e[m" (or row 1)
          (format (format "%%-%ds" (- 41 (length marker))) text) marker))

(ert-deftest emacsvox-eat-tmux-help-lines ()
  "Introduce help once.  Read the binding without a row label, clock or position."
  (dolist (split '(nil t))
    (let ((row (if split 7 1))
          (bar (if split (emacsvox-eat-test--pane 'tmux-h '("work$ ") "PRIVATE" t)
                 "\e[12;1H[0] 0:bash*\e[Hwork$ ")))
      (emacsvox-eat-test--replay
       41 12
       (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
             '(:key ?\C-b) '(:key ??)
             (concat (emacsvox-eat-test--tmux-heading "C-b Space  Next layout" "15:01 [6/0]" row)
                     (format "\e[%d;1HC-b !    Break pane\e[K\e[%d;1H" (1+ row) row))
             '(:wait 110) '(:speech "Key bindings. control b Space, Next layout") '(:icons help)
             '(:key down) (format "\e[%d;1H" (1+ row)) '(:wait 110)
             (list :speech (format "control b %s, Break pane" (string-trim (tts-char-to-speech ?!))))
             '(:key up) (format "\e[%d;1H" row) '(:wait 100) '(:speech "control b Space, Next layout")
             '(:key next)
             (concat (emacsvox-eat-test--tmux-heading "C-b r    Refresh" "15:01 [1/0]" row)
                     (format "\e[%d;1H" row))
             '(:wait 110) '(:speech "control b r, Refresh")
             '(:key ?q) (concat "\e[2J" bar) '(:wait 120) '(:speech "Key bindings closed"))))))

(ert-deftest emacsvox-eat-tmux-copy-hidden-position ()
  "Keep reading in the same pane after P, including a jump.  Release on exit."
  (let ((bar "\e[6;1H[0] 0:logs*")
        (heading (emacsvox-eat-test--tmux-heading "first" "[0/10]")))
    (emacsvox-eat-test--replay
     41 6
     (list (concat "\e[?1049h" bar "\e[Hfirst\r\nsecond row\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?\[) (concat heading "\e[3;7H") '(:wait 110) '(:speech "Copy mode. work$")
           '(:key ?P) "\e[Hfirst\e[K\e[3;7H" '(:wait 110) '(:speech "Position hidden")
           '(:key up) "\e[2;7H" '(:wait 100) '(:speech "second row")
           '(:key ?f) (emacsvox-eat-test--tmux-field "(jump forward) ") '(:wait 110)
           '(:speech "Jump forward, press a character")
           '(:key ?r) (concat bar "\e[K\e[2;8H") '(:wait 100) '(:speech ?r)
           '(:key ?P) (concat heading "\e[2;8H") '(:wait 110) '(:speech "Position shown")
           '(:key ?P) "\e[Hfirst\e[K\e[2;8H" '(:wait 110) '(:speech "Position hidden")
           '(:key ?q) "\e[3;7H" '(:wait 110) '(:speech "Copy mode closed")
           '(:key ?P) "\e[3;8H" '(:wait 110) '(:speech)))))

(ert-deftest emacsvox-eat-tmux-copy-words-and-marks ()
  "Speak the destination and cue visible changes.  Ignore unrelated colour."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hfirst\r\nnext word\r\nwork$ " '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?\[)
         (concat (emacsvox-eat-test--tmux-heading "first" "[0/10]") "\e[3;7H")
         '(:wait 110) '(:speech "Copy mode. work$") '(:icons open-object)
         '(:key up) "\e[2;1H" '(:wait 110) '(:speech "next word")
         '(:key ?\M-f) "\e[2;5H" '(:wait 110) '(:speech "next")
         '(:key ?\M-b) "\e[2;1H" '(:wait 110) '(:speech "next") '(:icons)
         '(:key 0) "\e[30;43mn\e[m\b" '(:wait 110) '(:speech "Selection started") '(:icons mark-object)
         '(:key right) "\e[2;2H" '(:wait 110) '(:speech ?e) '(:icons)
         '(:key right) "\e[30;43me\e[m" '(:wait 110) '(:speech ?x) '(:icons mark-object)
         '(:key ?\M-f) "\e[30;43mxt\e[m" '(:wait 110) '(:speech "next") '(:icons mark-object)
         '(:key ?\C-g) "\rnext" '(:wait 110) '(:speech "Selection cleared") '(:icons deselect-object)
         '(:key right) "\e[2;6H\e[30;43mword\e[m\e[2;6H" '(:wait 110) '(:speech ?w) '(:icons)
         '(:key ?q) "\e[Hfirst\e[K\e[3;7H" '(:wait 110) '(:speech "Copy mode closed"))))

(ert-deftest emacsvox-eat-tmux-copy-vi-repeat ()
  "Retain the document across the repeat count field and vi word movement."
  (let ((bar "\e[6;1H[0] 0:logs*\e[K"))
    (emacsvox-eat-test--replay
     41 6
     (list (concat "\e[?1049h" bar "\e[Hfirst\r\nnext word\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?\[)
           (concat (emacsvox-eat-test--tmux-heading "first" "[0/10]") "\e[3;7H")
           '(:wait 110) '(:speech "Copy mode. work$")
           '(:key ?2) (emacsvox-eat-test--tmux-field "(repeat) 2") '(:wait 110) '(:speech "Repeat, 2")
           '(:key ?k) (concat bar "\e[1;1H") '(:wait 110) '(:speech "first")
           '(:key ?j) "\e[2;1H" '(:wait 110) '(:speech "next word")
           '(:key ?w) "\e[2;6H" '(:wait 110) '(:speech "word")
           '(:key ?e) "\e[2;9H" '(:wait 110) '(:speech "word")
           '(:key ?V) "\r\e[30;43mnext word\e[m\e[2;9H" '(:wait 110) '(:speech "Line selected")
           '(:key ?\r) "\e[Hfirst\e[K\e[2;1Hnext word\e[3;7H" '(:wait 110) '(:speech "Copy requested")))))

(ert-deftest emacsvox-eat-tmux-copy-incremental-search ()
  "Read the distinguished match inside the copy pane, even with a field cursor.
Keep the neighbouring pane and ambiguous highlights out of speech."
  (let* ((pane (emacsvox-eat-test--pane 'tmux-v '("a" "go one" "go two" "go three" "work$ ") "PRIVATE" t))
         (field (emacsvox-eat-test--tmux-field "(search up) go"))
         (results "\e[1;22H  \e[30;43m[0/12] (3 results)\e[m")
         (first "\e[2;22H\e[30;46mgo\e[m")
         (second "\e[3;22H\e[30;46mgo\e[m")
         (third "\e[4;22H\e[30;46mgo\e[m"))
    (emacsvox-eat-test--replay
     41 6
     (list (concat "\e[?1049h" pane) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?\[) "\e[1;36H\e[30;43m[0/12]\e[m\e[5;28H"
           '(:wait 110) '(:speech "Copy mode. work$")
           '(:key ?\C-r) (concat results first second "\e[4;22H\e[30;41mgo\e[m" field)
           '(:wait 110) '(:speech "Search up, go")
           '(:key ?\C-r) (concat third "\e[3;22H\e[30;41mg\e[m\e[30;41mo\e[m" field)
           '(:wait 110) '(:speech "go two")
           '(:key ?\C-s) (concat second "\e[4;22H\e[30;41mgo\e[m" field)
           '(:wait 110) '(:speech "go three")
           ;; A scroll leaves just two matches. The earlier display
           ;; distinguished the current highlight from ordinary hits.
           '(:key ?\C-r) (concat "\e[1;24H\e[30;43m[1/12] (3 results)\e[m"
                                 "\e[2;22Hno match\e[3;22H\e[30;41mgo\e[m" third field)
           '(:wait 110) '(:speech "go two")
           '(:key ?\C-r) (concat results first second "\e[4;22H\e[30;41mgo\e[m" field)
           '(:wait 110) '(:speech "go three")
           '(:key ?\C-r) (concat third field) '(:wait 110) '(:speech "Search up requested")
           '(:key ?\C-r) '(:wait 110) '(:speech "Search up requested")
           '(:key ?\C-r) (concat "\e[2;22Hno match\e[3;22H\e[30;41mgo\e[m" field)
           '(:wait 110) '(:speech "Search up requested")
           '(:key ?\C-r) (concat "\e[2;1H\e[30;46mgo\e[m PRIVATE" field)
           '(:wait 110) '(:speech "Search up requested")
           '(:key ?\C-r) (concat "\e[1;24H\e[30;43m[0/12] (0 results)\e[m" field)
           '(:wait 110) '(:speech "No matches")
           '(:key ?\C-g) (concat pane "\e[1;36H\e[30;43m[0/12]\e[m\e[5;28H")
           '(:wait 110) '(:speech "Cancelled")))))

(ert-deftest emacsvox-eat-tmux-copy-identical-search-lines ()
  "Position distinguishes repeated lines. A changed query needs fresh evidence."
  (let ((field (emacsvox-eat-test--tmux-field "(search up) go")))
    (emacsvox-eat-test--replay
     41 6
     (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hfirst\r\ngood here\r\ngood here\r\ngo home\r\nwork$ "
           '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?\[)
           (concat (emacsvox-eat-test--tmux-heading "first" "[0/10]") "\e[5;7H")
           '(:wait 110) '(:speech "Copy mode. work$")
           '(:key ?\C-r)
           (concat (emacsvox-eat-test--tmux-heading "first" "[0/10] (3 results)")
                   "\e[2;1H\e[44mgo\e[3;1Hgo\e[4;1H\e[42mgo\e[m" field)
           '(:wait 110) '(:speech "Search up, go")
           '(:key ?\C-r) (concat "\e[4;1H\e[44mgo\e[3;1H\e[42mgo\e[m" field)
           '(:wait 110) '(:speech "good here")
           '(:key ?\C-r) (concat "\e[3;1H\e[44mgo\e[2;1H\e[42mgo\e[m" field)
           '(:wait 110) '(:speech "good here")
           '(:key ?o) (concat (emacsvox-eat-test--tmux-heading "first" "[0/10] (2 results)")
                              "\e[4;1Hgo\e[3;1H\e[44mgoo\e[2;1H\e[42mgoo\e[m"
                              (emacsvox-eat-test--tmux-field "(search up) goo"))
           '(:wait 110) '(:speech ?o)
           '(:key ?\C-r) (concat "\e[3;1H\e[42mgoo\e[2;1H\e[44mgoo\e[m"
                                 (emacsvox-eat-test--tmux-field "(search up) goo"))
           '(:wait 110) '(:speech "Search up requested")))))

(ert-deftest emacsvox-eat-tmux-copy-search-return ()
  "Announce the observed match count, never an unverified search result."
  (let ((bar "\e[6;1H[0] 0:logs*\e[K"))
    (emacsvox-eat-test--replay
     41 6
     (list (concat "\e[?1049h" bar "\e[Hfirst\r\nnext word\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?\[)
           (concat (emacsvox-eat-test--tmux-heading "first" "[0/10]") "\e[3;7H")
           '(:wait 110) '(:speech "Copy mode. work$")
           '(:key ?\C-r) (emacsvox-eat-test--tmux-field "(search up) zz") '(:wait 110)
           '(:speech "Search up, zz")
           '(:key ?\r) (concat bar "\e[3;7H") '(:wait 110) '(:speech "Search requested")
           '(:key ?\C-r) (emacsvox-eat-test--tmux-field "(search up) word") '(:wait 110)
           '(:speech "Search up, word")
           '(:key ?\r) (concat (emacsvox-eat-test--tmux-heading "first" "[0/10] (1 results)") bar "\e[2;6H")
           '(:wait 110) '(:speech "1 match. next word")
           '(:key ?n) '(:wait 110) '(:speech "Repeat search requested")
           '(:key ?r) '(:wait 110) '(:speech "Refresh requested")
           '(:key ?R) '(:wait 110) '(:speech "Rectangle toggle requested")
           '(:key ?X) '(:wait 110) '(:speech "Set mark requested")))))

(ert-deftest emacsvox-eat-tmux-copy-lines ()
  "Follow copy mode through a scroll and ordinary cursor motion.  Ignore passive redraws."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hfirst\r\nsecond\r\nwork$ " '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?\[)
         (concat (emacsvox-eat-test--tmux-heading "first" "[0/10]") "\e[3;7H")
         '(:wait 110) '(:speech "Copy mode. work$")
         '(:key up) "\e[2;7H" '(:wait 110) '(:speech "second")
         '(:key up) "\e[1;6H" '(:wait 110) '(:speech "first")
         '(:key left) "\e[1;5H" '(:wait 110) '(:speech ?t)
         '(:key prior) (concat (emacsvox-eat-test--tmux-heading "older" "[3/10]") "\e[1;5H")
         '(:wait 110) '(:speech "older")
         (concat (emacsvox-eat-test--tmux-heading "older" "[3/11]") "\e[1;5H")
         '(:wait 110) '(:speech)
         '(:key ?q) "\e[Hfirst\e[K\e[3;7H" '(:wait 110) '(:speech "Copy mode closed"))))

(ert-deftest emacsvox-eat-tmux-copy-selection ()
  "Acknowledge copy requests without reading selected or pasted text."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hfirst\r\nPRIVATE\r\nwork$ " '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?\[)
         (concat (emacsvox-eat-test--tmux-heading "first" "[0/10]") "\e[3;7H")
         '(:wait 110) '(:speech "Copy mode. work$")
         '(:key 0) "\e[3;7H" '(:wait 110) '(:speech "Start selection requested")
         '(:key ?\C-g) "\e[3;6H" '(:wait 110) '(:speech "Clear selection requested")
         '(:key 0) '(:wait 110) '(:speech "Start selection requested")
         '(:key left) "\e[3;5H" '(:wait 110) '(:speech ?$)
         '(:key ?\C-w) "\e[Hfirst\e[K\e[3;7H" '(:wait 110) '(:speech "Copy requested")
         '(:key 0) '(:wait 110) '(:speech))))

(defun emacsvox-eat-test--tmux-list (items selected &optional preview)
  "Draw a tmux chooser with ITEMS, SELECTED row and optional PREVIEW."
  (concat "\e[2J\e[?25l\e[12;1H[0] 0:bash*Z"
          (cl-loop for item in items for row from 0
                   concat (format "\e[%d;1H%s%-41s\e[m" (1+ row)
                                  (if (= selected row) "\e[30;43m" "") item))
          (when preview
            (concat "\e[6;1H┌ " (car preview) " (sort: time) ──┐"
                    (format "\e[7;1H│ %-37s │" (cadr preview))
                    "\e[8;1H│ PRIVATE SECOND LINE                  │"))
          (format "\e[%d;1H" (1+ selected))))

(ert-deftest emacsvox-eat-tmux-chooser-without-hidden-cursor ()
  "Leave the chooser for review until the hidden cursor confirms a selection."
  (let* ((split (emacsvox-eat-test--pane 'tmux-h '("work$ ") "PRIVATE" t))
         (tree '("(0) - main: 2 windows (attached)" "(1) └─> + 0: bash*Z"))
         (open (emacsvox-eat-test--tmux-list tree 1)))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?w) (concat open "\e[?25h") '(:wait 110)
           '(:speech "Windows requested") '(:icons)
           '(:key up) (concat (emacsvox-eat-test--tmux-list tree 0) "\e[?25h")
           '(:wait 110) '(:speech)
           '(:key ?q) split '(:wait 110) '(:speech) '(:icons)
           '(:key ?\C-b) '(:key ?w) (concat open "\e[?25h") '(:wait 110)
           '(:speech "Windows requested")
           "\e[?25l" '(:wait 110) '(:speech "Windows. Window 0, bash, collapsed")
           '(:key ?q) (concat "\e[?25h" split) '(:wait 110) '(:speech "Windows closed")
           '(:sent "\C-bw\e[Aq\C-bwq")))))

(ert-deftest emacsvox-eat-tmux-window-chooser ()
  "Speak the chosen window or pane, suppress the temporary zoom and restore the split."
  (let* ((split (emacsvox-eat-test--pane 'tmux-h '("work$ ") "PRIVATE" t))
         (tree '("(0) - main: 2 windows (attached)" "(1) ├─> + 0: bash*Z" "(2) └─> + 1: logs"))
         (open '("(0) - main: 2 windows (attached)" "(1) ├─> - 0: bash*Z" "(2) │ └─> 1: bash*")))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?w) (emacsvox-eat-test--tmux-list tree 1)
           '(:wait 110) '(:speech "Windows. Window 0, bash, collapsed") '(:icons open-object)
           '(:key down) (emacsvox-eat-test--tmux-list tree 2)
           '(:wait 110) '(:speech "Window 1, logs, collapsed")
           '(:key up) (emacsvox-eat-test--tmux-list tree 1)
           '(:wait 110) '(:speech "Window 0, bash, collapsed")
           '(:key right) (emacsvox-eat-test--tmux-list open 1)
           '(:wait 110) '(:speech "Window 0, bash, expanded")
           '(:key down) (emacsvox-eat-test--tmux-list open 2)
           '(:wait 110) '(:speech "Pane 1, bash, active")
           '(:key ?x) "\e[?25h\e[12;1H\e[30;43mKill pane 1?                             \e[m\e[12;14H"
           '(:wait 110) '(:speech "Kill pane 1? Lowercase y for yes, n for no.")
           '(:key ?n) (emacsvox-eat-test--tmux-list open 2)
           '(:wait 110) '(:speech "Cancelled")
           '(:key ?q) (concat "\e[?25h" split) '(:wait 110) '(:speech "Windows closed")
           '(:key ?\C-b) '(:key ?w) (emacsvox-eat-test--tmux-list tree 1)
           '(:wait 110) '(:speech "Windows. Window 0, bash, collapsed")
           '(:key ?\r) "\e[?25h\e[2J\e[12;1H[0] 1:logs*\e[Hwork$ "
           '(:wait 110) '(:speech "Window 1, logs")))))

(ert-deftest emacsvox-eat-tmux-chooser-destination ()
  "Name the actual destination even if both sessions show window zero."
  (let ((sessions '("(0) + 0: 1 windows (attached)" "(1) + work: 2 windows"))
        (window '("(0) - 0: 1 windows (attached)" "(1) └─> + 0: bash*"))
        (bar "\e[?25h\e[2J\e[12;1H[0] 0:bash*\e[Hwork$ "))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?w) (emacsvox-eat-test--tmux-list window 1)
           '(:wait 110) '(:speech "Windows. Window 0, bash, collapsed")
           '(:key ?\r) bar '(:wait 110) '(:speech "Window 0, bash") '(:icons open-object select-object)
           '(:key ?\C-b) '(:key ?s) (emacsvox-eat-test--tmux-list sessions 0)
           '(:wait 110) '(:speech "Sessions. Session 0, 1 window, attached, collapsed")
           '(:key down) (emacsvox-eat-test--tmux-list sessions 1)
           '(:wait 110) '(:speech "Session work, 2 windows, collapsed")
           '(:key ?\r) "\e[?25h\e[2J\e[12;1H[work] 0:report*\e[Hwork$ "
           '(:wait 110) '(:speech "Session work, window 0, report")
           '(:icons open-object item select-object)))))

(ert-deftest emacsvox-eat-tmux-chooser-tags-preview-sort ()
  "Follow the previous tag when the chooser advances and do not read any paste preview."
  (let* ((items '("(0) a: 09:00: PRIVATE" "(1) b: 09:00: SECRET"))
         (tagged (cons "(0) a*: 09:00: PRIVATE" (cdr items)))
         (both (list (car tagged) "(1) b*: 09:00: SECRET"))
         (preview '("b" "PRIVATE PREVIEW"))
         (sorted (string-replace "(sort: time)" "(sort: name)"
                                 (emacsvox-eat-test--tmux-list items 1 preview))))
    (emacsvox-eat-test--replay
     41 12
     (list "\e[?1049h\e[12;1H[0] 0:bash*\e[Hwork$ " '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?=) (emacsvox-eat-test--tmux-list items 0 '("a" "NEVER AUTOMATIC"))
           '(:wait 110) '(:speech "Paste buffers. Buffer a") '(:icons open-object)
           '(:key ?t) (emacsvox-eat-test--tmux-list tagged 1 preview)
           '(:wait 110) '(:speech "Tagged. Buffer b") '(:icons mark-object)
           '(:key ?\C-t) (emacsvox-eat-test--tmux-list both 1 preview)
           '(:wait 110) '(:speech "2 visible tags") '(:icons mark-object)
           '(:key ?T) (emacsvox-eat-test--tmux-list items 1 preview)
           '(:wait 110) '(:speech "Visible tags cleared") '(:icons deselect-object)
           '(:key ?v) (emacsvox-eat-test--tmux-list items 1) '(:wait 110) '(:speech "Preview hidden")
           '(:key ?v) (emacsvox-eat-test--tmux-list items 1 preview)
           '(:wait 110) '(:speech "Preview shown")
           '(:key ?O) sorted '(:wait 110) '(:speech "Sorted by name")
           '(:key ?r) (string-replace "(sort: name) ──┐" "(sort: name, reversed) ──┐" sorted)
           '(:wait 110) '(:speech "Sorted by name, reversed")
           '(:key ?T) '(:wait 110) '(:speech "Clear tags requested")
           '(:key ?n) '(:wait 110) '(:speech "Repeat search requested")
           '(:key ?q) "\e[?25h\e[2J\e[12;1H[0] 0:bash*\e[Hwork$ "
           '(:wait 110) '(:speech "Paste buffers closed")))))

(ert-deftest emacsvox-eat-tmux-tagged-items ()
  "Keep the chooser through a tagged confirmation and its redraw."
  (let* ((tree '("(0) - main: 2 windows (attached)" "(1) ├─> + 0*: bash*Z" "(2) └─> + 1: logs"))
         (prompt "\e[?25h\e[12;1H\e[30;43mKill 1 tagged?                           \e[m\e[12;16H"))
    (emacsvox-eat-test--replay
     41 12
     (list "\e[?1049h\e[12;1H[0] 0:bash*\e[Hwork$ " '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?w) (emacsvox-eat-test--tmux-list tree 2)
           '(:wait 110) '(:speech "Windows. Window 1, logs, collapsed")
           '(:key up) (emacsvox-eat-test--tmux-list tree 1)
           '(:wait 110) '(:speech "Window 0, bash, collapsed, tagged")
           '(:key ?X) prompt '(:wait 110) '(:speech "Kill 1 tagged? Lowercase y for yes, n for no.")
           '(:icons open-object item ask-short-question) prompt '(:wait 110) '(:speech)
           '(:key ?n) (emacsvox-eat-test--tmux-list tree 1)
           '(:wait 110) '(:speech "Cancelled") '(:icons n-answer)
           '(:key down) (emacsvox-eat-test--tmux-list tree 2)
           '(:wait 110) '(:speech "Window 1, logs, collapsed")
           '(:key ?:) "\e[?25h\e[12;1H\e[30;43m(1 tagged)                               \e[m\e[12;12H"
           '(:wait 110) '(:speech "Command for 1 tagged item")
           '(:key ?\C-g) (emacsvox-eat-test--tmux-list tree 2)
           '(:wait 110) '(:speech "Cancelled")))))

(ert-deftest emacsvox-eat-tmux-option-prompts ()
  "Read an option edit and a reset question in the options chooser."
  (let* ((items '("(0) - Server Options" "(1) ├─>   buffer-limit: 50"))
         (options (emacsvox-eat-test--tmux-list items 1)))
    (emacsvox-eat-test--replay
     41 12
     (list "\e[?1049h\e[12;1H[0] 0:bash*\e[Hwork$ " '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?C) options '(:wait 110) '(:speech "Options. buffer-limit: 50")
           '(:key ?d) "\e[?25h\e[12;1H\e[30;43mReset buffer-limit to default?           \e[m\e[12;32H"
           '(:wait 110) '(:speech "Reset buffer-limit to default? Lowercase y for yes, n for no.")
           '(:key ?n) options '(:wait 110) '(:speech "Cancelled")
           '(:key ?\r) "\e[?25h\e[12;1H\e[30;43m(buffer-limit) 50                        \e[m\e[12;18H"
           '(:wait 110) '(:speech "Edit buffer-limit, 50")
           '(:key ?\C-g) options '(:wait 110) '(:speech "Cancelled")))))

(ert-deftest emacsvox-eat-tmux-buffer-preview ()
  "Only a deliberate move reads one line from the matching preview."
  (let* ((items '("(0) notes: 18:10: PRIVATE\\nSECOND" "(1) work: 18:10: PRIVATE\\nSECOND"))
         (opening (emacsvox-eat-test--tmux-list items 0 '("notes" "PRIVATE ON OPEN")))
         (selected (emacsvox-eat-test--tmux-list items 1 '("work" "First line")))
         (stale (emacsvox-eat-test--tmux-list items 0 '("work" "WRONG BUFFER"))))
    (emacsvox-eat-test--replay
     41 12
     (list "\e[?1049h\e[12;1H[0] 0:bash*\e[Hwork$ " '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?=) opening '(:wait 110) '(:speech "Paste buffers. Buffer notes")
           opening '(:wait 110) '(:speech)
           '(:key down) selected '(:wait 110) '(:speech "Buffer work. First line")
           selected '(:wait 110) '(:speech)
           '(:key up) stale '(:wait 110) '(:speech "Buffer notes")
           opening '(:wait 110) '(:speech)
           '(:key ?q) "\e[?25h\e[2J\e[12;1H[0] 0:bash*\e[Hwork$ " '(:wait 110)
           '(:speech "Paste buffers closed")))))

(ert-deftest emacsvox-eat-tmux-menu-actions ()
  "Use the confirmed pane mark after a menu and distinguish an unverified respawn."
  (let* ((bar "\e[?25h\e[2J\e[12;1H[0] 0:bash*\e[Hwork$ ")
         (marked (string-replace "bash*" "bash*M" bar))
         (menu (lambda (text)
                 (concat "\e[?25l\e[3;1H┌──────0:bash──────┐\e[4;1H│\e[30;43m"
                         (format " %-17s " text) "\e[m│PRIVATE\e[5;1H└───────────────────┘\e[4;3H"))))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?>) (funcall menu "Mark        (m)")
           '(:wait 110) '(:speech "Pane menu. Mark, m") '(:icons open-object)
           '(:key ?\r) marked '(:wait 110) '(:speech "Pane marked") '(:icons mark-object)
           '(:key ?\C-b) '(:key ?>) (funcall menu "Unmark      (m)")
           '(:wait 110) '(:speech "Pane menu. Unmark, m")
           '(:key ?m) bar '(:wait 110) '(:speech "Pane mark cleared")
           '(:key ?\C-b) '(:key ?>) (funcall menu "Mark        (m)")
           '(:wait 110) '(:speech "Pane menu. Mark, m")
           '(:key ?R) bar '(:wait 110) '(:speech "Respawn pane requested")))))

(ert-deftest emacsvox-eat-tmux-menu-clip ()
  "Limit the item to the popup and warn about immediate destructive commands."
  (let* ((bar "\e[?25h\e[2J\e[12;1H[0] 0:bash*\e[Hwork$ ")
         (menu (lambda (text)
                 (concat "\e[?25l\e[3;1HPRIVATE┌──────0:bash──────┐\e[4;1HPRIVATE│\e[30;43m"
                         (format " %-17s " text) "\e[m│PRIVATE\e[5;8H└───────────────────┘\e[4;10H"))))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?<) (funcall menu "Kill        (X)")
           '(:wait 110) (list :speech (format "Window menu. Kill window, %s. No confirmation"
                                              (string-trim (tts-char-to-speech ?X))))
           '(:icons warn-user)
           '(:key down) (funcall menu "Mark        (m)") '(:wait 110)
           '(:speech "Mark, m") '(:icons item)
           '(:key ?q) bar '(:wait 110) '(:speech "Window menu closed") '(:icons close-object)))))

(defun emacsvox-eat-test--tmux-blocks (y x rows)
  "Draw the coloured spaces in a tmux digit, with ROWS starting at Y, X."
  (cl-loop for row in rows for top from (1+ y)
           concat (format "\e[%d;%dH%s" top (1+ x)
                          (replace-regexp-in-string "#" "\e[41m \e[m" row t t))))

(ert-deftest emacsvox-eat-tmux-pane-numbers ()
  "Report the actual numbers and keep the active pane until the selection settles."
  (let* ((split (emacsvox-eat-test--pane 'tmux-h '("work$ ") "PRIVATE" t))
         (numbers (concat "\e[?25l"
                          (emacsvox-eat-test--tmux-blocks 0 17 '("#####" "    #" "    #" "    #" "    #"))
                          (emacsvox-eat-test--tmux-blocks 6 17 '("#####" "#   #" "#####" "#   #" "#####"))
                          "\e[H")))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?q) numbers '(:wait 120)
           '(:speech "Pane numbers. 7, top pane. 8, bottom pane, active")
           '(:key ?8) (concat "\e[?25h" split) '(:wait 110) '(:speech "Pane 8, bottom pane, bash")
           '(:key ?\C-b) '(:key ?q) numbers '(:wait 120)
           '(:speech "Pane numbers. 7, top pane. 8, bottom pane, active")
           '(:key ?9) (concat "\e[?25h" split) '(:wait 110)
           '(:speech "Pane 9 not displayed, bottom pane, bash")
           '(:key ?\C-b) '(:key ?q) numbers '(:wait 120)
           '(:speech "Pane numbers. 7, top pane. 8, bottom pane, active")
           '(:key ?7) (concat "\e[?25h" split "\e[1;7H") '(:wait 120) '(:speech "Top pane, bash")
           '(:key ?\C-b) '(:key ?q) numbers '(:wait 120)
           '(:speech "Pane numbers. 7, top pane, active. 8, bottom pane")
           (concat "\e[?25h" split "\e[1;7H") '(:wait 120) '(:speech)))))

(ert-deftest emacsvox-eat-tmux-unreadable-numbers ()
  "A hidden cursor on the first pane alone does not mean the active pane moved."
  (let ((split (emacsvox-eat-test--pane 'tmux-h '("work$ ") "PRIVATE" t)))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?q) "\e[?25l\e[H" '(:wait 120)
           '(:speech "Pane numbers requested")
           (concat "\e[?25h" split) '(:wait 120) '(:speech)))))

(ert-deftest emacsvox-eat-tmux-clock ()
  "Use the terminal clock, including trailing unpainted cells, then resume silently on repaint."
  (let ((bar "\e[12;1H[0] 0:logs*\e[Hwork$ "))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?t)
           (concat "\e[?25l\e[2J" bar "\e[H\e[K"
                   (emacsvox-eat-test--tmux-blocks 2 5 '("    #" "    #" "    #" "    #" "    #"))
                   (emacsvox-eat-test--tmux-blocks 2 11 '("#####" "    #" "#####" "#" "#####"))
                   (emacsvox-eat-test--tmux-blocks 2 23 '("#####" "#" "#####" "    #" "#####"))
                   (emacsvox-eat-test--tmux-blocks 2 29 '("#####" "    #" "#####" "#" "#####")))
           '(:wait 110) '(:speech "Clock, 12:52") '(:icons time)
           '(:key ?q) (concat "\e[?25h\e[2J" bar) '(:wait 110) '(:speech "Clock closed")))))

(ert-deftest emacsvox-eat-tmux-return-to-shell ()
  "Use a fresh, visible result after a tmux exit without reading the command."
  (dolist (entry '((?d "[detached (from session main)]" "tmux detached")
                   (?\C-z "[1]+  Stopped   tmux -S PRIVATE" "tmux suspended")
                   (?d "[exited]" "tmux exited")
                   (?d "unverified" "Detach requested")
                   (?\C-z "unverified" "Suspend requested")))
    (emacsvox-eat-test--replay
     41 6
     (list "\e[?1049h\e[6;1H[main] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
           '(:key ?\C-b) (list :key (car entry))
           (concat "\e[?1049l" (cadr entry) "\r\nhost$ ")
           '(:wait 120) (list :speech (nth 2 entry))))))

(ert-deftest emacsvox-eat-tmux-last-pane ()
  "Leaving the alternate screen after a confirmation needs evidence of what ended."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)")
         '(:wait 100) '(:speech "Kill pane 0? Lowercase y for yes, n for no.")
         '(:key ?y) "\e[?1049l[exited]\r\nhost$ "
         '(:wait 110) '(:speech "tmux exited") '(:icons ask-short-question y-answer))))

(ert-deftest emacsvox-eat-tmux-paste-without-reading ()
  "Do not read a paste or a private summary even when the shell echoes it."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?\]) "PRIVATE" '(:wait 110) '(:speech "Paste requested")
         '(:key ?\C-b) '(:key ?=) '(:wait 110) '(:speech "Paste buffers requested")
         '(:key ?\C-b) '(:key ?#) '(:wait 110) '(:speech "Buffer list requested")
         '(:key ?\C-b) '(:key ?-) '(:wait 110) '(:speech "Delete buffer requested")
         '(:key ?\C-b) '(:key ?\C-b) '(:wait 110) '(:speech "Send prefix requested")
         '(:icons))))

(ert-deftest emacsvox-eat-tmux-command-without-result ()
  "A delivered default binding can be acknowledged without claiming success."
  (dolist (profile '(terminal vim))
    (emacsvox-eat-test--replay
     41 6
     (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
           (lambda () (setq emacsvox-eat-application-profile profile))
           '(:key ?\C-b) '(:wait 1200) '(:key ?r) '(:wait 120) '(:speech "Refresh requested")
           '(:key ?\C-b) '(:key ?r) "\e[1;7H" '(:wait 120) '(:speech "Refresh requested")
           '(:key ?\C-b) '(:key ?r) '(:key ?\C-b) '(:key ?E)
           '(:wait 120) '(:speech "Even spacing requested") '(:icons)
           '(:key ?\C-b) '(:key ?r) #'emacsvox-eat--interrupt-interaction '(:wait 120) '(:speech)
           '(:key ?\C-b) '(:key ?\C-b) '(:key ?r) '(:wait 120) '(:speech)
           '(:sent "\C-br\C-br\C-br\C-bE\C-br\C-b\C-br")))))

(ert-deftest emacsvox-eat-new-attachment-cannot-inherit-a-prefix ()
  "A pending tmux prefix belongs to the frame attachment that sent it."
  (require 'emacsvox-frame-speech)
  (let* ((frame (selected-frame))
         (main (make-pipe-process :name "EAT first destination" :noquery t))
         (next (make-pipe-process :name "EAT second destination" :noquery t)))
    (unwind-protect
        (progn
          (emacsvox-frame-speech-attach frame main)
          (emacsvox-eat-test--replay
           41 6
           (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
                 '(:key ?\C-b)
                 (lambda () (emacsvox-frame-speech-attach frame next))
                 '(:key ?r) '(:wait 120) '(:speech)
                 '(:key ?\C-b) '(:key ?r) '(:wait 120) '(:speech "Refresh requested")
                 '(:sent "\C-br\C-br"))))
      (emacsvox-frame-speech-detach frame)
      (delete-process main)
      (delete-process next))))

(ert-deftest emacsvox-eat-tmux-delayed-control ()
  "An acknowledgement allows a late result in the same window until the deadline."
  (let ((field (emacsvox-eat-test--tmux-field "(rename-session) build")))
    (dolist (case '(slow expired stopped superseded))
      (ert-info ((format "%s" case))
        (emacsvox-eat-test--replay
         41 6
         (list "\e[?1049h\e[6;1H[build] 0:logs*\e[Hwork$ " '(:wait 110) '(:speech)
               '(:key ?\C-b) '(:key ?$) '(:wait 330) '(:speech "Rename session requested")
               (pcase case ('stopped #'emacsvox-eat--interrupt-interaction)
                      ('superseded '(:key ?a)) ('expired '(:wait 1000)) (_ '(:wait 100)))
               field '(:wait 110)
               (if (eq case 'slow) '(:speech "Rename session, build") '(:speech))))))))

(ert-deftest emacsvox-eat-tmux-notice-does-not-answer-a-different-key ()
  "A previous warning still on screen cannot answer refresh."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 110) '(:speech)
         '(:key ?\C-b) '(:key ?n) (concat "\e[?25l\e[6;1H" (format "%-41s" "No next window") "\e[H")
         '(:wait 100) '(:speech "No next window")
         '(:key ?\C-b) '(:key ?r) '(:wait 110) '(:speech "Refresh requested"))))

(ert-deftest emacsvox-eat-tmux-command-focus-and-privacy ()
  "Ignore ordinary typing, changed context, protected input and hidden command results."
  (dolist (case '(other gnu unknown protected pause off focus stop input))
    (ert-info ((format "%s" case))
      (emacsvox-eat-test--replay
       41 6
       (list (concat "\e[?1049h\e[6;1H"
                     (pcase case ('other "text") ('gnu (concat "\e[7m" (format "%-41s" "0 bash") "\e[m"))
                            ('unknown "[0]") (_ "[0] 0:bash*")) "\e[Hwork$ ")
             '(:wait 100) '(:speech) '(:key ?\C-b)
             (lambda ()
               (pcase case
                 ('off (setq emacsvox-eat--alternate-screen-output nil))
                 ('protected (setq emacsvox-eat--secure-input-active-p t))
                 ('pause (setq emacsvox-eat--interpretation-paused t))
                 ('stop (emacsvox-eat--interrupt-interaction))
                 ('focus (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () nil)))
                           (emacsvox-eat--check-foreground)))))
             '(:key ?r) (if (eq case 'input) '(:key ?a) '(:wait 1)) '(:wait 140) '(:speech))))))

(ert-deftest emacsvox-eat-tmux-chained-notices ()
  "Read only complete messages on the previous bar, including rapid failures."
  (let ((notice (lambda (text) (concat "\e[?25l\e[6;1H" (format "%-41s" text) "\e[1;7H"))))
    (emacsvox-eat-test--replay
     41 6
     (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?9) (funcall notice "Can't find window: 9")
           '(:wait 110) '(:speech "Can't find window: 9")
           '(:key ?\C-b) '(:key ?-) (funcall notice "No buffer")
           '(:wait 110) '(:speech "No buffer") (funcall notice "No buffer") '(:wait 110) '(:speech)
           '(:key ?\C-b) '(:key ?\;) (funcall notice "No last pane")
           '(:wait 110) '(:speech "No last pane")
           '(:key ?\C-b) '(:key ?L) (funcall notice "Can't find last session")
           '(:wait 110) '(:speech "Can't find last session")
           '(:icons warn-user warn-user warn-user warn-user)
           "\e[?25h\e[6;1H[0] 0:logs*\e[K\e[1;7H" '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?i) (funcall notice "[0] 0:logs, current pane 2 - (15:30)")
           '(:wait 110) '(:speech "Window 0, logs, pane 2")))))

(ert-deftest emacsvox-eat-tmux-mark-and-layout ()
  "Read verified mark changes and position without treating a resize as a split."
  (emacsvox-eat-test--replay
   41 12
   (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("work$ ") "PRIVATE" t))
         '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?m) "\e[12;1H[0] 0:bash*M\e[7;7H"
         '(:wait 120) '(:speech "Pane marked") '(:icons mark-object)
         '(:key ?\C-b) '(:key ?M) "\e[12;1H[0] 0:bash*\e[K\e[7;7H"
         '(:wait 120) '(:speech "Pane mark cleared") '(:icons deselect-object)
         '(:key ?\C-b) '(:key C-up) "\e[6;1H\e[K\e[5;1H"
         (concat (make-string 41 ?─) "\e[6;7H")
         '(:wait 120) '(:speech "Bottom pane, 6 rows, 41 columns") '(:icons window-resize)
         '(:key ?\C-b) '(:key ?\s) '(:wait 120) '(:speech "Next layout requested"))))

(ert-deftest emacsvox-eat-tmux-only-window ()
  "A temporary tmux notice leaves the same window and pane selected."
  (dolist (layout '(whole top tmux-h tmux-v))
    (let* ((split (memq layout '(tmux-h tmux-v)))
           (height (if (eq layout 'tmux-h) 12 6))
           (bar (format "\e[%d;1H" (if (eq layout 'top) 1 height)))
           (cursor (if (eq layout 'top) "\e[2;7H" "\e[1;7H"))
           (status (lambda (text) (concat bar (format "%-41s" text) cursor)))
           (initial (if split (emacsvox-eat-test--pane layout '("host$ ") "private")
                      (concat (funcall status "[0] 0:bash*") "\rhost$ "))))
      (ert-info ((format "%s" layout))
        (emacsvox-eat-test--replay
         41 height
         (list (concat "\e[?1049h" initial) '(:wait 100) '(:speech)
               '(:key ?\C-b) '(:key ?n)
               (concat "\e[?25l" (funcall status "No next window"))
               '(:wait 100) '(:speech "No next window")
               (lambda ()
                 (should (string-match-p "tmux window 0" (emacsvox-eat--explain-view)))
                 (when split
                   (should (equal (plist-get emacsvox-eat--screen-snapshot :size)
                                  (if (eq layout 'tmux-h) '(41 . 5) '(20 . 5))))))
               (funcall status "No next window") '(:wait 100) '(:speech)
               '(:key ?\C-b) '(:key ?n) (funcall status "No next window")
               '(:wait 100) '(:speech "No next window")
               '(:key ?\C-b) '(:key ?p) (funcall status "No previous window")
               '(:wait 100) '(:speech "No previous window")
               (concat "\e[?25h" (funcall status "[0] 0:bash*"))
               '(:wait 100) '(:speech)
               '(:key up) "echo first" '(:wait 100) '(:speech "echo first")
               '(:sent "\C-bn\C-bn\C-bp\e[A")))))))

(ert-deftest emacsvox-eat-tmux-window-notice-displaced ()
  "A later result wins even when a notice still covers the window list."
  (dolist (profile '(terminal vim))
    (emacsvox-eat-test--replay
     41 6
     (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ " '(:wait 100) '(:speech)
           (lambda () (setq emacsvox-eat-application-profile profile
                            emacsvox-eat-verbosity 'terse))
           '(:key ?\C-b) '(:key ?n) (format "\e[?25l\e[6;1H%-41s\e[1;7H" "No next window")
           '(:wait 10) '(:key ?\C-b) '(:key ?p) (format "\e[6;1H%-41s\e[1;7H" "No previous window")
           '(:wait 100) '(:speech "No previous window")
           '(:key ?\C-b) '(:key ?n) (format "\e[6;1H%-41s\e[1;7H" "No next window")
           '(:wait 10) '(:key ?\C-b) '(:key ?c) "\e[?25h\e[6;1H[0] 0:bash- 1:work*\e[K\e[1;7H"
           '(:wait 100) (list :speech (if (eq profile 'vim) "Window 1, work, Shell" "Window 1, work"))
           '(:sent "\C-bn\C-bp\C-bn\C-bc")))))

(ert-deftest emacsvox-eat-tmux-window-notice-needs-evidence ()
  "Require the right status row and respect output and interruption."
  (dolist (case '(unknown wrong-row visible-cursor arbitrary output foreground stop))
    (ert-info ((format "%s" case))
      (emacsvox-eat-test--replay
       41 6
       (list (concat "\e[?1049h" (unless (eq case 'unknown) "\e[6;1H[0] 0:shell*") "\e[Hhost$ ")
             '(:wait 100) '(:speech)
             (lambda ()
               (pcase case
                 ('output (setq emacsvox-eat--alternate-screen-output nil))
                 ('foreground (setq emacsvox-eat-autospeak nil))
                 ('unknown (setq emacsvox-eat--alternate-screen-output t))))
             '(:key ?\C-b) '(:key ?n)
             (concat (unless (eq case 'visible-cursor) "\e[?25l")
                     (if (eq case 'wrong-row) "\e[4;1H" "\e[6;1H")
                     (format "%-41s" (if (eq case 'arbitrary) "No next window PRIVATE" "No next window"))
                     "\e[1;7H")
             (lambda () (when (eq case 'stop) (emacsvox-eat--interrupt-interaction)))
             '(:wait 100) '(:speech) '(:sent "\C-bn"))))))

(ert-deftest emacsvox-eat-tmux-only-the-final-position ()
  "A transient cursor, a change of focus or new input can displace a move."
  (emacsvox-eat-test--replay
   41 12
   (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ ") "private"))
         '(:wait 100) '(:speech)
         "\e[7;7H" '(:wait 10) "\e[1;7H" '(:wait 100) '(:speech)
         "\e[7;7H" '(:wait 10)
         (lambda ()
           (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () nil)))
             (emacsvox-eat--check-foreground)))
         '(:wait 100) '(:speech)
         "\e[1;7H" '(:wait 10) '(:key ?\C-b) '(:key ?o)
         "\e[7;7H" '(:wait 100) '(:speech "Bottom pane, bash")
         "\e[1;7H" '(:wait 10) '(:key ?\C-b) '(:key ?n)
         "\e[2J\e[12;1H[0] 1:build*\e[Hhost$ " '(:wait 100) '(:speech "Window 1, build")
         '(:sent "\C-bo\C-bn"))))

(ert-deftest emacsvox-eat-tmux-quiet-or-interrupted-switch ()
  "An interrupted or ineligible switch never speaks on a later redraw."
  (dolist (case '(stop off output pause unrecognised))
    (ert-info ((format "%s" case))
      (emacsvox-eat-test--replay
       41 12
       (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ ") "private")
                     (when (eq case 'unrecognised) "\e[12;1H\e[2K\e[1;7H"))
             '(:wait 100) '(:speech)
             (lambda ()
               (pcase case
                 ('off (setq emacsvox-eat-autospeak nil))
                 ('output (setq emacsvox-eat--alternate-screen-output nil))
                 ('pause (setq emacsvox-eat--interpretation-paused t))))
             '(:key ?\C-b) '(:key ?o) "\e[7;7H" '(:wait 10)
             (lambda ()
               (when (eq case 'stop)
                 (let ((this-command 'tts-stop)) (emacsvox-eat--before-command)))
               (setq emacsvox-eat-autospeak t emacsvox-eat--interpretation-paused nil
                     emacsvox-eat--alternate-screen-output 'automatic))
             '(:wait 120) "\e[Hchanged\e[7;7H" '(:wait 100) '(:speech)
             '(:sent "\C-bo"))))))

(ert-deftest emacsvox-eat-panes-quick-next-key ()
  "A key can arrive after the opening redraw but before speech is due.
Keep the new page and never announce the superseded opening page."
  (dolist (key '(?\s ?\r))
    (emacsvox-eat-test--replay
     41 6
     (list (lambda () (setq emacsvox-eat--alternate-screen-output t))
           (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-v '("host$ less file") "A"))
           '(:wait 100) '(:speech) '(:key ?\r)
           (emacsvox-eat-test--pane 'tmux-v '("one" "two" "three" "four" "file") "B")
           '(:wait 15) '(:speech) (list :key key)
           (emacsvox-eat-test--pane
            'tmux-v (if (eq key ?\s) '("five" "six" "seven" "eight" ":")
                      '("two" "three" "four" "five" ":")) "C")
           '(:wait 100) (if (eq key ?\s) '(:speech "five\nsix\nseven\neight") '(:speech "five"))
           (list :sent (string ?\r key))))))

(ert-deftest emacsvox-eat-panes-echo-in-bottom-region ()
  "A new typed character is in the active pane, below the physical divider."
  (let ((emacsvox-character-echo t))
    (dolist (layout '(tmux-h screen-h))
      (emacsvox-eat-test--replay
       41 12
       (list (lambda () (setq emacsvox-eat--alternate-screen-editing t))
             (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ ") "A" t))
             '(:wait 100) '(:speech) '(:key ?x)
             (emacsvox-eat-test--pane layout '("host$ x") "B" t)
             '(:wait 100) '(:speech ?x) '(:sent "x"))))))

(ert-deftest emacsvox-eat-panes-stacked-status-lines ()
  "A second status line can belong to a nested terminal or to Screen."
  (dolist (pair '(("   1 bash" "[outer] 0:ssh*")
                  ("[inner] 3:bash*" "   0 shell")
                  ("   0 shell" "[server]")
                  ("[inner] host 12:03 04-Jan-26" "   0 shell")
                  ("[inner] 3:bash*" "[outer] 0:ssh*")))
    (ert-info ((format "%S" pair))
      (emacsvox-eat-test--replay
       40 7
       (list (lambda () (setq emacsvox-eat--alternate-screen-output t))
             (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row (car pair))
                     "\e[7;1H" (emacsvox-eat-test--status-row (cadr pair)) "\e[Hhost$ less file")
             '(:wait 100) '(:speech) '(:key ?\r)
             "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\nfile" '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
             '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:\e[K"
             '(:wait 100) '(:speech "five\nsix\nseven\neight") '(:sent "\r "))))))

(ert-deftest emacsvox-eat-panes-above-caption ()
  "Match a lower pane while the trailing empty rows are still implicit."
  (dolist (gnu '(nil t))
    (emacsvox-eat-test--replay
     40 9
     (list (lambda () (setq emacsvox-eat--alternate-screen-output t))
           (concat "\e[?1049h" (emacsvox-eat-test--status-row (if gnu "0 bash" "[demo] 0:ssh*"))
                   "\e[2;1HINACTIVE\e[4;1H"
                   (if gnu (emacsvox-eat-test--status-row "1 bash") (make-string 40 ?─))
                   "\e[5;1Hhost$ less file")
           '(:wait 100) '(:speech) '(:key ?\r)
           "\e[5;1Hone\e[K\r\ntwo\r\nthree\r\nfour\r\nfile"
           '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
           '(:key ?\r) "\e[5;1Htwo\e[K\r\nthree\r\nfour\e[K\r\nfive\r\n:\e[K"
           '(:wait 100) '(:speech "five") '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-panes-nested-switch ()
  "A remote Screen window and its outer tmux window have independent lifetimes."
  (dolist (which '(inner outer))
    (cl-labels ((view (inside outside text cursor)
                  (concat "\e[H" text "\e[6;1H"
                          (emacsvox-eat-test--status-row (format "%d shell" inside))
                          (format "\e[7;1H[outer] %d:ssh*" outside) cursor)))
      (let ((page "one\e[K\r\ntwo\r\nthree\r\nfour\r\n:")
            (query "\e[5;1H/q"))
        (emacsvox-eat-test--replay
         40 7
         (list (lambda () (setq emacsvox-eat--alternate-screen-output t))
               (concat "\e[?1049h" (view 0 0 "host$ less file" "\e[1;16H"))
               '(:wait 100) '(:speech) '(:key ?\r)
               (view 0 0 page "\e[5;2H") '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
               '(:key ?/) '(:key ?q) query '(:wait 100) '(:speech) '(:key ?\r)
               (view (if (eq which 'inner) 1 0) (if (eq which 'outer) 1 0) page query)
               (view 0 0 page "\e[5;2H") "\e[K" '(:wait 100) '(:speech)
               '(:key ?\s) "\e[Hlate\e[K\r\nwrong\r\npane\e[K\r\ntext\r\n:"
               '(:wait 100) '(:speech) '(:sent "\r/q\r ")))))))

(ert-deftest emacsvox-eat-panes-direct-rule ()
  "A document rule in direct less is text even when it fills the screen."
  (let ((rule (make-string 40 ?─)))
    (emacsvox-eat-test--replay
     40 5
     (append (emacsvox-eat-test--shell-start "less file" nil)
             (list '(:key ?\r) (concat "\r\n\e[?1049hone\r\n" rule "\r\nthree\r\nfour\r\nfile")
                   '(:wait 100) '(:speech "one\nseparator\nthree\nfour")
                   '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:\e[K"
                   '(:wait 100) '(:speech "five\nsix\nseven\neight") '(:sent "\r "))))))

(ert-deftest emacsvox-eat-panes-multiplexer-owns-input ()
  "Multiplexer prompts and choosers must not operate an underlying pager."
  (dolist (overlay
           (list (concat "\e[6;1H\e[7m:" (make-string 39 ?\s) "\e[m\e[6;2H")
                 "\e[H(0) - demo: 1 windows (attached)\e[6;1H[0] 0:[tmux]*\e[2;1H"
                 "\e[5;1H\e[7m:\e[m"
                 (concat "\e[H Num Name Flags\e[3;1H" (emacsvox-eat-test--status-row "  0 bash")
                         "\e[6;1H\e[2K-\e[3;1H")))
    (let ((status (if (string-match-p "5;1H\\|Flags" overlay) "0 bash" "[0] 0:bash*")))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--pager-start status)
        (list '(:key ?\s) overlay '(:wait 100) '(:speech)
              (lambda ()
                (should-not (plist-get emacsvox-eat--screen-snapshot :activity))
                (should-not (emacsvox-eat--tracked-action)))
              '(:key ?\s)
              (concat "\e[Hnew\e[K\r\nselection\e[K\r\nmust\e[K\r\nwait\e[K\r\n:\e[K"
                      "\e[6;1H" (emacsvox-eat-test--status-row status) "\e[5;2H")
              '(:wait 100) '(:speech) '(:sent "\r  ")))))))

(ert-deftest emacsvox-eat-panes-ambiguous-inner-display ()
  "A broken inner border never widens reviewable text into automatic speech."
  (emacsvox-eat-test--replay
   40 7
   (list (lambda () (setq emacsvox-eat--alternate-screen-output t
                          emacsvox-eat--alternate-screen-editing t))
         (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "0 bash             1 bash")
                 "\e[7;1H[outer] 0:ssh*\e[Hhost$ pwd\e[1;19H\e[7m \e[mprivate\e[1;10H")
         '(:wait 100) '(:speech) '(:key ?\r)
         "\e[2;1Hpublic            hidden\r\nhost$ " '(:wait 100) '(:speech)
         (lambda ()
           (should-not (string-match-p "hidden" (plist-get emacsvox-eat--screen-snapshot :text)))
           (should (string-match-p "hidden" (emacsvox-eat-test--review-text))))
         #'emacsvox-eat-describe-layout '(:speech "Layout uncertain.")
         '(:sent "\r"))))

(ert-deftest emacsvox-eat-panes-cancel-turn-on-switch ()
  "A pending Space cannot move to a different pane with an identical prompt."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (emacsvox-eat-test--replay
     41 (if (memq layout '(tmux-h screen-h)) 12 6)
     (list (lambda () (setq emacsvox-eat--alternate-screen-output t))
           (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ less file") "A"))
           '(:wait 100) '(:speech) '(:key ?\r)
           (emacsvox-eat-test--pane layout '("one" "two" "three" "four" ":") "B")
           '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
           '(:key ?\s) (emacsvox-eat-test--pane layout '("new" "pane" "private" "row" ":") "A" t)
           '(:wait 100)
           (pcase layout ('tmux-h '(:speech "Bottom pane, bash")) ('tmux-v '(:speech "Right pane, bash"))
                  ('screen-h '(:speech "Window 1, shell, bottom region"))
                  ('screen-v '(:speech "Window 1, shell, right region")))
           '(:key ?\s)
           (emacsvox-eat-test--pane layout '("five" "six" "seven" "eight" ":") "B")
           '(:wait 100)
           (pcase layout ('tmux-h '(:speech "Top pane, bash")) ('tmux-v '(:speech "Left pane, bash"))
                  ('screen-h '(:speech "Window 0, shell, top region"))
                  ('screen-v '(:speech "Window 0, shell, left region")))
           '(:sent "\r  ")))))

(defun emacsvox-eat-test--finder (query choices matches &optional preview reverse offset)
  "Render a finder for QUERY with visible CHOICES and MATCHES out of three.
The selected item is a symbol. PREVIEW changes outside the list.
REVERSE places the query above the list. OFFSET reserves extra shell rows."
  (let* ((field (concat "\e[1m>\e[m " query))
         (info (format "  %d/3 \e[2m────────────\e[m" matches))
         (items (mapcar (lambda (item)
                          (if (symbolp item)
                              (concat "\e[1m▌ \e[7m" (symbol-name item) "\e[m")
                            (concat "\e[2m▌\e[m " item)))
                        choices))
         (items (append items (make-list (- 3 (length items)) "")))
         (rows (if reverse (append (list field info) items)
                 (append (reverse items) (list info field)))))
    (concat (cl-loop for line in rows for row from (+ 2 (or offset 0))
                     concat (format "\e[%d;1H\e[2K%s%s" row line
                                    (if preview
                                        (concat "\e[21G\e[2m"
                                                (pcase row (2 "╭─────╮") (6 "╰─────╯")
                                                       (3 (concat "│" preview)) (_ "│"))
                                                "\e[m")
                                      "")))
            (format "\e[%d;%dH" (+ (if reverse 2 6) (or offset 0)) (+ 3 (string-width query))))))

(defun emacsvox-eat-test--finder-start (layout &optional preview reverse)
  "Start a finder in LAYOUT and check the opening choice."
  (let ((full (eq layout 'direct))
        (multiplexer (stringp layout)))
    (list (lambda () (setq emacsvox-eat--alternate-screen-editing t
                           emacsvox-eat--alternate-screen-output multiplexer))
          (concat (when multiplexer
                    (concat "\e[?1049h\e[7;1H" (emacsvox-eat-test--status-row layout) "\e[H"))
                  "host$ pick")
          '(:wait 100) (if multiplexer '(:speech) '(:speech "host$ pick"))
          '(:key ?\r) (concat (when full "\r\n\e[?1049h")
                              (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3 preview reverse))
          '(:wait 100) '(:speech "alpha, 3 matches"))))

(ert-deftest emacsvox-eat-direct-entry-blank-then-finder ()
  "Keep a blank transition out of the first confirmed selection."
  (emacsvox-eat-test--replay
   40 7
   (append (emacsvox-eat-test--shell-start "pick" nil)
           (list '(:key ?\r) "\r\n\e[?1049h\e[2J\e[H" '(:wait 130) '(:speech)
                 (emacsvox-eat-test--finder "" '(alpha "beta") 2 "PRIVATE")
                 '(:wait 120) '(:speech "alpha, 2 matches")
                 '(:wait 2500) '(:speech) '(:sent "\r")))))

(ert-deftest emacsvox-eat-direct-entry-incomplete-control ()
  "Announce unconfirmed displays at the deadline and release their actions."
  (dolist (partial (list "" (emacsvox-eat-test--finder "" '("alpha" "beta") 2)
                         "\e[?25l+---- AlsaMixer v1.2 ----+"))
    (emacsvox-eat-test--replay
     40 12
     (append (emacsvox-eat-test--shell-start "pick" nil)
             (list '(:key ?\r) (concat "\r\n\e[?1049h\e[2J\e[H" partial)
                   '(:wait 130) '(:speech)
                   '(:wait 2500) '(:speech "Terminal application screen entered")
                   (lambda () (should-not emacsvox-eat--activity-action))
                   '(:wait 2500) '(:speech) '(:sent "\r"))))))

(ert-deftest emacsvox-eat-finder-query-selection-and-preview ()
  "Combine verified typing, filtering, selection and return to the shell."
  (let ((emacsvox-character-echo t) (emacsvox-word-echo nil))
    (dolist (layout '(direct partial "[0] 0:bash*" "   0 bash"))
      (dolist (preview '(nil "PRIVATE"))
        (ert-info ((format "Layout %S preview %S" layout preview))
          (cl-labels ((show (query choices count &optional later)
                        (emacsvox-eat-test--finder query choices count (or later preview))))
            (emacsvox-eat-test--replay
             40 7
             (append
              (emacsvox-eat-test--finder-start layout preview)
              (list '(:key ?b) '(:key ?t) (show "bt" '(beta) 1)
                    '(:wait 100) '(:speech "bt" "beta, 1 match")
                    '(:key ?\C-u) (show "" '(alpha "beta" "gamma") 3)
                    '(:wait 100) '(:speech "bt" "alpha, 3 matches")
                    '(:key up) (show "" '("alpha" beta "gamma") 3)
                    '(:wait 100) '(:speech "beta")
                    (show "" '("alpha" beta "gamma") 3 "STALE")
                    '(:wait 100) '(:speech)
                    '(:key ?z) '(:key ?z) '(:key ?z) (show "zzz" nil 0)
                    '(:wait 100) '(:speech "zzz" "No matches")
                    '(:key 127) (show "zz" nil 0)
                    '(:wait 100) '(:speech deletion ?z)
                    '(:key 127) (show "z" nil 0)
                    '(:wait 100) '(:speech deletion ?z)
                    '(:key 127) (show "" '(alpha "beta" "gamma") 3)
                    '(:wait 100) '(:speech deletion ?z "alpha, 3 matches")
                    '(:key ?\r)
                    (concat (when (eq layout 'direct) "\e[?1049l")
                            "\e[2;1H\e[Jalpha\r\nhost$ "
                            (when (stringp layout)
                              (concat "\e[7;1H" (emacsvox-eat-test--status-row layout) "\e[3;7H")))
                    '(:wait 100)
                    (append '(:speech) (when (eq layout 'direct) '("Terminal application screen exited"))
                            '("alpha" "host$ "))
                    '(:sent "\rbt\C-u\e[Azzz\177\177\177\r"))))))))))

(ert-deftest emacsvox-eat-finder-cancel-and-quiet-echo ()
  "Reverse layout, muted typing, no stale result on cancellation."
  (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
    (emacsvox-eat-test--replay
     40 7
     (append
      (emacsvox-eat-test--finder-start 'partial "private" t)
      (list '(:key ?b) (emacsvox-eat-test--finder "b" '(beta) 1 "private" t)
            '(:wait 100) '(:speech "beta, 1 match")
            '(:key ?\C-c) "\e[2;1H\e[Jhost$ " '(:wait 100) '(:speech "host$ ")
            "echo ok" '(:wait 100) '(:speech)
            '(:key ?\r) "\r\nok\r\nhost$ " '(:wait 100) '(:speech "ok\nhost$ ")
            '(:sent "\rb\C-c\r"))))))

(ert-deftest emacsvox-eat-finder-return-cannot-cross-windows ()
  "Cancel the acceptance even on a switch back before the result settles."
  (emacsvox-eat-test--replay
   40 7
   (append
    (emacsvox-eat-test--finder-start "[0] 0:bash*")
    (list '(:key ?\r)
          "\e[7;1H[0] 1:bash*\e[H\e[Khost$ other\e[2;1H\e[K"
          "\e[H\e[Khost$ pick\e[2;1H\e[Jlate\r\nhost$ \e[7;1H[0] 0:bash*\e[3;7H"
          '(:wait 100) '(:speech) '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-finder-return-cannot-cross-resize ()
  "Discard a result drawn in another layout even if the calling row matches."
  (emacsvox-eat-test--replay
   40 7
   (append
    (emacsvox-eat-test--finder-start "[0] 0:bash*")
    (list '(:key ?\r)
          (lambda () (eat-term-resize eat-terminal 51 7))
          "\e[H\e[Khost$ pick\e[2;1H\e[Jlate\r\nhost$ \e[7;1H[0] 0:bash*\e[3;7H"
          '(:wait 100) '(:speech) '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-finder-fresh-movement-after-resize ()
  "Do not speak an old action on resize. Resume on the next clear movement."
  (emacsvox-eat-test--replay
   40 7
   (append
    (emacsvox-eat-test--finder-start 'direct)
    (list '(:key up)
          (lambda () (eat-term-resize eat-terminal 51 7))
          (emacsvox-eat-test--finder "" '("alpha" beta "gamma") 3)
          '(:wait 100) '(:speech)
          '(:key down) (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3)
          '(:wait 100) '(:speech "alpha") '(:sent "\r\e[A\e[B")))))

(ert-deftest emacsvox-eat-finder-wrapped-command-and-delayed-return ()
  "Preserve a caller over an empty line, a wrapped command and a late prompt."
  (dolist (stop '(nil t))
    (let ((command (concat "host$ " (make-string 34 ?x) " pick")))
      (emacsvox-eat-test--replay
       40 7
       (list command '(:wait 100) (list :speech command)
             '(:key ?\r) "\r\n" '(:wait 100) '(:speech)
             (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3 nil nil 1)
             '(:wait 100) '(:speech "alpha, 3 matches")
             '(:key ?\r) "\e[3;1H\e[Jactual answer" '(:wait 100) '(:speech)
             "\r\nhost$ " '(:wait 10)
             (if stop (lambda () (let ((this-command 'tts-stop)) (emacsvox-eat--before-command)))
               #'ignore)
             '(:wait 100) (if stop '(:speech) '(:speech "actual answer" "host$ "))
             '(:sent "\r\r"))))))

(ert-deftest emacsvox-eat-finder-delayed-highlight ()
  "The count and selection can settle separately or arrive after cancellation."
  (let ((emacsvox-character-echo t))
    (dolist (expired '(nil t))
      (emacsvox-eat-test--replay
       40 7
       (append
        (emacsvox-eat-test--finder-start 'partial)
        (list '(:key ?b)
              (emacsvox-eat-test--finder "b" '("beta") 1 "stale")
              '(:wait 110) '(:speech ?b)
              (if expired '(:wait 2100) '(:wait 90))
              (emacsvox-eat-test--finder "b" '(beta) 1 "private")
              '(:wait 100) (if expired '(:speech) '(:speech "beta, 1 match"))
              '(:sent "\rb")))))))

(ert-deftest emacsvox-eat-finder-guards-and-controls ()
  "Muted finder results cannot fall through to a preview or generic row speech."
  (dolist (muted '(output focus typing paste))
    (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
      (emacsvox-eat-test--replay
       40 7
       (append
        (emacsvox-eat-test--finder-start "0 shell" "private")
        (list (lambda ()
                (pcase muted
                  ('output (setq emacsvox-eat--alternate-screen-output nil))
                  ('focus (setq emacsvox-eat-autospeak nil))
                  ('typing (setq emacsvox-eat--alternate-screen-editing nil))
                  ('paste (setq emacsvox-eat--output-skip-row-p 'protected))))
              '(:key ?b) (emacsvox-eat-test--finder "b" '(beta) 1 "private")
              '(:wait 100) (if (eq muted 'typing) '(:speech "beta, 1 match") '(:speech))
              '(:sent "\rb")))))))

(ert-deftest emacsvox-eat-finder-prompt-beside-query ()
  "Screen can restore a shell immediately beside the last typed query."
  (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
    (emacsvox-eat-test--replay
     40 7
     (append
      (emacsvox-eat-test--finder-start "0 shell")
      (list '(:key ?b) '(:key ?t)
            (emacsvox-eat-test--finder "bt" '(beta) 1)
            '(:wait 100) '(:speech "beta, 1 match")
            '(:key ?\C-c) "host$ " '(:wait 100) '(:speech "host$ ")
            "echo done" '(:wait 100) '(:speech)
            (lambda () (should-not (plist-get emacsvox-eat--screen-snapshot :activity)))
            '(:key ?\r)
            "\e[1;6r\e[6;16H\r\ndone\r\nhost$ "
            '(:wait 100) '(:speech "done" "host$ ") '(:sent "\rbt\C-c\r"))))))

(ert-deftest emacsvox-eat-finder-split-echo ()
  "A partial query must not announce an intermediate match."
  (let ((emacsvox-character-echo t))
    (emacsvox-eat-test--replay
     40 7
     (append (emacsvox-eat-test--finder-start 'direct nil)
             (list '(:key ?b) '(:key ?t)
                   (emacsvox-eat-test--finder "b" '(beta) 1)
                   '(:wait 170) '(:speech)
                   (emacsvox-eat-test--finder "bt" '(beta) 1)
                   '(:wait 100) '(:speech "bt" "beta, 1 match")
                   '(:sent "\rbt"))))))

(ert-deftest emacsvox-eat-finder-result-beside-preview ()
  "Only a confirmed appended result can be read beside the old preview frame."
  (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
    (dolist (accept '(t nil))
      (emacsvox-eat-test--replay
       40 7
       (append
        (emacsvox-eat-test--finder-start "0 shell" "private")
        (list '(:key ?b) '(:key ?t)
              (emacsvox-eat-test--finder "bt" '(beta) 1 "private")
              '(:wait 100) '(:speech "beta, 1 match")
              (if accept '(:key ?\r) '(:key ?\C-c))
              (if accept "\e[1;6r\e[6;5Hbeta\r\n\e[Khost$ " "host$ ")
              '(:wait 100) (if accept '(:speech "beta" "host$ ") '(:speech "host$ "))
              (if accept '(:sent "\rbt\r") '(:sent "\rbt\C-c"))))))))

(ert-deftest emacsvox-eat-finder-needs-a-styled-field ()
  "Ordinary numbered output ending at a greater-than prompt is not a finder."
  (emacsvox-eat-test--replay
   40 6
   (list "\e[?1049h  0/3 ───────\r\n> " '(:wait 100) '(:speech)
         (lambda () (should-not (plist-get emacsvox-eat--screen-snapshot :activity)))
         '(:key ?x) "x" '(:wait 100) '(:speech) '(:sent "x"))))

(ert-deftest emacsvox-eat-finder-concealed-and-ambiguous ()
  "A concealed or duplicate match must stay out of automatic speech."
  (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
    (dolist (choices '(("secret") (secret private) (secret)))
      (emacsvox-eat-test--replay
       40 7
       (append
        (emacsvox-eat-test--finder-start 'direct)
        (list '(:key ?s)
              (let ((display (emacsvox-eat-test--finder "s" choices (length choices))))
                (if (equal choices '(secret))
                    ;; EAT needs an explicit background to render
                    ;; concealment on an inverse selection.
                    (string-replace "secret" "\e[48;2;12;24;36;8msecret\e[m" display) display))
              '(:wait 120) '(:speech) '(:sent "\rs")))))))

(ert-deftest emacsvox-eat-finder-interrupted-turn ()
  "The preview cannot finish a move. Stop and explicit review cancel it."
  (dolist (interruption (list (lambda () (let ((this-command 'tts-stop)) (emacsvox-eat--before-command)))
                              #'emacsvox-eat-test--review-text))
    (emacsvox-eat-test--replay
     40 7
     (append
      (emacsvox-eat-test--finder-start "[0] 0:bash*" "private")
      (list '(:key up) (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3 "stale")
            '(:wait 100) '(:speech) interruption
            (emacsvox-eat-test--finder "" '("alpha" beta "gamma") 3 "private")
            '(:wait 100) '(:speech)
            '(:key down) (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3)
            '(:wait 100) '(:speech "alpha") '(:sent "\r\e[A\e[B"))))))

(defun emacsvox-eat-test--staging-question (number total)
  "Render a Git question at hunk NUMBER of TOTAL."
  (format "(%d/%d) Stage this hunk [y,n,q,a,d,k,K,j,J,g,/,e,p,P,?]? " number total))

(defun emacsvox-eat-test--staging-start (&optional status)
  "Open a Git staging question above optional STATUS in a 40 by 28 terminal."
  (append
   (if status
       (list (concat "\e[?1049h\e[28;1H" (emacsvox-eat-test--status-row status)
                     "\e[Hhost$ git add -p")
             '(:wait 100) '(:speech))
     (emacsvox-eat-test--shell-start "git add -p" nil))
   (list '(:key ?\r)
         (concat "\r\ndiff --git a/plan b/plan\r\n--- a/plan\r\n+++ b/plan\r\n"
                 "@@ -1,2 +1,2 @@\r\n same\r\n-old\r\n+new\r\n"
                 (emacsvox-eat-test--staging-question 1 2))
         '(:wait 110) '(:speech "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?"))))

(ert-deftest emacsvox-eat-patch-repeated-question ()
  "Read each real change once and wait for the actual shell to return."
  (dolist (status '(nil "[0] 0:bash*" "0 shell"))
    (emacsvox-eat-test--replay
     40 28
     (append
      (emacsvox-eat-test--staging-start status)
      (list (lambda ()
              (let ((why (emacsvox-eat--explain-view)))
                (should (string-match-p "Git staging" why))
                (should-not (string-match-p "plan\\|old\\|new" why))))
            #'emacsvox-eat-speak-active-area
            '(:speech "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?")
            '(:key ?n) "n" '(:wait 120) '(:speech)
            '(:key ?\r) "\r\n@@ -10 +10 @@ context\r\n-old\r\n" '(:wait 120) '(:speech)
            (concat "+new\r\n" (emacsvox-eat-test--staging-question 2 2))
            '(:wait 120) '(:speech "plan, hunk 2 of 2\nRemoved old\nAdded new\nStage this hunk?")
            '(:key ?n)
            (concat "n\r\n\r\ndiff --git a/next file b/next file\r\n--- a/next file\r\n"
                    "+++ b/next file\t\r\n@@ -7 +7 @@\r\n-first\r\n+last\r\n"
                    (emacsvox-eat-test--staging-question 1 1))
            '(:wait 120) '(:speech "next file, hunk 1 of 1\nRemoved first\nAdded last\nStage this hunk?")
            '(:key ?q) "q\r\n\r\nhost$ " '(:wait 120) '(:speech "host$ ")
            '(:sent "\rn\rnq"))))))

(ert-deftest emacsvox-eat-patch-no-stale-answers ()
  "A redraw alone cannot answer a question or repeat the last decision."
  (dolist (interrupt '(stop timeout window))
    (emacsvox-eat-test--replay
     40 28
     (append
      (emacsvox-eat-test--staging-start "[0] 0:bash*")
      (list '(:key ?n) "\e[28;1H[0] 0:git* \e[10;16H" '(:wait 120) '(:speech)
            (pcase interrupt
              ('stop (lambda () (let ((this-command 'tts-stop)) (emacsvox-eat--before-command))))
              ('timeout '(:wait 3200))
              ('window "\e[28;1H[0] 1:bash*\e[10;16H"))
            (concat "n\r\n@@ -20 +20 @@\r\n-stale\r\n+other\r\n"
                    (emacsvox-eat-test--staging-question 2 2))
            '(:wait 120) (if (eq interrupt 'window) '(:speech "Window 1, bash") '(:speech))
            '(:sent "\rn"))))))

(ert-deftest emacsvox-eat-patch-bounded-changes ()
  "Keep the question audible after the ordinary output limit."
  (emacsvox-eat-test--replay
   80 22
   (append
    (emacsvox-eat-test--shell-start "git add --patch" nil)
    (list '(:key ?\r)
          (concat "\r\n--- a/file\r\n+++ b/file\r\n@@ -1 +1,9 @@\r\n-previous\r\n"
                  "+a\r\n+b\r\n+c\r\n+d\r\n+e\r\n+f\r\n+g\r\n+h\r\n+i\r\n"
                  (emacsvox-eat-test--staging-question 1 1))
          '(:wait 110)
          (list :speech (concat "file, hunk 1 of 1\nRemoved previous\nAdded a\nAdded b\nAdded c\n"
                                "Added d\nAdded e\nAdded f\nAdded g\n2 additional lines not spoken\n"
                                "Stage this hunk?"))
          #'emacsvox-eat-speak-active-area
          (list :speech (concat "file, hunk 1 of 1\nRemoved previous\nAdded a\nAdded b\nAdded c\n"
                                "Added d\nAdded e\nAdded f\nAdded g\nAdded h\nAdded i\nStage this hunk?"))
          '(:sent "\r")))))

(ert-deftest emacsvox-eat-patch-margin ()
  "Distinguish an exact fit from a continuation starting with a diff sign."
  (let ((end (make-string 39 ?x)))
    (dolist (tail '("" "end" "+suffix" " and text"))
      (let ((old (concat end tail)))
        (emacsvox-eat-test--replay
         40 14
         (append
          (emacsvox-eat-test--shell-start "git add -p" nil)
          (list '(:key ?\r)
                (concat "\r\n--- a/file\r\n+++ b/file\r\n@@ -1 +1 @@\r\n-" old "\r\n+new\r\n"
                        (emacsvox-eat-test--staging-question 1 1))
                '(:wait 110)
                (list :speech (concat "file, hunk 1 of 1\nRemoved " old "\nAdded new\nStage this hunk?"))
                '(:sent "\r"))))))))

(ert-deftest emacsvox-eat-patch-ambiguous-margin ()
  "Flag uncertain line breaks when more than one full row might wrap."
  (emacsvox-eat-test--replay
   40 14
   (append
    (emacsvox-eat-test--shell-start "git add -p" nil)
    (list '(:key ?\r)
          (concat "\r\n--- a/file\r\n+++ b/file\r\n@@ -1 +1 @@\r\n-" (make-string 39 ?x)
                  "+" (make-string 39 ?y) "\r\n+new\r\n"
                  (emacsvox-eat-test--staging-question 1 1))
          '(:wait 110)
          '(:speech "file, hunk 1 of 1\nLine breaks uncertain. Review the screen\nStage this hunk?")
          '(:sent "\r")))))

(ert-deftest emacsvox-eat-patch-scrolled-header ()
  "Recover the file only where the current output and the visible hunk overlap."
  (emacsvox-eat-test--replay
   80 6
   (append
    (emacsvox-eat-test--shell-start "git add -p" nil)
    (list '(:key ?\r)
          (concat "\r\ndiff --git a/log b/log\r\n--- a/log\r\n+++ b/log\r\n"
                  "@@ -1,3 +1,3 @@\r\n context\r\n-line\r\n+text\r\n more\r\n"
                  (emacsvox-eat-test--staging-question 1 1))
          '(:wait 110) '(:speech "log, hunk 1 of 1\nRemoved line\nAdded text\nStage this hunk?")
          '(:sent "\r")))))

(ert-deftest emacsvox-eat-patch-evidence ()
  "A diff without a staging question and an isolated question stay ordinary output."
  (dolist (text (list "+++ b/path\r\n@@ -1 +1 @@\r\n-old\r\n+new"
                      (emacsvox-eat-test--staging-question 1 1)
                      (concat "@@ -1 +1 @@\r\n-old\r\n+new\r\nunrelated\r\n"
                              (emacsvox-eat-test--staging-question 1 1))
                      (concat "+++ b/path\r\n@@ -1 +1 @@\r\n-old\r\n+new\r\n"
                              (emacsvox-eat-test--staging-question 2 1))))
    (emacsvox-eat-test--replay
     80 12
     (list text '(:wait 120) (lambda () (should-not (plist-get emacsvox-eat--screen-snapshot :activity)))
           '(:sent "")))))

(ert-deftest emacsvox-eat-patch-late-question ()
  "A partial change that misses its deadline cannot become a fresh launch."
  (emacsvox-eat-test--replay
   40 28
   (append
    (emacsvox-eat-test--staging-start "[0] 0:bash*")
    (list '(:key ?n) "n\r\n@@ -20 +20 @@\r\n-stale\r\n+other\r\n"
          '(:wait 3250) '(:speech)
          (emacsvox-eat-test--staging-question 2 2) '(:wait 110) '(:speech)
          '(:sent "\rn")))))

(ert-deftest emacsvox-eat-patch-split-opening ()
  "Hold a staging diff through a pause before Git draws the question."
  (emacsvox-eat-test--replay
   80 24
   (append
    (emacsvox-eat-test--shell-start "git add -p" nil)
    (list '(:key ?\r) "\r\ndiff --git a/plan b/plan\r\n--- a/plan\r\n+++ b/plan\r\n"
          '(:wait 120) '(:speech)
          "@@ -1 +1 @@\r\n-old\r\n+new\r\n" '(:wait 120) '(:speech)
          (emacsvox-eat-test--staging-question 1 1)
          '(:wait 120) '(:speech "plan, hunk 1 of 1\nRemoved old\nAdded new\nStage this hunk?")
          '(:sent "\r")))))

(defun emacsvox-eat-test--dialogue (lines row column &optional hidden)
  "Frame LINES in a box with the cursor at ROW and COLUMN, possibly HIDDEN.
Each body row has 26 visible cells. Highlighted text uses inverse video."
  (concat "\e[H" (if hidden "\e[?25l" "\e[?25h")
          "┌─────────┤ Trip ├─────────┐\r\n"
          (mapconcat (lambda (line)
                       (let ((width (string-width (replace-regexp-in-string "\e\\[[07]m" "" line))))
                         (concat "│" line (make-string (- 26 width) ?\s) "│\r\n")))
                     lines "")
          "└──────────────────────────┘" (format "\e[%d;%dH" row column)))

(defun emacsvox-eat-test--dialogue-start (box &optional status)
  "Open BOX directly or above an outer STATUS, with automatic feedback."
  (let ((caption (when status (concat "\e[12;1H" (emacsvox-eat-test--status-row status)))))
    (append (if status
                (list (concat "\e[?1049h" caption "\e[Hhost$ choose") '(:wait 100) '(:speech))
              (emacsvox-eat-test--shell-start "choose" nil))
            (list '(:key ?\r) (concat (unless status "\r\n\e[?1049h") "\e[2J" caption box)
                  '(:wait 110)))))

(ert-deftest emacsvox-eat-interpreter-dialogue ()
  "An application can open a menu while a submitted expression is running."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "python3"
     (list "\r\n>>> " '(:wait 120) '(:speech "Python")
           '(:key ?x) "x" '(:wait 120) '(:speech ?x) '(:key 13)
           (concat (unless status "\r\n\e[?1049h")
                   (emacsvox-eat-test--dialogue
                    '(" Pick stops" "" "  [*] 1  Beach" "  [ ] 2  Station" ""
                      "    <Ok>    <Cancel>" "") 4 8 t))
           '(:wait 120) '(:speech "Trip\nPick stops\n1 Beach, checked")
           '(:key down) "\e[5;8H" '(:wait 120) '(:speech "2 Station, unchecked")
           '(:sent "\rx\r\e[B"))
     12)))

(ert-deftest emacsvox-eat-dialogue-menu-and-checkbox ()
  "Follow whiptail's hidden cursor and name each changed state once."
  (dolist (status '(nil "[0] 0:bash*" "0 shell"))
    (let* ((box (emacsvox-eat-test--dialogue
                 '(" Pick stops" "" "  [*] 1  Beach" "  [ ] 2  Station" ""
                   "    <Ok>    <Cancel>" "") 4 8 t))
           (first "Trip\nPick stops\n1 Beach, checked"))
      (emacsvox-eat-test--replay
       40 12
       (append (emacsvox-eat-test--dialogue-start box status)
               (list (list :speech first) #'emacsvox-eat-speak-active-area (list :speech first)
                     '(:key down) "\e[5;8H" '(:wait 110) '(:speech "2 Station, unchecked")
                     '(:key 32) "\e[5;5H*\e[5;8H" '(:wait 110) '(:speech "2 Station, checked")
                     "\e[5;5H*\e[5;8H" '(:wait 110) '(:speech)
                     '(:key 9) "\e[7;7H" '(:wait 110) '(:speech "OK button")
                     '(:key 9) "\e[7;15H" '(:wait 110) '(:speech "Cancel button")
                     '(:key 9) "\e[5;8H" '(:wait 110) '(:speech "2 Station, checked")
                     '(:sent "\r\e[B \t\t\t")))))))

(ert-deftest emacsvox-eat-dialogue-list-and-buttons ()
  "Dialog's highlight can move while the cursor stays on the same button."
  (cl-labels ((menu (one two &optional checked)
                (emacsvox-eat-test--dialogue
                 (list " Choose a route" " ┌───────────────────"
                       (if one " │  \e[7m(*) 1  East\e[0m" " │  (*) 1  East")
                       (cond (checked " │  \e[7m(*) 2  West\e[0m")
                             (two " │  \e[7m( ) 2  West\e[0m") (t " │  ( ) 2  West"))
                       " └" "" "    < OK >   <Cancel>") 8 8)))
    (emacsvox-eat-test--replay
     40 12
     (append
      (emacsvox-eat-test--dialogue-start (menu t nil))
      (list '(:speech "Trip\nChoose a route\n1 East, selected")
            '(:key down) (menu t t) '(:wait 110) '(:speech)
            (menu nil t) '(:wait 110) '(:speech "2 West, not selected")
            '(:key 32) (menu nil t t) '(:wait 110) '(:speech "2 West, selected")
            '(:key 9) "\e[8;17H" '(:wait 110) '(:speech "Cancel button")
            '(:key left) "\e[8;8H" '(:wait 110) '(:speech "OK button")
            '(:sent "\r\e[B \t\e[D"))))))

(ert-deftest emacsvox-eat-dialogue-return-after-full-command ()
  "Keep the command when Bash has moved to the next empty row."
  (let ((command (concat "host$ " (make-string 34 ?x)))
        (caption "\e[12;1H[0] 0:bash*")
        (box (emacsvox-eat-test--dialogue '(" Save changes?" "" "    < Yes >   < No >") 4 9)))
    (emacsvox-eat-test--replay
     40 12
     (list (concat "\e[?1049h" caption "\e[H" command "\r\n")
           '(:wait 100) '(:speech)
           '(:key ?\r) (concat "\e[2J" caption box) '(:wait 110)
           '(:speech "Trip\nSave changes?\nYes button")
           '(:key ?\r) (concat "\e[2J" caption "\e[H" command "\r\nhost$ ")
           '(:wait 110) '(:speech "host$ ") '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-dialogue-return-on-padded-last-row ()
  "Screen can pad the previous row and restore the shell on the same row."
  (dolist (prompt '("host$ " "other$ "))
    (dolist (above '("" "earlier output"))
      (let* ((caption (concat "\e[12;1H" (emacsvox-eat-test--status-row "0 shell")))
             (box (emacsvox-eat-test--dialogue '(" Save changes?" "" "    < Yes >   < No >") 4 9)))
        (emacsvox-eat-test--replay
         40 12
         (list (concat "\e[?1049h" caption "\e[10;1H" (format "%-40s" above)
                       "\e[11;1H" (format "%-40s" "host$ choose") "\e[11;13H")
               '(:wait 110) '(:speech)
               '(:key ?\r) (concat "\e[2J" caption box) '(:wait 110)
               '(:speech "Trip\nSave changes?\nYes button")
               '(:key ?\r) (concat "\e[2J" caption "\e[11;1H" prompt) '(:wait 110)
               (if (equal prompt "host$ ") '(:speech "host$ ") '(:speech))
               '(:sent "\r\r")))))))

(ert-deftest emacsvox-eat-dialogue-confirm-and-interrupt ()
  "Do not guess an answer or report a result after review interrupted it."
  (let ((box (emacsvox-eat-test--dialogue '(" Save changes?" "" "    < Yes >   < No >") 4 9)))
    (emacsvox-eat-test--replay
     40 12
     (append
      (emacsvox-eat-test--dialogue-start box)
      (list '(:speech "Trip\nSave changes?\nYes button") '(:key right)
            #'emacsvox-eat-test--review-text "\e[4;18H" '(:wait 110) '(:speech)
            #'emacsvox-eat-speak-active-area '(:speech "Trip\nSave changes?\nNo button")
            '(:key left) "\e[4;9H" '(:wait 110) '(:speech "Yes button")
            '(:key right) "\e[4;18H" '(:wait 110) '(:speech "No button")
            '(:key ?\r) "\e[?1049l\r\nhost$ " '(:wait 110)
            '(:speech "Terminal application screen exited" "host$ ")
            '(:sent "\r\e[C\e[D\e[C\r"))))))

(ert-deftest emacsvox-eat-dialogue-visible-and-protected-fields ()
  "Respect echo preferences. Do not read a field value on entry or review."
  (dolist (hidden '(nil t))
    (let* ((emacsvox-character-echo t) (emacsvox-word-echo nil)
           (opening (if hidden "Trip\nAccess code\nProtected field" "Trip\nDestination\nEdit field"))
           (box (emacsvox-eat-test--dialogue
                 (list (if hidden " Access code" " Destination") ""
                       (if hidden " *****_________" " Paris_________") ""
                       "    <Ok>    <Cancel>") 4 8)))
      (emacsvox-eat-test--replay
       40 12
       (append
        (emacsvox-eat-test--dialogue-start box "[0] 0:bash*")
        (list (list :speech opening)
              (lambda ()
                (let ((text (emacsvox-eat--explain-view)))
                  (should (string-match-p "Dialogue" text))
                  (should-not (string-match-p "Trip\\|Paris\\|code\\|Destination" text))))
              #'emacsvox-eat-speak-active-area (list :speech opening)
              '(:key left) "\e[4;7H" '(:wait 110) (if hidden '(:speech) '(:speech ?s))
              '(:key right) "\e[4;8H" '(:wait 110) (if hidden '(:speech) '(:speech "End of field"))
              '(:key ?x) (if hidden "*" "x") '(:wait 110) (if hidden '(:speech) '(:speech ?x))
              '(:key 127) "\b_\b" '(:wait 110) (if hidden '(:speech) '(:speech deletion ?x))
              '(:key 9) "\e[?25l\e[6;7H" '(:wait 110) '(:speech "OK button")
              (lambda () (should-not (string-match-p "Paris" (emacsvox-eat--active-review-text))))
              '(:key 9) "\e[?25h\e[4;8H" '(:wait 110)
              (if hidden '(:speech "Protected field") '(:speech "Edit field"))
              (lambda () (setq emacsvox-character-echo nil))
              '(:key ?y) (if hidden "*" "y") '(:wait 110) '(:speech)
              '(:sent "\r\e[D\e[Cx\177\t\ty")))))))

(ert-deftest emacsvox-eat-dialogue-does-not-repeat-returned-field ()
  "A program can echo its answer on the calling screen after Tab and Return."
  (dolist (label '(" Passphrase" " Enter value"))
    (let ((box (emacsvox-eat-test--dialogue
                (list label "" " *****_________" "" "    <Ok>    <Cancel>") 4 8)))
      (emacsvox-eat-test--replay
       40 12
       (append
        (emacsvox-eat-test--dialogue-start box)
        (list (list :speech (concat "Trip\n" (string-trim label) "\nProtected field"))
              '(:key 9) "\e[?25l\e[6;7H" '(:wait 110) '(:speech "OK button")
              '(:key ?\r) "\e[?25h\e[?1049lPRIVATE\r\nhost$ " '(:wait 110)
              '(:speech "Terminal application screen exited" "host$ ")
              (lambda () (should-not (string-match-p "PRIVATE" (emacsvox-eat--explain-view))))
              '(:sent "\r\t\r")))))))

(defun emacsvox-eat-test--offset-dialogue ()
  "Return a box on rows five to nine, leaving room for output to its left."
  (let* ((indent (make-string 15 ?\s))
         (box (emacsvox-eat-test--dialogue '(" Save changes?" "" "    <Yes>  <No>") 4 7)))
    (concat "\e[5;1H" indent
            (string-replace "\r\n" (concat "\r\n" indent)
                            (string-replace "\e[4;7H" "\e[8;22H" (substring box 3))))))

(ert-deftest emacsvox-eat-dialogue-return-over-old-box ()
  "Keep the next command usable when tmux leaves the old frame below the prompt."
  (dolist (change '(nil t))
    (let ((box (emacsvox-eat-test--offset-dialogue)))
      (emacsvox-eat-test--replay
       50 12
       (append
        (emacsvox-eat-test--dialogue-start box "[0] 0:bash*")
        (list '(:speech "Trip\nSave changes?\nYes button")
              '(:key ?\r) '(:wait 950) "\e[3;1Hhost$ " '(:wait 100) '(:speech "host$ ")
              "echo work" '(:wait 110) '(:speech)
              '(:key ?\r) (concat (when change "\e[6;20HX\e[3;16H") "\r\nwork\r\nhost$ ")
              '(:wait 110) (if change '(:speech) '(:speech "work" "host$ "))
              '(:wait 250) '(:speech)
              (lambda () (should (string-match-p "Trip" (emacsvox-eat-test--screen-text))))
              "clear" '(:wait 110) '(:speech)
              '(:key ?\r) "\e[H\e[2Jhost$ \e[12;1H[0] 0:bash*\e[1;7H"
              '(:wait 110) (if change '(:speech) '(:speech "host$ "))
              '(:sent "\r\r\r\r")))))))

(ert-deftest emacsvox-eat-dialogue-reply-crosses-bottom-edge ()
  "Read through a verified old box and withhold a reply if a label changed."
  (dolist (change '(nil t))
    (emacsvox-eat-test--replay
     50 12
     (append
      (emacsvox-eat-test--dialogue-start (emacsvox-eat-test--offset-dialogue) "[0] 0:bash*")
      (list '(:speech "Trip\nSave changes?\nYes button")
            '(:key ?\r) "\e[3;1Hhost$ " '(:wait 100) '(:speech "host$ ")
            "seq 6" '(:wait 110) '(:speech)
            '(:key ?\r) (concat (when change "\e[6;20HX\e[3;12H")
                                "\r\n1\r\n2\r\n3\r\n4\r\n5\r\n6\r\nhost$ ")
            '(:wait 110) (if change '(:speech) '(:speech "1\n2\n3\n4\n5\n6" "host$ "))
            (lambda () (should (string-match-p "Trip" (emacsvox-eat-test--screen-text)))))
      (if change '((:sent "\r\r\r"))
        ;; The command starts below the old box.  Scroll its echo up
        ;; by one row while leaving the status line in place.
        '("echo done" (:wait 100) (:speech) (:key ?\r)
          "\e[1;11r\e[10;16H\r\ndone\r\nhost$ "
          (:wait 110) (:speech "done" "host$ ") (:sent "\r\r\r\r")))))))

(ert-deftest emacsvox-eat-dialogue-reply-protects-concealed-text ()
  "A return on the lower border still protects speech and frozen review."
  (emacsvox-eat-test--replay
   50 12
   (append
    (emacsvox-eat-test--dialogue-start (emacsvox-eat-test--offset-dialogue) "[0] 0:bash*")
    (list '(:speech "Trip\nSave changes?\nYes button")
          '(:key ?\r) "\e[9;1Hhost$ " '(:wait 100) '(:speech "host$ ")
          "show" '(:wait 110) '(:speech)
          '(:key ?\r) "\r\nitem\e[8mPRIVATE\e[0m\r\nhost$ "
          '(:wait 110) '(:speech "item" "host$ ")
          (lambda ()
            (should (string-match-p "PRIVATE" (buffer-string)))
            (should-not (string-match-p "PRIVATE" (emacsvox-eat-test--screen-text)))
            (let ((review (save-window-excursion (emacsvox-eat-review-screen))))
              (with-current-buffer review
                (should (string-match-p "Trip" (buffer-string)))
                (should (string-match-p "item" (buffer-string)))
                (should-not (string-match-p "PRIVATE" (buffer-string))))))
          '(:sent "\r\r\r")))))

(defun emacsvox-eat-test--staging-over-box (left context &optional row delayed)
  "Draw a change with CONTEXT over a previous box at LEFT.
ROW is the terminal row where the shell returns after dismissing the box.
With DELAYED, send the index separately before the file headers."
  (let* ((indent (make-string left ?\s))
         (prologue "\r\ndiff --git a/plan b/plan\r\n")
         (caption "\e[18;1H[0] 0:bash*")
         (box (emacsvox-eat-test--dialogue
               '(" Old question" "" "  Old item" "" "    <Yes>  <No>") 6 7))
         (box (concat "\e[7;1H" indent
                      (string-replace "\r\n" (concat "\r\n" indent)
                                      (string-replace "\e[6;7H" (format "\e[12;%dH" (+ left 7))
                                                      (substring box 3))))))
    (append
     (list (concat "\e[?1049h" caption "\e[Hhost$ choose") '(:wait 100) '(:speech)
           '(:key ?\r) (concat "\e[2J" caption box) '(:wait 110)
           '(:speech "Trip\nOld question\nYes button")
           '(:key ?\r) (format "\e[%d;1Hhost$ " (or row 2)) '(:wait 110) '(:speech "host$ ")
           "git add -p" '(:wait 110) '(:speech)
           '(:key ?\r))
     (when delayed
       (list prologue '(:wait 120) '(:speech)
             "index 0123456..89abcde 100644\r\n" '(:wait 120) '(:speech)))
     (list (concat (unless delayed prologue) "--- a/plan\r\n+++ b/plan\r\n"
                   "@@ -1,2 +1,2 @@\r\n " context "\r\n-old\r\n+new\r\n"
                   (emacsvox-eat-test--staging-question 1 2))
           '(:wait 110)))))

(ert-deftest emacsvox-eat-patch-after-dialogue ()
  "Old box labels must not become part of a change or hide Git's question."
  (let ((first "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?"))
    (dolist (finish '(immediate early late covered))
      (emacsvox-eat-test--replay
       80 18
       (append
        (if (eq finish 'covered)
            (emacsvox-eat-test--staging-over-box 21 (make-string 51 ?s))
          (emacsvox-eat-test--staging-over-box 38 "same"))
        (list (list :speech first)
              (lambda () (should (string-match-p "Old question" (emacsvox-eat-test--screen-text))))
              #'emacsvox-eat-speak-active-area (list :speech first))
        (pcase finish
          ('late
           (list '(:key ?n) "n" '(:wait 110) '(:speech)
                 '(:key ?\r) (concat "\r\n@@ -10 +10 @@\r\n-first\r\n+last\r\n"
                                     (emacsvox-eat-test--staging-question 2 2))
                 '(:wait 110) '(:speech "plan, hunk 2 of 2\nRemoved first\nAdded last\nStage this hunk?")
                 '(:key ?q) "q\r\nhost$ " '(:wait 110) '(:speech "host$ ")
                 '(:sent "\r\r\rn\rq")))
          ('early
           '((:key ?q) "q" (:wait 110) (:speech)
             (:key ?\r) "\r\n\r\nhost$ " (:wait 110) (:speech "host$ ") (:sent "\r\r\rq\r")))
          (_ '((:key ?q) "q\r\n\r\nhost$ " (:wait 110) (:speech "host$ ") (:sent "\r\r\rq")))))))))

(ert-deftest emacsvox-eat-patch-beside-dismissed-dialogue ()
  "Ignore the old box when the shell returns to its left, including the title row."
  (dolist (row '(7 8 9))
    (let ((expected "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?"))
      (emacsvox-eat-test--replay
       80 18
       (append (emacsvox-eat-test--staging-over-box 21 "same" row (< row 9))
               (list (list :speech expected)
                     (lambda ()
                       (should (string-match-p "<Yes>  <No>" (emacsvox-eat-test--screen-text))))
                     #'emacsvox-eat-speak-active-area (list :speech expected)
                     '(:sent "\r\r\r")))))))

(ert-deftest emacsvox-eat-patch-cleared-box ()
  "A complete repaint can move the question above its former row."
  (dolist (clear '(t nil))
    (emacsvox-eat-test--replay
     80 18
     (append
      (emacsvox-eat-test--staging-over-box 38 "same")
      (list '(:speech "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?")
            '(:key ?n)
            ;; Both versions replace the question. Only the second leaves
            ;; the old labels to the right of the changed lines.
            (concat (if clear "\e[2J" "\e[6;80H\e[1J\e[9;1H\e[K")
                    "\e[18;1H[0] 0:git* \e[4;1H--- a/next\r\n+++ b/next\r\n"
                    "@@ -1 +1 @@\r\n-a\r\n+b\r\n" (emacsvox-eat-test--staging-question 1 1))
            '(:wait 120)
            (if clear '(:speech "next, hunk 1 of 1\nRemoved a\nAdded b\nStage this hunk?") '(:speech))
            '(:sent "\r\r\rn"))))))

(ert-deftest emacsvox-eat-patch-interrupted-after-dialogue ()
  "A late change must not sound like a new application after an interruption."
  (dolist (boundary '(resize window stop))
    (ert-info ((format "Boundary %s" boundary))
      (emacsvox-eat-test--replay
       80 18
       (append
        (emacsvox-eat-test--staging-over-box 38 "same")
        (list '(:speech "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?")
              '(:key ?n)
              (pcase boundary
                ('resize (lambda () (emacsvox-eat-test--alternate-resize 19 40)
                                   (emacsvox-eat-test--alternate-resize 18 80)))
                ('window "\e[18;1H[0] 1:bash*\e[10;56H")
                ('stop (lambda () (let ((this-command 'tts-stop)) (emacsvox-eat--before-command)))))
              (concat "n\r\n@@ -10 +10 @@\r\n-first\r\n+last\r\n"
                      (emacsvox-eat-test--staging-question 2 2))
              '(:wait 120) (if (eq boundary 'window) '(:speech "Window 1, bash") '(:speech))
              '(:key ?n)
              (concat "\e[2J\e[18;1H[0] " (if (eq boundary 'window) "1" "0") ":git* \e[H"
                      "--- a/next\r\n+++ b/next\r\n@@ -1 +1 @@\r\n-a\r\n+b\r\n"
                      (emacsvox-eat-test--staging-question 1 1))
              '(:wait 120) '(:speech "next, hunk 1 of 1\nRemoved a\nAdded b\nStage this hunk?")
              '(:sent "\r\r\rnn")))))))

(ert-deftest emacsvox-eat-patch-over-uncertain-box ()
  "Do not combine a hunk with a partially overwritten dialogue."
  (emacsvox-eat-test--replay
   80 18
   (append
    (emacsvox-eat-test--staging-over-box 21 (make-string 27 ?s))
    (list '(:speech) "\e[18;1H[0] 0:git* \e[10;56H" '(:wait 120) '(:speech)
          (lambda ()
            (should (string-prefix-p "Active area uncertain" (emacsvox-eat--active-review-text))))
          '(:key ?n) "n" '(:wait 110) '(:speech)
          (lambda ()
            (should (string-prefix-p "Active area uncertain" (emacsvox-eat--active-review-text))))
          '(:key ?\r)
          (concat "\e[2J\e[18;1H[0] 0:git* \e[H--- a/plan\r\n+++ b/plan\r\n"
                  "@@ -10 +10 @@\r\n-first\r\n+last\r\n" (emacsvox-eat-test--staging-question 2 2))
          '(:wait 120) '(:speech "plan, hunk 2 of 2\nRemoved first\nAdded last\nStage this hunk?")
          '(:sent "\r\r\rn\r")))))

(ert-deftest emacsvox-eat-dialogue-automatic-and-manual ()
  "Recognising a dialogue does not turn on automatic feedback."
  (dolist (off '(output terse foreground))
    (let* ((box (emacsvox-eat-test--dialogue '(" Continue?" "" "    <Yes>    <No>") 4 7))
           (start (emacsvox-eat-test--dialogue-start box "[0] 0:bash*")))
      (emacsvox-eat-test--replay
       40 12
       (append
        (butlast start 3)
        (list (lambda ()
                (pcase off
                  ('output (setq-local emacsvox-eat--alternate-screen-output nil))
                  ('terse (setq-local emacsvox-eat-verbosity 'terse))
                  ('foreground (setq-local emacsvox-eat-autospeak nil)))))
        (last start 3)
        (list '(:speech) '(:key right) "\e[4;16H" '(:wait 120) '(:speech)
              #'emacsvox-eat-speak-active-area '(:speech "Trip\nContinue?\nNo button")
              '(:sent "\r\e[C")))))))

(defun emacsvox-eat-test--mixer (first &optional second select capture meter item)
  "Draw two mixer controls with FIRST and SECOND readings and SELECT the second.
Each reading contains the two percentages and the visible switch.
CAPTURE changes the view. METER changes independently of the controls.
Override the Item header with ITEM for a partial redraw."
  (let* ((second (or second '(60 45 "OM")))
         (labels (if capture '("Line" "Mic") '("Master" "Headphone")))
         (title (or item (nth (if select 1 0) labels)))
         (highlight (lambda (name active)
                      (concat (if active "<" " ")
                              (format "%-10s" (concat (make-string (/ (- 10 (length name)) 2) ?\s)
                                                      name))
                              (if active ">" " "))))
         (level (lambda (reading) (format "%3d<>%-3d" (nth 0 reading) (nth 1 reading))))
         (switch (lambda (reading) (concat "│" (nth 2 reading) "│"))))
    (concat
     "\e[H\e[2K┌──── AlsaMixer v1.2 ────┐"
     "\e[2;1H\e[2K│ Card: Test Mixer             F1: Help │"
     "\e[3;1H\e[2K│ Chip: Test chip │"
     "\e[4;1H\e[2K│ View: " (if capture "F3: Playback  F4:[Capture]" "F3:[Playback] F4: Capture")
     "\e[5;1H\e[2K│ Item: " title "      Esc: Exit │"
     "\e[6;1H\e[2K│ " (or meter "▒▒")
     (if capture
         (concat "\e[8;1H\e[2K\e[14GL└──┘R\e[30G └──┘ "
                 "\e[9;1H\e[2K\e[13G" (nth 2 first) "\e[29G" (nth 2 second))
       (concat "\e[8;1H\e[2K\e[15G" (funcall switch first) "\e[31G" (funcall switch second)
               "\e[9;1H\e[2K\e[15G└──┘\e[31G└──┘"))
     "\e[10;1H\e[2K\e[13G" (funcall level first) "\e[29G" (funcall level second)
     "\e[11;1H\e[2K\e[11G" (funcall highlight (car labels) (not select))
     "\e[27G" (funcall highlight (cadr labels) select)
     "\e[12;1H\e[2K└──────────────────────────┘\e[?25l")))

(defun emacsvox-eat-test--mixer-start (&optional status)
  "Start alsamixer with a direct display or outer STATUS."
  (list (lambda () (setq emacsvox-eat--alternate-screen-output (and status t)))
        (concat (when status
                  (concat "\e[?1049h\e[13;1H" (if (string-prefix-p "[" status) status
                                               (concat "\e[7m" (format "%-56s" status) "\e[m"))
                          "\e[H"))
                "host$ mix")
        '(:wait 100) (if status '(:speech) '(:speech "host$ mix"))
        '(:key ?\r) (concat (unless status "\r\n\e[?1049h")
                            (emacsvox-eat-test--mixer '(60 60 "OO")))
        '(:wait 100)
        '(:speech "Test Mixer, Playback. Master, 60 percent, unmuted")))

(ert-deftest emacsvox-eat-mixer-meter-before-volume ()
  "A meter redraw alone cannot consume the key that changes the level."
  (dolist (status '(nil "[0] 0:bash*" "0 shell"))
    (emacsvox-eat-test--replay
     56 (if status 13 12)
     (append
      (emacsvox-eat-test--mixer-start status)
      (list '(:key up) (emacsvox-eat-test--mixer '(60 60 "OO") nil nil nil "meter")
            '(:wait 120) '(:speech)
            (emacsvox-eat-test--mixer '(61 61 "OO") nil nil nil "moving")
            '(:wait 120) '(:speech "61 percent")
            '(:wait 1000) '(:speech) '(:sent "\r\e[A"))))))

(ert-deftest emacsvox-eat-mixer-value-selection-and-mute ()
  "Read only the selected slider, its final adjustment and real switch state."
  (dolist (status '(nil "[0] 0:bash*" "0 shell"))
    (ert-info ((format "Status %S" status))
      (emacsvox-eat-test--replay
       56 (if status 13 12)
       (append
        (emacsvox-eat-test--mixer-start status)
        (list '(:key up) (emacsvox-eat-test--mixer '(61 61 "OO")) '(:wait 10)
              '(:key up) (emacsvox-eat-test--mixer '(62 62 "OO")) '(:wait 100) '(:speech "62 percent")
              '(:key up) (emacsvox-eat-test--mixer '(62 62 "OO") nil nil nil "meter")
              '(:wait 100) '(:speech)
              '(:key right) (emacsvox-eat-test--mixer '(62 62 "OO") nil t)
              '(:wait 100) '(:speech "Headphone, left 60 percent, right 45 percent, left unmuted, right muted")
              (emacsvox-eat-test--mixer '(63 63 "OO") nil t)
              '(:wait 100) '(:speech) '(:key down)
              (emacsvox-eat-test--mixer '(63 63 "OO") '(59 44 "OM") t)
              '(:wait 100) '(:speech "Left 59 percent, right 44 percent")
              '(:key left) (emacsvox-eat-test--mixer '(63 63 "OO") '(59 44 "OM"))
              '(:wait 100) '(:speech "Master, 63 percent, unmuted")
              '(:key ?0) (emacsvox-eat-test--mixer '(0 0 "OO"))
              '(:wait 100) '(:speech "0 percent")
              '(:key ?m) (emacsvox-eat-test--mixer '(0 0 "MM"))
              '(:wait 100) '(:speech "Muted")
              '(:key ?m) (emacsvox-eat-test--mixer '(0 0 "OO"))
              '(:wait 100) '(:speech "Unmuted")
              '(:sent "\r\e[A\e[A\e[A\e[C\e[B\e[D0mm")))))))

(ert-deftest emacsvox-eat-mixer-view-repaint ()
  "Opening another mixer view can take longer than a single adjustment."
  (dolist (late '(nil t))
    (emacsvox-eat-test--replay
     56 12
     (append
      (emacsvox-eat-test--mixer-start)
      (list '(:key f4) (if late '(:wait 3200) '(:wait 1500)) '(:speech)
            (emacsvox-eat-test--mixer '(46 46 "CAPTURE") '(33 33 "-------") nil t)
            '(:wait 100) (if late '(:speech) '(:speech "Capture. Line, 46 percent, capture enabled")))))))

(ert-deftest emacsvox-eat-mixer-switch-only-and-mono ()
  "Never attribute an adjacent slider's value to a switch or an unpaired channel."
  (emacsvox-eat-test--replay
   56 12
   (append
    (emacsvox-eat-test--mixer-start)
    (list '(:key right)
          (string-replace " 60<>45 " "        " (emacsvox-eat-test--mixer '(60 60 "OO") nil t))
          '(:wait 100) '(:speech "Headphone, left unmuted, right muted")
          '(:key ?m)
          (string-replace " 60<>45 " "        "
                          (emacsvox-eat-test--mixer '(60 60 "OO") '(60 45 "MM") t))
          '(:wait 100) '(:speech "Muted")
          '(:key left) (string-replace " 60<>60 " "   72   " (emacsvox-eat-test--mixer '(60 60 "OO")))
          '(:wait 100) '(:speech "Master, 72 percent, unmuted")))))

(ert-deftest emacsvox-eat-mixer-return-despite-old-controls ()
  "A visible shell cursor can return below a mixer left behind by Screen."
  (emacsvox-eat-test--replay
   56 13
   (append
    (emacsvox-eat-test--mixer-start "0 shell")
    (list '(:key f10) "\e[?25h\e[12;1Hhost$ " '(:wait 100)
          (lambda () (should-not (plist-get emacsvox-eat--screen-snapshot :activity)))
          '(:speech "host$ ")))))

(ert-deftest emacsvox-eat-mixer-tall-display ()
  "Tall terminals leave unused rows between the controls and bottom border."
  (emacsvox-eat-test--replay
   56 15
   (append
    (emacsvox-eat-test--mixer-start)
    (list '(:key up) (emacsvox-eat-test--mixer '(61 61 "OO"))
          '(:wait 100) '(:speech "61 percent") '(:sent "\r\e[A")))))

(ert-deftest emacsvox-eat-mixer-view-and-capture ()
  "Name the view when it changes. Announce recording only from visible indicators."
  (emacsvox-eat-test--replay
   56 12
   (append
    (emacsvox-eat-test--mixer-start)
    (list '(:key f4) (emacsvox-eat-test--mixer '(46 46 "CAPTURE") '(33 33 "-------") nil t)
          '(:wait 100) '(:speech "Capture. Line, 46 percent, capture enabled")
          '(:key ?\s) (emacsvox-eat-test--mixer '(46 46 "-------") '(33 33 "-------") nil t)
          '(:wait 100) '(:speech "Capture disabled")
          '(:key ?\s) (emacsvox-eat-test--mixer '(46 46 "CAPTURE") '(33 33 "-------") nil t)
          '(:wait 100) '(:speech "Capture enabled")))))

(ert-deftest emacsvox-eat-mixer-interrupt-and-partial-change ()
  "Do not combine a new item with the old slider, or read a cancelled update."
  (dolist (cancel (list (lambda () (let ((this-command 'tts-stop)) (emacsvox-eat--before-command)))
                        #'emacsvox-eat-test--review-text))
    (emacsvox-eat-test--replay
     56 12
     (append
      (emacsvox-eat-test--mixer-start)
      (list '(:key right)
            (emacsvox-eat-test--mixer '(60 60 "OO") nil nil nil nil "Headphone")
            '(:wait 100) '(:speech)
            (emacsvox-eat-test--mixer '(60 60 "OO") '(40 40 "MM") t)
            '(:wait 100) '(:speech "Headphone, 40 percent, muted")
            '(:key down) cancel (emacsvox-eat-test--mixer '(60 60 "OO") '(39 39 "MM") t)
            '(:wait 100) '(:speech)
            '(:key up) (emacsvox-eat-test--mixer '(60 60 "OO") '(40 40 "MM") t)
            '(:wait 100) '(:speech "40 percent"))))))

(ert-deftest emacsvox-eat-pager-replay-hidden-status-permissions ()
  "Hiding a multiplexer status line cannot enable page reading."
  (emacsvox-eat-test--replay
   40 5
   '("\e[?1049hhost$ less notes.org" (:wait 100) (:speech)
     (:key ?\r) "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\n:" (:wait 100) (:speech)
     (:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
     (:wait 100) (:speech) (:sent "\r "))))

(ert-deftest emacsvox-eat-pager-replay-concealed-text ()
  "Only the redacted document can reach automatic speech or review."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "less notes.org" "[0] 0:bash*")
    '((:key ?\r) "\e[Hone\e[K\r\ntwo\e[8mSECRET\e[28m!\r\nthree\r\nfour\r\n:"
      (:wait 100) (:speech "one\ntwo      !\nthree\nfour") (:sent "\r"))
    (list (lambda ()
            (should-not (string-match-p "SECRET" (prin1-to-string emacsvox-eat--last-screen-diff)))
            (should-not (string-match-p "SECRET" (plist-get emacsvox-eat--screen-snapshot :text))))))))

(ert-deftest emacsvox-eat-pager-replay-resize ()
  "Restoring the old size cannot revive a page turn after resizing."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--pager-start "[0] 0:less*")
    '((:key ?\s))
    (list (lambda () (emacsvox-eat-test--alternate-resize 7)
            (emacsvox-eat-test--alternate-resize 6)))
    '("\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
      (:wait 100) (:speech) (:sent "\r ")))))

(ert-deftest emacsvox-eat-pager-replay-resume-after-resize ()
  "A matching redraw restores the pager for review and the next key only."
  (dolist (status '(nil "0 bash"))
    (let* ((height (if status 6 5))
           (caption (if status (concat "\e[5;1H" (emacsvox-eat-test--status-row status)) "")))
      (emacsvox-eat-test--replay
       40 height
       (append
        (emacsvox-eat-test--pager-start status)
        (list '(:key ?\s)
              (lambda () (emacsvox-eat-test--alternate-resize (1- height)))
              (concat caption "\e[4;1H:\e[K") '(:wait 125) '(:speech)
              'emacsvox-eat-speak-active-area '(:speech "one\ntwo\nthree")
              '(:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\n:"
              '(:wait 100) '(:speech "four")
              (lambda () (emacsvox-eat-test--alternate-resize height))
              (concat (when status (concat "\e[6;1H" (emacsvox-eat-test--status-row status)))
                      "\e[4;1Hfive\e[K\r\n:\e[K")
              '(:wait 100) '(:speech)
              '(:key ?\s) "\e[Hsix\e[K\r\nseven\e[K\r\neight\e[K\r\nnine\e[K\r\n:"
              '(:wait 100) '(:speech "six\nseven\neight\nnine") '(:sent "\r \r ")))))))

(ert-deftest emacsvox-eat-pager-replay-resize-needs-same-document ()
  "Another document or window, input and expiry all invalidate recovery."
  (dolist (failure '(document window input expired))
    (ert-info ((format "Invalidation %s" failure))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--pager-start "0 bash")
        (list (lambda () (emacsvox-eat-test--alternate-resize 5)))
        (pcase failure ('input '((:key ?q))) ('expired '((:wait 1500))))
        (list (concat "\e[5;1H" (emacsvox-eat-test--status-row (if (eq failure 'window) "1 bash" "0 bash"))
                      (when (eq failure 'document) "\e[2;1Hother\e[K")
                      "\e[4;1H:\e[K")
              '(:wait 150) '(:speech)
              '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\n:"
              '(:wait 100) '(:speech)
              (list :sent (if (eq failure 'input) "\rq " "\r "))))))))

(ert-deftest emacsvox-eat-pager-replay-top-status ()
  "An independent status refresh must not consume a pending arrow."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--pager-start "[0] 0:less* 12:00" t)
    '((:key ?\s) "\e[2;1Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
      (:wait 100) (:speech "five\nsix\nseven\neight")
      (:key down) "\e[H[0] 0:less* 12:01\e[6;2H" (:wait 120) (:speech)
      "\e[2;1Hsix\e[K\r\nseven\e[K\r\neight\e[K\r\nnine\e[K\r\n:"
      (:wait 100) (:speech "nine") (:sent "\r \e[B")))))

(ert-deftest emacsvox-eat-pager-replay-blank-edges ()
  "Two pages can share blank outer rows.  Wait for both text rows."
  (dolist (status '(nil "[0] 0:less*" "   0 bash"))
    (emacsvox-eat-test--replay
     40 (if status 6 5)
     (append
      (emacsvox-eat-test--pager-start status)
      '((:key ?\s) "\e[H\e[K\r\nfive\e[K\r\nsix\e[K\r\n\e[K\r\n:"
        (:wait 100) (:speech "\nfive\nsix\n")
        (:key ?\s) "\e[2;1Hseven\e[K\e[5;2H" (:wait 120) (:speech)
        "\e[3;1Height\e[K\e[5;2H" (:wait 100) (:speech "\nseven\neight\n")
        (:sent "\r  "))))))

(ert-deftest emacsvox-eat-pager-replay-split-page ()
  "The same redraw must produce one complete page across settling intervals."
  (dolist (delay '(10 120))
    (dolist (erase '(nil t))
      (ert-info ((format "Delay %d ms, erase prompt %s" delay erase))
        (emacsvox-eat-test--replay
         40 6
         (append
          (emacsvox-eat-test--pager-start "[0] 0:less*")
          (list '(:key ?\s)
                (if erase "\e[5;1H\e[K\e[Hfive\e[K\r\nsix\e[K"
                  "\e[Hfive\e[K\r\nsix\e[K\e[5;2H")
                (list :wait delay) '(:speech)
                (if erase "\e[3;1Hseven\e[K\r\neight\e[K\r\n:"
                  "\e[3;1Hseven\e[K\r\neight\e[K\e[5;2H")
                '(:wait 100) '(:speech "five\nsix\nseven\neight")
                '(:wait 2000) '(:speech) '(:sent "\r "))))))))

(ert-deftest emacsvox-eat-pager-replay-discard-old-window ()
  "A window switch invalidates pager recognition even at the same colon."
  (dolist (pair '(("[0] 0:less*" "[0] 0:less- 1:tool*" (:speech "Window 1, tool"))
                  ("0 bash" "1 bash" (:speech "Window 1, bash"))))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--pager-start (car pair))
      (list (concat "\e[6;1H" (emacsvox-eat-test--status-row (cadr pair)) "\e[5;2H")
            '(:wait 100) (nth 2 pair))
      '((:key ?\s) "\e[Ha\e[K\r\nb\e[K\r\nc\e[K\r\nd\e[K\r\n:"
        (:wait 100) (:speech) (:sent "\r "))))))

(ert-deftest emacsvox-eat-pager-replay-clock-and-window-change ()
  "A clock refresh leaves Enter or Space pending.  A window switch cancels it."
  (dolist (key '(?\r ?\s))
    (dolist (switch '(nil t))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--pager-start "[0] 0:less* 12:00")
        (list (list :key key)
              (if switch "\e[6;1H[0] 1:tool* 12:01\e[5;2H"
                "\e[6;1H[0] 0:less* 12:01\e[5;2H")
              '(:wait 120) (if switch '(:speech "Window 1, tool") '(:speech))
              (if (eq key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:"
                "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:")
              '(:wait 100)
              (cond (switch '(:speech)) ((eq key ?\r) '(:speech "five"))
                    (t '(:speech "five\nsix\nseven\neight")))
              (list :sent (string ?\r key))))))))

(ert-deftest emacsvox-eat-pager-replay-incomplete-page ()
  "Leave an unfinished page for review, including after a late redraw."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--pager-start "[0] 0:less*")
    '((:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\e[5;2H"
      (:wait 3000) (:speech))
    (list #'emacsvox-eat-speak-last-change)
    '((:speech "No complete page was confirmed. Last terminal text change, rows 1 through 2:\nfive\nsix")
      "\e[3;1Hseven\e[K\r\neight\e[K\e[5;2H"
      (:wait 100) (:speech) (:sent "\r "))
    (list (lambda ()
            (should (equal (seq-take (plist-get emacsvox-eat--screen-snapshot :rows) 4)
                           '("five" "six" "seven" "eight"))))))))

(ert-deftest emacsvox-eat-pager-replay-interrupt ()
  "Explicit inspection and Stop take priority over a pending page.
Pausing or leaving the terminal also discards the pending action.
The next deliberate page turn must still work."
  (dolist (interrupt '(stop review pause focus))
    (ert-info ((format "Interruption %s" interrupt))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--pager-start "0 bash")
        '((:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\e[5;2H" (:wait 100) (:speech))
        (list
         (pcase interrupt
           ('stop (lambda () (execute-kbd-macro (vconcat emacsvox-prefix (kbd "s")))))
           ('review #'emacsvox-eat-speak-current-row)
           ('pause (lambda ()
                     (let ((emacsvox-eat-autospeak nil))
                       (emacsvox-eat--check-foreground))))
           ('focus (lambda ()
                     (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                                (lambda () nil)))
                       (emacsvox-eat--check-foreground)))))
         (if (eq interrupt 'review) '(:speech "Current terminal row 5 of 6: :") '(:speech)))
        '("\e[3;1Hseven\e[K\r\neight\e[K\e[5;2H" (:wait 100) (:speech)
          (:key ?\s) "\e[Hnine\e[K\r\nten\e[K\r\neleven\e[K\r\ntwelve\e[K\r\n:"
          (:wait 100) (:speech "nine\nten\neleven\ntwelve") (:sent "\r  ")))))))

(ert-deftest emacsvox-eat-alternate-output-less-pages ()
  "Read the document once on entering less and once for each page advance."
  (let ((open "\e[Hfirst\e[K\r\nsecond\r\nthird\r\nfourth\r\n\e[7mnotes.org\e[m")
        (next "\e[Hfifth\e[K\r\nsixth\e[K\r\nseventh\r\neighth\r\n:\e[K")
        (space (lambda () (eat-self-input 1 ?\s))))
    (let ((emacsvox-eat--maximum-output-lines 2))
      (should (equal (emacsvox-eat-test--alternate-output
                      "host$ less notes.org" 'return open
                      "\e[6;1H[0] 0:less*\e[5;10H" space next
                      space "\e[Hlast\e[K\r\n~\e[K\r\n~\e[K\r\n~\e[K\r\n\e[7m(END)\e[m")
                     '("first\nsecond\nthird\nfourth"
                       "fifth\nsixth\nseventh\neighth" "last"))))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ echo less notes.org" 'return open space next))
    (should (equal (emacsvox-eat-test--alternate-output
                    "host$ less ~/org/notes.org" 'return
                    "\e[Hfirst\e[K\r\nsecond\e[5;1H/demo/org/notes.org")
                   '("first\nsecond\n\n")))
    (should (equal (emacsvox-eat-test--alternate-output
                    "\e[6;1H[0] 0:less*\e[Hfirst\e[5;1H:" space next)
                   '("fifth\nsixth\nseventh\neighth")))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ less notes.org" 'return "\e[Hleft│right\e[5;1H:"))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ less notes.org" 'return "\e[Hmenu\e[5;1HContinue? "))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ less notes.org"
                 (lambda () (setq emacsvox-eat--alternate-screen-output nil))
                 'return open space next))))

(ert-deftest emacsvox-eat-direct-less-pages ()
  "A direct less invocation has no tmux status row or switch requirement."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let (spoken)
        (unwind-protect
            (cl-letf (((symbol-function 'tts-stop) #'ignore)
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args)
                         (when (eq (plist-get args :module) 'eat)
                           (push text spoken)))))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (eat-semi-char-mode)
              (eat-term-resize eat-terminal 40 5)
              (emacsvox-eat-test--deliver-queued-output "user@host:~$ less org/notes.org ")
              (setq spoken nil)
              (eat-self-input 1 ?\r)
              (emacsvox-eat-test--deliver-queued-output
               "\r\n\e[?1049h\e[Hone\r\ntwo\r\nthree\r\nfour\r\n\e[7morg/notes.org\e[m")
              (eat-self-input 1 ?\s)
              (emacsvox-eat-test--deliver-queued-output
               "\e[H\e[Jfive\r\nsix\r\nseven\r\neight\r\n:")
              (eat-self-input 1 ?\s)
              (emacsvox-eat-test--deliver-queued-output
               "\e[H\e[Jnine\r\n~\r\n~\r\n~\r\n\e[7m(END)\e[m")
              (should (equal (nreverse spoken)
                             '("one\ntwo\nthree\nfour" "five\nsix\nseven\neight" "nine"))))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-alternate-output-distinguishes-questions-from-the-shell ()
  "Answering a repeated question must not announce that the shell is ready."
  (dolist (question '("Amount> " "Price$ " "> "))
    (should-not (emacsvox-eat-test--alternate-output
                 (concat "host$ ask\r\n" question "12") 'return
                 (concat "\r\n" question))))
  (should (equal (emacsvox-eat-test--alternate-output
                  "100% complete\r\nAmount> 12\r\nhost$ echo done"
                  'return "\r\ndone\r\nhost$ ")
                 '("done" "host$ ")))
  (dolist (prompt '("host$ " "device> " "user@host:~/new$ "))
    (let ((history (if (string-prefix-p "user@" prompt)
                       "user@host:~$ cd new\r\n"
                     (concat prompt "ask\r\nAmount> 12\r\n"))))
      (should (equal (emacsvox-eat-test--alternate-output
                      (concat history prompt "echo done") 'return
                      (concat "\r\ndone\r\n" prompt))
                     (list "done" prompt))))))

(ert-deftest emacsvox-eat-alternate-output-respects-prompt-and-output-preferences ()
  "Use the ordinary foreground speech, prompt and verbosity controls."
  (let ((reply "\r\nhello\r\n$ "))
    (should (equal (emacsvox-eat-test--alternate-output
                    "$ echo hello" (lambda () (setq emacsvox-eat-prompt-feedback 'text))
                    'return reply)
                   '("hello" "$ ")))
    (should (equal (emacsvox-eat-test--alternate-output
                    "$ echo hello" (lambda () (setq emacsvox-eat-prompt-feedback 'silent))
                    'return reply)
                   '("hello")))
    (should (equal (emacsvox-eat-test--alternate-output
                    "$ echo hello" (lambda () (setq emacsvox-eat-verbosity 'terse))
                    'return reply)
                   '("$ ")))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ echo hello" (lambda () (setq emacsvox-eat-autospeak nil))
                 'return reply))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ echo hello" (lambda () (setq emacsvox-eat--alternate-screen-output nil))
                 'return reply))))

(ert-deftest emacsvox-eat-alternate-output-follows-one-scrolling-shell ()
  "A scrolled command still separates fresh results from visible history."
  (let ((before "one\r\ntwo\r\nthree\r\nfour\r\n$ echo fresh"))
    (should (equal (emacsvox-eat-test--alternate-output
                    before 'return "\e[Hthree\r\nfour\e[K\r\n$ echo fresh\r\nfresh\e[K\r\n$ \e[K")
                   '("fresh" "$ ")))
    (should-not (emacsvox-eat-test--alternate-output
                 before 'return "\e[Helsewhere\r\nfour\r\n$ echo fresh\r\nwrong\r\n$ \e[K"))
    (should (equal (emacsvox-eat-test--alternate-output
                    "one\r\ntwo\r\nthree\r\nfour\r\n$ " 'return
                    "\e[Htwo\r\nthree\r\nfour\e[K\r\n$ \e[K\r\n$ ")
                   '("$ ")))))

(ert-deftest emacsvox-eat-alternate-output-excludes-repainted-and-private-rows ()
  "Ignore other panes, overwritten rows, concealed cells and password echoes."
  (should-not (emacsvox-eat-test--alternate-output
               "$ run     │right" 'return "\r\nanswer    │private\r\n$         │right\e[3;3H"))
  (should-not (emacsvox-eat-test--alternate-output
               "left│$ run" 'return "\r\nprivate│answer\r\nleft│$ "))
  (should-not (emacsvox-eat-test--alternate-output
               "\e[2;1Hold value\e[H$ run" 'return "\r\nnew value\r\n$ "))
  (should-not (emacsvox-eat-test--alternate-output
               "$ run" 'return "\e[?25l\r\nhidden cursor\r\n$ "))
  (should (equal (emacsvox-eat-test--alternate-output
                  "$ run" 'return "\r\nshown\e[8msecret\e[28m!\r\n$ ")
                 '("shown      !" "$ ")))
  (should (equal
           (emacsvox-eat-test--alternate-output
            "$ run" 'return
            (lambda ()
              (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) "sample")))
                (call-interactively #'eat-send-password)))
            "\r\nsample\r\n$ ")
           '("Secure terminal input sent"))))

(ert-deftest emacsvox-eat-alternate-output-cancels-stale-submissions ()
  "A new key, focus change, resize, profile switch or restart cancels the reply."
  (dolist (cancel
           (list (lambda () (eat-self-input 1 ?x))
                 (lambda () (eat-term-send-string-as-yank eat-terminal "next"))
                 (lambda () (let ((emacsvox-eat-autospeak nil))
                              (emacsvox-eat--check-foreground)))
                 (lambda () (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                                      (lambda () nil)))
                              (emacsvox-eat--check-foreground)))
                 (lambda () (eat-term-resize eat-terminal 50 6))
                 (lambda () (emacsvox-eat--set-application-profile 'vim)
                   (emacsvox-eat--set-application-profile 'terminal))))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ run" 'return cancel "\r\nlate\r\n$ ")))
  (emacsvox-eat-test--alternate-output
   "$ run" 'return
   (lambda ()
     (should (emacsvox-eat-toggle-alternate-screen-output 1))
     (should-not (emacsvox-eat-toggle-alternate-screen-output 0))
     (should-not emacsvox-eat--alternate-submission)
     (should (emacsvox-eat-toggle-alternate-screen-output))
     (emacsvox-eat--advance-generation)
     (should (eq emacsvox-eat--alternate-screen-output 'automatic)))))

(defun emacsvox-eat-test--alternate-resize (height &optional width)
  "Report a resize to HEIGHT and optional WIDTH before the next reply."
  (let ((window-adjust-process-window-size-function
         (lambda (_process _windows) (cons (or width 40) height))))
    (eat--adjust-process-window-size nil (list (selected-window)))))

(ert-deftest emacsvox-eat-direct-shell-clear-across-height-change ()
  "Another window can shrink the terminal while clear is answering."
  (dolist (resize '(after-newline after-prompt width))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "clear" nil)
      (list '(:key ?\r) "\r\n" '(:wait 100) '(:speech)
            (lambda ()
              (when (eq resize 'after-newline)
                (emacsvox-eat-test--alternate-resize 5)))
            "\e[H\e[2Jhost$ " '(:wait 20) '(:speech)
            (lambda ()
              (unless (eq resize 'after-newline)
                (emacsvox-eat-test--alternate-resize 5 (if (eq resize 'width) 41 40))))
            '(:wait 110) (if (eq resize 'width) '(:speech) '(:speech "host$ "))
            '(:sent "\r"))))))

(ert-deftest emacsvox-eat-alternate-output-matches-replies-after-height-changes ()
  "An extra window can change the height between Return and a verified reply."
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ " 'return
                  (lambda () (emacsvox-eat-test--alternate-resize 5))
                  "\e[2;1Hhost$ ")
                 '("host$ ")))
  (should (equal (emacsvox-eat-test--alternate-output
                  "earlier\r\nhost$ echo result" 'return
                  (lambda () (emacsvox-eat-test--alternate-resize 8))
                  "\e[3;1Hresult\r\nhost$ ")
                 '("result" "host$ ")))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ run" 'return "\r\nfirst"
                  (lambda () (emacsvox-eat-test--alternate-resize 8)
                    (emacsvox-eat-test--alternate-resize 6)
                    (emacsvox-eat-test--finish-screen-burst))
                  "\e[H\e[2Jhost$ run\r\nfirst\r\nsecond\r\nhost$ ")
                 '("first\nsecond" "host$ "))))

(ert-deftest emacsvox-eat-alternate-output-rejects-uncertain-resizes ()
  "Width changes, replaced rows and scrolling must still cancel the reply."
  (dolist (reply '("\e[Hchanged\e[3;1Hresult\r\nhost$ "
                   "\e[2;1Hhost$ different\e[3;1Hresult\r\nhost$ "
                   "\e[2;1Hhost$ run more\e[3;1Hresult\r\nhost$ "
                   "\e[3;1Hresult\r\nnew$ "))
    (should-not (emacsvox-eat-test--alternate-output
                 "earlier\r\nhost$ run" 'return
                 (lambda () (emacsvox-eat-test--alternate-resize 7))
                 reply)))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ run" 'return
               (lambda () (emacsvox-eat-test--alternate-resize 7 50))
               "\r\nresult\r\nhost$ "))
  ;; Restoring the original height must not make a scroll look safe.
  (should-not (emacsvox-eat-test--alternate-output
               "one\r\ntwo\r\nthree\r\nfour\r\n$ echo fresh" 'return
               (lambda () (emacsvox-eat-test--alternate-resize 8)
                 (emacsvox-eat-test--alternate-resize 6))
               "\e[Hthree\r\nfour\e[K\r\n$ echo fresh\r\nfresh\e[K\r\n$ \e[K")))

(ert-deftest emacsvox-eat-alternate-output-keeps-duplicates-and-bounds-long-replies ()
  "Use the usual output limit and keep identical lines in the reply."
  (should (equal (emacsvox-eat-test--alternate-output
                  "desk$ run" 'return "\r\nsame\r\nsame\r\ndesk$ ")
                 '("same\nsame" "desk$ ")))
  (let ((emacsvox-eat--maximum-output-lines 1))
    (should (equal (emacsvox-eat-test--alternate-output
                    "$ run" 'return "\r\nfirst\r\nsecond\r\nthird\r\n$ ")
                   '("first\n2 additional lines not spoken" "$ ")))))

(ert-deftest emacsvox-eat-alternate-output-does-not-speak-continued-input ()
  "A late multiline echo or two submissions can include another input row."
  (let ((draft "echo start\necho more")
        (reply "echo start\r\necho more\r\nresult\r\n$ "))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ " (lambda () (eat-term-send-string-as-yank eat-terminal draft))
                 'return reply))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ " (lambda ()
                        (eat-line-mode)
                        (goto-char (point-max))
                        (insert draft)
                        (eat-line-send-input))
                 reply)))
  (should-not (emacsvox-eat-test--alternate-output
               "$ " 'return 'return "first\r\none\r\n$ second\r\ntwo\r\n$ ")))

(ert-deftest emacsvox-eat-alternate-output-waits-for-the-whole-prompt ()
  "A split redraw can pause at the prompt sign before the final space."
  (should (equal (emacsvox-eat-test--alternate-output
                  "$ run" (lambda () (setq emacsvox-eat-prompt-feedback 'text))
                  'return "\r\nresult\r\n$" " ")
                 '("result" "$ "))))

(ert-deftest emacsvox-eat-alternate-output-line-return-at-empty-live-prompt ()
  "Submit exactly one newline at a live shell prompt before the status row."
  (pcase-dolist (`(,before ,prompt)
                 '(("\e[6;1H[demo] 0:bash*\e[H" "host$ ")
                   ("\e[6;1H[demo] 0:tmux*\e[H" "host$ ")
                   ("\e[6;1H[demo] 0:bash*\e[HWelcome\r\n\r\n" "demo@host:~$ ")
                   ("host$ echo earlier\r\nearlier\r\n" "host$ ")))
    (let (sent)
      (should
       (equal
        (emacsvox-eat-test--alternate-output
         (concat before prompt)
         (lambda ()
           (eat-line-mode)
           (eat-term-set-parameter eat-terminal 'input-function
                                   (lambda (_ text) (push text sent)))
           (should (= (point) (eat-term-display-cursor eat-terminal)))
           (should (< (point) (eat-term-end eat-terminal)))
           (execute-kbd-macro (kbd "RET")))
         (concat "\r\n" prompt))
        (list prompt)))
      (should (equal sent '("\n"))))))

(ert-deftest emacsvox-eat-alternate-output-line-return-leaves-review-and-drafts-alone ()
  "Do not send input from a review position or an uncertain terminal."
  (dolist (case '(off automatic review draft hidden foreign command protected prefix
                      programmatic uncertain question continuation repeated
                      banner-question first-question other-content
                      repeated-question repeated-price after-ssh interpreter))
    (let (sent)
      (emacsvox-eat-test--alternate-output
       (concat "\e[6;1H[demo] 0:bash*\e[Hhost$ echo earlier\r\nearlier\r\n"
               (pcase case
                 ('hidden "\e[?25lhost$ ")
                 ('uncertain "\e[6;1H[demo] 0:editor*\e[3;1Hchoice> ")
                 ;; A Bash builtin leaves the tmux status bar saying bash.
                 ('question "Amount> ")
                 ('continuation "> ")
                 ('banner-question "\e[HWelcome\e[K\r\n\e[K\r\nAmount> ")
                 ('repeated "> next\r\n> ")
                 ('repeated-question "Amount> 12\r\nAmount> ")
                 ('repeated-price "Price$ 12\r\nPrice$ ")
                 ('interpreter "\e[H\e[Klab=> select 1;\r\n\e[K1\r\n\e[Klab=> ")
                 ('after-ssh "host$ ssh demo\r\nremote$ echo ok\r\nremote$ ")
                 ('first-question "\e[H\e[KAmount> \e[2;1H\e[K\e[1;9H")
                 ('other-content "\e[H\e[Khost# \e[1;7H")
                 ('foreign "Confirm? ")
                 ('command "host$ echo $ ")
                 (_ "host$ ")))
       (lambda ()
         (eat-line-mode)
         (eat-term-set-parameter eat-terminal 'input-function
                                 (lambda (_ text) (push text sent)))
         (pcase case
           ('off (setq emacsvox-eat--alternate-screen-output nil))
           ('automatic (setq emacsvox-eat--alternate-screen-output 'automatic))
           ('interpreter (emacsvox-eat--refine-view :reader-field '(:kind repl :prefix "lab=> ")))
           ('review (goto-char (point-min)))
           ('draft (save-excursion (goto-char (point-max)) (insert "draft")))
           ('protected (setq emacsvox-eat--output-skip-row-p 'protected)))
         (let ((start (point)))
           (condition-case nil
               (pcase case
                 ('prefix (execute-kbd-macro (kbd "C-u RET")))
                 ('programmatic (eat-line-send-input))
                 (_ (execute-kbd-macro (kbd "RET"))))
             (text-read-only nil))
           (should (= (point) start)))
         (when (eq case 'draft)
           (should (equal (emacsvox-eat--line-input-content) "draft")))))
      (should-not sent))))

(ert-deftest emacsvox-eat-raw-input-feedback-requires-safe-main-screen ()
  "Raw key feedback requires selected live-follow, main, and nonsecure state."
  (with-temp-buffer
    (let ((eat-terminal 'terminal)
          selected-p live-p alternate-p following-p)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () selected-p))
                ((symbol-function 'eat-term-live-p)
                 (lambda (_terminal) live-p))
                ((symbol-function 'eat-term-in-alternative-display-p)
                 (lambda (_terminal) alternate-p))
                ((symbol-function 'emacsvox-eat--following-live-p)
                 (lambda () following-p)))
        (setq selected-p t live-p t alternate-p nil following-p t)
        (should (emacsvox-eat--raw-input-feedback-eligible-p))
        (setq emacsvox-eat--secure-input-active-p t)
        (should-not (emacsvox-eat--raw-input-feedback-eligible-p))
        (setq emacsvox-eat--secure-input-active-p nil selected-p nil)
        (should-not (emacsvox-eat--raw-input-feedback-eligible-p))
        (setq selected-p t live-p nil)
        (should-not (emacsvox-eat--raw-input-feedback-eligible-p))
        (setq live-p t alternate-p t)
        (should-not (emacsvox-eat--raw-input-feedback-eligible-p))
        (setq alternate-p nil following-p nil)
        (should-not (emacsvox-eat--raw-input-feedback-eligible-p))
        (setq eat-terminal nil following-p t)
        (should-not (emacsvox-eat--raw-input-feedback-eligible-p))))))

(ert-deftest emacsvox-eat-ineligible-raw-input-stays-silent ()
  "Alternate, background, scrollback, and protected raw input is app-owned."
  (let (transported)
    (cl-letf (((symbol-function 'emacsvox-eat--raw-input-feedback-eligible-p)
               (lambda () nil))
              ((symbol-function 'emacsvox-eat--capture-screen)
               (lambda () (ert-fail "ineligible input captured the screen")))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (ert-fail "ineligible input spoke")))
              ((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest _) (ert-fail "ineligible input cued"))))
      (dolist (event '(return backspace delete))
        (emacsvox--advice-eat-self-input-around
         (lambda (count delivered-event)
           (push (list count delivered-event) transported))
         1 event)))
    (should
     (equal
      (nreverse transported)
      '((1 return) (1 backspace) (1 delete))))))

(ert-deftest emacsvox-eat-deletion-arms-only-after-successful-transport ()
  "Deletion observation is silent until transport and cancels on failure."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 4)
          transported)
      (cl-letf (((symbol-function 'emacsvox-eat--raw-input-feedback-eligible-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-eat--capture-screen)
                 (lambda () (emacsvox-eat-test--screen "$ abc" 30 4)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (ert-fail "transport spoke early")))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest _) (ert-fail "transport cued early"))))
        (should
         (eq
          (emacsvox--advice-eat-self-input-around
           (lambda (count event)
             (should emacsvox-eat--deletion-intent)
             (should-not
              (plist-get emacsvox-eat--deletion-intent :transported))
             (setq transported (list count event))
             'sent)
           1 'backspace)
          'sent))
      (should (equal transported '(1 backspace)))
      (should (plist-get emacsvox-eat--deletion-intent :transported))
      (should (timerp emacsvox-eat--deletion-timer))
      (emacsvox-eat--cancel-deletion)
      (cl-letf (((symbol-function 'emacsvox-eat--raw-input-feedback-eligible-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-eat--capture-screen)
                 (lambda () (emacsvox-eat-test--screen "$ abc" 30 4))))
        (should-error
         (emacsvox--advice-eat-self-input-around
          (lambda (&rest _) (error "transport failed"))
          1 'delete)))
      (should-not emacsvox-eat--deletion-intent)
      (should-not emacsvox-eat--deletion-timer)))))

(ert-deftest emacsvox-eat-observed-deletion-fails-closed ()
  "No echo, unrelated row changes, and concealed cells are never guessed."
  (let* ((old
          '(:generation 2 :text "$ x" :rows ("$ x") :styles nil
            :cursor-offset 3 :cursor-row 0 :cursor-column 3
            :alternate-screen nil))
         (intent (list :action 'backspace :count 1 :screen old)))
    (should-not (emacsvox-eat--observed-deleted-text intent old))
    (should-not
     (emacsvox-eat--observed-deleted-text
      intent
      '(:generation 2 :text "changed\n$  " :rows ("changed" "$  ")
        :styles nil :cursor-offset 11 :cursor-row 1 :cursor-column 2
        :alternate-screen nil)))
    (setf (plist-get old :styles) '((2 3 (:traits (concealed)))))
    (should-not
     (emacsvox-eat--observed-deleted-text
      intent
      '(:generation 2 :text "$  " :rows ("$  ") :styles nil
        :cursor-offset 2 :cursor-row 0 :cursor-column 2
        :alternate-screen nil)))))

(ert-deftest emacsvox-eat-delete-before-repeated-characters ()
  "Anchor a forward removal at the cursor even when the next cell matches."
  (dolist (case '(("$ book" "$ bok" 3 "o")
                  ("$ aabb" "$ abb " 2 "a")
                  ("$ two  spaces" "$ two spaces" 5 " ")
                  ("$ 本本a" "$ 本a" 2 "本")
                  ("$ book" "$ bot" 3 nil)
                  ("$ book" "$ bok" 2 nil)
                  ("$  x" "$ x" 2 nil concealed)))
    (pcase-let* ((`(,before ,after ,cursor ,expected . ,concealed) case)
                 (old (emacsvox-eat-test--screen before))
                 (new (emacsvox-eat-test--screen after)))
      (dolist (screen (list old new))
        (setf (plist-get screen :cursor-offset) cursor
              (plist-get screen :cursor-column) cursor))
      (when concealed
        (setf (plist-get old :styles) '((2 3 (:traits (concealed))))))
      (should (equal (emacsvox-eat--observed-deleted-text
                      (list :action 'delete :count 1 :screen old) new)
                     expected)))))

(ert-deftest emacsvox-eat-observed-forward-kills-speak-only-removed-text ()
  "Observed M-d and C-k edits return their exact same-row removals."
  (let ((old
         '(:generation 2 :text "$ echo alpha beta "
           :rows ("$ echo alpha beta ") :styles nil
           :cursor-offset 13 :cursor-row 0 :cursor-column 13
           :alternate-screen nil)))
    (should
     (equal
      (emacsvox-eat--observed-deleted-text
       (list :action 'kill :count 1 :screen old)
       '(:generation 2 :text "$ echo alpha  " :rows ("$ echo alpha  ")
         :styles nil :cursor-offset 13 :cursor-row 0 :cursor-column 13
         :alternate-screen nil))
      "beta"))
    (setf (plist-get old :cursor-offset) 7
          (plist-get old :cursor-column) 7)
    (should
     (equal
      (emacsvox-eat--observed-deleted-text
       (list :action 'kill :count 1 :screen old)
       '(:generation 2 :text "$ echo " :rows ("$ echo ") :styles nil
         :cursor-offset 7 :cursor-row 0 :cursor-column 7
         :alternate-screen nil))
      "alpha beta"))))

(ert-deftest emacsvox-eat-repeated-backspace-names-rendered-order ()
  "A repeated Backspace names bounded characters in deletion order."
  (should
   (equal
    (emacsvox-eat--deleted-text-content
     "aBc" '(:action backspace :count 3))
    "c B a")))

(ert-deftest emacsvox-eat-real-backspace-speaks-rendered-deletion ()
  "Real EAT Backspace speaks the deleted cell after its rendered update."
  (let ((buffer (generate-new-buffer " *emacsvox-eat-backspace*"))
        terminal sent submissions action-submissions feedback)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (eat-mode)
          (setq terminal (eat-term-make buffer (point-min))
                eat-terminal terminal)
          (eat-term-set-parameter
           terminal 'input-function
           (lambda (_terminal text) (push text sent)))
          (let ((inhibit-read-only t))
            (eat-term-process-output terminal "$ abA")
            (eat-term-redisplay terminal))
          (goto-char (eat-term-display-cursor terminal))
          (set-window-point (selected-window) (point))
          (setq emacsvox-eat--screen-snapshot
                (emacsvox-eat--capture-screen))
          (cl-letf
              (((symbol-function 'emacsvox-speak-edit-operation)
                (lambda (operation) (push operation feedback)))
               ((symbol-function 'tts-letter)
                (lambda (letter) (push letter feedback)))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push (list content arguments) submissions)))
               ((symbol-function 'emacsvox-aural-submit-actions)
                (lambda (&rest arguments)
                  (push arguments action-submissions))))
            (eat-self-input 1 'return)
            (should (equal sent '("\r")))
            (should-not submissions)
            (setq sent nil)
            (eat-self-input 1 'backspace)
            (should (equal sent '("\177")))
            (should-not submissions)
            (should-not feedback)
            (should
             (plist-get emacsvox-eat--deletion-intent :transported))
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\b \b")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst))
          (should-not action-submissions)
          (should-not emacsvox-eat--deletion-intent)
          (should-not emacsvox-eat--deletion-timer)
          (should-not submissions)
          (should (equal (nreverse feedback) '(deletion "A"))))
      (with-current-buffer buffer
        (emacsvox-eat--cancel-quiescence)
        (emacsvox-eat--cancel-deletion))
      (when (and terminal (eat-term-live-p terminal))
        (let ((inhibit-read-only t)) (eat-term-delete terminal)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun emacsvox-eat-test--shell-edit (input key response &optional quote)
  "Send KEY through EAT after INPUT and return transport and RESPONSE feedback.
With QUOTE, use the semi-character quoted input command."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let (sent feedback)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char feedback)))
                      ((symbol-function 'emacsvox-speak-edit-operation)
                       (lambda (operation) (push operation feedback)))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest _) (push 'cue feedback)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args)
                         (when-let* ((op (plist-get (plist-get args :facts) :edit-operation)))
                           (push op feedback))
                         (push text feedback))))
              (eat-term-set-parameter eat-terminal 'input-function
                                      (lambda (_term bytes) (push bytes sent)))
              (if quote (eat-semi-char-mode) (eat-char-mode))
              (eat-term-resize eat-terminal 80 6)
              (eat-term-process-output eat-terminal input)
              (eat-term-redisplay eat-terminal)
              (goto-char (eat-term-display-cursor eat-terminal))
              (setq emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen)
                    feedback nil)
              (if quote
                  (progn
                    (should (eq (key-binding (kbd "C-u")) 'universal-argument))
                    (should (eq (key-binding (kbd "C-q")) 'eat-quoted-input))
                    (cl-letf (((symbol-function 'read-event) (lambda (&rest _) key)))
                      (call-interactively #'eat-quoted-input)))
                (should (eq (key-binding (vector key)) 'eat-self-input))
                (eat-self-input 1 key))
              (should-not feedback)
              (when response
                (emacsvox-eat-test--deliver-queued-output response))
              (emacsvox-eat--expire-deletion
               (current-buffer) emacsvox-eat--generation emacsvox-eat--deletion-serial)
              (list (apply #'concat (nreverse sent)) (nreverse feedback)))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-shell-edit-confirms-visible-removals ()
  "Use rendered removals for shell editing, preserving EAT transport."
  (dolist (key '(?\C-w ?\M-\d M-backspace))
    (should (equal (emacsvox-eat-test--shell-edit
                    "$ two words" key "\e[5D\e[K")
                   (list (if (eq key ?\C-w) "\C-w" "\e\177") '(deletion "words")))))
  (dolist (quote '(nil t))
    (should (equal (emacsvox-eat-test--shell-edit
                    "$ left right\e[5D" ?\C-u "\e[5D\e[5P" quote)
                   '("\C-u" (deletion "left ")))))
  (should (equal (emacsvox-eat-test--shell-edit "$ book\e[3D" ?\C-d "\e[P")
                 '("\C-d" (deletion ?o)))))

(ert-deftest emacsvox-eat-deletions-include-the-last-cell-before-wrap ()
  "At the right edge EAT can leave the visual cursor on the erased cell."
  (let ((prefix (make-string 76 ?x)))
    (dolist (erase '("\b \b" "\b\e[K"))
      (should (equal (cadr (emacsvox-eat-test--shell-edit
                            (concat prefix " las") 'backspace erase))
                     '(deletion ?s))))
    (should (equal (cadr (emacsvox-eat-test--shell-edit
                          (concat prefix " las") ?\C-w "\r\e[77C\e[K"))
                   '(deletion "las")))
    (should (equal (cadr (emacsvox-eat-test--shell-edit
                          (concat prefix "  界") 'backspace "\r\e[78C\e[K"))
                   '(deletion ?界)))
    (should (equal (cadr (emacsvox-eat-test--shell-edit
                          (concat prefix " la\e[8ms\e[m") 'backspace "\b\e[K"))
                   '(cue)))))

(ert-deftest emacsvox-eat-deletions-cross-confirmed-wraps-only ()
  "Bash can park the cursor on a continuation row just after the last cell."
  (let ((prefix (concat (make-string 77 ?x) " "))
        (erase "\r\e[K\e[A\e[78C\e[K"))
    (should (equal (cadr (emacsvox-eat-test--shell-edit
                          (concat prefix "la \r") 'backspace "\r\e[K\e[A\e[79C\e[K"))
                   '(deletion ?a)))
    (dolist (key '(?\C-w ?\M-\d))
      (should (equal (cadr (emacsvox-eat-test--shell-edit (concat prefix "last") key erase))
                     '(deletion "last"))))
    ;; A full row followed by a real newline can look identical.
    (dolist (text '("la\r\nst" "l\e[8ma\e[mst" "la\e[8ms\e[mt"))
      (should-not (cadr (emacsvox-eat-test--shell-edit
                         (concat prefix text) ?\C-w erase))))
    (should-not (cadr (emacsvox-eat-test--shell-edit
                       (concat prefix "last") ?\C-w (concat erase "\e[HX\e[1;79H"))))))

(ert-deftest emacsvox-eat-shell-edit-needs-proof-of-deletion ()
  "No deletion cue on silence or EOF.  An unrelated reply remains audible."
  (dolist (key '(?\C-w ?\C-u ?\C-d ?\M-\d M-backspace))
    (should-not (cadr (emacsvox-eat-test--shell-edit "$ " key nil))))
  (should (equal (cadr (emacsvox-eat-test--shell-edit "$ " ?\C-d "\r\nfinished\r\n"))
                 '("finished")))
  (should-not (cadr (emacsvox-eat-test--shell-edit
                     "$ \e[8mhidden\e[0m" ?\C-w "\e[6D\e[K"))))

(ert-deftest emacsvox-eat-real-delete-speaks-rendered-deletion ()
  "Real EAT Delete speaks the cell removed at the rendered cursor."
  (let ((buffer (generate-new-buffer " *emacsvox-eat-delete*"))
        terminal sent submissions action-submissions feedback)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (eat-mode)
          (setq terminal (eat-term-make buffer (point-min))
                eat-terminal terminal)
          (eat-term-set-parameter
           terminal 'input-function
           (lambda (_terminal text) (push text sent)))
          (let ((inhibit-read-only t))
            (eat-term-process-output terminal "$ abc\e[2D")
            (eat-term-redisplay terminal))
          (goto-char (eat-term-display-cursor terminal))
          (set-window-point (selected-window) (point))
          (setq emacsvox-eat--screen-snapshot
                (emacsvox-eat--capture-screen))
          (cl-letf
              (((symbol-function 'emacsvox-speak-edit-operation)
                (lambda (operation) (push operation feedback)))
               ((symbol-function 'tts-letter)
                (lambda (letter) (push letter feedback)))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push (list content arguments) submissions)))
               ((symbol-function 'emacsvox-aural-submit-actions)
                (lambda (&rest arguments)
                  (push arguments action-submissions))))
            (eat-self-input 1 'delete)
            (should (equal sent '("\e[3~")))
            (should-not submissions)
            (should-not feedback)
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\e[P")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst))
          (should-not action-submissions)
          (should-not emacsvox-eat--deletion-intent)
          (should-not submissions)
          (should (equal (nreverse feedback) '(deletion "b"))))
      (with-current-buffer buffer
        (emacsvox-eat--cancel-quiescence)
        (emacsvox-eat--cancel-deletion))
      (when (and terminal (eat-term-live-p terminal))
        (let ((inhibit-read-only t)) (eat-term-delete terminal)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-tab-detection-accepts-raw-and-symbolic-events ()
  "Control-character normalization does not disguise a raw Tab as `i'."
  (should (emacsvox-eat--tab-event-p 9))
  (should (emacsvox-eat--tab-event-p 'tab))
  (should-not (emacsvox-eat--tab-event-p ?i)))

(ert-deftest emacsvox-eat-navigation-events-have-content-free-directions ()
  "Terminal navigation keys normalize without retaining typed content."
  (dolist
      (case
       '((up . up) (prior . up) (16 . up)
         (down . down) (next . down) (14 . down)
         (left . left) (home . left) (2 . left)
         (right . right) (end . right) (6 . right)
         (9 . forward) (tab . forward)
         (backtab . backward) (iso-lefttab . backward)))
    (should
     (eq (emacsvox-eat--navigation-direction (car case)) (cdr case))))
  (dolist
      (case
       `((,(aref (kbd "M-b") 0) backward word)
         (,(aref (kbd "M-f") 0) forward word)
         (,(aref (kbd "M-<left>") 0) backward word)
         (,(aref (kbd "C-<right>") 0) forward word)))
    (should (eq (emacsvox-eat--navigation-direction (car case)) (cadr case)))
    (should (eq (emacsvox-eat--navigation-unit (car case)) (caddr case))))
  (should-not (emacsvox-eat--navigation-direction ?j))
  (should-not (emacsvox-eat--navigation-direction 'return)))

(ert-deftest emacsvox-eat-navigation-parses-fresh-key-symbols ()
  "Navigation works before Emacs has cached a symbolic event's modifiers."
  (dolist (case '(("up" up nil) ("tab" forward nil)
                  ("backtab" backward nil) ("iso-lefttab" backward nil)
                  ("M-left" backward word) ("C-right" forward word)))
    (ert-info ((car case))
      ;; Uninterned symbols have no event parsing cache, even in GUI builds.
      (should (eq (emacsvox-eat--navigation-direction (make-symbol (car case)))
                  (cadr case)))
      (should (eq (emacsvox-eat--navigation-unit (make-symbol (car case)))
                  (caddr case))))))

(ert-deftest emacsvox-eat-meta-word-navigation-speaks-rendered-span ()
  "Meta-word motion is navigation and speaks its exact rendered span."
  (let* ((snapshot
          '(:generation 1 :text "$ git status" :rows ("$ git status")
            :cursor-offset 6 :cursor-row 0 :cursor-column 6
            :alternate-screen nil))
         (backward
          '(:cursor-moved t :old-rows ("$ git status")
            :navigation
            (:generation 1 :direction backward :unit word
             :cursor-offset 12 :cursor-row 0 :cursor-column 12))))
    (should
     (equal
      (emacsvox-eat--main-screen-navigation-text backward snapshot)
      "status"))
    (setf (plist-get snapshot :cursor-offset) 12
          (plist-get snapshot :cursor-column) 12
          (plist-get (plist-get backward :navigation) :direction) 'forward
          (plist-get (plist-get backward :navigation) :cursor-offset) 6
          (plist-get (plist-get backward :navigation) :cursor-column) 6)
    (should
     (equal
      (emacsvox-eat--main-screen-navigation-text backward snapshot)
      "status"))))

(ert-deftest emacsvox-eat-navigation-distinguishes-the-last-cell-from-row-end ()
  "The logical cursor can move while EAT keeps it on the last visible cell."
  (let ((prefix (concat (make-string 76 ?x) " ")))
    (dolist (case '(("las" ?\M-b "\e[1;78H" "las")
                    ("las\e[1;78H" ?\M-f "las" "las")
                    ("las" left "\b" "s")
                    ("las\b" right "s" "End of terminal row")
                    ("las\b" right "\e[C" nil)
                    ("a界" ?\M-b "\e[1;78H" "a界")))
      (pcase-let ((`(,row ,key ,response ,speech) case))
        (ert-info ((format "%S" case))
          (should (equal (cadr (emacsvox-eat-test--shell-edit
                                (concat prefix row) key response))
                         (and speech (list speech)))))))))

(ert-deftest emacsvox-eat-word-navigation-joins-only-soft-wraps ()
  "Word movement should cross a visual wrap without splitting the word."
  (let ((prefix (concat (make-string 75 ?x) "界 ")))
    (dolist (case '(("last" "last") ("la\r\nst" "la\nst")
                    ("l\e[8ma\e[mst" "l st")))
      (let ((input (concat prefix (car case)))
            (expected (list (cadr case))))
        (should (equal (cadr (emacsvox-eat-test--shell-edit
                              input ?\M-b "\e[1;79H"))
                       expected))
        (should (equal (cadr (emacsvox-eat-test--shell-edit
                              (concat input "\e[1;79H") ?\M-f "\e[2;3H"))
                       expected))))))

(ert-deftest emacsvox-eat-meta-word-input-bypasses-legacy-line-speech ()
  "Meta-word keys record navigation instead of legacy character input."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 3)
          (emacsvox-eat--screen-snapshot
           '(:generation 3 :text "$ git status" :rows ("$ git status")
             :cursor-offset 12 :cursor-row 0 :cursor-column 12
             :alternate-screen nil)))
      (emacsvox--advice-eat-self-input-before 1 (aref (kbd "M-b") 0))
      (should-not emacsvox-eat--recent-input)
      (should
       (equal
        (plist-get emacsvox-eat--recent-navigation-intent :direction)
        'backward))
      (should
       (eq (plist-get emacsvox-eat--recent-navigation-intent :unit) 'word)))))

(ert-deftest emacsvox-eat-main-screen-navigation-requires-rendered-change ()
  "Main-screen arrows report only a compatible rendered destination."
  (let* ((snapshot
          '(:generation 1 :text "$ abc" :rows ("$ abc")
            :cursor-offset 4 :cursor-row 0 :cursor-column 4
            :alternate-screen nil))
         (left
          '(:cursor-moved t :old-rows ("$ abc")
            :navigation
            (:generation 1 :direction left :cursor-row 0 :cursor-column 5))))
    (should
     (equal
      (string-trim
       (emacsvox-eat--main-screen-navigation-text left snapshot))
      "c"))
    (setf (plist-get left :cursor-moved) nil)
    (should-not
     (emacsvox-eat--main-screen-navigation-text left snapshot))
    (setf (plist-get left :cursor-moved) t
          (plist-get snapshot :alternate-screen) t)
    (should-not
     (emacsvox-eat--main-screen-navigation-text left snapshot))))

(ert-deftest emacsvox-eat-alternate-history-in-active-region ()
  "Read only the command at the same prompt, with output turned off."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (dolist (second '(nil t))
      (ert-info ((format "%s second=%s" layout second))
        (cl-labels ((draw (command other)
                      (emacsvox-eat-test--pane
                       layout (list "prior" (concat "host$ " command)) other second)))
          (emacsvox-eat-test--replay
           41 (if (memq layout '(tmux-h screen-h)) 12 6)
           (list (lambda () (setq emacsvox-eat--alternate-screen-output nil))
                 (concat "\e[?1049h" (draw "" "X")) '(:wait 100) '(:speech)
                 '(:key up) (draw "echo first" "Y") '(:wait 100) '(:speech "echo first")
                 '(:key up) (draw "echo prior" "Z") '(:wait 100) '(:speech "echo prior")
                 '(:key down) (draw "echo first" "A") '(:wait 100) '(:speech "echo first")
                 '(:key down) (draw "" "B") '(:wait 100) '(:speech "Empty terminal input")
                 '(:key down) (draw "" "C") '(:wait 100) '(:speech)
                 '(:sent "\e[A\e[A\e[B\e[B\e[B"))))))))

(ert-deftest emacsvox-eat-alternate-history-at-shell ()
  "Read the settled recall even with a clock change and unchanged cursor."
  (emacsvox-eat-test--replay
   40 6
   (list "\e[?1049h\e[6;1H[0] 0:bash* 12:00\e[Hhost$ "
         '(:wait 100) '(:speech) '(:key up) "echo " '(:wait 12) "one | cat"
         '(:wait 100) '(:speech "echo one | cat")
         '(:key ?\C-p) "\e[6;1H[0] 0:bash* 12:01\e[1;12Htwo | cat"
         '(:wait 100) '(:speech "echo two | cat")
         '(:key ?\C-n) "\e[1;12Hone | cat" '(:wait 100) '(:speech "echo one | cat")
         '(:sent "\e[A\C-p\C-n"))))

(ert-deftest emacsvox-eat-alternate-history-needs-confirmed-edit ()
  "A changed prompt, application redraw or disabled editing stays quiet."
  (dolist (case '(disabled changed-prompt other-row no-shell unchanged))
    (ert-info ((format "Case %s" case))
      (emacsvox-eat-test--replay
       40 6
       (list (lambda () (setq emacsvox-eat--alternate-screen-editing (not (eq case 'disabled))))
             (concat "\e[?1049h\e[6;1H[0] 0:bash*\e[H"
                     (if (eq case 'no-shell) "Search " "host$ "))
             '(:wait 100) '(:speech) '(:key up)
             (pcase case
               ('changed-prompt "\e[Hnew$ unrelated")
               ('other-row "\e[2;1Houtput\e[1;7Hunrelated")
               ('unchanged "\e[1;7H")
               (_ "unrelated"))
             '(:wait 100) '(:speech) '(:sent "\e[A"))))))

(ert-deftest emacsvox-eat-main-screen-history-speaks-resulting-row ()
  "Up and Down report redrawn input without repeating the observed prompt."
  (let ((diff
         '(:text-changed t :old-rows ("$ current")
           :navigation
           (:generation 1 :direction up :cursor-row 0 :cursor-column 9
            :input-row-offset 2 :input-start-row 0)))
        (snapshot
         '(:generation 1 :text "$ git status" :rows ("$ git status")
           :cursor-offset 12 :cursor-row 0 :cursor-column 12
           :alternate-screen nil)))
    (should
     (equal
      (emacsvox-eat--main-screen-navigation-text diff snapshot)
      "git status"))
    (setf (plist-get snapshot :text) "$ "
          (plist-get snapshot :rows) '("$ ")
          (plist-get snapshot :cursor-offset) 2
          (plist-get snapshot :cursor-column) 2)
    (should
     (equal
      (emacsvox-eat--main-screen-navigation-text diff snapshot)
      "Empty terminal input"))))

(ert-deftest emacsvox-eat-input-start-is-recorded-and-reset-at-submit ()
  "Typed input records the prompt boundary and Return starts a new input."
  (with-temp-buffer
    (let ((emacsvox-eat--screen-snapshot
           '(:text "prompt> " :rows ("prompt> ")
             :cursor-offset 8 :cursor-row 0 :cursor-column 8
             :alternate-screen nil)))
      (emacsvox--advice-eat-self-input-before 1 ?g)
      (should (= emacsvox-eat--input-row-offset 8))
      (should (= emacsvox-eat--input-start-row 0))
      (emacsvox--advice-eat-self-input-before 1 'return)
      (should-not emacsvox-eat--input-row-offset)
      (should-not emacsvox-eat--input-start-row))))

(ert-deftest emacsvox-eat-real-main-screen-arrows-speak-rendered-result ()
  "Real EAT Left and shell-history Up speak after terminal redisplay."
  (let ((buffer (generate-new-buffer " *emacsvox-eat-main-arrows*"))
        terminal sent submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (eat-mode)
          (setq terminal (eat-term-make buffer (point-min))
                eat-terminal terminal)
          (eat-term-set-parameter
           terminal 'input-function
           (lambda (_terminal text) (push text sent)))
          (let ((inhibit-read-only t))
            (eat-term-process-output terminal "$ abc")
            (eat-term-redisplay terminal))
          (goto-char (eat-term-display-cursor terminal))
          (set-window-point (selected-window) (point))
          (setq emacsvox-eat--screen-snapshot
                (emacsvox-eat--capture-screen))
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-self-input 1 'left)
            (should (equal sent '("\e[D")))
            (should-not submissions)
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\e[D")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst)
            (should (equal (string-trim (caar submissions)) "c"))
            (should
             (equal
              (plist-get (cadar submissions) :facts)
              '(:role command-input
                :command-interaction-kind shell
                :events (focus-entered)
                :command-operation command-navigation
                :command-input-origin current)))
            (setq submissions nil sent nil)
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\r\e[2K$ ")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (setq emacsvox-eat--screen-snapshot
                  (emacsvox-eat--capture-screen))
            (eat-self-input 1 'up)
            (should (equal sent '("\e[A")))
            (should-not submissions)
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\r\e[2K$ git status")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst)
            (should (equal (mapcar #'car submissions) '("git status")))))
      (with-current-buffer buffer
        (emacsvox-eat--cancel-quiescence)
        (emacsvox-eat--cancel-deletion))
      (when (and terminal (eat-term-live-p terminal))
        (let ((inhibit-read-only t)) (eat-term-delete terminal)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-bash-navigation-and-kills-omit-prompt ()
  "A real semi-char Bash speaks navigation and kills without its prompt."
  (skip-unless (executable-find "bash"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-bash-navigation*"))
        process submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions)))
                    ((symbol-function 'ding) #'ignore))
            (unwind-protect
                (progn
                  (eat-mode)
                  (let ((process-environment
                         (cons "INPUTRC=/dev/null" process-environment)))
                    (eat-exec
                     buffer "emacsvox-eat-bash-navigation"
                     (executable-find "bash") nil
                     '("--noprofile" "--norc" "-i")))
                  (setq process (get-buffer-process buffer))
                  (eat-semi-char-mode)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-match-p
                       "bash-[^ ]+[$#] "
                       (emacsvox-eat-test--screen-text)))))
                  (eat-term-send-string
                   eat-terminal "PS1='EATNAV> '; PROMPT_COMMAND=\n")
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> " (emacsvox-eat-test--screen-text)))))
                  (dolist (character (string-to-list "echo alpha beta "))
                    (eat-self-input 1 character))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> echo alpha beta "
                       (emacsvox-eat-test--screen-text)))))
                  (setq submissions nil)
                  (eat-self-input 1 (aref (kbd "M-b") 0))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "beta"))
                       submissions))))
                  (setq submissions nil)
                  (eat-self-input 1 (aref (kbd "M-d") 0))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "beta"))
                       submissions))))
                  (dolist (character (string-to-list "beta"))
                    (eat-self-input 1 character))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> echo alpha beta "
                       (emacsvox-eat-test--screen-text)))))
                  (eat-self-input 1 1)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (= (plist-get (emacsvox-eat--capture-screen)
                                    :cursor-column)
                         8))))
                  (setq submissions nil)
                  (eat-self-input 1 11)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "echo alpha beta"))
                       submissions))))
                  (dolist (character (string-to-list "echo alpha beta"))
                    (eat-self-input 1 character))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> echo alpha beta"
                       (emacsvox-eat-test--screen-text)))))
                  ;; Return to the end without creating another classified
                  ;; navigation transaction, then execute the command.
                  (eat-self-input 1 5)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (= (plist-get (emacsvox-eat--capture-screen)
                                    :cursor-offset)
                         (length (emacsvox-eat-test--screen-text))))))
                  (eat-self-input 1 'return)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> " (emacsvox-eat-test--screen-text)))))
                  (should
                   (emacsvox-eat-test--wait-until
                    process (lambda () (null emacsvox-eat--quiescence-timer))))
                  (setq submissions nil)
                  (eat-self-input 1 'up)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "echo alpha beta"))
                       submissions))))
                  (should-not
                   (cl-find-if
                    (lambda (submission)
                      (string-match-p "EATNAV>" (car submission)))
                    submissions)))
              (when (and eat-terminal (eat-term-live-p eat-terminal))
                (eat-term-send-string eat-terminal "\C-u"))
              (emacsvox-eat-test--stop-process process))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-bash-command-error-is-spoken ()
  "A real semi-char Bash command error is presented before its next prompt."
  (skip-unless (executable-find "bash"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-bash-error*"))
        process submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions)))
                    ((symbol-function 'ding) #'ignore))
            (unwind-protect
                (progn
                  (eat-mode)
                  (let ((process-environment
                         (cons "INPUTRC=/dev/null" process-environment)))
                    (eat-exec
                     buffer "emacsvox-eat-bash-error"
                     (executable-find "bash") nil
                     '("--noprofile" "--norc" "-i")))
                  (setq process (get-buffer-process buffer))
                  (eat-semi-char-mode)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-match-p
                       "bash-[^ ]+[$#] "
                       (emacsvox-eat-test--screen-text)))))
                  (eat-term-send-string
                   eat-terminal "PS1='EATERR> '; PROMPT_COMMAND=\n")
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATERR> " (emacsvox-eat-test--screen-text)))))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda () (null emacsvox-eat--quiescence-timer))))
                  (setq submissions nil)
                  (let ((typed ""))
                    (dolist
                        (character
                         (string-to-list "emacsvox-no-such-comman"))
                      (setq typed (concat typed (string character)))
                      (eat-self-input 1 character)
                      (should
                       (emacsvox-eat-test--wait-until
                        process
                        (lambda ()
                          (string-suffix-p
                           (concat "EATERR> " typed)
                           (emacsvox-eat-test--screen-text)))))))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda () (null emacsvox-eat--quiescence-timer))))
                  (setq submissions nil)
                  ;; Submit immediately after the final echoed character, as a
                  ;; person normally does when finishing a command.
                  (eat-self-input 1 ?d)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATERR> emacsvox-no-such-command"
                       (emacsvox-eat-test--screen-text)))))
                  (eat-self-input 1 'return)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (and
                       (string-suffix-p
                        "EATERR> " (emacsvox-eat-test--screen-text))
                       (null emacsvox-eat--quiescence-timer)))))
                  (should (emacsvox-eat--following-live-p))
                  (should
                   (equal
                    (mapcar #'car submissions)
                    '("bash: emacsvox-no-such-command: command not found\nEATERR> "))))
              (emacsvox-eat-test--stop-process process))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-alternate-screen-tab-records-navigation-not-completion ()
  "Tab on an application screen is navigation, not shell completion."
  (with-temp-buffer
    (let ((eat-terminal 'terminal)
          (emacsvox-eat--generation 4)
          (emacsvox-eat--screen-snapshot
           '(:generation 4 :alternate-screen t
             :cursor-row 2 :cursor-column 7)))
      (emacsvox--advice-eat-self-input-before 1 'tab)
      (should-not emacsvox-eat--completion-snapshot)
      (should-not emacsvox-eat--recent-input)
      (should
       (equal
        (plist-get emacsvox-eat--recent-navigation-intent :direction)
        'forward))
      (should
       (= (plist-get emacsvox-eat--recent-navigation-intent :generation) 4))
      (should
       (= (plist-get emacsvox-eat--recent-navigation-intent :cursor-row) 2))
      (should-not
       (plist-member emacsvox-eat--recent-navigation-intent :event)))))

(ert-deftest emacsvox-eat-navigation-intents-merge-only-one-direction ()
  "A mixed navigation burst is marked ambiguous instead of misclassified."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 2)
          (up (list :generation 2 :direction 'up
                    :deadline (+ (float-time) 1) :count 1))
          (later-up (list :generation 2 :direction 'up
                          :deadline (+ (float-time) 2) :count 1))
          (down (list :generation 2 :direction 'down
                      :deadline (+ (float-time) 2) :count 1)))
      (emacsvox-eat--merge-pending-navigation-intent up)
      (emacsvox-eat--merge-pending-navigation-intent later-up)
      (should
       (= (plist-get emacsvox-eat--pending-navigation-intent :count) 2))
      (emacsvox-eat--merge-pending-navigation-intent down)
      (should
       (plist-get emacsvox-eat--pending-navigation-intent :ambiguous)))))

(ert-deftest emacsvox-eat-quiescence-carries-current-navigation-intent ()
  "Quiescence passes normalized navigation to classification exactly once."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 5)
          (emacsvox-eat--update-serial 8)
          (emacsvox-eat--quiescence-timer t)
          (emacsvox-eat--pending-screen-baseline
           '(:generation 5 :text "One" :rows ("One")))
          (emacsvox-eat--pending-screen-diff '(:changes (style cursor)))
          (emacsvox-eat--screen-snapshot
           '(:generation 5 :text "Two" :rows ("Two")))
          (emacsvox-eat--pending-navigation-intent
           (list :generation 5 :direction 'down
                 :deadline (+ (float-time) 1) :count 1))
          delivered-diff)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-eat--following-live-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-eat--likely-focus-change)
                 (lambda (old new _diff navigation)
                   (should
                    (equal (plist-get old :text) "One"))
                   (should
                    (equal (plist-get new :text) "Two"))
                   (should
                    (eq (plist-get navigation :direction) 'down))
                   '(:kind highlight :text "Two")))
                ((symbol-function 'emacsvox-eat--screen-quiesced)
                 (lambda (diff _snapshot) (setq delivered-diff diff))))
        (emacsvox-eat--finish-quiescence (current-buffer) 5 8))
      (should
       (equal
        (plist-get (plist-get delivered-diff :navigation) :direction)
        'down))
      (should
       (equal
        (plist-get delivered-diff :likely-focus)
        '(:kind highlight :text "Two")))
      (should-not emacsvox-eat--pending-navigation-intent)
      (should-not emacsvox-eat--quiescence-timer))))

(ert-deftest emacsvox-eat-terminal-tab-does-not-require-private-mode-state ()
  "Any Tab delivered by `eat-self-input' starts terminal completion tracking."
  (with-temp-buffer
    (let ((eat-terminal 'terminal)
          captured-cursor)
      (cl-letf (((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) 'cursor))
                ((symbol-function 'emacsvox-eat--capture-completion)
                 (lambda (cursor) (setq captured-cursor cursor))))
        (emacsvox--advice-eat-self-input-before 1 'tab))
      (should (eq captured-cursor 'cursor)))))

(ert-deftest emacsvox-eat-completion-captures-bounded-public-screen-state ()
  "Pre-Tab state includes generation, deadline, cursor facts, and screen data."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (emacsvox-eat--generation 6))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output eat-terminal "$ ~/sr")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--capture-completion
             (eat-term-display-cursor eat-terminal))
            (let* ((transaction emacsvox-eat--completion-snapshot)
                   (screen (plist-get transaction :screen)))
              (should (= (plist-get transaction :generation) 6))
              (should (= (plist-get transaction :serial) 1))
              (should
               (= (- (plist-get transaction :deadline)
                     (plist-get transaction :started-at))
                  emacsvox-eat--completion-timeout))
              (should (equal (plist-get screen :rows) '("$ ~/sr")))
              (should (= (plist-get screen :cursor-row) 0))
              (should (= (plist-get screen :cursor-column) 6))
              (should (integerp (plist-get screen :display-beginning)))
              (should (integerp (plist-get screen :display-end)))
              (should (timerp emacsvox-eat--completion-timer))))
        (emacsvox-eat--cancel-completion)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-completion-survives-compatible-intermediate-update ()
  "An unchanged or resized batch before expansion does not consume completion."
  (with-temp-buffer
    (let* ((emacsvox-eat--generation 2)
           (old (emacsvox-eat-test--screen "$ ~/sr" 30 2))
           (resized (emacsvox-eat-test--screen "$ ~/sr" 40 2))
           (new (emacsvox-eat-test--screen "$ ~/src/" 40 2))
          (emacsvox-eat--completion-snapshot
           (list :generation 2 :serial 4
                 :deadline (+ (float-time) 1) :screen old)))
      (should-not (emacsvox-eat--pending-inline-completion old))
      (should emacsvox-eat--completion-snapshot)
      (should-not (emacsvox-eat--pending-inline-completion resized))
      (should emacsvox-eat--completion-snapshot)
      (should
       (equal (plist-get
               (emacsvox-eat--pending-inline-completion new) :text)
              "src/"))
      (should emacsvox-eat--completion-snapshot))))

(ert-deftest emacsvox-eat-inline-completion-is-screen-based-and-path-aware ()
  "Inline labels handle wrapping, quoting, escapes, Unicode, and punctuation."
  (dolist
      (case
       '(("$ ~/sr" "$ ~/src/" 30 "src/")
         ("$ git pul" "$ git pull " 30 "pull")
         ("$ cat alpha" "$ cat alpha\\ beta " 30 "alpha\\ beta")
         ("$ cat \"alpha b" "$ cat \"alpha beta\" "
          30 "$ cat \"alpha beta\"")
         ("$ cat caf" "$ cat café " 30 "café") ; codespell:ignore caf
         ("$ cat foo" "$ cat foo\\(bar\\) " 30 "foo\\(bar\\)")
         ("$ cat semi" "$ cat semi\\;colon " 30 "semi\\;colon")
         ("$ pick foo" "$ pick bar" 30 "bar")
         ("$ cmd | gi" "$ cmd | git " 30 "git")
         ("$ 123~/sr" "$ 123~/src\n/" 10 "src/")))
    (pcase-let ((`(,old-text ,new-text ,width ,expected) case))
      (let* ((old (emacsvox-eat-test--screen old-text width))
             (new (emacsvox-eat-test--screen new-text width))
             (result (emacsvox-eat--inline-completion-change old new)))
        (should (equal (plist-get result :text) expected))
        (should (plist-get (plist-get result :diff) :user-input))))))

(ert-deftest emacsvox-eat-inline-completion-rejects-output-and-unsafe-state ()
  "Candidate rows, shorter replacements, alternate screens, and generations fail closed."
  (let* ((old (emacsvox-eat-test--screen "$ git pu" 30 2))
         (candidate-and-expansion
          (emacsvox-eat-test--screen "pull  push\n$ git pul" 30 2))
         (shorter (emacsvox-eat-test--screen "$ git p" 30 2))
         (alternate (copy-tree (emacsvox-eat-test--screen "$ git pull" 30 2)))
         (replacement (emacsvox-eat-test--screen "$ git pull" 30 3)))
    (setf (plist-get alternate :alternate-screen) t)
    (should-not
     (emacsvox-eat--inline-completion-change old candidate-and-expansion))
    (should-not (emacsvox-eat--inline-completion-change old shorter))
    (should-not (emacsvox-eat--inline-completion-change old alternate))
    (should-not (emacsvox-eat--inline-completion-change old replacement))))

(ert-deftest emacsvox-eat-completion-output-preserves-columns-and-help-rows ()
  "Bash columns and router descriptions remain ordered screen rows."
  (dolist
      (case
       '(("$ git pu"
          "$ git pu\npull    push\n$ git pu"
          ("pull    push") items ("pull" "push"))
         ("router# sh"
          "router# sh\nshow      Display system information\nshutdown  Halt the device\nrouter# sh"
          ("show      Display system information"
           "shutdown  Halt the device") rows nil)))
    (pcase-let ((`(,old-text ,new-text ,expected ,layout ,items) case))
      (let ((result
             (emacsvox-eat--completion-output-change
              (emacsvox-eat-test--screen old-text 80)
              (emacsvox-eat-test--screen new-text 80))))
        (should (equal (plist-get result :rows) expected))
        (should (= (plist-get result :row-count) (length expected)))
        (should (eq (plist-get result :layout) layout))
        (should (equal (plist-get result :items) items))
        (should (eq (plist-get result :confidence) 'anchored))))))

(ert-deftest emacsvox-eat-inline-completion-does-not-reclassify-history ()
  "Unchanged rows above an inline redraw are not completion candidates."
  (let* ((old (emacsvox-eat-test--screen "history\n$ git pul" 80))
         (new (emacsvox-eat-test--screen "history\n$ git pull " 80)))
    (should (emacsvox-eat--inline-completion-change old new))
    (should-not (emacsvox-eat--completion-output-change old new))))

(ert-deftest emacsvox-eat-completion-output-aligns-scroll-and-fails-closed ()
  "Retained history is removed; a lost old anchor is explicitly uncertain."
  (let* ((old
          (emacsvox-eat-test--screen
           "history one\nhistory two\n$ git pu" 80))
         (scrolled
          (emacsvox-eat-test--screen
           "history two\n$ git pu\npull\npush\n$ git pu" 80))
         (unanchored
          (emacsvox-eat-test--screen
           "candidate one\ncandidate two\n$ git pu" 80))
         (scrolled-result
          (emacsvox-eat--completion-output-change old scrolled))
         (unanchored-result
          (emacsvox-eat--completion-output-change old unanchored)))
    (should (equal (plist-get scrolled-result :rows) '("pull" "push")))
    (should (eq (plist-get scrolled-result :confidence) 'anchored))
    (should
     (equal (plist-get unanchored-result :rows)
            '("candidate one" "candidate two")))
    (should (eq (plist-get unanchored-result :confidence) 'unanchored))))

(ert-deftest emacsvox-eat-completion-output-waits-for-redrawn-input ()
  "Partial candidate chunks do not end the completion transaction."
  (with-temp-buffer
    (let* ((emacsvox-eat--generation 1)
           (old (emacsvox-eat-test--screen "$ git pu" 80))
           (partial
            (emacsvox-eat-test--screen "$ git pu\npull    push" 80))
           (final
            (emacsvox-eat-test--screen
             "$ git pu\npull    push\n$ git pu" 80))
           (emacsvox-eat--completion-snapshot
            (list :generation 1 :serial 1
                  :deadline (+ (float-time) 1) :screen old)))
      (should-not (emacsvox-eat--pending-completion-output partial))
      (should emacsvox-eat--completion-snapshot)
      (should
       (equal
        (plist-get (emacsvox-eat--pending-completion-output final) :rows)
        '("pull    push")))
      (should emacsvox-eat--completion-snapshot))))

(ert-deftest emacsvox-eat-real-split-candidate-output-waits-for-prompt ()
  "Real EAT candidate chunks classify only after the input is redrawn."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 40 6)
            (eat-term-process-output eat-terminal "$ git pu")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-eat--capture-screen)))
              (eat-term-process-output eat-terminal "\r\npull")
              (eat-term-redisplay eat-terminal)
              (should-not
               (emacsvox-eat--completion-output-change
                old (emacsvox-eat--capture-screen)))
              (eat-term-process-output
               eat-terminal "    push\r\n$ git pu")
              (eat-term-redisplay eat-terminal)
              (let ((result
                     (emacsvox-eat--completion-output-change
                      old (emacsvox-eat--capture-screen))))
                (should (equal (plist-get result :rows)
                               '("pull    push")))
                (should (eq (plist-get result :confidence) 'anchored)))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-bash-readline-unique-ambiguous-and-repeated-tab ()
  "A disposable Bash PTY drives inline, list, bell, and repeat transactions."
  (skip-unless (executable-find "bash"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-bash*"))
        process submissions bells)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions)))
                    ((symbol-function 'ding)
                     (lambda (&rest _) (push 'bell bells))))
            (unwind-protect
                (progn
                  (eat-mode)
                  (let ((process-environment
                         (cons "INPUTRC=/dev/null" process-environment)))
                    (eat-exec
                     buffer "emacsvox-eat-bash" (executable-find "bash") nil
                     '("--noprofile" "--norc" "-i")))
                  (setq process (get-buffer-process buffer))
                  (eat-semi-char-mode)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-match-p
                       "bash-[^ ]+[$#] "
                       (emacsvox-eat-test--screen-text)))))
                  (eat-term-send-string
                   eat-terminal
                   (concat
                    "PS1='EATTEST> '; PROMPT_COMMAND=; "
                    "_eat_git() { COMPREPLY=( $(compgen -W 'pull push' -- "
                    "\"${COMP_WORDS[COMP_CWORD]}\") ); }; "
                    "complete -F _eat_git git; "
                    "bind 'set page-completions off'\n"))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATTEST> " (emacsvox-eat-test--screen-text)))))

                  ;; Unique programmable completion.
                  (eat-term-send-string eat-terminal "git pul")
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATTEST> git pul"
                       (emacsvox-eat-test--screen-text)))))
                  (setq submissions nil bells nil)
                  (eat-self-input 1 'tab)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATTEST> git pull "
                       (emacsvox-eat-test--screen-text)))))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (and (null emacsvox-eat--completion-snapshot)
                           (null emacsvox-eat--quiescence-timer)))))
                  (should
                   (cl-find-if
                    (lambda (submission)
                      (and (equal (car submission) "pull")
                           (equal
                            (plist-get (cadr submission) :facts)
                            '(:role candidate
                              :events (completion-input-updated)))))
                    submissions))

                  ;; Ambiguous completion needs a second Tab to display rows.
                  (eat-term-send-string eat-terminal (concat "\C-u" "git pu"))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATTEST> git pu"
                       (emacsvox-eat-test--screen-text)))))
                  (setq submissions nil bells nil
                        emacsvox-eat--last-completion-output nil)
                  (eat-self-input 1 'tab)
                  (emacsvox-eat-test--wait-until
                   process (lambda () bells) 0.4)
                  (eat-self-input 1 'tab)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda () emacsvox-eat--last-completion-output)))
                  (should bells)
                  (should
                   (equal
                    (plist-get emacsvox-eat--last-completion-output :items)
                    '("pull" "push")))
                  (should
                   (cl-find-if
                    (lambda (submission)
                      (string-prefix-p "2 candidates\n" (car submission)))
                    submissions))

                  ;; Repeating the same display reports its count only.
                  (setq submissions nil)
                  (eat-self-input 1 'tab)
                  (unless
                      (emacsvox-eat-test--wait-until
                       process
                       (lambda ()
                         (cl-find-if
                          (lambda (submission)
                            (equal (car submission) "Same 2 candidates"))
                          submissions))
                       0.4)
                    (eat-self-input 1 'tab))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "Same 2 candidates"))
                       submissions)))))
              (emacsvox-eat-test--stop-process process))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-bash-readline-files-preserve-visible-spelling ()
  "Real file completion handles spaces, Unicode, punctuation, and directories."
  (skip-unless (executable-find "bash"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-bash-files*"))
        (directory (make-temp-file "emacsvox-eat-files-" t))
        process submissions)
    (unwind-protect
        (progn
          (dolist (name '("alpha beta" "café" "foo(bar)" "semi;colon"))
            (write-region "" nil (expand-file-name name directory) nil 'silent))
          (make-directory (expand-file-name "srcunique" directory))
          (save-window-excursion
            (switch-to-buffer buffer)
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (content &rest arguments)
                         (push (list content arguments) submissions)))
                      ((symbol-function 'ding) #'ignore))
              (unwind-protect
                  (progn
                    (eat-mode)
                    (let ((process-environment
                           (cons "INPUTRC=/dev/null" process-environment)))
                      (eat-exec
                       buffer "emacsvox-eat-bash-files"
                       (executable-find "bash") nil
                       '("--noprofile" "--norc" "-i")))
                    (setq process (get-buffer-process buffer))
                    (eat-semi-char-mode)
                    (should
                     (emacsvox-eat-test--wait-until
                      process
                      (lambda ()
                        (string-match-p
                         "bash-[^ ]+[$#] "
                         (emacsvox-eat-test--screen-text)))))
                    (eat-term-send-string
                     eat-terminal
                     (format
                      "PS1='EATFILE> '; PROMPT_COMMAND=; cd -- %s\n"
                      (shell-quote-argument directory)))
                    (should
                     (emacsvox-eat-test--wait-until
                      process
                      (lambda ()
                        (string-suffix-p
                         "EATFILE> " (emacsvox-eat-test--screen-text)))))
                    (cl-labels
                        ((complete
                          (input expected)
                          (eat-term-send-string
                           eat-terminal (concat "\C-u" input))
                          (should
                           (emacsvox-eat-test--wait-until
                            process
                            (lambda ()
                              (string-suffix-p
                               (concat "EATFILE> " input)
                               (emacsvox-eat-test--screen-text)))))
                          (setq submissions nil)
                          (eat-self-input 1 'tab)
                          (should
                           (emacsvox-eat-test--wait-until
                            process
                            (lambda ()
                              (cl-find-if
                               (lambda (submission)
                                 (and (equal (car submission) expected)
                                      (equal
                                       (plist-get
                                        (cadr submission) :facts)
                                       '(:role candidate
                                         :events
                                         (completion-input-updated)))))
                               submissions))))))
                      (complete "cat alpha" "alpha\\ beta")
                      (complete "cat caf" "café") ; codespell:ignore caf
                      (complete "cat foo" "foo\\(bar\\)")
                      (complete "cat semi" "semi\\;colon")
                      (complete "cd srcu" "srcunique/")))
                (emacsvox-eat-test--stop-process process)))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (when (file-directory-p directory) (delete-directory directory t)))))

(ert-deftest emacsvox-eat-router-help-fixture-coalesces-delayed-rows-and-bell ()
  "A local raw-terminal fixture models delayed router help without networking."
  (skip-unless (executable-find "python3"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-router*"))
        (script
         (concat
          "import os,sys,time,tty\n"
          "tty.setraw(0)\n"
          "sys.stdout.write('router# sh'); sys.stdout.flush()\n"
          "while True:\n"
          " c=os.read(0,1)\n"
          " if c==b'\\t':\n"
          "  sys.stdout.write('\\r\\nshow      Display system information\\r\\n'); sys.stdout.flush()\n"
          "  time.sleep(0.08)\n"
          "  sys.stdout.write('shutdown  Halt the device\\a\\r\\nrouter# sh'); sys.stdout.flush()\n"
          " elif c in (b'\\x03',b'\\x04'):\n"
          "  break\n"))
        process submissions bells)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions)))
                    ((symbol-function 'ding)
                     (lambda (&rest _) (push 'bell bells))))
            (unwind-protect
                (progn
                  (eat-mode)
                  (eat-exec
                   buffer "emacsvox-eat-router"
                   (executable-find "python3") nil
                   (list "-u" "-c" script))
                  (setq process (get-buffer-process buffer))
                  (eat-semi-char-mode)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (equal (emacsvox-eat-test--screen-text)
                             "router# sh"))))
                  (setq submissions nil bells nil)
                  (eat-self-input 1 'tab)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda () emacsvox-eat--last-completion-output)))
                  (should
                   (equal
                    (plist-get emacsvox-eat--last-completion-output :rows)
                    '("show      Display system information"
                      "shutdown  Halt the device")))
                  (should
                   (eq (plist-get
                        emacsvox-eat--last-completion-output :layout)
                       'rows))
                  (should bells)
                  (let ((candidate-submissions
                         (cl-remove-if-not
                          (lambda (submission)
                            (eq (plist-get
                                 (cadr submission) :occasion)
                                'state-change))
                          submissions)))
                    (should (= (length candidate-submissions) 1))
                    (should
                     (equal
                      (caar candidate-submissions)
                      (concat
                       "2 completion rows\n"
                       "show      Display system information\n"
                       "shutdown  Halt the device")))))
              (emacsvox-eat-test--stop-process process))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-partial-candidate-rows-do-not-speak-twice ()
  "A completed partial row waits silently for the redrawn completion input."
  (with-temp-buffer
    (let* ((emacsvox-eat--generation 1)
           (old (emacsvox-eat-test--screen "$ git pu" 80))
           (partial
            (emacsvox-eat-test--screen "$ git pu\npull    push\n" 80))
           (final
            (emacsvox-eat-test--screen
             "$ git pu\npull    push\n$ git pu" 80))
           (emacsvox-eat--completion-snapshot
            (list :generation 1 :serial 1
                  :deadline (+ (float-time) 1) :screen old))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-eat--screen-quiesced
         (emacsvox-eat--screen-diff old partial) partial)
        (should-not submissions)
        (should emacsvox-eat--completion-snapshot)
        (emacsvox-eat--screen-quiesced
         (emacsvox-eat--screen-diff partial final) final))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "2 candidates\npull\npush"))
      (should-not emacsvox-eat--completion-snapshot))))

(ert-deftest emacsvox-eat-candidate-output-is-semantic-retained-and-singular ()
  "Completion rows replace ordinary output speech and remain reviewable."
  (with-temp-buffer
    (let* ((emacsvox-eat--generation 1)
           (old (emacsvox-eat-test--screen "$ git pu" 80))
           (new
            (emacsvox-eat-test--screen
             "$ git pu\npull    push\n$ git pu" 80))
           (diff (emacsvox-eat--screen-diff old new))
           (emacsvox-eat--completion-snapshot
            (list :generation 1 :serial 1
                  :deadline (+ (float-time) 1) :screen old))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-eat--screen-quiesced diff new))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "2 candidates\npull\npush"))
      (should
       (equal (plist-get (cadar submissions) :facts)
              '(:role candidate :events (operation-completed))))
      (should-not emacsvox-eat--completion-snapshot)
      (should
       (equal (plist-get emacsvox-eat--last-completion-output :rows)
              '("pull    push")))
      (should
       (eq (plist-get emacsvox-eat--last-completion-output :confidence)
           'anchored)))))

(ert-deftest emacsvox-eat-completion-presentation-counts-without-inventing-items ()
  "Candidate cells get item counts; descriptive output keeps row counts."
  (let ((candidates
         '(:rows ("pull    push") :row-count 1
           :items ("pull" "push") :item-count 2 :layout items
           :confidence anchored))
        (help
         '(:rows ("show      Display system information"
                  "shutdown  Halt the device")
           :row-count 2 :items nil :item-count nil :layout rows
           :confidence anchored))
        (uncertain
         '(:rows ("pull" "push") :row-count 2
           :items ("pull" "push") :item-count 2 :layout items
           :confidence unanchored))
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest _) (push content submissions))))
      (emacsvox-eat--present-completion-output candidates)
      (emacsvox-eat--present-completion-output help)
      (emacsvox-eat--present-completion-output uncertain))
    (should
     (equal
      (nreverse submissions)
      '("2 candidates\npull\npush"
        "2 completion rows\nshow      Display system information\nshutdown  Halt the device"
        "At least 2 visible candidates\npull\npush")))))

(ert-deftest emacsvox-eat-completion-presentation-bounds-large-item-lists ()
  "A large inferred list announces its count, subset, and truncation."
  (let* ((items
          (mapcar (lambda (number) (format "candidate-%02d" number))
                  (number-sequence 1 12)))
         (completion
          (list :rows items :row-count 12 :items items :item-count 12
                :layout 'items :confidence 'anchored))
         submission)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest _) (setq submission content))))
      (emacsvox-eat--present-completion-output completion))
    (should
     (equal
      submission
      (concat
       "12 candidates\n"
       (string-join (emacsvox-eat--list-slice items 0 8) "\n")
       "\n4 additional candidates not spoken")))
    (should (= (length (plist-get completion :rows)) 12))))

(ert-deftest emacsvox-eat-real-overflowing-list-reports-a-visible-lower-bound ()
  "A list that scrolls away its anchor does not claim a false total count."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 40 6)
            (eat-term-process-output eat-terminal "$ c")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-eat--capture-screen)))
              (eat-term-process-output
               eat-terminal
               (concat
                "\r\n"
                (mapconcat
                 (lambda (number) (format "candidate-%02d" number))
                 (number-sequence 1 20) "\r\n")
                "\r\n$ c"))
              (eat-term-redisplay eat-terminal)
              (let ((result
                     (emacsvox-eat--completion-output-change
                      old (emacsvox-eat--capture-screen))))
                (should (eq (plist-get result :confidence) 'unanchored))
                (should (= (plist-get result :item-count) 5))
                (should
                 (equal (emacsvox-eat--completion-count-text result)
                        "At least 5 visible candidates")))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-repeated-completion-output-is-deduplicated ()
  "Normalized repeated output announces only the unchanged count."
  (with-temp-buffer
    (let* ((signature
           (emacsvox-eat--completion-signature
             'items '("pull    push   ") '("pull" "push")))
           (emacsvox-eat--last-completion-output
            (list :signature signature))
           (completion
            (list :rows '("pull    push") :row-count 1
                  :items '("pull" "push") :item-count 2 :layout 'items
                  :confidence 'anchored
                  :signature
                  (emacsvox-eat--completion-signature
                   'items '("pull" "push") '("pull" "push"))))
           submission)
      (should (emacsvox-eat--completion-repeated-p completion))
      (setq completion (plist-put completion :repeated t))
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest _) (setq submission content))))
        (emacsvox-eat--present-completion-output completion))
      (should (equal submission "Same 2 candidates")))))

(ert-deftest emacsvox-eat-completion-includes-the-last-column ()
  "Read the whole rendered field even when a completion exactly fills a row."
  (dolist (case '(("$ 12~/sr" "c/" "src/")
                  ("$ git pul" "l" "pull")
                  ("$ pick a" "界" "a界")
                  ("$ 1234~/sr" "c/" "src/")))
    (pcase-let ((`(,initial ,suffix ,expected) case))
      (with-temp-buffer
        (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
              spoken)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-eat--submit)
                         (lambda (text &rest _) (push text spoken))))
                (eat-term-resize eat-terminal 10 4)
                (eat-term-process-output eat-terminal initial)
                (eat-term-redisplay eat-terminal)
                (emacsvox-eat--capture-completion (eat-term-display-cursor eat-terminal))
                (let ((old (plist-get emacsvox-eat--completion-snapshot :screen)))
                  (eat-term-process-output eat-terminal suffix)
                  (eat-term-redisplay eat-terminal)
                  (let ((new (emacsvox-eat--capture-screen)))
                    (emacsvox-eat--screen-quiesced (emacsvox-eat--screen-diff old new) new)))
                (ert-info ((format "Completing %S with %S" initial suffix))
                  (should (equal spoken (list expected)))))
            (emacsvox-eat--cancel-completion)
            (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-real-wrapped-inline-completion-is-one-result ()
  "Public EAT rows reconstruct a completion that crosses a visual wrap."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 10 4)
            (eat-term-process-output eat-terminal "$ 123~/sr")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-eat--capture-screen)))
              (eat-term-process-output eat-terminal "\r$ 123~/src/")
              (eat-term-redisplay eat-terminal)
              (let* ((new (emacsvox-eat--capture-screen))
                     (result
                      (emacsvox-eat--inline-completion-change old new)))
                (should (equal (plist-get new :rows)
                               '("$ 123~/src" "/")))
                (should (equal (plist-get result :text) "src/")))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-completion-timeout-is-generation-and-serial-safe ()
  "A stale timeout cannot clear a replacement completion transaction."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 3)
          (emacsvox-eat--completion-serial 2)
          (emacsvox-eat--completion-snapshot
           '(:generation 3 :serial 2 :deadline 100.0)))
      (emacsvox-eat--expire-completion (current-buffer) 3 1)
      (should emacsvox-eat--completion-snapshot)
      (emacsvox-eat--expire-completion (current-buffer) 2 2)
      (should emacsvox-eat--completion-snapshot)
      (emacsvox-eat--expire-completion (current-buffer) 3 2)
      (should-not emacsvox-eat--completion-snapshot)
      (should-not emacsvox-eat--completion-timer))))

(ert-deftest emacsvox-eat-background-update-is-silent ()
  "An EAT resize while another buffer is selected produces no speech."
  (with-temp-buffer
    (insert "shell-prompt$ ")
    (let ((eat-terminal 'terminal)
          (emacsvox-eat--completion-snapshot '(1 . "~/sr"))
          (emacsvox-eat--deletion-intent
           '(:generation 0 :serial 1 :transported t))
          (emacsvox-eat--deletion-timer (run-at-time 60 nil #'ignore))
          events)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-eat--observe-screen) #'ignore)
                ((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) (point-marker)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push (list 'speak text) events)))
                ((symbol-function 'emacsvox-speak-line)
                 (lambda () (push '(line) events)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (char) (push (list 'char char) events))))
        (emacsvox-eat-update-hook))
      (should-not emacsvox-eat--completion-snapshot)
      (should-not emacsvox-eat--deletion-intent)
      (should-not emacsvox-eat--deletion-timer)
      (should-not events))))

(ert-deftest emacsvox-eat-background-monitor-classifies-only-text-output ()
  "Cursor, style, generation, and resized text changes do not count as output."
  (let* ((old (emacsvox-eat-test--screen "$ " 20 3))
         (text (emacsvox-eat-test--screen "$ command" 20 3))
         (cursor (copy-tree old))
         (style (copy-tree old))
         (resized (emacsvox-eat-test--screen "$ command" 30 3))
         (generation (emacsvox-eat-test--screen "$ command" 20 4)))
    (setf (plist-get cursor :cursor-column) 1
          (plist-get cursor :cursor-offset) 1
          (plist-get style :styles) '((0 2 (:face bold))))
    (should (emacsvox-eat--background-output-change-p old text))
    (should-not (emacsvox-eat--background-output-change-p old old))
    (should-not (emacsvox-eat--background-output-change-p old cursor))
    (should-not (emacsvox-eat--background-output-change-p old style))
    (should-not (emacsvox-eat--background-output-change-p old resized))
    (should-not (emacsvox-eat--background-output-change-p old generation))))

(ert-deftest emacsvox-eat-background-monitor-coalesces-counts-and-cues ()
  "Monitored chunks form unread bursts with rate-limited content-free cues."
  (with-temp-buffer
    (let ((emacsvox-eat-monitor-background-output t)
          (emacsvox-eat--generation 3)
          (now 10.0)
          minibuffer-active-p
          icons)
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional _) now))
                ((symbol-function 'run-at-time)
                 (lambda (&rest _) 'background-test-timer))
                ((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () nil))
                ((symbol-function 'active-minibuffer-window)
                 (lambda () minibuffer-active-p))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push icon icons))))
        (emacsvox-eat--schedule-background-output-burst)
        (let ((stale-serial emacsvox-eat--background-output-serial))
          (emacsvox-eat--schedule-background-output-burst)
          (emacsvox-eat--finish-background-output-burst
           (current-buffer) 3 stale-serial)
          (should (= emacsvox-eat--unread-output-count 0)))
        (emacsvox-eat--finish-background-output-burst
         (current-buffer) 3 emacsvox-eat--background-output-serial)
        (should (= emacsvox-eat--unread-output-count 1))
        (should (equal icons '(more)))
        (setq now 11.0)
        (emacsvox-eat--schedule-background-output-burst)
        (emacsvox-eat--finish-background-output-burst
         (current-buffer) 3 emacsvox-eat--background-output-serial)
        (should (= emacsvox-eat--unread-output-count 2))
        (should (= (length icons) 1))
        (setq now 16.0
              minibuffer-active-p t)
        (emacsvox-eat--schedule-background-output-burst)
        (emacsvox-eat--finish-background-output-burst
         (current-buffer) 3 emacsvox-eat--background-output-serial)
        (should (= emacsvox-eat--unread-output-count 3))
        (should (= (length icons) 1))
        (setq now 16.1
              minibuffer-active-p nil)
        (emacsvox-eat--schedule-background-output-burst)
        (emacsvox-eat--finish-background-output-burst
         (current-buffer) 3 emacsvox-eat--background-output-serial))
      (should (= emacsvox-eat--unread-output-count 4))
      (should (equal icons '(more more))))))

(ert-deftest emacsvox-eat-background-monitor-reports-count-only-on-return ()
  "Selecting a monitored terminal acknowledges count without name or content."
  (with-temp-buffer
    (rename-buffer "router-secret-host" t)
    (let ((emacsvox-eat-monitor-background-output t)
          (emacsvox-eat--unread-output-count 2)
          (emacsvox-eat--background-output-pending-p t)
          (emacsvox-eat--background-output-timer 'background-test-timer)
          submission)
      (cl-letf (((symbol-function 'window-live-p) (lambda (_) t))
                ((symbol-function 'selected-window)
                 (lambda () 'selected-test-window))
                ((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-eat--submit)
                 (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-eat--window-selection-changed 'selected-test-window))
      (should
       (equal
        submission
        '("3 unread terminal output bursts"
          (:role command-interaction
           :command-interaction-kind shell
           :events (object-changed))
          notification)))
      (should-not
       (string-match-p "router-secret-host\\|secret output"
                       (format "%S" submission)))
      (should (= emacsvox-eat--unread-output-count 0))
      (should-not emacsvox-eat--background-output-pending-p)
      (should-not emacsvox-eat--background-output-timer))))

(ert-deftest emacsvox-eat-real-background-monitor-never-speaks-output ()
  "A real background EAT update cues once and reports only its burst count."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (emacsvox-eat-monitor-background-output t)
          selected-p
          pending-timer
          icons
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () selected-p))
                    ((symbol-function 'active-minibuffer-window)
                     (lambda () nil))
                    ((symbol-function 'emacsvox-icon)
                     (lambda (icon) (push icon icons)))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 40 5)
            (eat-term-process-output eat-terminal "$ ")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat-update-hook)
            (eat-term-process-output
             eat-terminal "\r\nsecret output sentinel\r\n$ ")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat-update-hook)
            (setq pending-timer emacsvox-eat--background-output-timer)
            (emacsvox-eat--finish-background-output-burst
             (current-buffer) emacsvox-eat--generation
             emacsvox-eat--background-output-serial)
            (should (equal icons '(more)))
            (should-not submissions)
            (setq selected-p t)
            (emacsvox-eat-update-hook)
            (should (= (length submissions) 1))
            (should (equal (caar submissions)
                           "One unread terminal output burst"))
            (should-not
             (string-match-p "secret output sentinel"
                             (format "%S" submissions))))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-eat--clear-background-monitor-state)
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-empty-terminal-update-is-safe ()
  "An empty EAT terminal update is quiet and does not signal."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          events)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-speak-line)
                     (lambda () (push '(line) events)))
                    ((symbol-function 'emacsvox-speak-this-char)
                     (lambda (char) (push (list 'char char) events))))
            (emacsvox-eat-update-hook)
            (should-not events))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-empty-terminal-reset-completes-feedback ()
  "Resetting an empty EAT terminal reaches its explicit feedback."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (ems--interactive-fn-name 'eat-reset)
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions)))
                    ((symbol-function 'emacsvox-speak-line)
                     (lambda () (push '(unexpected-line) submissions)))
                    ((symbol-function 'emacsvox-speak-this-char)
                     (lambda (char)
                       (push (list 'unexpected-char char) submissions))))
            (eat-reset)
            (should
             (equal (mapcar #'car submissions) '("Reset EAT")))
            (should
             (equal
              (plist-get (cadar submissions) :facts)
              '(:role command-interaction
                :command-interaction-kind shell
                :events (operation-completed)))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-empty-alternate-screen-updates-are-safe ()
  "Empty alternate-screen entry and exit are quiet and do not signal."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          events)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-speak-line)
                     (lambda () (push '(line) events)))
                    ((symbol-function 'emacsvox-speak-this-char)
                     (lambda (char) (push (list 'char char) events))))
            (eat-term-process-output eat-terminal "\e[?1049h")
            (eat-term-redisplay eat-terminal)
            (should (eat-term-in-alternative-display-p eat-terminal))
            (emacsvox-eat-update-hook)
            (eat-term-process-output eat-terminal "\e[?1049l")
            (eat-term-redisplay eat-terminal)
            (should-not (eat-term-in-alternative-display-p eat-terminal))
            (emacsvox-eat-update-hook)
            (should-not events))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-bell-wrapper-preserves-and-deduplicates ()
  "EAT's bell remains audible while content-free semantic feedback is throttled."
  (with-temp-buffer
    (let* ((eat-terminal (eat-term-make (current-buffer) (point-min)))
           (now 10.0)
           (original-calls 0)
           (original
            (lambda (terminal)
              (should (eq terminal eat-terminal))
              (setq original-calls (1+ original-calls))))
           (emacsvox-eat--completion-snapshot '(:pending t))
           (emacsvox-eat--recent-input '(0 ?x 9999999999.0))
           submissions)
      (unwind-protect
          (progn
            (setf (eat-term-parameter eat-terminal 'ring-bell-function)
                  original)
            (emacsvox-eat--install-bell-observer)
            (emacsvox-eat--install-bell-observer)
            (should
             (eq
              (eat-term-parameter
               eat-terminal 'emacsvox-eat-original-ring-bell-function)
              original))
            (should
             (eq (eat-term-parameter eat-terminal 'ring-bell-function)
                 #'emacsvox-eat--ring-bell))
            (cl-letf (((symbol-function 'float-time)
                       (lambda (&optional _) now))
                      ((symbol-function 'emacsvox-eat--selected-buffer-p)
                       (lambda () t))
                      ((symbol-function 'emacsvox-eat--following-live-p)
                       (lambda () t))
                      ((symbol-function 'emacsvox-eat--submit)
                       (lambda (&rest _)
                         (ert-fail "Terminal bell submitted literal speech")))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest arguments)
                         (push arguments submissions))))
              (eat-term-process-output eat-terminal "\a\a")
              (should (= original-calls 2))
              (should (= (length submissions) 1))
              (should-not emacsvox-eat--recent-input)
              (should emacsvox-eat--completion-snapshot)
              (setq now 10.6)
              (eat-term-process-output eat-terminal "\a")
              (should (= original-calls 3))
              (should (= (length submissions) 2))
              (setq now 11.2
                    emacsvox-eat--secure-input-active-p t)
              (eat-term-process-output eat-terminal "\a")
              (should (= original-calls 4))
              (should (= (length submissions) 2)))
            (should
             (equal
              (car submissions)
              '(:facts (:role command-interaction
                 :command-interaction-kind shell
                 :events (command-terminal-bell))
                :module eat :occasion notification))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-bell-speech-is-opt-in ()
  "A real bell submission is silent unless a rule adds a spoken label."
  (dolist (spoken '(nil t))
    (with-temp-buffer
      (let* ((eat-terminal (eat-term-make (current-buffer) (point-min)))
             (emacsvox-aural-active-scheme 'default)
             (emacsvox-aural-enabled-feature-fragments nil)
             (emacsvox-aural-user-rules nil)
             (emacsvox-aural-buffer-rules nil)
             (emacsvox-aural-session-rules
              (when spoken
                '((:id eat-spoken-bell
                   :match (:module eat :role command-interaction
                           :event command-terminal-bell :occasion notification)
                   :render
                   (:after (:append
                            ((:id bell-label :kind speech
                              :text "Terminal bell"))))))))
             queued submission)
        (unwind-protect
            (progn
              (emacsvox-eat--install-bell-observer)
              (cl-letf
                  (((symbol-function 'emacsvox-eat--selected-buffer-p)
                    (lambda () t))
                   ((symbol-function 'emacsvox-eat--following-live-p)
                    (lambda () t))
                   ((symbol-function 'emacsvox-aural--ensure-speaker) #'ignore)
                   ((symbol-function 'emacsvox-aural--call-on-submission-lane)
                    (lambda (function &rest arguments)
                      (apply function arguments)))
                   ((symbol-function 'emacsvox-aural-call-with-delivery-transaction)
                    (lambda (_process function) (funcall function)))
                   ((symbol-function 'emacsvox-aural-queue-concrete-plan)
                    (lambda (plan) (push plan queued)))
                   ((symbol-function 'tts--protocol-dispatch) #'ignore))
                (setq submission (emacsvox-eat--observe-bell eat-terminal)))
              (should (emacsvox-aural-submission-p submission))
              (should-not (emacsvox-aural-submission-content submission))
              (should-not
               (emacsvox-aural-submission-compatibility-actions submission))
              (should (= (length queued) (if spoken 1 0)))
              (let* ((plan (car (emacsvox-aural-submission-plans submission)))
                     (actions (emacsvox-aural-concrete-plan-after plan)))
                (should-not (emacsvox-aural-concrete-plan-before plan))
                (should
                 (equal
                  (mapcar #'emacsvox-aural-concrete-action-text actions)
                  (and spoken '("Terminal bell"))))))
          (when (eat-term-live-p eat-terminal)
            (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-background-bell-keeps-eat-behavior-without-speech ()
  "A background terminal still invokes EAT's bell but discloses no feedback."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          original-called
          submissions)
      (unwind-protect
          (progn
            (setf
             (eat-term-parameter eat-terminal 'ring-bell-function)
             (lambda (_) (setq original-called t)))
            (emacsvox-eat--install-bell-observer)
            (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                       (lambda () nil))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest event) (push event submissions))))
              (eat-term-process-output eat-terminal "\a"))
            (should original-called)
            (should-not submissions)
            (should emacsvox-eat--last-bell-at)
            (should-not emacsvox-eat--last-bell-spoken-at))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-alternate-screen-transitions-are-semantic ()
  "Application-screen entry and exit are distinct singular state changes."
  (with-temp-buffer
    (let ((emacsvox-eat--completion-snapshot '(:generation 0))
          (emacsvox-eat--last-completion-output '(:rows ("stale")))
          (emacsvox-eat--last-status-text "Progress 40%")
          submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-compatibility-icon)
                 (lambda (icon) (list 'icon icon)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (setq submissions
                         (append submissions (list (list content arguments))))))
                ((symbol-function 'emacsvox-eat--present-output-rows)
                 (lambda (&rest _)
                   (ert-fail "alternate-screen repaint reached output speech"))))
        (emacsvox-eat--screen-quiesced
         '(:alternate-screen-changed t
           :alternate-screen-transitions (t nil)
           :text-changed t)
         '(:alternate-screen nil)))
      (should-not emacsvox-eat--completion-snapshot)
      (should-not emacsvox-eat--last-completion-output)
      (should-not emacsvox-eat--last-status-text)
      (should
       (equal
        submissions
        '(("Terminal application screen entered"
           (:facts
            (:role command-interaction
             :command-interaction-kind shell
             :events (operation-started))
            :module eat
            :occasion state-change
            :compatibility-actions ((icon open-object))))
          ("Terminal application screen exited"
           (:facts
            (:role command-interaction
             :command-interaction-kind shell
             :events (operation-completed))
            :module eat
            :occasion state-change
            :compatibility-actions ((icon close-object))))))))))

(ert-deftest emacsvox-eat-real-alternate-screen-repaint-is-one-boundary ()
  "A real entry, repaint, and resize produce one application boundary."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-compatibility-icon)
                     (lambda (icon) (list 'icon icon)))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 20 4)
            (eat-term-process-output eat-terminal "Main")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (setq emacsvox-eat--completion-snapshot '(:generation 0)
                  emacsvox-eat--deletion-intent
                  '(:generation 0 :serial 1 :transported t
                    :deadline 9999999999.0)
                  emacsvox-eat--deletion-timer
                  (run-at-time 60 nil #'ignore)
                  emacsvox-eat--last-completion-output '(:rows ("stale"))
                  emacsvox-eat--last-status-text "Progress 40%")

            (eat-term-process-output eat-terminal "\e[?1049hAlt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (eat-term-process-output eat-terminal "\rALT")
            (eat-term-resize eat-terminal 30 5)
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should (equal emacsvox-eat--pending-alternate-screen-transitions
                           '(t)))
            (should-not emacsvox-eat--completion-snapshot)
            (should-not emacsvox-eat--deletion-intent)
            (should-not emacsvox-eat--deletion-timer)
            (should-not emacsvox-eat--last-completion-output)
            (should-not emacsvox-eat--last-status-text)
            (setq pending-timer emacsvox-eat--quiescence-timer)
            (emacsvox-eat--finish-quiescence
             (current-buffer) emacsvox-eat--generation
             emacsvox-eat--update-serial)
            (should
             (equal (mapcar #'car (nreverse submissions))
                    '("Terminal application screen entered"))))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-rapid-alternate-screen-round-trip-keeps-boundaries ()
  "Entry and exit before quiescence are retained even if text is restored."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest _)
                       (push content submissions))))
            (eat-term-process-output eat-terminal "Main")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (eat-term-process-output eat-terminal "\e[?1049hAlt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (eat-term-process-output eat-terminal "\e[?1049l")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should
             (equal emacsvox-eat--pending-alternate-screen-transitions
                    '(nil t)))
            (should (timerp emacsvox-eat--quiescence-timer))
            (setq pending-timer emacsvox-eat--quiescence-timer)
            (emacsvox-eat--finish-quiescence
             (current-buffer) emacsvox-eat--generation
             emacsvox-eat--update-serial)
            (should
             (equal (nreverse submissions)
                    '("Terminal application screen entered"
                      "Terminal application screen exited"))))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-background-screen-changes-retire-obsolete-review ()
  "Review after a silent screen change must refer to the current application."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let ((term (current-buffer)) speech)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-eat--submit)
                       (lambda (text &rest _) (push text speech))))
              (eat-term-resize eat-terminal 50 9)
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (eat-semi-char-mode)
              (cl-labels
                  ((away (update)
                     (setq speech nil)
                     (with-temp-buffer
                       (switch-to-buffer (current-buffer))
                       (redisplay t)
                       (with-current-buffer term
                         (emacsvox-eat-test--deliver-queued-output update)))
                     (switch-to-buffer term)
                     (redisplay t)
                     (should-not speech)))
                (emacsvox-eat-test--deliver-queued-output "Step 1%")
                (emacsvox-eat-test--deliver-queued-output "\rStep 5%")
                (emacsvox-eat-test--deliver-queued-output "\r\n$ git pu")
                (eat-self-input 1 ?\t)
                (emacsvox-eat-test--deliver-queued-output "\r\npull    push\r\n$ git pu")
                (should emacsvox-eat--last-completion-output)
                (should emacsvox-eat--last-status-text)
                (away "\e[?1049hChoice A\r\nChoice B\e[H")
                (emacsvox-eat-speak-completion-output)
                (emacsvox-eat-speak-retained-status)
                (should (equal speech '("No terminal status is retained"
                                        "No terminal completion output is retained")))
                (dolist (update '("\e[H" "\e[?1049l"))
                  (eat-self-input 1 'down)
                  (emacsvox-eat-test--deliver-queued-output "\e[B")
                  (should emacsvox-eat--last-likely-focus)
                  (away "\e]0;Update\a")
                  (should emacsvox-eat--last-likely-focus)
                  (away update)
                  (emacsvox-eat-speak-likely-focus)
                  (should (equal speech '("No likely terminal focus is retained"))))
                (should-not emacsvox-eat--last-changed-screen)))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-alternate-screen-focus-loss-discards-delivery ()
  "An application boundary that loses selection stays private."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 3)
          (emacsvox-eat--update-serial 7)
          (emacsvox-eat--quiescence-timer t)
          (emacsvox-eat--pending-screen-diff
           '(:alternate-screen-changed t :text-changed t))
          (emacsvox-eat--pending-alternate-screen-transitions '(t))
          (emacsvox-eat--screen-snapshot '(:alternate-screen t))
          submissions)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-eat--finish-quiescence
         (current-buffer) emacsvox-eat--generation
         emacsvox-eat--update-serial))
      (should-not submissions)
      (should-not emacsvox-eat--pending-alternate-screen-transitions)
      (should-not emacsvox-eat--quiescence-timer))))

(ert-deftest emacsvox-eat-process-generations-clear-transient-state ()
  "Process start and matching exit invalidate asynchronous EAT state."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 7)
          (emacsvox-eat--secure-input-active-p t)
          (emacsvox-eat--visual-command-origin-p t)
          (emacsvox-eat--completion-snapshot '(12 . "stale"))
          (emacsvox-eat--completion-timer
           (run-at-time 60 nil #'ignore))
          (emacsvox-eat--deletion-intent
           '(:generation 7 :serial 2 :transported t
             :screen (:text "stale deletion")))
          (emacsvox-eat--deletion-timer
           (run-at-time 60 nil #'ignore))
          (emacsvox-eat--screen-snapshot '(:generation 7 :text "stale"))
          (emacsvox-eat--pending-screen-baseline
           '(:generation 7 :text "older"))
          (emacsvox-eat--pending-screen-diff '(:changes (text)))
          (emacsvox-eat--pending-alternate-screen-transitions '(t))
          (emacsvox-eat--pending-follow-live-p t)
          (emacsvox-eat--pending-user-input-p t)
          (emacsvox-eat--recent-navigation-intent
           '(:generation 7 :direction down :deadline 9999999999.0))
          (emacsvox-eat--pending-navigation-intent
           '(:generation 7 :direction down :deadline 9999999999.0))
          (emacsvox-eat--quiescence-started-at 10.0)
          (emacsvox-eat--last-status-text "Progress 40%")
          (emacsvox-eat--last-status-spoken-at 20.0)
          (emacsvox-eat--last-completion-output
           '(:rows ("stale candidate")))
          (emacsvox-eat--last-likely-focus
           '(:kind highlight :text "stale focus"))
          (emacsvox-eat--last-focus-presentation-identity
           '(highlight 7 1 0 selected "stale focus"))
          (emacsvox-eat--last-bell-at 19.0)
          (emacsvox-eat--last-bell-spoken-at 18.0)
          (emacsvox-eat--last-metadata-change
           '(:title "stale title" :cwd "/stale/"))
          (emacsvox-eat--last-metadata-spoken-at 17.0)
          (emacsvox-eat--background-output-pending-p t)
          (emacsvox-eat--background-output-timer
           (run-at-time 60 nil #'ignore))
          (emacsvox-eat--unread-output-count 6)
          (emacsvox-eat--last-background-cue-at 16.0)
          (emacsvox-eat--quiescence-timer
           (run-at-time 60 nil #'ignore))
          process-a process-b)
      (setq process-a (make-symbol "process-a")
            process-b (make-symbol "process-b"))
      (emacsvox-eat--process-started process-a)
      (should (= emacsvox-eat--generation 8))
      (should (eq emacsvox-eat--active-process process-a))
      (should-not emacsvox-eat--secure-input-active-p)
      (should-not emacsvox-eat--visual-command-origin-p)
      (should-not emacsvox-eat--completion-snapshot)
      (should-not emacsvox-eat--completion-timer)
      (should-not emacsvox-eat--deletion-intent)
      (should-not emacsvox-eat--deletion-timer)
      (should-not emacsvox-eat--screen-snapshot)
      (should-not emacsvox-eat--pending-screen-baseline)
      (should-not emacsvox-eat--pending-screen-diff)
      (should-not emacsvox-eat--pending-alternate-screen-transitions)
      (should-not emacsvox-eat--pending-follow-live-p)
      (should-not emacsvox-eat--pending-user-input-p)
      (should-not emacsvox-eat--recent-navigation-intent)
      (should-not emacsvox-eat--pending-navigation-intent)
      (should-not emacsvox-eat--quiescence-started-at)
      (should-not emacsvox-eat--quiescence-timer)
      (should-not emacsvox-eat--last-status-text)
      (should (= emacsvox-eat--last-status-spoken-at 0.0))
      (should-not emacsvox-eat--last-completion-output)
      (should-not emacsvox-eat--last-likely-focus)
      (should-not emacsvox-eat--last-focus-presentation-identity)
      (should-not emacsvox-eat--last-bell-at)
      (should-not emacsvox-eat--last-bell-spoken-at)
      (should-not emacsvox-eat--last-metadata-change)
      (should-not emacsvox-eat--last-metadata-spoken-at)
      (should-not emacsvox-eat--background-output-pending-p)
      (should-not emacsvox-eat--background-output-timer)
      (should (= emacsvox-eat--unread-output-count 0))
      (should-not emacsvox-eat--last-background-cue-at)
      (setq emacsvox-eat--completion-snapshot '(13 . "pending"))
      (emacsvox-eat--process-exited process-b)
      (should (= emacsvox-eat--generation 8))
      (should emacsvox-eat--completion-snapshot)
      (emacsvox-eat--process-exited process-a)
      (should (= emacsvox-eat--generation 9))
      (should-not emacsvox-eat--active-process)
      (should-not emacsvox-eat--completion-snapshot)
      (setq emacsvox-eat--completion-snapshot '(14 . "new"))
      (emacsvox-eat--process-exited process-a)
      (should (= emacsvox-eat--generation 9))
      (should emacsvox-eat--completion-snapshot))))

(ert-deftest emacsvox-eat-process-lifecycle-is-semantic-and-singular ()
  "Selected process exit and restart use singular native lifecycle events."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 0)
          submissions
          process-a process-b)
      (setq process-a (make-symbol "process-a")
            process-b (make-symbol "process-b"))
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'process-status)
                 (lambda (process)
                   (should (memq process (list process-a process-b)))
                   'exit))
                ((symbol-function 'process-exit-status)
                 (lambda (_process) 0))
                ((symbol-function 'emacsvox-aural-compatibility-icon)
                 (lambda (icon) (list 'icon icon)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (setq submissions
                         (append
                          submissions
                          (list (list content arguments)))))))
        ;; Initial exec is already covered by the interactive `eat' opening.
        (emacsvox-eat--process-started process-a)
        (should-not submissions)
        (emacsvox-eat--process-exited process-a)
        (emacsvox-eat--process-exited process-a)
        (emacsvox-eat--process-started process-b))
      (should
       (equal
        submissions
        '(("Terminal process exited"
           (:facts
            (:role command-interaction
             :command-interaction-kind shell
             :events (command-process-exited)
             :command-operation process-exit
             :command-exit-status 0)
            :module eat
            :occasion notification
            :compatibility-actions ((icon close-object))))
          ("Terminal process restarted"
           (:facts
            (:role command-interaction
             :command-interaction-kind shell
             :events (operation-started))
            :module eat
            :occasion state-change
            :compatibility-actions ((icon open-object))))))))))

(ert-deftest emacsvox-eat-process-start-seeds-the-first-public-screen ()
  "A normal EAT process makes its first rendered output comparable."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (process (make-symbol "seeded-process"))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 24 4)
            (emacsvox-eat--process-started process)
            (should
             (equal (plist-get emacsvox-eat--screen-snapshot :rows)
                    '("")))
            (emacsvox-eat-test--deliver-screen eat-terminal "first\r\n")
            (should (equal (mapcar #'car submissions) '("first"))))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-process-exit-flushes-live-output-before-lifecycle ()
  "Selected live-follow output survives EAT's short process exit boundary."
  (with-temp-buffer
    (let* ((process (make-symbol "short-process"))
           (emacsvox-eat--generation 3)
           (emacsvox-eat--active-process process)
           (emacsvox-eat--update-serial 7)
           (emacsvox-eat--quiescence-timer t)
           (emacsvox-eat--pending-follow-live-p t)
           (emacsvox-eat--pending-automatic-p t)
           (emacsvox-eat--pending-screen-baseline
            '(:generation 3 :rows ("") :text ""))
           (emacsvox-eat--pending-screen-diff
            '(:text-changed t :size-changed nil
              :alternate-screen-changed nil
              :old-rows ("") :new-rows ("final output" "")
              :row-change
              (:start 0 :old-end 0 :new-end 1
               :old-rows nil :new-rows ("final output"))))
           (emacsvox-eat--screen-snapshot
            '(:generation 3 :cursor-row 1 :alternate-screen nil))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'process-status) (lambda (_) 'exit))
                ((symbol-function 'process-exit-status) (lambda (_) 0))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (setq submissions
                         (append submissions (list (list content arguments)))))))
        (emacsvox-eat--process-exited process))
      (should
       (equal (mapcar #'car submissions)
              '("final output" "Terminal process exited")))
      (should (= emacsvox-eat--generation 4))
      (should-not emacsvox-eat--quiescence-timer)
      (should-not emacsvox-eat--pending-screen-diff))))

(ert-deftest emacsvox-eat-process-exit-preserves-live-position-before-final-output ()
  "EAT can render a dying process's last bytes without moving window point."
  (skip-unless (and (executable-find "sh") (executable-find "stty")))
  (dolist (context '(live scrollback background quiet))
    (ert-info ((symbol-name context))
      (save-window-excursion
        (let ((other (current-buffer))
              (buffer (generate-new-buffer " *EAT final output*"))
              process speech)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-eat--submit)
                         (lambda (text &rest _) (push text speech))))
                (switch-to-buffer buffer)
                (eat-mode)
                (setq-local eat-enable-shell-prompt-annotation nil
                            eat-enable-auto-line-mode nil)
                (eat-exec buffer "EAT-final" (executable-find "sh") nil
                          '("-c" "stty -echo; printf 'first\\n'; read reply; printf 'last\\ntail'; exit 7"))
                (setq process (get-buffer-process buffer))
                (set-process-query-on-exit-flag process nil)
                (should (emacsvox-eat-test--wait-until
                         process (lambda () (member "first" speech))))
                (setq speech nil)
                (pcase context
                  ('scrollback (goto-char (point-min)))
                  ('background (switch-to-buffer other))
                  ('quiet (setq-local emacsvox-eat-autospeak nil)))
                ;; Hold the output for the exit callback to drain.
                (let ((eat-minimum-latency 1.0) (eat-maximum-latency 1.0))
                  (process-send-string process "\n")
                  (should (emacsvox-eat-test--wait-until
                           nil (lambda () (not (buffer-local-value 'eat-terminal buffer))))))
                (with-current-buffer buffer
                  (should (string-match-p "last\ntail" (buffer-string)))
                  (should-not emacsvox-eat--quiescence-timer))
                (should (equal (nreverse speech)
                               (pcase context
                                 ('live '("last\ntail" "Terminal process exited with status 7"))
                                 ('scrollback '("Terminal process exited with status 7"))
                                 (_ nil)))))
            (when (and process (process-live-p process)) (delete-process process))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest emacsvox-eat-process-exit-does-not-flush-scrollback-output ()
  "Exit cannot promote output observed while the selected window reviewed history."
  (with-temp-buffer
    (let* ((process (make-symbol "reviewed-process"))
           (emacsvox-eat--generation 2)
           (emacsvox-eat--active-process process)
           (emacsvox-eat--update-serial 4)
           (emacsvox-eat--quiescence-timer t)
           (emacsvox-eat--pending-follow-live-p nil)
           (emacsvox-eat--pending-screen-diff '(:text-changed t))
           (emacsvox-eat--screen-snapshot '(:cursor-row 1))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'process-status) (lambda (_) 'exit))
                ((symbol-function 'process-exit-status) (lambda (_) 0))
                ((symbol-function 'emacsvox-eat--screen-quiesced)
                 (lambda (&rest _) (push "private output" submissions)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest _)
                   (push content submissions))))
        (emacsvox-eat--process-exited process))
      (should (equal submissions '("Terminal process exited"))))))

(ert-deftest emacsvox-eat-process-exit-discards-background-pending-output ()
  "Exit cannot disclose a burst after its terminal loses selection."
  (with-temp-buffer
    (let* ((process (make-symbol "background-short-process"))
           (emacsvox-eat--generation 2)
           (emacsvox-eat--active-process process)
           (emacsvox-eat--update-serial 4)
           (emacsvox-eat--quiescence-timer t)
           (emacsvox-eat--pending-follow-live-p t)
           (emacsvox-eat--pending-screen-diff '(:text-changed t))
           presented)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-eat--screen-quiesced)
                 (lambda (&rest _) (setq presented t)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (setq presented t))))
        (emacsvox-eat--process-exited process))
      (should-not presented)
      (should (= emacsvox-eat--generation 3))
      (should-not emacsvox-eat--quiescence-timer))))

(ert-deftest emacsvox-eat-eshell-visual-lifecycle-is-distinct ()
  "A normal EAT buffer linked to Eshell identifies its visual-command boundary."
  (let ((parent (generate-new-buffer " *emacsvox-eat-visual-parent*")))
    (unwind-protect
        (with-temp-buffer
          (let* ((process (make-symbol "visual-process"))
                 submissions)
            ;; EAT marks the parent buffer locally in the visual terminal.
            (setq-local eshell-parent-buffer parent)
            (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                       (lambda () t))
                      ((symbol-function 'process-status) (lambda (_) 'exit))
                      ((symbol-function 'process-exit-status) (lambda (_) 0))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (content &rest _)
                         (setq submissions
                               (append submissions (list content))))))
              (emacsvox-eat--process-started process)
              ;; Origin is generation state; parent loss cannot relabel exit.
              (kill-buffer parent)
              (emacsvox-eat--process-exited process))
            (should
             (equal submissions
                    '("Eshell visual command started"
                      "Eshell visual command exited")))))
      (when (buffer-live-p parent) (kill-buffer parent)))))

(ert-deftest emacsvox-eat-eshell-lifecycle-is-shared-without-start-chatter ()
  "Embedded Eshell processes share state while each command start stays quiet."
  (with-temp-buffer
    (setq major-mode 'eshell-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          process
          submissions)
      (unwind-protect
          (progn
            (setq process
                  (make-pipe-process
                   :name "emacsvox-eat-eshell-lifecycle"
                   :buffer (current-buffer) :noquery t))
            (eat-term-resize eat-terminal 24 4)
            (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                       (lambda () t))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (content &rest arguments)
                         (push (list content arguments) submissions))))
              (emacsvox-eat--eshell-process-started)
              (should (= emacsvox-eat--generation 1))
              (should (eq emacsvox-eat--active-process process))
              (should emacsvox-eat--eshell-output-owned-p)
              (should emacsvox-eat--screen-snapshot)
              (should-not submissions)
              (cl-letf (((symbol-function 'process-status)
                         (lambda (candidate)
                           (should (eq candidate process))
                           'exit))
                        ((symbol-function 'process-exit-status)
                         (lambda (candidate)
                           (should (eq candidate process))
                           0)))
                (emacsvox-eat--eshell-process-exited)))
            (should (= emacsvox-eat--generation 2))
            (should-not emacsvox-eat--active-process)
            (should emacsvox-eat--eshell-output-owned-p)
            (should-not emacsvox-eat--screen-snapshot)
            (should
             (equal (mapcar #'car submissions)
                    '("Terminal process exited")))
            (emacsvox-eat--eshell-prompt-ready)
            (should-not emacsvox-eat--eshell-output-owned-p))
        (when (and process (process-live-p process))
          (delete-process process))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-eshell-update-speaks-one-rendered-output-transaction ()
  "The shared hook presents EAT-rendered Eshell output once and ignores resize."
  (with-temp-buffer
    (setq major-mode 'eshell-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 30 5)
            (emacsvox-eat--setup-buffer-state)
            (should (emacsvox-eat--terminal-buffer-p))
            (setq emacsvox-eat--screen-snapshot
                  (emacsvox-eat--capture-screen))
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\r\none\r\ntwo\r\n")
            (should (= (length submissions) 1))
            (should (equal (caar submissions) "one\ntwo"))
            (should
             (equal
              (plist-get (cadar submissions) :facts)
              '(:role command-output
                :command-interaction-kind shell
                :events (command-output-received))))
            (eat-term-resize eat-terminal 40 6)
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst)
            (should (= (length submissions) 1)))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-real-eshell-process-is-singular-and-restores-generic-hook ()
  "A disposable EAT-backed Eshell command has one output owner end to end."
  (require 'emacsvox-eshell)
  (let ((buffer (generate-new-buffer " *emacsvox-eat-real-eshell*"))
        (was-enabled eat-eshell-mode)
        submissions
        generic-output-calls
        started)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          ;; Eshell's banner is outside this test's output transaction.  Keep
          ;; its ordinary speech path from starting a real server and leaking
          ;; that process into later tests in the shared ERT run.
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-speak-region) #'ignore)
                    ((symbol-function 'tts-speak) #'ignore))
            (eshell-mode))
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list (substring-no-properties content)
                                   arguments)
                             submissions)))
                    ((symbol-function 'emacsvox-speak-region)
                     (lambda (&rest arguments)
                       (push arguments generic-output-calls)))
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts-speak) #'ignore))
            (unless was-enabled (eat-eshell-mode 1))
            (goto-char (point-max))
            (insert
             (concat
              "python3 -c \"import time;print(111);print(222);"
              "time.sleep(.1)\""))
            (eshell-send-input)
            (setq started (not (null eat-terminal)))
            (should
             (emacsvox-eat-test--wait-until
              nil
              (lambda ()
                (when eat-terminal (setq started t))
                (and started (null eat-terminal)))
              5.0))
            (should started)
            (should-not eat-terminal)
            (should-not generic-output-calls)
            (should
             (equal
              (mapcar #'car (nreverse submissions))
              '("111\n222" "Terminal process exited")))
            (should
             (memq #'emacsvox-eshell-speak-output
                   eshell-output-filter-functions))
            (should (string-match-p "111\n222" (buffer-string)))
            (should (= emacsvox-eat--generation 2))
            (should-not emacsvox-eat--eshell-output-owned-p)
            (should-not emacsvox-eat--active-process)))
      (when (buffer-live-p buffer)
        (when-let* ((process (get-buffer-process buffer))
                    ((process-live-p process)))
          (delete-process process))
        (kill-buffer buffer))
      (when (and (not was-enabled) eat-eshell-mode)
        (eat-eshell-mode -1)))))

(ert-deftest emacsvox-eat-real-eshell-visual-command-flushes-short-output ()
  "A disposable visual command speaks start, final output, and exit once."
  (require 'em-term)
  (let ((parent (generate-new-buffer " *emacsvox-eat-visual-eshell*"))
        (was-enabled eat-eshell-visual-command-mode)
        (eshell-destroy-buffer-when-process-dies nil)
        ;; Keep the ordinary timer pending so this deterministically exercises
        ;; the exit-time flush rather than winning a scheduling race.
        (emacsvox-eat--quiescence-delay 5.0)
        (emacsvox-eat--quiescence-maximum-delay 5.0)
        visual-buffer
        process
        submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer parent)
          ;; Do not let the unrelated Eshell banner initialize a real speech
          ;; process which would contaminate later capability tests.
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-speak-region) #'ignore)
                    ((symbol-function 'tts-speak) #'ignore))
            (eshell-mode))
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (setq submissions
                             (append
                              submissions
                              (list
                               (list
                                (substring-no-properties content)
                                arguments))))))
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts-speak) #'ignore))
            (unless was-enabled (eat-eshell-visual-command-mode 1))
            (eshell-exec-visual
             "python3" "-c"
             (concat
              "import time;time.sleep(.2);print(333);"
              "time.sleep(.02)"))
            ;; EAT deliberately restores Lisp's current buffer to the Eshell
            ;; parent, while leaving the selected window on the visual buffer.
            (setq visual-buffer (window-buffer (selected-window)))
            (should-not (eq visual-buffer parent))
            (with-current-buffer visual-buffer
              (setq process (get-buffer-process visual-buffer))
              (should (process-live-p process))
              (should (eq eshell-parent-buffer parent))
              ;; A resize-only update is retained but remains silent.
              (eat-term-resize eat-terminal 42 6)
              (eat-term-redisplay eat-terminal)
              (emacsvox-eat-update-hook)
              (emacsvox-eat-test--finish-screen-burst))
            (should
             (equal (mapcar #'car submissions)
                    '("Eshell visual command started")))
            (should
             (emacsvox-eat-test--wait-until
              nil
              (lambda ()
                (and (buffer-live-p visual-buffer)
                     (with-current-buffer visual-buffer
                       (null eat-terminal))))
              5.0))
            (should (buffer-live-p visual-buffer))
            (should
             (equal
              (mapcar #'car submissions)
              '("Eshell visual command started"
                "333"
                "Eshell visual command exited")))
            (with-current-buffer visual-buffer
              (should (= emacsvox-eat--generation 2))
              (should-not emacsvox-eat--quiescence-timer)
              (should-not emacsvox-eat--pending-screen-diff))))
      (when (and process (process-live-p process))
        (delete-process process))
      (when (buffer-live-p visual-buffer) (kill-buffer visual-buffer))
      (when (buffer-live-p parent) (kill-buffer parent))
      (when (and (not was-enabled) eat-eshell-visual-command-mode)
        (eat-eshell-visual-command-mode -1)))))

(ert-deftest emacsvox-eat-eshell-background-update-remains-private ()
  "An embedded terminal retains background output without speaking content."
  (with-temp-buffer
    (setq major-mode 'eshell-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions)
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 4)
            (emacsvox-eat--setup-buffer-state)
            (setq emacsvox-eat--screen-snapshot
                  (emacsvox-eat--capture-screen))
            (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                       (lambda () nil))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (&rest arguments)
                         (push arguments submissions))))
              (eat-term-process-output eat-terminal "private\r\n")
              (eat-term-redisplay eat-terminal)
              (emacsvox-eat-update-hook))
            (should-not submissions)
            (should
             (string-match-p
              "private" (plist-get emacsvox-eat--screen-snapshot :text)))
            (should-not emacsvox-eat--quiescence-timer))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-background-lifecycle-is-private-by-default ()
  "Background process lifecycle advances state without disclosing content."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 0)
          submissions
          (process (make-symbol "background-process")))
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-eat--process-started process)
        (emacsvox-eat--process-exited process))
      (should (= emacsvox-eat--generation 2))
      (should-not emacsvox-eat--active-process)
      (should-not submissions))))

(ert-deftest emacsvox-eat-signalled-process-uses-warning-lifecycle ()
  "A signalled terminal process is distinct from a normal exit."
  (with-temp-buffer
    (let* ((process (make-symbol "signalled-process"))
           (emacsvox-eat--generation 1)
           (emacsvox-eat--active-process process)
           submission)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'process-status)
                 (lambda (_process) 'signal))
                ((symbol-function 'process-exit-status)
                 (lambda (_process) 9))
                ((symbol-function 'emacsvox-aural-compatibility-icon)
                 (lambda (icon) (list 'icon icon)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (setq submission (list content arguments)))))
        (emacsvox-eat--process-exited process))
      (should
       (equal
        submission
        '("Terminal process ended by signal 9"
          (:facts
           (:role command-interaction
            :command-interaction-kind shell
            :events (command-process-exited)
            :command-operation process-exit
            :command-exit-status 9)
           :module eat
           :occasion notification
           :compatibility-actions ((icon warn-user)))))))))

(ert-deftest emacsvox-eat-output-uses-one-native-bounded-transaction ()
  "Terminal rows use command-output semantics, sanitization, and hard caps."
  (let ((emacsvox-eat--maximum-output-lines 2)
        (emacsvox-eat--maximum-output-characters 20)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (push (list content arguments) submissions))))
      (emacsvox-eat--present-output-rows
       (list (concat "one" (string 1) "unsafe")
             "second line is deliberately long"
             "third")))
    (should (= (length submissions) 1))
    (let ((content (caar submissions))
          (arguments (cadar submissions)))
      (should (equal content
                     "one unsafe\nsecond li … output truncated\n1 additional line not spoken"))
      (should
       (equal
        arguments
        '(:facts
          (:role command-output
           :command-interaction-kind shell
           :events (command-output-received))
          :module eat
          :occasion continuous
          :compatibility-actions nil))))))

(ert-deftest emacsvox-eat-return-interrupts-main-only ()
  "Return stops main speech and its pending work without touching notifications."
  (with-temp-buffer
    (let ((eat-terminal t)
          (tts-speaker-process 'main)
          (tts-notify-process 'notifications)
          (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
          stopped)
      (dolist (owner '(main notifications))
        (puthash owner (emacsvox-aural--make-pending-delivery
                        :owner owner :sequence 1)
                 emacsvox-aural--pending-deliveries))
      (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () t))
                ((symbol-function 'tts--interrupt-process)
                 (lambda (owner &rest _) (push owner stopped))))
        (dolist (event '(13 10 return linefeed))
          (emacsvox--advice-eat-self-input-before 1 event))
        (should (equal stopped '(main main main main)))
        (should-not (gethash 'main emacsvox-aural--pending-deliveries))
        (should (gethash 'notifications emacsvox-aural--pending-deliveries))))))

(ert-deftest emacsvox-eat-return-does-not-stop-for-background-or-empty-input ()
  "Background input, absent terminals and zero repeats do not stop speech."
  (with-temp-buffer
    (let ((eat-terminal t) foreground stopped)
      (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                 (lambda () foreground))
                ((symbol-function 'tts-stop) (lambda (&rest _) (setq stopped t))))
        (emacsvox--advice-eat-self-input-before 1 13)
        (setq foreground t eat-terminal nil)
        (emacsvox--advice-eat-self-input-before 1 13)
        (setq eat-terminal t)
        (emacsvox--advice-eat-self-input-before 0 13)
        (should-not stopped)))))

(ert-deftest emacsvox-eat-line-submit-stops-only-sent-newlines ()
  "Line input interrupts when sending a newline, not when editing scrollback."
  (with-temp-buffer
    (insert "old\ndraft")
    (let ((eat-terminal t) (foreground t) (stops 0))
      (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                 (lambda () foreground))
                ((symbol-function 'eat-term-end) (lambda (_) 5))
                ((symbol-function 'tts-stop)
                 (lambda (&optional all) (should-not all) (cl-incf stops))))
        (emacsvox--advice-eat-line-send-input-before)
        (should (= stops 1))
        (emacsvox--advice-eat-line-send-input-before t)
        (goto-char 1)
        (emacsvox--advice-eat-line-send-input-before)
        (goto-char (point-max))
        (setq foreground nil)
        (emacsvox--advice-eat-line-send-input-before)
        (should (= stops 1))))))

(ert-deftest emacsvox-eat-ed-return-stops-before-next-line ()
  "Real ed input interrupts the preceding response in both terminal input modes."
  (skip-unless (executable-find "ed"))
  (let ((file (make-temp-file "emacsvox-eat-ed-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "First line for terminal reading.\nSecond line for terminal reading.\n"))
          (dolist (mode '(eat-line-mode eat-semi-char-mode))
            (let ((buffer (generate-new-buffer " *EAT ed submit test*"))
                  process events)
              (unwind-protect
                  (save-window-excursion
                    (switch-to-buffer buffer)
                    (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                               (lambda () t))
                              ((symbol-function 'emacsvox-eat--following-live-p)
                               (lambda () t))
                              ((symbol-function 'emacsvox-icon) #'ignore)
                              ((symbol-function 'emacsvox-speak-this-char) #'ignore)
                              ((symbol-function 'tts--interrupt-process)
                               (lambda (_owner &rest _) (push 'stop events)))
                              ((symbol-function 'emacsvox-eat--submit)
                               (lambda (text facts occasion &rest _)
                                 (when (eq (plist-get facts :role) 'command-output)
                                   (should (eq occasion 'continuous))
                                   (push text events)))))
                      (eat-mode)
                      (setq-local eat-enable-shell-prompt-annotation nil
                                  eat-enable-auto-line-mode nil)
                      (eat-exec buffer "EAT-ed-test" (executable-find "sh") nil
                                (list "-c" "printf 'READY> '; exec \"$1\" -s \"$2\""
                                      "ed-test" (executable-find "ed") file))
                      (setq process (get-buffer-process buffer))
                      (set-process-query-on-exit-flag process nil)
                      (should (emacsvox-eat-test--wait-until
                               process (lambda () (string-suffix-p
                                                   "READY> " (emacsvox-eat-test--screen-text)))))
                      (should (emacsvox-eat-test--wait-until
                               process (lambda () (null emacsvox-eat--quiescence-timer))))
                      (funcall mode)
                      (setq events nil)
                      (if (eq mode 'eat-line-mode)
                          (progn (goto-char (point-max)) (insert "1p")
                                 (eat-line-send-input))
                        (eat-self-input 1 ?1)
                        (eat-self-input 1 ?p)
                        (eat-self-input 1 13))
                      (unless (emacsvox-eat-test--wait-until
                               process
                               (lambda () (member "First line for terminal reading." events)))
                        (ert-fail (list mode events (emacsvox-eat-test--screen-text))))
                      (should (equal (reverse events)
                                     '(stop "First line for terminal reading.")))
                      (setq events nil)
                      (if (eq mode 'eat-line-mode)
                          (eat-line-send-input)
                        (eat-self-input 1 13))
                      (should (emacsvox-eat-test--wait-until
                               process
                               (lambda () (member "Second line for terminal reading." events))))
                      (should (equal (reverse events)
                                     '(stop "Second line for terminal reading.")))))
                (when (process-live-p process) (delete-process process))
                (when (buffer-live-p buffer) (kill-buffer buffer))))))
      (delete-file file))))

(ert-deftest emacsvox-eat-output-suppresses-empty-presentations ()
  "Whitespace-only terminal changes do not submit empty speech."
  (let (submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest arguments) (push arguments submissions))))
      (emacsvox-eat--present-output-rows '("" "   ")))
    (should-not submissions)))

(ert-deftest emacsvox-eat-terse-suppresses-routine-output-but-retains-it ()
  "Terse terminals retain output and status without automatic speech."
  (with-temp-buffer
    (let* ((emacsvox-eat-verbosity 'terse)
           (output-diff
            '(:text-changed t :size-changed nil
              :alternate-screen-changed nil
              :old-rows ("$ command")
              :new-rows ("$ command" "result" "$ ")
              :row-change
              (:start 1 :old-end 1 :new-end 3 :old-rows nil
               :new-rows ("result" "$ "))))
           (output-snapshot '(:cursor-row 2 :alternate-screen nil))
           (status-diff
            '(:text-changed t :user-input nil :size-changed nil
              :alternate-screen-changed nil
              :row-change
              (:start 0 :old-rows ("Progress 10%")
               :new-rows ("Progress 20%"))))
           (status-snapshot '(:cursor-row 0 :alternate-screen nil))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-eat--screen-quiesced output-diff output-snapshot)
        (emacsvox-eat--screen-quiesced status-diff status-snapshot)
        (should-not submissions)
        (should (eq emacsvox-eat--last-screen-diff status-diff))
        (should (equal emacsvox-eat--last-status-text "Progress 20%"))
        (setq emacsvox-eat-verbosity 'normal)
        (emacsvox-eat--screen-quiesced output-diff output-snapshot))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "result")))))

(ert-deftest emacsvox-eat-output-classifier-excludes-the-prompt-row ()
  "Only newly inserted complete main-screen rows before the cursor qualify."
  (let* ((diff
          '(:text-changed t :size-changed nil
            :alternate-screen-changed nil
            :old-rows ("$ command")
            :new-rows ("$ command" "one" "two" "$ ")
            :row-change
            (:start 1 :old-end 1 :new-end 4 :old-rows nil
             :new-rows ("one" "two" "$ "))))
         (snapshot '(:cursor-row 3 :alternate-screen nil)))
    (should
     (equal (emacsvox-eat--complete-output-rows diff snapshot)
            '("one" "two")))
    (dolist (change '(:size-changed :alternate-screen-changed))
      (let ((changed (copy-tree diff)))
        (setf (plist-get changed change) t)
        (should-not
         (emacsvox-eat--complete-output-rows changed snapshot))))
    (let ((alternate (copy-tree snapshot)))
      (setf (plist-get alternate :alternate-screen) t)
      (should-not (emacsvox-eat--complete-output-rows diff alternate)))
    (let ((replacement (copy-tree diff)))
      (setf (plist-get replacement :old-rows) '("old status")
            (plist-get replacement :new-rows) '("new status")
            (plist-get (plist-get replacement :row-change) :start) 0
            (plist-get (plist-get replacement :row-change) :old-rows)
            '("old status")
            (plist-get (plist-get replacement :row-change) :new-rows)
            '("new status")
            (plist-get snapshot :cursor-row) 1)
      (should-not
       (emacsvox-eat--complete-output-rows replacement snapshot)))))

(ert-deftest emacsvox-eat-output-classifier-skips-final-input-echo ()
  "A final echoed character does not hide output submitted in the same burst."
  (let* ((diff
          '(:text-changed t :user-input (1 100 200.0)
            :size-changed nil :alternate-screen-changed nil
            :old-rows ("earlier" "$ no-such-comman")
            :new-rows
            ("earlier" "$ no-such-command"
             "no-such-command: command not found" "$ ")
            :row-change
            (:start 1 :old-end 2 :new-end 4
             :old-rows ("$ no-such-comman")
             :new-rows
             ("$ no-such-command"
              "no-such-command: command not found" "$ "))))
         (snapshot '(:cursor-row 3 :alternate-screen nil)))
    (should
     (equal
      (emacsvox-eat--complete-output-rows diff snapshot)
      '("no-such-command: command not found")))
    (setf (plist-get diff :user-input) nil)
    (should-not (emacsvox-eat--complete-output-rows diff snapshot))
    (setf (plist-get diff :user-input) '(1 100 200.0)
          (car (plist-get (plist-get diff :row-change) :new-rows))
          "$ unrelated repaint")
    (should-not (emacsvox-eat--complete-output-rows diff snapshot))))

(ert-deftest emacsvox-eat-output-classifier-replaces-empty-placeholder ()
  "Output replacing a trailing empty row does not replay earlier output."
  (let* ((prompt "$ ")
         (old-rows
          (list "" prompt "$ first" "first: command not found"
                "$ second" ""))
         (new-rows
          (list "" prompt "$ first" "first: command not found"
                "$ second" "second: command not found" prompt))
         (diff
          (list
           :text-changed t :user-input nil
           :size-changed nil :alternate-screen-changed nil
           :old-rows old-rows :new-rows new-rows
           :row-change
           (list :start 5 :old-end 6 :new-end 7
                 :old-rows '("")
                 :new-rows
                 (list "second: command not found" prompt))))
         (snapshot '(:cursor-row 6 :alternate-screen nil)))
    ;; The shared empty row is not evidence that the whole screen scrolled.
    (should
     (= (emacsvox-eat--suffix-prefix-row-overlap old-rows new-rows) 1))
    (should
     (equal
      (emacsvox-eat--complete-output-rows diff snapshot)
      '("second: command not found")))))

(ert-deftest emacsvox-eat-output-row-overlap-is-linear-and-scroll-aware ()
  "Row overlap recognizes the unchanged suffix shifted to the screen top."
  (should
   (= (emacsvox-eat--suffix-prefix-row-overlap
       '("old" "same" "same" "$ command")
       '("same" "same" "$ command" "output" "$ "))
      3))
  (should
   (= (emacsvox-eat--suffix-prefix-row-overlap
       '("a" "b") '("different" "rows"))
      0))
  (should
   (= (emacsvox-eat--suffix-prefix-row-overlap nil '("new")) 0))
  (should
   (= (emacsvox-eat--suffix-prefix-row-overlap '("old") nil) 0)))

(ert-deftest emacsvox-eat-output-classifier-handles-scroll-without-repetition ()
  "A shifted visible screen presents only rows following its old suffix."
  (let* ((diff
          '(:text-changed t :size-changed nil
            :alternate-screen-changed nil
            :old-rows ("history one" "history two" "$ command")
            :new-rows ("history two" "$ command" "result" "$ ")
            :row-change
            (:start 0 :old-end 3 :new-end 4
             :old-rows ("history one" "history two" "$ command")
             :new-rows ("history two" "$ command" "result" "$ "))))
         (snapshot '(:cursor-row 3 :alternate-screen nil)))
    (should
     (equal (emacsvox-eat--complete-output-rows diff snapshot)
            '("result")))
    (let ((repaint (copy-tree diff)))
      (setf (plist-get repaint :new-rows)
            '("new heading" "new body" "$ ")
            (plist-get (plist-get repaint :row-change) :new-rows)
            '("new heading" "new body" "$ "))
      (should-not
       (emacsvox-eat--complete-output-rows repaint snapshot)))))

(ert-deftest emacsvox-eat-status-classifier-is-conservative ()
  "Only recognizable, non-input same-row main-screen updates are status."
  (let* ((diff
          '(:text-changed t :user-input nil :size-changed nil
            :alternate-screen-changed nil
            :row-change
            (:start 0 :old-rows ("Progress 0%")
             :new-rows ("Progress 10%"))))
         (snapshot '(:cursor-row 0 :alternate-screen nil)))
    (should
     (equal (emacsvox-eat--status-row diff snapshot) "Progress 10%"))
    (dolist (change '(:user-input :size-changed :alternate-screen-changed))
      (let ((changed (copy-tree diff)))
        (setf (plist-get changed change) t)
        (should-not (emacsvox-eat--status-row changed snapshot))))
    (let ((alternate (copy-tree snapshot)))
      (setf (plist-get alternate :alternate-screen) t)
      (should-not (emacsvox-eat--status-row diff alternate)))
    (let ((ordinary (copy-tree diff)))
      (setf (plist-get (plist-get ordinary :row-change) :new-rows)
            '("ordinary replacement"))
      (should-not (emacsvox-eat--status-row ordinary snapshot)))))

(ert-deftest emacsvox-eat-prompt-status-recognizes-only-public-eat-faces ()
  "Nested margin display data maps only EAT's documented prompt faces."
  (dolist
      (case
       '((eat-shell-prompt-annotation-running . running)
         (eat-shell-prompt-annotation-success . success)
         (eat-shell-prompt-annotation-failure . failure)))
    (should
     (eq
      (emacsvox-eat--prompt-status-in-display
       (emacsvox-eat-test--prompt-before-string (car case)))
      (cdr case))))
  (should-not
   (emacsvox-eat--prompt-status-in-display
    (emacsvox-eat-test--prompt-before-string 'error)))
  (should-not
   (emacsvox-eat--prompt-status-in-display
    '((margin left-margin) "untrusted X"))))

(ert-deftest emacsvox-eat-screen-snapshot-captures-public-prompt-overlay ()
  "The latest visible EAT-faced margin overlay becomes data-only status."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          overlay)
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output eat-terminal "$ ")
            (eat-term-redisplay eat-terminal)
            (let ((beginning
                   (marker-position
                    (eat-term-display-beginning eat-terminal))))
              (setq overlay (make-overlay beginning (1+ beginning))))
            (dolist
                (case
                 '((eat-shell-prompt-annotation-running . running)
                   (eat-shell-prompt-annotation-success . success)
                   (eat-shell-prompt-annotation-failure . failure)))
              (overlay-put
               overlay 'before-string
               (emacsvox-eat-test--prompt-before-string (car case)))
              (should
               (eq (plist-get (emacsvox-eat--capture-screen) :prompt-status)
                   (cdr case))))
            (overlay-put
             overlay 'before-string
             (emacsvox-eat-test--prompt-before-string 'error))
            (should-not
             (plist-get (emacsvox-eat--capture-screen) :prompt-status))
            (should-not
             (emacsvox-eat--capture-prompt-status
              (marker-position (eat-term-display-beginning eat-terminal))
              (marker-position (eat-term-end eat-terminal))
              (marker-position (eat-term-display-cursor eat-terminal))
              t)))
        (when overlay (delete-overlay overlay))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-diff-classifies-prompt-status-independently ()
  "Prompt annotation changes remain distinct from text and style changes."
  (let* ((old (emacsvox-eat-test--screen "$ " 30 4))
         (new (copy-tree old)))
    (setq old (plist-put old :prompt-status 'success)
          new (plist-put new :prompt-status 'failure))
    (let ((diff (emacsvox-eat--screen-diff old new)))
      (should (plist-get diff :prompt-status-changed))
      (should (eq (plist-get diff :old-prompt-status) 'success))
      (should (eq (plist-get diff :new-prompt-status) 'failure))
      (should (equal (plist-get diff :changes) '(prompt-status)))
      (should-not (plist-get diff :text-changed))
      (should-not (plist-get diff :style-changed)))
    (setf (plist-get old :prompt-status) 'failure)
    (should (plist-get (emacsvox-eat--screen-diff old new) :unchanged))))

(ert-deftest emacsvox-eat-prompt-status-policy-retains-all-and-bounds-speech ()
  "Failures are automatic; success requires verbose mode and prior activity."
  (with-temp-buffer
    (let ((snapshot '(:cursor-row 0 :alternate-screen nil))
          submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-eat--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status success :new-prompt-status failure)
         snapshot)
        (should (equal emacsvox-eat--last-status-text "Shell command failed"))
        (should (equal (caar submissions) "Shell command failed"))
        (should
         (equal
          (plist-get (cadar submissions) :facts)
          '(:role command-interaction
            :command-interaction-kind shell
            :events (operation-failed))))
        (should (eq (plist-get (cadar submissions) :occasion) 'notification))
        (setq submissions nil)
        (emacsvox-eat--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status failure :new-prompt-status running)
         snapshot)
        (should (equal emacsvox-eat--last-status-text "Shell command running"))
        (should-not submissions)
        (emacsvox-eat--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status running :new-prompt-status success)
         snapshot)
        (should (equal emacsvox-eat--last-status-text
                       "Shell command succeeded"))
        (should-not submissions)
        (setq emacsvox-eat-verbosity 'verbose)
        (emacsvox-eat--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status running :new-prompt-status success)
         snapshot)
        (should (equal (caar submissions) "Shell command succeeded"))
        (should
         (equal
          (plist-get (cadar submissions) :facts)
          '(:role command-interaction
            :command-interaction-kind shell
            :events (operation-completed))))
        (setq submissions nil)
        ;; Initial successful prompts do not create startup chatter.
        (emacsvox-eat--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status nil :new-prompt-status success)
         snapshot)
        (should-not submissions)))))

(ert-deftest emacsvox-eat-real-prompt-overlay-failure-follows-observer-path ()
  "A public EAT-faced overlay change yields one semantic failure transaction."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          overlay
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output eat-terminal "$ ")
            (eat-term-redisplay eat-terminal)
            (let ((beginning
                   (marker-position
                    (eat-term-display-beginning eat-terminal))))
              (setq overlay (make-overlay beginning (1+ beginning))))
            (overlay-put
             overlay 'before-string
             (emacsvox-eat-test--prompt-before-string
              'eat-shell-prompt-annotation-success))
            (setq emacsvox-eat--screen-snapshot
                  (emacsvox-eat--capture-screen))
            (overlay-put
             overlay 'before-string
             (emacsvox-eat-test--prompt-before-string
              'eat-shell-prompt-annotation-failure))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst)
            (should (equal (mapcar #'car submissions)
                           '("Shell command failed")))
            (should
             (eq (plist-get emacsvox-eat--screen-snapshot :prompt-status)
                 'failure)))
        (when overlay (delete-overlay overlay))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-application-status-is-retained-but-not-automatic ()
  "Only styled bottom-row application status qualifies for explicit review."
  (let* ((diff
          '(:text-changed t :user-input t :size-changed nil
            :alternate-screen-changed nil
            :row-change
            (:start 1 :old-rows ("NORMAL")
             :new-rows ("-- INSERT --"))))
         (snapshot
          '(:text "alpha\n-- INSERT --"
            :rows ("alpha" "-- INSERT --")
            :styles
            ((6 18
              (:face (:attributes ((:background . "selected")))
               :traits (background-color))))
            :cursor-row 0 :alternate-screen t)))
    (should-not (emacsvox-eat--status-row diff snapshot))
    (should
     (equal (emacsvox-eat--application-status-row diff snapshot)
            "-- INSERT --"))
    (should
     (equal (emacsvox-eat--retained-status-row diff snapshot)
            "-- INSERT --"))
    (let ((unstyled (copy-tree snapshot)))
      (setf (plist-get unstyled :styles) nil)
      (should-not (emacsvox-eat--application-status-row diff unstyled)))
    (let ((cursor-status (copy-tree snapshot)))
      (setf (plist-get cursor-status :cursor-row) 1)
      (should-not
       (emacsvox-eat--application-status-row diff cursor-status)))
    (let ((ordinary (copy-tree diff)))
      (setf (plist-get (plist-get ordinary :row-change) :new-rows)
            '("Selected"))
      (should-not (emacsvox-eat--application-status-row ordinary snapshot)))
    (let ((resized (copy-tree diff)))
      (setf (plist-get resized :size-changed) t)
      (should-not (emacsvox-eat--application-status-row resized snapshot)))))

(ert-deftest emacsvox-eat-status-is-rate-limited-and-replaceable ()
  "Intermediate progress is throttled while completion remains immediate."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 4)
          (emacsvox-eat--last-status-spoken-at 0.0)
          (times '(100.0 100.5 100.6))
          submissions)
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional _) (pop times)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-eat--present-status "Progress 10%")
        (emacsvox-eat--present-status "Progress 20%")
        (emacsvox-eat--present-status "Progress 100%"))
      (setq submissions (nreverse submissions))
      (should
       (equal (mapcar #'car submissions)
              '("Progress 10%" "Progress 100%")))
      (should (equal emacsvox-eat--last-status-text "Progress 100%"))
      (let* ((oldest-arguments (cadr (car submissions)))
             (newest-arguments (cadr (car (last submissions))))
             (oldest-key
              (plist-get oldest-arguments :replacement-key))
             (newest-key
              (plist-get newest-arguments :replacement-key)))
        (should
         (eq (plist-get newest-arguments :delivery-policy) 'replaceable))
        (should (equal oldest-key newest-key))
        (should (equal (butlast newest-key 2) '(eat status)))
        (should (= (car (last newest-key)) 4))))))

(ert-deftest emacsvox-eat-metadata-is-retained-below-verbose ()
  "Normal and terse terminals retain metadata without announcing it."
  (dolist (verbosity '(terse normal))
    (with-temp-buffer
      (let ((emacsvox-eat-verbosity verbosity)
            submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest arguments) (push arguments submissions))))
          (emacsvox-eat--screen-quiesced
           '(:title-changed t :cwd-changed t)
           '(:generation 3 :title "Router" :cwd "/srv/config/")))
        (should-not submissions)
        (should
         (equal
          (plist-get emacsvox-eat--last-metadata-change :generation) 3))
        (should
         (equal
          (plist-get emacsvox-eat--last-metadata-change :title) "Router"))
        (should
         (equal
          (plist-get emacsvox-eat--last-metadata-change :cwd)
          "/srv/config/"))))))

(ert-deftest emacsvox-eat-verbose-metadata-is-semantic-and-replaceable ()
  "Verbose terminals announce one bounded title and directory transaction."
  (with-temp-buffer
    (let ((emacsvox-eat-verbosity 'verbose)
          (emacsvox-eat--generation 4)
          submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-eat--screen-quiesced
         '(:title-changed t :cwd-changed t)
         '(:generation 4 :title "Router" :cwd "/srv/config/")))
      (should (= (length submissions) 1))
      (let* ((submission (car submissions))
             (arguments (cadr submission))
             (key (plist-get arguments :replacement-key)))
        (should
         (equal
          (car submission)
          "Terminal title: Router\nWorking directory: /srv/config/"))
        (should
         (equal
          (plist-get arguments :facts)
          '(:role command-interaction
            :command-interaction-kind shell
            :events (state-changed))))
        (should (eq (plist-get arguments :occasion) 'state-change))
        (should (eq (plist-get arguments :delivery-policy) 'replaceable))
        (should (equal (butlast key 2) '(eat metadata)))
        (should (= (car (last key)) 4))))))

(ert-deftest emacsvox-eat-verbose-metadata-is-rate-limited ()
  "Rapid metadata changes retain replaceable speech bandwidth."
  (with-temp-buffer
    (let ((emacsvox-eat-verbosity 'verbose)
          (emacsvox-eat--generation 2)
          (times '(100.0 100.5 101.1))
          submissions)
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional _) (pop times)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest _)
                   (push content submissions))))
        (dolist (title '("one" "two" "three"))
          (emacsvox-eat--present-metadata-change
           '(:title-changed t) (list :title title))))
      (should (equal (nreverse submissions)
                     '("Terminal title: one" "Terminal title: three")))
      (should (= emacsvox-eat--last-metadata-spoken-at 101.1)))))

(ert-deftest emacsvox-eat-real-carriage-return-is-status-not-output ()
  "A real EAT carriage-return rewrite is retained as a status row."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 3)
            (eat-term-process-output eat-terminal "Progress 0%")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-eat--capture-screen)))
              (eat-term-process-output eat-terminal "\rProgress 10%")
              (eat-term-redisplay eat-terminal)
              (let* ((new (emacsvox-eat--capture-screen))
                     (diff (emacsvox-eat--screen-diff old new)))
                (should-not
                 (emacsvox-eat--complete-output-rows diff new))
                (should
                 (equal (emacsvox-eat--status-row diff new)
                        "Progress 10%")))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-real-multiline-output-is-one-quiesced-transaction ()
  "A real terminal screen presents complete result rows and omits its prompt."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 40 8)
            (eat-term-process-output eat-terminal "$ command")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (eat-term-process-output
             eat-terminal "\r\none\r\ntwo\r\n$ ")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (setq pending-timer emacsvox-eat--quiescence-timer)
            (emacsvox-eat--finish-quiescence
             (current-buffer) emacsvox-eat--generation
             emacsvox-eat--update-serial)
            (should (= (length submissions) 1))
            (should (equal (caar submissions) "one\ntwo"))
            (should
             (equal
              (plist-get (cadar submissions) :facts)
              '(:role command-output
                :command-interaction-kind shell
                :events (command-output-received))))
            (should emacsvox-eat--last-screen-diff)
            (should emacsvox-eat--last-changed-screen))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-snapshot-uses-public-visible-state ()
  "A screen snapshot captures visible text, cursor, style, and metadata."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (emacsvox-eat--generation 6))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 20 4)
            (eat-term-process-output
             eat-terminal
             "\e]2;Audit title\a\e[1mBold\e[0m \e[4mUnder\e[0m")
            (eat-term-redisplay eat-terminal)
            (let* ((snapshot (emacsvox-eat--capture-screen))
                   (styles (plist-get snapshot :styles))
                   (style-data (mapcar #'caddr styles)))
              (should (= (plist-get snapshot :generation) 6))
              (should (= (plist-get snapshot :style-version) 1))
              (should (integerp (plist-get snapshot :display-beginning)))
              (should (integerp (plist-get snapshot :display-end)))
              (should (equal (plist-get snapshot :text) "Bold Under"))
              (should (equal (plist-get snapshot :rows) '("Bold Under")))
              (should (equal (plist-get snapshot :size) '(20 . 4)))
              (should (equal (plist-get snapshot :title) "Audit title"))
              (should-not (plist-get snapshot :alternate-screen))
              (should (= (plist-get snapshot :cursor-row) 0))
              (should (= (plist-get snapshot :cursor-column) 10))
              (should (= (plist-get snapshot :cursor-offset) 10))
              (should
               (seq-some
                (lambda (style)
                  (memq
                   'eat-term-bold
                   (plist-get (plist-get style :face) :faces)))
                style-data))
              (should
               (seq-some
                (lambda (style)
                  (alist-get
                   :underline
                   (plist-get
                    (plist-get style :face) :attributes)))
                style-data))
              (should
               (equal (emacsvox-eat-test--traits-for-text snapshot "Bold")
                      '(bold)))
              (should
               (equal (emacsvox-eat-test--traits-for-text snapshot "Under")
                      '(underline))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-style-traits-normalize-rendered-properties ()
  "Named and anonymous rendered faces produce stable semantic traits."
  (cl-letf (((symbol-function 'face-foreground)
             (lambda (&rest _) "default-fg"))
            ((symbol-function 'face-background)
             (lambda (&rest _) "default-bg")))
    (should
     (equal
      (emacsvox-eat--style-traits
       '(:faces (eat-term-bold eat-term-faint eat-term-italic
                 eat-term-slow-blink eat-term-font-2)
         :attributes
         ((:underline :style wave) (:strike-through . t)
          (:foreground . "default-bg") (:background . "default-fg")
          (:overline . t) (:box . line)))
       '(:faces (highlight)) t)
      '(bold faint italic underline blink crossed-out inverse-like
        foreground-color background-color alternate-font overline boxed
        mouse-highlight interactive)))
    (should
     (equal
      (emacsvox-eat--style-traits
       '(:attributes ((:foreground . "same") (:background . "same")))
       nil nil)
      '(concealed foreground-color background-color)))))

(ert-deftest emacsvox-eat-concealed-redaction-preserves-screen-coordinates ()
  "Concealed cells are blanked without changing offsets or row boundaries."
  (let* ((text "shown\nsecret\nend")
         (styles '((6 12 (:traits (concealed foreground-color)))))
         (redacted (emacsvox-eat--redact-concealed-text text styles)))
    (should (equal redacted "shown\n      \nend"))
    (should (= (length redacted) (length text)))
    (should (= (aref redacted 5) ?\n))
    (should (= (aref redacted 12) ?\n))
    (should-not (string-match-p "secret" redacted))
    (should (equal text "shown\nsecret\nend"))))

(ert-deftest emacsvox-eat-mask-concealed-text-in-ordinary-reading ()
  "Reading and spelling protect hidden cells even after they scroll away."
  (with-temp-buffer
    (eat-mode)
    (setq-local eat-terminal (eat-term-make (current-buffer) (point-min))
                buffer-read-only nil)
    (let ((emacsvox-speak-last-spoken-word-position nil)
          (emacsvox-show-point nil)
          speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech)))
                    ((symbol-function 'tts-speak)
                     (lambda (text &rest _) (push text speech)))
                    ((symbol-function 'tts-letter)
                     (lambda (text) (push text speech))))
            (eat-term-resize eat-terminal 40 3)
            (eat-term-process-output
             eat-terminal "\e[1mshown\e[0m \e[8mMASK\e[0m and \e[41;8mHIDDEN\e[0m tail")
            (eat-term-redisplay eat-terminal)
            (goto-char (point-min))
            (search-forward "MASK")
            (let ((at (match-beginning 0)))
              (goto-char at)
              (emacsvox-speak-char)
              (emacsvox-speak-char t)
              (forward-char 1)
              (emacsvox-speak-preceding-char)
              (should (equal speech '("dot" "dot" "dot")))
              (eat-term-process-output eat-terminal "\r\n2\r\n3\r\n4\r\n")
              (eat-term-redisplay eat-terminal)
              (should (< at (eat-term-display-beginning eat-terminal)))
              (goto-char at)
              (let ((original (buffer-string)))
                (setq speech nil)
                (emacsvox-speak-line)
                (should (equal (car speech) "shown      and        tail"))
                (should (get-text-property 0 'face (car speech)))
                (emacsvox-speak-line 1)
                (emacsvox-speak-word)
                (should (equal (car speech) "    "))
                (emacsvox-speak-spell-current-word)
                (should (string-blank-p (car speech)))
                (should-not (string-match-p "MASK\\|HIDDEN\\|M A S K"
                                            (format "%S" speech)))
                (should (equal-including-properties original (buffer-string)))
                (let ((source (current-buffer)))
                  (with-temp-buffer
                    (should (equal (emacsvox-aural-source-substring at (+ at 4) source)
                                   "    "))))))
            (goto-char (point-min))
            (emacsvox-speak-char t)
            (should (equal (car speech) "s")))
        (emacsvox-eat--clear-transient-state)
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-mask-embedded-scrollback-after-exit ()
  "An embedded terminal's concealed text stays protected after deletion."
  (with-temp-buffer
    (setq major-mode 'eshell-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (emacsvox-eat--setup-buffer-state)
            (eat-term-process-output eat-terminal "\e[8mhidden\e[0m visible")
            (eat-term-redisplay eat-terminal))
        (eat-term-delete eat-terminal)
        (setq eat-terminal nil))
      (should (emacsvox-aural--password-at-p (point-min)))
      (should (equal "       visible"
                     (emacsvox-aural-source-substring (point-min) (point-max)))))))

(ert-deftest emacsvox-eat-mask-leaves-ordinary-buffers-alone ()
  "A matching colour pair in another mode retains ordinary reading behaviour."
  (with-temp-buffer
    (insert (propertize "visible" 'face '(:foreground "red" :background "red")))
    (should-not (emacsvox-aural--password-at-p (point-min)))
    (should (equal "visible" (emacsvox-aural-source-substring (point-min) (point-max))))))

(ert-deftest emacsvox-eat-conceals-equivalent-terminal-colours ()
  "Matching displayed colours protect text in snapshots and ordinary speech."
  (with-temp-buffer
    (eat-mode)
    (setq-local eat-terminal (eat-term-make (current-buffer) (point-min))
                buffer-read-only nil)
    (unwind-protect
        (cl-letf (((symbol-function 'face-foreground) (lambda (&rest _) "black"))
                  ((symbol-function 'face-background) (lambda (&rest _) "white")))
          (eat-term-resize eat-terminal 40 3)
          (eat-term-process-output
           eat-terminal
           (concat "a\e[38;2;255;255;255mX\e[0mb\e[48;2;0;0;0mY\e[0mc"
                   "\e[30;48;2;0;0;0mZ\e[0md\e[38;2;0;0;255mOK\e[0m"))
          (eat-term-redisplay eat-terminal)
          (should (equal (buffer-string) "aXbYcZdOK"))
          (should (equal (plist-get (emacsvox-eat--capture-screen) :text)
                         "a b c dOK"))
          (should (equal (emacsvox-aural-source-substring (point-min) (point-max))
                         "a b c dOK"))
          (should (emacsvox-aural--password-at-p (1+ (point-min))))
          (should-not (emacsvox-aural--password-at-p (1- (point-max)))))
      (emacsvox-eat--clear-transient-state)
      (eat-term-delete eat-terminal))))

(ert-deftest emacsvox-eat-real-concealed-output-is-never-retained-or-spoken ()
  "A real EAT conceal sequence cannot disclose its underlying characters."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (secret "terminal-secret-sentinel")
          submissions)
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 50 5)
            (eat-term-process-output eat-terminal "$ ")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-eat--capture-screen)))
              (eat-term-process-output
               eat-terminal
               (concat "\r\nvisible \e[8m" secret "\e[0m\r\n$ "))
              (eat-term-redisplay eat-terminal)
              (should (string-match-p secret (buffer-string)))
              (let* ((new (emacsvox-eat--capture-screen))
                     (diff (emacsvox-eat--screen-diff old new)))
                (should-not (string-match-p secret (format "%S" new)))
                (cl-letf (((symbol-function 'emacsvox-aural-submit)
                           (lambda (content &rest arguments)
                             (push (list content arguments) submissions))))
                  (emacsvox-eat--screen-quiesced diff new))
                (should (= (length submissions) 1))
                (should (string-match-p "visible" (caar submissions)))
                (should-not
                 (string-match-p
                  secret
                  (format
                   "%S"
                   (list submissions emacsvox-eat--last-screen-diff
                         emacsvox-eat--last-changed-screen)))))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-real-inverse-move-is-a-likely-highlight ()
  "A real EAT SGR inverse transfer is classified from public snapshots."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output
             eat-terminal
             "\e[?1049h\e[2J\e[H\e[7mOne\e[0m\r\nTwo")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-eat--capture-screen)))
              (eat-term-process-output
               eat-terminal
               "\e[1;1H\e[0mOne\e[2;1H\e[7mTwo\e[0m")
              (eat-term-redisplay eat-terminal)
              (let* ((new (emacsvox-eat--capture-screen))
                     (diff (emacsvox-eat--screen-diff old new))
                     (focus
                      (emacsvox-eat--likely-focus-change
                       old new diff
                       '(:generation 0 :direction down))))
                (should-not (plist-get diff :text-changed))
                (should (plist-get diff :style-changed))
                (should (eq (plist-get focus :kind) 'highlight))
                (should (equal (plist-get focus :text) "Two"))
                (should (eq (plist-get focus :confidence) 'high)))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-real-navigation-speaks-one-replaceable-highlight ()
  "A real input/update/quiescence path presents one inferred highlight."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output
             eat-terminal
             "\e[?1049h\e[2J\e[H\e[7mOne\e[0m\r\nTwo")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat-update-hook)
            (should-not submissions)
            (emacsvox--advice-eat-self-input-before 1 'down)
            (eat-term-process-output
             eat-terminal
             "\e[1;1H\e[0mOne\e[2;1H\e[7mTwo\e[0m")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat-update-hook)
            (setq pending-timer emacsvox-eat--quiescence-timer)
            (emacsvox-eat--finish-quiescence
             (current-buffer) emacsvox-eat--generation
             emacsvox-eat--update-serial)
            (should (= (length submissions) 1))
            (should (equal (caar submissions) "Highlight: Two"))
            (should
             (eq
              (plist-get (cadar submissions) :delivery-policy)
              'replaceable))
            (should
             (equal (plist-get emacsvox-eat--last-likely-focus :text)
                    "Two")))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-pager-arrows-above-multiplexer-status ()
  "A one-line shift can answer an arrow without identifying an application."
  (dolist (status '("[0] 0:bash*" "0 bash"))
    (emacsvox-eat-test--replay
     40 6
     (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row status)
                   "\e[Hone\r\ntwo\r\nthree\r\nfour\r\n:")
           '(:wait 125) '(:speech)
           '(:key down) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:"
           '(:wait 100) '(:speech "five")
           '(:key up) "\e[Hone\e[K\r\ntwo\e[K\r\nthree\e[K\r\nfour\e[K\r\n:"
           '(:wait 100) '(:speech "one")
           ;; A single scroll says nothing about Space in this program.
           '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
           '(:wait 100) '(:speech) '(:sent "\e[B\e[A ")))))

(ert-deftest emacsvox-eat-pager-arrows-wait-through-clock-only ()
  "Keep a pending generic arrow across a clock update in the same window."
  (dolist (switch '(nil t))
    (emacsvox-eat-test--replay
     40 6
     (list "\e[?1049h\e[6;1H[0] 0:bash* 12:00\e[Hone\r\ntwo\r\nthree\r\nfour\r\n:"
           '(:wait 125) '(:speech) '(:key down)
           (concat "\e[6;1H[0] " (if switch "1" "0") ":bash* 12:01\e[5;2H")
           '(:wait 110) (if switch '(:speech "Window 1, bash") '(:speech))
           "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:"
           '(:wait 100) (if switch '(:speech) '(:speech "five")) '(:sent "\e[B")))))

(ert-deftest emacsvox-eat-pager-arrows-respect-output-override ()
  "A muted pager cannot fall through to generic arrow feedback."
  (dolist (status '("[0] 0:less*" "0 bash"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--pager-start status)
      (list (lambda () (emacsvox-eat--set-alternate-policy 'output nil)))
      '((:key down) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:"
        (:wait 100) (:speech) (:sent "\r\e[B"))))))

(ert-deftest emacsvox-eat-pager-arrows-read-only-a-confirmed-scroll ()
  "Follow one exposed row above a pager prompt on either display."
  (dolist (alternate '(t nil))
    (with-temp-buffer
      (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
            speech actions)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p) #'always)
                      ((symbol-function 'emacsvox-eat--following-live-p) #'always)
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args) (push (cons text args) speech)))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest args) (push args actions))))
              (eat-term-resize eat-terminal 32 5)
              (cl-labels ((show (rows &optional key status)
                            (setq speech nil actions nil)
                            (emacsvox-eat-test--deliver-screen
                             eat-terminal
                             (concat "\e[H\e[2J" (string-join rows "\r\n")
                                     "\r\n" (or status ":")) key)
                            (mapcar #'car speech)))
                (when alternate
                  (emacsvox-eat-test--deliver-screen eat-terminal "\e[?1049h"))
                (show '("One" "Two" "Three" "Four"))
                (should (equal (show '("Two" "Three" "Four" "Five") 'down "(END)")
                               '("Five")))
                (should (eq (plist-get (cdar speech) :occasion) 'navigation))
                (should (eq (plist-get (cdar speech) :delivery-policy) 'replaceable))
                (should (equal (show '("One" "Two" "Three" "Four") 'up) '("One")))
                (should (equal (show '("Two" "Three" "Four" "界\e[8mhidden\e[m") 'down)
                               '("界")))
                (should-not (show '("Three" "Four" "界\e[8mhidden\e[m" "") 'down))
                (should (eq (plist-get (plist-get (car actions) :facts) :line-condition)
                            'empty))
                (dolist (key '(nil next up))
                  (show '("One" "Two" "Three" "Four"))
                  (should-not (show '("Two" "Three" "Four" "Five") key)))
                (should-not (show '("Four" "Five" "Six" "Seven") 'down))
                (should-not (show '("Five" "Other" "Seven" "Eight") 'down))
                ;; The same shift could be either direction.
                (show '("A" "B" "A" "B"))
                (should-not (show '("B" "A" "B" "A") 'down))
                (show '("A" "B" "B" "B"))
                (should-not (show '("B" "B" "B" "C") 'down))))
          (emacsvox-eat--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-pager-fixture-bounds-repaint-and-retains-review ()
  "A less-shaped repaint stays quiet but remains explicitly reviewable."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list (substring-no-properties content)
                                   arguments)
                             submissions))))
            (eat-term-resize eat-terminal 32 5)
            (emacsvox-eat-test--deliver-screen eat-terminal "shell$ ")
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             (concat
              "\e[?1049h\e[2J\e[HPage one line 1"
              "\e[2;1HPage one line 2\e[5;1H\e[7m(END)\e[0m"))
            (should
             (equal (mapcar #'car submissions)
                    '("Terminal application screen entered")))
            (setq submissions nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             (concat
              "\e[2J\e[HPage two line 1"
              "\e[2;1HPage two line 2\e[5;1H\e[7m(END)\e[0m")
             'down)
            (should-not submissions)
            (should (plist-get emacsvox-eat--last-screen-diff :text-changed))
            (should (plist-get emacsvox-eat--last-changed-screen
                               :alternate-screen))
            (emacsvox-eat-speak-last-change)
            (emacsvox-eat-speak-visible-screen)
            (should (= (length submissions) 2))
            (should
             (seq-some
              (lambda (submission)
                (string-match-p "Page two line 1" (car submission)))
              submissions))
            (setq submissions nil)
            (emacsvox-eat-test--deliver-screen eat-terminal "\e[?1049l")
            (should
             (equal (mapcar #'car submissions)
                    '("Terminal application screen exited"))))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-pager-search-fixture-retains-styled-match ()
  "A less-shaped search match is silent automatically but frozen with style."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list (substring-no-properties content)
                                   arguments)
                             submissions))))
            (eat-term-resize eat-terminal 24 4)
            (emacsvox-eat-test--deliver-screen eat-terminal "shell$ ")
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             (concat
              "\e[?1049h\e[2J\e[HItem 41"
              "\e[2;1HItem 42\e[4;1H(END)"))
            (setq submissions nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\e[2;6H\e[7m42\e[0m\e[4;1H" 'return)
            (should-not submissions)
            (should (plist-get emacsvox-eat--last-screen-diff :style-changed))
            (should-not emacsvox-eat--last-likely-focus)
            (should
             (memq
              'inverse-like
              (emacsvox-eat-test--traits-for-text
               emacsvox-eat--last-changed-screen "42")))
            (emacsvox-eat-speak-last-change)
            (emacsvox-eat-speak-visible-screen)
            (should (= (length submissions) 2))
            (should
             (seq-some
              (lambda (submission)
                (string-match-p "Item 42" (car submission)))
              submissions)))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-editor-fixture-speaks-cursor-and-retains-status ()
  "A Vim-shaped cursor move speaks its row and retains a status rewrite."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list (substring-no-properties content)
                                   arguments)
                             submissions))))
            (eat-term-resize eat-terminal 30 4)
            (emacsvox-eat-test--deliver-screen eat-terminal "shell$ ")
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             (concat
              "\e[?1049h\e[2J\e[Halpha\e[2;1Hbeta\e[3;1Hgamma"
              "\e[4;1H\e[7mNORMAL\e[0m\e[1;1H"))
            (setq submissions nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\e[2;1H" 'down)
            (should
             (equal (mapcar #'car submissions)
                    '("Terminal row: beta")))
            (setq submissions nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             "\e[4;1H\e[7m-- INSERT --\e[K\e[0m\e[2;1H")
            (should-not submissions)
            (should (equal emacsvox-eat--last-status-text "-- INSERT --"))
            (emacsvox-eat-speak-retained-status)
            (should (= (length submissions) 1))
            (should
             (equal (caar submissions)
                    "Retained terminal status: -- INSERT --")))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-vim-profile-reads-motion-and-echoes-visible-insert ()
  "The same key reads a destination or echoes an insertion with a live ruler."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p) #'always)
                    ((symbol-function 'emacsvox-eat--following-live-p) #'always)
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech)))
                    ((symbol-function 'emacsvox-speak-this-char)
                     (lambda (char) (push char speech))))
            (eat-term-resize eat-terminal 30 4)
            (cl-flet ((send (bytes &optional key)
                        (setq speech nil)
                        (emacsvox-eat-test--deliver-screen eat-terminal bytes key)
                        (reverse speech)))
              (send "shell$ ")
              (send "\e[?1049h\e[2J\e[Halpha\e[2;1Hbeta\e[3;1H}\e[4;1H1,1\e[H")
              (emacsvox-eat--set-application-profile 'vim)
              (should-not (send "\e[4;1H2,1\e[1;1H" ?j))
              (should (equal (send "\e[2;1H") '("beta")))
              (should (equal (send "\e[4;1H3,1\e[3;1H" 'down) '("}")))
              (should (eq t (plist-get emacsvox-eat--last-screen-diff :user-input)))
              (should-not (plist-get (plist-get emacsvox-eat--last-screen-diff :navigation)
                                     :screen))
              (should (equal (send "\e[4;1H2,1\e[2;1H" ?k) '("beta")))
              (should (equal (send "\e[4;1H-- INSERT --\e[2;1H" ?i) '("Insert mode")))
              ;; Remote status and the eventual insert can arrive separately.
              (should-not (send "\e[4;16H2,2\e[2;1H" ?j))
              (should (equal (send "\e[2;1Hjbeta\e[2;2H") '(?j)))
              (emacsvox--advice-eat-self-input-before 1 ?x)
              (should (equal (send "\e[2;2Hxjbeta\e[2;4H" ?j) '("xj")))
              (should (equal (send "\e[2;4HJbeta\e[2;5H" ?J) '(?J)))
              ;; A repaint replacing both source and destination is ambiguous.
              (should-not (send "\e[2;1Hother\e[3;1Hchanged\e[3;2H" ?j))
              (should (equal (send "\e[?1049l") '("Terminal application screen exited")))
              (should (eq emacsvox-eat-application-profile 'terminal))))
        (emacsvox-eat--cancel-quiescence)
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-vim-profile-works-on-an-ordinary-ssh-screen ()
  "A Vim drawing on the main screen only gets row speech in the selected profile."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))) speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p) #'always)
                    ((symbol-function 'emacsvox-eat--following-live-p) #'always)
                    ((symbol-function 'emacsvox-speak-this-char) #'ignore)
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech))))
            (eat-term-resize eat-terminal 30 4)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "alpha\e[2;1Hbeta\e[4;1H1,1\e[H")
            (setq speech nil)
            (emacsvox-eat-test--deliver-screen eat-terminal "\e[4;1H2,1\e[2;1H" ?j)
            (should-not (member "beta" speech))
            (emacsvox-eat--set-application-profile 'vim)
            (setq speech nil)
            (emacsvox-eat-test--deliver-screen eat-terminal "\e[4;1H1,1\e[1;1H" ?k)
            (should (equal speech '("alpha")))
            (emacsvox--advice-eat-reset-before)
            (should (eq emacsvox-eat-application-profile 'terminal)))
        (emacsvox-eat--cancel-quiescence)
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-vim-profile-scroll-and-background-exit ()
  "Read a scrolling destination and restore ordinary speech on an unseen exit."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (foreground t) speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () foreground))
                    ((symbol-function 'emacsvox-eat--selected-buffer-p) (lambda () foreground))
                    ((symbol-function 'emacsvox-eat--following-live-p) #'always)
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech)))
                    ((symbol-function 'emacsvox-speak-this-char)
                     (lambda (char) (push char speech))))
            (eat-term-resize eat-terminal 20 4)
            (emacsvox-eat-test--deliver-screen eat-terminal "prompt")
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\e[?1049h\e[Hone\e[2;1Htwo\e[3;1Hthree\e[3;1H")
            (emacsvox-eat--set-application-profile 'vim)
            (setq speech nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\e[Htwo\e[2;1Hthree\e[3;1Hfour\e[K\e[3;1H" ?j)
            (should (equal speech '("four")))
            (setq foreground nil speech nil)
            (emacsvox-eat-test--deliver-screen eat-terminal "\e[?1049l")
            (should (eq emacsvox-eat-application-profile 'terminal))
            (should-not speech))
        (emacsvox-eat--cancel-quiescence)
        (eat-term-delete eat-terminal)))))

(defmacro emacsvox-eat-test--with-vim (&rest body)
  "Run BODY in a disposable 40-column Vim display, capturing spoken feedback."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (setq major-mode 'eat-mode)
     (let ((eat-terminal (eat-term-make (current-buffer) (point-min))) speech)
       (unwind-protect
           (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p) #'always)
                     ((symbol-function 'emacsvox-eat--following-live-p) #'always)
                     ((symbol-function 'tts-stop) #'ignore)
                     ((symbol-function 'emacsvox-aural-submit)
                      (lambda (text &rest _) (push text speech)))
                     ((symbol-function 'emacsvox-speak-this-char) (lambda (char) (push char speech))))
             (eat-term-resize eat-terminal 40 4)
             (cl-flet ((key (event) (emacsvox--advice-eat-self-input-before 1 event))
                       (send (bytes &optional event)
                         (setq speech nil)
                         (emacsvox-eat-test--deliver-screen eat-terminal bytes event)
                         (reverse speech)))
               (send "shell$ ")
               (send "\e[?1049h\e[2J\e[Halpha one\e[2;1Hbeta two\e[3;1Hgamma\e[4;1H1,1 Top\e[H")
               (emacsvox-eat--set-application-profile 'vim)
               ,@body))
         (emacsvox-eat--vim-reset)
         (emacsvox-eat--cancel-quiescence)
         (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-automatic-vim-launch-and-quit ()
  "A settled ruler enables the first movement and does not repeat on redraw."
  (emacsvox-eat-test--replay
   40 5
   (list "host$ vim notes" '(:wait 100) '(:speech "host$ vim notes")
         '(:key ?\r) "\e[?1049h\e[2J\e[Halpha\r\nbeta\r\n~\r\n~"
         '(:wait 15) "\e[5;1H\"notes\" 2L, 11B\e[5;23H1,1           All\e[H"
         '(:wait 110) '(:speech "Vim")
         '(:key ?j) "\e[5;23H2,1\e[2;1H" '(:wait 110) '(:speech "beta")
         "\e[5;1H\e[2K:quit" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'vim)))
         '(:key ?\r) "\e[?1049l\r\nhost$ " '(:wait 100)
         (lambda ()
           (should (eq emacsvox-eat-application-profile 'terminal))
           (should (eq emacsvox-eat--profile-choice 'automatic)))
         '(:sent "\rj\r"))))

(ert-deftest emacsvox-eat-automatic-vim-panes ()
  "Use only the active pane and hand shell history back on the first key."
  (dolist (layout '(tmux-h screen-h))
    (let ((initial (concat "\e[?1049h"
                           (emacsvox-eat-test--pane layout '("host$ ") "file")
                           "\e[7;1Halpha\e[K\e[8;1Hbeta\e[K\e[9;1H~\e[K"
                           "\e[11;1H\e[2K\e[11;24H1,1           All\e[1;7H"))
          (tmux (eq layout 'tmux-h)))
      (emacsvox-eat-test--replay
       41 12
       (list initial '(:wait 100) '(:speech)
             (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
             "\e[7;1H" '(:wait 100)
             (list :speech (if tmux "Bottom pane, bash, Vim" "Window 1, shell, bottom region, Vim"))
             '(:key ?j) "\e[11;24H2,1\e[8;1H" '(:wait 100) '(:speech "beta")
             "\e[1;7H" '(:wait 100)
             (list :speech (if tmux "Top pane, bash, Shell" "Window 0, shell, top region"))
             '(:key up) "echo hello" '(:wait 100) '(:speech "echo hello")
             "\e[8;1H" '(:wait 100)
             (list :speech (if tmux "Bottom pane, bash, Vim" "Window 1, shell, bottom region, Vim"))
             '(:key ?k) "\e[11;24H1,1\e[7;1H" '(:wait 100) '(:speech "alpha"))))))

(ert-deftest emacsvox-eat-automatic-vim-weak-evidence ()
  "Neither a title, an isolated mode label nor example text proves an editor."
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[5;1H[work] 0:vim*\e[Hhost$ vim" '(:wait 100)
         "\e[4;1H-- INSERT --\e[H" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
         "\e[4;1Hexamples 1,1 All\e[K\e[H" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
         "\e[3;1H\e[7mEntry 1,1 All\e[0m\e[H" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
         "\e[4;1H\e[K\e[4;23H1,1           All" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
         "\e[?25l\e[H" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal))))))

(ert-deftest emacsvox-eat-automatic-vim-manual-override ()
  "Respect a manual choice on redraw and forget it when leaving the window."
  (let ((editor "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H[work] 0:edit*\e[H"))
    (emacsvox-eat-test--replay
     40 5
     (list (concat "\e[?1049h" editor) '(:wait 100)
           (lambda ()
             (should (eq emacsvox-eat-application-profile 'vim))
             (emacsvox-eat--set-application-profile 'terminal))
           editor '(:wait 100)
           (lambda ()
             (should (eq emacsvox-eat-application-profile 'terminal))
             (emacsvox-eat--set-application-profile 'automatic)
             (should (eq emacsvox-eat-application-profile 'vim))
             (emacsvox-eat--set-application-profile 'terminal))
           "\e[2J\e[Hhost$ \e[5;1H[work] 1:work*\e[1;7H" '(:wait 100)
           (lambda () (should (eq emacsvox-eat--profile-choice 'automatic)))
           editor '(:wait 100)
           (lambda () (should (eq emacsvox-eat-application-profile 'vim)))))))

(ert-deftest emacsvox-eat-automatic-vim-numbered-windows ()
  "Switching after input must not lose the first movement or repeat the title."
  (dolist (tool '(tmux screen))
    (let* ((tmux (eq tool 'tmux))
           (editor (concat "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H"
                           (emacsvox-eat-test--status-row (if tmux "[s] 0:notes*" "   0 notes")) "\e[H"))
           (shell (concat "\e[2J\e[Hhost$ \e[5;1H"
                          (emacsvox-eat-test--status-row (if tmux "[s] 1:shell*" "   1 shell")) "\e[1;7H"))
           (prefix (list :key (if tmux ?\C-b ?\C-a))))
      (emacsvox-eat-test--replay
       40 5
       (list (concat "\e[?1049h" shell) '(:wait 100) '(:speech)
             '(:key up) "echo hello" '(:wait 100) '(:speech "echo hello")
             '(:key down) "\e[1;7H\e[K" '(:wait 100) '(:speech "Empty terminal input")
             prefix '(:key ?p) editor '(:wait 100) '(:speech "Window 0, notes, Vim")
             '(:key ?j) "\e[4;23H2,1\e[2;1H" '(:wait 100) '(:speech "beta")
             prefix '(:key ?n) shell '(:wait 100) '(:speech "Window 1, shell")
             (lambda () (should (eq emacsvox-eat-application-profile 'terminal))))))))

(ert-deftest emacsvox-eat-interpreter-from-editor ()
  "Announce the recognised field after Vim.  Keep database names out of review."
  (dolist (tmux '(t nil))
    (pcase-dolist (`(,command ,prompt ,label) '(("python3" ">>> " "Python") ("psql" "lab=> " "psql")))
      (let* ((editor (concat "\e[?1049h\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H"
                             (emacsvox-eat-test--status-row (if tmux "[s] 0:notes*" "0 notes")) "\e[H"))
             (session (concat "\e[2J\e[Hhost$ " command "\r\n" prompt "\e[5;1H"
                              (emacsvox-eat-test--status-row (if tmux "[s] 1:work*" "1 work"))
                              (format "\e[2;%dH" (1+ (string-width prompt))))))
        (emacsvox-eat-test--replay
         40 5
         (list editor '(:wait 100) '(:speech)
               (list :key (if tmux ?\C-b ?\C-a)) '(:key ?n) session '(:wait 120)
               (list :speech (concat "Window 1, work, " label))
               (lambda ()
                 (let ((why (emacsvox-eat--explain-view)))
                   (should (string-match-p (concat "\\. " label "\\.") why))
                   (should-not (string-match-p "lab" why))))
               '(:key up) "old" '(:wait 110) '(:speech "old")
               '(:key 13) (concat "\r\none\r\n" prompt) '(:wait 150)
               (list :speech "one" (if (equal label "Python") label "psql, lab"))))))))

(ert-deftest emacsvox-eat-automatic-vim-override-expires-on-shell-return ()
  "Even a forced Terminal reader should follow the next launch after a quit."
  (let ((editor "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H[lab] 0:work*\e[H"))
    (emacsvox-eat-test--replay
     40 5
     (list (concat "\e[?1049h" editor) '(:wait 100)
           (lambda () (emacsvox-eat--set-application-profile 'terminal))
           "\e[4;1H\e[K:q" '(:key ?\r) "\e[4;1HE37: No write since last change\e[H" '(:wait 100)
           editor '(:wait 100)
           (lambda () (should (eq emacsvox-eat--profile-choice 'terminal)))
           "\e[4;1H\e[K:q!" '(:key ?\r)
           "\e[2J\e[Hhost$ vim notes\r\nhost$ \e[5;1H[lab] 0:work*\e[2;7H" '(:wait 100)
           (lambda () (should (eq emacsvox-eat--profile-choice 'automatic)))
           editor '(:wait 100)
           (lambda () (should (eq emacsvox-eat-application-profile 'vim)))))))

(ert-deftest emacsvox-eat-automatic-vim-caller-after-startup-output ()
  "Match the submitted command even when its own messages precede the prompt."
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[5;1H[lab] 0:work*\e[Hhost$ vim -O one two" '(:wait 100)
         '(:key ?\r) "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H[lab] 0:work*\e[H"
         '(:wait 100) '(:speech "Vim")
         '(:key ?:) '(:key ?q) '(:key ?a) '(:key ?!)
         "\e[4;1H\e[K:qa!" '(:wait 100)
         '(:key ?\r)
         "\e[2J\e[Hhost$ vim -O one two\r\n2 files to edit\r\nhost$ \e[5;1H[lab] 0:work*\e[3;7H"
         '(:wait 100) '(:speech "Command" "qa!" "Terminal profile")
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal))))))

(ert-deftest emacsvox-eat-automatic-vim-startup-question ()
  "A paged swap warning can precede the editor's first ruler."
  (emacsvox-eat-test--replay
   80 5
   (list "\e[?1049h\e[5;1H[lab] 0:work*\e[Hhost$ vim notes" '(:wait 100)
         '(:key ?\r) "\e[2J\e[HE325: ATTENTION\r\nFound a swap file by the name PRIVATE"
         "\e[5;1H[lab] 0:work*\e[4;1H-- More --" '(:wait 100)
         '(:speech "Vim. Swap file already exists. Press Space for the next page.")
         '(:key ?\s)
         "\e[4;1H[O]pen Read-Only, (E)dit anyway, (R)ecover, (Q)uit, (A)bort: "
         '(:wait 100) '(:speech "Swap file already exists. O open read-only, E edit anyway, R recover, Q quit, A abort"))))

(ert-deftest emacsvox-eat-automatic-vim-close-pane ()
  "A cancelled question keeps the override.  A closed pane releases it."
  (let ((split (concat (emacsvox-eat-test--pane 'tmux-h '("alpha" "beta") "PRIVATE" t)
                       "\e[11;24H1,1           All\e[7;1H"))
        (question (emacsvox-eat-test--tmux-question "kill-pane 1? (y/n)" 12)))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100)
           (lambda () (emacsvox-eat--set-application-profile 'vim))
           '(:key ?\C-b) '(:key ?x) question '(:wait 100)
           '(:key ?n) split '(:wait 100)
           (lambda () (should (eq emacsvox-eat--profile-choice 'vim)))
           '(:key ?\C-b) '(:key ?x) question '(:wait 100)
           '(:key ?y) "\e[2J\e[12;1H[0] 0:bash*\e[Hhost$ " '(:wait 100)
           (lambda () (should (eq emacsvox-eat--profile-choice 'automatic)))
           '(:key up) "echo hello" '(:wait 100)
           '(:speech "Kill pane 1? Lowercase y for yes, n for no." "Cancelled"
                     "Kill pane 1? Lowercase y for yes, n for no."
                     "Pane closed. One pane, bash, Shell" "echo hello")))))

(ert-deftest emacsvox-eat-automatic-vim-silent-switch ()
  "Reader selection follows the pane even without an orientation announcement."
  (dolist (mute '(output foreground pause))
    (emacsvox-eat-test--replay
     40 5
     (list "\e[?1049h\e[5;1H[work] 0:home*\e[Hhost$ " '(:wait 100) '(:speech)
           (lambda ()
             (pcase mute
               ('output (setq emacsvox-eat--alternate-screen-output nil))
               ('foreground (setq emacsvox-eat-autospeak nil))
               ('pause (setq emacsvox-eat--interpretation-paused t))))
           "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H[work] 1:file*\e[H"
           '(:wait 100) '(:speech)
           (lambda () (should (eq emacsvox-eat-application-profile 'vim)))
           "\e[2J\e[Hhost$ \e[5;1H[work] 0:home*\e[1;7H" '(:wait 100) '(:speech)
           (lambda ()
             (should (eq emacsvox-eat-application-profile 'terminal))
             (setq emacsvox-eat--interpretation-paused nil emacsvox-eat-autospeak t))
           '(:key up) "echo hello" '(:wait 100) '(:speech "echo hello")))))

(ert-deftest emacsvox-eat-vim-first-key-after-mux-command ()
  "A refresh belongs to tmux even when the editor has not repainted."
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[Hfirst\r\nsecond\e[4;23H1,1           All\e[5;1H[work] 0:one*\e[H"
         '(:wait 100) '(:speech)
         (lambda () (emacsvox-eat--set-application-profile 'vim))
         '(:key ?\C-b) '(:key ?r) '(:wait 120) '(:speech "Refresh requested")
         (lambda () (should-not emacsvox-eat--vim-keys))
         '(:key ?j) "\e[4;23H2,1\e[2;1H" '(:wait 100) '(:speech "second")
         '(:sent "\C-brj"))))

(ert-deftest emacsvox-eat-automatic-vim-same-reader ()
  "Clear the manual selection but do not repeat Vim between editors."
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[Hfirst\r\nsecond\e[4;23H1,1           All\e[5;1H[work] 0:one*\e[H"
         '(:wait 100) '(:speech)
         (lambda () (emacsvox-eat--set-application-profile 'vim))
         "\e[2J\e[Hred\r\nblue\e[4;23H1,1           All\e[5;1H[work] 1:two*\e[H"
         '(:wait 100) '(:speech "Window 1, two")
         (lambda () (should (eq emacsvox-eat--profile-choice 'automatic)))
         '(:key ?j) "\e[4;23H2,1\e[2;1H" '(:wait 100) '(:speech "blue"))))

(ert-deftest emacsvox-eat-automatic-vim-zoom-and-cycle ()
  "Keep manual Vim without a ruler through zoom, until cycling leaves the pane."
  (let* ((split (concat (emacsvox-eat-test--pane 'tmux-h '("alpha" "beta") "PRIVATE" t)
                        "\e[1;1H\e[Khost$ \e[7;1H"))
         (zoom "\e[2J\e[Halpha\r\nbeta\e[12;1H[0] 0:bash*Z\e[H"))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100)
           (lambda () (emacsvox-eat--set-application-profile 'vim))
           '(:key ?\C-b) '(:key ?z) zoom '(:wait 100) '(:speech "Zoomed, bottom pane, bash")
           '(:key ?j) "\e[2;1H" '(:wait 100) '(:speech "beta")
           '(:key ?\C-b) '(:key ?z) split '(:wait 100) '(:speech "Zoom off, bottom pane, bash")
           (lambda () (should (eq emacsvox-eat--profile-choice 'vim)))
           '(:key ?j) "\e[8;1H" '(:wait 100) '(:speech "beta")
           '(:key ?\C-b) '(:key ?z) zoom '(:wait 100) '(:speech "Zoomed, bottom pane, bash")
           '(:key ?\C-b) '(:key ?o) (concat split "\e[1;7H") '(:wait 100)
           '(:speech "Zoom off, top pane, bash, Shell")
           (lambda () (should (eq emacsvox-eat--profile-choice 'automatic)))
           '(:key up) "echo hello" '(:wait 100) '(:speech "echo hello")))))

(ert-deftest emacsvox-eat-vim-activation-reads-an-existing-question ()
  "Read the choices Vim is waiting for, even above the bottom terminal row."
  (emacsvox-eat-test--with-vim
    (emacsvox-eat--set-application-profile 'terminal)
    (send (concat "\e[2J\e[HSwap file already exists!\r\n"
                  "[O]pen Read-Only, (E)dit anyway, (R)ecover, (Q)uit, (A)bort: "))
    (let ((question "Swap file already exists. O open read-only, E edit anyway, R recover, Q quit, A abort"))
      (should (equal (emacsvox-eat--set-application-profile 'vim) question))
      (setq speech nil)
      (emacsvox-eat-speak-retained-status)
      (should (equal speech (list (concat "Retained terminal status: " question)))))
    (should (equal (send "\e[2J\e[Halpha\e[2;1Hbeta\e[4;1H1,1 All\e[H" ?o) '("alpha")))
    (should (equal (send "\e[4;1H2,1 All\e[2;1H" 'down) '("beta")))
    (emacsvox-eat--set-application-profile 'terminal)
    (send "\e[2J\e[HPress ENTER or type command to continue")
    (should (equal (emacsvox-eat--set-application-profile 'vim)
                   "Press ENTER or type command to continue"))
    (emacsvox-eat--set-application-profile 'terminal)
    (send (concat "\e[2J\e[2;1H:ls\e[3;1H  1 %a   \"sample\"   line 1"
                  "\e[4;1HPress ENTER or type command to continue"))
    (let ((result (emacsvox-eat--set-application-profile 'vim)))
      (should (string-prefix-p "Buffer 1, sample" result))
      (eat-term-resize eat-terminal 40 5)
      (should-not (send "\e[2J\e[5;1HPress ENTER or type command to continue"))
      (should (equal emacsvox-eat--last-status-text result)))))

(ert-deftest emacsvox-eat-vim-prompt-words-in-file-text ()
  "Typing on a line that resembles a continuation prompt uses ordinary echo."
  (emacsvox-eat-test--with-vim
    (send "\e[HPress ENTER or type command to continue\e[K\e[H")
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[1;40H" ?A) '("Insert mode")))
    (send "\e[2;1HPress ENTER here\e[K\e[2;17H")
    (let ((emacsvox-character-echo t))
      (should (equal (send "x" ?x) '(?x))))))

(ert-deftest emacsvox-eat-vim-reads-swap-recovery-choices ()
  "Read the numbered files after Recover and keep the question available for review."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 40 20)
    (send "\e[2J\e[H[O]pen Read-Only, (E)dit anyway, (R)ecover, (Q)uit, (A)bort: ")
    (let* ((files (concat "Swap files found:\r\n   Using specified name:\r\n"
                          "1.    .meeting notes for November 20.swo\r\n"
                          "          owned by: test   dated: Fri Nov 20 11:32:01 2026\r\n"
                          "         file name: /tmp/meeting notes\r\n          modified: YES\r\n"
                          "        process ID: 123\r\n2.    /tmp/.meeting notes for November 20.swp\r\n"
                          "          owned by: test\r\n             dated: Fri Nov 20 11:40:01 2026\r\n"
                          "          modified: no\r\n         host name: testbox\r\n"
                          "        process ID: 124 (STILL RUNNING)\r\n"))
           (redraw (concat "\e[2J\e[H" files "\r\nEnter number of swap file to use (0 to quit): "))
           (reply (send redraw ?r)))
      (should (length= reply 1))
      (let ((question (car reply)))
        (should (string-search "0 to quit" question))
        (should (string-search "1, .meeting notes for November 20.swo, dated Fri Nov 20 11:32:01 2026, modified"
                               question))
        (should (string-search "2, /tmp/.meeting notes for November 20.swp, dated Fri Nov 20 11:40:01 2026, unmodified"
                               question))
        (should (string-search "still running" question))
        (should-not (send redraw))
        (emacsvox-eat--set-application-profile 'terminal)
        (should (equal (emacsvox-eat--set-application-profile 'vim) question))
        (let ((emacsvox-character-echo t))
          (should (equal (send "2" ?2) '(?2))))
        (let (cues)
          (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                     (lambda (cue) (push cue cues))))
            (should (equal (send "\b \b" 'backspace) '(?2)))
            (should (equal cues '(deletion)))))
        (setq speech nil)
        (emacsvox-eat-speak-retained-status)
        (should (equal speech (list (concat "Retained terminal status: " question))))))))

(ert-deftest emacsvox-eat-vim-reads-paged-swap-choices ()
  "Read the available choices on each page, including a clipped last page."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 80 5)
    (let ((page (car (send (concat "\e[2J\e[HSwap files found:\r\n1.    .draft.swo\r\n"
                                   "          modified: YES\r\n2.    .draft.swp\r\n-- More --") ?r))))
      (should (string-search "1, .draft.swo" page))
      (should (string-search "2, .draft.swp" page))
      (should (string-search "Space" page)))
    (let ((question (car (send (concat "\e[2J\e[H        process ID: 123\r\n2.    .draft.swp\r\n"
                                       "          modified: no\r\n\r\n"
                                       "Enter number of swap file to use (0 to quit): ") ?\s))))
      (should (string-search "2, .draft.swp, unmodified" question))
      (should (string-search "0 to quit" question)))
    ;; An unrelated numbered list still has its ordinary pager prompt.
    (should (equal (send "\e[2J\e[H1.    first\r\n2.    second\e[5;1H-- More --")
                   '("-- More --")))))

(ert-deftest emacsvox-eat-vim-modes-search-and-command-results ()
  "Speak visible transitions, the match and a two-stage error with its prompt."
  (emacsvox-eat-test--with-vim
    (should (equal (send "\e[4;1H-- VISUAL --    1,1 Top\e[H" ?v) '("Visual mode")))
    (should (equal (send "\e[4;17H1,2 Top\e[1;2H" ?l) '("2 columns selected")))
    (should (equal (send "\e[4;1H\e[K2,2 Top\e[2;2H" 'escape) '("Normal mode")))
    (should (equal (send "\e[4;1H/\e[K" ?/) '("Search forward")))
    (should (equal (send "a" ?a) '(?a)))
    (should (equal (send "\e[4;5H3,2 Top\e[3;2H" 'return) '("gamma")))
    (should (equal (send "\e[4;1HE486: Pattern not found: z\e[K\e[3;2H")
                   '("E486: Pattern not found: z")))
    (should-not (send "\e[4;31H3,2 Top\e[3;2H"))
    (should (equal (send "\e[3;1HE486: Pattern not found: z\e[K\e[4;1HPress ENTER to continue\e[K")
                   '("Press ENTER to continue")))
    (setq speech nil)
    (emacsvox-eat-speak-retained-status)
    (should (equal speech '("Retained terminal status: E486: Pattern not found: z. Press ENTER to continue")))
    (should (equal (send "\e[4;1H\"notes\" 3L, 12B written\e[K\e[H" 'return)
                   '("\"notes\" 3L, 12B written")))))

(ert-deftest emacsvox-eat-vim-substitution-confirmation ()
  "Read each highlighted match, including two on the same line, and the exit."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 80 4)
    (let ((question "replace with RED (y/n/a/q/l/^E/^Y)?"))
      (should (string-prefix-p
               "Line 1, column 1. alpha alpha. Replace with RED? y yes"
               (car (send (concat "\e[H\e[7malpha\e[0m alpha\e[4;1H" question "  1,1 All\e[4;36H") 'return))))
      (should (string-prefix-p
               "Line 1, column 7. alpha alpha."
               (car (send (concat "\e[Halpha \e[7malpha\e[0m\e[4;1H" question "  1,7 All\e[4;36H") ?n))))
      (should-not (send "\e[4;36H"))
      (should (equal (send "\e[Halpha alpha\e[4;1H\e[K1,7 All\e[1;7H" ?q)
                     '("Substitution stopped"))))))

(ert-deftest emacsvox-eat-vim-wrapped-search-reads-the-match ()
  "Include the destination with the wrap notice in each direction."
  (emacsvox-eat-test--with-vim
    (send "\e[3;1Halpha last\e[K\e[4;1H3,1 All\e[K\e[3;1H")
    (should (equal (send "\e[4;1Hsearch hit BOTTOM, continuing at TOP\e[K\e[H" ?n)
                   '("search hit BOTTOM, continuing at TOP. alpha one")))
    (should (equal (send "\e[4;1Hsearch hit TOP, continuing at BOTTOM\e[K\e[3;1H" ?N)
                   '("search hit TOP, continuing at BOTTOM. alpha last")))))

(ert-deftest emacsvox-eat-vim-search-with-incomplete-terminal-row ()
  "Report Vim's visible file line when a literal match is missing from EAT."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1H\e[K\e[4;1H/alpha         1,1 Top\e[K\e[H")
    (should (equal (send "\e[4;16H2,1 Top\e[2;1H" ?n) '("Match on line 2")))
    (should (equal (send "\e[2;1Halpha again\e[2;1H") '("alpha again")))
    (should (equal (send "\e[4;16H1,1 Top\e[H" ?N) '("alpha one")))))

(ert-deftest emacsvox-eat-vim-recover-match-with-redraw ()
  "Announce Vim's redraw at the current cursor, including after a missing match."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1H\e[K\e[4;1H/alpha         1,1 Top\e[K\e[H")
    (should (equal (send "\e[4;16H2,1 Top\e[2;1H" ?n) '("Match on line 2")))
    (should (equal (send "\e[2;1Halpha again\e[2;1H" 12) '("alpha again")))
    (should (equal (send "\e[2;1H" 12) '("alpha again")))
    (should-not (send "\e[2;1Hother\e[K\e[2;1H"))))

(ert-deftest emacsvox-eat-vim-command-above-gnu-screen-caption ()
  "Use the caption boundary even when a message replaces the ruler."
  (emacsvox-eat-test--with-vim
    (send (concat "\e[3;1H1,1 Top\e[K\e[4;1H\e[7m0 bash" (make-string 34 ?\s) "\e[0m\e[H"))
    (send "\e[3;1H:q\e[K")
    (should (equal (send "\e[2;1HE37: No write since last change\e[K\e[3;1HPress ENTER to continue"
                         'return)
                   '("E37: No write since last change. Press ENTER to continue")))
    (should (eq emacsvox-eat-application-profile 'vim))
    (send "\e[2;1Hbeta two\e[K\e[3;1H1,1 Top\e[K\e[H" 'return)
    (send "\e[3;1H:q!\e[K")
    (should (equal (send "\e[3;1Hhost$ \e[K" 'return) '("Terminal profile")))
    (should (eq emacsvox-eat-application-profile 'terminal))))

(ert-deftest emacsvox-eat-vim-wrapped-error-and-shell-launch ()
  "A full-width continuation prompt and a wrapped launch can occupy several rows."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 39 5)
    (send "\e[2J\e[Halpha\e[5;1H:q")
    (should (equal (send (concat "\e[2J\e[2;1HE37: No write since last change (add ! "
                                 "\e[3;1Hto override)\e[4;1HPress ENTER or type command to continue\e[4;39H")
                         'return)
                   '("E37: No write since last change (add ! to override). Press ENTER or type command to continue")))
    (should (eq emacsvox-eat-application-profile 'vim))
    (send "\e[2J\e[Halpha\e[5;1H1,1 Top\e[H" 'return)
    (send "\e[5;1H:q!\e[K")
    (should (equal (send (concat "\e[2J\e[Hhost$ vim " (make-string 29 ?x)
                                 "\e[2;1Htail.txt\e[3;1Hhost$ ")
                         'return)
                   '("Terminal profile")))))

(ert-deftest emacsvox-eat-vim-unrelated-launch-cannot-confirm-a-quit ()
  "An earlier invocation and an unrelated prompt on a file line are insufficient."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:q\e[K")
    (send "\e[2J\e[Hhost$ vim other\e[2;1Hother text\e[3;1Hhost$ " 'return)
    (should (eq emacsvox-eat-application-profile 'vim))))

(ert-deftest emacsvox-eat-vim-shell-command-returns-to-editing ()
  "Keep Vim across a submitted shell escape and still restore Terminal on quit."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:!echo ready\e[K")
    (should (equal (send "\e[?1049l\e[2J\e[Hready\r\nPress ENTER or type command to continue" 'return)
                   '("ready" "Press ENTER or type command to continue")))
    (should (eq emacsvox-eat-application-profile 'vim))
    (should (equal (send "\e[?1049h\e[2J\e[Halpha\e[2;1Hbeta\e[4;1H1,1 All\e[H" 'return)
                   '("alpha")))
    (should (equal (send "\e[4;1H2,1 All\e[2;1H" ?j) '("beta")))
    (send "\e[?1049l")
    (should (eq emacsvox-eat-application-profile 'terminal))))

(ert-deftest emacsvox-eat-vim-shell-command-inside-multiplexers ()
  "Exclude the command and earlier output when a shell escape shares a pane."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 40 8)
    (send "\e[2J\e[Halpha\e[7;1H:!echo result\e[8;1H[0] 0:vim*\e[7;14H")
    (should (equal (send (concat "\e[2J\e[Hhost$ vim file\r\n\r\nresult\r\n\r\nPress ENTER to continue"
                                 "\e[8;1H[0] 0:vim*\e[5;24H") 'return)
                   '("result" "Press ENTER to continue")))
    (should (equal (send "\e[2J\e[Halpha\e[7;1H1,1 All\e[8;1H[0] 0:vim*\e[H" 'return)
                   '("alpha")))
    (send "\e[7;1H:q\e[K")
    (should (equal (send (concat "\e[2J\e[Hhost$ vim file\r\n\r\nresult\r\n\r\nPress ENTER to continue"
                                 "\r\nhost$ \e[8;1H[0] 0:vim*\e[6;7H") 'return)
                   '("Terminal profile"))))
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:!echo result\e[K")
    (should (equal (send "\e[2J\e[Hfile text\r\n:!echo result\r\nresult\r\nPress ENTER to continue" 'return)
                   '("result" "Press ENTER to continue"))))
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:!true\e[K")
    (should (equal (send "\e[2J\e[Hfile text\r\nmore text\r\n\r\nPress ENTER to continue" 'return)
                   '("Press ENTER to continue")))))

(ert-deftest emacsvox-eat-vim-switch-waits-for-editor-evidence ()
  "Do not interpret keys as editor commands in another shell window."
  (emacsvox-eat-test--with-vim
    (send "\e[3;1H1,1 Top\e[K\e[4;1H[0] 0:vim*\e[H")
    (send "\e[3;1H-- VISUAL --    1,1 Top\e[H" ?v)
    (should emacsvox-eat--vim-anchor)
    (key ?y)
    (should (equal (send "\e[2J\e[Hhost$ \e[4;1H[0] 1:bash*\e[1;7H") '("Window 1, bash, Shell")))
    (should-not emacsvox-eat--vim-keys)
    (should-not emacsvox-eat--vim-anchor)
    (should (eq emacsvox-eat-application-profile 'terminal))
    (should (eq emacsvox-eat--profile-choice 'automatic))
    (should (equal (send "j" ?j) '(?j)))
    (should-not emacsvox-eat--vim-keys)
    (should (equal (send "\e[2J\e[Halpha\e[2;1Hbeta\e[3;23H1,1           All\e[4;1H[0] 0:vim*\e[H")
                   '("Window 0, vim")))
    (should (equal (send "\e[3;23H2,1\e[2;1H" ?j) '("beta")))
    (should (equal (send "\e[2J\e[Halpha\e[2;1Hbeta\e[4;1H[0] 1:other*\e[H") '("Window 1, other")))
    (emacsvox-eat--set-application-profile 'vim)
    (should (equal (send "\e[2;1H" ?j) '("beta")))))

(ert-deftest emacsvox-eat-vim-restore-shell-profile-after-quit ()
  "Keep Vim on a failed or partial quit and recognise the restored shell pane."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:q\e[K")
    (send "\e[4;1HE37: No write since last change\e[K\e[H" 'return)
    (should (eq emacsvox-eat-application-profile 'vim))
    (mapc #'key (list ?: ?q 'return))
    (send "\e[Hhost$ \e[K\e[4;1H:q    1,6 Top\e[K\e[1;7H")
    (should (eq emacsvox-eat-application-profile 'vim))
    (send "\e[4;1H:q!\e[K")
    (should (equal (send "\e[2J\e[Hhost$ vim file\e[2;1Hhost$ \e[4;1H[0] 0:vim*\e[2;7H" 'return)
                   '("Terminal profile")))
    (should (eq emacsvox-eat-application-profile 'terminal))))

(ert-deftest emacsvox-eat-vim-quit-after-a-motion-without-redraw ()
  "A silent repeat or boundary key must not swallow a subsequent Vim quit."
  (dolist (motion '(?n ?N ?0 ?h ?b left))
    (emacsvox-eat-test--with-vim
      (key motion)
      (mapc #'key (string-to-list ":q!"))
      (should (equal (send "\e[2J\e[Hhost$ vim file\e[2;1Hhost$ \e[4;1H[0] 0:vim*\e[2;7H"
                           'return)
                     '("Terminal profile")))
      (should (eq emacsvox-eat-application-profile 'terminal))))
  (emacsvox-eat-test--with-vim
    (mapc #'key (string-to-list "n:q"))
    (send "\e[4;1HE37: No write since last change\e[K\e[H" 'return)
    (should (eq emacsvox-eat-application-profile 'vim)))
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[H" ?i)
    (mapc #'key (string-to-list "n:"))
    (should (equal (send "n:alpha one\e[1;3H") '("n:")))))

(ert-deftest emacsvox-eat-vim-keep-profile-on-unconfirmed-quit ()
  "An ordinary file line ending like a shell prompt cannot confirm a quit."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1Hhost$ \e[K\e[H")
    (send "\e[4;1H\e[K\e[2;7H" ?j)
    (should (eq emacsvox-eat-application-profile 'vim))
    (mapc #'key (string-to-list ":q"))
    (send "\e[2;7H" 'return)
    (should (eq emacsvox-eat-application-profile 'vim))
    ;; The next key cancels this pending quit before an unrelated prompt appears.
    (send "\e[2;1Hother\e[K\e[2;1H" ?j)
    (send "\e[4;1Hhost$ \e[K")
    (should (eq emacsvox-eat-application-profile 'vim))))

(ert-deftest emacsvox-eat-vim-edits-and-word-motions ()
  "Use verified text at the cursor for movements, deletes, paste and undo."
  (emacsvox-eat-test--with-vim
    (should (equal (send "\e[1;7H" ?w) '("one")))
    (should (equal (send "\e[H" ?b) '("alpha")))
    (should (equal (send "\e[1;2H" 'right) '(?l)))
    (should (equal (send "\e[H" ?h) '(?a)))
    (should (equal (send "\e[Hlpha one\e[K\e[H" ?x) '(?a)))
    (should (equal (send "\e[Halpha one\e[H" ?u) '("alpha one")))
    (key ?d)
    (should (equal (send "\e[Hbeta two\e[K\e[2;1Hgamma\e[K\e[H" ?d) '("alpha one")))
    (should (equal (send "\e[2;1Halpha one\e[3;1Hgamma\e[2;1H" ?p) '("alpha one")))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[2;1H" ?i) '("Insert mode")))
    (should (equal (send "xalpha one\e[2;2H" ?x) '(?x)))
    (should (equal (send "\e[2;1Halpha one\e[K\e[2;1H" 'backspace) '(?x)))
    (send "\e[4;1H\e[K\e[2;1H" 'escape)
    (send "\e[4;1H-- VISUAL --\e[K\e[2;1H" ?v)
    (send "\e[2;2H" ?l)
    (should (equal (send "\e[4;1H\e[K\e[2;1Hpha one\e[K\e[2;1H" ?d)
                   '("Normal mode" "al")))))

(ert-deftest emacsvox-eat-vim-word-motion-observes-iskeyword ()
  "Follow a local option change and an explicitly displayed filetype setting."
  (emacsvox-eat-test--with-vim
    (send "\e[Hhead two-part,one tail\e[K\e[H")
    (should (equal (send "\e[1;6H" ?w) '("two")))
    (send "\e[4;1H:setlocal isk+=-\e[K")
    (send "\e[4;1H1,1 All\e[K\e[H" 'return)
    (should (equal (send "\e[1;6H" ?w) '("two-part")))
    (send "\e[4;1H:setlocal iskeyword\e[K")
    (send "\e[4;1H\e[K\e[1;6H" 'return)
    (send "\e[4;1H  iskeyword=@,48-57,_,-,,,\e[K\e[1;6H")
    (should (equal (send "\e[1;17H" ?e) '("two-part,one")))
    (send "\e[4;1H:setlocal iskeyword-= -\e[K")
    (send "\e[4;1HE474: Invalid argument\e[K\e[1;17H" 'return)
    (should (equal (send "\e[1;6H" ?b) '("two-part,one")))
    (send "\e[4;1H:bnext\e[K")
    (send "\e[4;1H1,1 All\e[K\e[H" 'return)
    (should (equal (send "\e[1;6H" ?w) '("two")))))

(ert-deftest emacsvox-eat-vim-keyword-candidates-and-buffer-list ()
  "Read selected completions and visible buffer entries before the prompt."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 60 4)
    (send "\e[4;1H-- INSERT --\e[K\e[1;6H" ?a)
    (should (equal (send "\e[Halphabet one\e[4;1H-- Keyword completion (^N^P) match 1 of 2\e[1;9H" 14)
                   '("alphabet, 1 of 2")))
    (should (equal (send "\e[Halphabetic one\e[4;36H2\e[1;11H" 14) '("alphabetic, 2 of 2")))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[1;11H" 25) '("Completion accepted")))
    (send "\e[4;1H\e[K\e[H" 'escape)
    (let ((listing "Buffer 1, sample, current, modified, line 1. Buffer 2, second. Press ENTER to continue"))
      (should (equal (send (concat "\e[H:ls\e[K\e[2;1H  1 %a + \"sample\"   line 1\e[K"
                                   "\e[3;1H  2      \"second\"   line 0\e[K"
                                   "\e[4;1HPress ENTER to continue\e[K") 'return)
                     (list listing)))
      (setq speech nil)
      (emacsvox-eat-speak-retained-status)
      (should (equal speech (list (concat "Retained terminal status: " listing)))))))

(ert-deftest emacsvox-eat-vim-control-arrows-read-the-destination ()
  "Normal WORD motion includes punctuation. Insert word motion can land on it."
  (emacsvox-eat-test--with-vim
    (send "\e[Hred green,blue  gold\e[K\e[H")
    (should (equal (send "\e[1;5H" 'C-right) '("green,blue")))
    (should (equal (send "\e[1;17H" 'C-right) '("gold")))
    (should (equal (send "\e[2;1H" 'C-right) '("beta")))
    (should (equal (send "\e[1;17H" 'C-left) '("gold")))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[1;17H" ?i) '("Insert mode")))
    (should (equal (send "\e[1;11H" 'C-left) '("blue")))
    (should (equal (send "\e[1;10H" 'C-left) '(?,)))
    (should (equal (send "\e[1;5H" 'C-left) '("green")))
    (should (equal (send "\e[H" 'C-left) '("red")))
    (should-not (send "\e[H" 'C-left))))

(ert-deftest emacsvox-eat-vim-word-stops-between-writing-systems ()
  "Lowercase motions distinguish Vim word classes while W groups a whole WORD."
  (emacsvox-eat-test--with-vim
    (send "\e[Hgo abc漢字xyzあア한\e[K\e[H")
    (should (equal (send "\e[1;4H" ?w) '("abc")))
    (should (equal (send "\e[1;7H" ?w) '("漢字")))
    (should (equal (send "\e[1;11H" ?w) '("xyz")))
    (should (equal (send "\e[1;14H" ?w) '("あ")))
    (should (equal (send "\e[1;16H" ?w) '("ア")))
    (should (equal (send "\e[1;18H" ?e) '("한")))
    (send "\e[H")
    (should (equal (send "\e[1;4H" ?W) '("abc漢字xyzあア한")))))

(ert-deftest emacsvox-eat-vim-word-arrows-across-wide-glyphs ()
  "Words, highlight offsets and the cursor agree on a mixed-width Vim row."
  (emacsvox-eat-test--with-vim
    (send "\e[Hwide 界面 \e[7mend\e[0m  \e[8m秘\e[0mZ\e[K\e[H")
    (should (equal (send "\e[1;6H" 'C-right) '("界面")))
    (should (equal (send "\e[1;11H" 'C-right) '("end")))
    (let* ((screen emacsvox-eat--screen-snapshot)
           (text (plist-get screen :text))
           (highlight (seq-find (lambda (run) (memq 'inverse-like (plist-get (caddr run) :traits)))
                                (plist-get screen :styles))))
      (should (equal (car (plist-get screen :rows)) "wide 界面 end    Z"))
      (should (equal (substring text (car highlight) (cadr highlight)) "end"))
      (should (= (plist-get screen :cursor-column) 10))
      (should (= (plist-get screen :cursor-offset) 8)))
    (should (equal (send "\e[1;6H" 'C-left) '("界面")))))

(ert-deftest emacsvox-eat-vim-word-arrows-wait-for-the-latest-cursor ()
  "A pending redraw must not consume an arrow sent from the new cursor."
  (emacsvox-eat-test--with-vim
    (send "\e[Hred green blue gold\e[K\e[H")
    (key 'C-right)
    (eat-term-process-output eat-terminal "\e[1;5H")
    (eat-term-redisplay eat-terminal)
    (emacsvox-eat-update-hook)
    (key 'C-right)
    (setq speech nil)
    (emacsvox-eat-test--finish-screen-burst)
    (should-not speech)
    (should (equal (send "\e[1;11H") '("blue")))
    ;; Both keys can also reach the peer before it sends either redraw.
    (key 'C-left)
    (key 'C-left)
    (should (equal (send "\e[1;5H") '("green")))
    (should (equal (send "\e[H") '("red")))
    ;; A coalesced redraw speaks once. A new edit starts at that destination.
    (key 'C-right)
    (key 'C-right)
    (should (equal (send "\e[1;11H") '("blue")))
    (should-not (send "\e[1;11H"))
    (should (equal (send "\e[1;11Hlue gold\e[K\e[1;11H" ?x) '(?b)))))

(ert-deftest emacsvox-eat-vim-failed-send-keeps-the-last-confirmed-mode ()
  "An undelivered Insert key cannot change Normal evidence or start a timer."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1H" ?j)
    (should emacsvox-eat--vim-normal-evidence)
    (let (observed)
      (should-error
       (emacsvox--advice-eat-self-input-around
        (lambda (count key)
          (setq observed (list count key emacsvox-eat--vim-keys emacsvox-eat--vim-expiry emacsvox-eat--vim-normal-evidence))
          (error "Failed send"))
        1 ?i))
      (should (equal observed '(1 ?i nil nil t))))
    (should emacsvox-eat--vim-normal-evidence)
    (should-not emacsvox-eat--vim-keys)
    (should-not emacsvox-eat--vim-expiry)
    (should (equal (send "\e[H" ?k) '("alpha one")))))

(ert-deftest emacsvox-eat-vim-terminal-input-keys ()
  "Forward graphical Escape and word arrows only in Vim terminal input maps."
  (let ((eat-semi-char-mode-map (make-sparse-keymap))
        (eat-char-mode-map (make-sparse-keymap))
        (eat-eshell-char-mode-map (make-sparse-keymap))
        (eat-eshell-semi-char-mode-map (make-sparse-keymap))
        (emacsvox-eat-application-profile 'terminal) sent)
    (define-key eat-char-mode-map [escape] #'ignore)
    (emacsvox-eat--vim-install-input-keys)
    (should-not (lookup-key eat-semi-char-mode-map [escape]))
    (should-not (lookup-key eat-semi-char-mode-map [C-right]))
    (setq emacsvox-eat-application-profile 'vim)
    (should (eq (lookup-key eat-char-mode-map [escape]) #'ignore))
    (should (eq (lookup-key eat-semi-char-mode-map [C-right]) #'eat-self-input))
    (should (eq (lookup-key eat-eshell-semi-char-mode-map [C-left]) #'eat-self-input))
    (should-not (lookup-key eat-semi-char-mode-map [27]))
    (cl-letf (((symbol-function 'eat-self-input) (lambda (n event) (setq sent (list n event)))))
      (call-interactively (lookup-key eat-semi-char-mode-map [escape])))
    (should (equal sent '(1 27)))))

(ert-deftest emacsvox-eat-vim-hidden-insert-cannot-acknowledge-a-macro ()
  "An open line can enter Insert while Vim hides the mode indicator."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1H" ?j)
    (should emacsvox-eat--vim-normal-evidence)
    (send "\e[3;1H\e[K\e[4;1H3,1 All\e[3;1H" ?o)
    (mapc #'key '(?@ ?a))
    (emacsvox-eat--vim-after-send)
    (should-not emacsvox-eat--vim-quiet-timer)
    (should (equal (send "@a") '("@a")))))

(ert-deftest emacsvox-eat-vim-typing-echo-preferences ()
  "Honor independent character, word and line echo on Vim's rendered text."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[1;10H" ?A)
    (let ((emacsvox-character-echo nil) (emacsvox-word-echo t) (emacsvox-line-echo t))
      (should-not (send "s" ?s))
      (should (equal (send " " ?\s) '("ones")))
      (mapc #'key (string-to-list "two new "))
      (should (equal (send "two new ") '("two new")))
      (should (equal (send "\e[2;1H\e[K" 'return) '("alpha ones two new")))
      (let ((emacsvox-word-echo nil))
        (mapc #'key '(?a ?\s))
        (should-not (send "a "))))))

(ert-deftest emacsvox-eat-vim-open-type-and-backspace ()
  "Use the same edit tone and character reader as ordinary Emacs Backspace."
  (emacsvox-eat-test--with-vim
    (let (calls)
      (cl-letf (((symbol-function 'emacsvox-speak-edit-operation) (lambda (op &rest _) (push op calls)))
                ((symbol-function 'emacsvox-speak-this-char) (lambda (char) (push char calls)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args)
                   (push (list text (plist-get (plist-get args :facts) :edit-operation)) calls))))
        (send "\e[2;1H\e[K\e[3;1Hbeta two\e[4;1H-- INSERT --\e[K\e[2;1H" ?o)
        (should (equal calls '(("Insert mode" line-created))))
        (send "o" ?o)
        (setq calls nil)
        (send "\e[2;1H\e[K" 'backspace)
        (should (equal (reverse calls) '(deletion ?o)))
        (setq calls nil)
        (send "\e[2;1H" 'backspace)
        (should-not calls)))))

(ert-deftest emacsvox-eat-vim-navigation-indentation ()
  "Give the configured indentation cue on the destination line."
  (emacsvox-eat-test--with-vim
    (let ((emacsvox-audio-indentation t)
          (emacsvox-indentation-presentation 'spoken-pitch-tone))
      (send "\e[2;1H    beta two\e[K\e[H")
      (let* ((line (car (send "\e[4;1H2,5 All\e[2;5H" ?j)))
             (facts (get-text-property (string-match "beta" line) 'emacsvox-aural-facts line)))
        (should (= 4 (plist-get facts :indentation-columns)))
        (should (eq 'spoken-pitch-tone (plist-get facts :indentation-presentation))))
      (should (equal (send "\e[2;6H" ?l) '(?e)))
      (send "\e[3;1H  3   gamma\e[K\e[2;6H")
      (key ?3)
      (let* ((line (car (send "\e[4;1H3,3 All\e[3;7H" ?G)))
             (facts (get-text-property (string-match "gamma" line) 'emacsvox-aural-facts line)))
        (should (= 2 (plist-get facts :indentation-columns)))
        (should-not (get-text-property 0 'emacsvox-aural-facts line)))
      (setq emacsvox-audio-indentation nil)
      (let ((line (car (send "\e[4;1H2,5 All\e[2;5H" ?k))))
        (should (string-match "beta" line))
        (should-not (text-property-not-all 0 (length line) 'emacsvox-aural-facts nil line))))))

(ert-deftest emacsvox-eat-vim-numbered-editing-rows ()
  "Follow relative numbers and distinguish file indentation from the margin."
  (emacsvox-eat-test--with-vim
    (let ((emacsvox-audio-indentation t) (emacsvox-indentation-presentation 'spoken))
      (send "\e[H1   alpha\e[K\e[2;1H  1   beta\e[K\e[3;1H  2 \e[K\e[4;1H1,1 All\e[K\e[1;5H")
      (let ((line (car (send "\e[H  1 \e[2;1H2   \e[3;1H  1 \e[4;1H2,1 All\e[2;5H" ?j))))
        (should (equal line "  beta"))
        (should (= 2 (plist-get (get-text-property 2 'emacsvox-aural-facts line) :indentation-columns))))
      (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest args) (push (plist-get (plist-get args :facts) :line-condition) speech))))
        (should (equal (send "\e[H  2 \e[2;1H  1 \e[3;1H3   \e[4;1H3,1 All\e[3;5H" 'down) '(empty))))
      (send (concat "\e[H\e[33m  1 \e[0malpha\e[K\e[2;1H\e[33m  2 \e[0m  beta\e[K"
                    "\e[3;1H\e[33m  3 \e[0m\e[K\e[4;1H\e[K\e[1;5H"))
      (let ((line (car (send "\e[2;5H" ?j))))
        (should (equal line "  beta"))
        (should (= 2 (plist-get (get-text-property 2 'emacsvox-aural-facts line) :indentation-columns))))
      (should (equal (send "\e[1;5H" ?k) '("alpha")))
      (key ?d)
      (should (equal (send "\e[1;5H  beta\e[K\e[2;5H\e[K\e[1;7H" ?d) '("alpha")))
      (key ?>)
      (should (equal (send "\e[1;5H    beta\e[K\e[1;9H" ?>) '("Column 5")))
      (send "\e[1;1H  7 literal text\e[K\e[1;1H")
      (should (equal (emacsvox-eat--vim-cursor-line emacsvox-eat--screen-snapshot) "  7 literal text")))))

(ert-deftest emacsvox-eat-vim-navigation-capitalization ()
  "Present capitals and all-caps words using the EAT buffer's reading settings."
  (let ((submit (symbol-function 'emacsvox-aural-submit)))
    (emacsvox-eat-test--with-vim
      (emacsvox-eat-mode-setup)
      (setq-local tts-caps t
                  emacsvox-capitalization-presentation 'spoken
                  emacsvox-audio-indentation t
                  emacsvox-indentation-presentation 'spoken)
      (send "\e[2;1H    Ready HTTP end\e[K\e[H")
      ;; Capture the prepared utterance, after the shared reader applies its cues.
      (cl-letf (((symbol-function 'emacsvox-aural-submit) submit)
                ((symbol-function 'tts-speak) (lambda (text) (push text speech))))
        (let* ((line (car (send "\e[4;1H2,5 All\e[2;5H" ?j)))
               (labels (cl-loop for plan in (emacsvox-aural--submission-plans-in line)
                                append (mapcar #'emacsvox-aural-concrete-action-text
                                               (emacsvox-aural-concrete-plan-before plan)))))
          (should (equal line "    Ready HTTP end"))
          (should (equal (delq nil labels) '("indent 4" "cap" "all caps"))))
        (setq-local emacsvox-capitalization-presentation 'tone)
        (dolist (motion `((?w "\e[4;1H2,11 All\e[2;11H" "HTTP" ,emacsvox-capitalization-all-caps-tone)
                          (?b "\e[4;1H2,5 All\e[2;5H" "Ready" ,emacsvox-capitalization-capital-tone)))
          (pcase-let* ((`(,key ,redraw ,expected ,tone) motion)
                       (word (car (send redraw key)))
                       (actions (get-text-property 0 emacsvox-aural-concrete-positioned-actions-property word)))
            (should (equal word expected))
            (should (length= actions 1))
            (should (= (emacsvox-aural-concrete-action-pitch
                        (emacsvox-aural-concrete-positioned-action-action (car actions)))
                       (plist-get tone :pitch)))))
        (setq-local tts-caps nil)
        (let ((word (car (send "\e[4;1H2,11 All\e[2;11H" ?w))))
          (should (equal word "HTTP"))
          (should-not (text-property-not-all
                       0 (length word) emacsvox-aural-concrete-positioned-actions-property nil word)))))))

(ert-deftest emacsvox-eat-vim-plain-and-blank-rows ()
  "Read a literal file row named blank and use the configured cue on an empty row."
  (emacsvox-eat-test--with-vim
    (let (actions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest args) (push args actions))))
        (send "\e[2;1Hblank\e[K\e[3;1H\e[K\e[H")
        (should (equal (send "\e[2;1H" ?j) '("blank")))
        (should-not actions)
        (should-not (send "\e[3;1H" 'down))
        (should (length= actions 1))
        (should (eq 'empty (plist-get (plist-get (car actions) :facts) :line-condition)))
        (should (eq 'replaceable (plist-get (car actions) :delivery-policy)))
        (should-not (send "\e[3;1H"))
        (should (length= actions 1))
        (setq speech nil)
        (emacsvox-eat-speak-current-row)
        (should (equal speech '("Current terminal row 3 of 4")))))))

(ert-deftest emacsvox-eat-vim-macro-feedback ()
  "Distinguish an observed replay result, an invisible request and literal input."
  (emacsvox-eat-test--with-vim
    (key ?q)
    (should (equal (send "\e[4;1Hrecording @a     1,1 All\e[H" ?a) '("Recording register a")))
    (should (equal (send "\e[4;1H\e[K1,1 All\e[H" ?q) '("Recording stopped")))
    (key ?@)
    (should (equal (send "\e[Hlpha one\e[K\e[H" ?a) '("Replay register a, lpha one")))
    (key ?@)
    (should (equal (send "\e[2;1Hedited below\e[K\e[H" ?a)
                   '("Replay register a, 1 visible row changed. Row 2, edited below")))
    (mapc #'key '(?@ ?@))
    (emacsvox-eat--vim-after-send)
    (should (timerp emacsvox-eat--vim-quiet-timer))
    (cancel-timer emacsvox-eat--vim-quiet-timer)
    (setq speech nil)
    (emacsvox-eat--vim-quiet-response (current-buffer) '(?@ ?@) "Replay last macro")
    (should (equal speech '("Replay last macro requested")))
    (should (equal (send "\e[Hpha one\e[K\e[H") '("Replay last macro, pha one")))
    (send "\e[4;1H-- INSERT --\e[K\e[H" ?i)
    (mapc #'key '(?@ ?a))
    (emacsvox-eat--vim-after-send)
    (should-not emacsvox-eat--vim-quiet-timer)
    (should (equal (send "@apha one\e[1;3H") '("@a")))))

(ert-deftest emacsvox-eat-vim-folds ()
  "Speak the rendered fold count and the row exposed when it opens."
  (emacsvox-eat-test--with-vim
    (mapc #'key '(?z ?f ?2))
    (should (equal (send "\e[H+--  3 lines: alpha one---------\e[K\e[H" ?j)
                   '("Fold created, 3 lines, alpha one")))
    (key ?z)
    (should (equal (send "\e[Halpha one\e[K\e[H" ?o) '("Fold opened, 3 lines, alpha one")))
    (key ?z)
    (should (equal (send "\e[H+--  3 lines: alpha one---------\e[K\e[H" ?c)
                   '("Fold closed, 3 lines, alpha one")))
    (key ?z)
    (should-not (send "\e[H" ?c))))

(ert-deftest emacsvox-eat-vim-filename-completion ()
  "Read the full name including spaces from the Ex prompt and Insert popup."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 72 4)
    (send "\e[4;1H:edit tw\e[K")
    (should (equal (send "o\\ words.txt" 9) '("two words.txt")))
    (send "\e[4;1H-- INSERT --\e[K\e[Hfind tw\e[K\e[1;8H" ?i)
    (key 24)
    (should (equal (send (concat "o words.txt\e[2;1H\e[7mtwo words.txt\e[0m\e[K"
                                 "\e[4;1H-- File name completion (^F^N^P) match 1 of 2\e[1;19H") 6)
                   '("two words.txt, 1 of 2")))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[1;8H" 5) '("Completion cancelled")))
    (key 24)
    (should (equal (send "\e[4;1H-- File name completion (^F^N^P) Pattern not found\e[1;8H" 6)
                   '("Pattern not found")))))

(ert-deftest emacsvox-eat-vim-ex-results-and-retention ()
  "Separate command output from file rows and retain the result with its prompt."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:set number?\e[K")
    (should (equal (send "\e[4;1Hnonumber   1,1 All\e[K\e[H" 'return) '("nonumber")))
    (send "\e[4;1H:%s/a/b/gn\e[K")
    (should (equal (send "\e[4;1H5 matches on 3 lines  1,1 All\e[K\e[H" 'return)
                   '("5 matches on 3 lines")))
    (let ((marks "Mark a, line 2, column 0, beta two. Press ENTER to continue"))
      (should (equal (send (concat "\e[2;1Hmark line  col file/text\e[K"
                                   "\e[3;1H a    2   0 beta two\e[K\e[4;1HPress ENTER to continue\e[K"))
                     (list marks)))
      (setq speech nil)
      (emacsvox-eat-speak-retained-status)
      (should (equal speech (list (concat "Retained terminal status: " marks)))))
    (should (equal (send (concat "\e[2;1HType Name Content\e[K\e[3;1H  l  \"a   note^J\e[K"
                                 "\e[4;1HPress ENTER to continue\e[K"))
                   '("Register a, note^J. Press ENTER to continue")))))

(ert-deftest emacsvox-eat-vim-buffers-tabs-and-quickfix ()
  "Prefer the active tab to a stale filename and speak a quickfix diagnostic."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:bnext\e[K")
    (should (equal (send "\e[Hsecond file\e[4;1H\"two\" 1L, 12B    1,1 All\e[H" 'return)
                   '("Buffer two, line 1, column 1, second file")))
    (key ?g)
    (should (equal (send "\e[H\e[1m one \e[0m two                  X\e[2;1Hfirst file\e[2;1H" ?t)
                   '("Tab one, line 1, column 1, first file")))
    (send "\e[4;1H:cprevious\e[K")
    (should (equal (send "\e[4;1H(1 of 3): missing comma   2,2 All\e[2;2H" 'return)
                   '("Result 1 of 3, line 2, column 2, missing comma")))))

(ert-deftest emacsvox-eat-vim-main-screen-tabs ()
  "A plain stock tab bar can confirm a neighbour after a known tab opens."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:tabedit one\e[K")
    (should (equal (send "\e[H two | one __________X\e[2;1Hfirst\e[K\e[4;1H\"one\" 1L, 6B   1,1 All\e[2;1H" 'return)
                   '("Tab one, line 1, column 1, first")))
    (key ?g)
    (should (equal (send "\e[2;1Hsecond\e[2;1H" ?t) '("Tab two, line 1, column 1, second")))
    (key ?g)
    (should (equal (send "\e[H new | one __________X\e[2;1Hfirst\e[K\e[2;1H" ?T)
                   '("Tab, line 1, column 1, first")))))

(ert-deftest emacsvox-eat-vim-help-two-repaints ()
  "Wait for the help split when the filename arrives first."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:help motion\e[K")
    (should-not (send "\e[4;1H\"intro.txt\" [readonly] 90L, 500B\e[K" 'return))
    (should (equal (send "\e[Hmotion help\e[K\e[2;1Hintro.txt [Help][RO]   20,1 All\e[K\e[H")
                   '("Help intro.txt, line 20, column 1, motion help")))))

(ert-deftest emacsvox-eat-vim-motion-follows-the-file-ruler-when-scrolling ()
  "Read a horizontally panned line and identical rows scrolling past the cursor."
  (emacsvox-eat-test--with-vim
    (should (equal (send "\e[Hlong tail\e[K\e[4;1H1,204 Top\e[K\e[1;9H" ?$) '(?l)))
    (should (equal (send "\e[Halpha one\e[K\e[4;1H1,1 Top\e[K\e[H" ?0) '(?a)))
    (send "\e[Hsame\e[K\e[2;1Hsame\e[K\e[3;1Hsame\e[K\e[4;1H38,1 50%\e[K\e[H")
    (should (equal (send "\e[4;1H37,1 50%\e[H" ?k) '("same")))
    (should (equal (send "\e[4;1H36,1 50%\e[H" 'up) '("same")))
    (should-not (send "\e[H" 'up))))

(ert-deftest emacsvox-eat-vim-end-on-an-omitted-space ()
  "Vim's final file column can land on a blank beyond the captured text."
  (emacsvox-eat-test--with-vim
    (send "\e[Hword\e[K\e[4;1H1,1 All\e[K\e[H")
    (should (equal (send "\e[1;5H  \e[4;1H1,7 All\e[K\e[1;7H" ?$) '(32)))))

(ert-deftest emacsvox-eat-vim-word-clipping-requires-visible-evidence ()
  "Distinguish a panned word from a complete word at the terminal edge."
  (emacsvox-eat-test--with-vim
    (send "\e[H6789TAIL\e[K\e[4;1H1,244 All\e[K\e[1;8H")
    (let ((prefix (make-string 40 ?a)))
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args)
                   (should (eq (plist-get args :delivery-policy) 'replaceable))
                   (push (list text (plist-get (plist-get args :facts) :word-clipping)) speech))))
        (should (equal (send (concat "\e[H" prefix "\e[4;1H1,1 All\e[K\e[H") ?b)
                       (list (list prefix 'continues-offscreen))))
        (should (equal (send "\e[H6789TAIL\e[K\e[4;1H1,244 All\e[K\e[1;8H" ?e)
                       '(("6789TAIL" starts-offscreen))))
        (send "\e[H      x\e[K\e[4;1H1,247 All\e[K\e[1;7H")
        (should (equal (send (concat "\e[H" prefix "\e[4;1H1,1 All\e[K\e[H") ?b)
                       (list (list prefix nil))))
        (send "\e[4;1H1,40 All\e[K\e[1;40H")
        (should (equal (send "\e[4;1H1,1 All\e[K\e[H" ?b) (list (list prefix nil))))))))

(ert-deftest emacsvox-eat-vim-pages-marks-and-find-repeat ()
  "Read the destination when a scroll reuses the same cursor cell."
  (emacsvox-eat-test--with-vim
    (should (equal (send "\e[Hrow 20\e[K\e[4;1H20,1 50%\e[H" 4)
                   '("Line 20, column 1, row 20")))
    (key ?m)
    (should (equal (send "\e[H" ?a) '("Mark a requested at line 20, column 1")))
    (key ?')
    (should (equal (send "\e[4;1H21,1 50%\e[2;1H" ?b) '("Line 21, column 1, beta two")))
    (should (equal (send "\e[4;1H20,1 50%\e[H" 15) '("Line 20, column 1, row 20")))
    (should (equal (send "\e[4;1H21,1 50%\e[2;1H" 9) '("Line 21, column 1, beta two")))
    (should (equal (send "\e[2;3H" ?\;) '(?t)))
    (should (equal (send "\e[2;1H" ?,) '(?b)))))

(ert-deftest emacsvox-eat-vim-last-nonblank-and-sentence-destinations ()
  "Read the last nonblank and distinguish two sentences on one screen row."
  (emacsvox-eat-test--with-vim
    (send "\e[HFirst.  Second.   \e[K\e[H")
    (key ?g)
    (should (equal (send "\e[1;15H" ?_) '(?.)))
    (should (equal (send "\e[4;1H1,9 Top\e[K\e[1;9H" ?\() '("Line 1, column 9, Second.")))
    (send "\e[4;1H1,1 Top\e[K\e[H")
    (should (equal (send "\e[4;1H1,9 Top\e[K\e[1;9H" ?\)) '("Line 1, column 9, Second.")))))

(ert-deftest emacsvox-eat-vim-jump-destinations ()
  "Speak confirmed word searches, character finds, bracket and paragraph jumps."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1Hbeta one\e[K\e[H")
    (key ?f)
    (should (equal (send "\e[1;7H" ?o) '(?o)))
    (should (equal (send "\e[2;6H" ?*) '("beta one")))
    (should (equal (send "\e[1;7H" ?#) '("alpha one")))
    (send "\e[2;1H(x)\e[K\e[2;1H")
    (should (equal (send "\e[4;1H2,3 Top\e[K\e[2;3H" ?%)
                   (list (concat "Line 2, column 3, " (emacsvox-eat--deleted-character-name ?\))))))
    (should (equal (send "\e[3;1H\e[K\e[4;1H3,1 Top\e[K\e[3;1H" ?}) '("Line 3")))))

(ert-deftest emacsvox-eat-vim-file-boundaries-use-normal-position-feedback ()
  "G and gg read the destination and notify on the same terms as buffer jumps."
  (emacsvox-eat-test--with-vim
    (cl-letf (((symbol-function 'emacsvox-icon) (lambda (icon &rest _) (push icon speech)))
              ((symbol-function 'tts-notify)
               (lambda (text &rest _)
                 (should (eq (get-text-property 0 'personality text) 'voice-monotone-extra))
                 (push (string-trim text) speech)))
              ((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest args) (push (plist-get (plist-get args :facts) :line-condition) speech))))
      (should (equal (send "\e[4;1H3,1 All\e[K\e[3;1H" ?G) '(large-movement "gamma" "bottom")))
      (key ?G)
      (emacsvox-eat--vim-after-send)
      (should (timerp emacsvox-eat--vim-quiet-timer))
      (setq speech nil)
      (emacsvox-eat--vim-quiet-response (current-buffer) '(?G) 100)
      (should (equal (reverse speech) '(large-movement "gamma" "bottom")))
      (key ?g)
      (should (equal (send "\e[4;1H1,1 All\e[K\e[H" ?g) '(large-movement "alpha one" "top")))
      (key ?2)
      (should (equal (send "\e[4;1H2,1 All\e[K\e[2;1H" ?G) '("Line 2, beta two")))
      (should (equal (send "\e[3;1H\e[K\e[4;1H3,0-1 All\e[K\e[3;1H" ?G)
                     '(large-movement empty "bottom")))
      (send "\e[4;1H-- INSERT --\e[K\e[3;1H" ?i)
      (should (equal (send "G" ?G) '(?G))))))

(ert-deftest emacsvox-eat-vim-yank-delete-word-and-repeat ()
  "Read a completed yank request and the results of a deletion and repeat."
  (emacsvox-eat-test--with-vim
    (key ?y)
    (key ?y)
    (should-not (send "\e[4;1H            y     1,1 Top\e[H"))
    (should (equal (send "\e[4;1H\e[K1,1 Top\e[H") '("Yank line, alpha one")))
    (key ?y)
    (should (equal (send "\e[H" ?y) '("Yank line, alpha one")))
    (key ?d)
    (should (equal (send "\e[Hone\e[K\e[H" ?w) '("alpha")))
    (should (equal (send "\e[H\e[K" ?.) '("Repeated change, blank")))
    (send "\e[4;1H-- INSERT --\e[K\e[H" ?i)
    (key ?y)
    (should (equal (send "yy" ?y) '("yy")))))

(ert-deftest emacsvox-eat-vim-yank-motions-and-counts ()
  "Speak the requested extent, including backwards yanks that move the cursor."
  (emacsvox-eat-test--with-vim
    (send "\e[H  alpha beta\e[K\e[4;1H1,9 All\e[K\e[1;9H")
    (key ?y)
    (should (equal (send "\e[1;9H" ?$) '("Yank to end, beta")))
    (key ?y)
    (should (equal (send "\e[4;1H1,3 All\e[1;3H" ?^) '("Yank to first nonblank, alpha, space")))
    (key ?y)
    (should (equal (send "\e[4;1H1,1 All\e[H" ?0) '("Yank to start, 2 spaces")))
    (mapc #'key '(?2 ?y ?2))
    (should (equal (send "\e[H" ?w) '("Yank 4 words")))
    (mapc #'key '(?y ?2))
    (should (equal (send "\e[H" ?$) '("Yank through 2 lines")))
    (mapc #'key '(?y ?1))
    (should-not (send "\e[H" ?0))
    (should (equal (send "\e[H" ?w) '("Yank 10 words")))
    (mapc #'key '(?5 ?y))
    (should (equal (send "\e[4;1H3 lines yanked    1,1 All\e[K\e[H" ?y) '("3 lines yanked")))))

(ert-deftest emacsvox-eat-vim-yank-with-no-redraw ()
  "A silent yank needs Normal-mode evidence and produces only one response."
  (emacsvox-eat-test--with-vim
    (setq speech nil)
    (mapc #'key '(?y ?$))
    (emacsvox-eat--vim-quiet-response (current-buffer) '(?y ?$) 'yank)
    (should-not speech)
    (setq emacsvox-eat--vim-normal-evidence t)
    (emacsvox-eat--vim-after-send)
    (should (timerp emacsvox-eat--vim-quiet-timer))
    (emacsvox-eat--vim-quiet-response (current-buffer) '(?y ?$) 'yank)
    (should (equal speech '("Yank to end, alpha one")))
    (should-not (send "\e[H"))))

(ert-deftest emacsvox-eat-vim-backspace-over-trailing-spaces ()
  "Read the erased space when its blank terminal cell stays on screen."
  (emacsvox-eat-test--with-vim
    (send "\e[Hword  \e[K\e[4;1H-- INSERT --     1,7 All\e[K\e[1;7H" ?A)
    (should (equal (send "\e[4;20H6 All\e[1;6H" 'backspace) '(32)))
    (should (equal (send "\e[4;20H5 All\e[1;5H" 'backspace) '(32)))
    (should-not (send "\e[1;5H" 'backspace))))

(ert-deftest emacsvox-eat-vim-normal-deletes-trailing-space-and-line-suffix ()
  "Read x at a blank last cell and the text d$ removes."
  (emacsvox-eat-test--with-vim
    (send "\e[Hword   \e[K\e[4;1H1,7 All\e[K\e[1;7H")
    (should (equal (send "\e[4;1H1,6 All\e[1;6H" ?x) '(32)))
    (should-not (send "\e[1;6H" ?x))
    (send "\e[Hword test\e[K\e[1;6H")
    (key ?d)
    (should (equal (send "\e[K\e[1;5H" ?$) '("test")))))

(ert-deftest emacsvox-eat-vim-insert-word-line-erase-and-tabs ()
  "Use the displayed deletion and tab width, including a retained suffix."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[1;10H" ?A)
    (should (equal (send "\e[1;7H\e[K" 23) '("one")))
    (send "\e[1;7Hlast\e[1;7H")
    (should (equal (send "\e[Hlast\e[K\e[H" 21) '("alpha")))
    (should (equal (send "\e[H    last\e[1;5H" 'tab) '("Column 5")))
    (should (equal (send "\e[H        last\e[1;9H" 9) '("Column 9")))
    (should-not (send "\e[1;9H" 21))))

(ert-deftest emacsvox-eat-vim-selection-text-and-review ()
  "Include Vim's unstyled cursor cell and follow the selection as it shrinks."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- VISUAL --     1    1,1 All\e[H" ?v)
    (should (equal (send "\e[H\e[7malph\e[0ma\e[4;18H5    1,5 All\e[1;5H" ?e)
                   '("5 columns selected, alpha")))
    (should (equal (send "\e[H\e[7malp\e[0mha\e[4;18H4    1,4 All\e[1;4H" ?h)
                   '("4 columns selected, alph"))) ; codespell:ignore alph
    (setq speech nil)
    (emacsvox-eat-speak-vim-selection)
    (should (equal speech '("Visible selection, alph"))) ; codespell:ignore alph
    (let ((review (save-window-excursion (emacsvox-eat-review-screen))))
      (unwind-protect
          (progn
            (send "\e[Halpha\e[4;1H\e[K1,4 All\e[1;4H" 'escape)
            (with-current-buffer review
              (setq speech nil)
              (emacsvox-eat-speak-vim-selection)
              (should (equal speech '("Visible selection, alph"))))) ; codespell:ignore alph
        (kill-buffer review)))))

(ert-deftest emacsvox-eat-vim-selection-changes-type-swaps-and-restores ()
  "Follow the fixed end across Visual mode changes and read a restored count."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- VISUAL --    1,1 All\e[H" ?v)
    (send "\e[4;1H-- VISUAL --    2,1 All\e[2;1H" ?j)
    (send "\e[4;1H-- VISUAL LINE --    2,1 All\e[2;1H" ?V)
    (should (equal (send "\e[4;1H-- VISUAL LINE --    3,1 All\e[3;1H" ?j) '("3 lines selected")))
    (should (equal (send "\e[4;1H-- VISUAL LINE --    1,1 All\e[H" ?o) '("3 lines selected")))
    (send "\e[4;1H1,1 All\e[K\e[H" 'escape)
    (key ?g)
    (send "\e[4;1H-- VISUAL LINE --   3   1,1 All\e[H" ?v)
    (should (equal (send "\e[4;1H-- VISUAL LINE --   2   2,1 All\e[2;1H" ?j)
                   '("2 lines selected, beta two")))))

(ert-deftest emacsvox-eat-vim-review-selected-whitespace-and-exclusive-end ()
  "Speak the selected text and extent, including a space or an empty file line."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- VISUAL --      1      1,6 All\e[K\e[1;6H" ?v)
    (setq speech nil)
    (emacsvox-eat-speak-vim-selection)
    (should (equal speech '("Visible selection, space")))
    (send "\e[4;1H1,1 All\e[K\e[H" 'escape)
    (send "\e[4;1H-- VISUAL --      1      1,1 All\e[K\e[H" ?v)
    (should (equal (send "\e[H\e[7ma\e[0m\e[4;26H1,2 All\e[1;2H" ?l)
                   '("1 column selected, a")))
    (send "\e[Halpha\e[3;1H\e[K\e[4;1H3,1 All\e[K\e[3;1H" 'escape)
    (send "\e[4;1H-- VISUAL LINE --   1    3,1 All\e[K\e[3;1H" ?V)
    (let ((review (save-window-excursion (emacsvox-eat-review-screen))))
      (unwind-protect
          (with-current-buffer review
            (setq speech nil)
            (emacsvox-eat-speak-vim-selection)
            (should (equal speech '("Visible selection, blank line"))))
        (kill-buffer review)))))

(ert-deftest emacsvox-eat-vim-normal-operators ()
  "Read the rendered replacement, deletion, indentation, join and yank request."
  (emacsvox-eat-test--with-vim
    (key ?r)
    (should (equal (send "\e[Hx\e[H" ?x) '("Replaced a with x")))
    (should (equal (send "\e[HX\e[1;2H" ?~) '("cap x")))
    (should (equal (send "\e[K\e[H" ?D) '("lpha one")))
    (send "\e[Halpha one\e[1;3H")
    (mapc #'key '(?d ?i))
    (should (equal (send "\e[H one\e[K\e[H" ?w) '("alpha")))
    (send "\e[Halpha one\e[H")
    (key ?y)
    (should (equal (send "\e[H" ?w) '("Yank word, alpha")))
    (key ?>)
    (should (equal (send "\e[H    alpha one\e[1;5H" ?>) '("Column 5")))
    (key ?<)
    (should (equal (send "\e[Halpha one\e[K\e[H" ?<) '("Column 1")))
    (should (equal (send "\e[1;10H beta two\e[2;1Hgamma\e[K\e[1;10H" ?J)
                   '("Joined, alpha one beta two")))
    (mapc #'key '(?3 ?d))
    (should (equal (send "\e[Hlast\e[K\e[4;1H3 fewer lines    1,1 All\e[H" ?d)
                   '("3 lines deleted, last")))))

(ert-deftest emacsvox-eat-vim-insert-arrows-and-change-word-echo ()
  "Read Insert arrow destinations and keep the first replacement characters."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[H" ?i)
    (should (equal (send "\e[1;2H" 'right) '(?l)))
    (should (equal (send "\e[2;2H" 'down) '("beta two")))
    (should (equal (send "\e[1;2H" 'up) '("alpha one")))
    (should (equal (send "\e[H" 'left) '(?a)))
    (send "\e[4;1H\e[K\e[H" 'escape)
    (key ?c)
    (should (equal (send "\e[H one\e[K\e[4;1H-- INSERT --\e[H" ?w) '("Insert mode")))
    (mapc #'key (string-to-list "new"))
    (should (equal (send "new one\e[1;4H") '("new")))
    (send "\e[4;1H\e[K\e[H" 'escape)
    (mapc #'key (string-to-list "cwblue"))
    (should (equal (send "\e[Hblue one\e[K\e[4;1H-- INSERT --\e[1;5H")
                   '("Insert mode" "blue")))))

(ert-deftest emacsvox-eat-vim-first-motion-after-escape ()
  "Read the first line reached whether Escape and movement repaint together or apart."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[2;4H" ?i)
    (key 'escape)
    (should (equal (send "\e[4;1H1,3 All\e[K\e[1;3H" ?k) '("Normal mode. alpha one")))
    (should (equal emacsvox-eat--last-status-text "Normal mode"))
    (should (equal (plist-get emacsvox-eat--last-likely-focus :text) "alpha one"))
    ;; Escape alone moves left.  Keep the pending j until the row changes.
    (send "\e[4;1H-- INSERT --\e[K\e[1;4H" ?a)
    (mapc #'key '(escape ?j))
    (should (equal (send "\e[4;1H1,3 All\e[K\e[1;3H") '("Normal mode")))
    (should (equal (send "\e[4;1H2,3 All\e[K\e[2;3H") '("beta two")))))

(ert-deftest emacsvox-eat-vim-delayed-and-partial-echo ()
  "Handle a late reply, acknowledge partial echoes and discard stale typing."
  (emacsvox-eat-test--with-vim
    (let ((clock (symbol-function 'float-time)))
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional time) (- (funcall clock time) 1.25))))
        (key ?j)))
    (should (equal (send "\e[2;1H") '("beta two")))
    (mapc #'key (append ":set noshowmode" '(return)))
    (should-not (send "\e[4;1H:set noshowmode    2,1 Top\e[K\e[2;1H"))
    ;; Without showmode, the i can cause no redraw of its own.
    (mapc #'key '(?i ?a ?j ?k ?l))
    (should (equal (send "\e[2;1Hajbeta two\e[2;3H") '("aj")))
    (should (equal (send "\e[2;3Hklbeta two\e[2;5H") '("kl")))
    (key ?j)
    (emacsvox-eat--set-application-profile 'terminal)
    (emacsvox-eat--set-application-profile 'vim)
    (should-not (send "\e[3;1H"))
    (key ?x)
    (setq emacsvox-eat--vim-deadline (1- (float-time)))
    (should-not (send "xgamma\e[3;2H"))
    (should-not emacsvox-eat--vim-keys)
    (mapc #'key '(?i ?j ?k))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[3;2H") '("Insert mode")))
    (should (equal (send "jkgamma\e[3;4H") '("jk")))))

(ert-deftest emacsvox-eat-vim-split-reads-the-active-ruler ()
  "Use the cursor's status line even when another window shows a different ruler."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 40 7)
    (send (concat "\e[2J\e[Halpha\e[2;1Hbeta\e[3;1H\e[7mfirst    1,1 All\e[0m"
                  "\e[4;1Hother\e[6;1H\e[7msecond  80,5 Bot\e[0m\e[H"))
    (key ?2)
    (should (equal (send "\e[3;10H\e[7m2,1 All\e[0m\e[2;1H" ?G) '("Line 2, beta")))
    (key ?m)
    (should (equal (send "\e[2;1H" ?a) '("Mark a requested at line 2, column 1")))
    (send "\e[3;1Hfirst    2,1 All\e[K\e[6;1H\e[K\e[2;1H")
    (should-not (plist-get (emacsvox-eat--vim-status emacsvox-eat--screen-snapshot) :ruler))))

(ert-deftest emacsvox-eat-vim-split-reads-the-active-window ()
  "Styled dividers delimit either window.  A literal pipe remains file text."
  (emacsvox-eat-test--with-vim
    (send "\e[Hleft  \e[7m|\e[0mRIGHT\e[2;1Hone|a \e[7m|\e[0mTWO\e[3;1Hthree \e[7m|\e[0mFOUR\e[H")
    (should (equal (send "\e[2;1H" ?j) '("one|a")))
    (send "\e[4;1HE486: Pattern not found: z\e[K\e[2;1H")
    (key 23)
    (should (equal (send "\e[2;8H" ?w) '("Right window, TWO")))
    (should (equal (send "\e[3;8H" ?j) '("FOUR")))
    (setq speech nil)
    (emacsvox-eat-speak-current-row)
    (should (equal speech '("Current terminal row 3 of 4: FOUR")))
    (send "\e[3;1Hthree            \e[K\e[3;1H")
    (should (equal (send "\e[3;1Hhree\e[K\e[3;1H" ?x) '(?t)))
    (send "\e[3;1H\e[K")
    (should (equal (send "\e[3;1Hree\e[3;1H" ?x) '("Current row, ree")))))

(ert-deftest emacsvox-eat-menu-fixture-tracks-selection-with-fixed-cursor ()
  "A whiptail-shaped style transfer speaks one selected row."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list (substring-no-properties content)
                                   arguments)
                             submissions))))
            (eat-term-resize eat-terminal 24 5)
            (emacsvox-eat-test--deliver-screen eat-terminal "shell$ ")
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             (concat
              "\e[?1049h\e[2J\e[H\e[7mMenu\e[0m"
              "\e[2;1H\e[7mOne\e[0m\e[3;1HTwo"
              "\e[4;1HChoose\e[?25l"))
            (setq submissions nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             "\e[2;1H\e[0mOne\e[3;1H\e[7mTwo\e[0m\e[4;7H"
             'down)
            (should
             (equal (mapcar #'car submissions) '("Highlight: Two")))
            (should
             (equal (plist-get emacsvox-eat--last-likely-focus :text)
                    "Two"))
            (should
             (eq (plist-get emacsvox-eat--last-likely-focus :confidence)
                 'high)))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-progress-fixture-coalesces-real-rewrites ()
  "Real carriage-return progress is replaceable, throttled, and final-aware."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (now 100.0)
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                    ((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list (substring-no-properties content)
                                   arguments)
                             submissions))))
            (eat-term-resize eat-terminal 24 3)
            (emacsvox-eat-test--deliver-screen eat-terminal "Progress 0%")
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\rProgress 10%")
            (setq now 100.5)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\rProgress 20%")
            (should (equal emacsvox-eat--last-status-text "Progress 20%"))
            (setq now 100.6)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\rProgress 100%")
            (setq submissions (nreverse submissions))
            (should
             (equal (mapcar #'car submissions)
                    '("Progress 10%" "Progress 100%")))
            (dolist (submission submissions)
              (should
               (eq (plist-get (cadr submission) :delivery-policy)
                   'replaceable))))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-real-sgr-styles-have-normalized-traits ()
  "Every recoverable EAT SGR category has a data-only semantic trait."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 120 4)
            (eat-term-process-output
             eat-terminal
             (concat
              "plain "
              "\e[1mbold\e[0m \e[2mfaint\e[0m "
              "\e[3mitalic\e[0m \e[4munder\e[0m "
              "\e[5mblink\e[0m \e[6mfast\e[0m "
              "\e[7minverse\e[0m \e[8mconceal\e[0m "
              "\e[9mcross\e[0m \e[31mred\e[0m "
              "\e[44mbluebg\e[0m \e[11mfont1\e[0m"))
            (eat-term-redisplay eat-terminal)
            (let ((snapshot (emacsvox-eat--capture-screen)))
              (dolist
                  (case
                   '(("bold" bold)
                     ("faint" faint)
                     ("italic" italic)
                     ("under" underline)
                     ("blink" blink)
                     ("fast" blink)
                     ("inverse" inverse-like foreground-color
                      background-color)
                     ("cross" crossed-out)
                     ("red" foreground-color)
                     ("bluebg" background-color)
                     ("font1" alternate-font)))
                (should
                 (equal
                  (emacsvox-eat-test--traits-for-text snapshot (car case))
                  (cdr case))))
              (should
               (seq-some
                (lambda (run)
                  (memq 'concealed (plist-get (caddr run) :traits)))
                (plist-get snapshot :styles)))
              (should-not
               (seq-some
                (lambda (run)
                  (memq 'eat-term-font-0
                        (plist-get
                         (plist-get (caddr run) :face) :faces)))
                (plist-get snapshot :styles)))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-metadata-is-control-free-and-bounded ()
  "Untrusted terminal metadata loses controls, properties, and excess text."
  (let* ((short
          (propertize
           (concat "  Router" (string 7) "CLI" (string 10) "  ")
           'face 'bold))
         (clean (emacsvox-eat--sanitize-metadata-value short))
         (long
          (emacsvox-eat--sanitize-metadata-value
           (concat (make-string 300 ?x) (string 7)))))
    (should (equal clean "Router CLI"))
    (should-not (text-properties-at 0 clean))
    (should-not (string-match-p "[[:cntrl:]]" clean))
    (should (string-suffix-p "…" long))
    (should (<= (length long)
                (1+ emacsvox-eat--maximum-metadata-characters)))
    (should-not (string-match-p "[[:cntrl:]]" long))))

(ert-deftest emacsvox-eat-real-title-snapshot-is-bounded ()
  "A long OSC title is bounded in the public EAT screen snapshot."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-process-output
             eat-terminal
             (concat "\e]2;" (make-string 300 ?x) "\a"))
            (eat-term-redisplay eat-terminal)
            (let ((title
                   (plist-get (emacsvox-eat--capture-screen) :title)))
              (should (string-suffix-p "…" title))
              (should (= (length title)
                         (1+ emacsvox-eat--maximum-metadata-characters)))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-snapshot-excludes-scrollback ()
  "A screen snapshot begins at EAT's public visible-display boundary."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 12 2)
            (eat-term-process-output
             eat-terminal "old-one\r\nold-two\r\nvisible")
            (eat-term-redisplay eat-terminal)
            (let ((snapshot (emacsvox-eat--capture-screen)))
              (should-not
               (string-match-p "old-one" (plist-get snapshot :text)))
              (should
               (string-match-p "visible" (plist-get snapshot :text)))
              (should
               (=
                (plist-get snapshot :display-beginning)
                (marker-position
                 (eat-term-display-beginning eat-terminal))))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-snapshot-tracks-alternate-display ()
  "A screen snapshot records alternate-screen state without private data."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 20 4)
            (eat-term-process-output eat-terminal "Main")
            (eat-term-process-output eat-terminal "\e[?1049hAlt")
            (eat-term-redisplay eat-terminal)
            (let ((snapshot (emacsvox-eat--capture-screen)))
              (should (plist-get snapshot :alternate-screen))
              (should (equal (plist-get snapshot :text) "Alt")))
            (eat-term-process-output eat-terminal "\e[?1049l")
            (eat-term-redisplay eat-terminal)
            (let ((snapshot (emacsvox-eat--capture-screen)))
              (should-not (plist-get snapshot :alternate-screen))
              (should (equal (plist-get snapshot :text) "Main"))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-diff-classifies-unchanged-and-cursor-only ()
  "Screen diffs keep cursor motion separate from content changes."
  (let* ((old '(:generation 3 :text "one\ntwo" :rows ("one" "two")
                :styles nil :cursor-row 0 :cursor-column 1
                :cursor-type box :size (20 . 4) :alternate-screen nil
                :title "shell" :cwd "/tmp/"))
         (unchanged (emacsvox-eat--screen-diff old (copy-tree old)))
         (new (copy-tree old)))
    (should (plist-get unchanged :comparable))
    (should (plist-get unchanged :unchanged))
    (should-not (plist-get unchanged :changes))
    (setf (plist-get new :cursor-row) 1
          (plist-get new :cursor-column) 2)
    (let ((diff (emacsvox-eat--screen-diff old new)))
      (should (equal (plist-get diff :changes) '(cursor)))
      (should (plist-get diff :cursor-moved))
      (should-not (plist-get diff :text-changed))
      (should-not (plist-get diff :style-changed)))))

(ert-deftest emacsvox-eat-screen-diff-extracts-inserted-rows ()
  "Screen diffs retain inserted completion or help rows in display order."
  (let* ((old '(:generation 1 :text "$ git pu" :rows ("$ git pu")
                :styles nil :cursor-row 0 :cursor-column 8
                :cursor-type box :size (80 . 24) :alternate-screen nil
                :title nil :cwd "/tmp/"))
         (new (copy-tree old)))
    (setf (plist-get new :text) "pull  push\n$ git pu"
          (plist-get new :rows) '("pull  push" "$ git pu")
          (plist-get new :cursor-row) 1)
    (let* ((diff (emacsvox-eat--screen-diff old new))
           (rows (plist-get diff :row-change)))
      (should (equal (plist-get diff :changes) '(text cursor)))
      (should (equal (plist-get diff :text-change)
                     '(:start 0 :old-end 0 :new-end 11)))
      (should (= (plist-get rows :start) 0))
      (should (= (plist-get rows :old-end) 0))
      (should (= (plist-get rows :new-end) 1))
      (should-not (plist-get rows :old-rows))
      (should (equal (plist-get rows :new-rows) '("pull  push"))))))

(ert-deftest emacsvox-eat-screen-diff-finds-same-length-and-style-changes ()
  "Screen diffs detect carriage-return-like and style-only replacement."
  (let* ((plain '(:generation 1 :text "progress 10%" :rows ("progress 10%")
                  :styles nil :cursor-row 0 :cursor-column 12
                  :cursor-type box :size (20 . 2) :alternate-screen nil
                  :title nil :cwd "/tmp/"))
         (progress (copy-tree plain))
         (highlight (copy-tree plain)))
    (setf (plist-get progress :text) "progress 20%"
          (plist-get progress :rows) '("progress 20%")
          (plist-get highlight :styles)
          '((0 8 (:face (:faces (eat-term-bold))))))
    (let ((diff (emacsvox-eat--screen-diff plain progress)))
      (should (equal (plist-get diff :changes) '(text)))
      (should (equal (plist-get diff :text-change)
                     '(:start 9 :old-end 10 :new-end 10))))
    (let ((diff (emacsvox-eat--screen-diff plain highlight)))
      (should (equal (plist-get diff :changes) '(style)))
      (should-not (plist-get diff :text-changed))
      (should (plist-get diff :style-changed))
      (should (equal (plist-get diff :style-change)
                     '(:start 0 :old-end 8 :new-end 8))))))

(ert-deftest emacsvox-eat-screen-diff-classifies-metadata-independently ()
  "Resize, alternate display, title, CWD, and cursor type stay semantic."
  (let* ((old '(:generation 4 :text "prompt" :rows ("prompt")
                :styles nil :cursor-row 0 :cursor-column 6
                :cursor-type box :size (80 . 24) :alternate-screen nil
                :title "local" :cwd "/tmp/"))
         (new (copy-tree old)))
    (setf (plist-get new :cursor-type) 'bar
          (plist-get new :size) '(100 . 30)
          (plist-get new :alternate-screen) t
          (plist-get new :title) "editor"
          (plist-get new :cwd) "/tmp/project/")
    (let ((diff (emacsvox-eat--screen-diff old new)))
      (should
       (equal
        (plist-get diff :changes)
        '(cursor-type size alternate-screen title cwd)))
      (should-not (plist-get diff :text-changed))
      (should-not (plist-get diff :cursor-moved)))))

(ert-deftest emacsvox-eat-screen-diff-refuses-cross-generation-comparison ()
  "Initial and replacement generations do not manufacture content diffs."
  (let* ((old '(:generation 4 :text "old secret" :rows ("old secret")
                :styles nil :cursor-row 0 :cursor-column 10
                :cursor-type box :size (80 . 24) :alternate-screen nil))
         (new '(:generation 5 :text "new prompt" :rows ("new prompt")
                :styles nil :cursor-row 0 :cursor-column 10
                :cursor-type box :size (80 . 24) :alternate-screen nil))
         (initial (emacsvox-eat--screen-diff nil new))
         (replacement (emacsvox-eat--screen-diff old new)))
    (should (equal (plist-get initial :changes) '(initial)))
    (should (plist-get initial :initial))
    (should-not (plist-get initial :comparable))
    (should (equal (plist-get replacement :changes) '(generation)))
    (should (plist-get replacement :generation-changed))
    (should-not (plist-get replacement :text-changed))
    (should-not (plist-get replacement :row-change))))

(ert-deftest emacsvox-eat-focus-classifier-finds-one-paired-style-move ()
  "A compact inverse region moved by navigation is a likely highlight."
  (let* ((text "Header\nOne\nTwo\nFooter")
         (selected
          '(:face
            (:attributes
             ((:foreground . "default-bg")
              (:background . "default-fg")))
            :traits
            (inverse-like foreground-color background-color)))
         (old
          (list :generation 3 :text text
                :rows '("Header" "One" "Two" "Footer")
                :styles (list (list 0 6 selected) (list 7 10 selected))
                :cursor-row 1 :cursor-column 1 :cursor-type nil
                :size '(40 . 4) :alternate-screen t))
         (new
          (list :generation 3 :text text
                :rows '("Header" "One" "Two" "Footer")
                :styles (list (list 0 6 selected) (list 11 14 selected))
                :cursor-row 2 :cursor-column 1 :cursor-type nil
                :size '(40 . 4) :alternate-screen t))
         (diff (emacsvox-eat--screen-diff old new))
         (navigation '(:generation 3 :direction down))
         (focus
          (emacsvox-eat--likely-focus-change old new diff navigation)))
    (should (equal (plist-get focus :kind) 'highlight))
    (should (equal (plist-get focus :text) "Two"))
    (should (= (plist-get focus :row-start) 2))
    (should (memq 'inverse-like (plist-get focus :traits)))
    (should (eq (plist-get focus :confidence) 'high))
    (should (>= (plist-get focus :score) 8))))

(ert-deftest emacsvox-eat-focus-classifier-scans-dense-highlights-once ()
  "Find the moved label in a dense display with linear comparison cost."
  (let* ((selected '(:traits (inverse-like)))
         (grid (apply #'concat (make-list 30 "x ")))
         (text (concat "One\n" grid "\nTwo\n" grid "\n" grid "\n" grid))
         (static (cl-loop for i below (length text)
                          when (eq (aref text i) ?x)
                          collect (list i (1+ i) selected)))
         (old (list :generation 1 :text text :rows (split-string text "\n")
                    :styles (cons (list 0 3 selected) static)
                    :cursor-row 0 :cursor-column 0 :size '(60 . 6)))
         (new (copy-sequence old))
         (start (string-match "Two" text))
         (compare (symbol-function 'emacsvox-eat--same-highlight-region-p))
         (comparisons 0))
    (setf (plist-get new :styles)
          (append (seq-take static 30) (list (list start (+ start 3) selected))
                  (nthcdr 30 static))
          (plist-get new :cursor-row) 2)
    (cl-letf (((symbol-function 'emacsvox-eat--same-highlight-region-p)
               (lambda (a b) (cl-incf comparisons) (funcall compare a b))))
      (let ((focus (emacsvox-eat--likely-focus-change
                    old new (emacsvox-eat--screen-diff old new)
                    '(:generation 1 :direction down))))
        (should (equal (plist-get focus :text) "Two"))
        (should (eq (plist-get focus :confidence) 'high))
        (should (<= comparisons (* 2 (1+ (length static)))))))))

(ert-deftest emacsvox-eat-focus-classifier-rejects-weak-style-evidence ()
  "Static headers, theme repaint, resize, and wrong direction fail closed."
  (let* ((text "Header\nOne\nTwo")
         (selected
          '(:face (:attributes ((:background . "selected")))
            :traits (background-color)))
         (rethemed
          '(:face (:attributes ((:background . "other-theme")))
            :traits (background-color)))
         (underline '(:face (:attributes ((:underline . t)))
                      :traits (underline)))
         (old
          (list :generation 1 :text text :rows '("Header" "One" "Two")
                :styles (list (list 0 6 selected))
                :cursor-row 0 :cursor-column 0
                :size '(30 . 3) :alternate-screen t))
         (static-new (copy-tree old))
         (theme-new (copy-tree old)))
    (setf (plist-get static-new :styles)
          (list (list 0 6 selected) (list 11 14 underline))
          (plist-get theme-new :styles) (list (list 0 6 rethemed)))
    (should-not
     (emacsvox-eat--likely-focus-change
      old static-new (emacsvox-eat--screen-diff old static-new)
      '(:generation 1 :direction down)))
    (should-not
     (emacsvox-eat--likely-focus-change
      old theme-new (emacsvox-eat--screen-diff old theme-new)
      '(:generation 1 :direction down)))
    (let* ((moved (copy-tree old))
           (moved-styles (list (list 7 10 selected))))
      (setf (plist-get moved :styles) moved-styles
            (plist-get moved :cursor-row) 1)
      (let ((diff (emacsvox-eat--screen-diff old moved)))
        (should-not
         (emacsvox-eat--likely-focus-change
          old moved diff '(:generation 1 :direction up)))
        (setf (plist-get diff :size-changed) t)
        (should-not
         (emacsvox-eat--likely-focus-change
          old moved diff '(:generation 1 :direction down)))))))

(ert-deftest emacsvox-eat-focus-classifier-rejects-multiple-style-moves ()
  "Multiple simultaneous highlight transfers are not assigned one focus."
  (let* ((text "A\nB\nC\nD")
         (selected
          '(:face (:attributes ((:background . "selected")))
            :traits (background-color)))
         (old
          (list :generation 2 :text text :rows '("A" "B" "C" "D")
                :styles (list (list 0 1 selected) (list 4 5 selected))
                :cursor-row 0 :cursor-column 0
                :size '(20 . 4) :alternate-screen t))
         (new (copy-tree old)))
    (setf (plist-get new :styles)
          (list (list 2 3 selected) (list 6 7 selected))
          (plist-get new :cursor-row) 1)
    (should-not
     (emacsvox-eat--likely-focus-change
      old new (emacsvox-eat--screen-diff old new)
      '(:generation 2 :direction down)))))

(ert-deftest emacsvox-eat-focus-classifier-uses-alternate-screen-cursor-row ()
  "Correlated vertical cursor motion can identify an unchanged TUI row."
  (let* ((old
          '(:generation 7 :text "One\nTwo" :rows ("One" "Two")
            :styles nil :cursor-row 0 :cursor-column 0
            :size (20 . 2) :alternate-screen t))
         (new (copy-tree old)))
    (setf (plist-get new :cursor-row) 1)
    (let* ((diff (emacsvox-eat--screen-diff old new))
           (focus
            (emacsvox-eat--likely-focus-change
             old new diff '(:generation 7 :direction down))))
      (should (eq (plist-get focus :kind) 'cursor-row))
      (should (equal (plist-get focus :text) "Two"))
      (should (eq (plist-get focus :confidence) 'medium)))
    (setf (plist-get new :alternate-screen) nil)
    (should-not
     (emacsvox-eat--likely-focus-change
      old new (emacsvox-eat--screen-diff old new)
      '(:generation 7 :direction down)))))

(ert-deftest emacsvox-eat-high-confidence-focus-is-native-and-replaceable ()
  "A high-confidence highlight is retained and submitted only once."
  (with-temp-buffer
    (let* ((emacsvox-eat--generation 6)
           (focus
            '(:kind highlight :text "Two" :confidence high :score 11
              :identity (highlight 6 2 0 selected "Two")))
           (diff (list :style-changed t :likely-focus focus))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-eat--screen-quiesced diff '(:generation 6))
        (emacsvox-eat--screen-quiesced diff '(:generation 6)))
      (should (= (length submissions) 1))
      (should (eq emacsvox-eat--last-likely-focus focus))
      (should
       (equal
        emacsvox-eat--last-focus-presentation-identity
        (plist-get focus :identity)))
      (let* ((submission (car submissions))
             (arguments (cadr submission))
             (facts (plist-get arguments :facts))
             (key (plist-get arguments :replacement-key)))
        (should (equal (car submission) "Highlight: Two"))
        (should
         (equal
          facts
          '(:role command-output
            :command-interaction-kind shell
            :events (focus-entered)
            :command-operation output-navigation)))
        (should
         (emacsvox-aural-normalize-input
          facts '(:module eat :occasion navigation)))
        (should (eq (plist-get arguments :occasion) 'navigation))
        (should (eq (plist-get arguments :delivery-policy) 'replaceable))
        (should (equal (butlast key 2) '(eat focus)))
        (should (= (car (last key)) 6))))))

(ert-deftest emacsvox-eat-medium-highlight-is-retained-but-not-automatic ()
  "Uncertain style focus remains reviewable without automatic speech."
  (with-temp-buffer
    (let* ((focus
            '(:kind highlight :text "Possible" :confidence medium :score 8
              :identity (highlight 0 1 0 selected "Possible")))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-eat--screen-quiesced
         (list :style-changed t :likely-focus focus)
         '(:generation 0)))
      (should-not submissions)
      (should (eq emacsvox-eat--last-likely-focus focus))
      (should-not emacsvox-eat--last-focus-presentation-identity))))

(ert-deftest emacsvox-eat-alternate-cursor-row-is-automatic-navigation ()
  "A correlated alternate-screen cursor row is spoken despite medium score."
  (with-temp-buffer
    (let* ((focus
            '(:kind cursor-row :text "Second row" :confidence medium :score 8
              :identity (cursor-row 0 1 "Second row")))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-eat--screen-quiesced
         (list :cursor-moved t :likely-focus focus)
         '(:generation 0)))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "Terminal row: Second row"))
      (should (eq (nth 2 (car submissions)) 'navigation))
      (should (eq (nth 4 (car submissions)) 'replaceable)))))

(ert-deftest emacsvox-eat-unclassified-change-invalidates-retained-focus ()
  "Any later unclassified visible change prevents stale focus review."
  (with-temp-buffer
    (let ((emacsvox-eat--last-likely-focus
           '(:kind highlight :text "Old" :identity old))
          (emacsvox-eat--last-focus-presentation-identity 'old))
      (emacsvox-eat--retain-screen-change
       '(:cursor-moved t) '(:generation 0))
      (should-not emacsvox-eat--last-likely-focus)
      (should-not emacsvox-eat--last-focus-presentation-identity))))

(ert-deftest emacsvox-eat-active-area-review-uses-only-the-current-pane ()
  "Repeat the active text while keeping the redacted full screen for review."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (let ((view (lambda (rows) (emacsvox-eat-test--pane layout rows "NEIGHBOR" t))))
      (emacsvox-eat-test--replay
       41 (if (memq layout '(tmux-h screen-h)) 12 6)
       (list
        (lambda () (setq emacsvox-eat--alternate-screen-output t))
        (concat "\e[?1049h" (funcall view '("host$ less file"))) '(:wait 100) '(:speech)
        #'emacsvox-eat-speak-active-area '(:speech "host$ less file")
        '(:key ?\r) (funcall view '("one" "two" "three" "four" ":"))
        '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
        #'emacsvox-eat-speak-active-area '(:speech "one\ntwo\nthree\nfour")
        (lambda ()
          (should (string-search "NEIGHBOR" (emacsvox-eat-test--review-text)))
          (save-window-excursion (emacsvox-eat-review-screen)))
        (funcall view '("five" "six" "seven" "eight" ":")) '(:wait 100)
        (lambda ()
          (with-current-buffer emacsvox-eat--review-buffer
            (let (result)
              (cl-letf (((symbol-function 'emacsvox-eat--submit-review)
                         (lambda (text &rest _) (setq result text))))
                (emacsvox-eat-speak-active-area)
                (should (equal result "one\ntwo\nthree\nfour"))))))
        '(:sent "\r"))))))

(ert-deftest emacsvox-eat-active-area-review-uses-the-focused-control ()
  "Repeat a finder choice or mixer value without a preview or another control."
  (emacsvox-eat-test--replay
   40 7
   (append (emacsvox-eat-test--finder-start 'direct "NEIGHBOR")
           (list #'emacsvox-eat-speak-active-area '(:speech "alpha, 3 matches") '(:sent "\r"))))
  (emacsvox-eat-test--replay
   56 12
   (append (emacsvox-eat-test--mixer-start)
           (list #'emacsvox-eat-speak-active-area '(:speech "Master, 60 percent, unmuted") '(:sent "\r")))))

(ert-deftest emacsvox-eat-active-area-review-requires-clear-bounds ()
  "Never widen an ambiguous caption to the entire screen."
  (emacsvox-eat-test--replay
   40 6
   (append (emacsvox-eat-test--shell-start "" " 0 bash 1 bash")
           (list #'emacsvox-eat-speak-active-area
                 '(:speech "Active area uncertain. Use row or frozen screen review")
                 '(:sent "")))))

(ert-deftest emacsvox-eat-active-area-vim-window ()
  "Use the cursor's split and keep pipes within file text."
  (emacsvox-eat-test--with-vim
    (send "\e[2J\e[Hleft  \e[7m|\e[0mRIGHT\e[2;1Hone|a \e[7m|\e[0mTWO\e[3;1Hthird \e[7m|\e[0mFOUR\e[H")
    (setq speech nil)
    (emacsvox-eat-speak-active-area)
    (should (equal speech '("left\none|a\nthird")))
    (send "\e[2;8H")
    (setq speech nil)
    (emacsvox-eat-speak-active-area)
    (should (equal speech '("RIGHT\nTWO\nFOUR")))
    (eat-term-resize eat-terminal 40 7)
    (send (concat "\e[2J\e[Halpha\e[2;1Hbeta\e[3;1H\e[7mfirst 1,1 All\e[0m"
                  "\e[4;1Hother\e[6;1H\e[7msecond 80,5 Bot\e[0m\e[H"))
    (setq speech nil)
    (emacsvox-eat-speak-active-area)
    (should (equal speech '("alpha\nbeta")))
    (send "\e[4;1H")
    (setq speech nil)
    (emacsvox-eat-speak-active-area)
    (should (equal speech '("other")))))

(ert-deftest emacsvox-eat-pause-keeps-keys-and-review-live ()
  "Pause just this terminal, discard old input and restart on a new edit."
  (let ((emacsvox-character-echo t))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "cd sr" "[0] 0:bash*")
      (list (lambda () (setq emacsvox-eat--alternate-screen-editing t))
            '(:key ?\t) #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech paused")
            "c/" '(:key ?x) "x" '(:key backspace) "\b\e[K" '(:wait 900) '(:speech)
            #'emacsvox-eat-speak-active-area '(:speech "host$ cd src/")
            #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech resumed")
            '(:wait 2400) '(:speech) '(:key ?z) "z" '(:wait 100) '(:speech ?z)
            (lambda ()
              (should (and emacsvox-eat-autospeak emacsvox-eat--alternate-screen-editing emacsvox-eat--alternate-screen-output)))
            '(:sent "\tx\177z"))))))

(ert-deftest emacsvox-eat-pause-does-not-replay-output ()
  "Pending and muted lines stay quiet. New output is still eligible."
  (emacsvox-eat-test--replay
   40 6
   (list "first\r\n" '(:wait 100) '(:speech "first") "before\r\n" '(:wait 10)
         #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech paused")
         "during\r\n" '(:wait 120) '(:speech)
         #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech resumed")
         '(:wait 1000) '(:speech) "after\r\n" '(:wait 120) '(:speech "after")
         '(:sent ""))))

(ert-deftest emacsvox-eat-pause-between-pager-chunks ()
  "Return to page reading after a pause in the middle of a redraw."
  (dolist (status '(nil "[0] 0:less*" "0 bash"))
    (emacsvox-eat-test--replay
     40 (if status 6 5)
     (append
      (emacsvox-eat-test--pager-start status)
      (list '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\e[5;2H" '(:wait 20)
            #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech paused")
            "\e[3;1Hseven\e[K\r\neight\e[K\e[5;2H" '(:wait 120) '(:speech)
            #'emacsvox-eat-speak-active-area '(:speech "five\nsix\nseven\neight")
            #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech resumed")
            '(:wait 900) '(:speech)
            '(:key ?\s) "\e[Hnine\e[K\r\nten\e[K\r\neleven\e[K\r\ntwelve\e[K\r\n:"
            '(:wait 100) '(:speech "nine\nten\neleven\ntwelve") '(:sent "\r  "))))))

(ert-deftest emacsvox-eat-pause-late-application-entry ()
  "A late first repaint cannot restart speech after a pause, review or Stop."
  (dolist (interrupt '(pause review stop))
    (emacsvox-eat-test--replay
     40 7
     (append
      (emacsvox-eat-test--shell-start "pick" nil) '((:key ?\r))
      (pcase interrupt
        ('pause (list #'emacsvox-eat-toggle-interpretation-pause
                      #'emacsvox-eat-toggle-interpretation-pause
                      '(:speech "Terminal speech paused" "Terminal speech resumed")))
        ('review (list #'emacsvox-eat-speak-active-area '(:speech "host$ pick")))
        ('stop (list (lambda () (let ((this-command 'tts-stop)) (emacsvox-eat--before-command))))))
      (list (concat "\r\n\e[?1049h" (emacsvox-eat-test--finder "" '(alpha "beta") 2 "PREVIEW"))
            '(:wait 120) '(:speech)
            '(:key up) (emacsvox-eat-test--finder "" '("alpha" beta) 2 "PREVIEW")
            '(:wait 100) '(:speech "beta") '(:sent "\r\e[A"))))))

(ert-deftest emacsvox-eat-pause-and-stop-in-vim ()
  "Suppress pending and paused editor feedback without losing the profile."
  (emacsvox-eat-test--with-vim
    (key ?i)
    (let ((this-command 'tts-stop)) (emacsvox-eat--before-command))
    (should-not (send "\e[4;1H-- INSERT --    1,1 Top\e[H"))
    (emacsvox-eat-toggle-interpretation-pause)
    (should-not (send "jalpha one\e[1;2H" ?j))
    (should-not (send "\e[4;1H1,2 Top\e[K\e[H" 'escape))
    (emacsvox-eat-toggle-interpretation-pause)
    (should (eq emacsvox-eat-application-profile 'vim))
    (should (equal (send "\e[4;1H2,1 Top\e[2;1H" ?j) '("beta two")))))

(ert-deftest emacsvox-eat-explain-page-and-timeout-without-terminal-text ()
  "Explain the choice, never the session name, command, document or query."
  (let (records)
    (cl-letf (((symbol-function 'emacsvox-aural-diagnostic-log-event)
               (lambda (event &rest fields)
                 (when (eq event 'eat-output-decision) (push fields records)))))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--pager-start "[PRIVATE] 0:less*")
        (list
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. tmux window 0. Pager. Page selected for speech")
         '(:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nFIVE\e[K\r\n:"
         '(:wait 100) '(:speech "FIVE") #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. tmux window 0. Pager. New line selected for speech")
         '(:key ?\s) "\e[Hhidden\e[K\e[5;2H" '(:wait 2000) '(:speech)
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. tmux window 0. Pager. Page incomplete at the deadline")
         '(:sent "\r\r ")))))
    (dolist (reason '(waiting-for-pager pager-page pager-line page-incomplete))
      (should (seq-some (lambda (record) (eq reason (plist-get record :reason))) records)))
    (dolist (record records)
      (should (equal (cl-loop for (key _) on record by #'cddr collect key)
                     '(:decision :reason :terminal-id :generation :update-serial))))
    (should-not (string-match-p "PRIVATE\\|FIVE\\|hidden\\|notes.org\\|host" (format "%S" records)))))

(ert-deftest emacsvox-eat-explain-ready-prompt ()
  "After clear, identify the chosen prompt feedback without naming the prompt."
  (dolist (mode '(earcon text silent))
    (let ((emacsvox-eat-prompt-feedback mode))
      (emacsvox-eat-test--replay
       40 6
       (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ clear" '(:wait 100) '(:speech)
             '(:key ?\r) "\e[Hhost$ \e[K" '(:wait 125)
             (pcase mode ('earcon '(:speech ready)) ('text '(:speech "host$ ")) (_ '(:speech)))
             #'emacsvox-eat-explain-speech
             (list :speech (concat "Terminal profile. tmux window 0. Shell. "
                                   (pcase mode
                                     ('earcon "Ready cue selected")
                                     ('text "Prompt text selected for speech")
                                     (_ "Prompt feedback is silent"))))
             '(:sent "\r"))))))

(ert-deftest emacsvox-eat-explain-new-input ()
  "Keep the result through a clock refresh but never attribute it to a new key."
  (let ((emacsvox-character-echo t))
    (emacsvox-eat-test--replay
     40 6
     (list "\e[?1049h\e[6;1H[0] 0:bash* 12:00\e[Hhost$ " '(:wait 100) '(:speech)
           '(:key ?x) "x" '(:wait 100) '(:speech ?x)
           "\e[6;1H[0] 0:bash* 12:01\e[1;8H" '(:wait 100) '(:speech)
           #'emacsvox-eat-explain-speech '(:speech "Terminal profile. tmux window 0. Shell. Typing echo selected")
           '(:key left) "\b" '(:wait 100) '(:speech "x")
           #'emacsvox-eat-explain-speech
           '(:speech "Terminal profile. tmux window 0. Shell. Input movement selected for speech")
           '(:key ?\r) "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\n:" '(:wait 150) '(:speech)
           '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
           '(:wait 150) '(:speech)
           #'emacsvox-eat-explain-speech
           '(:speech "Terminal profile. tmux window 0. Interaction uncertain. No confirmed result to report")
           '(:sent "x\e[D\r ")))))

(ert-deftest emacsvox-eat-explain-silent-tab ()
  "Explain the editing choice that prevented completion independently of output."
  (dolist (with-window '(nil t))
    (emacsvox-eat-test--replay
     40 6
     (list (lambda () (when with-window (emacsvox-eat--set-alternate-policy 'editing nil)))
           (concat "\e[?1049h" (when with-window "\e[6;1H[0] 0:bash*\e[H") "host$ cd sr")
           '(:wait 100) '(:speech) '(:key ?\t) "c/" '(:wait 100) '(:speech)
           #'emacsvox-eat-explain-speech
           (list :speech
                 (if with-window "Terminal profile. tmux window 0. Shell. Alternate editing is off"
                   (concat "Terminal profile. Unidentified alternate screen. Shell. "
                           "Automatic editing needs a recognised window")))
           '(:sent "\t")))))

(ert-deftest emacsvox-eat-explain-current-interaction-and-pause ()
  "Keep layout and decision explanations local to the current display."
  (emacsvox-eat-test--replay
   40 7
   (append
    (emacsvox-eat-test--finder-start " 0 shell" "PRIVATE")
    (list #'emacsvox-eat-explain-speech
          '(:speech "Terminal profile. GNU Screen window 0. Finder. Current match selected for speech")
          #'emacsvox-eat-toggle-interpretation-pause #'emacsvox-eat-explain-speech
          '(:speech "Terminal speech paused" "Terminal profile. GNU Screen window 0. Finder. Terminal speech is paused")
          '(:sent "\r"))))
  (emacsvox-eat-test--replay
   56 12
   (append
    (emacsvox-eat-test--mixer-start)
    (list #'emacsvox-eat-explain-speech
          '(:speech "Terminal profile. Direct EAT. Mixer. Control selected for speech")
          '(:sent "\r"))))
  (emacsvox-eat-test--replay
   40 6
   (list (lambda () (emacsvox-eat--set-alternate-policy 'output nil))
         "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ clear" '(:wait 100) '(:speech)
         '(:key ?\r) "\e[Hhost$ \e[K" '(:wait 100) '(:speech)
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. tmux window 0. Shell. Alternate output is off")
         '(:sent "\r"))))

(ert-deftest emacsvox-eat-explain-and-review-guarded-input ()
  "Do not inspect or report protected content, even with an old decision."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((emacsvox-eat--secure-input-active-p t) (emacsvox-eat--screen-snapshot '(:rows ("PRIVATE"))))
      (should-error (emacsvox-eat-explain-speech) :type 'user-error)
      (should-error (emacsvox-eat-describe-layout t) :type 'user-error)
      (should-error (emacsvox-eat-speak-active-area) :type 'user-error))))

(ert-deftest emacsvox-eat-layout-visible-regions ()
  "Identify the selected pane or region without reading either shell."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (ert-info ((format "%s" layout))
      (let ((vertical (memq layout '(tmux-v screen-v))))
        (emacsvox-eat-test--replay
         41 (if vertical 6 12)
         (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("SECRET$ ") "PRIVATE" t))
               '(:wait 100) '(:speech)
               #'emacsvox-eat-describe-layout
               (list :speech
                     (pcase layout
                       ('tmux-h "tmux window 0, bash. 2 panes. Top pane. Bottom pane, selected.")
                       ('tmux-v "tmux window 0, bash. 2 panes. Left pane. Right pane, selected.")
                       ('screen-h "GNU Screen. 2 regions. Top region, window 0, shell. Bottom region, window 1, shell, selected.")
                       ('screen-v "GNU Screen. 2 regions. Left region, window 0, shell. Right region, window 1, shell, selected.")))
               '(:sent "")))))))

(ert-deftest emacsvox-eat-layout-repeated-positions ()
  "Distinguish two middle panes in display order when cycling and reviewing."
  (emacsvox-eat-test--replay
   41 12
   (list (concat "\e[?1049h\e[12;1H[0] 0:build*"
                 (cl-loop for row in '(3 6 9) concat (format "\e[%d;1H%s" row (make-string 41 ?─)))
                 "\e[Hhost$ ")
         '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?o) "\e[4;1H" '(:wait 100) '(:speech "Middle pane 1 of 2, build")
         '(:key ?\C-b) '(:key ?o) "\e[7;1H" '(:wait 100) '(:speech "Middle pane 2 of 2, build")
         #'emacsvox-eat-describe-layout
         '(:speech "tmux window 0, build. 4 panes. Top pane. Middle pane 1 of 2. Middle pane 2 of 2, selected. Bottom pane.")
         '(:sent "\C-bo\C-bo"))))

(ert-deftest emacsvox-eat-layout-zoom-and-frozen-review ()
  "Zoom hides the other panes.  A saved review keeps the old layout."
  (let (review)
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ ") "A"))
           '(:wait 100) '(:speech)
           (lambda () (setq review (save-window-excursion (emacsvox-eat-review-screen))))
           '(:speech "Frozen screen review opened. Terminal row 1 of 12, captured cursor: host$ ")
           "\e[2J\e[12;1H[0] 0:bash*Z 1:hidden-\e[Hhost$ "
           '(:wait 100) '(:speech "Zoomed, top pane, bash")
           #'emacsvox-eat-describe-layout '(:speech "tmux window 0, bash. Zoomed pane.")
           (lambda ()
             (with-current-buffer review
               (let ((before (point)) text)
                 (cl-letf (((symbol-function 'emacsvox-eat--submit-review)
                            (lambda (s &rest _) (setq text s))))
                   (emacsvox-eat-describe-layout t))
                 (should (equal text "tmux window 0, bash. 2 panes. Top pane, selected, rows 1 through 5, columns 1 through 41. Bottom pane, rows 7 through 11, columns 1 through 41."))
                 (should (= before (point))))))
           '(:sent "")))))

(ert-deftest emacsvox-eat-layout-screen-empty-region ()
  "Read the caption for a neighbouring window and identify an empty region."
  (emacsvox-eat-test--replay
   41 6
   (list (concat "\e[?1049h"
                 (string-replace "1 shell" "--     "
                                 (emacsvox-eat-test--pane 'screen-v '("host$ ") "A")))
         '(:wait 100) '(:speech)
         (lambda () (emacsvox-eat-describe-layout t))
         '(:speech "GNU Screen. 2 regions. Left region, window 0, shell, selected, rows 1 through 5, columns 1 through 20. Right region, empty, rows 1 through 5, columns 22 through 41.")
         '(:sent ""))))

(ert-deftest emacsvox-eat-layout-screen-hidden-neighbour ()
  "A concealed span breaks the inverse caption.  Omit both names."
  (emacsvox-eat-test--replay
   41 6
   (list (concat "\e[?1049h"
                 (string-replace "1 shell" "1 s\e[0;8mhel\e[0;7ml"
                                 (emacsvox-eat-test--pane 'screen-v '("host$ ") "A")))
         '(:wait 100) '(:speech)
         (lambda ()
           (should (string-match-p "1 s   l" (plist-get emacsvox-eat--screen-snapshot :text))))
         #'emacsvox-eat-describe-layout
         '(:speech "Unidentified alternate screen.")
         '(:sent ""))))

(ert-deftest emacsvox-eat-layout-nested-coordinates ()
  "Translate an inner caption to full terminal coordinates."
  (emacsvox-eat-test--replay
   40 10
   (list (concat "\e[?1049h[outer] 0:ssh*\e[2;1HPRIVATE\e[4;1H" (make-string 40 ?─)
                 "\e[10;1H" (emacsvox-eat-test--status-row "1 build") "\e[5;1Hhost$ ")
         '(:wait 100) '(:speech)
         (lambda () (emacsvox-eat-describe-layout t))
         '(:speech "tmux window 0, ssh. 2 panes. Top pane, rows 2 through 3, columns 1 through 40. Bottom pane, selected, rows 5 through 10, columns 1 through 40. Inside, GNU Screen window 1, build. One region, rows 5 through 9, columns 1 through 40.")
         '(:sent ""))))

(ert-deftest emacsvox-eat-layout-direct-or-unknown ()
  "A document that looks like a status line cannot supply a window title."
  (emacsvox-eat-test--replay
   40 5
   (append (emacsvox-eat-test--shell-start "less notes.org" nil)
           (list (lambda () (emacsvox-eat-describe-layout t))
                 '(:speech "EAT main screen, rows 1 through 5, columns 1 through 40.")
                 '(:key ?\r) "\r\n\e[?1049h\e[H[demo] 1:PRIVATE*\r\ntwo\r\nthree\r\nfour\r\n:"
                 '(:wait 100) '(:speech "[demo] 1:PRIVATE*\ntwo\nthree\nfour")
                 #'emacsvox-eat-describe-layout '(:speech "Direct EAT application.") '(:sent "\r"))))
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[HPRIVATE" '(:wait 100) '(:speech)
         #'emacsvox-eat-describe-layout '(:speech "Unidentified alternate screen.") '(:sent ""))))

(ert-deftest emacsvox-eat-explain-nested-review ()
  "Keep a captured explanation independent of source-terminal controls."
  (emacsvox-eat-test--replay
   40 7
   (list (lambda () (setq emacsvox-eat--alternate-screen-output t))
         (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "1 shell")
                 "\e[7;1H[outer] 0:ssh*\e[Hhost$ less file")
         '(:wait 100) '(:speech) '(:key ?\r)
         "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\n:" '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. GNU Screen window 1 inside tmux window 0. Pager. Page selected for speech")
         #'emacsvox-eat-describe-layout
         '(:speech "tmux window 0, ssh. One pane. Inside, GNU Screen window 1, shell. One region.")
         (lambda ()
           (let* ((terminal (current-buffer))
                  (review (save-window-excursion (emacsvox-eat-review-screen))))
             (with-current-buffer review
               (emacsvox-eat-toggle-interpretation-pause)
               (should (buffer-local-value 'emacsvox-eat--interpretation-paused terminal))
               (let (text)
                 (cl-letf (((symbol-function 'emacsvox-eat--submit-review)
                            (lambda (s &rest _) (setq text s))))
                   (emacsvox-eat-explain-speech)
                   (should (equal text "Terminal profile. GNU Screen window 1 inside tmux window 0. Pager. Page selected for speech"))))
               (emacsvox-eat-toggle-interpretation-pause)
               (should-not (buffer-local-value 'emacsvox-eat--interpretation-paused terminal)))))
         '(:sent "\r"))))

(ert-deftest emacsvox-eat-active-area-frozen-focus-offset ()
  "Jump to the active pane's full-screen row without changing the live focus."
  (emacsvox-eat-test--replay
   41 12
   (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ " "selected") "A" t))
         '(:wait 100) '(:speech)
         (lambda ()
           (setq emacsvox-eat--last-likely-focus '(:row-start 1 :row-end 1 :column-start 0))
           (let ((review (save-window-excursion (emacsvox-eat-review-screen))))
             (with-current-buffer review
               (goto-char (point-min))
               (emacsvox-eat-review-goto-focus)
               (should (equal (thing-at-point 'line t) "selected\n")))
             (should (= (plist-get emacsvox-eat--last-likely-focus :row-start) 1))))
         '(:sent ""))))

(ert-deftest emacsvox-eat-review-prefix-is-available-in-every-input-mode ()
  "Every EAT input map reaches the shared C-e q snapshot-review map."
  (with-temp-buffer
    (let (eat-terminal)
      (emacsvox-eat-mode-setup)))
  (should
   (eq (lookup-key emacsvox-keymap (kbd "q"))
       'emacsvox-eat-review-map))
  (dolist (map-symbol
           '(eat-line-mode-map eat-semi-char-mode-map
             eat-char-mode-map eat-mode-map
             eat-eshell-emacs-mode-map eat-eshell-semi-char-mode-map
             eat-eshell-char-mode-map))
    (let ((map (symbol-value map-symbol)))
      (should (keymapp map))
      (should
       (eq (lookup-key map emacsvox-prefix) 'emacsvox-keymap))))
  (dolist (binding
           '(("l" . emacsvox-eat-speak-current-row)
             ("b" . emacsvox-eat-speak-active-area)
             ("e" . emacsvox-eat-explain-speech)
             ("w" . emacsvox-eat-describe-layout)
             ("z" . emacsvox-eat-toggle-interpretation-pause)
             ("d" . emacsvox-eat-speak-last-change)
             ("h" . emacsvox-eat-speak-likely-focus)
             ("c" . emacsvox-eat-speak-completion-output)
             ("s" . emacsvox-eat-speak-visible-screen)
             ("r" . emacsvox-eat-review-screen)
             ("t" . emacsvox-eat-speak-retained-status)
             ("i" . emacsvox-eat-speak-retained-metadata)
             ("v" . emacsvox-eat-cycle-verbosity)
             ("m" . emacsvox-eat-toggle-background-monitoring)))
    (should
     (eq (lookup-key emacsvox-eat-review-map (kbd (car binding)))
         (cdr binding)))))

(ert-deftest emacsvox-eat-current-row-review-uses-only-retained-snapshot ()
  "Current-row review cannot read later mutable terminal-buffer content."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (insert "LIVE-BUFFER-SECRET")
    (let ((emacsvox-eat--screen-snapshot
           '(:text "First\nSnapshot row"
             :rows ("First" "Snapshot row")
             :cursor-row 1 :cursor-column 4))
          submission)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-eat-speak-current-row))
      (should
       (equal
        submission
        '("Current terminal row 2 of 2: Snapshot row"
          (:role command-output :command-interaction-kind shell
           :command-operation output-navigation)
          inspection)))
      (should-not
       (string-match-p "LIVE-BUFFER-SECRET" (format "%S" submission)))
      (should
       (emacsvox-aural-normalize-input
        (nth 1 submission) '(:module eat :mode eat-mode
                             :occasion inspection))))))

(ert-deftest emacsvox-eat-last-change-review-presents-retained-row-window ()
  "Last-change review presents all bounded new rows and their location."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((emacsvox-eat--last-screen-diff
           '(:text-changed t :row-change
             (:start 1 :old-rows nil :new-rows ("first" "second"))))
          (emacsvox-eat--last-changed-screen
           '(:text "$ \nfirst\nsecond\n$ "
             :rows ("$ " "first" "second" "$ ")
             :cursor-row 3 :cursor-column 2))
          content)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (text &rest _) (setq content text))))
        (emacsvox-eat-speak-last-change))
      (should
       (equal content
              "Last terminal text change, rows 2 through 3:\nfirst\nsecond")))))

(ert-deftest emacsvox-eat-last-change-review-locates-style-only-change ()
  "A retained style-only change is described by its rendered row range."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((emacsvox-eat--last-screen-diff
           '(:style-changed t
             :style-change (:start 4 :old-end 7 :new-end 7)))
          (emacsvox-eat--last-changed-screen
           '(:text "One\nTwo" :rows ("One" "Two")))
          content)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (text &rest _) (setq content text))))
        (emacsvox-eat-speak-last-change))
      (should
       (equal content
              "The last terminal change affected styling on row 2")))))

(ert-deftest emacsvox-eat-likely-focus-review-labels-uncertainty ()
  "Explicit focus review exposes kind, confidence, row, and retained text."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((emacsvox-eat--last-likely-focus
           '(:kind highlight :text "Possible choice" :confidence medium
             :score 8 :row-start 2 :row-end 2))
          content)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (text &rest _) (setq content text))))
        (emacsvox-eat-speak-likely-focus))
      (should
       (equal
        content
        "Likely terminal highlight, medium confidence, row 3: Possible choice")))))

(ert-deftest emacsvox-eat-completion-review-preserves-retained-layout ()
  "Candidate review uses exact retained rows and an honest visible count."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((emacsvox-eat--last-completion-output
           '(:layout items :items ("pull" "push") :item-count 2
             :row-count 1 :confidence unanchored :rows ("pull  push")))
          content
          facts)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (text semantic &rest _)
                   (setq content text facts semantic))))
        (emacsvox-eat-speak-completion-output))
      (should
       (equal content
              "At least 2 visible candidates retained:\npull  push"))
      (should
       (equal facts
              '(:role command-output :command-interaction-kind shell
                :command-operation completion)))
      (should
       (emacsvox-aural-normalize-input
        facts '(:module eat :mode eat-mode :occasion inspection))))))

(ert-deftest emacsvox-eat-visible-screen-review-is-a-frozen-copy ()
  "Visible-screen review presents retained rows, never later live text."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (insert "UNRETAINED-LIVE-CONTENT")
    (let ((emacsvox-eat--screen-snapshot
           '(:text "Menu\nSelected"
             :rows ("Menu" "Selected") :cursor-row 1
             :alternate-screen t))
          content)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (text &rest _) (setq content text))))
        (emacsvox-eat-speak-visible-screen))
      (should
       (equal
        content
        "Frozen application terminal screen, 2 rows, cursor row 2:\nMenu\nSelected"))
      (should-not (string-match-p "UNRETAINED" content)))))

(ert-deftest emacsvox-eat-review-reports-absent-state-accessibly ()
  "Review commands submit an explicit no-data result instead of failing."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let (contents)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (content &rest _) (push content contents))))
        (emacsvox-eat-speak-current-row)
        (emacsvox-eat-speak-last-change)
        (emacsvox-eat-speak-likely-focus)
        (emacsvox-eat-speak-completion-output)
        (emacsvox-eat-speak-retained-status)
        (emacsvox-eat-speak-retained-metadata)
        (emacsvox-eat-speak-visible-screen))
      (should
       (equal
        (nreverse contents)
        '("No terminal screen snapshot is available"
          "No terminal screen change is retained"
          "No likely terminal focus is retained"
          "No terminal completion output is retained"
          "No terminal status is retained"
          "No terminal metadata change is retained"
          "No terminal screen snapshot is available"))))))

(ert-deftest emacsvox-eat-review-is-blocked-during-secure-input ()
  "No explicit review command can expose state inside a secure-input scope."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((emacsvox-eat--secure-input-active-p t)
          (emacsvox-eat--screen-snapshot
           '(:text "DO-NOT-SPEAK" :rows ("DO-NOT-SPEAK") :cursor-row 0))
          submitted)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (&rest _) (setq submitted t))))
        (dolist (command
                 '(emacsvox-eat-speak-current-row
                   emacsvox-eat-speak-last-change
                   emacsvox-eat-speak-likely-focus
                   emacsvox-eat-speak-completion-output
                   emacsvox-eat-speak-retained-status
                   emacsvox-eat-speak-retained-metadata
                   emacsvox-eat-speak-visible-screen))
          (should-error (funcall command) :type 'user-error)))
      (should-not submitted))))

(ert-deftest emacsvox-eat-frozen-review-copies-screen-style-and-anchors ()
  "Opening review copies retained data and never follows later live mutation."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-source*"))
        review
        spoken
        source-point)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode)
          (insert "UNRETAINED-LIVE-CONTENT")
          (goto-char 7)
          (setq source-point (point)
                emacsvox-eat--screen-snapshot
                '(:generation 4 :text "Menu\nSelected"
                  :rows ("Menu" "Selected")
                  :styles
                  ((0 4 (:face (:faces (eat-term-bold)) :traits (bold))))
                  :cursor-row 1 :cursor-column 2 :alternate-screen t)
                emacsvox-eat--last-likely-focus
                '(:kind highlight :text "Selected" :confidence medium
                  :row-start 1 :row-end 1))
          (cl-letf (((symbol-function 'emacsvox-eat--submit)
                     (lambda (text &rest _) (setq spoken text))))
            (setq review (emacsvox-eat-review-screen)))
          (should (eq (current-buffer) review))
          (should (derived-mode-p 'emacsvox-eat-review-mode))
          (should buffer-read-only)
          (should truncate-lines)
          (should (eq buffer-undo-list t))
          (should (equal (buffer-substring-no-properties (point-min) (point-max))
                         "Menu\nSelected\n"))
          (should (= (emacsvox-eat-review--row-at-point) 1))
          (should (get-text-property (point) 'emacsvox-eat-review-cursor))
          (should (get-text-property (point) 'emacsvox-eat-review-focus))
          (should (eq (get-text-property (point-min) 'face) 'eat-term-bold))
          (should
           (equal (get-text-property (point-min) 'emacsvox-eat-style-traits)
                  '(bold)))
          (should
           (string-match-p
            "captured cursor, likely focus, medium confidence: Selected"
            spoken))
          (should-not (string-match-p "UNRETAINED" spoken))
          (with-current-buffer source
            (should (= (point) source-point))
            (aset (car (plist-get emacsvox-eat--screen-snapshot :rows))
                  0 ?X)
            (setf (plist-get emacsvox-eat--screen-snapshot :rows)
                  '("MUTATED-SOURCE"))
            (insert "MORE-LIVE-CONTENT"))
          (should (equal (buffer-substring-no-properties (point-min) (point-max))
                         "Menu\nSelected\n"))
          (should-not (string-match-p "MUTATED\|MORE-LIVE" (buffer-string))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-dense-colour-screen ()
  "A screen full of individual styles can be copied at ordinary Lisp depth."
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'eat-mode)
      (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
            review)
        (unwind-protect
            (progn
              (eat-term-resize eat-terminal 80 24)
              (eat-term-process-output
               eat-terminal (apply #'concat (make-list 960 "\e[31ma\e[32mb")))
              (eat-term-redisplay eat-terminal)
              (setq emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
              (let ((max-lisp-eval-depth 1600)
                    (styles (plist-get emacsvox-eat--screen-snapshot :styles)))
                (should (= (length styles) 1920))
                (cl-letf (((symbol-function 'emacsvox-eat--submit) #'ignore))
                  (setq review (save-current-buffer (emacsvox-eat-review-screen))))
                (setcar (car styles) 12)
                (with-current-buffer review
                  (should (equal (plist-get emacsvox-eat-review--snapshot :size) '(80 . 24)))
                  (should (= (caar (plist-get emacsvox-eat-review--snapshot :styles)) 0))
                  (should (get-text-property (- (point-max) 2) 'face))
                  (should (= (emacsvox-eat-review--row-at-point) 23)))))
          (when (buffer-live-p review) (kill-buffer review))
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-frozen-review-navigation-is-row-bounded ()
  "Frozen navigation interrupts stale rows and reports explicit boundaries."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-nav*"))
        review
        submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-eat--screen-snapshot
                '(:text "One\nTwo\n" :rows ("One" "Two" "")
                  :styles nil :cursor-row 1 :alternate-screen nil))
          (cl-letf (((symbol-function 'emacsvox-eat--submit)
                     (lambda (&rest arguments)
                       (push arguments submissions))))
            (setq review (emacsvox-eat-review-screen))
            (emacsvox-eat-review-next-line)
            (emacsvox-eat-review-next-line)
            (emacsvox-eat-review-previous-line)
            (emacsvox-eat-review-previous-line)
            (emacsvox-eat-review-previous-line)
            (call-interactively (key-binding (kbd "."))))
          (should (equal (car (pop submissions)) "Terminal row 1 of 3: One"))
          (should (= (emacsvox-eat-review--row-at-point) 0))
          (setq submissions (nreverse submissions))
          (should
           (equal
            (mapcar
             (lambda (submission)
               (substring-no-properties (car submission)))
             submissions)
            '("Frozen screen review opened. Terminal row 2 of 3, captured cursor: Two"
              "Blank"
              "Last retained row. Blank"
              "Two"
              "One"
              "First retained row. One")))
          (should (eq (nth 2 (car submissions)) 'state-change))
          (should (eq (nth 3 (car submissions)) 'open-object))
          (should (eq (nth 4 (car submissions)) 'urgent))
          (let ((navigation-key (nth 5 (cadr submissions))))
            (should (equal (list (car navigation-key) (cadr navigation-key))
                           '(eat review-navigation)))
            (dolist (submission (cdr submissions))
              (should (eq (nth 2 submission) 'inspection))
              (should (eq (nth 4 submission) 'replaceable))
              (should (equal (nth 5 submission) navigation-key)))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-end-of-buffer ()
  "The position after the final newline belongs to the last captured row."
  (with-temp-buffer
    (emacsvox-eat-review-mode)
    (setq emacsvox-eat-review--snapshot
          '(:rows ("Top" "Middle" "Last") :cursor-row 2)
          emacsvox-eat-review--completion '(:rows ("one" "two" "")))
    (let (spoken)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (text &rest _) (push (substring-no-properties text) spoken))))
        (emacsvox-eat-review--render 'screen)
        (goto-char (point-max))
        (emacsvox-eat-review-speak-current-line)
        (should (eobp))
        (emacsvox-eat-review-previous-line)
        (goto-char (point-max))
        (emacsvox-eat-review-next-line)
        (emacsvox-eat-review--render 'completion)
        (goto-char (point-max))
        (emacsvox-eat-review-speak-current-line)
        (emacsvox-eat-review-previous-line))
      (should (equal (nreverse spoken)
                     '("Terminal row 3 of 3, captured cursor: Last"
                       "Middle" "Last retained row. Last"
                       "Completion row 3 of 3 is blank" "two"))))))

(ert-deftest emacsvox-eat-frozen-review-quit-announces-close-boundary ()
  "Quitting frozen review immediately cues and announces its closure."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-quit*"))
        review
        submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-eat--screen-snapshot
                '(:text "One" :rows ("One") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (cl-letf (((symbol-function 'emacsvox-eat--submit)
                     (lambda (&rest arguments)
                       (push arguments submissions))))
            (setq review (emacsvox-eat-review-screen)
                  submissions nil)
            (emacsvox-eat-review-quit))
          (should-not (buffer-live-p review))
          (should (= (length submissions) 1))
          (let ((submission (car submissions)))
            (should (equal (car submission) "Frozen screen review closed"))
            (should
             (equal
              (plist-get (nth 1 submission) :events)
              '(operation-completed)))
            (should (eq (nth 2 submission) 'state-change))
            (should (eq (nth 3 submission) 'close-object))
            (should (eq (nth 4 submission) 'urgent))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-navigates-selection-like-styles ()
  "Styled-region review reaches matches without asserting terminal focus."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-styles*"))
        review
        submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-eat--screen-snapshot
                '(:text "Header\nItem 42\nFooter"
                  :rows ("Header" "Item 42" "Footer")
                  :styles
                  ((0 6
                    (:face (:attributes ((:background . "selected")))
                     :traits (background-color)))
                   (12 14
                    (:face
                     (:attributes
                      ((:foreground . "unspecified-bg")
                       (:background . "unspecified-fg")))
                     :traits
                     (inverse-like foreground-color background-color))))
                  :cursor-row 2 :alternate-screen t))
          (cl-letf (((symbol-function 'emacsvox-eat--submit)
                     (lambda (text &rest _) (push text submissions))))
            (setq review (emacsvox-eat-review-screen))
            (setq submissions nil)
            (emacsvox-eat-review-previous-styled-region)
            (should (= (- (point) (point-min)) 12))
            (emacsvox-eat-review-previous-styled-region)
            (should (= (point) (point-min)))
            (emacsvox-eat-review-next-styled-region)
            (should (= (- (point) (point-min)) 12))
            (emacsvox-eat-review-next-styled-region))
          (setq submissions (nreverse submissions))
          (should
           (equal
            (mapcar #'substring-no-properties submissions)
            '("Selection-like styled region 2 of 2, row 2: 42"
              "Selection-like styled region 1 of 2, row 1: Header"
              "Selection-like styled region 2 of 2, row 2: 42"
              "No later selection-like styled region is frozen")))
          (let* ((first (car submissions))
                 (match (string-match "42" first)))
            (should match)
            (should
             (memq
              'inverse-like
              (get-text-property
               match 'emacsvox-eat-style-traits first)))))
          (with-current-buffer source
            (should (eq major-mode 'eat-mode))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source))))

(ert-deftest emacsvox-eat-frozen-review-keeps-exact-completion-copy ()
  "Completion view preserves frozen columns after source state changes."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-completion*"))
        review
        spoken)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-eat--screen-snapshot
                '(:text "$ git pu" :rows ("$ git pu") :styles nil
                  :cursor-row 0 :alternate-screen nil)
                emacsvox-eat--last-completion-output
                '(:layout rows :row-count 2 :confidence anchored
                  :rows ("pull  Update from remote"
                         "push  Upload to remote")))
          (cl-letf (((symbol-function 'emacsvox-eat--submit)
                     (lambda (text &rest _)
                       (setq spoken (substring-no-properties text)))))
            (setq review (emacsvox-eat-review-screen))
            (with-current-buffer source
              (setf (plist-get emacsvox-eat--last-completion-output :rows)
                    '("MUTATED-CANDIDATE")))
            (with-current-buffer review
              (emacsvox-eat-review-show-completion)))
          (should (eq emacsvox-eat-review--view 'completion))
          (should
           (equal
            (buffer-substring-no-properties (point-min) (point-max))
            "pull  Update from remote\npush  Upload to remote\n"))
          (should
           (equal
            spoken
            (concat
             "2 retained completion rows. Completion row 1 of 2: "
             "pull  Update from remote")))
          (should-not (string-match-p "MUTATED" (buffer-string))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-never-overwrites-name-collision ()
  "Opening an EAT review preserves an unrelated buffer with the target name."
  (let* ((source (generate-new-buffer " *emacsvox-eat-review-collision*"))
         (target-name (format "*EAT Review: %s*" (buffer-name source)))
         (collision (generate-new-buffer target-name))
         review)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer collision (insert "KEEP-THIS-CONTENT"))
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-eat--screen-snapshot
                '(:text "SCREEN" :rows ("SCREEN") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (cl-letf (((symbol-function 'emacsvox-eat--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen)))
          (should-not (eq review collision))
          (with-current-buffer collision
            (should (equal (buffer-string) "KEEP-THIS-CONTENT")))
          (with-current-buffer review
            (should (equal (buffer-substring-no-properties
                            (point-min) (point-max))
                           "SCREEN\n"))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p collision) (kill-buffer collision))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-jumps-without-touching-terminal ()
  "Cursor and likely-focus commands navigate only the copied screen rows."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-jump*"))
        review
        source-point)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode)
          (insert "LIVE")
          (goto-char 3)
          (setq source-point (point)
                emacsvox-eat--screen-snapshot
                '(:text "Top\nMiddle\nBottom"
                  :rows ("Top" "Middle" "Bottom") :styles nil
                  :cursor-row 0 :alternate-screen t)
                emacsvox-eat--last-likely-focus
                '(:kind highlight :text "Bottom" :confidence high
                  :row-start 2 :row-end 2))
          (cl-letf (((symbol-function 'emacsvox-eat--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen))
            (emacsvox-eat-review-goto-focus)
            (should (= (emacsvox-eat-review--row-at-point) 2))
            (emacsvox-eat-review-goto-cursor)
            (should (= (emacsvox-eat-review--row-at-point) 0)))
          (with-current-buffer source
            (should (= (point) source-point))
            (should (equal (buffer-string) "LIVE"))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-sensitive-boundary-kills-frozen-review ()
  "Secure and lifecycle clearing cannot leave copied terminal content alive."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-private*"))
        review)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-eat--screen-snapshot
                '(:text "PRIVATE" :rows ("PRIVATE") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (cl-letf (((symbol-function 'emacsvox-eat--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen)))
          (with-current-buffer source
            (emacsvox-eat--clear-sensitive-screen-state)
            (should-not emacsvox-eat--review-buffer)
            (should-not emacsvox-eat--screen-snapshot))
          (should-not (buffer-live-p review)))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-killing-source-kills-frozen-review ()
  "A source terminal cannot die while leaving its copied review buffer."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-death*"))
        review)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-eat--screen-snapshot
                '(:text "COPY" :rows ("COPY") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (emacsvox-eat-mode-setup)
          (cl-letf (((symbol-function 'emacsvox-eat--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen)))
          (kill-buffer source)
          (should-not (buffer-live-p review)))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-verbosity-command-cycles-buffer-local-policy ()
  "The explicit control cycles all three policies with semantic feedback."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let (submissions)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (should (eq (emacsvox-eat-cycle-verbosity) 'verbose))
        (should (eq emacsvox-eat-verbosity 'verbose))
        (should (eq (emacsvox-eat-cycle-verbosity) 'terse))
        (should (eq (emacsvox-eat-cycle-verbosity) 'normal)))
      (should (eq emacsvox-eat-verbosity 'normal))
      (setq submissions (nreverse submissions))
      (should
       (equal
        (mapcar #'car submissions)
        (list
         (concat
          "Terminal verbosity verbose; bounded output, status, title, and "
          "directory changes are spoken")
         "Terminal verbosity terse; routine output is retained for review"
         "Terminal verbosity normal; bounded output and status are spoken")))
      (dolist (submission submissions)
        (should
         (equal
          (nth 1 submission)
          '(:role command-interaction :command-interaction-kind shell
            :events (state-changed))))
        (should (eq (nth 2 submission) 'state-change))))))

(ert-deftest emacsvox-eat-frozen-review-controls-source-and-keeps-frozen-state ()
  "Review settings target the source while status and metadata stay frozen."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-controls*"))
        review
        submissions
        status
        title)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq status (copy-sequence "Progress 40%")
                title (copy-sequence "Router")
                major-mode 'eat-mode
                emacsvox-eat--screen-snapshot
                '(:text "Progress 40%" :rows ("Progress 40%") :styles nil
                  :cursor-row 0 :alternate-screen nil)
                emacsvox-eat--last-status-text status
                emacsvox-eat--last-metadata-change
                (list :title-changed t :title title
                      :cwd-changed t :cwd "/srv/router/"))
          (cl-letf (((symbol-function 'emacsvox-eat--submit)
                     (lambda (text &rest _)
                       (push (substring-no-properties text) submissions))))
            (setq review (emacsvox-eat-review-screen))
            (setq submissions nil)
            (with-current-buffer source
              (aset status 0 ?X)
              (aset title 0 ?X)
              (setq emacsvox-eat--last-status-text "Progress 90%"
                    emacsvox-eat--last-metadata-change
                    '(:title-changed t :title "Changed")))
            (with-current-buffer review
              (emacsvox-eat-speak-retained-status)
              (emacsvox-eat-speak-retained-metadata)
              (should (eq (emacsvox-eat-cycle-verbosity) 'verbose))
              (should (emacsvox-eat-toggle-background-monitoring))))
          (should
           (equal
            (nreverse submissions)
            (list
             "Retained terminal status: Progress 40%"
             "Terminal title: Router\nWorking directory: /srv/router/"
             (concat
              "Terminal verbosity verbose; bounded output, status, title, and "
              "directory changes are spoken")
             "Background terminal monitoring enabled")))
          (with-current-buffer source
            (should (eq emacsvox-eat-verbosity 'verbose))
            (should emacsvox-eat-monitor-background-output))
          (should (buffer-live-p review)))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-major-mode-change-kills-frozen-review ()
  "Leaving EAT major mode clears its content-bearing frozen screen copy."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-mode-change*"))
        review)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-eat--screen-snapshot
                '(:text "COPY" :rows ("COPY") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (emacsvox-eat-mode-setup)
          (cl-letf (((symbol-function 'emacsvox-eat--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen)))
          (with-current-buffer source (fundamental-mode))
          (should-not (buffer-live-p review)))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-mode-has-complete-navigation-map ()
  "The immutable review buffer exposes its row, view, anchor, and quit keys."
  (dolist
      (binding
       '(("n" . emacsvox-eat-review-next-line)
         ("p" . emacsvox-eat-review-previous-line)
         ("SPC" . emacsvox-eat-review-speak-current-line)
         ("RET" . emacsvox-eat-review-speak-current-line)
         ("a" . emacsvox-eat-review-speak-view)
         ("s" . emacsvox-eat-review-show-screen)
         ("c" . emacsvox-eat-review-show-completion)
         ("C" . emacsvox-eat-review-goto-cursor)
         ("h" . emacsvox-eat-review-goto-focus)
         ("]" . emacsvox-eat-review-next-styled-region)
         ("[" . emacsvox-eat-review-previous-styled-region)
         ("t" . emacsvox-eat-speak-retained-status)
         ("i" . emacsvox-eat-speak-retained-metadata)
         ("v" . emacsvox-eat-cycle-verbosity)
         ("m" . emacsvox-eat-toggle-background-monitoring)
         ("q" . emacsvox-eat-review-quit)))
    (should
     (eq (lookup-key emacsvox-eat-review-mode-map (kbd (car binding)))
         (cdr binding)))))

(ert-deftest emacsvox-eat-screen-observer-coalesces-an-update-burst ()
  "Successive chunks produce one aggregate diff after quiescence."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          delivered
          final-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--screen-quiesced)
                     (lambda (diff snapshot)
                       (push (list diff snapshot) delivered))))
            (eat-term-resize eat-terminal 40 6)
            (eat-term-process-output eat-terminal "prompt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should-not emacsvox-eat--quiescence-timer)
            (eat-term-process-output eat-terminal "\r\nfirst")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should (timerp emacsvox-eat--quiescence-timer))
            (eat-term-process-output eat-terminal "\r\nsecond")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (emacsvox-eat--finish-quiescence
             (current-buffer) emacsvox-eat--generation
             (1- emacsvox-eat--update-serial))
            (should-not delivered)
            (should emacsvox-eat--pending-screen-diff)
            (setq final-timer emacsvox-eat--quiescence-timer)
            (emacsvox-eat--finish-quiescence
             (current-buffer) emacsvox-eat--generation
             emacsvox-eat--update-serial)
            (should (= (length delivered) 1))
            (let* ((diff (caar delivered))
                   (rows (plist-get diff :row-change)))
              (should (plist-get diff :text-changed))
              (should (equal (plist-get rows :new-rows)
                             '("first" "second"))))
            (should-not emacsvox-eat--pending-screen-baseline)
            (should-not emacsvox-eat--pending-screen-diff)
            (should-not emacsvox-eat--quiescence-timer))
        (when (timerp final-timer) (cancel-timer final-timer))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-follow-live-uses-the-selected-window-point ()
  "Only the selected window's point determines live-follow state."
  (let ((buffer (generate-new-buffer " *emacsvox-eat-follow*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (let ((eat-terminal (eat-term-make buffer (point-min))))
              (unwind-protect
                  (progn
                    (eat-term-resize eat-terminal 30 4)
                    (eat-term-process-output
                     eat-terminal "one\r\ntwo\r\n$ ")
                    (eat-term-redisplay eat-terminal)
                    (let* ((review-window (selected-window))
                           (live-window (split-window-below))
                           (cursor
                            (eat-term-display-cursor eat-terminal)))
                      (set-window-buffer live-window buffer)
                      (set-window-point review-window (point-min))
                      (set-window-point live-window cursor)
                      (select-window review-window)
                      (should-not (emacsvox-eat--following-live-p))
                      (select-window live-window)
                      (should (emacsvox-eat--following-live-p))))
                (when (eat-term-live-p eat-terminal)
                  (eat-term-delete eat-terminal))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-scrollback-suppresses-but-retains-output ()
  "A selected scrollback review retains a change without presenting it."
  (with-temp-buffer
    (let* ((emacsvox-eat--generation 5)
           (emacsvox-eat--update-serial 9)
           (emacsvox-eat--quiescence-timer t)
           (emacsvox-eat--pending-screen-diff
            '(:text-changed t :row-change
              (:start 0 :old-rows nil :new-rows ("private output"))))
           (emacsvox-eat--screen-snapshot
            '(:cursor-row 1 :alternate-screen nil))
           presented)
      (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-eat--following-live-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-eat--screen-quiesced)
                 (lambda (&rest _) (setq presented t))))
        (emacsvox-eat--finish-quiescence
         (current-buffer) emacsvox-eat--generation
         emacsvox-eat--update-serial))
      (should-not presented)
      (should (equal emacsvox-eat--last-screen-diff
                     '(:text-changed t :row-change
                       (:start 0 :old-rows nil
                        :new-rows ("private output"))
                       :user-input nil)))
      (should (eq emacsvox-eat--last-changed-screen
                  emacsvox-eat--screen-snapshot))
      (should-not emacsvox-eat--pending-screen-diff)
      (should-not emacsvox-eat--quiescence-timer))))

(ert-deftest emacsvox-eat-scrollback-retains-the-latest-status ()
  "A suppressed progress row remains available for later review."
  (with-temp-buffer
    (let ((diff
           '(:text-changed t :user-input nil :size-changed nil
             :alternate-screen-changed nil
             :row-change
             (:start 0 :old-rows ("Progress 10%")
              :new-rows ("Progress 20%"))))
          (snapshot '(:cursor-row 0 :alternate-screen nil)))
      (emacsvox-eat--retain-screen-change diff snapshot)
      (should (equal emacsvox-eat--last-status-text "Progress 20%"))
      (should (eq emacsvox-eat--last-screen-diff diff))
      (should (eq emacsvox-eat--last-changed-screen snapshot)))))

(ert-deftest emacsvox-eat-mux-no-redraw-check-belongs-to-one-request ()
  "Deliver a cancelled timer after another request with no intervening redraw."
  (with-temp-buffer
    (let ((emacsvox-eat-autospeak t)
          (emacsvox-eat--alternate-screen-output t)
          calls results)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_delay _repeat callback &rest args)
                   (push (cons callback args) calls)
                   (timer-create)))
                ((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 'emacsvox-eat--settle-update)
                 (lambda (burst) (push (plist-get burst :window-origin) results))))
        (emacsvox-eat--mux-await-result '(first))
        (emacsvox-eat--mux-await-result '(second))
        (should (= 2 (length calls)))
        (apply (caadr calls) (cdadr calls))
        (should-not results)
        (apply (caar calls) (cdar calls))
        (should (equal results '((second))))
        (should-not emacsvox-eat--quiescence-timer)))))

(ert-deftest emacsvox-eat-expired-attachment-cannot-inherit-a-redraw ()
  "An attachment and its replacement on the same frame are distinct."
  (with-temp-buffer
    (let ((endpoint 'first) owner call results)
      (cl-letf (((symbol-function 'emacsvox-frame-speech-endpoint)
                 (lambda (&optional _frame) endpoint))
                ((symbol-function 'emacsvox-frame-speech-call)
                 (lambda (target fn &rest args)
                   (when (eq target endpoint)
                     (let ((old owner))
                       (unwind-protect
                           (progn (setq owner target) (apply fn args))
                         (setq owner old))))))
                ((symbol-function 'run-at-time)
                 (lambda (_delay _repeat callback &rest args)
                   (setq call (cons callback args))
                   (timer-create)))
                ((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 'emacsvox-eat--settle-update)
                 (lambda (_burst) (push owner results))))
        (emacsvox-eat--schedule-quiescence)
        (setq endpoint 'second)
        (apply (car call) (cdr call))
        (should-not results)
        (should-not emacsvox-eat--quiescence-timer)
        (emacsvox-eat--schedule-quiescence)
        (apply (car call) (cdr call))
        (should (equal results '(second)))
        (emacsvox-eat--schedule-quiescence)
        (setq endpoint nil)
        (apply (car call) (cdr call))
        (should (equal results '(second)))
        (should-not emacsvox-eat--quiescence-timer)))))

(ert-deftest emacsvox-eat-screen-observer-has-an-absolute-burst-deadline ()
  "Continuous repaint cannot postpone screen classification indefinitely."
  (with-temp-buffer
    (let ((emacsvox-eat--generation 3)
          (emacsvox-eat--update-serial 8)
          (emacsvox-eat--quiescence-started-at 100.0)
          scheduled-delay
          scheduled-arguments)
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional _) 100.23))
                ((symbol-function 'run-at-time)
                 (lambda (delay repeat function &rest arguments)
                   (setq scheduled-delay delay
                         scheduled-arguments
                         (cons repeat (cons function arguments)))
                   'test-timer)))
        (emacsvox-eat--schedule-quiescence))
      (should (< (abs (- scheduled-delay 0.02)) 0.000001))
      (should-not (car scheduled-arguments))
      (let (settled)
        (cl-letf (((symbol-function 'emacsvox-eat--settle-update)
                   (lambda (_burst) (setq settled t))))
          (apply (cadr scheduled-arguments) (cddr scheduled-arguments))
          (should settled)
          (should-not emacsvox-eat--quiescence-timer))))))

(ert-deftest emacsvox-eat-screen-observer-is-chunk-boundary-independent ()
  "Split text and escape sequences converge on the same final screen diff."
  (cl-labels
      ((observe-chunks
        (chunks)
        (with-temp-buffer
          (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
            (unwind-protect
                (cl-letf (((symbol-function
                            'emacsvox-eat--selected-buffer-p)
                           (lambda () t)))
                  (eat-term-resize eat-terminal 40 6)
                  (eat-term-process-output eat-terminal "prompt\r\n")
                  (eat-term-redisplay eat-terminal)
                  (emacsvox-eat--observe-screen)
                  (dolist (chunk chunks)
                    (eat-term-process-output eat-terminal chunk)
                    (eat-term-redisplay eat-terminal)
                    (emacsvox-eat--observe-screen))
                  (list
                   (plist-get emacsvox-eat--screen-snapshot :text)
                   (plist-get emacsvox-eat--screen-snapshot :rows)
                   (plist-get emacsvox-eat--screen-snapshot :styles)
                   (plist-get emacsvox-eat--pending-screen-diff :text-change)
                   (plist-get emacsvox-eat--pending-screen-diff :row-change)))
              (emacsvox-eat--cancel-quiescence)
              (when (eat-term-live-p eat-terminal)
                (eat-term-delete eat-terminal)))))))
    (should
     (equal
      (observe-chunks '("\e[1mBold\e[0m\r\nsecond"))
      (observe-chunks '("\e[1" "mBo" "ld\e[0" "m\r" "\nsec" "ond")))))) ; codespell:ignore ond

(ert-deftest emacsvox-eat-screen-observer-discards-focus-lost-delivery ()
  "A selected update that loses focus before quiescence stays silent."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (selected-p t)
          delivered
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () selected-p))
                    ((symbol-function 'emacsvox-eat--screen-quiesced)
                     (lambda (&rest event) (push event delivered))))
            (eat-term-process-output eat-terminal "prompt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (eat-term-process-output eat-terminal "\r\nprivate output")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (setq selected-p nil
                  pending-timer emacsvox-eat--quiescence-timer)
            (emacsvox-eat--finish-quiescence
             (current-buffer) emacsvox-eat--generation
             emacsvox-eat--update-serial)
            (should-not delivered)
            (should-not emacsvox-eat--pending-screen-diff)
            (eat-term-process-output eat-terminal "\r\nmore private output")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should emacsvox-eat--screen-snapshot)
            (should-not emacsvox-eat--pending-screen-diff)
            (should-not emacsvox-eat--quiescence-timer))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-observer-classifies-repaint-and-resize ()
  "Real unchanged, resize-only, and reflow updates remain distinguishable."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t)))
            (eat-term-resize eat-terminal 8 4)
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should-not emacsvox-eat--pending-screen-diff)
            (should-not emacsvox-eat--quiescence-timer)
            (eat-term-resize eat-terminal 12 4)
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should
             (equal (plist-get emacsvox-eat--pending-screen-diff :changes)
                    '(size)))
            (emacsvox-eat--cancel-quiescence)
            (eat-term-resize eat-terminal 8 4)
            (eat-term-process-output eat-terminal "abcdefghijk")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (emacsvox-eat--cancel-quiescence)
            (eat-term-resize eat-terminal 12 4)
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should
             (equal (plist-get emacsvox-eat--pending-screen-diff :changes)
                    '(text cursor size))))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-observer-classifies-alternate-transitions ()
  "Real alternate-screen entry and exit retain their semantic boundary."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t)))
            (eat-term-resize eat-terminal 20 4)
            (eat-term-process-output eat-terminal "Main")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (eat-term-process-output eat-terminal "\e[?1049hAlt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should
             (memq
              'alternate-screen
              (plist-get emacsvox-eat--pending-screen-diff :changes)))
            (should
             (plist-get emacsvox-eat--screen-snapshot :alternate-screen))
            (emacsvox-eat--cancel-quiescence)
            (eat-term-process-output eat-terminal "\e[?1049l")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should
             (memq
              'alternate-screen
              (plist-get emacsvox-eat--pending-screen-diff :changes)))
            (should-not
             (plist-get emacsvox-eat--screen-snapshot :alternate-screen)))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-observer-reset-starts-a-fresh-baseline ()
  "A real EAT reset cancels pending delivery before observing its new screen."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (emacsvox-eat--generation 2))
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-speak-line) #'ignore)
                    ((symbol-function 'emacsvox-speak-this-char) #'ignore))
            (eat-term-process-output eat-terminal "prompt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (eat-term-process-output eat-terminal "\r\npending")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat--observe-screen)
            (should (timerp emacsvox-eat--quiescence-timer))
            (eat-reset)
            (should (= emacsvox-eat--generation 3))
            (should emacsvox-eat--screen-snapshot)
            (should
             (= (plist-get emacsvox-eat--screen-snapshot :generation) 3))
            (should-not emacsvox-eat--pending-screen-baseline)
            (should-not emacsvox-eat--pending-screen-diff)
            (should-not emacsvox-eat--quiescence-timer))
        (emacsvox-eat--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-reset-invalidates-before-terminal-update ()
  "Reset advances its generation before EAT runs the update hook."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (emacsvox-eat--generation 3)
          (emacsvox-eat--completion-snapshot '(1 . "~/stale"))
          observed-generation)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat-update-hook)
                     (lambda ()
                       (setq observed-generation
                             emacsvox-eat--generation)))
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts-speak) #'ignore))
            (eat-reset)
            (should (= observed-generation 4))
            (should-not emacsvox-eat--completion-snapshot))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-reload-invalidates-every-initialized-buffer ()
  "Reload invalidation advances all initialized EAT speech buffers."
  (let ((first (generate-new-buffer " *emacsvox-eat-first*"))
        (second (generate-new-buffer " *emacsvox-eat-second*"))
        (ordinary (generate-new-buffer " *emacsvox-eat-ordinary*")))
    (unwind-protect
        (progn
          (with-current-buffer first
            (setq-local emacsvox-eat--generation 2
                        emacsvox-eat--completion-snapshot '(1 . "first")))
          (with-current-buffer second
            (setq-local emacsvox-eat--generation 9
                        emacsvox-eat--completion-snapshot '(1 . "second")))
          (emacsvox-eat--invalidate-all-buffer-state)
          (with-current-buffer first
            (should (= emacsvox-eat--generation 3))
            (should-not emacsvox-eat--completion-snapshot))
          (with-current-buffer second
            (should (= emacsvox-eat--generation 10))
            (should-not emacsvox-eat--completion-snapshot))
          (with-current-buffer ordinary
            (should-not
             (local-variable-p 'emacsvox-eat--generation))))
      (dolist (buffer (list first second ordinary))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacsvox-eat-screen-snapshot-accepts-right-margin-cursor ()
  "Output ending exactly at the right margin still has a readable snapshot."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 40 5)
            (eat-term-process-output eat-terminal (make-string 40 ?x))
            (eat-term-redisplay eat-terminal)
            (should (integerp (eat-term-display-cursor eat-terminal)))
            (let ((screen (emacsvox-eat--capture-screen)))
              (should (equal (plist-get screen :text) (make-string 40 ?x)))
              (should (= (plist-get screen :cursor-offset) 39)))
            (eat-term-process-output eat-terminal "\r\nnext\r\n")
            (eat-term-redisplay eat-terminal)
            (should (equal (plist-get (emacsvox-eat--capture-screen) :rows)
                           (list (make-string 40 ?x) "next" ""))))
        (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal))))))

(defun emacsvox-eat-test--rendered-burst (chunks &optional scrollback initial)
  "Return automatic speech from real renderer CHUNKS before SCROLLBACK trim.
INITIAL defaults to a submitted command.  Collection uses actual EAT markers;
only window eligibility and the final speech sink are stubbed here.
A nil element in CHUNKS finishes the current burst before later output."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (eat-term-scrollback-size scrollback)
          spoken)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat--submit)
                     (lambda (content &rest _) (push content spoken))))
            (eat-term-resize eat-terminal 40 5)
            (eat-term-process-output eat-terminal (or initial "$ command"))
            (eat-term-redisplay eat-terminal)
            (setq-local emacsvox-eat--generation 1
                        emacsvox-eat--screen-snapshot
                        (emacsvox-eat--capture-screen))
            (unless initial (emacsvox-eat--output-input-boundary))
            (dolist (chunk chunks)
              (if chunk
                  (progn
                    (eat-term-process-output eat-terminal chunk)
                    (eat-term-redisplay eat-terminal)
                    (emacsvox-eat--observe-screen))
                (emacsvox-eat-test--finish-screen-burst)))
            (emacsvox-eat-test--finish-screen-burst)
            (nreverse spoken))
        (emacsvox-eat--cancel-quiescence)
        (emacsvox-eat--clear-output-frontier)
        (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-rendered-output-survives-screen-and-scrollback ()
  "A multi-screen burst remains bounded and useful even with zero scrollback."
  (let ((output (concat "\r\n"
                        (mapconcat (lambda (n) (format "row-%02d" n))
                                   (number-sequence 1 40) "\r\n")
                        "\r\nremote$ ")))
    (dolist (scrollback '(nil 0 20 131072))
      (let ((spoken (emacsvox-eat-test--rendered-burst
                     (list output) scrollback)))
        (should (= (length spoken) 1))
        (should (string-prefix-p "row-01\nrow-02" (car spoken)))
        (should (string-match-p "33 additional lines not spoken" (car spoken)))
        (should-not (string-match-p "remote\\|command" (car spoken)))))))

(ert-deftest emacsvox-eat-rendered-output-repeated-lines-and-empty-tail ()
  "New rows speak even when the visible screen repeats or its empty tail fills."
  (should
   (equal (emacsvox-eat-test--rendered-burst
           '("five\r\n") nil "one\r\ntwo\r\nthree\r\nfour\r\n")
          '("five")))
  (should
   (equal (emacsvox-eat-test--rendered-burst
           '("same\r\nsame\r\n") nil
           "same\r\nsame\r\nsame\r\nsame\r\n")
          '("same\nsame"))))

(ert-deftest emacsvox-eat-rendered-output-assembles-chunks-and-redacts ()
  "Completed fragments assemble once and concealed content never reaches speech."
  (should
   (equal (emacsvox-eat-test--rendered-burst
           '("\r\nfir" "st\r\nvis" "ible \e[8mSECRET\e[0m\r\n$ "))
          '("first\nvisible       \n$ "))))

(ert-deftest emacsvox-eat-rendered-output-after-blank-screen-tail ()
  "Unused rows below the cursor do not suppress later ordinary output."
  (dolist (chunks '(("\r\nspeech probe\r\n$ ")
                    ("\r" "\nspeech " "probe\r\n$ ")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    chunks nil "\e[5;40H \e[H$ printf")
                   '("speech probe\n$ "))))
  ;; Actual content below the cursor is not unused padding, even concealed.
  (dolist (tail '("old content" "\e[8mSECRET\e[0m"))
    (should-not
     (emacsvox-eat-test--rendered-burst
      '("\r\nspeech probe\r\n$ ") nil
      (concat "\e[5;1H" tail "\e[H$ printf"))))
  (dolist (output '("\e[2J\e[Hnew\r\nbody\r\n$ "
                    "\ecnew\r\nbody\r\n$ "))
    (dotimes (split (length output))
      (should-not
       (emacsvox-eat-test--rendered-burst
        (list (substring output 0 split) (substring output split))
        nil "\e[5;40H \e[H$ printf")))))

(ert-deftest emacsvox-eat-question-menu-after-interruption ()
  "Speak only freshly drawn parts of Survey and Expo menus after returning."
  (dolist (expo '(nil t))
    (let* ((question
            (concat "? Earlier question"
                    (if expo " › - Use arrow-keys. Return to submit."
                      "  [Use arrows to move, type to filter]")))
           (first (if expo "❯   First" "> First"))
           (start (concat question "\r\n"))
           (finish (if expo "\r\n    Second\r\n" "\r\n  Second\r\n\e[2A\r"))
           (menu (concat start first finish)))
      (dolist (width '(96 36))
        (dolist (cut (list 0 11 (length question) (length start)
                           (+ (length start) (1- (length first)))
                           (+ (length start) (length first))))
          (ert-info ((format "Expo %S, width %s, split %d" expo width cut))
            (emacsvox-eat-test--replay
             width 12
             (list
              "$ setup\r\n" '(:wait 100) '(:speech "$ setup")
              (lambda ()
                (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () nil)))
                  (emacsvox-eat--check-foreground)
                  (when (> cut 0)
                    (emacsvox-eat-test--deliver-queued-output (substring menu 0 cut))))
                (emacsvox-eat--check-foreground))
              '(:speech) (substring menu cut) '(:wait 100)
              (cond ((zerop cut) '(:speech "Earlier question First"))
                    ((<= cut (length start)) '(:speech "First"))
                    (t '(:speech)))
              '(:key down)
              (concat "\e[H\e[J" start
                      (if expo "    First\r\n❯   Second\r\n" "  First\r\n> Second\r\n\e[A\r"))
              '(:wait 100) '(:speech "Second") '(:sent "\e[B")))))))))

(ert-deftest emacsvox-eat-question-menu-after-muted-heading ()
  "Keep an old heading quiet across several updates and read a fresh menu fully."
  (dolist (mode '(mute pause))
    (emacsvox-eat-test--replay
     88 12
     (list
      (if (eq mode 'mute) #'emacsvox-eat-toggle-autospeak #'emacsvox-eat-toggle-interpretation-pause)
      (if (eq mode 'mute) '(:speech "Terminal automatic feedback disabled")
        '(:speech "Terminal speech paused"))
      "? Earlier question  [Use arrows to move, type to filter]\r\n"
      '(:wait 100) '(:speech)
      (if (eq mode 'mute) #'emacsvox-eat-toggle-autospeak #'emacsvox-eat-toggle-interpretation-pause)
      (if (eq mode 'mute) '(:speech "Terminal automatic feedback enabled")
        '(:speech "Terminal speech resumed"))
      "> Fi" '(:wait 15) "rst\r\n  Second\r\n\e[2A\r"
      '(:wait 100) '(:speech "First")
      "\e[H\e[J? New question  [Use arrows to move, type to filter]\r\n> Third\r\n  Last\r\n\e[2A\r"
      '(:wait 100) '(:speech "New question Third")))))

(ert-deftest emacsvox-eat-question-menu-entry-and-arrows ()
  "The glab 1.53 Survey menu speaks its question and changed selection."
  ;; Captured from a disposable configuration, without starting authentication.
  (dolist (width '(100 40))
    (with-temp-buffer
      (let ((eat-terminal (eat-term-make (current-buffer) (point-min))) spoken)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () t))
                      ((symbol-function 'emacsvox-eat--following-live-p) (lambda () t))
                      ((symbol-function 'emacsvox-eat--submit)
                       (lambda (text &rest _) (push text spoken))))
              (eat-term-resize eat-terminal width 24)
              (eat-term-process-output eat-terminal "$ glab auth login")
              (eat-term-redisplay eat-terminal)
              (setq-local emacsvox-eat--generation 1
                          emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
              (emacsvox-eat--output-input-boundary)
              (emacsvox-eat-test--deliver-screen
               eat-terminal
               (concat "\r\n- Logging into example.invalid\r\n"
                       "\e7\e[?25l\e8\e[0G\e[2K"
                       "? How would you like to sign in?  [Use arrows to move, type to filter]\r\n"
                       "> Token\r\n  Web\r\n\e7\e[1A\e[0G\e[1A\e[0G"))
              (should (equal spoken '("How would you like to sign in? Token")))
              (setq spoken nil)
              (emacsvox-eat-test--deliver-screen
               eat-terminal
               (concat "\e8\e[0G\e[2K\e[1A\e[0G\e[2K\e[1A\e[0G\e[2K"
                       (if (= width 40) "\e[1A\e[0G\e[2K" "")
                       "\e[1A\e[0G\e[2K"
                       "? How would you like to sign in?  [Use arrows to move, type to filter]\r\n"
                       "  Token\r\n> Web\r\n\e7\e[1A\e[0G")
               'down)
              (should (equal spoken '("Web"))))
          (emacsvox-eat--cancel-quiescence)
          (emacsvox-eat--clear-output-frontier)
          (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-expo-menu-entry-and-split-arrow-redraw ()
  "Speak the Expo choice once, even after an intermediate terminal resize."
  (dolist (width '(40 120))
    (with-temp-buffer
      (let ((eat-terminal (eat-term-make (current-buffer) (point-min))) spoken)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () t))
                      ((symbol-function 'emacsvox-eat--following-live-p) (lambda () t))
                      ((symbol-function 'emacsvox-eat--submit)
                       (lambda (text &rest _) (push text spoken))))
              (eat-term-resize eat-terminal width 24)
              (setq-local emacsvox-eat--generation 1
                          emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
              (cl-labels ((menu (second)
                            (concat "\e[H? Register your devices? › - Use arrow-keys. Return to submit.\r\n"
                                    (if second "    " "❯   ")
                                    "Website - generates a registration URL for your devices\r\n"
                                    (if second "❯   " "    ")
                                    "Developer Portal - imports registered devices\r\n"
                                    "    Exit\r\n")))
                (emacsvox-eat-test--deliver-screen eat-terminal (menu nil))
                (should (equal spoken '("Register your devices? Website")))
                (setq spoken nil)
                (emacsvox--advice-eat-self-input-before 1 'down)
                (eat-term-resize eat-terminal width 22)
                (emacsvox-eat-test--deliver-screen eat-terminal "")
                (should-not spoken)
                (emacsvox-eat-test--deliver-screen eat-terminal (menu t))
                (emacsvox-eat-test--deliver-screen eat-terminal (menu t))
                (should (equal spoken '("Developer Portal")))
                (setq spoken nil)
                (emacsvox--advice-eat-self-input-before 1 'up)
                (eat-term-resize eat-terminal width 24)
                (emacsvox-eat-test--deliver-screen eat-terminal (menu nil))
                (should (equal spoken '("Website")))))
          (emacsvox-eat--cancel-quiescence)
          (emacsvox-eat--clear-output-frontier)
          (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-expo-menu-requires-a-live-selection ()
  "A transcript, ambiguous marker or unsolicited redraw is insufficient."
  (let* ((heading "? Choose › - Use arrow-keys. Return to submit.")
         (rows (list heading "❯   One" "    Two" ""))
         (new (list heading "    One" "❯   Two" "")))
    (should-not (emacsvox-eat--question-menu rows 1))
    (should-not (emacsvox-eat--question-menu (cdr rows) 2))
    (should-not (emacsvox-eat--question-menu (list heading "❯   One" "❯   Two" "") 3))
    (should-not (emacsvox-eat--question-menu-feedback
                 (list :old-rows rows :old-cursor-row 3)
                 (list :rows new :cursor-row 3)))))

(ert-deftest emacsvox-eat-expo-menu-exit-resumes-shell-output ()
  "Read output after a submitted menu, including the returning shell prompt."
  (dolist (case '(joined wrapped split settled annotated wrong-answer no-submit))
    (let* ((width (if (eq case 'wrapped) 36 100))
           (question "How would you like to register your devices?")
           (heading (concat "? " question " › - Use arrow-keys. Return to submit."))
           (menu (concat heading "\r\n    Website\r\n❯   Exit\r\n"))
           (rows (+ 2 (ceiling (string-width heading) width)))
           (clear (concat (apply #'concat (make-list rows "\e[2K\e[1A")) "\e[2K\e[G"))
           (answer (if (eq case 'wrong-answer) "Website" "Exit"))
           (confirmation (concat "✔ " question " › " answer "\r\n"))
           (output "Bye!\r\n")
           (prompt (if (eq case 'annotated)
                       "\e]51;e;B\e\\shell$ \e]51;e;C\e\\" "shell$ "))
           (chunks (pcase case
                     ('settled (list (concat clear confirmation) nil output nil prompt))
                     ('split (list clear (substring confirmation 0 3)
                                   (substring confirmation 3) output prompt))
                     (_ (list (concat clear confirmation output prompt))))))
      (with-temp-buffer
        (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
              (emacsvox-eat-prompt-feedback 'earcon) spoken)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () t))
                        ((symbol-function 'emacsvox-eat--following-live-p) (lambda () t))
                        ((symbol-function 'emacsvox-eat--submit)
                         (lambda (text &rest _) (push text spoken)))
                        ((symbol-function 'emacsvox-aural-submit-actions)
                         (lambda (&rest args)
                           (when (memq 'command-prompt-ready
                                       (plist-get (plist-get args :facts) :events))
                             (push "ready cue" spoken)))))
                (eat-term-resize eat-terminal width 24)
                (setq-local emacsvox-eat--generation 1
                            emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
                (setf (eat-term-parameter eat-terminal 'ui-command-function) #'ignore)
                (emacsvox-eat--install-prompt-observer)
                (emacsvox-eat-test--deliver-screen eat-terminal menu)
                (should (equal spoken (list (concat question " Exit"))))
                (setq spoken nil)
                (unless (eq case 'no-submit)
                  (emacsvox--advice-eat-self-input-before 1 'return))
                (dolist (chunk chunks)
                  (if chunk
                      (progn
                        (eat-term-process-output eat-terminal chunk)
                        (eat-term-redisplay eat-terminal)
                        (emacsvox-eat-update-hook))
                    (emacsvox-eat-test--finish-screen-burst)))
                (emacsvox-eat-test--finish-screen-burst)
                (should (equal (string-trim-right (string-join (nreverse spoken) "\n"))
                               (pcase case
                                 ((or 'no-submit 'wrong-answer) "")
                                 ('annotated "Bye!\nready cue")
                                 (_ "Bye!\nshell$")))))
            (emacsvox-eat--cancel-quiescence)
            (emacsvox-eat--clear-prompt-state)
            (emacsvox-eat--clear-output-frontier)
            (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-question-menu-requires-evidence ()
  "Quoted rows, ambiguous markers and unrequested selection changes stay quiet."
  (let* ((rows '("? Choose  [Use arrows to move, type to filter]" "> One" "  Two"))
         (new '("? Choose  [Use arrows to move, type to filter]" "  One" "> Two"))
         (snapshot (list :rows new :cursor-row 2))
         (diff (list :old-rows rows :old-cursor-row 1)))
    (should-not (emacsvox-eat--question-menu-feedback diff snapshot))
    (should-not (emacsvox-eat--question-menu (cdr rows) 0))
    (should-not (emacsvox-eat--question-menu rows 2))
    (should-not (emacsvox-eat--question-menu (append rows '("> Three")) 3))
    ;; A question left in the transcript is not an active previous menu.
    (should (equal (emacsvox-eat--question-menu-feedback
                    (list :old-rows rows :old-cursor-row 0) snapshot)
                   "Choose Two"))
    (setf (plist-get diff :navigation) '(:direction down :ambiguous t))
    (should-not (emacsvox-eat--question-menu-feedback diff snapshot))
    (setf (plist-get diff :navigation) '(:direction down)
          (plist-get diff :size-changed) t)
    (should-not (emacsvox-eat--question-menu-feedback diff snapshot))))

(ert-deftest emacsvox-eat-question-input-after-menu-redraw ()
  "Enter on Token announces the next prompt despite Survey clearing its menu."
  (should
   (equal
    (emacsvox-eat-test--rendered-burst
     (list (concat "\e8\e[?25h\e8\e[0G\e[2K"
                   "\e[1A\e[0G\e[2K\e[1A\e[0G\e[2K\e[1A\e[0G\e[2K"
                   "? How would you like to sign in? Token\r\n\r\n"
                   "The minimum required scopes are 'api' and 'write_repository'.\r\n"
                   "? Paste your authentication token: \e[?25l\e7\e[999;999f\e[6n\e8\e[?25h"))
     nil
     (concat "? Sign in?  [Use arrows to move, type to filter]\r\n"
             "> Token\r\n  Web\r\n\e7\e[1A\e[0G\e[1A\e[0G"))
    '("Paste your authentication token:"))))

(ert-deftest emacsvox-eat-question-input-never-reads-an-answer ()
  "Prompt feedback excludes entered text and respects automatic speech control."
  (let* ((prompt "? Paste your authentication token: ")
         (snapshot (list :rows (list prompt) :cursor-row 0)))
    (should-not (emacsvox-eat--question-input-feedback
                 (list :old-rows (list prompt)) snapshot))
    (dolist (answer '("SECRET" "SECRET:"))
      (should-not (emacsvox-eat--question-input-feedback
                   nil (list :rows (list (concat prompt answer)) :cursor-row 0))))
    (let ((emacsvox-eat-autospeak nil))
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (&rest _) (ert-fail "Autospeak is disabled"))))
        (emacsvox-eat--screen-quiesced '(:text-changed t) snapshot)))))

(ert-deftest emacsvox-eat-rendered-output-rejects-screen-replacement ()
  "Clear, reset and an entire alternate-screen round trip cannot replay rows."
  (dolist (output '("\e[2J\e[Hnew\r\nbody\r\n$ "
                    "\ecnew\r\nbody\r\n$ "
                    "\e[?1049hPRIVATE\e[?1049l\r\nresult\r\n$ "))
    (should-not (emacsvox-eat-test--rendered-burst
                 (list output) nil "old\r\nbody\r\n$ "))))

(ert-deftest emacsvox-eat-rendered-output-split-redraw-stays-quiet ()
  "A redraw's tail is silent at every chunk split; later output still speaks."
  (dolist (output '("\e[2J\e[Hnew\r\nbody\r\n$ "
                    "\ecnew\r\nbody\r\n$ "))
    (dotimes (split (1- (length output)))
      (let ((chunks (list (substring output 0 (1+ split))
                          (substring output (1+ split)))))
        (ert-info ((format "Redraw %S split at %d" output (1+ split)))
          (should-not (emacsvox-eat-test--rendered-burst
                       chunks nil "old\r\nbody\r\n$ "))
          (should (equal (emacsvox-eat-test--rendered-burst
                          (append chunks '(nil "\r\nfresh output\r\n"))
                          nil "old\r\nbody\r\n$ ")
                         '("fresh output"))))))))

(ert-deftest emacsvox-eat-running-output-reserved-row-in-chunks ()
  "A meter can take the bottom row after the cursor arrives there."
  (let ((start "\r\n\r\n\e7\e[0;5r\e8\e[1A\e7\e[6;1HProgress: [  0%] [..................] \e8"))
    (dolist (split '(2 4 18 26 41))
      (ert-info ((format "Split at %d" split))
        (emacsvox-eat-test--replay
         40 6
         (list "a\r\nb\r\nc\r\nd\r\ne\r\nContinue? [Y/n] " '(:wait 400)
               '(:speech "a\nb\nc\nd\ne\nContinue? [Y/n] ") '(:key ?\r)
               (substring start 0 split) (substring start split) '(:wait 400) '(:speech)
               "Preparing\r\nUnpacking sample-1\r\n" '(:wait 300)
               '(:speech "Preparing\nUnpacking sample-1") '(:sent "\r")))))))

(ert-deftest emacsvox-eat-running-output-meter-and-lines-in-same-burst ()
  "Either the preceding or following chunk can confirm a meter overwrite."
  (let* ((bar "\e7\e[6;0f\e[42mProgress: [  0%]\e[49m [..................] \e8")
         (start (concat "\r\n\r\n\e7\e[0;5r\e8\e[1A" bar))
         (lines "Preparing sample-1\r\nUnpacking sample-1\r\n")
         (burst (concat start lines (replace-regexp-in-string " 0%" "12%" bar))))
    ;; Split on the blank row, in the bar, in the overlapping text,
    ;; before the next bar and just before the bar's final space.
    (dolist (split (list 4 26 (- (length start) 3) (+ (length start) 22)
                         (+ (length start) (length lines)) (- (length burst) 3)))
      (ert-info ((format "Split at %d" split))
        (emacsvox-eat-test--replay
         40 6
         (list "a\r\nb\r\nc\r\nd\r\ne\r\nContinue? [Y/n] " '(:wait 400)
               '(:speech "a\nb\nc\nd\ne\nContinue? [Y/n] ") '(:key ?\r)
               (substring burst 0 split) (substring burst split) '(:wait 400)
               '(:speech "Preparing sample-1\nUnpacking sample-1") '(:sent "\r")))))))

(ert-deftest emacsvox-eat-running-output-overwrites-meter ()
  "Read the exact replacement across chunks, excluding leftover meter cells."
  (let ((bar "Progress: [ 40%] [########............] ")
        (line "Setting up sample-1##.."))
    (dotimes (split (1+ (length line)))
      (ert-info ((format "Split at %d" split))
        (should (equal (emacsvox-eat-test--rendered-burst
                        (list (concat "\r\n" bar "\r") nil
                              (substring line 0 split)
                              (concat (substring line split) "\r\n")))
                       (list line)))))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n\e7\e[3;1H" bar "\e8") nil
                          "Preparing\r\nUnpacking sample-1\r\n"))
                   '("Preparing\nUnpacking sample-1")))))

(ert-deftest emacsvox-eat-running-output-replaces-percentage ()
  "Keep the line that replaces a recognised percentage across split writes."
  (let ((status "Progress: [100%]"))
    ;; Clearing an extra cell or writing a longer replacement moves
    ;; the old right edge.  A write can straddle the last old cell.
    (pcase-dolist (`(,erase ,line) '(("\e[K" "Installing third")
                                     ("                \r" "Installing third")
                                     ("                 \r" "Installing third")
                                     ("\r\n" "Installing third")
                                     ("" "Installing third item")))
      (let ((update (concat erase line "\r\n")))
        (dotimes (split (1+ (length update)))
          (ert-info ((format "Update %S, split at %d" update split))
            (let ((spoken (emacsvox-eat-test--rendered-burst
                           (list "\r\nPreparing\r\n" nil "Progress: [ 12%]\r" nil
                                 (concat status "\r") nil (substring update 0 split)
                                 (substring update split) nil "Ready\r\n"))))
              (should (equal (mapcar #'string-trim-right spoken)
                             (list "Preparing" "Progress: [ 12%]" status line "Ready")))))))))
  (dolist (chunks '(("100%\r" nil "100%\r" nil "ok\r\n")
                    ("100%" nil "\rok\r\n")
                    ("100%\r" nil "o" "k\r\n")
                    ("100%" nil "\r\e[Kok\r\n")
                    ("100%\r" nil "\e[K" nil "ok\r\n")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (append '("\r\nPreparing\r\n" nil) chunks))
                   '("Preparing" "100%" "ok")))))

(ert-deftest emacsvox-eat-running-output-first-percentage ()
  "A command can append its first percentage and then reuse that row."
  (pcase-dolist (`(,first ,replacement ,expected)
                 '(("\r\n12%\r" "Done" ("Done"))
                   ("\r\n12%\r" "" ("12%"))
                   ("\r\n12%\r" "\r\nDone" ("12%\nDone"))
                   ("\r\n12%" "\rDone" ("12%" "Done"))
                   ("\r\n100%\r" "OK" ("OK"))
                   ("\r\nPreparing\r\n15%\r" "\e[KDone" ("Preparing" "Done"))
                   ("\r\n1\r\n2\r\n3\r\n4\r\n5\r\n12%\r" "Done" ("1\n2\n3\n4\n5" "Done"))))
    (dotimes (split (1+ (length replacement)))
      (ert-info ((format "First row %S, split at %d" first split))
        (should (equal (emacsvox-eat-test--rendered-burst
                        (list first nil (substring replacement 0 split)
                              (concat (substring replacement split) "\r\n")))
                       expected)))))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\n12%\r" nil "Continue? "))
                 '("Continue? ")))
  (should-not (emacsvox-eat-test--rendered-burst
               '("\r\n\e[8m12%\e[0m\r" nil "Done\r\n")))
  (dolist (start '("\r\n12%\r" "\r\n\e[8m12%\e[0m\r"))
    (should-not (emacsvox-eat-test--rendered-burst
                 (list start nil "\e[2J\e[Hchanged\r\nmore\r\n")))))

(ert-deftest emacsvox-eat-running-output-percentage-boundary ()
  "Only a confirmed numeric status can establish the replacement row."
  (dolist (row '("Save 50%" "Save 50%? " "100% completed"))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list "\r\nPreparing\r\n" nil row nil "\r\e[Kchanged\r\nmore\r\n"))
                   (list "Preparing" row))))
  (dolist (chunks '(("100%\r" nil "\e[2J\e[Hchanged\r\nmore\r\n")
                    ("100%\r" nil "\e[1A\e[Kchanged\r\nmore\r\n")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (append '("\r\nPreparing\r\n" nil) chunks))
                   '("Preparing" "100%"))))
  (dolist (chunks '(("100%\r" "\e[Kchanged\r\nmore\r\n")
                    ("\e[8m100%\e[0m\r" nil "\e[Kchanged\r\nmore\r\n")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (append '("\r\nPreparing\r\n" nil) chunks))
                   '("Preparing"))))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\nPreparing\r\n" nil "100%\r" nil
                    "\e[Ksaved \e[8mSECRET\e[0m\r\nContinue? "))
                 '("Preparing" "100%" "saved       \nContinue? ")))
  (should (equal (emacsvox-eat-test--paste-output
                  "100%" '("100%" return "\r\nSave 50% today\r\n"))
                 '("Pasted clipboard input" "Save 50% today"))))

(ert-deftest emacsvox-eat-running-output-several-overwrites ()
  "Several completed lines can each overwrite a meter in a single update."
  (let* ((bar "\e[42m35%\e[49m [########......................] ")
         (first (concat "\r\n\e7\e[3;1H" bar "\e8"))
         (lines (concat "Preparing\r\nOne.##\r\n\e7\e[4;1H" bar "\e8Two##..\r\n\e7\e[5;1H"))
         (last-bar (concat bar "\e8"))
         (more (concat lines last-bar)))
    (dolist (chunks (list (list first nil more) (list (concat first more))
                          (list (concat first lines) last-bar)))
      (should (equal (emacsvox-eat-test--rendered-burst chunks)
                     '("Preparing\nOne.##\nTwo##..")))
      (let ((emacsvox-eat-running-output 'latest))
        (should (equal (emacsvox-eat-test--rendered-burst chunks) '("Two##..")))))))

(ert-deftest emacsvox-eat-running-output-meter-cleared-before-redisplay ()
  "A whole job can finish in one update, leaving only changing fill."
  (let* ((first "\r\n\e7\e[3;1H\e[42m10%\e[49m [##............................] \e8")
         (next "\e7\e[4;1H\e[42m50%\e[49m [###############...............] \e8")
         (burst (concat first "Preparing\r\nOne.##\r\n" next "Two##..\r\n")))
    (should (equal (emacsvox-eat-test--rendered-burst (list burst))
                   '("Preparing\nOne.##\nTwo##..")))
    (let ((emacsvox-eat-running-output 'latest))
      (should (equal (emacsvox-eat-test--rendered-burst (list burst)) '("Two##.."))))))

(ert-deftest emacsvox-eat-running-output-fast-meter-in-chunks ()
  "Do not lose completed output when a chunk ends inside a temporary bar."
  (let* ((draw "\e7\e[5;1H\e[42m")
         (first (concat "\r\n\r\n\e7\e[0;4r\e8\e[1A" draw "10%\e[49m [##..................] \e8"))
         (next (concat first "Preparing\r\nFirst row\r\n" draw "50%\e[49m [##########..........] \e8"))
         (last (concat next "Later row\r\n" draw "100%\e[49m [####################] \e8\r\n"))
         (burst (concat last "\e7\e[0;5r\e8\e[1A\e[JFinished\r\n")))
    ;; Stop after allocating the row, during a partial draw, or
    ;; while freeing that row before the last message.
    (dolist (cuts (list '(4) (list 4 (string-search draw first))
                        (list 4 (string-search draw next (length first)))
                        (list (- (length first) 9)) (list (- (length next) 29))
                        (list (- (length last) 7)) (list (length last))))
      (ert-info ((format "Split at %S" cuts))
        (emacsvox-eat-test--replay
         40 5 (append '("a\r\nb\r\nc\r\nd\r\nContinue? " (:wait 400)
                        (:speech "a\nb\nc\nd\nContinue? ") (:key ?\r))
                      (cl-loop for (a b) on (cons 0 cuts) collect (substring burst a b))
                      '((:wait 400) (:speech "Preparing\nFirst row\nLater row\nFinished")
                        (:sent "\r"))))))))

(ert-deftest emacsvox-eat-running-output-preserves-styled-punctuation ()
  "Keep ordinary punctuation and bracketed text even next to a meter."
  (dolist (bar '("" "\e7\e[5;1H35% [######]\e8"))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n" bar) nil
                          "File \e[33m...]\e[0m\r\nData[\e[33m######]\e[0m\r\n"))
                   '("File ...]\nData[######]"))))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\nOne\e[33m.......]\e[0m\r\nTwo\e[33m.......]\e[0m\r\n"
                    "New\e[33m#####..]\e[0m\r\nLonger\e[33m###....]\e[0m\r\n"))
                 '("One.......]\nTwo.......]\nNew#####..]\nLonger###....]"))))

(ert-deftest emacsvox-eat-running-output-needs-a-visible-meter ()
  "A partial redraw or concealed text cannot establish a progress bar."
  (dolist (chunks '(("\r\n\r\n" "\e[1Achanged\r\nmore\r\n")
                    ("\r\npartial" "\r\e[Kchanged\r\nmore\e[33m###.....]\e[0m\r\n")))
    (should-not (emacsvox-eat-test--rendered-burst chunks)))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\npartial" "\r\e[Kchanged\r\nmore" nil "\r\nfresh\r\n"))
                 '("fresh")))
  (let ((bar "35% [###.......]"))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n\e7\e[5;1H" bar "\e8") nil "Update\r\n"))
                   '("Update")))
    (should-not (emacsvox-eat-test--rendered-burst
                 (list (concat "\r\n\e7\e[5;1H\e[8m" bar "\e[0m\e8") nil "Update\r\n")))))

(ert-deftest emacsvox-eat-running-output-ordered-limits ()
  "Preserve duplicate lines and long words across groups, bounding floods."
  (let ((emacsvox-eat-running-output 'all)
        (emacsvox-eat--maximum-output-lines 2)
        (emacsvox-eat--maximum-output-characters 6))
    (should (equal (emacsvox-eat-test--rendered-burst
                    '("\r\none\r\naa\r\naa\r\nabcdefgh\r\nend\r\n"))
                   '("one\naa" "aa" "abcdef" "gh\nend"))))
  (let* ((emacsvox-eat-running-output 'all)
         (rows (make-list 260 "same"))
         (spoken (emacsvox-eat-test--rendered-burst
                  (list (concat "\r\n" (string-join rows "\r\n") "\r\n")))))
    (should (equal (split-string (string-join spoken "\n") "\n")
                   (append (make-list 256 "same") '("4 additional lines not spoken"))))))

(ert-deftest emacsvox-eat-rendered-output-wrap-boundary-is-chunk-independent ()
  "A chunk ending exactly at the right margin cannot lose completed output."
  (let ((row (make-string 40 ?x)))
    (should
     (equal (emacsvox-eat-test--rendered-burst
             (list (concat "\r\n" row "\r\nnext\r\n$ ")))
            (emacsvox-eat-test--rendered-burst
             (list (concat "\r\n" row) "\r\nnext\r\n$ "))))))

(ert-deftest emacsvox-eat-wrap-before-a-wide-character-preserves-input-privacy ()
  "When only one cell remains, a wide glyph can force an early wrap."
  ;; Build the rendered rows separately. Sending this glyph directly
  ;; into the final column can hang the stable EAT 0.9.4 renderer.
  (dolist (case '(("123456789" "界tail" t protected "reply")
                  ("123456789" "界tail" t nil "123456789界tail\nreply")
                  ("123456789" "界tail" nil protected "界tail\nreply")
                  ("12345678" "界tail" t protected "界tail\nreply")
                  ("123456789" "tail" t protected "tail\nreply")))
    (pcase-let ((`(,first ,second ,wrap ,skip ,expected) case))
      (with-temp-buffer
        (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) #'always))
                (eat-term-resize eat-terminal 10 5)
                (eat-term-process-output eat-terminal (concat first "\r\n" second))
                (when wrap
                  (let ((newline (+ (point-min) (length first))))
                    (put-text-property newline (1+ newline) 'eat--t-wrap-line t)))
                (setq-local emacsvox-eat--generation 1
                            emacsvox-eat--output-frontier (copy-marker (point-min))
                            emacsvox-eat--output-skip-row-p skip)
                (eat-term-process-output eat-terminal "\r\nreply\r\n")
                (should (equal (emacsvox-eat--collected-output-text) expected)))
            (emacsvox-eat--clear-output-frontier)
            (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-rendered-output-removes-only-wide-padding ()
  "Keep real spaces and redaction across chunks, wraps and character limits."
  (let ((line (concat (make-string 38 ?a) "界")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n" line) nil "next\r\n"))
                   (list line "next"))))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\nA 世" "界B \e[8m密\e[0m C\r\n"))
                 '("A 世界B    C")))
  (let ((emacsvox-eat--maximum-output-characters 4))
    (should (equal (emacsvox-eat-test--rendered-burst '("\r\nA世界B\r\n"))
                   '("A世界B")))
    (should (equal (emacsvox-eat-test--rendered-burst '("\r\nA世界B!\r\n"))
                   '("A世界B … output truncated")))))

(ert-deftest emacsvox-eat-rendered-output-settles-at-right-margin ()
  "An unfinished row can end exactly at the margin before a long pause."
  (let ((row (concat (make-string 39 ?a) "?")))
    (dolist (next '("\r\nnext\r\n" "next\r\n"))
      (should (equal (emacsvox-eat-test--rendered-burst
                      (list (concat "\r\n" row) nil next))
                     (list row "next"))))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n" row))) (list row)))))

(ert-deftest emacsvox-eat-rendered-output-split-carriage-return ()
  "A carriage return delivered separately cannot discard the following output."
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r" "\none\r" "\ntwo\r" "\n$ "))
                 '("one\ntwo\n$ "))))

(ert-deftest emacsvox-eat-queued-output-split-carriage-return ()
  "A prompt field must not shorten a line extended during one redisplay."
  (dolist (prompt '("READY> " "\e[5;40H \e[HREADY> "))
    (dolist (chunks '(("echo ok\r" "\nok\r\nREADY> ")
                      ("echo ok\r\nok\r" "\nREADY> ")
                      ("echo ok" "\r" "\nok\r" "\nREADY> ")))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (eat-mode)
          (setq-local buffer-read-only nil
                      eat-terminal (eat-term-make (current-buffer) (point-min)))
          (let (spoken)
            (unwind-protect
                (cl-letf (((symbol-function 'emacsvox-eat--submit)
                           (lambda (text &rest _) (push text spoken))))
                  (eat-term-resize eat-terminal 40 5)
                  (emacsvox-eat-test--deliver-queued-output prompt)
                  (setq spoken nil)
                  (emacsvox-eat--output-input-boundary)
                  ;; EAT queues the newest chunk first. It marks the terminal
                  ;; field only after processing every chunk in a batch.
                  (emacsvox-eat-test--process-chunks chunks)
                  (emacsvox-eat-test--finish-screen-burst)
                  (ert-info ((format "Prompt %S, chunks %S" prompt chunks))
                    (should (equal spoken '("ok\nREADY> ")))))
              (emacsvox-eat--clear-transient-state)
              (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))))

(ert-deftest emacsvox-eat-rendered-output-wraps-preserve-logical-lines ()
  "Soft wraps join output words and never expose a wrapped command echo."
  (let ((line (make-string 110 ?x)))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n" line "\r\n$ ")))
                   (list (concat line "\n$ "))))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list line "\r\nresult\r\n$ "))
                   '("result\n$ ")))))

(defun emacsvox-eat-test--focus-frame ()
  "Focus the actual Emacs X window without requiring a window manager."
  (redisplay t)
  (should (= 0 (call-process
                (executable-find "python3") nil nil nil
                (expand-file-name
                 "eat-focus-window.py"
                 (file-name-directory (symbol-file 'emacsvox-eat-test--wait-until)))
                (frame-parameter nil 'outer-window-id)))))

(defun emacsvox-eat-test--wait-for-frame-focus (focused)
  "Process real display events until frame focus equals FOCUSED."
  (let ((deadline (+ (float-time) 3)))
    (while (and (< (float-time) deadline)
                (not (eq (frame-focus-state) focused)))
      (sit-for 0.02))
    (eq (frame-focus-state) focused)))

(ert-deftest emacsvox-eat-graphical-same-buffer-different-frame ()
  "A frame change retires a pending result even when the buffer stays selected."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-frame-speech)
  (let* ((first (selected-frame))
         (other (make-frame))
         (worker (make-pipe-process :name "EAT other frame" :noquery t))
         (terminal (generate-new-buffer " *EAT shared display*"))
         call results)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer terminal)
          (set-window-buffer (frame-selected-window other) terminal)
          (emacsvox-frame-speech-attach other worker)
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (_delay _repeat callback &rest args)
                       (setq call (cons callback args))
                       (timer-create)))
                    ((symbol-function 'cancel-timer) #'ignore)
                    ((symbol-function 'emacsvox-eat--settle-update)
                     (lambda (_burst) (push tts-speaker-process results))))
            (emacsvox-eat--check-origin)
            (emacsvox-eat--schedule-quiescence)
            (with-selected-frame other
              (should (eq terminal (current-buffer)))
              (apply (car call) (cdr call))
              (should-not results)
              (should-not emacsvox-eat--quiescence-timer)
              (emacsvox-eat--check-origin)
              (emacsvox-eat--schedule-quiescence)
              (apply (car call) (cdr call))
              (should (equal results (list worker)))
              ;; A stopped worker still has a frame handle until detached.
              (delete-process worker)
              (emacsvox-eat--schedule-quiescence)
              (apply (car call) (cdr call))
              (should-not emacsvox-eat--quiescence-timer)
              (should (equal results (list worker))))
            (should (eq first (selected-frame)))))
      (emacsvox-frame-speech-detach other)
      (when (process-live-p worker) (delete-process worker))
      (delete-frame other t)
      (kill-buffer terminal))))

(ert-deftest emacsvox-eat-graphical-output-survives-scrolling ()
  "A real graphical PTY speaks bounded scrolling output in both input modes."
  (skip-unless (display-graphic-p))
  (let ((buffer (generate-new-buffer " *EAT graphical output*"))
        process spoken)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer buffer)
          (emacsvox-eat-test--focus-frame)
          (should (emacsvox-eat-test--wait-for-frame-focus t))
          (cl-letf (((symbol-function 'emacsvox-eat--submit)
                     (lambda (text &rest _) (push text spoken)))
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-speak-this-char) #'ignore))
            (eat-mode)
            ;; Fast redraws can confirm several typed characters together.
            ;; Measure the reply independently of that typing feedback.
            (setq-local emacsvox-character-echo nil
                        emacsvox-word-echo nil
                        eat-enable-shell-prompt-annotation nil
                        eat-enable-auto-line-mode nil)
            (eat-exec
             buffer "EAT-output-test" (executable-find "python3") nil
             (list (expand-file-name
                    "eat-output-peer.py"
                    (file-name-directory
                     (symbol-file 'emacsvox-eat-test--wait-until)))))
            (setq process (get-buffer-process buffer))
            (set-process-query-on-exit-flag process nil)
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (string-suffix-p
                                         "READY> " (emacsvox-eat-test--screen-text)))))
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (null emacsvox-eat--quiescence-timer))))
            (dolist (mode '(eat-semi-char-mode eat-line-mode))
              (dolist (command '("pad" "probe" "burst 40" "same 40" "split 20"
                                  "margin" "redraw" "token" "menu"))
                (funcall mode)
                (setq spoken nil)
                (let ((serial emacsvox-eat--update-serial))
                  (if (eq mode 'eat-line-mode)
                      (progn (goto-char (point-max)) (insert command)
                             (eat-line-send-input))
                    (dolist (char (string-to-list command)) (eat-self-input 1 char))
                    (eat-self-input 1 13))
                  (ert-info ((format "%s waiting for %S" mode command))
                    (should (emacsvox-eat-test--wait-until
                             process
                             (lambda ()
                               (and (> emacsvox-eat--update-serial serial)
                                    (if (member command '("menu" "token"))
                                        (string-match-p "> Token" (emacsvox-eat-test--screen-text))
                                      (string-match-p
                                       "READY> [\n ]*\\'" (emacsvox-eat-test--screen-text))))) 6))
                    (should (emacsvox-eat-test--wait-until
                             process (lambda () (null emacsvox-eat--quiescence-timer))))))
                (let ((text (string-join (reverse spoken) "\n")))
                  (cond
                   ((member command '("redraw" "pad")) (should (string-empty-p text)))
                   ((equal command "probe") (should (string-match-p "speech probe" text)))
                   ((member command '("menu" "token"))
                    (should (equal text "How would you like to sign in? Token"))
                    ;; Line mode edits shell input; interactive menus use raw keys.
                    (eat-semi-char-mode)
                    (setq spoken nil)
                    (when (equal command "menu")
                      (eat-self-input 1 'down)
                      (should (emacsvox-eat-test--wait-until
                               process (lambda () (member "Web" spoken)))))
                    (setq spoken nil)
                    (eat-self-input 1 13)
                    (should (emacsvox-eat-test--wait-until
                             process (lambda ()
                                       (string-match-p
                                        (if (equal command "menu") "Selected Web"
                                          "Paste your authentication token:")
                                        (string-join spoken "\n")))))
                    (when (equal command "token")
                      (eat-self-input 1 3)
                      (should (emacsvox-eat-test--wait-until
                               process (lambda () (string-match-p
                                                   "READY> [\n ]*\\'"
                                                   (emacsvox-eat-test--screen-text))))))
                    (should (emacsvox-eat-test--wait-until
                             process (lambda () (null emacsvox-eat--quiescence-timer)))))
                   ((equal command "margin")
                    (should (string-match-p
                             (make-string (car (eat-term-size eat-terminal)) ?x) text))
                    (should (string-match-p "next" text)))
                   ((equal command "split 20")
                    (should (string-match-p "row-01" text))
                    (should (string-match-p "row-20" text)))
                   (t
                    (let ((rows (if (equal command "same 40")
                                    (make-list 8 "same")
                                  (mapcar (lambda (n) (format "row-%02d" n))
                                          (number-sequence 1 8)))))
                      (should (equal text (concat (string-join rows "\n")
                                                  "\n33 additional lines not spoken"))))))
                  (when (equal command "split 20")
                    (should (string-match-p "READY>" text))))))))
      (when (and process (process-live-p process)) (delete-process process))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (emacsvox-eat--cancel-quiescence)
          (emacsvox-eat--clear-output-frontier))
        (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-autospeak-toggle-is-local-and-independent ()
  "Foreground control leaves verbosity, monitoring and explicit reading intact."
  (with-temp-buffer
    (let ((major-mode 'eat-mode)
          (emacsvox-eat-verbosity 'verbose)
          (emacsvox-eat-monitor-background-output t)
          spoken)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (text &rest _) (push text spoken))))
        (should-not (emacsvox-eat-toggle-autospeak))
        (should-not emacsvox-eat-autospeak)
        (should (eq emacsvox-eat-verbosity 'verbose))
        (should emacsvox-eat-monitor-background-output)
        (with-temp-buffer (should emacsvox-eat-autospeak))
        (emacsvox-eat--screen-quiesced
         '(:collected-output "unwanted" :output-observed t) '(:cursor-row 0))
        (should-not (member "unwanted" spoken))
        (emacsvox-eat--submit-review "explicit reading")
        (should (equal (car spoken) "explicit reading"))
        (should (emacsvox-eat-toggle-autospeak 1))
        (should-not (emacsvox-eat-toggle-autospeak 0))))))

(ert-deftest emacsvox-eat-autospeak-cancels-only-local-automatic-deliveries ()
  "Cancellation preserves manual, other-terminal and notification work."
  (with-temp-buffer
    (let ((tts-speaker-process 'main)
          (tts-notify-process 'notifications)
          (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
          (emacsvox-eat--terminal-id 123)
          (emacsvox-eat--generation 4))
      (dolist (entry (list (list 'main (emacsvox-eat--terminal-delivery-key 'status))
                          (list 'main (emacsvox-eat--terminal-delivery-key 'running-output))
                          (list 'main (emacsvox-eat--terminal-delivery-key 'metadata))
                          (list 'main (emacsvox-eat--terminal-delivery-key 'review-navigation))
                          (list 'main '(eat status 124 4))
                          (list 'notifications 'other-notification)))
        (puthash entry
                 (emacsvox-aural--make-pending-delivery
                  :owner (car entry) :replacement-key (cadr entry) :sequence 1)
                 emacsvox-aural--pending-deliveries))
      (cl-letf (((symbol-function 'tts-stop)
                 (lambda (&rest _) (ert-fail "Must not stop admitted speech"))))
        (emacsvox-eat--discard-automatic-feedback))
      (should (= (hash-table-count emacsvox-aural--pending-deliveries) 3))
      (should (gethash '(main (eat review-navigation 123 4))
                       emacsvox-aural--pending-deliveries))
      (should (gethash '(main (eat status 124 4)) emacsvox-aural--pending-deliveries))
      (should (gethash '(notifications other-notification)
                       emacsvox-aural--pending-deliveries)))))

(ert-deftest emacsvox-eat-autospeak-off-preserves-requested-completion ()
  "An explicit terminal completion remains spoken with autospeak off."
  (let ((emacsvox-eat-autospeak nil))
    (funcall (ert-test-body
              (ert-get-test 'emacsvox-eat-speaks-same-line-directory-completion)))))

(ert-deftest emacsvox-eat-autospeak-dispatch-preserves-other-modes ()
  "The shared C-e C-q command selects EAT only when EAT owns the terminal."
  (require 'emacsvox-comint)
  (let (called)
    (cl-letf (((symbol-function 'emacsvox-eat-toggle-autospeak)
               (lambda (&optional _) (interactive) (setq called 'eat)))
              ((symbol-function 'emacsvox-toggle-comint-autospeak)
               (lambda (&optional _) (interactive) (setq called 'comint)))
              ((symbol-function 'voice-setup-toggle-silence-personality)
               (lambda () (interactive) (setq called 'silence))))
      (dolist (case '((eat-mode . eat) (shell-mode . comint)
                      (vterm-mode . comint) (eshell-mode . silence)
                      (fundamental-mode . silence)))
        (with-temp-buffer
          (setq major-mode (car case))
          (emacsvox-toggle-inaudible-or-comint-autospeak)
          (should (eq called (cdr case)))))
      (with-temp-buffer
        (let ((major-mode 'eshell-mode)
              (eat-terminal (eat-term-make (current-buffer) (point-min))))
          (unwind-protect
              (progn (emacsvox-toggle-inaudible-or-comint-autospeak)
                     (should (eq called 'eat)))
            (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-autospeak-discards-a-burst-across-focus-or-toggle ()
  "Focus loss and off/on cannot replay output collected before the boundary."
  (dolist (boundary '(toggle focus toggle-immediate focus-immediate))
    (with-temp-buffer
      (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
            (major-mode 'eat-mode)
            (foreground t)
            spoken)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                       (lambda () foreground))
                      ((symbol-function 'emacsvox-eat--following-live-p) (lambda () t))
                      ((symbol-function 'emacsvox-eat--submit)
                       (lambda (text &rest _) (push text spoken))))
              (eat-term-process-output eat-terminal "$ command")
              (eat-term-redisplay eat-terminal)
              (setq-local emacsvox-eat--generation 1
                          emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
              (emacsvox-eat--output-input-boundary)
              (eat-term-process-output eat-terminal "\r\nstale\r\n")
              (eat-term-redisplay eat-terminal)
              (emacsvox-eat--observe-screen)
              (should emacsvox-eat--pending-automatic-p)
              (setq emacsvox-eat--pending-prompt "stale ready prompt")
              (if (memq boundary '(toggle toggle-immediate))
                  (progn (emacsvox-eat-toggle-autospeak 0)
                         (emacsvox-eat-toggle-autospeak 1))
                (setq foreground nil)
                (emacsvox-eat--foreground-context-changed)
                (setq foreground t))
              (setq spoken nil)
              (should-not emacsvox-eat--pending-prompt)
              ;; New output may beat the old timer after a quick return.
              (when (memq boundary '(toggle focus))
                (emacsvox-eat-test--finish-screen-burst))
              (should-not spoken)
              (eat-term-process-output eat-terminal "fresh\r\n")
              (eat-term-redisplay eat-terminal)
              (emacsvox-eat--observe-screen)
              (emacsvox-eat-test--finish-screen-burst)
              (ert-info ((format "Return after %s" boundary))
                (should (equal spoken '("fresh")))))
          (emacsvox-eat--cancel-quiescence)
          (emacsvox-eat--clear-output-frontier)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-autospeak-resumes-inside-an-unfinished-row ()
  "Recognising status or a question cannot replay an earlier silent prefix."
  (dolist (case '(("Earlier " "20%" "20%")
                  ("? Earlier " "name: " "name: ")
                  ("Earlier " "\r\e[KProgress 20%" "Progress 20%")
                  ("Earlier " "\rProgress 20%" "Progress 20%")
                  ("? Earlier " "\r\e[K? Fresh: " "Fresh:")
                  ("Earlier " "\r\nQuestion? " "Question? ")))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (eat-mode)
        (setq-local buffer-read-only nil
                    eat-terminal (eat-term-make (current-buffer) (point-min)))
        (let (speech)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-eat--submit)
                         (lambda (text &rest _) (push text speech))))
                (emacsvox-eat-test--deliver-queued-output "Ready\r\n")
                (setq speech nil)
                (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                           (lambda () nil)))
                  (emacsvox-eat--check-foreground)
                  (emacsvox-eat-test--deliver-queued-output (car case)))
                (should-not speech)
                (emacsvox-eat-test--deliver-queued-output (cadr case))
                (ert-info ((format "Resume with %S" case))
                  (should (equal speech (cddr case)))))
            (emacsvox-eat--clear-transient-state)
            (let ((inhibit-read-only t)) (eat-term-delete eat-terminal))))))))

(ert-deftest emacsvox-eat-autospeak-keeps-delayed-input-out-of-output ()
  "A focus or mute change can occur before a command echo arrives."
  (dolist (boundary '(focus toggle))
    (dolist (hidden '(nil "echo " "echo result\r\n"))
      (with-temp-buffer
        (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
              (major-mode 'eat-mode)
              (foreground t)
              spoken)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-eat--foreground-p)
                         (lambda () foreground))
                        ((symbol-function 'emacsvox-eat--following-live-p) #'always)
                        ((symbol-function 'emacsvox-eat--submit)
                         (lambda (text &rest _) (push text spoken))))
                (eat-term-process-output eat-terminal "READY> ")
                (eat-term-redisplay eat-terminal)
                (setq-local emacsvox-eat--generation 1
                            emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
                (emacsvox-eat--output-input-boundary)
                (if (eq boundary 'toggle)
                    (emacsvox-eat-toggle-autospeak 0)
                  (setq foreground nil)
                  (emacsvox-eat--check-foreground))
                (when hidden
                  (eat-term-process-output eat-terminal hidden)
                  (eat-term-redisplay eat-terminal)
                  (emacsvox-eat--observe-screen)
                  (emacsvox-eat-test--finish-screen-burst))
                (when (eq boundary 'toggle) (emacsvox-eat-toggle-autospeak 1))
                (setq foreground t spoken nil)
                (eat-term-process-output
                 eat-terminal (substring "echo result\r\nresult\r\nREADY> " (length hidden)))
                (eat-term-redisplay eat-terminal)
                (emacsvox-eat--observe-screen)
                (emacsvox-eat-test--finish-screen-burst)
                (ert-info ((format "%s with %S already echoed" boundary hidden))
                  (should (equal spoken '("result\nREADY> ")))))
            (emacsvox-eat--clear-transient-state)
            (eat-term-delete eat-terminal)))))))

(defun emacsvox-eat-test--deliver-queued-output (output)
  "Render OUTPUT through EAT's real window synchronization and update hooks."
  (emacsvox-eat-test--process-chunks (list output))
  (emacsvox-eat-test--finish-screen-burst))

(defun emacsvox-eat-test--switch-in-place (other)
  "Check a selected window that alternates between the terminal and OTHER."
  (let ((terminal (current-buffer))
        (emacsvox-eat-monitor-background-output t)
        speech)
    (cl-letf (((symbol-function 'emacsvox-eat--submit)
               (lambda (text &rest _) (push text speech)))
              ((symbol-function 'emacsvox-icon) #'ignore))
      (eat-semi-char-mode)
      (eat-term-set-parameter eat-terminal 'input-function #'ignore)
      (redisplay t)
      (setq speech nil)
      (emacsvox-eat-test--process-chunks '("\r\nold output\r\n"))
      (should emacsvox-eat--pending-automatic-p)
      (cancel-timer emacsvox-eat--quiescence-timer)
      (switch-to-buffer other)
      (redisplay t)
      ;; A quick return can make the old response eligible again.
      (with-current-buffer terminal
        (should-not emacsvox-eat--pending-automatic-p))
      (switch-to-buffer terminal)
      (redisplay t)
      (emacsvox-eat-test--finish-screen-burst)
      (should-not speech)
      (switch-to-buffer other)
      (redisplay t)
      (with-current-buffer terminal
        (emacsvox-eat-test--deliver-queued-output "private background output\r\n")
        (emacsvox-eat--finish-background-output-burst
         terminal emacsvox-eat--generation emacsvox-eat--background-output-serial))
      (should-not speech)
      (switch-to-buffer terminal)
      (redisplay t)
      (should (equal speech '("One unread terminal output burst")))
      (goto-char (eat-term-display-cursor eat-terminal))
      (emacsvox-eat-test--deliver-queued-output "fresh\r\n")
      (should (equal speech '("fresh" "One unread terminal output burst")))
      (let ((emacsvox-eat-monitor-background-output nil))
        (switch-to-buffer other)
        (redisplay t)
        (with-current-buffer terminal
          (emacsvox-eat-test--deliver-queued-output
           "? Earlier question › - Use arrow-keys. Return to submit.\r\n"))
        (switch-to-buffer terminal)
        (goto-char (eat-term-display-cursor eat-terminal))
        (redisplay t)
        (setq speech nil)
        (emacsvox-eat-test--deliver-queued-output "❯   First\r\n    Second\r\n")
        (should (equal speech '("First"))))
      (setq-local emacsvox-eat-autospeak nil)
      (dolist (key '(left tab delete))
        (eat-self-input 1 key)
        (emacsvox-eat--check-foreground)
        (should (or emacsvox-eat--recent-navigation-intent
                    emacsvox-eat--completion-timer emacsvox-eat--deletion-timer))
        (switch-to-buffer other)
        (redisplay t)
        (with-current-buffer terminal
          (should-not emacsvox-eat--recent-navigation-intent)
          (should-not emacsvox-eat--completion-timer)
          (should-not emacsvox-eat--deletion-timer))
        (switch-to-buffer terminal)
        (redisplay t))
      (setq-local emacsvox-eat-autospeak t)
      (eat-self-input 1 'tab)
      (should emacsvox-eat--completion-timer)
      (minibuffer-with-setup-hook
          (lambda () (setq unread-command-events (list ?\r)))
        (read-from-minibuffer "Switch focus: "))
      (should-not emacsvox-eat--completion-timer))))

(ert-deftest emacsvox-eat-graphical-foreground-and-line-draft ()
  "Real selection, external X focus and editable line input govern autospeak."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-comint)
  (let ((buffer (generate-new-buffer " *EAT focus*"))
        (other (generate-new-buffer " *EAT focus other*"))
        (foreign-output (generate-new-buffer " *EAT foreign focus*"))
        foreign spoken)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer buffer)
          (emacsvox-eat-test--focus-frame)
          (should (emacsvox-eat-test--wait-for-frame-focus t))
          (cl-letf (((symbol-function 'emacsvox-eat--submit)
                     (lambda (text &rest _) (push text spoken))))
            (eat-mode)
            (setq-local eat-terminal (eat-term-make buffer (point-min))
                        buffer-read-only nil)
            (eat-term-resize eat-terminal 60 10)
            (eat-term-process-output eat-terminal "old\r\n$ ")
            (eat-term-redisplay eat-terminal)
            (goto-char (eat-term-display-cursor eat-terminal))
            (setq emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
            (emacsvox-eat--clear-output-frontier)
            (emacsvox-eat-test--switch-in-place other)
            (dolist (mode '(eat-semi-char-mode eat-line-mode eat-emacs-mode eat-char-mode))
              (funcall mode)
              (should (eq (key-binding (kbd "C-e C-q"))
                          'emacsvox-toggle-inaudible-or-comint-autospeak)))
            (eat-line-mode)
            (goto-char (point-max))
            (insert "unsent draft")
            (should (emacsvox-eat--automatic-eligible-p))
            (emacsvox-eat-test--deliver-queued-output "\r\nwhile editing\r\n")
            (should (member "while editing" spoken))
            (should (string-suffix-p "unsent draft" (buffer-string)))
            ;; Review disables automatic feedback even in line mode.
            (goto-char (point-min))
            (should-not (emacsvox-eat--automatic-eligible-p))
            (emacsvox-eat--check-foreground)
            (goto-char (point-max))
            (should (emacsvox-eat--automatic-eligible-p))
            (minibuffer-with-setup-hook
                (lambda ()
                  (with-current-buffer buffer
                    (should-not (emacsvox-eat--foreground-p)))
                  (setq unread-command-events (list ?\r)))
              (read-from-minibuffer "EAT focus test: "))
            (should (emacsvox-eat--automatic-eligible-p))
            ;; Selecting another window with the same buffer still counts.
            (select-window (split-window-right))
            (set-window-buffer (selected-window) buffer)
            (goto-char (point-max))
            (should (emacsvox-eat--automatic-eligible-p))
            (switch-to-buffer other)
            (with-current-buffer buffer
              (should-not (emacsvox-eat--automatic-eligible-p)))
            (switch-to-buffer buffer)
            (goto-char (point-max))
            (setq spoken nil)
            (emacsvox-eat-test--process-chunks '("pending\r\n"))
            (should emacsvox-eat--pending-automatic-p)
            ;; Keep quiescence pending until the external focus event arrives.
            (cancel-timer emacsvox-eat--quiescence-timer)
            (setq foreign
                  (start-process
                   "EAT foreign focus" foreign-output (executable-find "python3")
                   (expand-file-name
                    "eat-focus-window.py"
                    (file-name-directory (symbol-file 'emacsvox-eat-test--wait-until)))))
            (set-process-query-on-exit-flag foreign nil)
            (should (emacsvox-eat-test--wait-for-frame-focus nil))
            (sit-for 0.1)
            (should (emacsvox-eat--selected-buffer-p))
            (should-not (emacsvox-eat--foreground-p))
            (should-not emacsvox-eat--pending-automatic-p)
            (emacsvox-eat-test--finish-screen-burst)
            (emacsvox-eat-test--deliver-queued-output "away\r\n")
            (should-not spoken)
            (delete-process foreign)
            (emacsvox-eat-test--focus-frame)
            (should (emacsvox-eat-test--wait-for-frame-focus t))
            (should (emacsvox-eat--automatic-eligible-p))
            (emacsvox-eat-test--deliver-queued-output "back\r\n")
            (should (equal spoken '("back")))))
      (when (and foreign (process-live-p foreign)) (delete-process foreign))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (emacsvox-eat--clear-transient-state)
          (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal))))
      (mapc #'kill-buffer (list buffer other foreign-output)))))

(defun emacsvox-eat-test--prompt-output
    (chunks &optional preference autospeak-off annotations)
  "Return real rendered CHUNKS' output/prompt events and retained prompt.
Each chunk settles separately.  ANNOTATIONS enables EAT's status indicators."
  (with-temp-buffer
    (let ((eat-query-before-killing-running-terminal nil)
          (eat-enable-shell-prompt-annotation annotations)
          (eat-enable-auto-line-mode nil)
          events)
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-eat-autospeak (not autospeak-off))
      (when preference (setq-local emacsvox-eat-prompt-feedback preference))
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--foreground-p) (lambda () t))
                    ((symbol-function 'emacsvox-eat--selected-buffer-p) (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p) (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest args) (push (cons text args) events)))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest args) (push (cons 'actions args) events))))
            (eat-term-resize eat-terminal 40 5)
            (eat-term-process-output eat-terminal "$ command")
            (eat-term-redisplay eat-terminal)
            (setq emacsvox-eat--screen-snapshot (emacsvox-eat--capture-screen))
            (emacsvox-eat--clear-output-frontier)
            (emacsvox-eat--output-input-boundary)
            (setf (eat-term-parameter eat-terminal 'ui-command-function) #'eat--handle-uic)
            (emacsvox-eat--install-prompt-observer)
            (dolist (chunk chunks)
              (emacsvox-eat-test--deliver-screen eat-terminal chunk))
            (list :events (nreverse events) :prompt emacsvox-eat--last-prompt))
        (emacsvox-eat--clear-transient-state)
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-prompt-status-reports-each-settled-command-once ()
  "Fast command results count even when the running state never settles."
  (let* ((ready "\e]51;e;J\e\\\e]51;e;B\e\\host$ \e]51;e;C\e\\")
         (start "\r\n\e]51;e;G\e\\")
         (failed (concat start "\e]51;e;H;1\e\\" ready))
         (ok (concat start "\e]51;e;H;0\e\\" ready))
         ;; An empty Return and a prompt redraw carry no fresh exit status.
         (chunks (list ready failed failed (concat "\r\n" ready)
                       "\e]51;e;C\e\\" ok ok
                       (concat start "\e]51;e;H;2\e\\") ready)))
    (dolist (level '(terse normal verbose))
      (let* ((emacsvox-eat-verbosity level)
             (events (plist-get (emacsvox-eat-test--prompt-output
                                 chunks 'silent nil t) :events)))
        (should (equal (mapcar #'car events)
                       (append '("Shell command failed" "Shell command failed")
                               (when (eq level 'verbose)
                                 '("Shell command succeeded" "Shell command succeeded"))
                               '("Shell command failed"))))))
    (should-not (plist-get (emacsvox-eat-test--prompt-output chunks 'silent) :events))
    (should-not (plist-get (emacsvox-eat-test--prompt-output chunks 'silent t t) :events))))

(ert-deftest emacsvox-eat-prompt-ready-follows-output ()
  "Read a recognised prompt by default and honour a request for a cue."
  (let ((chunks '("\r\nhello\r\n\e]51;e;B\e\\host$ \e]51;e;C\e\\")))
    (dolist (preference '(nil earcon))
      (let* ((result (emacsvox-eat-test--prompt-output chunks preference))
             (events (plist-get result :events))
             (prompt (cdr (cadr events))))
        (should (equal (mapcar #'car events)
                       (if preference '("hello" actions) '("hello" "host$ "))))
        (should (equal (plist-get result :prompt) "host$ "))
        (when preference (should (eq (plist-get prompt :lane) 'main)))
        (should (equal (plist-get (plist-get prompt :facts) :events)
                       '(command-prompt-ready)))))))

(ert-deftest emacsvox-eat-prompt-split-multiline-and-preferences ()
  "Prompt fragments never leak as output and each ready prompt presents once."
  (dolist (policy '(earcon text silent))
    (let* ((result (emacsvox-eat-test--prompt-output
                    '("\r\n\e]51;e;B\e\\first\r\n"
                      "second$ " "\e]51;e;C\e\\" "\e]51;e;C\e\\") policy))
           (events (plist-get result :events)))
      (should (equal (plist-get result :prompt) "first\nsecond$ "))
      (pcase policy
        ('earcon (should (equal (mapcar #'car events) '(actions))))
        ('text (should (equal (mapcar #'car events) '("first\nsecond$ "))))
        ('silent (should-not events))))))

(ert-deftest emacsvox-eat-prompt-no-newline-questions-remain-output ()
  "Unmarked remote questions and prompts are spoken without fabricating readiness."
  (dolist (policy '(earcon text silent))
    (dolist (text '("Password: " "Continue connecting (yes/no)? " "remote$ "))
      (let* ((result (emacsvox-eat-test--prompt-output
                      (list (concat "\r\n" text)) policy))
             (events (plist-get result :events)))
        (should (equal (mapcar #'car events) (list text)))
        (should (eq (plist-get (plist-get (cdar events) :facts) :role) 'command-output))
        (should-not (plist-get result :prompt))))))

(ert-deftest emacsvox-eat-prompt-partial-output-is-not-repeated-on-newline ()
  "A spoken unfinished row is not replayed when its newline finally arrives."
  (should (equal (mapcar #'car (plist-get
                               (emacsvox-eat-test--prompt-output
                                '("\r\nPassword: " "\r\nnext\r\n")) :events))
                 '("Password: " "next"))))

(ert-deftest emacsvox-eat-prompt-keeps-adjacent-output-and-redacts ()
  "A prompt after non-newline output neither hides that output nor leaks concealment."
  (let* ((result (emacsvox-eat-test--prompt-output
                  '("\r\nanswer\e]51;e;B\e\\host \e[8mSECRET\e[0m$ \e]51;e;C\e\\") 'text))
         (text (format "%S" result)))
    (should (equal (caar (plist-get result :events)) "answer"))
    (should-not (string-match-p "SECRET" text))
    (should (string-match-p "host" text))))

(ert-deftest emacsvox-eat-prompt-autospeak-off-retains-without-announcing ()
  "Disabling autospeak keeps an identified prompt available for explicit reading."
  (let ((result (emacsvox-eat-test--prompt-output
                 '("\r\n\e]51;e;B\e\\host$ \e]51;e;C\e\\") 'text t)))
    (should-not (plist-get result :events))
    (should (equal (plist-get result :prompt) "host$ "))))

(ert-deftest emacsvox-eat-prompt-redraw-versus-new-shell-cycle ()
  "Read the same prompt again only when a new shell cycle starts."
  (let ((result (emacsvox-eat-test--prompt-output
                 '("\r\n\e]51;e;B\e\\host$ \e]51;e;C\e\\"
                   "\r\e]51;e;B\e\\host$ \e]51;e;C\e\\"
                   "\r\e]51;e;J\e\\\e]51;e;B\e\\host$ \e]51;e;C\e\\"))))
    (should (equal (mapcar #'car (plist-get result :events)) '("host$ " "host$ ")))))

(ert-deftest emacsvox-eat-prompt-range-and-content-budgets ()
  "Oversized prompts and many prompt signals cannot grow retained state unboundedly."
  (let* ((long (make-string 3000 ?x))
         (result (emacsvox-eat-test--prompt-output
                  (list (concat "\r\n\e]51;e;B\e\\" long "\e]51;e;C\e\\")) 'text)))
    (should (< (length (plist-get result :prompt)) 1100)))
  (let* ((prompt "\e]51;e;J\e\\\e]51;e;B\e\\host$ \e]51;e;C\e\\\r\n")
         (result (emacsvox-eat-test--prompt-output
                  (list (concat "\r\n" (apply #'concat (make-list 40 prompt)))))))
    (should (equal (mapcar #'car (plist-get result :events)) '("host$ ")))))

(ert-deftest emacsvox-eat-prompt-manual-reading-and-secure-cleanup ()
  "Explicit prompt reading ignores automatic preferences and secure entry erases it."
  (with-temp-buffer
    (let ((major-mode 'eat-mode)
          (emacsvox-eat-autospeak nil)
          (emacsvox-eat-prompt-feedback 'silent)
          (emacsvox-eat--last-prompt "host$ ")
          spoken facts)
      (cl-letf (((symbol-function 'emacsvox-eat--submit)
                 (lambda (text semantic &rest _) (setq spoken text facts semantic))))
        (emacsvox-eat-speak-prompt)
        (should (equal spoken "host$ "))
        (should (emacsvox-aural-normalize-input
                 facts '(:module eat :mode eat-mode :occasion navigation)))
        (emacsvox-eat--clear-sensitive-screen-state)
        (should-not emacsvox-eat--last-prompt)
        (emacsvox-eat-speak-prompt)
        (should (equal spoken "No identified terminal prompt is available"))))))

(ert-deftest emacsvox-eat-prompt-status-tail-remains-replaceable ()
  "A non-newline progress rewrite retains its complete replaceable status."
  (let* ((result (emacsvox-eat-test--prompt-output
                  '("\r\nProgress 10%" "\rProgress 100%")))
         (event (cadr (plist-get result :events))))
    (should (equal (car event) "Progress 100%"))
    (should (eq (plist-get (cdr event) :delivery-policy) 'replaceable))))

(ert-deftest emacsvox-eat-prompt-bash-integration-reads-prompt-after-output ()
  "Actual EAT Bash integration identifies readiness, even without margin annotations."
  (let ((buffer (generate-new-buffer " *EAT prompt integration*")) process events)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest args) (push (cons text args) events)))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest args) (push (cons 'actions args) events)))
                    ((symbol-function 'ding) #'ignore))
            (eat-mode)
            (setq-local eat-enable-shell-prompt-annotation nil
                        eat-enable-auto-line-mode nil)
            (let ((process-environment (cons "INPUTRC=/dev/null" process-environment)))
              (eat-exec buffer "EAT prompt integration" (executable-find "bash") nil
                        '("--noprofile" "--norc" "-i")))
            (setq process (get-buffer-process buffer))
            (set-process-query-on-exit-flag process nil)
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (string-match-p "bash-[^ ]+[$#] "
                                                         (emacsvox-eat-test--screen-text)))))
            (eat-term-send-string
             eat-terminal
             (concat "PS1='EATPROMPT> '; PROMPT_COMMAND=; HISTFILE=/dev/null; source "
                     (shell-quote-argument
                      (expand-file-name "integration/bash"
                                        (file-name-directory (symbol-file 'eat-term-make))))
                     "\n"))
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (equal emacsvox-eat--last-prompt "EATPROMPT> ")) 5))
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (null emacsvox-eat--quiescence-timer))))
            (setq events nil)
            (dolist (char (string-to-list "printf result")) (eat-self-input 1 char))
            (eat-self-input 1 'return)
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (assoc "EATPROMPT> " events))))
            (let ((ordered (nreverse events)))
              (should (equal (mapcar #'car ordered) '("result" "EATPROMPT> "))))))
      (emacsvox-eat-test--stop-process process)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-prompt-wide-text-preserves-real-newlines ()
  "Keep intentional breaks when wide glyphs precede a soft wrap."
  (let* ((first (concat "界" (make-string 38 ?a) "more"))
         (result (emacsvox-eat-test--prompt-output
                  (list (concat "\r\n\e]51;e;B\e\\" first "\r\n世")
                        "界> \e]51;e;C\e\\") 'text))
         (expected (concat first "\n世界> ")))
    (should (equal (plist-get result :prompt) expected))
    (should (equal (mapcar #'car (plist-get result :events)) (list expected)))))

(ert-deftest emacsvox-eat-prompt-empty-ready-and-soft-wraps ()
  "An empty prompt can cue readiness; soft wraps do not split spoken words."
  (should (equal (mapcar #'car (plist-get
                               (emacsvox-eat-test--prompt-output
                                '("\r\n\e]51;e;B\e\\\e]51;e;C\e\\") 'earcon) :events))
                 '(actions)))
  (let* ((prompt (make-string 110 ?x))
         (result (emacsvox-eat-test--prompt-output
                  (list (concat "\r\n\e]51;e;B\e\\" prompt "\e]51;e;C\e\\")) 'text)))
    (should (equal (plist-get result :prompt) prompt))
    (should (equal (mapcar #'car (plist-get result :events)) (list prompt)))))

(ert-deftest emacsvox-eat-prompt-output-decision-diagnostics ()
  "Real renderer decisions explain output selection and suppression without text."
  (let (records)
    (cl-letf (((symbol-function 'emacsvox-aural-diagnostic-log-event)
               (lambda (event &rest fields)
                 (when (eq event 'eat-output-decision) (push fields records)))))
      (let ((result (emacsvox-eat-test--prompt-output
                     '("\r\nvisible \e[8mPRIVATE\e[0m\r\n"))))
        (should (plist-get result :events))
        (should (seq-some (lambda (record)
                            (and (eq (plist-get record :decision) 'presentation-selected)
                                 (eq (plist-get record :reason) 'collected-output)))
                          records)))
      (should-not
       (plist-get (emacsvox-eat-test--prompt-output '("\r\nPRIVATE\r\n") nil t)
                  :events))
      (should (seq-some (lambda (record)
                          (eq (plist-get record :reason) 'collection-ineligible))
                        records))
      (should (seq-some (lambda (record)
                          (eq (plist-get record :reason) 'autospeak-off))
                        records))
      (dolist (record records)
        (should (integerp (plist-get record :generation)))
        (should (integerp (plist-get record :update-serial)))
        (should (= (length record) 10)))
      (should-not (string-match-p "PRIVATE\\|visible" (format "%S" records))))))

(defun emacsvox-eat-test--bar-tones (submission)
  "Return tone names in the prepared SUBMISSION."
  (let (tones)
    (dolist (plan (emacsvox-aural-submission-plans submission))
      (dolist (action (append (emacsvox-aural-concrete-plan-before plan)
                             (emacsvox-aural-concrete-plan-after plan)))
        (when (eq (emacsvox-aural-concrete-action-kind action) 'tone)
          (push (emacsvox-aural-concrete-action-tone action) tones))))
    (nreverse tones)))

(ert-deftest emacsvox-eat-bars-line-reading-preserves-content ()
  "Line reading omits progress bars while preserving source and styles."
  (save-window-excursion
    (with-temp-buffer
      (eat-mode)
      (switch-to-buffer (current-buffer))
      (setq-local line-move-visual nil)
      (let* ((buffer-read-only nil)
             (suffix (propertize "390.8/390.8 kB 13.3 MB/s eta 0:00:00" 'face 'bold))
             (source (concat "Download\n     " (make-string 40 ?━) " " suffix "\n"))
             (original-submit (symbol-function 'emacsvox-aural-submit))
             submissions)
        (insert source)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest args)
                     (let ((submission (apply original-submit args)))
                       (push submission submissions)
                       submission))))
          (let ((ems--interactive-fn-name 'next-line))
            (funcall-interactively #'next-line 1 t)))
        (should (= (line-number-at-pos) 2))
        (should (= (length submissions) 1))
        (let ((content (emacsvox-aural-submission-content (car submissions))))
          (should (equal (string-trim content) suffix))
          (should (eq (get-text-property (string-match "390" content) 'face content) 'bold))
          (should-not (string-match-p "box drawings" (emacsvox-aural--prepare-emoji-text
                                                      (emacsvox-aural-submission-prepared-content
                                                       (car submissions))))))
        (should (equal (buffer-string) source))))))

(ert-deftest emacsvox-eat-bars-output-keeps-one-cue-per-rule ()
  "Automatic output retains figures and separator cues in one transaction."
  (with-temp-buffer
    (eat-mode)
    (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore))
      (let* ((emacsvox-aural-active-scheme 'default)
             (emacsvox-aural-session-rules nil)
             (emacsvox-aural-user-rules nil)
             (emacsvox-aural-buffer-rules nil)
             (submission (emacsvox-eat--present-output-rows
                          '("╭────────╮" "━━━━━━ 50%" "╰────────╯"))))
        (should (equal (emacsvox-aural-submission-content submission)
                       "separator\n 50%\nseparator"))
        (should (equal (emacsvox-eat-test--bar-tones submission)
                       '(line-separator line-separator)))
        (should (eq (emacsvox-aural-submission-lane submission) 'main))
        (should (eq (emacsvox-aural-submission-delivery-policy submission) 'ordered)))
      (let ((submission (emacsvox-eat--present-output-rows '("━━━━━━"))))
        (should (equal (emacsvox-eat-test--bar-tones submission) '(line-separator)))))))

(ert-deftest emacsvox-eat-bars-frozen-review-preserves-rows ()
  "Frozen row navigation cues separators without changing the review text."
  (with-temp-buffer
    (emacsvox-eat-review-mode)
    (setq-local emacsvox-eat-review--snapshot
                '(:rows ("━━━━━━━━" "━━━━ 100%") :cursor-row 0 :styles nil))
    (emacsvox-eat-review--render 'screen)
    (let ((original (buffer-string))
          (emacsvox-aural-active-scheme 'default))
      (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore))
        (let ((submission (emacsvox-eat-review-speak-current-line)))
          (should (equal (emacsvox-eat-test--bar-tones submission) '(line-separator))))
        (emacsvox-eat-review--goto-row 1)
        (let ((submission (emacsvox-eat-review-speak-current-line)))
          (should (string-suffix-p "100%" (emacsvox-aural-submission-content submission)))
          (should-not (string-match-p "━" (emacsvox-aural-submission-content submission)))))
      (should (equal (buffer-string) original)))))

(ert-deftest emacsvox-eat-bars-separator-only-reaches-tts ()
  "A separator queues only its tone regardless of Voice Lock."
  (dolist (enabled '(nil t))
    (with-temp-buffer
      (eat-mode)
      (setq-local voice-lock-mode enabled)
      (let (submission runs)
        (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore))
          (setq submission (emacsvox-eat--present-output-rows '("━━━━━━"))))
        (let ((tts-stop-immediately nil))
          (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
                    ((symbol-function 'tts--protocol-dispatch) #'ignore)
                    ((symbol-function 'emacsvox-aural-queue-concrete-runs)
                     (lambda (queued) (setq runs (append runs queued)))))
            (tts--speak-transaction (emacsvox-aural-submission-prepared-content submission))))
        (should (= (length runs) 1))
        (let ((plan (caar runs)))
          (should-not (emacsvox-aural-concrete-content-speak
                       (emacsvox-aural-concrete-plan-content plan)))
          (should (equal (mapcar #'emacsvox-aural-concrete-action-tone
                                (emacsvox-aural-concrete-plan-before plan))
                         '(line-separator))))))))

(ert-deftest emacsvox-eat-bars-mixed-output-keeps-spoken-content ()
  "Silent separator objects preserve surrounding speech with Voice Lock off."
  (with-temp-buffer
    (eat-mode)
    (setq-local voice-lock-mode nil)
    (let (submission runs)
      (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore))
        (setq submission (emacsvox-eat--present-output-rows
                          '("━━━━━━" "━━━━━━ 50%" "separator" "━━━━━━"))))
      (let ((tts-stop-immediately nil))
        (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
                  ((symbol-function 'tts--protocol-dispatch) #'ignore)
                  ((symbol-function 'emacsvox-aural-queue-concrete-runs)
                   (lambda (queued) (setq runs (append runs queued)))))
          (tts--speak-transaction (emacsvox-aural-submission-prepared-content submission))))
      (should (equal (emacsvox-eat-test--bar-tones submission)
                     '(line-separator line-separator)))
      (let ((spoken
             (mapconcat
              (lambda (run)
                (if (emacsvox-aural-concrete-content-speak
                     (emacsvox-aural-concrete-plan-content (car run)))
                    (cadr run)
                  ""))
              runs "")))
        (should (equal (split-string spoken) '("50%" "separator")))))))

(ert-deftest emacsvox-eat-bars-separator-cue-respects-mode-scope ()
  "Eat rules use separator feedback at every punctuation level."
  (with-temp-buffer
    (eat-mode)
    (let ((buffer-read-only nil) conditions)
      (insert "━━━━━━━━")
      (dolist (tts-punctuation-mode '(all some none))
        (cl-letf (((symbol-function 'emacsvox-speak--present-line-condition)
                   (lambda (condition &rest _) (push condition conditions))))
          (emacsvox-speak-line-with-speaker (lambda (_) (ert-fail "Unexpected speech")))))
      (should (equal conditions '(separator separator separator)))
      (should (equal (emacsvox-aural-transform-source-text "━") "━"))
      (fundamental-mode)
      (let ((tts-punctuation-mode 'all))
        (should-not (emacsvox-speak--line-condition "━━━━━━━━"))
        (should (equal (emacsvox-aural-transform-source-text "━━━━━━━━") "━━━━━━━━"))))))

(ert-deftest emacsvox-eat-bars-preserve-tables-and-short-runs ()
  "Speech keeps table junctions, isolated symbols, ASCII and adjacent text."
  (dolist (row '("├─────┼─────┤" "│ data │" "━" "━━" "foo━━━bar"
                 "---" "a = b" "← →" "value ━ label" "━━━́"))
    (should (equal-including-properties (emacsvox-eat--speech-row row) row)))
  (let* ((row (concat "A ━━━ B ═══ C " (propertize "tail" 'face 'italic)))
         (text (emacsvox-eat--speech-row row)))
    (should (equal text "A  B  C tail"))
    (should (eq (get-text-property (string-match "tail" text) 'face text) 'italic))))

(provide 'emacsvox-eat-tests)
;;; emacsvox-eat-tests.el ends here
