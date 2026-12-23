;;; emacsvox-eat-adapter-tests.el --- Startup, process lifecycle and Eshell  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)
(require 'emacsvox-terminal-scenarios)

(defun emacsvox-eat-test--enter-line (provider)
  "Enter line mode with PROVIDER as the first completion source."
  (eat-line-mode)
  (setq-local completion-at-point-functions (list provider)))

(emacsvox-terminal-test--define-suite
 emacsvox-eat-shared #'emacsvox-eat-test--replay #'emacsvox-eat-test--enter-line)

(ert-deftest emacsvox-eat-line-completion-keeps-draft-private ()
  "Respect custom Tab and keep the provider outside scrollback and protected input."
  (let ((eat-line-mode-map (make-sparse-keymap)))
    (define-key eat-line-mode-map "\t" #'ignore)
    (emacsvox-eat--install-editor-keys)
    (should (eq (lookup-key eat-line-mode-map "\t") #'ignore)))
  (emacsvox-eat-test--replay
   48 6
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda ()
           (eat-line-mode)
           (insert "texin")
           (let* (seen
                  (completion-at-point-functions
                   (list (lambda () (push (buffer-string) seen) nil))))
             (save-excursion
               (goto-char (point-min))
               (execute-kbd-macro (kbd "TAB")))
             (let ((emacsvox-terminal--secure-input-active-p t))
               (execute-kbd-macro (kbd "TAB")))
             (should-not seen)
             (execute-kbd-macro (kbd "TAB"))
             (should (string-suffix-p "Line mode. Tab found no match"
                                      (emacsvox-terminal--explain-view)))
             (should (equal seen '("texin")))))
         '(:sent ""))))

(ert-deftest emacsvox-eat-line-completion-during-redraw ()
  "A queued redraw can read the screen while completion sees only the draft."
  (emacsvox-eat-test--replay
   48 6
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda ()
           (eat-line-mode)
           (insert "texin")
           (let ((completion-at-point-functions
                  (list (lambda ()
                          (emacsvox-eat-test--process-chunks '("\r\nnotice\r\nwork$ "))
                          (should (equal (buffer-string) "texin"))
                          (list (point-min) (point) '("texindex"))))))
             (execute-kbd-macro (kbd "TAB")))
           (should (equal (buffer-substring-no-properties
                           (emacsvox-eat--draft-start) (point-max))
                          "texindex"))
           (should (member "notice" (plist-get emacsvox-terminal--screen-snapshot :rows))))
         '(:sent ""))))

(ert-deftest emacsvox-eat-line-completion-moves-before-lookup ()
  "A provider can capture the old bounds before waiting for a subprocess."
  (dolist (stage '(query marker candidates))
    (emacsvox-eat-test--replay
     48 6
     (list "work$ " '(:wait 100) '(:speech "work$ ")
           (lambda ()
             (eat-line-mode)
             (insert "texin")
             (let* ((calls 0)
                    (completion-at-point-functions
                     (list (lambda ()
                             (let ((start (point-min)) (end (point)))
                               (when (= 1 (cl-incf calls))
                                 (emacsvox-eat-test--process-chunks '("\r\nnotice\r\nwork$ "))
                                 (pcase stage
                                   ('query (buffer-substring-no-properties start end))
                                   ('marker (buffer-substring-no-properties
                                             (copy-marker start) end))))
                               (list start end '("texindex")))))))
               (execute-kbd-macro (kbd "TAB"))
               (should (= calls 2))
               (should (equal (buffer-string) "work$ \nnotice\nwork$ texindex"))))
           '(:sent "")))))

(ert-deftest emacsvox-eat-line-completion-leaves-provider-errors-alone ()
  "Never repeat an edit or hide a provider failure."
  (dolist (stage '(no-move edited moved-point protected detached unrelated repeated))
    (emacsvox-eat-test--replay
     48 6
     (list "work$ " '(:wait 100) '(:speech "work$ ")
           (lambda ()
             (eat-line-mode)
             (insert "texin")
             (let* ((calls 0)
                    (completion-at-point-functions
                     (list (lambda ()
                             (cl-incf calls)
                             (let ((start (point-min)) (end (point)))
                               (unless (eq stage 'no-move)
                                 (emacsvox-eat-test--process-chunks '("\r\nnotice\r\nwork$ ")))
                               (pcase stage
                                 ('edited (delete-char -1) (insert "d"))
                                 ('moved-point (backward-char))
                                 ('protected (setq emacsvox-terminal--secure-input-active-p t))
                                 ('detached (setq start (make-marker)))
                                 ('unrelated (user-error "Provider failed")))
                               (signal 'args-out-of-range (list (current-buffer) start end)))))))
               (let ((problem (should-error
                               (emacsvox-terminal--complete-input)
                               :type (if (memq stage '(unrelated repeated))
                                         'user-error 'args-out-of-range))))
                 (when (eq stage 'repeated)
                   (should (string-match-p "Press Tab to retry" (error-message-string problem))))
                 (should
                  (string-suffix-p
                   (pcase stage
                     ('protected "Waiting for protected input to finish")
                     ('repeated "Line mode. Output moved the input again. Press Tab to retry")
                     (_ "Line mode. Tab completion failed"))
                   (emacsvox-terminal--explain-view))))
               (should (= calls (if (eq stage 'repeated) 2 1)))))
           '(:sent "")))))

(ert-deftest emacsvox-eat-shared-process-exits ()
  "Check the real EAT sentinel, including reuse of the same buffer."
  (skip-unless (and (executable-find "sh") (executable-find "stty")))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local eat-enable-shell-prompt-annotation nil eat-enable-auto-line-mode nil)
      (emacsvox-terminal-test--check-exits
       (lambda (script)
         (eat-exec (current-buffer) "EAT-final" (executable-find "sh") nil (list "-c" script))
         (get-buffer-process (current-buffer)))))))

(ert-deftest emacsvox-eat-adapter-independent-of-eat-process ()
  "A second adapter can report a wrapped prompt and send a key once."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "lab\n$ ")
      (let ((eat-terminal nil)
            (adapter
             (list :name "Test" :owns-buffer #'always :live #'always
                   :capabilities '(:cursor-visibility reported :alternate-screen reported
                                   :redraw completed :protected-input explicit)
                   :cursor #'point :cursor-end #'identity :following #'always :alternate #'ignore
                   :wrap (lambda (newline _width) (= newline 4))
                   :capture (lambda ()
                              (emacsvox-terminal--snapshot
                               1 (point-max) (point) '(1 . 2) '(3 . 2)
                               'box nil nil nil))))
            (sent 0))
        (emacsvox-terminal--setup adapter)
        (should (emacsvox-terminal--following-live-p))
        (should (equal '("lab" "$ ")
                       (plist-get (emacsvox-terminal--capture-view) :rows)))
        (should (equal '("lab$ ")
                       (emacsvox-terminal--visible-output 1 (point-max) 32)))
        (should (eq 'delivered
                    (emacsvox-terminal--deliver-input
                     1 'up (lambda () (cl-incf sent) 'delivered))))
        (should (= 1 sent))
        (should (eq 'up (plist-get emacsvox-terminal--recent-navigation-intent
                                   :direction)))))))

(ert-deftest emacsvox-eat-no-implicit-terminal ()
  "An unregistered buffer cannot observe an incidental EAT object."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (major-mode 'eat-mode))
      (unwind-protect
          (progn
            (should-not (emacsvox-terminal--attached-p))
            (should-not (emacsvox-terminal--buffer-p))
            (should-not (emacsvox-terminal--live-p))
            (should-not (emacsvox-terminal--cursor))
            (should-not (emacsvox-terminal--alternate-p))
            (should-not (emacsvox-terminal--capture-screen))
            (should (equal "Terminal" (emacsvox-terminal--name)))
            (should (= 1 (emacsvox-terminal--rendered-cursor-end 1)))
            (should-error (emacsvox-terminal--setup '(:name "Incomplete" :cursor point)))
            (should-not (emacsvox-terminal--attached-p))
            (should-not (local-variable-p 'emacsvox-terminal--generation)))
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-attach-after-mode ()
  "A pre-existing terminal supports immediate review without replaying output."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((eat-mode-hook nil)) (eat-mode))
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (unwind-protect
          (let (spoken)
            (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                       (lambda (text &rest _) (push text spoken))))
              (eat-semi-char-mode)
              (eat-term-resize eat-terminal 40 8)
              (let ((eat-update-hook nil))
                (emacsvox-eat-test--deliver-queued-output "older output\r\nhost$ "))
              (should-not (emacsvox-terminal--attached-p))
              (emacsvox-eat--attach-existing)
              (should (emacsvox-terminal--attached-p emacsvox-eat--adapter))
              (should (equal "EAT" (emacsvox-terminal--name)))
              (should (equal '("older output" "host$ ")
                             (plist-get emacsvox-terminal--screen-snapshot :rows)))
              (let ((generation emacsvox-terminal--generation))
                (emacsvox-eat--attach-existing)
                (should (= generation emacsvox-terminal--generation)))
              (should-not spoken)
              (emacsvox-eat-test--deliver-queued-output "\r\nfresh output\r\n")
              (should (equal '("fresh output") spoken))))
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-attached-eshell-releases-control ()
  "Only an active embedded EAT terminal takes over Eshell review."
  (with-temp-buffer
    (let ((major-mode 'eshell-mode)
          (eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (emacsvox-eat--attach-existing)
            (should (emacsvox-terminal--buffer-p))
            (should (emacsvox-terminal--live-p)))
        (eat-term-delete eat-terminal))
      (should-not (emacsvox-terminal--buffer-p))
      (should-not (emacsvox-terminal--live-p))
      (should-not (emacsvox-terminal--cursor))
      (should-not (emacsvox-terminal--alternate-p))
      (should-not (emacsvox-terminal--call :paste-bounds)))))

(ert-deftest emacsvox-eat-installation-warning ()
  "Only changes to a managed package produce a warning, once per session."
  (let* ((root (make-temp-file "eat-elpa-" t))
         (directory (expand-file-name "eat-0.9.4" root))
         (source (expand-file-name "eat.el" directory))
         (compiled (expand-file-name "eat.elc" directory))
         (record (expand-file-name ".emacsvox-eat.json" root)))
    (unwind-protect
        (cl-labels
            ((put-file (path text)
               (with-temp-file path (insert text)))
             (warnings (library)
               (let ((emacsvox-eat--installation-checked nil)
                     (original (symbol-function 'symbol-file)) messages notices)
                 (cl-letf (((symbol-function 'symbol-file)
                            (lambda (symbol &optional type)
                              (if (eq symbol 'eat-term-process-output) library
                                (funcall original symbol type))))
                           ((symbol-function 'message)
                            (lambda (&rest args)
                              (should-not emacsvox-speak-messages)
                              (push (apply #'format args) messages)))
                           ((symbol-function 'emacsvox-aural-submit-notification)
                            (lambda (text &rest _) (push text notices))))
                   (let ((noninteractive nil)
                         (emacsvox-speak-messages t))
                     (dotimes (_ 2) (emacsvox-eat--check-installation))))
                 (should (equal notices messages))
                 messages)))
          (make-directory directory)
          (put-file source "source")
          (put-file compiled "code")
          (should-not (warnings compiled))
          (put-file record (json-serialize
                            `((schema . 1) (source . ,(secure-hash 'sha256 "source"))
                              (compiled . ,(secure-hash 'sha256 "code")))))
          (should-not (warnings compiled))
          (should-not (warnings source))
          (put-file compiled "new byte-code")
          (let ((spoken (warnings compiled)))
            (should (= 1 (length spoken)))
            (should (string-match-p "make eat-patches-check" (car spoken))))
          (put-file compiled "code")
          (delete-file source)
          (should (= 1 (length (warnings compiled))))
          (put-file source "updated")
          (should (= 1 (length (warnings source))))
          (should (= 1 (length (warnings (expand-file-name "eat-0.10/eat.el" root)))))
          (should-not (warnings (expand-file-name "other/eat-0.9.4/eat.el" root)))
          (should-not (warnings (expand-file-name "source-tree/eat.el" root)))
          (should-not (warnings nil))
          (put-file record "{")
          (should (= 1 (length (warnings compiled)))))
      (delete-directory root t))))

(ert-deftest emacsvox-eat-readers-without-terminal-or-speech ()
  "Run the display examples in an isolated Emacs without any adapter."
  (with-temp-buffer
    (let ((status
           (emacsvox-terminal-test--isolated
            "emacsvox-terminal-reader-tests" "--eval"
            (prin1-to-string
             '(dolist (feature '(eat emacsvox-eat emacsvox-terminal-capture emacsvox-terminal-presentation
                                     emacsvox-terminal-clock emacsvox-terminal-editor emacsvox-eat-input
                                     emacsvox-eat-hooks emacsvox-terminal-review emacsvox-keymap
                                     emacsvox-preamble emacsvox-aural-schemes tts-speak))
                (when (featurep feature) (error "Display readers loaded %s" feature))))
            "-f" "ert-run-tests-batch-and-exit")))
      (unless (eq status 0) (ert-fail (buffer-string))))))

(ert-deftest emacsvox-eat-observers-compiled-before-eat-installation ()
  "A build without optional EAT must still attach to a later terminal."
  (let* ((directory (make-temp-file "eat-compile-" t))
         (source (expand-file-name "emacsvox-eat-hooks.el" directory))
         (lisp (file-name-directory (locate-library "emacsvox-preamble")))
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (with-temp-buffer
          (copy-file (expand-file-name "terminal/adapters/eat/emacsvox-eat-hooks.el" lisp) source)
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
         (emacsvox-terminal--facts 'command-interaction 'operation-started)
         'state-change)
        (cons
         (emacsvox-terminal--facts 'command-interaction 'operation-completed)
         'state-change)
        (cons
         (emacsvox-terminal--facts 'command-interaction 'operation-failed)
         'notification)
        (cons
         (emacsvox-terminal--facts 'command-interaction 'state-changed)
         'state-change)
        (cons
         (emacsvox-terminal--facts
          'command-input 'object-changed nil
          '(:command-input-origin copied))
         'edit)
        (cons
         (emacsvox-terminal--facts
          'command-input 'focus-entered 'command-navigation
          '(:command-input-origin current))
         'navigation)
        (cons
         (append
          (emacsvox-terminal--facts
           'command-input 'object-changed nil
           '(:command-input-origin current))
          '(:edit-operation deletion))
         'edit)
        (cons
         (emacsvox-terminal--facts 'command-interaction 'object-changed)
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
    (emacsvox-eat-test--review-source)
    (let (submissions)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (should (emacsvox-eat-toggle-background-monitoring))
        (should emacsvox-eat-monitor-background-output)
        (setq emacsvox-terminal--unread-output-count 4
              emacsvox-terminal--background-output-pending-p t)
        (should-not (emacsvox-eat-toggle-background-monitoring -1)))
      (should-not emacsvox-eat-monitor-background-output)
      (should (= emacsvox-terminal--unread-output-count 0))
      (should-not emacsvox-terminal--background-output-pending-p)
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
       (memq #'emacsvox-terminal--window-selection-changed
             window-selection-change-functions)))))

(ert-deftest emacsvox-eat-background-update-is-silent ()
  "An EAT resize while another buffer is selected produces no speech."
  (with-temp-buffer
    (insert "shell-prompt$ ")
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal 'terminal)
          (emacsvox-terminal--completion-snapshot '(1 . "~/sr"))
          (emacsvox-terminal--deletion-intent
           '(:generation 0 :serial 1 :transported t))
          (emacsvox-terminal--deletion-timer (run-at-time 60 nil #'ignore))
          events)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-terminal--observe-screen) #'ignore)
                ((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) (point-marker)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push (list 'speak text) events)))
                ((symbol-function 'emacsvox-speak-line)
                 (lambda () (push '(line) events)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (char) (push (list 'char char) events))))
        (emacsvox-eat-update-hook))
      (should-not emacsvox-terminal--completion-snapshot)
      (should-not emacsvox-terminal--deletion-intent)
      (should-not emacsvox-terminal--deletion-timer)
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
    (should (emacsvox-terminal--background-output-change-p old text))
    (should-not (emacsvox-terminal--background-output-change-p old old))
    (should-not (emacsvox-terminal--background-output-change-p old cursor))
    (should-not (emacsvox-terminal--background-output-change-p old style))
    (should-not (emacsvox-terminal--background-output-change-p old resized))
    (should-not (emacsvox-terminal--background-output-change-p old generation))))

(ert-deftest emacsvox-eat-background-monitor-coalesces-counts-and-cues ()
  "Monitored chunks form unread bursts with rate-limited content-free cues."
  (with-temp-buffer
    (let ((emacsvox-eat-monitor-background-output t)
          (emacsvox-terminal--generation 3)
          (now 10.0)
          minibuffer-active-p callbacks icons)
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                ((symbol-function 'run-at-time)
                 (lambda (_delay _repeat function &rest args)
                   (push (cons function args) callbacks)))
                ((symbol-function 'emacsvox-terminal--selected-buffer-p) #'ignore)
                ((symbol-function 'active-minibuffer-window) (lambda () minibuffer-active-p))
                ((symbol-function 'emacsvox-icon) (lambda (icon) (push icon icons))))
        (cl-flet ((change ()
                    (emacsvox-terminal--monitor-background-output
                     'attention #'emacsvox-terminal--present-background-output))
                  (fire (callback) (apply (car callback) (cdr callback))))
          (change)
          (change)
          (fire (cadr callbacks))
          (should (= emacsvox-terminal--unread-output-count 0))
          (fire (car callbacks))
          (should (= emacsvox-terminal--unread-output-count 1))
          (should (equal icons '(more)))
          (setq now 11.0)
          (change)
          (fire (car callbacks))
          (should (= emacsvox-terminal--unread-output-count 2))
          (should (= (length icons) 1))
          (setq now 16.0 minibuffer-active-p t)
          (change)
          (fire (car callbacks))
          (should (= emacsvox-terminal--unread-output-count 3))
          (should (= (length icons) 1))
          (setq now 16.1 minibuffer-active-p nil)
          (change)
          (fire (car callbacks))))
      (should (= emacsvox-terminal--unread-output-count 4))
      (should (equal icons '(more more))))))

(ert-deftest emacsvox-eat-background-monitor-reports-count-only-on-return ()
  "Selecting a monitored terminal acknowledges count without name or content."
  (with-temp-buffer
    (rename-buffer "router-secret-host" t)
    (let ((emacsvox-eat-monitor-background-output t)
          (emacsvox-terminal--unread-output-count 2)
          (emacsvox-terminal--background-output-pending-p t)
          (emacsvox-terminal--background-output-timer 'background-test-timer)
          submission)
      (cl-letf (((symbol-function 'window-live-p) (lambda (_) t))
                ((symbol-function 'selected-window)
                 (lambda () 'selected-test-window))
                ((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-terminal--window-selection-changed 'selected-test-window))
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
      (should (= emacsvox-terminal--unread-output-count 0))
      (should-not emacsvox-terminal--background-output-pending-p)
      (should-not emacsvox-terminal--background-output-timer))))

(ert-deftest emacsvox-eat-real-background-monitor-never-speaks-output ()
  "A real background EAT update cues once and reports only its burst count."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (emacsvox-eat-monitor-background-output t)
          selected-p
          pending-timer
          icons
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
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
            (setq pending-timer emacsvox-terminal--background-output-timer)
            (apply (timer--function pending-timer) (timer--args pending-timer))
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
        (emacsvox-terminal--clear-background-monitor-state)
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-empty-terminal-update-is-safe ()
  "An empty EAT terminal update is quiet and does not signal."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          events)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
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
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (ems--interactive-fn-name 'eat-reset)
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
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
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          events)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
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
    (let* ((eat-terminal (emacsvox-eat-test--make-terminal))
           (now 10.0)
           (original-calls 0)
           (original
            (lambda (terminal)
              (should (eq terminal eat-terminal))
              (setq original-calls (1+ original-calls))))
           (emacsvox-terminal--completion-snapshot '(:pending t))
           (emacsvox-terminal--recent-input '(0 ?x 9999999999.0))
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
                      ((symbol-function 'emacsvox-terminal--selected-buffer-p)
                       (lambda () t))
                      ((symbol-function 'emacsvox-terminal--following-live-p)
                       (lambda () t))
                      ((symbol-function 'emacsvox-terminal--submit)
                       (lambda (&rest _)
                         (ert-fail "Terminal bell submitted literal speech")))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest arguments)
                         (push arguments submissions))))
              (eat-term-process-output eat-terminal "\a\a")
              (should (= original-calls 2))
              (should (= (length submissions) 1))
              (should-not emacsvox-terminal--recent-input)
              (should emacsvox-terminal--completion-snapshot)
              (setq now 10.6)
              (eat-term-process-output eat-terminal "\a")
              (should (= original-calls 3))
              (should (= (length submissions) 2))
              (setq now 11.2
                    emacsvox-terminal--secure-input-active-p t)
              (eat-term-process-output eat-terminal "\a")
              (should (= original-calls 4))
              (should (= (length submissions) 2)))
            (should
             (equal
              (car submissions)
              '(:facts (:role command-interaction
                 :command-interaction-kind shell
                 :events (command-terminal-bell))
                :module terminal :occasion notification))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-bell-speech-is-opt-in ()
  "Current and saved module rules each give a bell one spoken label."
  (dolist (module '(nil eat terminal comint))
    (with-temp-buffer
      (let* ((spoken (memq module '(eat terminal)))
             (eat-terminal (emacsvox-eat-test--make-terminal))
             (emacsvox-aural-active-scheme 'default)
             (emacsvox-aural-enabled-feature-fragments nil)
             (emacsvox-aural-user-rules nil)
             (emacsvox-aural-buffer-rules nil)
             (emacsvox-aural-session-rules
              (when module
                `((:id eat-spoken-bell
                   :match (:module ,module :role command-interaction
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
                  (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                    (lambda () t))
                   ((symbol-function 'emacsvox-terminal--following-live-p)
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
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          original-called
          submissions)
      (unwind-protect
          (progn
            (setf
             (eat-term-parameter eat-terminal 'ring-bell-function)
             (lambda (_) (setq original-called t)))
            (emacsvox-eat--install-bell-observer)
            (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                       (lambda () nil))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest event) (push event submissions))))
              (eat-term-process-output eat-terminal "\a"))
            (should original-called)
            (should-not submissions)
            (should emacsvox-terminal--last-bell-at)
            (should-not emacsvox-terminal--last-bell-spoken-at))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-alternate-screen-transitions-are-semantic ()
  "Application-screen entry and exit are distinct singular state changes."
  (with-temp-buffer
    (let ((emacsvox-terminal--completion-snapshot '(:generation 0))
          (emacsvox-terminal--last-completion-output '(:rows ("stale")))
          (emacsvox-terminal--last-status-text "Progress 40%")
          submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-compatibility-icon)
                 (lambda (icon) (list 'icon icon)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (setq submissions
                         (append submissions (list (list content arguments))))))
                ((symbol-function 'emacsvox-terminal--present-output-rows)
                 (lambda (&rest _)
                   (ert-fail "alternate-screen repaint reached output speech"))))
        (emacsvox-terminal--screen-quiesced
         '(:alternate-screen-changed t
           :alternate-screen-transitions (t nil)
           :text-changed t)
         '(:alternate-screen nil)))
      (should-not emacsvox-terminal--completion-snapshot)
      (should-not emacsvox-terminal--last-completion-output)
      (should-not emacsvox-terminal--last-status-text)
      (should
       (equal
        submissions
        '(("Terminal application screen entered"
           (:facts
            (:role command-interaction
             :command-interaction-kind shell
             :events (operation-started))
            :module terminal
            :occasion state-change
            :compatibility-actions ((icon open-object))))
          ("Terminal application screen exited"
           (:facts
            (:role command-interaction
             :command-interaction-kind shell
             :events (operation-completed))
            :module terminal
            :occasion state-change
            :compatibility-actions ((icon close-object))))))))))

(ert-deftest emacsvox-eat-real-alternate-screen-repaint-is-one-boundary ()
  "A real entry, repaint, and resize produce one application boundary."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          submissions
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-compatibility-icon)
                     (lambda (icon) (list 'icon icon)))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 20 4)
            (eat-term-process-output eat-terminal "Main")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (setq emacsvox-terminal--completion-snapshot '(:generation 0)
                  emacsvox-terminal--deletion-intent
                  '(:generation 0 :serial 1 :transported t
                    :deadline 9999999999.0)
                  emacsvox-terminal--deletion-timer
                  (run-at-time 60 nil #'ignore)
                  emacsvox-terminal--last-completion-output '(:rows ("stale"))
                  emacsvox-terminal--last-status-text "Progress 40%")

            (eat-term-process-output eat-terminal "\e[?1049hAlt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (eat-term-process-output eat-terminal "\rALT")
            (eat-term-resize eat-terminal 30 5)
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should (equal emacsvox-terminal--pending-alternate-screen-transitions
                           '(t)))
            (should-not emacsvox-terminal--completion-snapshot)
            (should-not emacsvox-terminal--deletion-intent)
            (should-not emacsvox-terminal--deletion-timer)
            (should-not emacsvox-terminal--last-completion-output)
            (should-not emacsvox-terminal--last-status-text)
            (setq pending-timer emacsvox-terminal--quiescence-timer)
            (emacsvox-terminal--finish-quiescence
             (current-buffer) emacsvox-terminal--generation
             emacsvox-terminal--update-serial)
            (should
             (equal (mapcar #'car (nreverse submissions))
                    '("Terminal application screen entered"))))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-rapid-alternate-screen-round-trip-keeps-boundaries ()
  "Entry and exit before quiescence are retained even if text is restored."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          submissions
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest _)
                       (push content submissions))))
            (eat-term-process-output eat-terminal "Main")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (eat-term-process-output eat-terminal "\e[?1049hAlt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (eat-term-process-output eat-terminal "\e[?1049l")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should
             (equal emacsvox-terminal--pending-alternate-screen-transitions
                    '(nil t)))
            (should (timerp emacsvox-terminal--quiescence-timer))
            (setq pending-timer emacsvox-terminal--quiescence-timer)
            (emacsvox-terminal--finish-quiescence
             (current-buffer) emacsvox-terminal--generation
             emacsvox-terminal--update-serial)
            (should
             (equal (nreverse submissions)
                    '("Terminal application screen entered"
                      "Terminal application screen exited"))))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-terminal--cancel-quiescence)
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
            (cl-letf (((symbol-function 'emacsvox-terminal--submit)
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
                (should emacsvox-terminal--last-completion-output)
                (should emacsvox-terminal--last-status-text)
                (away "\e[?1049hChoice A\r\nChoice B\e[H")
                (emacsvox-eat-speak-completion-output)
                (emacsvox-eat-speak-retained-status)
                (should (equal speech '("No terminal status is retained"
                                        "No terminal completion output is retained")))
                (dolist (update '("\e[H" "\e[?1049l"))
                  (eat-self-input 1 'down)
                  (emacsvox-eat-test--deliver-queued-output "\e[B")
                  (should emacsvox-terminal--last-likely-focus)
                  (away "\e]0;Update\a")
                  (should emacsvox-terminal--last-likely-focus)
                  (away update)
                  (emacsvox-eat-speak-likely-focus)
                  (should (equal speech '("No likely terminal focus is retained"))))
                (should-not emacsvox-terminal--last-changed-screen)))
          (emacsvox-terminal--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-alternate-screen-focus-loss-discards-delivery ()
  "An application boundary that loses selection stays private."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 3)
          (emacsvox-terminal--update-serial 7)
          (emacsvox-terminal--quiescence-timer t)
          (emacsvox-terminal--pending-screen-diff
           '(:alternate-screen-changed t :text-changed t))
          (emacsvox-terminal--pending-alternate-screen-transitions '(t))
          (emacsvox-terminal--screen-snapshot '(:alternate-screen t))
          submissions)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-terminal--finish-quiescence
         (current-buffer) emacsvox-terminal--generation
         emacsvox-terminal--update-serial))
      (should-not submissions)
      (should-not emacsvox-terminal--pending-alternate-screen-transitions)
      (should-not emacsvox-terminal--quiescence-timer))))

(ert-deftest emacsvox-eat-process-generations-clear-transient-state ()
  "Process start and matching exit invalidate asynchronous EAT state."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 7)
          (emacsvox-terminal--secure-input-active-p t)
          (emacsvox-terminal--process-subject "Previous command")
          (emacsvox-terminal--completion-snapshot '(12 . "stale"))
          (emacsvox-terminal--completion-timer
           (run-at-time 60 nil #'ignore))
          (emacsvox-terminal--deletion-intent
           '(:generation 7 :serial 2 :transported t
             :screen (:text "stale deletion")))
          (emacsvox-terminal--deletion-timer
           (run-at-time 60 nil #'ignore))
          (emacsvox-terminal--screen-snapshot '(:generation 7 :text "stale"))
          (emacsvox-terminal--pending-screen-baseline
           '(:generation 7 :text "older"))
          (emacsvox-terminal--pending-screen-diff '(:changes (text)))
          (emacsvox-terminal--pending-alternate-screen-transitions '(t))
          (emacsvox-terminal--pending-follow-live-p t)
          (emacsvox-terminal--pending-user-input-p t)
          (emacsvox-terminal--recent-navigation-intent
           '(:generation 7 :direction down :deadline 9999999999.0))
          (emacsvox-terminal--pending-navigation-intent
           '(:generation 7 :direction down :deadline 9999999999.0))
          (emacsvox-terminal--quiescence-started-at 10.0)
          (emacsvox-terminal--last-status-text "Progress 40%")
          (emacsvox-terminal--last-status-spoken-at 20.0)
          (emacsvox-terminal--last-completion-output
           '(:rows ("stale candidate")))
          (emacsvox-terminal--last-likely-focus
           '(:kind highlight :text "stale focus"))
          (emacsvox-terminal--last-focus-presentation-identity
           '(highlight 7 1 0 selected "stale focus"))
          (emacsvox-terminal--last-bell-at 19.0)
          (emacsvox-terminal--last-bell-spoken-at 18.0)
          (emacsvox-terminal--last-metadata-change
           '(:title "stale title" :cwd "/stale/"))
          (emacsvox-terminal--last-metadata-spoken-at 17.0)
          (emacsvox-terminal--background-output-pending-p t)
          (emacsvox-terminal--background-output-timer
           (run-at-time 60 nil #'ignore))
          (emacsvox-terminal--unread-output-count 6)
          (emacsvox-terminal--last-background-cue-at 16.0)
          (emacsvox-terminal--quiescence-timer
           (run-at-time 60 nil #'ignore))
          process-a process-b)
      (setq process-a (make-symbol "process-a")
            process-b (make-symbol "process-b"))
      (emacsvox-eat--process-started process-a)
      (should (= emacsvox-terminal--generation 8))
      (should (eq emacsvox-terminal--active-process process-a))
      (should-not emacsvox-terminal--secure-input-active-p)
      (should-not emacsvox-terminal--process-subject)
      (should-not emacsvox-terminal--completion-snapshot)
      (should-not emacsvox-terminal--completion-timer)
      (should-not emacsvox-terminal--deletion-intent)
      (should-not emacsvox-terminal--deletion-timer)
      (should-not emacsvox-terminal--screen-snapshot)
      (should-not emacsvox-terminal--pending-screen-baseline)
      (should-not emacsvox-terminal--pending-screen-diff)
      (should-not emacsvox-terminal--pending-alternate-screen-transitions)
      (should-not emacsvox-terminal--pending-follow-live-p)
      (should-not emacsvox-terminal--pending-user-input-p)
      (should-not emacsvox-terminal--recent-navigation-intent)
      (should-not emacsvox-terminal--pending-navigation-intent)
      (should-not emacsvox-terminal--quiescence-started-at)
      (should-not emacsvox-terminal--quiescence-timer)
      (should-not emacsvox-terminal--last-status-text)
      (should (= emacsvox-terminal--last-status-spoken-at 0.0))
      (should-not emacsvox-terminal--last-completion-output)
      (should-not emacsvox-terminal--last-likely-focus)
      (should-not emacsvox-terminal--last-focus-presentation-identity)
      (should-not emacsvox-terminal--last-bell-at)
      (should-not emacsvox-terminal--last-bell-spoken-at)
      (should-not emacsvox-terminal--last-metadata-change)
      (should-not emacsvox-terminal--last-metadata-spoken-at)
      (should-not emacsvox-terminal--background-output-pending-p)
      (should-not emacsvox-terminal--background-output-timer)
      (should (= emacsvox-terminal--unread-output-count 0))
      (should-not emacsvox-terminal--last-background-cue-at)
      (setq emacsvox-terminal--completion-snapshot '(13 . "pending"))
      (emacsvox-eat--process-exited process-b)
      (should (= emacsvox-terminal--generation 8))
      (should emacsvox-terminal--completion-snapshot)
      (emacsvox-eat--process-exited process-a)
      (should (= emacsvox-terminal--generation 9))
      (should-not emacsvox-terminal--active-process)
      (should-not emacsvox-terminal--completion-snapshot)
      (setq emacsvox-terminal--completion-snapshot '(14 . "new"))
      (emacsvox-eat--process-exited process-a)
      (should (= emacsvox-terminal--generation 9))
      (should emacsvox-terminal--completion-snapshot))))

(ert-deftest emacsvox-eat-process-lifecycle-is-semantic-and-singular ()
  "Selected process exit and restart use singular native lifecycle events."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 0)
          submissions
          process-a process-b)
      (setq process-a (make-symbol "process-a")
            process-b (make-symbol "process-b"))
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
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
            :module terminal
            :occasion notification
            :compatibility-actions ((icon close-object))))
          ("Terminal process restarted"
           (:facts
            (:role command-interaction
             :command-interaction-kind shell
             :events (operation-started))
            :module terminal
            :occasion state-change
            :compatibility-actions ((icon open-object))))))))))

(ert-deftest emacsvox-eat-process-start-seeds-the-first-public-screen ()
  "A normal EAT process makes its first rendered output comparable."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (process (make-symbol "seeded-process"))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 24 4)
            (emacsvox-eat--process-started process)
            (should
             (equal (plist-get emacsvox-terminal--screen-snapshot :rows)
                    '("")))
            (emacsvox-eat-test--deliver-screen eat-terminal "first\r\n")
            (should (equal (mapcar #'car submissions) '("first"))))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-process-exit-flushes-live-output-before-lifecycle ()
  "Selected live-follow output survives EAT's short process exit boundary."
  (with-temp-buffer
    (let* ((process (make-symbol "short-process"))
           (emacsvox-terminal--generation 3)
           (emacsvox-terminal--active-process process)
           (emacsvox-terminal--update-serial 7)
           (emacsvox-terminal--quiescence-timer t)
           (emacsvox-terminal--pending-follow-live-p t)
           (emacsvox-terminal--pending-automatic-p t)
           (emacsvox-terminal--pending-screen-baseline
            '(:generation 3 :rows ("") :text ""))
           (emacsvox-terminal--pending-screen-diff
            '(:text-changed t :size-changed nil
              :alternate-screen-changed nil
              :old-rows ("") :new-rows ("final output" "")
              :row-change
              (:start 0 :old-end 0 :new-end 1
               :old-rows nil :new-rows ("final output"))))
           (emacsvox-terminal--screen-snapshot
            '(:generation 3 :cursor-row 1 :alternate-screen nil))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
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
      (should (= emacsvox-terminal--generation 4))
      (should-not emacsvox-terminal--quiescence-timer)
      (should-not emacsvox-terminal--pending-screen-diff))))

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
              (cl-letf (((symbol-function 'emacsvox-terminal--submit)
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
                  (should-not emacsvox-terminal--quiescence-timer))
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
           (emacsvox-terminal--generation 2)
           (emacsvox-terminal--active-process process)
           (emacsvox-terminal--update-serial 4)
           (emacsvox-terminal--quiescence-timer t)
           (emacsvox-terminal--pending-follow-live-p nil)
           (emacsvox-terminal--pending-screen-diff '(:text-changed t))
           (emacsvox-terminal--screen-snapshot '(:cursor-row 1))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'process-status) (lambda (_) 'exit))
                ((symbol-function 'process-exit-status) (lambda (_) 0))
                ((symbol-function 'emacsvox-terminal--screen-quiesced)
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
           (emacsvox-terminal--generation 2)
           (emacsvox-terminal--active-process process)
           (emacsvox-terminal--update-serial 4)
           (emacsvox-terminal--quiescence-timer t)
           (emacsvox-terminal--pending-follow-live-p t)
           (emacsvox-terminal--pending-screen-diff '(:text-changed t))
           presented)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-terminal--screen-quiesced)
                 (lambda (&rest _) (setq presented t)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (setq presented t))))
        (emacsvox-eat--process-exited process))
      (should-not presented)
      (should (= emacsvox-terminal--generation 3))
      (should-not emacsvox-terminal--quiescence-timer))))

(ert-deftest emacsvox-eat-eshell-visual-lifecycle-is-distinct ()
  "A normal EAT buffer linked to Eshell identifies its visual-command boundary."
  (let ((parent (generate-new-buffer " *emacsvox-eat-visual-parent*")))
    (unwind-protect
        (with-temp-buffer
          (let* ((process (make-symbol "visual-process"))
                 submissions)
            ;; EAT marks the parent buffer locally in the visual terminal.
            (setq-local eshell-parent-buffer parent)
            (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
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
            (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                       (lambda () t))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (content &rest arguments)
                         (push (list content arguments) submissions))))
              (emacsvox-eat--eshell-process-started)
              (should (= emacsvox-terminal--generation 1))
              (should (eq emacsvox-terminal--active-process process))
              (should emacsvox-eat--eshell-output-owned-p)
              (should emacsvox-terminal--screen-snapshot)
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
            (should (= emacsvox-terminal--generation 2))
            (should-not emacsvox-terminal--active-process)
            (should emacsvox-eat--eshell-output-owned-p)
            (should-not emacsvox-terminal--screen-snapshot)
            (should
             (equal (mapcar #'car submissions)
                    '("Terminal process exited")))
            (emacsvox-eat--eshell-prompt-ready)
            (should-not emacsvox-eat--eshell-output-owned-p))
        (when (and process (process-live-p process))
          (delete-process process))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-eshell-update-speaks-one-rendered-output-transaction ()
  "The shared hook presents EAT-rendered Eshell output once and ignores resize."
  (with-temp-buffer
    (setq major-mode 'eshell-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 30 5)
            (emacsvox-eat--setup-buffer-state)
            (should (emacsvox-terminal--buffer-p))
            (setq emacsvox-terminal--screen-snapshot
                  (emacsvox-terminal--capture-screen))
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
        (emacsvox-terminal--cancel-quiescence)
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
            (should (= emacsvox-terminal--generation 2))
            (should-not emacsvox-eat--eshell-output-owned-p)
            (should-not emacsvox-terminal--active-process)))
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
        (emacsvox-terminal--quiescence-delay 5.0)
        (emacsvox-terminal--quiescence-maximum-delay 5.0)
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
              (should (= emacsvox-terminal--generation 2))
              (should-not emacsvox-terminal--quiescence-timer)
              (should-not emacsvox-terminal--pending-screen-diff))))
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
            (setq emacsvox-terminal--screen-snapshot
                  (emacsvox-terminal--capture-screen))
            (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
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
              "private" (plist-get emacsvox-terminal--screen-snapshot :text)))
            (should-not emacsvox-terminal--quiescence-timer))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-background-lifecycle-is-private-by-default ()
  "Background process lifecycle advances state without disclosing content."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 0)
          submissions
          (process (make-symbol "background-process")))
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-eat--process-started process)
        (emacsvox-eat--process-exited process))
      (should (= emacsvox-terminal--generation 2))
      (should-not emacsvox-terminal--active-process)
      (should-not submissions))))

(ert-deftest emacsvox-eat-signalled-process-uses-warning-lifecycle ()
  "A signalled terminal process is distinct from a normal exit."
  (with-temp-buffer
    (let* ((process (make-symbol "signalled-process"))
           (emacsvox-terminal--generation 1)
           (emacsvox-terminal--active-process process)
           submission)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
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
           :module terminal
           :occasion notification
           :compatibility-actions ((icon warn-user)))))))))

(provide 'emacsvox-eat-adapter-tests)
;;; emacsvox-eat-adapter-tests.el ends here
