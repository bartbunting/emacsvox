;;; emacsvox-terminal-pty.el --- Real shell and pane timing  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Use make terminal-shell-test.  Exercise real key bindings, terminal
;; processes and timers.  Only the speech and audio destinations are silent.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-keymap)
(require 'emacsvox-speak)

(defvar emacsvox-terminal-pty--events nil
  "Requests from the current test terminal, latest first.")

(defvar emacsvox-terminal-pty--caption nil
  "Status row as it appeared when a window change was announced.")

(defun emacsvox-terminal-pty--await (what ready)
  "Allow the display and timers to advance until READY confirms WHAT."
  (let ((limit (+ (float-time) 5)))
    (while (and (not (funcall ready)) (< (float-time) limit))
      (accept-process-output nil 0.02)
      (redisplay t))
    (unless (funcall ready)
      (ert-fail (list 'timeout what (frame-focus-state)
                      emacsvox-terminal-pty--events
                      (ignore-errors (emacsvox-terminal--explain-view))
                      (plist-get (emacsvox-terminal--retained-display) :rows))))))

(defun emacsvox-terminal-pty--prepare (terminal)
  "Load only TERMINAL and give the test frame real X focus."
  (pcase-exhaustive terminal
    ("eat" (require 'eat) (require 'emacsvox-eat))
    ("eterm" (require 'term) (require 'emacsvox-eterm))
    ("ghostel" (require 'ghostel) (require 'emacsvox-ghostel)))
  (make-frame-visible)
  (redisplay t)
  (should (zerop (call-process
                  "python3" nil nil nil
                  (expand-file-name "test/terminal/adapters/eat/eat-focus-window.py"
                                    emacsvox-terminal-test--root)
                  (frame-parameter nil 'outer-window-id))))
  (let ((deadline (+ (float-time) 3)))
    (while (and (not (frame-focus-state)) (< (float-time) deadline))
      (sit-for 0.02))
    (should (frame-focus-state))))

(defun emacsvox-terminal-pty--open ()
  "Start the controlled interactive Bash in the selected terminal."
  (let ((args (list "--noprofile" "--rcfile" (expand-file-name "~/shell.bash") "-i")))
    (pcase-exhaustive (getenv "EMACSVOX_TEST_TERMINAL")
      ("eat"
       (eat-mode)
       (eat-exec (current-buffer) "controlled shell" "/bin/bash" nil args)
       (eat-semi-char-mode)
       (eat-term-parameter eat-terminal 'eat--process))
      ("eterm"
       (term-mode)
       (term-exec (current-buffer) "controlled shell" "/bin/bash" nil args)
       (term-char-mode)
       (get-buffer-process (current-buffer)))
      ("ghostel"
       (ghostel-exec (current-buffer) "/bin/bash" args)
       ghostel--process))))

(defun emacsvox-terminal-pty--keys (keys)
  "Use Term's escape prefix for Emacs commands in character mode."
  (execute-kbd-macro
   (kbd (if (and (derived-mode-p 'term-mode) (term-in-char-mode)
                 (or (string-prefix-p "M-x " keys) (string-prefix-p "C-u " keys)))
            (concat "C-c " keys)
          keys))))

(defun emacsvox-terminal-pty--hear (text)
  "Wait for a request for TEXT."
  (emacsvox-terminal-pty--await
   text (lambda () (cl-find text emacsvox-terminal-pty--events :key #'cadr :test #'equal))))

(defun emacsvox-terminal-pty--type (text)
  "Type TEXT and wait until the terminal has echoed the edit."
  (execute-kbd-macro text)
  (emacsvox-terminal-pty--await
   text (lambda ()
          (and (string-match-p text (plist-get emacsvox-terminal--screen-snapshot :text))
               (not emacsvox-terminal--quiescence-timer)))))

(defun emacsvox-terminal-pty--command (text)
  "Submit TEXT after the terminal has echoed the edit."
  (emacsvox-terminal-pty--type text)
  (execute-kbd-macro (kbd "RET")))

(defun emacsvox-terminal-pty--signal (name)
  "Release the shell waiting at NAME."
  (write-region "" nil (expand-file-name name (getenv "RUN")) nil 'silent))

(defun emacsvox-terminal-pty--run (layout scene)
  "Run SCENE in LAYOUT with a fresh shell and private sockets."
  (let* ((process-environment (copy-sequence process-environment))
         (dir (make-temp-file (expand-file-name "run." (getenv "EMACSVOX_TEST_SHELL_HOME")) t))
         ;; Global Corfu skips buffers whose names start with a space.
         (buffer (generate-new-buffer (if (eq scene 'line-completion)
                                          "*terminal draft*" " *terminal shell*")))
         emacsvox-terminal-pty--events emacsvox-terminal-pty--caption process)
    (setenv "RUN" dir)
    (setenv "SCREENDIR" dir)
    (setenv "SCENE" (symbol-name scene))
    ;; Keep the capture installed for process exit hooks as well.
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest args)
                 (when (and (memq (plist-get args :module)
                                  (if (eq scene 'line-completion)
                                      '(terminal completion corfu)
                                    '(terminal)))
                            (or (eq buffer (current-buffer))
                                (eq buffer (bound-and-true-p
                                            emacsvox-terminal-review--source-buffer))))
                   (when (and (eq buffer (current-buffer)) (string-prefix-p "Window " text))
                     (setq emacsvox-terminal-pty--caption
                           (car (last (plist-get (emacsvox-terminal--retained-display) :rows)))))
                   (let ((cue (car (plist-get args :compatibility-actions))))
                     (push (list (plist-get args :occasion) text
                                 (and cue (emacsvox-aural-compatibility-action-value cue)))
                           emacsvox-terminal-pty--events)))))
              ((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'tts-stop) #'ignore))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (setq-local default-directory (file-name-as-directory dir))
            (setq process (emacsvox-terminal-pty--open))
            (set-process-query-on-exit-flag process nil)
            (setq-local emacsvox-eat-autospeak t
                        emacsvox-eat-prompt-feedback 'text
                        emacsvox-eat-running-output 'groups
                        emacsvox-eat-progress-feedback 'milestones
                        emacsvox-eat-verbosity 'normal)
            (emacsvox-terminal-pty--hear "host$ ")
            (unless (eq layout 'direct)
              (emacsvox-terminal-pty--command (symbol-name layout))
              (emacsvox-terminal-pty--hear "Terminal application screen entered"))
            (setq emacsvox-terminal-pty--events nil)
            (pcase-exhaustive scene
              ('arrows (emacsvox-terminal-pty--arrows))
              ('completion (emacsvox-terminal-pty--completion layout))
              ('line-completion (emacsvox-terminal-pty--line-completion))
              ('line-deletion (emacsvox-terminal-pty--line-deletion process))
              ('line-history (emacsvox-terminal-pty--line-history))
              ('repaint (emacsvox-terminal-pty--repaint))
              ('regions (emacsvox-terminal-pty--regions layout))
              ('settings (emacsvox-terminal-pty--settings))
              ('pager (emacsvox-terminal-pty--pager layout))
              ('review (emacsvox-terminal-pty--review)
                       (emacsvox-terminal-pty--prompts)
                       (emacsvox-terminal-pty--results))
              ('switch (emacsvox-terminal-pty--switch layout))
              ('windows (emacsvox-terminal-pty--windows layout)
                        (emacsvox-terminal-pty--window-results layout))))
        (when (and process (process-live-p process)) (delete-process process))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defun emacsvox-terminal-pty--arrows ()
  "Inspect one Left arrow, then move Right to the end of the same draft."
  (require 'emacsvox-terminal-replay-fixture)
  (emacsvox-terminal-pty--type "sample")
  (let ((source (current-buffer))
        (name "*Terminal replay test*"))
    (should-not (get-buffer name))
    (unwind-protect
        (progn
          (emacsvox-terminal-pty--keys "M-x emacsvox-terminal-test-record-fixture RET")
          (should emacsvox-terminal--recording-formatter)
          (setq emacsvox-terminal-pty--events nil)
          (execute-kbd-macro (kbd "<left>"))
          (emacsvox-terminal-pty--hear "e")
          (emacsvox-terminal-pty--keys "C-u C-e q e")
          (should (eq source (window-buffer (selected-window))))
          (should (string-match-p "Replay matched" (cadar emacsvox-terminal-pty--events)))
          (should-not emacsvox-terminal--recording)
          (with-current-buffer name
            (should buffer-read-only)
            (should-not (string-search "sample" (buffer-string))))
          (execute-kbd-macro (kbd "<right>"))
          (emacsvox-terminal-pty--hear "End of terminal row")
          (should (equal (mapcar #'car emacsvox-terminal-pty--events)
                         '(navigation inspection navigation))))
      (when (get-buffer name) (kill-buffer name)))))

(defun emacsvox-terminal-pty--completion (layout)
  "Check Readline completion in LAYOUT and review a main-screen list."
  (emacsvox-terminal-pty--type "demo pu")
  ;; On the alternate screen only a confirmed same-row expansion is safe.
  (when (eq layout 'direct)
    (dolist (expected '("2 candidates\npull\npush" "Same 2 candidates"))
      (setq emacsvox-terminal-pty--events nil)
      (execute-kbd-macro (kbd "TAB"))
      (emacsvox-terminal-pty--hear expected)
      (should (equal (mapcar #'cadr emacsvox-terminal-pty--events) (list expected))))
    (execute-kbd-macro (kbd "C-e q c"))
    (should (string-match-p "\\`2 candidates retained:\npull +push *\\'"
                            (cadar emacsvox-terminal-pty--events))))
  (execute-kbd-macro "l")
  (emacsvox-terminal-pty--await
   'unique-prefix
   (lambda () (and (string-search "demo pul" (plist-get emacsvox-terminal--screen-snapshot :text))
                   (not emacsvox-terminal--quiescence-timer))))
  (setq emacsvox-terminal-pty--events nil)
  (execute-kbd-macro (kbd "TAB"))
  (emacsvox-terminal-pty--hear "pull")
  (should (equal (mapcar #'cadr emacsvox-terminal-pty--events) '("pull")))
  (when (eq layout 'direct)
    (execute-kbd-macro (kbd "C-e q c"))
    (should (equal (cadar emacsvox-terminal-pty--events) "No terminal completion output is retained"))))

(defun emacsvox-terminal-pty--line-history ()
  "Recall a submitted command and review the result without repeating it."
  (execute-kbd-macro (kbd (if (derived-mode-p 'term-mode) "C-c C-j" "C-c C-l")))
  (execute-kbd-macro "echo sample")
  (execute-kbd-macro (kbd "C-u C-e q e"))
  (execute-kbd-macro (kbd "RET"))
  (emacsvox-terminal-pty--await
   'reply (lambda ()
            (and (string-match-p "sample.*\n.*host" (plist-get emacsvox-terminal--screen-snapshot :text))
                 (not emacsvox-terminal--quiescence-timer))))
  (setq emacsvox-terminal-pty--events nil)
  (let ((before (copy-tree emacsvox-terminal--recording)))
    (should (= 1 (cl-count 'sent (plist-get before :events) :key #'cadr)))
    (execute-kbd-macro (kbd "M-p"))
    (should (equal before emacsvox-terminal--recording))
    (should-not (string-search "sample" (prin1-to-string (emacsvox-terminal--take-recording)))))
  (should (equal (mapcar #'cadr emacsvox-terminal-pty--events) '("echo sample")))
  (execute-kbd-macro (kbd "C-e q e"))
  (should (equal (cadar emacsvox-terminal-pty--events)
                 "Terminal profile. Main screen. Line mode. History input selected for speech"))
  ;; EAT and Ghostel restore the draft.  Term cycles through the ring.
  (unless (derived-mode-p 'term-mode)
    (execute-kbd-macro (kbd "M-n"))
    (should (equal (cadar emacsvox-terminal-pty--events) "Empty terminal history input"))
    (execute-kbd-macro (kbd "C-e q e"))
    (should (equal (cadar emacsvox-terminal-pty--events)
                   "Terminal profile. Main screen. Line mode. History input was empty"))))

(defun emacsvox-terminal-pty--line-deletion (process)
  "Use Control-D to edit a draft, then deliver EOF to the real shell PROCESS."
  (execute-kbd-macro (kbd (if (derived-mode-p 'term-mode) "C-c C-j" "C-c C-l")))
  (let ((start (point)) feedback)
    (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
               (lambda (cue) (push cue feedback)))
              ((symbol-function 'emacsvox-speak-this-char)
               (lambda (char) (push char feedback)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest args)
                 (when (eq 'deletion (plist-get (plist-get args :facts) :edit-operation))
                   (push text feedback)))))
      (insert "abcde")
      (backward-char 4)
      (execute-kbd-macro (kbd "C-d"))
      (should (equal feedback '(?b deletion)))
      (should (equal "acde" (buffer-substring-no-properties start (cdr (emacsvox-terminal--draft-at-point)))))
      ;; Ghostel's command always deletes a single character.
      (unless (derived-mode-p 'ghostel-mode)
        (setq feedback nil)
        (execute-kbd-macro (kbd "C-u 2 C-d"))
        (should (equal feedback '("cd")))
        (should (string-suffix-p "Line mode. Control-D deleted several characters"
                                 (emacsvox-terminal--explain-view)))
        (execute-kbd-macro (kbd "C-u - 1 C-d"))
        (should (equal feedback '(?a deletion "cd")))
        (should (= start (point)))))
    (delete-region start (cdr (emacsvox-terminal--draft-at-point)))
    (should (process-live-p process))
    (execute-kbd-macro (kbd "C-d"))
    (emacsvox-terminal-pty--await 'eof (lambda () (not (process-live-p process))))))

(defun emacsvox-terminal-pty--settings ()
  "Control the same terminal from its live screen and its frozen review."
  (require 'emacsvox-settings-integrations)
  (let ((source (current-buffer)))
    (dolist (review '(nil t))
      (when review (execute-kbd-macro (kbd "C-e q r")))
      (execute-kbd-macro (kbd "C-e S"))
      (should (eq (oref transient--prefix command) 'emacsvox-settings-integrations--eat))
      (execute-kbd-macro (kbd "s"))
      (should (eq (buffer-local-value 'emacsvox-eat-autospeak source) review))
      (when (with-current-buffer source (derived-mode-p 'term-mode))
        (should (eq (buffer-local-value 'emacsvox-eterm-autospeak source) review)))
      (execute-kbd-macro (kbd "C-q"))
      (when review (execute-kbd-macro (kbd "q"))))
    (should (eq (current-buffer) source))
    (when (derived-mode-p 'term-mode)
      (execute-kbd-macro (kbd "C-t C-q"))
      (should-not emacsvox-eat-autospeak)
      (should-not emacsvox-eterm-autospeak))))

(defun emacsvox-terminal-pty--regions (layout)
  "Use the shared keys in LAYOUT to monitor one field and read another."
  (emacsvox-terminal-pty--command "fields")
  (emacsvox-terminal-pty--await
   'fields (lambda () (and (string-match-p "^B sky" (plist-get (emacsvox-terminal--retained-display) :text))
                           (not emacsvox-terminal--quiescence-timer))))
  (let* ((rows (plist-get (emacsvox-terminal--retained-display) :rows))
         (first (1+ (cl-position-if (lambda (row) (string-prefix-p "A one" row)) rows))))
    ;; Mark the first field on a frozen screen and enter coordinates for
    ;; the second field at the live terminal.
    (execute-kbd-macro (kbd "C-e q r M-<"))
    (dotimes (_ (1- first)) (execute-kbd-macro (kbd "n")))
    (execute-kbd-macro (kbd "C-a C-f C-f C-SPC C-f C-f"))
    (should (use-region-p))
    (execute-kbd-macro (kbd "C-e q g d 1 RET n n C-e q g 1"))
    (should (equal (cadar emacsvox-terminal-pty--events) "one"))
    (setq emacsvox-terminal-pty--events nil)
    (execute-kbd-macro (kbd "q C-e q g 1"))
    (should (equal (cadar emacsvox-terminal-pty--events) "one"))
    (execute-kbd-macro
     (kbd (format "C-e q g d 2 RET %d RET 3 RET %d RET 5 RET n n" (1+ first) (1+ first)))))
  (execute-kbd-macro (kbd "C-e q g t 1 RET"))
  (execute-kbd-macro (kbd "C-e q g f 2 RET"))
  (setq emacsvox-terminal-pty--events nil)
  (emacsvox-terminal-pty--signal "focus")
  (emacsvox-terminal-pty--await
   'focus-only
   (lambda () (and (string-match-p "^B sea" (plist-get (emacsvox-terminal--retained-display) :text))
                   (not emacsvox-terminal--quiescence-timer))))
  (should-not emacsvox-terminal-pty--events)
  (emacsvox-terminal-pty--signal "trigger")
  (emacsvox-terminal-pty--hear "sea")
  (should (equal (mapcar #'cadr emacsvox-terminal-pty--events) '("sea")))
  (execute-kbd-macro (kbd "C-e q g 0"))
  (execute-kbd-macro (kbd "C-e q g 1"))
  (should (equal (cadar emacsvox-terminal-pty--events) "two"))
  (let ((kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil))
    (execute-kbd-macro (kbd "C-e q g c 2 RET"))
    (should (equal (car kill-ring) "sea")))
  (setq emacsvox-terminal-pty--events nil)
  (emacsvox-terminal-pty--signal "done")
  ;; A pane needs a fresh command boundary after a status repaint.
  (when (eq layout 'direct) (emacsvox-terminal-pty--hear "host$ "))
  (emacsvox-terminal-pty--await
   'fields-finished
   (lambda () (and (member "host$ " (plist-get emacsvox-terminal--screen-snapshot :rows))
                   (not emacsvox-terminal--quiescence-timer))))
  (execute-kbd-macro (kbd "C-e q o"))
  (should (equal (cadar emacsvox-terminal-pty--events)
                 "A one\nB sky\nSome output was missed"))
  (setq emacsvox-terminal-pty--events nil)
  (emacsvox-terminal-pty--command "echo resumed")
  (emacsvox-terminal-pty--await
   'normal-output
   (lambda ()
     (let ((responses (cl-remove 'edit (reverse emacsvox-terminal-pty--events) :key #'car)))
       (equal (mapconcat #'cadr responses "\n") "resumed\nhost$ ")))))

(defun emacsvox-terminal-pty--repaint ()
  "Follow a progress row in line mode, then return to the original mode."
  (emacsvox-terminal-pty--command "repaint")
  (emacsvox-terminal-pty--await
   'scrollback
   (lambda () (and (member "Earlier row 120" (plist-get emacsvox-terminal--screen-snapshot :rows))
                   (not emacsvox-terminal--quiescence-timer))))
  (execute-kbd-macro (kbd (if (derived-mode-p 'term-mode) "C-c C-j" "C-c C-l")))
  (when (derived-mode-p 'term-mode)
    (should (eq (key-binding (kbd "RET")) 'term-send-input))
    (should (equal (car emacsvox-terminal-pty--events)
                   '(state-change "Line input mode" button))))
  (setq emacsvox-terminal-pty--events nil)
  (emacsvox-terminal-pty--signal "start")
  (emacsvox-terminal-pty--hear "10 percent")
  (emacsvox-terminal-pty--signal "update")
  (emacsvox-terminal-pty--hear "70 percent")
  (emacsvox-terminal-pty--signal "finish")
  ;; Bash can print its prompt in the same burst as the last line.
  (emacsvox-terminal-pty--await
   'prompt-after-repaint
   (lambda () (string-suffix-p "host$ " (cadar emacsvox-terminal-pty--events))))
  (should (equal (string-join (reverse (mapcar #'cadr emacsvox-terminal-pty--events)) "\n")
                 "10 percent\n70 percent\nFinished check\nhost$ "))
  (setq emacsvox-terminal-pty--events nil)
  (let ((term (derived-mode-p 'term-mode)))
    (execute-kbd-macro (kbd (if term "C-c C-k" "C-c C-j")))
    (should (equal emacsvox-terminal-pty--events
                   (if term '((state-change "Character input mode" button))
                     '((state-change "Semi-character input mode" button)))))))

(defun emacsvox-terminal-pty--page (height rows)
  "Wait for less to display ROWS above its prompt at terminal HEIGHT."
  (let ((count (length rows)))
    (emacsvox-terminal-pty--await
     (list 'page height (car rows) (car (last rows)))
     (lambda ()
       (let ((view emacsvox-terminal--screen-snapshot))
         (and (eql height (cdr (plist-get view :size)))
              (eql count (plist-get view :cursor-row))
              (equal rows (seq-take (plist-get view :rows) count))
              (not emacsvox-terminal--quiescence-timer)))))))

(defun emacsvox-terminal-pty--pager (layout)
  "Resize a real less in LAYOUT, then check one page and one line."
  (unless (executable-find "less") (ert-fail "Pager tests require less"))
  (let* ((resize-mini-windows t)
         (original (frame-height))
         ;; The prompt occupies one row.  A multiplexer uses one more.
         (count (if (eq layout 'direct) 33 32))
         (lines (cl-loop for n from 1 to 120 collect (format "Line %03d" n)))
         (first (seq-take lines count))
         (second (seq-take (nthcdr count lines) count))
         (next (nth (* 2 count) lines)))
    (with-temp-file (expand-file-name "pages" (getenv "RUN"))
      (dolist (line lines) (insert line "\n")))
    (unwind-protect
        (progn
          (message nil)
          (redisplay t)
          (set-frame-height nil (+ original (- 34 (window-body-height))))
          (emacsvox-terminal-pty--await
           'initial-height
           (lambda () (and (eql 34 (cdr (plist-get emacsvox-terminal--screen-snapshot :size)))
                           (not emacsvox-terminal--quiescence-timer))))
          (emacsvox-terminal-pty--command "less pages")
          (emacsvox-terminal-pty--page 34 first)
          (emacsvox-terminal-pty--hear (string-join first "\n"))
          (setq emacsvox-terminal-pty--events nil)
          ;; The echo area takes two rows and then returns them.  Wait for
          ;; the document, since the first Ghostel paint can keep its tail.
          (message "First\nSecond\nThird")
          (emacsvox-terminal-pty--page 32 (butlast first 2))
          (message nil)
          (emacsvox-terminal-pty--page 34 first)
          (should-not emacsvox-terminal-pty--events)
          (execute-kbd-macro (kbd "SPC"))
          (emacsvox-terminal-pty--page 34 second)
          (should (equal (mapcar #'cadr emacsvox-terminal-pty--events)
                         (list (string-join second "\n"))))
          (setq emacsvox-terminal-pty--events nil)
          (execute-kbd-macro (kbd "RET"))
          (emacsvox-terminal-pty--page 34 (append (cdr second) (list next)))
          (should (equal (mapcar #'cadr emacsvox-terminal-pty--events) (list next)))
          (execute-kbd-macro "q")
          (emacsvox-terminal-pty--await
           'shell-after-pager
           (lambda () (member "host$ " (plist-get emacsvox-terminal--screen-snapshot :rows)))))
      (message nil)
      (set-frame-height nil original))))

(defun emacsvox-terminal-pty--review ()
  "Review two phases of a command, then check all automatic feedback."
  (emacsvox-terminal-pty--command "build")
  (dolist (step '(("first" "C-e q b" "first phase")
                  ("second" "C-e q l" "Current terminal row .* is blank")))
    (emacsvox-terminal-pty--hear (concat (car step) " phase"))
    (execute-kbd-macro (kbd (cadr step)))
    (should (eq (caar emacsvox-terminal-pty--events) 'inspection))
    (should (string-match-p (nth 2 step) (cadar emacsvox-terminal-pty--events)))
    (emacsvox-terminal-pty--signal (car step)))
  (emacsvox-terminal-pty--hear "final phase")
  (execute-kbd-macro (kbd "C-e q o"))
  (should (equal (cadar emacsvox-terminal-pty--events)
                 "No final prompt detected yet. first phase\nsecond phase\nfinal phase"))
  (emacsvox-terminal-pty--signal "final")
  (emacsvox-terminal-pty--hear "host$ ")
  (sit-for 0.3)
  (should (equal (cl-remove-if (lambda (event) (memq (car event) '(edit inspection)))
                               (reverse emacsvox-terminal-pty--events))
                 '((continuous "first phase" nil) (continuous "second phase" nil)
                   (continuous "final phase" nil) (continuous "host$ " nil)))))

(defun emacsvox-terminal-pty--prompts ()
  "Check the prompt with and without a newline and after clearing the display."
  (pcase-dolist (`(,command ,expected)
                 '(("printf short" "short\nhost$ ")
                   ("echo hello" "hello\nhost$ ")
                   ("clear" "host$ ")))
    (setq emacsvox-terminal-pty--events nil)
    (emacsvox-terminal-pty--command command)
    (emacsvox-terminal-pty--await
     command (lambda () (string-suffix-p "host$ " (or (cadar emacsvox-terminal-pty--events) ""))))
    (sit-for 0.3)
    (let ((responses (cl-remove 'edit (reverse emacsvox-terminal-pty--events) :key #'car)))
      (should (equal (mapconcat #'cadr responses "\n") expected))))
  ;; Cancelling this draft must leave clear as the last submitted command.
  (execute-kbd-macro "cd sr")
  (emacsvox-terminal-pty--await
   'draft (lambda ()
            (and (string-search "host$ cd sr" (plist-get emacsvox-terminal--screen-snapshot :text))
                 (not emacsvox-terminal--quiescence-timer))))
  (setq emacsvox-terminal-pty--events nil)
  (execute-kbd-macro (kbd "C-c C-c"))
  (emacsvox-terminal-pty--hear "host$ ")
  (sit-for .2)
  (should (equal (mapcar #'cadr emacsvox-terminal-pty--events) '("host$ "))))

(defun emacsvox-terminal-pty--results ()
  "Browse results after clear, search through them and try a line-mode draft."
  (let ((shell (current-buffer)) (origin (selected-window)) (adapter (getenv "EMACSVOX_TEST_TERMINAL")))
    (execute-kbd-macro (kbd "C-e q o"))
    (should (equal (cadar emacsvox-terminal-pty--events) "No command output"))
    (emacsvox-terminal-pty--keys "C-u C-e q o")
    (should (derived-mode-p 'emacsvox-terminal-output-review-mode))
    (should (looking-at "No command output"))
    (execute-kbd-macro (kbd "M-p"))
    (should (looking-at "hello"))
    (execute-kbd-macro (kbd "M-p"))
    (should (looking-at "short"))
    (execute-kbd-macro (kbd "C-r f i r s t RET"))
    (should (looking-at "first phase"))
    (execute-kbd-macro (kbd "C-s h e l l o RET"))
    (should (looking-back "hello" (pos-bol)))
    (execute-kbd-macro (kbd "M-n"))
    (should (looking-at "No command output"))
    (execute-kbd-macro (kbd "q"))
    (should (eq shell (current-buffer)))
    ;; Character mode sends C-u to the program.  Use the prefix from
    ;; the frozen screen and check both levels of window restoration.
    (pcase adapter ("eat" (eat-char-mode)) ("ghostel" (ghostel-char-mode)))
    (should-not (eq (key-binding (kbd "C-u")) 'universal-argument))
    (execute-kbd-macro (kbd "C-e q r"))
    (let ((frozen (current-buffer)) (screen-window (selected-window)))
      (should (derived-mode-p 'emacsvox-eat-review-mode))
      (emacsvox-terminal-pty--keys "C-u C-e q o")
      (should (looking-at "No command output"))
      (execute-kbd-macro (kbd "q"))
      (should (eq frozen (current-buffer)))
      (should (eq screen-window (selected-window)))
      (execute-kbd-macro (kbd "q"))
      (should (eq shell (current-buffer)))
      (should (eq origin (selected-window))))
    (pcase adapter ("eat" (eat-semi-char-mode)) ("ghostel" (ghostel-semi-char-mode)))
    (emacsvox-terminal-pty--await
     'prompt-after-review
     (lambda () (and (emacsvox-terminal--result-scope emacsvox-terminal--screen-snapshot)
                     (not emacsvox-terminal--quiescence-timer))))
    ;; In a multiplexer the draft can be outside the captured grid.
    (pcase-exhaustive adapter
      ("eat" (eat-line-mode)) ("ghostel" (ghostel-line-mode t)) ("eterm" (term-line-mode)))
    (execute-kbd-macro "echo line")
    (execute-kbd-macro (kbd "RET"))
    (emacsvox-terminal-pty--await
     'draft-output
     (lambda ()
       (let ((view (car (emacsvox-terminal--result-views t))))
         (and (not (plist-get view :running))
              (equal '("line") (plist-get view :rows))))))
    (execute-kbd-macro "draft")
    (let ((position (point)) (text (buffer-string)))
      (execute-kbd-macro (kbd "C-e q o"))
      (should (equal (cadar emacsvox-terminal-pty--events) "line"))
      (emacsvox-terminal-pty--keys "C-u C-e q o")
      (should (looking-at "line"))
      (execute-kbd-macro (kbd "q"))
      (should (eq shell (current-buffer)))
      (should (= (point) position))
      (should (equal text (buffer-string))))))

(defun emacsvox-terminal-pty--switch (layout)
  "Change panes in LAYOUT with progress waiting and recall one command."
  (let* ((tmux (eq layout 'tmux))
         (destination (if tmux "Bottom pane, work" "Window 1, work, bottom region")))
    (emacsvox-terminal-pty--command "build")
    (emacsvox-terminal-pty--hear "10 percent")
    (emacsvox-terminal-pty--signal "start")
    (emacsvox-terminal-pty--await
     'delayed-progress
     (lambda () (and emacsvox-terminal--program-timer
                     (string-match-p "Progress 70%" (buffer-string)))))
    (execute-kbd-macro (kbd (if tmux "C-b o" "C-a TAB")))
    (emacsvox-terminal-pty--hear destination)
    ;; Keep Up as the first key after the switch. Review can cancel feedback.
    (should (string-suffix-p "The switch cancelled pending progress"
                             (emacsvox-terminal--explain-view)))
    (execute-kbd-macro (kbd "<up>"))
    (emacsvox-terminal-pty--await
     'background-redraw
     (lambda ()
       (and (string-match-p "Finished check"
                            (plist-get (emacsvox-terminal--retained-display) :text))
            (not emacsvox-terminal--quiescence-timer))))
    (emacsvox-terminal-pty--signal "observed")
    (emacsvox-terminal-pty--hear "echo current")
    ;; Wait past the actual deadline to catch any stale percentage.
    (sit-for (+ emacsvox-terminal--status-minimum-interval 0.1))
    (should (equal (cl-remove 'edit (reverse emacsvox-terminal-pty--events) :key #'car)
                   (list '(continuous "10 percent" nil)
                         (list 'navigation destination 'select-object)
                         '(navigation "echo current" nil))))
    (emacsvox-terminal-pty--signal "done")))

(defun emacsvox-terminal-pty--windows (layout)
  "Change windows in LAYOUT, review the split or question and cancel."
  (dolist (step (if (eq layout 'tmux)
                    '(("C-b c" "Window 1, ") ("C-b p" "Window 0, ") ("C-b n" "Window 1, ")
                      ("C-b \"" "Split, bottom pane")
                      ("C-b o" "Top pane, ")
                      ("C-u C-e q e" "Recording one terminal interaction")
                      ("C-b o" "Bottom pane, ")
                      ("C-u C-e q e" "Multiplexer command.*tmux position.*Speech requested.*Replay matched")
                      ("C-e q w" "tmux window 1, .*2 panes.*Bottom pane, selected")
                      ("C-b x" "Kill pane 1.*n for no") ("n" "Cancelled"))
                  '(("C-a n" "Window 1, work")
                    ("C-u C-e q e" "Recording one terminal interaction")
                    ("C-a p" "Window 0, shell")
                    ("C-u C-e q e" "Multiplexer command.*Screen position.*Speech requested.*Replay matched")
                    ("C-a k" "Kill this window.*n for no")
                    ("C-e q b" "Kill this window.*n for no")
                    ("n" "Cancelled") ("C-e q w" "GNU Screen window 0, shell"))))
    (ert-info ((car step))
      (setq emacsvox-terminal-pty--events nil emacsvox-terminal-pty--caption nil)
      (emacsvox-terminal-pty--keys (car step))
      (emacsvox-terminal-pty--await step (lambda () emacsvox-terminal-pty--events))
      (let ((text (cadar emacsvox-terminal-pty--events)))
        (should (string-match-p (concat "\\`" (cadr step)) text))
        ;; A new tmux window can rename itself before its first prompt.
        ;; Compare with the name visible at submission, even if it changed.
        (when (string-prefix-p "Window " (cadr step))
          (should (string-match "\\`Window \\([0-9]+\\), \\(.+\\)\\'" text))
          (let ((number (match-string 1 text)) (name (match-string 2 text)))
            (should (string-search
                     (if (eq layout 'tmux) (concat number ":" name "*")
                       (concat number " " name))
                     emacsvox-terminal-pty--caption))))))))

(defun emacsvox-terminal-pty--check-reply (expected others &optional previous)
  "Read EXPECTED and PREVIOUS without borrowing OTHERS from a different shell."
  (setq emacsvox-terminal-pty--events nil)
  (execute-kbd-macro (kbd "C-e q o"))
  (should (equal (cadar emacsvox-terminal-pty--events) expected))
  (emacsvox-terminal-pty--keys "C-u C-e q o")
  (should (derived-mode-p 'emacsvox-terminal-output-review-mode))
  (should (looking-at expected))
  (dolist (other others)
    (should-not (string-search other (buffer-string))))
  (when previous
    (execute-kbd-macro (kbd "M-p"))
    (should (looking-at previous)))
  (execute-kbd-macro (kbd "q")))

(defun emacsvox-terminal-pty--window-results (layout)
  "Keep replies separate across the two panes or windows in LAYOUT."
  (dolist (step '(("first" "C-a n") ("second" "C-a p")))
    (setq emacsvox-terminal-pty--events nil)
    (emacsvox-terminal-pty--command (concat "echo " (car step)))
    (emacsvox-terminal-pty--hear "host$ ")
    (execute-kbd-macro (kbd "C-e q o"))
    (should (equal (cadar emacsvox-terminal-pty--events) (car step)))
    (setq emacsvox-terminal-pty--events nil)
    (execute-kbd-macro (kbd (if (eq layout 'tmux) "C-b o" (cadr step))))
    (emacsvox-terminal-pty--await
     'destination (lambda () (assq 'navigation emacsvox-terminal-pty--events))))
  (emacsvox-terminal-pty--check-reply "first" '("second"))
  ;; Exchange the two positions.  Confirm the new address on the real
  ;; display independently of the answers chosen for review.
  (let ((tmux (eq layout 'tmux)))
    (execute-kbd-macro (kbd (if tmux "C-b }" "C-a : n u m b e r SPC 1 RET")))
    (emacsvox-terminal-pty--await
     'exchanged
     (lambda ()
       (let ((rows (plist-get (emacsvox-terminal--retained-display) :rows)))
         (and (not emacsvox-terminal--quiescence-timer)
              (if tmux (equal "first" (nth 1 rows))
                (equal "1 shell" (string-trim (or (car (last rows)) ""))))))))
    (emacsvox-terminal-pty--check-reply "first" '("second"))
    (setq emacsvox-terminal-pty--events nil)
    (emacsvox-terminal-pty--command "echo third")
    (emacsvox-terminal-pty--hear "host$ ")
    (emacsvox-terminal-pty--check-reply "third" '("second") "first")
    (execute-kbd-macro (kbd (if tmux "C-b o" "C-a n")))
    (emacsvox-terminal-pty--await
     'displaced
     (lambda ()
       (and (not emacsvox-terminal--quiescence-timer)
            (member "second" (plist-get emacsvox-terminal--screen-snapshot :rows)))))
    (emacsvox-terminal-pty--check-reply "second" '("first" "third"))))

(ert-deftest emacsvox-terminal-pty-direct-arrows ()
  (emacsvox-terminal-pty--run 'direct 'arrows))

(ert-deftest emacsvox-terminal-pty-tmux-arrows ()
  (emacsvox-terminal-pty--run 'tmux 'arrows))

(ert-deftest emacsvox-terminal-pty-screen-arrows ()
  (emacsvox-terminal-pty--run 'screen 'arrows))

(ert-deftest emacsvox-terminal-pty-direct-completion ()
  (emacsvox-terminal-pty--run 'direct 'completion))

(ert-deftest emacsvox-terminal-pty-direct-line-history ()
  (emacsvox-terminal-pty--run 'direct 'line-history))

(ert-deftest emacsvox-terminal-pty-direct-line-deletion ()
  (let* ((advice #'emacsvox--advice-delete-char-around)
         (installed (advice-member-p advice 'delete-char)))
    (unwind-protect
        (progn
          (unless installed (advice-add 'delete-char :around advice))
          (emacsvox-terminal-pty--run 'direct 'line-deletion))
      (unless installed (advice-remove 'delete-char advice)))))

(ert-deftest emacsvox-terminal-pty-tmux-completion ()
  (emacsvox-terminal-pty--run 'tmux 'completion))

(ert-deftest emacsvox-terminal-pty-screen-completion ()
  (emacsvox-terminal-pty--run 'screen 'completion))

(ert-deftest emacsvox-terminal-pty-direct-settings ()
  (emacsvox-terminal-pty--run 'direct 'settings))

(ert-deftest emacsvox-terminal-pty-direct-regions ()
  (emacsvox-terminal-pty--run 'direct 'regions))

(ert-deftest emacsvox-terminal-pty-tmux-regions ()
  (emacsvox-terminal-pty--run 'tmux 'regions))

(ert-deftest emacsvox-terminal-pty-screen-regions ()
  (emacsvox-terminal-pty--run 'screen 'regions))

(when (equal (getenv "EMACSVOX_TEST_TERMINAL") "eterm")
  (ert-deftest emacsvox-terminal-pty-direct-term-startup ()
    "Both Term launchers attach to their child and keep review local."
    (dolist (launcher '(term ansi-term))
      (ert-info ((symbol-name launcher))
        (save-window-excursion
          (let ((process-environment (copy-sequence process-environment))
                (emacsvox-terminal-pty--events nil)
                buffer process)
            (setenv "PS1" "start$ ")
            (should-not (get-buffer "*terminal*"))
            (unwind-protect
                (progn
                  (funcall launcher "/bin/bash --noprofile --norc -i")
                  (setq buffer (current-buffer) process (get-buffer-process buffer))
                  (should (process-live-p process))
                  (should (eq process emacsvox-terminal--active-process))
                  (should (eq (current-local-map) term-raw-map))
                  (emacsvox-terminal-pty--await
                   "startup prompt" (lambda () (string-search "start$ " (buffer-string))))
                  (should (eq (marker-buffer emacsvox-eterm-pointer) buffer))
                  (should (eq (key-binding (kbd "C-t f")) 'emacsvox-eterm-set-filter-window))
                  (should (eq (key-binding (kbd "C-t <right>")) 'emacsvox-eterm-pointer-right))
                  (execute-kbd-macro (kbd "C-c C-j"))
                  (should (eq (current-local-map) term-mode-map))
                  (should (eq (key-binding (kbd "TAB")) 'emacsvox-eterm--complete-line))
                  (execute-kbd-macro (kbd "C-c C-k"))
                  (should (eq (current-local-map) term-raw-map))
                  (should (eq process emacsvox-terminal--active-process)))
              (when (and process (process-live-p process)) (delete-process process))
              (when (buffer-live-p buffer) (kill-buffer buffer)))))))))

(ert-deftest emacsvox-terminal-pty-direct-repaint ()
  (emacsvox-terminal-pty--run 'direct 'repaint))

(ert-deftest emacsvox-terminal-pty-direct-pager ()
  (emacsvox-terminal-pty--run 'direct 'pager))

(ert-deftest emacsvox-terminal-pty-tmux-pager ()
  (emacsvox-terminal-pty--run 'tmux 'pager))

(ert-deftest emacsvox-terminal-pty-screen-pager ()
  (emacsvox-terminal-pty--run 'screen 'pager))

(ert-deftest emacsvox-terminal-pty-direct-review ()
  (emacsvox-terminal-pty--run 'direct 'review))

(ert-deftest emacsvox-terminal-pty-tmux-review ()
  (emacsvox-terminal-pty--run 'tmux 'review))

(ert-deftest emacsvox-terminal-pty-screen-review ()
  (emacsvox-terminal-pty--run 'screen 'review))

(ert-deftest emacsvox-terminal-pty-tmux-switch ()
  (emacsvox-terminal-pty--run 'tmux 'switch))

(ert-deftest emacsvox-terminal-pty-screen-switch ()
  (emacsvox-terminal-pty--run 'screen 'switch))

(ert-deftest emacsvox-terminal-pty-tmux-windows ()
  (emacsvox-terminal-pty--run 'tmux 'windows))

(ert-deftest emacsvox-terminal-pty-screen-windows ()
  (emacsvox-terminal-pty--run 'screen 'windows))

(require 'emacsvox-terminal-pty-completion)

(provide 'emacsvox-terminal-pty)
;;; emacsvox-terminal-pty.el ends here
