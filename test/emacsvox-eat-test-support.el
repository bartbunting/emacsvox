;;; emacsvox-eat-test-support.el --- Shared EAT fixtures  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Load the selected adapter once. Keep fixtures used by several suites
;; here and examples for a single suite beside its tests.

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
                  "terminal/emacsvox-eat-lifecycle.el"
                  "terminal/emacsvox-eat-pager.el"
                  "terminal/emacsvox-eat-shell.el"
                  "terminal/emacsvox-eat-focus.el"
                  "terminal/emacsvox-eat-feedback.el"
                  "terminal/emacsvox-eat-marked-prompt.el"
                  "terminal/emacsvox-eat-paste.el"
                  "terminal/emacsvox-eat-progress.el"
                  "terminal/emacsvox-eat-render.el"
                  "terminal/emacsvox-eat-finder.el"
                  "terminal/emacsvox-eat-mixer.el"
                  "terminal/emacsvox-eat-htop.el"
                  "terminal/emacsvox-eat-mc-dialogue.el"
                  "terminal/emacsvox-eat-mc.el"
                  "terminal/emacsvox-eat-dialogue.el"
                  "terminal/emacsvox-eat-patch.el"
                  "terminal/emacsvox-eat-program.el"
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
                  "terminal/emacsvox-eat-editor-text.el"
                  "terminal/emacsvox-eat-nano-display.el"
                  "terminal/emacsvox-eat-nano.el"
                  "terminal/emacsvox-eat-vim-display.el"
                  "terminal/emacsvox-eat-vim.el"
                  "terminal/emacsvox-eat-editor.el"
                  "terminal/emacsvox-eat-input.el"
                  "terminal/emacsvox-eat-review.el"
                  "terminal/emacsvox-eat-installation.el"
                  "terminal/emacsvox-eat.el"))
    (load (expand-file-name
           (if (equal (getenv "EMACSVOX_EAT_TEST_LOAD") "compiled")
               (concat file "c")
             file)
           lisp-directory)
          nil nil t)))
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
                (when emacsvox-terminal--program-timer (emacsvox-terminal--finish-program))
                (nreverse speech)))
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

(defun emacsvox-eat-test--pager-start (status &optional top)
  "Open a four-row document with optional STATUS at the bottom or TOP."
  (append
   (emacsvox-eat-test--shell-start "less notes.org" status top)
   (list '(:key ?\r)
         (concat (unless status "\r\n\e[?1049h")
                 (if top "\e[2;1H" "\e[H") "one\e[K\r\ntwo\r\nthree\r\nfour\r\n:")
         '(:wait 100)
         '(:speech "one\ntwo\nthree\nfour"))))

(defun emacsvox-eat-test--review-text ()
  "Return the redacted text offered by explicit screen review."
  (let (result)
    (cl-letf (((symbol-function 'emacsvox-eat--submit-review)
               (lambda (text &rest _) (setq result text))))
      (emacsvox-eat-speak-visible-screen))
    result))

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

(defun emacsvox-eat-test--gnu-message (message)
  "Overlay MESSAGE on the old caption, including Screen's two-space gap."
  (format "\e[6;1H\e[7m%s\e[m  \b\b" message))

(defun emacsvox-eat-test--tmux-question (question &optional row)
  "Put QUESTION on a coloured 41-column tmux status ROW and move the cursor."
  (format "\e[%d;1H\e[30;43m%-41s\e[m\e[%d;%dH" (or row 6) question
          (or row 6) (+ (string-width question) 2)))

(defun emacsvox-eat-test--tmux-field (text &optional column)
  "Render a 41-column status prompt with TEXT and cursor at zero-based COLUMN."
  (format "\e[6;1H\e[30;43m%-41s\e[m\e[6;%dH" text (1+ (or column (string-width text)))))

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

(defun emacsvox-eat-test--alternate-resize (height &optional width)
  "Report a resize to HEIGHT and optional WIDTH before the next reply."
  (let ((window-adjust-process-window-size-function
         (lambda (_process _windows) (cons (or width 40) height))))
    (eat--adjust-process-window-size nil (list (selected-window)))))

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
         (emacsvox-eat--profile-call :reset)
         (emacsvox-eat--cancel-quiescence)
         (eat-term-delete eat-terminal)))))

(defun emacsvox-eat-test--rendered-burst (chunks &optional scrollback initial)
  "Return automatic speech from real renderer CHUNKS before SCROLLBACK trim.
INITIAL defaults to a submitted command.  Collection uses actual EAT markers;
only window eligibility and the final speech sink are stubbed here.
A nil element in CHUNKS allows the current burst and its timers to settle."
  (with-temp-buffer
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min)))
          (eat-term-scrollback-size scrollback)
          spoken)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-eat--selected-buffer-p) (lambda () t))
                    ((symbol-function 'emacsvox-eat--foreground-p) (lambda () t))
                    ((symbol-function 'emacsvox-eat--following-live-p) (lambda () t))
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
                (emacsvox-eat-test--finish-screen-burst)
                (when emacsvox-terminal--program-timer (emacsvox-terminal--finish-program))))
            (emacsvox-eat-test--finish-screen-burst)
            (nreverse spoken))
        (emacsvox-terminal--clear-program)
        (emacsvox-eat--cancel-quiescence)
        (emacsvox-eat--clear-output-frontier)
        (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal))))))

(defun emacsvox-eat-test--deliver-queued-output (output)
  "Render OUTPUT through EAT's real window synchronization and update hooks."
  (emacsvox-eat-test--process-chunks (list output))
  (emacsvox-eat-test--finish-screen-burst))

(provide 'emacsvox-eat-test-support)
;;; emacsvox-eat-test-support.el ends here
