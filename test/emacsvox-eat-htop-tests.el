;;; emacsvox-eat-htop-tests.el --- EAT process table feedback  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(defconst emacsvox-eat-test--top-header
  "    PID USER      PR  NI    VIRT    RES    SHR S  %CPU  %MEM     TIME+ COMMAND")

(defun emacsvox-eat-test--top (first second &optional tasks heading)
  "Draw FIRST and SECOND below the TASKS summary and HEADING in top."
  (concat "\e[?25l\e[Htop - 10:24:52 up 2 days, 1 user, load average: 0.10, 0.11, 0.12\e[K\r\n"
          (or tasks "Tasks:  30 total,   1 running,  29 sleeping,   0 stopped,   0 zombie")
          "\e[K\r\n%Cpu(s):  0.3 us,  0.0 sy, 99.7 id\e[K\r\n"
          "MiB Mem :  1234.5 total\e[K\r\nMiB Swap:  1234.5 total\e[K\r\n\e[K\r\n"
          "\e[7m" (or heading emacsvox-eat-test--top-header) "\e[m\e[K"
          "\r\n" first "\e[K\r\n" second "\e[K\e[10;1H"))

(defun emacsvox-eat-test--top-row (pid cpu command)
  "Format a top row showing PID, CPU and COMMAND."
  (format "%7d user      20   0   17652   8720   7456 S %5s   1.5   0:00.00 %s" pid cpu command))

(ert-deftest emacsvox-eat-top-first-visible-process ()
  "Scroll the main grid or a numbered window, ignoring unprompted reorders."
  (dolist (status '(nil "[0] 0:work*" "  0 work"))
    (ert-info ((format "Status %S" status))
      (let ((worker (emacsvox-eat-test--top-row 17 "0.2" "/bin/worker --flag"))
            (runner (emacsvox-eat-test--top-row 26 "9.8" "runner file"))
            (other (emacsvox-eat-test--top-row 48 "2.1" "other")))
        (emacsvox-eat-test--replay
         96 (if status 11 10)
         (list (concat (when status
                         (concat "\e[?1049h\e[11;1H"
                                 (if (string-prefix-p "[" status) status
                                   (concat "\e[7m" (format "%-96s" status) "\e[m"))
                                 "\e[H"))
                       "host$ top")
               '(:wait 100) (if status '(:speech) '(:speech "host$ top"))
               '(:key 13) (emacsvox-eat-test--top worker (concat "\e[1m" runner "\e[m"))
               '(:wait 120)
               '(:speech "Top, 30 tasks, 1 running. worker, PID 17, CPU 0.2 percent, memory 1.5 percent")
               (emacsvox-eat-test--top runner worker) '(:wait 500) '(:speech)
               '(:key down) (emacsvox-eat-test--top worker other)
               '(:wait 120) '(:speech "worker, PID 17, CPU 0.2 percent, memory 1.5 percent")
               #'emacsvox-eat-speak-active-area
               '(:speech "/bin/worker --flag, PID 17, CPU 0.2 percent, memory 1.5 percent")
               '(:key up) (emacsvox-eat-test--top runner worker)
               '(:wait 120) '(:speech "runner, PID 26, CPU 9.8 percent, memory 1.5 percent")
               '(:key right)
               (emacsvox-eat-test--top (substring runner 8) "" nil (substring emacsvox-eat-test--top-header 8))
               '(:wait 120) '(:speech "First column, User")
               '(:key down)
               (emacsvox-eat-test--top (substring worker 8) "" nil (substring emacsvox-eat-test--top-header 8))
               '(:wait 120) '(:speech "worker, CPU 0.2 percent, memory 1.5 percent")
               #'emacsvox-eat-speak-active-area
               '(:speech "/bin/worker --flag, CPU 0.2 percent, memory 1.5 percent")
               '(:key left) (emacsvox-eat-test--top worker other)
               '(:wait 120) '(:speech "First column, PID")
               '(:key ?q) "\e[?25h\e[10;1H\e[Khost$ "
               '(:wait 150) '(:speech "host$ ") '(:sent "\r\e[B\e[A\e[C\e[B\e[Dq")))))))

(ert-deftest emacsvox-eat-top-scroll-visible-fields ()
  "Follow a narrow table through to the last field and an empty viewport."
  (let* ((header emacsvox-eat-test--top-header)
         (first (emacsvox-eat-test--top-row 21 "12.3" "first"))
         (second (emacsvox-eat-test--top-row 22 "2.0" "second"))
         (narrow (emacsvox-eat-test--top (substring first 0 71) "" nil (substring header 0 71)))
         (blank (emacsvox-eat-test--top "    " "" nil "COMMAND")))
    (emacsvox-eat-test--replay
     96 10
     (list "host$ top" '(:wait 100) '(:speech "host$ top") '(:key 13)
           narrow '(:wait 120) '(:speech "Top, 30 tasks, 1 running. PID 21, CPU 12.3 percent, memory 1.5 percent")
           #'emacsvox-eat-speak-active-area (list :speech (string-trim (substring first 0 71)))
           '(:key right) (emacsvox-eat-test--top (substring first 55) "" nil (substring header 55))
           '(:wait 120) '(:speech "First column, Memory percent")
           '(:key down) (emacsvox-eat-test--top (substring second 55) "" nil (substring header 55))
           '(:wait 120) '(:speech "second, memory 1.5 percent")
           '(:key right) (emacsvox-eat-test--top "second" "" nil "COMMAND")
           '(:wait 120) '(:speech "First column, Command")
           '(:key right) blank '(:wait 120) '(:speech "No command text visible")
           blank '(:wait 400) '(:speech)
           '(:key left) (emacsvox-eat-test--top "second" "" nil "COMMAND")
           '(:wait 120) '(:speech "second")
           '(:key up) (emacsvox-eat-test--top "first" "" nil "COMMAND")
           '(:wait 120) '(:speech "first")))))

(ert-deftest emacsvox-eat-top-clipped-at-both-edges ()
  "Track a table too narrow to show either PID or COMMAND after Right."
  (let* ((header emacsvox-eat-test--top-header)
         (first (emacsvox-eat-test--top-row 21 "12.3" "first"))
         (second (emacsvox-eat-test--top-row 22 "2.0" "second"))
         (start (emacsvox-eat-test--top (substring first 0 48) "" nil (substring header 0 48)))
         (middle (substring header 8 54)))
    (emacsvox-eat-test--replay
     96 10
     (list "host$ top" '(:wait 100) '(:speech "host$ top") '(:key 13)
           start '(:wait 120) '(:speech "Top, 30 tasks, 1 running. PID 21")
           '(:key right) (emacsvox-eat-test--top (substring first 8 54) "" nil middle)
           '(:wait 120) '(:speech "First column, User")
           '(:key down) (emacsvox-eat-test--top "user" "" nil middle)
           '(:wait 120) '(:speech)
           (emacsvox-eat-test--top (substring second 8 54) "" nil middle)
           '(:wait 120) '(:speech "User user, CPU 2.0 percent")
           #'emacsvox-eat-speak-active-area (list :speech (substring second 8 54))
           '(:key up) (emacsvox-eat-test--top (substring first 8 54) "" nil middle)
           '(:wait 120) '(:speech "User user, CPU 12.3 percent")
           '(:key left) start '(:wait 120) '(:speech "First column, PID")))))

(ert-deftest emacsvox-eat-top-tmux-cursor-after-last-cell ()
  "A hidden cursor can finish on the divider after a full left pane."
  (let ((first (emacsvox-eat-test--top-row 21 "12.3" "first"))
        (second (emacsvox-eat-test--top-row 22 "2.0" "second")))
    (cl-labels
        ((pane (rows)
           (cl-loop for i from 1 to 5
                    concat (format "\e[%d;1H%-47s│INACTIVE" i (or (pop rows) ""))))
         (table (row start end)
           (concat "\e[?25l"
                   (pane (list "top - 10:24:52 up 2 days" "Tasks:  30 total,   1 running,"
                               (substring emacsvox-eat-test--top-header start end)
                               (substring row start end) (substring second start end)))
                   "\e[5;48H")))
      (emacsvox-eat-test--replay
       95 6
       (list (concat "\e[?1049h" (pane '("host$ top")) "\e[6;1H[0] 0:bash*\e[1;10H")
             '(:wait 100) '(:speech) '(:key 13)
             (table first 0 46) '(:wait 120) '(:speech "Top, 30 tasks, 1 running. PID 21")
             '(:key right) (table first 8 54) '(:wait 120) '(:speech "First column, User")
             '(:key down) (table second 8 54) '(:wait 120) '(:speech "User user, CPU 2.0 percent")
             #'emacsvox-eat-speak-active-area (list :speech (substring second 8 54))
             '(:key up) (table first 8 54) '(:wait 120) '(:speech "User user, CPU 12.3 percent")
             '(:key left) (table first 0 46) '(:wait 120) '(:speech "First column, PID"))))))

(ert-deftest emacsvox-eat-top-only-the-first-row ()
  "Wait for a complete first row and never substitute the process below it."
  (let ((first (emacsvox-eat-test--top-row 21 "12.3" "first"))
        (second (emacsvox-eat-test--top-row 22 "2.0" "second")))
    (emacsvox-eat-test--replay
     96 10
     (list "host$ top" '(:wait 100) '(:speech "host$ top") '(:key 13)
           (emacsvox-eat-test--top "     21" second) '(:wait 120) '(:speech)
           (emacsvox-eat-test--top first second) '(:wait 120)
           '(:speech "Top, 30 tasks, 1 running. first, PID 21, CPU 12.3 percent, memory 1.5 percent")
           '(:key next) (emacsvox-eat-test--top second "")
           '(:wait 120) '(:speech "second, PID 22, CPU 2.0 percent, memory 1.5 percent")
           '(:key home) (emacsvox-eat-test--top first second)
           '(:wait 120) '(:speech "first, PID 21, CPU 12.3 percent, memory 1.5 percent")
           ;; Sorting on every key can return the same PID after a scroll.
           '(:key down) (emacsvox-eat-test--top (emacsvox-eat-test--top-row 21 "2.7" "first") "")
           '(:wait 140) '(:speech "first, PID 21, CPU 2.7 percent, memory 1.5 percent")
           (emacsvox-eat-test--top second first) '(:wait 160) '(:speech)))))

(ert-deftest emacsvox-eat-top-empty-filter ()
  "Read zero counts once and ignore stale processes during a repaint."
  (let* ((row (emacsvox-eat-test--top-row 22 "2.0" "old"))
         (empty (emacsvox-eat-test--top "" "" "Tasks:   0 total,   0 running,   0 sleeping")))
    (emacsvox-eat-test--replay
     96 10
     (list "host$ top" '(:wait 100) '(:speech "host$ top") '(:key 13)
           empty '(:wait 120) '(:speech "Top, 0 tasks, 0 running")
           (emacsvox-eat-test--top row "" "Tasks:   0 total,   0 running,   0 sleeping")
           '(:wait 150) '(:speech)
           #'emacsvox-eat-speak-active-area '(:speech "Top, 0 tasks, 0 running")
           empty '(:wait 500) '(:speech)))))

(ert-deftest emacsvox-eat-top-pending-refresh-before-scroll ()
  "Never settle Down with a refresh that arrived before the key."
  (let ((first (emacsvox-eat-test--top-row 17 "0.2" "worker"))
        (second (emacsvox-eat-test--top-row 26 "9.8" "runner")))
    (emacsvox-eat-test--replay
     96 10
     (list "host$ top" '(:wait 100) '(:speech "host$ top") '(:key 13)
           (emacsvox-eat-test--top first second) '(:wait 120)
           '(:speech "Top, 30 tasks, 1 running. worker, PID 17, CPU 0.2 percent, memory 1.5 percent")
           (emacsvox-eat-test--top (emacsvox-eat-test--top-row 17 "2.1" "worker") second)
           '(:wait 50) '(:key down) '(:wait 30) '(:speech)
           (emacsvox-eat-test--top second "") '(:wait 120)
           '(:speech "runner, PID 26, CPU 9.8 percent, memory 1.5 percent")))))

(ert-deftest emacsvox-eat-top-main-screen-resize ()
  "Keep the same PID and prompt when a resize hides the command column."
  (let* ((first (emacsvox-eat-test--top-row 17 "0.2" "worker"))
         (table (emacsvox-eat-test--top first ""))
         (short (emacsvox-eat-test--top (substring first 0 71) "" nil
                                        (substring emacsvox-eat-test--top-header 0 71))))
    (dolist (prompt '("host$ " "other$ "))
      (emacsvox-eat-test--replay
       96 14
       (list "host$ top" '(:wait 100) '(:speech "host$ top") '(:key 13)
             table '(:wait 120)
             '(:speech "Top, 30 tasks, 1 running. worker, PID 17, CPU 0.2 percent, memory 1.5 percent")
             (lambda () (emacsvox-eat-test--alternate-resize 10 74))
             short '(:wait 120) '(:speech)
             (lambda () (emacsvox-eat-test--alternate-resize 14 96))
             table '(:wait 120) '(:speech)
             '(:key down) (emacsvox-eat-test--top (emacsvox-eat-test--top-row 17 "1.2" "worker") "")
             '(:wait 120) '(:speech "worker, PID 17, CPU 1.2 percent, memory 1.5 percent")
             '(:key ?q) (concat "\e[?25h\e[14;1H\e[K" prompt) '(:wait 150)
             (if (equal prompt "host$ ") '(:speech "host$ ") '(:speech)))))))

(ert-deftest emacsvox-eat-top-first-key-after-line-review ()
  "Follow the first delivered arrow only if it restores the live cursor."
  (let ((first (emacsvox-eat-test--top-row 17 "0.2" "worker"))
        (second (emacsvox-eat-test--top-row 26 "9.8" "runner")))
    (dolist (resume '(t nil))
      (ert-info ((format "Follow live after delivery %S" resume))
        (emacsvox-eat-test--replay
         96 10
         (list "host$ top" '(:wait 100) '(:speech "host$ top") '(:key 13)
               (emacsvox-eat-test--top first second) '(:wait 120)
               '(:speech "Top, 30 tasks, 1 running. worker, PID 17, CPU 0.2 percent, memory 1.5 percent")
               (lambda ()
                 (eat-line-mode)
                 (forward-line -1)
                 (eat-semi-char-mode)
                 (should-not (emacsvox-eat--following-live-p))
                 (let ((eat--synchronize-scroll-function
                        (if resume eat--synchronize-scroll-function #'ignore)))
                   (eat-self-input 1 'down))
                 (should (eq (emacsvox-eat--following-live-p) resume))
                 ;; Returning later cannot make an old movement eligible.
                 (goto-char (eat-term-display-cursor eat-terminal)))
               (emacsvox-eat-test--top second "") '(:wait 120)
               (if resume '(:speech "runner, PID 26, CPU 9.8 percent, memory 1.5 percent")
                 '(:speech))
               '(:sent "\r\e[B")))))))

(defun emacsvox-eat-test--htop-row (pid cpu command &optional plain)
  "Draw PID with CPU usage and COMMAND, highlighted unless PLAIN."
  (let ((line (format "%7d user        20   0 17652  8072  6808 S %5s  1.2  0:00.00 %s"
                      pid cpu command)))
    (if plain line (concat "\e[7m" (format "%-80s" line) "\e[m"))))

(defun emacsvox-eat-test--htop (first second &optional footer)
  "Draw FIRST and SECOND with the cursor on FOOTER, normally row six."
  (concat "\e[?25l\e[H\e[KTasks\r\n"
          "\e[7m    PID USER       PRI  NI  VIRT   RES   SHR S  CPU%▽MEM%   TIME+  Command\e[m"
          "\e[3;1H\e[K" first "\e[4;1H\e[K" second
          (format "\e[%d;1H" (or footer 6))
          "F1Help  F2Setup F3SearchF4FilterF5Tree  F6SortByF7Nice -F8Nice +F9Kill  F10Quit"))

(defun emacsvox-eat-test--htop-start (status)
  "Open the process list on the main terminal or inside STATUS."
  (list (concat (when status
                  (concat "\e[?1049h\e[7;1H"
                          (if (string-prefix-p "[" status) status
                            (concat "\e[7m" (format "%-80s" status) "\e[m"))
                          "\e[H"))
                "host$ htop")
        '(:wait 100) (if status '(:speech) '(:speech "host$ htop"))
        '(:key 13)
        (concat (unless status "\r\n\e[?1049h")
                (emacsvox-eat-test--htop
                 (emacsvox-eat-test--htop-row 17 "0.0" "/bin/run arg")
                 (emacsvox-eat-test--htop-row 26 "1.0" "worker data" t)))
        '(:wait 130) '(:speech "run, PID 17, CPU 0.0 percent, memory 1.2 percent")))

(ert-deftest emacsvox-eat-htop-selection-and-review ()
  "Follow the highlighted process and reserve arguments for explicit review."
  (dolist (status '(nil "[0] 0:bash*" "  0 work"))
    (ert-info ((format "Status %S" status))
      (emacsvox-eat-test--replay
       80 (if status 7 6)
       (append
        (emacsvox-eat-test--htop-start status)
        (list '(:key down)
              (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "0.0" "/bin/run arg" t)
                      (emacsvox-eat-test--htop-row 26 "3.2" "worker data"))
              '(:wait 120) '(:speech "worker, PID 26, CPU 3.2 percent, memory 1.2 percent")
              #'emacsvox-eat-speak-active-area
              '(:speech "worker data, PID 26, CPU 3.2 percent, memory 1.2 percent")
              '(:key up)
              (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "9.4" "/bin/run arg")
                      (emacsvox-eat-test--htop-row 26 "0.2" "worker data" t))
              '(:wait 120) '(:speech "run, PID 17, CPU 9.4 percent, memory 1.2 percent")
              '(:sent "\r\e[B\e[A")))))))

(ert-deftest emacsvox-eat-htop-refresh-and-reorder ()
  "Ignore changing figures and row numbers even while waiting for a move."
  (emacsvox-eat-test--replay
   80 6
   (append
    (emacsvox-eat-test--htop-start nil)
    (list (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "5.3" "/bin/run arg")
                  (emacsvox-eat-test--htop-row 26 "1.0" "worker data" t))
          '(:wait 210) '(:speech)
          '(:key down)
          (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 26 "7.0" "worker data" t)
                  (emacsvox-eat-test--htop-row 17 "4.5" "/bin/run arg"))
          '(:wait 100) '(:speech)
          (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "1.0" "/bin/run arg" t)
                  (emacsvox-eat-test--htop-row 26 "8.0" "worker data"))
          '(:wait 120) '(:speech "worker, PID 26, CPU 8.0 percent, memory 1.2 percent")
          '(:wait 1000) '(:speech)))))

(ert-deftest emacsvox-eat-htop-disappearing-process ()
  "Never repeat an old process after it disappears or announce an exit."
  (emacsvox-eat-test--replay
   80 6
   (append
    (emacsvox-eat-test--htop-start nil)
    (list (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 26 "2.1" "worker data" t) "")
          '(:wait 140) '(:speech)
          #'emacsvox-eat-speak-active-area
          '(:speech "Active area uncertain. Use row or frozen screen review")
          (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 26 "2.4" "worker data") "")
          '(:wait 170) '(:speech)
          #'emacsvox-eat-speak-active-area
          '(:speech "worker data, PID 26, CPU 2.4 percent, memory 1.2 percent")))))

(ert-deftest emacsvox-eat-htop-review-uses-the-selected-view ()
  "Read visible arguments on request, even with speech diagnostics enabled."
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "OMNIVOX_LOG_SYNTHESIS_TEXT" "1")
    (emacsvox-eat-test--replay
     80 6
     (append
      (emacsvox-eat-test--htop-start nil)
      (list (lambda ()
              (cl-letf (((symbol-function 'emacsvox-aural-submit) #'ignore))
                (save-window-excursion (emacsvox-eat-review-screen))))
            '(:key down)
            (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 26 "1.0" "worker data") "")
            '(:wait 120) '(:speech "worker, PID 26, CPU 1.0 percent, memory 1.2 percent")
            (lambda ()
              (let ((emacsvox-aural-diagnostic-log-file "test.log"))
                (emacsvox-eat-speak-active-area)
                (with-current-buffer emacsvox-eat--review-buffer
                  (emacsvox-eat-speak-active-area))))
            '(:speech "worker data, PID 26, CPU 1.0 percent, memory 1.2 percent"
                      "/bin/run arg, PID 17, CPU 0.0 percent, memory 1.2 percent")
            '(:sent "\r\e[B"))))))

(defun emacsvox-eat-test--htop-interleave (frames fail &optional key)
  "Render FRAMES while sending KEY or Down. If FAIL is set, reject the key."
  (let ((send (eat-term-parameter eat-terminal 'input-function))
        (key (or key 'down)))
    (unwind-protect
        (progn
          (eat-term-set-parameter
           eat-terminal 'input-function
           (lambda (terminal bytes)
             (dolist (frame frames)
               (emacsvox-eat-test--process-chunks (list frame)))
             (if fail (error "Failed send") (funcall send terminal bytes))))
          (if fail (should-error (eat-self-input 1 key))
            (eat-self-input 1 key)))
      (eat-term-set-parameter eat-terminal 'input-function send))))

(ert-deftest emacsvox-eat-htop-refresh-during-delivery ()
  "A refresh during a send may change figures while preserving the selection."
  (let ((refresh (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "1.8" "/bin/run arg")
                         (emacsvox-eat-test--htop-row 26 "2.0" "worker data" t)))
        (moved (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "2.4" "/bin/run arg" t)
                       (emacsvox-eat-test--htop-row 26 "2.0" "worker data"))))
    (dolist (case '(refresh several failed switched disappeared))
      (ert-info ((format "During send %s" case))
        (emacsvox-eat-test--replay
         80 7
         (append
          (emacsvox-eat-test--htop-start "[0] 0:work*")
          (list (lambda ()
                  (emacsvox-eat-test--htop-interleave
                   (pcase case
                     ('several (list refresh (emacsvox-eat-test--htop
                                               (emacsvox-eat-test--htop-row 17 "3.2" "/bin/run arg")
                                               (emacsvox-eat-test--htop-row 26 "2.0" "worker data" t))))
                     ('switched (list moved refresh))
                     ('disappeared (list (emacsvox-eat-test--htop "" "") refresh))
                     (_ (list refresh)))
                   (eq case 'failed)))
                '(:wait 100) '(:speech)
                moved '(:wait 120)
                (if (memq case '(refresh several))
                    '(:speech "worker, PID 26, CPU 2.0 percent, memory 1.2 percent")
                  '(:speech))
                '(:wait 1000) '(:speech)
                (list :sent (if (eq case 'failed) "\r" "\r\e[B")))))))))

(ert-deftest emacsvox-eat-htop-figures-cannot-postpone-a-stable-selection ()
  "Updating figures keep the latest reading and the first selection time."
  (emacsvox-eat-test--replay
   80 6
   (append
    (emacsvox-eat-test--htop-start nil)
    (list '(:key down)
          (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "0.0" "/bin/run arg" t)
                  (emacsvox-eat-test--htop-row 26 "1.0" "worker data"))
          '(:wait 40) '(:speech)
          (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "0.0" "/bin/run arg" t)
                  (emacsvox-eat-test--htop-row 26 "2.7" "worker data"))
          '(:wait 25)
          '(:speech "worker, PID 26, CPU 2.7 percent, memory 1.2 percent")
          '(:wait 230) '(:speech) '(:sent "\r\e[B")))))

(ert-deftest emacsvox-eat-htop-changing-selection-needs-time-to-settle ()
  "A second selection must have its own settling interval."
  (emacsvox-eat-test--replay
   80 6
   (append
    (emacsvox-eat-test--htop-start nil)
    (list '(:key down)
          (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "0.0" "/bin/run arg" t)
                  (emacsvox-eat-test--htop-row 26 "1.0" "worker data"))
          '(:wait 40)
          (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "0.0" "/bin/run arg" t)
                  (emacsvox-eat-test--htop-row 39 "1.5" "other"))
          '(:wait 25) '(:speech)
          '(:wait 50) '(:speech "other, PID 39, CPU 1.5 percent, memory 1.2 percent")
          '(:sent "\r\e[B")))))

(ert-deftest emacsvox-eat-htop-new-key-supersedes-pending-speech ()
  "A timer that fires while sending the next key cannot speak the old result."
  (emacsvox-eat-test--replay
   80 6
   (append
    (emacsvox-eat-test--htop-start nil)
    (list '(:key down)
          (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "0.0" "/bin/run arg" t)
                  (emacsvox-eat-test--htop-row 26 "1.0" "worker data"))
          '(:wait 20)
          (lambda ()
            (let ((send (eat-term-parameter eat-terminal 'input-function)))
              (eat-term-set-parameter
               eat-terminal 'input-function
               (lambda (term bytes)
                 (emacsvox-eat-test--finish-screen-burst)
                 (funcall send term bytes)))))
          '(:key up) '(:speech)
          (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "2.3" "/bin/run arg")
                  (emacsvox-eat-test--htop-row 26 "1.0" "worker data" t))
          '(:wait 100) '(:speech "run, PID 17, CPU 2.3 percent, memory 1.2 percent")
          '(:sent "\r\e[B\e[A")))))

(ert-deftest emacsvox-eat-htop-exit-after-reentry ()
  "Recognise a restored prompt after re-entry without retaining an old caller."
  (dolist (case '(command footer unmatched elsewhere unconfirmed silent))
    (ert-info ((format "Restored display %s" case))
      (let ((status (if (eq case 'footer) (format "\e[7m%-80s\e[m" "  0 work")
                      "[0] 0:work*")))
        (emacsvox-eat-test--replay
         80 7
         (list (concat "\e[?1049h\e[7;1H" status "\e[Hhost$ ")
               '(:wait 110) '(:speech)
               (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "0.0" "/bin/run arg") "")
               '(:wait 150)
               '(:speech "run, PID 17, CPU 0.0 percent, memory 1.2 percent")
               (lambda ()
                 (should-not (plist-get (plist-get emacsvox-eat--screen-snapshot :activity) :parent))
                 (when (eq case 'silent) (setq-local emacsvox-eat-prompt-feedback 'silent)))
               '(:key ?q)
               (pcase case
                 ('footer "\e[?25h\e[6;1H\e[Khost$ ")
                 ('unconfirmed "\e[?25h\e[6;1H\e[KAnswer> ")
                 ('elsewhere "\e[?25h\e[2;1H\e[Khost$ ")
                 ('unmatched "\e[?25h\e[H\e[Kother$ job\e[2;1H\e[Khost$ ")
                 (_ "\e[?25h\e[H\e[Khost$ job PRIVATE\e[2;1H\e[Khost$ "))
               '(:wait 150) (if (memq case '(command footer)) '(:speech "host$ ") '(:speech))
               '(:wait 1000) '(:speech) '(:sent "q")))))))

(ert-deftest emacsvox-eat-htop-resume-after-review-resizes ()
  "Read the next move and the original prompt after review splits and closes."
  (dolist (prompt '("host$ " "other$ "))
    (emacsvox-eat-test--replay
     80 6
     (append
      (emacsvox-eat-test--htop-start nil)
      (list '(:key down)
            (lambda () (emacsvox-eat-test--alternate-resize 5 80))
            (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 26 "2.0" "worker data") "" 5)
            '(:wait 120) '(:speech)
            (lambda () (emacsvox-eat-test--alternate-resize 6 80))
            (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 26 "3.0" "worker data") "")
            '(:wait 120) '(:speech)
            '(:key up)
            (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "2.0" "/bin/run arg") "")
            '(:wait 120) '(:speech "run, PID 17, CPU 2.0 percent, memory 1.2 percent")
            '(:key ?q) (concat "\e[?25h\e[?1049l\e[H\e[Jhost$ htop\r\nPRIVATE\r\n" prompt)
            '(:wait 120)
            (append '(:speech "Terminal application screen exited")
                    (when (equal prompt "host$ ") (list prompt)))
            '(:sent "\r\e[B\e[Aq"))))))

(ert-deftest emacsvox-eat-htop-resize-rechecks-window-and-selection ()
  "A caption can vanish while review closes. Avoid reopening the same item."
  (dolist (tool '(tmux screen))
    (dolist (change '(same window process partial-same partial-process))
      (ert-info ((format "Resizing %s, change %s" tool change))
        (let* ((start (if (eq tool 'tmux) "[0] 0:work*" "  0 work"))
               (status (if (eq change 'window)
                           (if (eq tool 'tmux) "[0] 1:work*" "  1 work")
                         start))
               (caption (if (eq tool 'tmux) status (concat "\e[7m" (format "%-80s" status) "\e[m")))
               (pid (if (memq change '(process partial-process)) 32 17)))
          (emacsvox-eat-test--replay
           80 7
           (append
            (emacsvox-eat-test--htop-start start)
            (list (lambda () (emacsvox-eat-test--alternate-resize 9 80)))
            (when (memq change '(partial-same partial-process))
              (list (concat "\e[2J\e[9;1H" caption (emacsvox-eat-test--htop "" "" 8))
                    '(:wait 90) '(:speech)))
            (list (concat "\e[2J\e[9;1H" caption
                          (emacsvox-eat-test--htop
                           (emacsvox-eat-test--htop-row pid "2.0" "/bin/run arg") "" 8))
                  '(:wait 120)
                  (if (memq change '(same partial-same)) '(:speech)
                    (list :speech (format "run, PID %d, CPU 2.0 percent, memory 1.2 percent" pid)))
                  '(:key down)
                  (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 26 "3.0" "worker data") "" 8)
                  '(:wait 120) '(:speech "worker, PID 26, CPU 3.0 percent, memory 1.2 percent")
                  '(:sent "\r\e[B")))))))))

(ert-deftest emacsvox-eat-htop-resize-recovery-expires ()
  "Input and a late repaint invalidate the association with a direct control."
  (dolist (interrupt '((:key ?x) (:wait 1500)))
    (emacsvox-eat-test--replay
     80 6
     (append
      (emacsvox-eat-test--htop-start nil)
      (list (lambda () (emacsvox-eat-test--alternate-resize 5 80))
            interrupt
            (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 26 "2.0" "worker data") "" 5)
            '(:wait 120) '(:speech)
            '(:key up)
            (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row 17 "1.0" "run") "" 5)
            '(:wait 120) '(:speech)
            (list :sent (if (eq (car interrupt) :key) "\rx\e[A" "\r\e[A")))))))

(ert-deftest emacsvox-eat-htop-refresh-during-quit ()
  "Do not lose a delivered quit when htop refreshes the same process."
  (dolist (changed '(nil t))
    (emacsvox-eat-test--replay
     80 7
     (append
      (emacsvox-eat-test--htop-start "[0] 0:work*")
      (list (lambda ()
              (emacsvox-eat-test--htop-interleave
               (list (emacsvox-eat-test--htop (emacsvox-eat-test--htop-row (if changed 26 17) "2.0" "/bin/run arg") ""))
               nil ?q))
            "\e[?25h\e[6;1H\e[Khost$ " '(:wait 110)
            (if changed '(:speech) '(:speech "host$ "))
            '(:wait 1000) '(:speech) '(:sent "\rq"))))))

(ert-deftest emacsvox-eat-htop-exit-respects-known-caller ()
  "A known caller must match even when another prompt replaces the footer."
  (emacsvox-eat-test--replay
   80 7
   (append
    (emacsvox-eat-test--htop-start "[0] 0:work*")
    (list '(:key ?q) "\e[?25h\e[6;1H\e[Kother$ "
          '(:wait 1000) '(:speech) '(:sent "\rq")))))

(provide 'emacsvox-eat-htop-tests)
;;; emacsvox-eat-htop-tests.el ends here
