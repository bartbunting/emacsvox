;;; emacsvox-terminal-scenarios.el --- Shared terminal speech checks  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Pass the same bytes, keys and expectations to each emulator.  The
;; driver starts a fresh, selected terminal of the requested size.
;; These are synthetic displays.  No shell or multiplexer is required.

;;; Code:

(require 'emacsvox-terminal-test-support)

(defun emacsvox-terminal-test--enter (layout)
  "Start LAYOUT at a prompt so both terminals observe the screen change."
  (unless (eq layout 'direct)
    (list (format "lab$ %s" layout) '(:wait 100)
          (list :speech (format "lab$ %s" layout))
          '(:key ?\r) '(:sent "\r"))))

(defun emacsvox-terminal-test--shell (replay steps)
  "Run STEPS with REPLAY directly, in tmux and in GNU Screen.
STEPS receives the visible status row, or nil for the ordinary grid."
  (let ((emacsvox-eat-autospeak t)
        (emacsvox-eat-prompt-feedback 'text)
        (emacsvox-eat-verbosity 'normal))
    (dolist (layout '(direct tmux screen))
      (ert-info ((format "Layout %s" layout))
        (let ((status (pcase layout
                        ('tmux "[0] 0:shell*")
                        ('screen (concat "\e[7m" (format "%-48s" "0 shell") "\e[m")))))
          ;; Keep seven application rows in every layout.
          (funcall replay 48 (if status 8 7)
                   (append
                    (emacsvox-terminal-test--enter layout)
                    (list (concat (when status (concat "\e[?1049h\e[8;1H" status "\e[H"))
                                  "host$ ")
                          '(:wait 100)
                          (if status '(:speech "Terminal application screen entered")
                            '(:speech "host$ ")))
                    (funcall steps status))))))))

(defun emacsvox-terminal-test--command (replay command steps)
  "Type COMMAND and check its echo before running STEPS with REPLAY."
  (emacsvox-terminal-test--shell
   replay
   (lambda (status)
     (append (mapcar (lambda (key) (list :key key)) command)
             (list command '(:wait 100) (list :speech command)
                   '(:key ?\r) (list :sent (concat command "\r")))
             (funcall steps status)))))

(defun emacsvox-terminal-test--top (replay)
  "Use REPLAY to follow top even after Right hides the PID."
  (emacsvox-terminal-test--command
   replay "top"
   (lambda (_status)
     (list (concat "\r\n\e[?25l\e[Htop - 09:18:24 up 2 days\e[K\r\n"
                   "Tasks: 30 total, 1 running\r\n\r\n"
                   "\e[7m    PID  %CPU %MEM COMMAND\e[m\r\n"
                   "     42 124.5  0.4 /bin/one arg\r\n     26   1.2  0.5 two")
           '(:wait 120)
           '(:speech "Top, 30 tasks, 1 running. one, PID 42, CPU 124.5 percent, memory 0.4 percent")
           "\e[5;1H     42   4.3  0.4 /bin/one arg\e[6;1H" '(:wait 500) '(:speech)
           '(:key down) "\e[5;1H     26   1.2  0.5 two\e[K\e[6;1H\e[K"
           '(:wait 120) '(:speech "two, PID 26, CPU 1.2 percent, memory 0.5 percent")
           '(:key right) "\e[4;1H %CPU %MEM COMMAND\e[K\r\n  1.2  0.5 two\e[K"
           '(:wait 120) '(:speech "First column, CPU percent")
           '(:key up) "\e[5;1H124.5  0.4 /bin/one arg\e[K"
           '(:wait 120) '(:speech "one, CPU 124.5 percent, memory 0.4 percent")
           #'emacsvox-eat-speak-active-area
           '(:speech "/bin/one arg, CPU 124.5 percent, memory 0.4 percent")
           '(:key left) "\e[4;1H    PID  %CPU %MEM COMMAND\e[K\r\n     42 124.5  0.4 /bin/one arg\e[K"
           '(:wait 120) '(:speech "First column, PID")
           '(:sent "\e[B\e[C\e[A\e[D")))))

(defun emacsvox-terminal-test--visible-progress (replay)
  "Use REPLAY to check milestones, review and an intervening question."
  (emacsvox-terminal-test--command
   replay "build"
   (lambda (status)
     (list "\r\nProgress 10%" '(:wait 400) '(:speech "10 percent")
           "\rProgress 12%" '(:wait 400) '(:speech)
           (lambda () (execute-kbd-macro (kbd "C-e q t")))
           '(:speech "Retained terminal status: 12 percent")
           "\rProgress 25%" '(:wait 150) '(:speech)
           "\r\e[KProgress: [ 40%] [####......]" '(:wait 150) '(:speech)
           '(:wait 800) '(:speech "40 percent")
           "\r\e[KProgress 60%" '(:wait 100) '(:speech)
           "\r\e[KContinue? " '(:wait 1900)
           (list :speech (if status "Continue?" "Continue? ")) '(:sent "")))))

(defun emacsvox-terminal-test--clear (replay)
  "Use REPLAY to check a prompt drawn in parts after clear."
  (emacsvox-terminal-test--command
   replay "clear"
   (lambda (status)
     (list "\r\n\e[?2004l\r" '(:wait 180) '(:speech)
           (if status "\e[H\e[K\e[2;1H\e[K\e[H" "\e[H\e[2J") '(:wait 180) '(:speech)
           "\e[?2004hhos" '(:wait 180) '(:speech)
           "t$ " '(:wait 180) '(:speech "host$ ")
           "\rhost$ " '(:wait 400) '(:speech) '(:sent "")))))

(defun emacsvox-terminal-test--paste (replay)
  "Use REPLAY to check paste echoes and review of a multiline reply.
A pane can mix more input into the same redraw.  Only the main grid
has a verified boundary for automatic speech after a multiline paste."
  (emacsvox-terminal-test--shell
   replay
   (lambda (status)
     (append
      '("\e[?2004h" (:paste "first\nsecond") (:sent "\e[200~first\nsecond\e[201~")
        "first\r\nsecond" (:wait 150) (:speech)
        (:key ?\r) (:sent "\r")
        "\r\nanswer\r\n" (:wait 400))
      (if status
          (list '(:speech) #'emacsvox-eat-speak-active-area
                '(:speech "host$ first\nsecond\nanswer"))
        '((:speech "answer")))))))

(defun emacsvox-terminal-test--top-in-a-pane (replay)
  "Use REPLAY to check top when the hidden cursor finishes on the divider."
  (let ((header "    PID USER      PR  NI    VIRT    RES    SHR S  %CPU")
        (first  "     21 user      20   0   17652   8720   7456 S  12.3")
        (second "     22 user      20   0   17652   8720   7456 S   2.0"))
    (dolist (layout '(tmux screen))
      (ert-info ((format "Split %s" layout))
        (let* ((gnu (eq layout 'screen))
               (bar (if gnu "\e[7m \e[m" "│"))
               (status (if gnu (format "\e[7m%-48s%-47s\e[m" "   0 shell" "   1 shell")
                         "[0] 0:bash*")))
          (cl-labels
              ((pane (rows)
                 (cl-loop for i from 1 to 5
                          concat (format "\e[%d;1H%-47s%sINACTIVE" i (or (pop rows) "") bar)))
               (table (row start end)
                 (concat "\e[?25l"
                         (pane (list "top - 10:24:52 up 2 days" "Tasks:  30 total,   1 running,"
                                     (substring header start end) (substring row start end)
                                     (substring second start end)))
                         ;; Screen stops inside its region.  tmux can
                         ;; finish the last cell on the divider.
                         (if gnu "\e[5;47H" "\e[5;48H"))))
            (funcall
             replay 95 6
             (append
              (emacsvox-terminal-test--enter layout)
              (list (concat "\e[?1049h" (pane '("host$ top")) "\e[6;1H" status "\e[1;10H")
                    '(:wait 100) '(:speech) '(:key 13)
                    (table first 0 46) '(:wait 120) '(:speech "Top, 30 tasks, 1 running. PID 21")
                    '(:key right) (table first 8 54) '(:wait 120) '(:speech "First column, User")
                    '(:key down) (table second 8 54) '(:wait 120) '(:speech "User user, CPU 2.0 percent")
                    #'emacsvox-eat-speak-active-area (list :speech (substring second 8 54))
                    '(:key up) (table first 8 54) '(:wait 120) '(:speech "User user, CPU 12.3 percent")
                    '(:key left) (table first 0 46) '(:wait 120) '(:speech "First column, PID")
                    '(:sent "\r\e[C\e[B\e[A\e[D"))))))))))

(defun emacsvox-terminal-test--confirmation (replay)
  "Check question and cancel cues with REPLAY, including review by key.
Repainting a question must neither repeat the cue nor answer it."
  (dolist (layout '(tmux screen))
    (ert-info ((format "Confirmation in %s" layout))
      (let* ((gnu (eq layout 'screen))
             (keys (if gnu "\C-ak" "\C-bx"))
             (bar (if gnu (format "\e[7;1H\e[K\e[8;1H\e[7m%-48s\e[m\e[1;7H" "   0 shell")
                    "\e[8;1H[0] 0:shell*\e[K\e[1;7H"))
             (question (if gnu "\e[7;1H\e[7mReally kill this window [y/n]\e[m"
                         (format "\e[8;1H\e[30;43m%-48s\e[m\e[8;20H" "kill-pane 0? (y/n)")))
             (speech (if gnu "Kill this window? y for yes, n for no."
                       "Kill pane 0? Lowercase y for yes, n for no.")))
        (funcall
         replay 48 8
         (append
          (emacsvox-terminal-test--enter layout)
          (list (concat "\e[?1049hhost$ " bar) '(:wait 110)
                '(:speech "Terminal application screen entered") '(:icons open-object)
                (list :key (aref keys 0)) (list :key (aref keys 1)) question
                '(:wait 110) (list :speech speech)
                (list :icons (if gnu 'ask-question 'ask-short-question))
                question '(:wait 110) '(:speech) '(:icons)
                (lambda () (execute-kbd-macro (kbd "C-e q b")))
                (list :speech speech) (list :sent keys)
                '(:key ?n) bar '(:wait 110) '(:speech "Cancelled")
                '(:icons n-answer) '(:sent "n"))))))))

(defun emacsvox-terminal-test--wrapped-output (replay)
  "Check a soft wrap on the main grid and explicit pane rows with REPLAY."
  (emacsvox-terminal-test--command
   replay "show"
   (lambda (status)
     (let ((full (make-string 48 ?a)))
       (list (concat "\r\n" full)
             ;; A multiplexer can paint the next row independently.
             (concat (when status "\e[3;1H") "tail\r\nend\r\nhost$ ")
             '(:wait 450)
             (if status (list :speech (concat full "\ntail\nend") "host$ ")
               (list :speech (concat full "tail\nend\nhost$ ")))
             '(:sent ""))))))

(defun emacsvox-terminal-test--editing (replay)
  "Use REPLAY to check Tab completion and shell history in both directions."
  (emacsvox-terminal-test--shell
   replay
   (lambda (_status)
     '((:key ?c) (:key ?d) (:key ?\s) (:key ?s) (:key ?r)
       "cd sr" (:wait 100) (:speech "cd sr")
       (:key ?\t) "c/" (:wait 100) (:speech "src/")
       (:key up) "\rhost$ echo previous\e[K" (:wait 100) (:speech "echo previous")
       (:key down) "\rhost$ cd src/\e[K" (:wait 100) (:speech "cd src/")
       (:sent "cd sr\t\e[A\e[B")))))

(defun emacsvox-terminal-test--pager (replay)
  "Use REPLAY to read the opening page, one new line and the next page."
  (emacsvox-terminal-test--command
   replay "less notes"
   (lambda (status)
     (list (concat (unless status "\r\n\e[?1049h")
                   "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\nfive\r\nsix\r\n:")
           '(:wait 100) '(:speech "one\ntwo\nthree\nfour\nfive\nsix")
           '(:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\nsix\e[K\r\nseven\e[K\r\n:"
           '(:wait 100) '(:speech "seven")
           '(:key ?\s) "\e[Ha\e[K\r\nb\e[K\r\nc\e[K\r\nd\e[K\r\ne\e[K\r\nf\e[K\r\n:"
           '(:wait 100) '(:speech "a\nb\nc\nd\ne\nf") '(:sent "\r ")))))

(defun emacsvox-terminal-test--finder (replay)
  "Use REPLAY to recognise a styled query and follow the selected result."
  (emacsvox-terminal-test--command
   replay "pick"
   (lambda (status)
     (list (concat (if status "\e[H\e[K" "\r\n\e[?1049h")
                   "\e[3;1H▌ beta\r\n▌ \e[7malpha\e[m"
                   "\r\n  2/2 ────────────\r\n\e[1m>\e[m ")
           '(:wait 120) '(:speech "alpha, 2 matches")
           '(:key up) "\e[3;1H▌ \e[7mbeta\e[m\r\n▌ alpha\e[6;3H"
           '(:wait 120) '(:speech "beta") '(:sent "\e[A")))))

(defun emacsvox-terminal-test--extra-reader (replay)
  "Use REPLAY to exercise one additional reader with no terminal-specific code."
  (let* ((load-path (cons (file-name-directory (symbol-file #'emacsvox-terminal-test--extra-reader))
                          load-path))
         (reader '(sample :library emacsvox-terminal-sample
                          :label "Sample" :reason sample-choice
                          :observe emacsvox-terminal-sample--observe
                          :key emacsvox-terminal-sample--key
                          :result emacsvox-terminal-sample--result
                          :describe emacsvox-terminal-sample--describe
                          :explanations ((sample-choice . "Selection confirmed"))))
         (emacsvox-eat--readers (cons reader emacsvox-eat--readers)))
    (emacsvox-eat--load-reader (cdr reader))
    (should-not (emacsvox-eat--profile-reader 'sample))
    (emacsvox-terminal-test--command
     replay "demo"
     (lambda (status)
       (list (concat (unless status "\r\n\e[?1049h")
                     "\e[HSample list\e[K\r\n> One\r\n  Two")
             '(:wait 120) '(:speech "One")
             '(:key down) "\e[2;1H  One" '(:wait 80) '(:speech)
             "\e[3;1H> Two" '(:wait 120) '(:speech "Two")
             (lambda ()
               (should (string-suffix-p "Sample. Selection confirmed" (emacsvox-eat--explain-view))))
             (lambda () (execute-kbd-macro (kbd "C-e q b")))
             '(:speech "Selected Two") '(:sent "\e[B"))))))

(defmacro emacsvox-terminal-test--define-suite (prefix replay)
  "Register each shared scenario as an ERT test under PREFIX using REPLAY."
  (cons
   'progn
   (mapcar
    (lambda (scenario)
      (let* ((suffix (string-remove-prefix "emacsvox-terminal-test--" (symbol-name scenario)))
             (name (intern (format "%s-%s" prefix suffix))))
        `(ert-deftest ,name ()
           (,scenario ,replay))))
    '(emacsvox-terminal-test--clear
      emacsvox-terminal-test--confirmation
      emacsvox-terminal-test--editing
      emacsvox-terminal-test--extra-reader
      emacsvox-terminal-test--finder
      emacsvox-terminal-test--pager
      emacsvox-terminal-test--paste
      emacsvox-terminal-test--top
      emacsvox-terminal-test--top-in-a-pane
      emacsvox-terminal-test--visible-progress
      emacsvox-terminal-test--wrapped-output))))

(provide 'emacsvox-terminal-scenarios)
;;; emacsvox-terminal-scenarios.el ends here
