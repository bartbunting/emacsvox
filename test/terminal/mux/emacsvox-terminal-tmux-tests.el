;;; emacsvox-terminal-tmux-tests.el --- tmux windows and controls  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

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
                 ('off (setq emacsvox-terminal--alternate-screen-output nil))
                 ('pause (setq emacsvox-terminal--interpretation-paused t))))
             '(:key ?\C-b) '(:key ?x)
             (concat (when (eq case 'hidden-cursor) "\e[?25l")
                     (emacsvox-eat-test--tmux-question
                      (pcase case ('partial "kill-pane 0? (y/")
                             ('hidden "kill-window \e[8msecret\e[28m? (y/n)")
                             (_ "kill-pane 0? (y/n)"))
                      (if (eq case 'wrong-row) 4 6)))
             (pcase case
               ('stop #'emacsvox-terminal--interrupt-interaction)
               ('focus (lambda ()
                         (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () nil)))
                           (emacsvox-terminal--check-foreground))))
               (_ '(:wait 10)))
             '(:wait 140) '(:speech) '(:icons) '(:sent "\C-bx"))))))

(ert-deftest emacsvox-eat-tmux-delayed-position ()
  "Keep the original window through a late reply and bound the wait for silence."
  (let ((split (emacsvox-eat-test--pane 'tmux-h '("host$ ") "other")))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 120) '(:speech)
           '(:key ?\C-b) '(:key ?n) '(:wait 145) '(:speech)
           "\e[2J\e[Hhost$ \e[12;1H[0] 1:build*\e[1;7H"
           '(:wait 100) '(:speech "Window 1, build")
           '(:key ?\C-b) '(:key ?p) '(:wait 95) '(:speech)
           split '(:wait 100) '(:speech "Window 0, bash, top pane")
           '(:key ?\C-b) '(:key ?o) '(:wait 15) "\e[1;7H" '(:wait 100) '(:speech)
           "\e[7;7H" '(:wait 100) '(:speech "Bottom pane, bash")
           '(:key ?\C-b) '(:key ?o) '(:wait 120) '(:speech)
           '(:wait 160) '(:speech "Next pane requested")
           '(:wait 500) '(:speech) '(:sent "\C-bn\C-bp\C-bo\C-bo")))))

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
                 ('off (setq emacsvox-terminal--alternate-screen-output nil))
                 ('pause (setq emacsvox-terminal--interpretation-paused t))))
             '(:key ?\C-b) (if (eq case 'double-prefix) '(:key ?\C-b) '(:wait 20))
             '(:key ?o)
             (pcase case
               ('changed "o")
               ('interrupted '(:key ?x))
               ('stop #'emacsvox-terminal--interrupt-interaction)
               ('focus (lambda ()
                         (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () nil)))
                           (emacsvox-terminal--check-foreground))))
               (_ '(:wait 10)))
             '(:wait 130) (if (eq case 'changed) '(:speech ?o) '(:speech)))))))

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

(ert-deftest emacsvox-eat-tmux-typing-preferences ()
  "Echo a confirmed group once, respecting word and character echo."
  (dolist (case '((nil nil "logs x") (t nil "logs x" "s x")
                  (nil t "logs x" "logs") (t t "logs x" "logs x")
                  ;; The last key agrees but an earlier character changed.
                  (t t "logz x")))
    (ert-info ((format "Typing preferences %S" case))
      (emacsvox-eat-test--replay
       41 6
       (list "\e[?1049h\e[6;1H[main] 0:log*\e[Hwork$ " '(:wait 100) '(:speech)
             (lambda () (setq-local emacsvox-character-echo (car case)
                                    emacsvox-word-echo (cadr case)))
             '(:key ?\C-b) '(:key ?,) (emacsvox-eat-test--tmux-field "(rename-window) log")
             '(:wait 100) '(:speech "Rename window, log")
             '(:key ?s) '(:key ?\s) '(:key ?x)
             (emacsvox-eat-test--tmux-field "(rename-window) logs") '(:speech)
             (emacsvox-eat-test--tmux-field (concat "(rename-window) " (nth 2 case)))
             '(:wait 110) (cons :speech (nthcdr 3 case)))))))

(ert-deftest emacsvox-eat-tmux-field-with-output-off ()
  "Turning off alternate output still allows verified field editing."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
         (lambda () (setq emacsvox-terminal--alternate-screen-output nil))
         '(:key ?\C-b) '(:key ?$) (emacsvox-eat-test--tmux-field "(rename-session) 0")
         '(:wait 100) '(:speech) '(:icons)
         '(:key ?x) (emacsvox-eat-test--tmux-field "(rename-session) 0x")
         '(:wait 100) '(:speech ?x))))

(ert-deftest emacsvox-eat-tmux-command-errors-and-echo-off ()
  "With editing off keep the prompt and visible errors, without speaking typed text."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:logs*\e[Hwork$ " '(:wait 100) '(:speech)
         (lambda () (setq emacsvox-terminal--alternate-screen-editing nil))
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
           '(:key ?\C-b) '(:key ?r) #'emacsvox-terminal--interrupt-interaction '(:wait 120) '(:speech)
           '(:key ?\C-b) '(:key ?\C-b) '(:key ?r) '(:wait 120) '(:speech)
           '(:sent "\C-br\C-br\C-br\C-bE\C-br\C-b\C-br")))))

(ert-deftest emacsvox-eat-tmux-failed-send-drops-the-prefix ()
  "A failed command must not turn the next ordinary key into a tmux request."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[build] 0:logs*\e[Hwork$ " '(:wait 110) '(:speech)
         '(:key ?\C-b)
         (lambda ()
           (should-error (emacsvox-terminal--deliver-input
                          1 ?r (lambda () (signal 'file-error '("Interrupted send"))))
                         :type 'file-error))
         '(:key ?r) '(:wait 110) '(:speech)
         '(:key ?\C-b) '(:key ?r) '(:wait 110) '(:speech "Refresh requested")
         '(:sent "\C-br\C-br"))))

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
               (pcase case ('stopped #'emacsvox-terminal--interrupt-interaction)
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
                 ('off (setq emacsvox-terminal--alternate-screen-output nil))
                 ('protected (setq emacsvox-terminal--secure-input-active-p t))
                 ('pause (setq emacsvox-terminal--interpretation-paused t))
                 ('stop (emacsvox-terminal--interrupt-interaction))
                 ('focus (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () nil)))
                           (emacsvox-terminal--check-foreground)))))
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
                 (should (string-match-p "tmux window 0" (emacsvox-terminal--explain-view)))
                 (when split
                   (should (equal (plist-get emacsvox-terminal--screen-snapshot :size)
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
                 ('output (setq emacsvox-terminal--alternate-screen-output nil))
                 ('foreground (setq emacsvox-eat-autospeak nil))
                 ('unknown (setq emacsvox-terminal--alternate-screen-output t))))
             '(:key ?\C-b) '(:key ?n)
             (concat (unless (eq case 'visible-cursor) "\e[?25l")
                     (if (eq case 'wrong-row) "\e[4;1H" "\e[6;1H")
                     (format "%-41s" (if (eq case 'arbitrary) "No next window PRIVATE" "No next window"))
                     "\e[1;7H")
             (lambda () (when (eq case 'stop) (emacsvox-terminal--interrupt-interaction)))
             ;; An unrelated repaint can keep the position request pending.
             '(:wait 350) '(:speech) '(:sent "\C-bn"))))))

(ert-deftest emacsvox-eat-tmux-only-the-final-position ()
  "A transient cursor, a change of focus or new input can displace a move."
  (emacsvox-eat-test--replay
   41 12
   (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ ") "private"))
         '(:wait 100) '(:speech)
         "\e[7;7H" '(:wait 10) "\e[1;7H" '(:wait 100) '(:speech)
         "\e[7;7H" '(:wait 10)
         (lambda ()
           (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () nil)))
             (emacsvox-terminal--check-foreground)))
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
                 ('output (setq emacsvox-terminal--alternate-screen-output nil))
                 ('pause (setq emacsvox-terminal--interpretation-paused t))))
             '(:key ?\C-b) '(:key ?o) "\e[7;7H" '(:wait 10)
             (lambda ()
               (when (eq case 'stop)
                 (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command)))
               (setq emacsvox-eat-autospeak t emacsvox-terminal--interpretation-paused nil
                     emacsvox-terminal--alternate-screen-output 'automatic))
             '(:wait 120) "\e[Hchanged\e[7;7H" '(:wait 100) '(:speech)
             '(:sent "\C-bo"))))))

(provide 'emacsvox-terminal-tmux-tests)
;;; emacsvox-terminal-tmux-tests.el ends here
