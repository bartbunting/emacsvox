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

(defun emacsvox-terminal-test--shell (replay steps &optional layouts)
  "Run STEPS with REPLAY directly, in tmux and in GNU Screen.
STEPS receives the visible status row, or nil for the ordinary grid.
Use LAYOUTS to check a subset of the displays."
  (let ((emacsvox-eat-autospeak t)
        (emacsvox-eat-prompt-feedback 'text)
        (emacsvox-eat-verbosity 'normal))
    (dolist (layout (or layouts '(direct tmux screen)))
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

(defun emacsvox-terminal-test--results (replay)
  "Check output history with REPLAY, including a question and a clear."
  (emacsvox-terminal-test--command
   replay "build"
   (lambda (_status)
     (list "\r\nready\r\nContinue? " '(:wait 300)
           '(:key ?y) "y" '(:wait 100) '(:key 13) "\r\ncompleted\r\nhost$ " '(:wait 300)
           (lambda ()
             (let ((views (emacsvox-terminal--result-views)))
               (should (= 1 (length views)))
               (should-not (plist-get (car views) :running))
               (should (equal (plist-get (car views) :rows) '("ready" "Continue?" "completed")))))
           "clear" '(:wait 100) '(:key 13)
           "\e[H\e[2Khost$ \e[2;1H\e[2K\e[3;1H\e[2K\e[4;1H\e[2K\e[5;1H\e[2K\e[1;7H"
           '(:wait 200)
           (lambda ()
             (let ((views (emacsvox-terminal--result-views)))
               (should (= 2 (length views)))
               (should-not (plist-get (car views) :running))
               (should-not (plist-get (car views) :rows))))
           '(:sent "y\r\r")))))

(defun emacsvox-terminal-test--results-mixed (replay)
  "Stop at further input in one repaint, with or without earlier output."
  (dolist (running '(nil t))
    (emacsvox-terminal-test--shell
     replay
     (lambda (_status)
       (append
        '("task" (:wait 130) (:key 13) "\r\n")
        (when running '("started\r\n" (:wait 400) (:speech "started")))
        (list "one\r\nhost$ further input\r\nunrelated\r\nhost$ "
              '(:wait 400) '(:speech)
              (lambda ()
                (let ((view (car (emacsvox-terminal--result-views))))
                  (should-not (plist-get view :running))
                  (should (equal (plist-get view :rows)
                                 (if running '("started" "one" nil) '("one" nil))))
                  ;; Ordinary screen review still has every visible row.
                  (should (member "unrelated" (plist-get emacsvox-terminal--screen-snapshot :rows)))))
              "next" '(:wait 130) '(:key 13)
              ;; At the bottom, repaint the seven rows above the status.
              (if running
                  (concat "\e[H\e[Kstarted\r\n\e[Kone\r\n\e[Khost$ further input\r\n"
                          "\e[Kunrelated\r\n\e[Khost$ next\r\n\e[Kconfirmed\r\n\e[Khost$ ")
                "\r\nconfirmed\r\nhost$ ")
              '(:wait 300)
              '(:speech "confirmed" "host$ ")
              (lambda ()
                (should (equal '("confirmed") (plist-get (car (emacsvox-terminal--result-views)) :rows))))
              '(:sent "\r\r"))))
     '(tmux screen))))

(defun emacsvox-terminal-test--results-after-gap (replay)
  "Keep the visible tail for REPLAY without speaking an unverified redraw."
  (emacsvox-terminal-test--shell
   replay
   (lambda (_status)
     (list "task" '(:wait 120) '(:key 13)
           "\r\nstarted\r\n" '(:wait 400) '(:speech "started")
           "\e[H\e[K1\r\n\e[K2\r\n3\r\n4\r\n5\r\n6\r\nhost$ "
           '(:wait 400) '(:speech)
           (lambda ()
             (let ((view (car (emacsvox-terminal--result-views))))
               (should-not (plist-get view :running))
               (should (equal (plist-get view :rows) '("started" nil "1" "2" "3" "4" "5" "6")))))
           '(:sent "\r")))
   '(tmux screen)))

(defun emacsvox-terminal-test--results-nested-exchange (replay)
  "Use REPLAY to distinguish a swap from repeated output in a nested split."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (ert-info ((symbol-name layout))
      (let* ((height (if (memq layout '(tmux-v screen-v)) 7 13))
             (outer (if (memq layout '(tmux-h tmux-v))
                        (format "\e[7m%-41s\e[m" "0 outer")
                      "[outer] 0:work*"))
             (other '("other$ "))
             (first '("host$ job" "alpha" "host$ "))
             (second '("host$ job" "bravo" "host$ "))
             (check (lambda (text)
                      (should (equal (list (list text))
                                     (mapcar (lambda (v) (plist-get v :rows))
                                             (emacsvox-terminal--result-views)))))))
        (funcall
         replay 41 height
         (list (concat (format "\e[?1049h\e[%d;1H%s" height outer)
                       (emacsvox-terminal-test--pane layout '("host$ job") other))
               '(:wait 100) '(:key 13) (emacsvox-terminal-test--pane layout first other) '(:wait 120)
               ;; The first shell moves to a previously unused position.
               (emacsvox-terminal-test--pane layout first other t) '(:wait 100)
               (lambda () (funcall check "alpha"))
               (emacsvox-terminal-test--pane layout '("host$ job") first t) '(:wait 100) '(:key 13)
               (emacsvox-terminal-test--pane layout second first t) '(:wait 100)
               (lambda () (funcall check "bravo"))
               ;; Both positions now show the same rows.
               (emacsvox-terminal-test--pane layout first first t) '(:wait 100)
               (lambda () (should-not (emacsvox-terminal--result-views)))
               (emacsvox-terminal-test--pane layout first second t) '(:wait 100)
               (lambda () (funcall check "alpha"))
               '(:sent "\r\r")))))))

(defun emacsvox-terminal-test--results-no-newline (replay)
  "Keep the next reply separate after a result with no final line break."
  (emacsvox-terminal-test--command
   replay "printf short"
   (lambda (_status)
     (list "\r\nshort" '(:wait 120) "host$ " '(:wait 300)
           '(:speech "short" "host$ ")
           "echo hello" '(:wait 100) '(:key 13)
           "\r\nhello\r\nhost$ " '(:wait 300)
           (lambda ()
             (should (equal (mapcar (lambda (v) (plist-get v :rows)) (emacsvox-terminal--result-views))
                            '(("hello") ("short")))))
           "printf more" '(:wait 100) '(:key 13) "\r\nmorehost$ " '(:wait 120)
           '(:key 13) "\r\nhost$ " '(:wait 120)
           (lambda ()
             (let ((views (emacsvox-terminal--result-views)))
               (should (= 3 (length views)))
               (should (equal (plist-get (car views) :rows) '("more")))))
           '(:sent "\r\r\r")))))

(defun emacsvox-terminal-test--joined-prompt-feedback (replay)
  "Read the last reply once and apply the prompt preference with REPLAY."
  (dolist (mode '(text earcon silent))
    (ert-info ((symbol-name mode))
      (emacsvox-terminal-test--command
       replay "printf short"
       (lambda (_status)
         (list (lambda () (setq-local emacsvox-eat-prompt-feedback mode))
               "\r\nshorthost$ " '(:wait 5) "\rshorthost$ " '(:wait 350)
               (pcase mode
                 ('text '(:speech "short" "host$ "))
                 ('earcon '(:speech "short" ready))
                 ('silent '(:speech "short")))
               '(:wait 1100) '(:speech)
               (lambda ()
                 (should (equal '("short") (plist-get (car (emacsvox-terminal--result-views)) :rows))))))))))

(defun emacsvox-terminal-test--results-wrapped (replay)
  "Keep a wrapped final line when the prompt follows it without a newline."
  (dolist (length '(53 48 46))
    (ert-info ((format "Final line length %d" length))
      (let ((text (make-string length ?a)))
        (funcall replay 48 8
                 (list "host$ task" '(:wait 150) '(:key 13)
                       (concat "\r\nfirst\r\n" text) '(:wait 150)
                       "host$ " '(:wait 150)
                       (lambda ()
                         (let ((view (car (emacsvox-terminal--result-views))))
                           (should (equal (plist-get view :rows) (list "first" text)))
                           (should-not (plist-get view :running))))
                       "echo next" '(:wait 150) '(:key 13) "\r\nnext\r\nhost$ " '(:wait 150)
                       (lambda ()
                         (let ((view (car (emacsvox-terminal--result-views))))
                           (should (equal (plist-get view :rows) '("next")))
                           (should-not (plist-get view :running))))
                       '(:sent "\r\r")))))))

(defun emacsvox-terminal-test--results-while-paused (replay)
  "Review a reply with REPLAY when Return precedes the echo and speech is paused."
  (emacsvox-terminal-test--shell
   replay
   (lambda (_status)
     (list #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech paused")
           '(:key ?x) '(:key 13) "x\r\nreply\r\nhost$ " '(:wait 150) '(:speech)
           '(:key 13) "\r\nhost$ " '(:wait 150) '(:speech)
           (lambda ()
             (let ((views (emacsvox-terminal--result-views)))
               (should (= 1 (length views)))
               (should (equal (plist-get (car views) :rows) '("reply")))
               (should-not (plist-get (car views) :running))))
           '(:sent "x\r\r")))))

(defun emacsvox-terminal-test--results-protected (replay)
  "Keep a protected reply out of command review with REPLAY."
  (funcall replay 48 7
           (list "host$ task" '(:wait 120) '(:key 13)
                 "\r\nstart\r\nSecure input> " '(:wait 200)
                 (lambda () (should (emacsvox-terminal--result-views)))
                 '(:password "sample 42%") "sample " '(:wait 100)
                 "42%\r\nWelcome\r\nhost$ " '(:wait 200)
                 (lambda ()
                   (should-not emacsvox-terminal--result-pending)
                   (should-not emacsvox-terminal--result-history))
                 '(:sent "\rsample 42%\r"))))

(defun emacsvox-terminal-test--region-reply-after-repaint (replay)
  "Close a pane reply only at its prompt after repainting earlier fields."
  (dolist (replace '(nil t))
    (emacsvox-terminal-test--shell
     replay
     (lambda (_status)
       (list "fields" '(:wait 120) '(:key 13)
             "\r\nA one\r\nB sky\r\n" '(:wait 400) '(:speech "A one\nB sky")
             ;; Replacing the command invalidates even a later identical echo.
             (concat (when replace "\e[Hhost$ others") "\e[3;1HB sea\e[4;1H")
             '(:wait 200) '(:speech)
             "\e[Hhost$ fields\e[4;1Helse$ " '(:wait 200) '(:speech)
             (lambda () (should (plist-get (car (emacsvox-terminal--result-views)) :running)))
             "\e[2;1HA two\e[4;1Htext host$ " '(:wait 200) '(:speech)
             (lambda () (should (plist-get (car (emacsvox-terminal--result-views)) :running)))
             "\e[4;1H\e[Khost$ " '(:wait 200) '(:speech)
             (lambda ()
               (let ((view (car (emacsvox-terminal--result-views))))
                 (should (eq replace (plist-get view :running)))
                 (should (equal (plist-get view :rows)
                                (if replace '("A one" "B sky") '("A one" "B sky" nil))))))
             '(:sent "\r")))
     '(tmux screen))))

(defun emacsvox-terminal-test--region-review (replay)
  "Use REPLAY to read and copy cells without touching terminal input."
  (let ((kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil)
        (interprogram-paste-function nil) review)
    (funcall replay 32 3
             (list (lambda () (setq-local emacsvox-eat-autospeak nil))
                   "A red tail\r\nB sky end\r\nhost$ " '(:wait 200) '(:speech)
                   (lambda ()
                     (should (eq (key-binding (kbd "C-e q g d")) 'emacsvox-terminal-define-region))
                     (should-error (emacsvox-terminal-define-region 1 1 0 2 5) :type 'user-error)
                     (emacsvox-terminal-define-region 1 2 5 1 3)
                     (execute-kbd-macro (kbd "C-e q g 1")))
                   '(:speech "Region 1. Row 1, column 3 to row 2, column 5" "red\nsky")
                   (lambda ()
                     (setq review (save-window-excursion (emacsvox-eat-review-screen))))
                   "\e[1;3Hnew\e[3;7H" '(:wait 200)
                   (lambda ()
                     (with-current-buffer review
                       (should (eq (key-binding (kbd "C-e q g c")) 'emacsvox-terminal-copy-region))
                       (emacsvox-terminal-copy-region 1)
                       (should (equal (car kill-ring) "red\nsky"))
                       (emacsvox-terminal-speak-region 1))
                     (emacsvox-terminal-speak-region 1))
                   '(:speech "Frozen screen review opened. Terminal row 3 of 3, captured cursor: host$ "
                             "Copied region 1" "red\nsky" "new\nsky")
                   (lambda ()
                     (with-current-buffer review
                       (let ((transient-mark-mode t))
                         (goto-char (+ 2 (point-min)))
                         (push-mark nil t t)
                         (forward-line 1)
                         (forward-char 4)
                         (cl-letf (((symbol-function 'read-number) (lambda (&rest _) 2))
                                   ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
                           (call-interactively #'emacsvox-terminal-define-region)))
                       (emacsvox-terminal-speak-region 2))
                     (let ((emacsvox-terminal--secure-input-active-p t))
                       (should-error (emacsvox-terminal-copy-region 1) :type 'user-error))
                     (should (equal (car kill-ring) "red\nsky")))
                   '(:speech "Region 2. Row 1, column 3 to row 2, column 5" "red\nsky")
                   '(:sent "")))))

(defun emacsvox-terminal-test--region-monitoring (replay)
  "Use REPLAY to monitor status rows while the cursor stays at the prompt."
  (funcall replay 32 6
           (list "A one\r\nB sky\r\nhost$ " '(:wait 200)
                 (lambda ()
                   (emacsvox-terminal-define-region 1 1 3 1 5)
                   (emacsvox-terminal-define-region 2 2 3 2 5)
                   (emacsvox-terminal-set-filter-region 1))
                 '(:speech "A one\nB sky\nhost$ "
                           "Region 1. Row 1, column 3 to row 1, column 5"
                           "Region 2. Row 2, column 3 to row 2, column 5" "Filter region 1")
                 "\e[2;3Hsea\e[3;7H" '(:wait 300) '(:speech)
                 "\e[2;3Hsky\e[1;3Htwo more\e[3;7H" '(:wait 300) '(:speech "two")
                 "\e[1;6H tail\e[3;7H" '(:wait 300) '(:speech)
                 (lambda () (emacsvox-terminal-set-focus-region 2)) '(:speech "Focus region 2")
                 "\e[2;3Hsea\e[3;7H" '(:wait 200) '(:speech)
                 "\e[1;3Hsix\e[3;7H" '(:wait 200) '(:speech "sea")
                 "\e[1;3Hone" '(:wait 10) "\e[1;3Hsix\e[3;7H" '(:wait 300) '(:speech)
                 (lambda () (emacsvox-terminal-set-filter-region 0)) '(:speech "Filter off")
                 "\e[1;3Hten\e[3;7H" '(:wait 300) '(:speech)
                 "\e[2;3Hsun\e[3;7H" '(:wait 300) '(:speech "sun")
                 (lambda ()
                   (execute-kbd-macro (kbd "C-e q g 0"))
                   (execute-kbd-macro (kbd "C-e q g 1")))
                 '(:speech "Region monitoring off" "ten")
                 '(:key ?\r) '(:sent "\r") "\r\nfresh\r\n" '(:wait 300) '(:speech "fresh"))))

(defun emacsvox-terminal-test--region-resume (replay)
  "Use REPLAY to read the first reply after monitoring a status display."
  (emacsvox-terminal-test--shell
   replay
   (lambda (_status)
     (list "fields" '(:wait 250) '(:speech "fields") '(:key 13)
           "\r\nA one\r\nB sky\r\n" '(:wait 250) '(:speech "A one\nB sky")
           (lambda ()
             (emacsvox-terminal--record-region 1 '(2 . 1) '(4 . 1))
             (emacsvox-terminal-set-filter-region 1))
           '(:speech "Filter region 1")
           ;; Move to column six on an empty row, then return to its start.
           "\e[3;3Hsea\e[4;6H\r" '(:wait 180) '(:speech)
           "\e[2;3Htwo\e[4;6H\r" '(:wait 180) '(:speech "two")
           (lambda () (execute-kbd-macro (kbd "C-e q g 0")))
           '(:speech "Region monitoring off")
           "future\r\nhost$ " '(:wait 300) '(:speech "future\nhost$ ")
           '(:wait 1200) '(:speech) '(:sent "\r")))
   '(direct)))

(defun emacsvox-terminal-test--region-across-panes (replay)
  "Use REPLAY to monitor a field in a pane without the cursor."
  (dolist (layout '(tmux-h screen-h tmux-v screen-v))
    (ert-info ((symbol-name layout))
      (let* ((vertical (memq layout '(tmux-v screen-v)))
             (row (if vertical 1 7)) (column (if vertical 22 1))
             (draw (lambda (text)
                     (emacsvox-terminal-test--pane layout '("host$ ") (list text)))))
        (funcall replay 41 (if vertical 6 12)
                 (list (lambda () (setq-local emacsvox-eat-autospeak nil))
                       (concat "\e[?1049h" (funcall draw "old next")) '(:wait 200)
                       (lambda ()
                         (setq-local emacsvox-eat-autospeak t)
                         (emacsvox-terminal--record-region 1 (cons (1- column) (1- row))
                                                           (cons (+ column 1) (1- row)))
                         (emacsvox-terminal-set-filter-region 1))
                       '(:speech "Filter region 1")
                       (funcall draw "old tail") '(:wait 200) '(:speech)
                       (funcall draw "new last") '(:wait 200) '(:speech "new")
                       (funcall draw "new same") '(:wait 200) '(:speech) '(:sent "")))))))

(defun emacsvox-terminal-test--region-preferences (replay)
  "Use REPLAY to distinguish manual region reading from automatic output."
  (emacsvox-terminal-test--shell
   replay
   (lambda (status)
     (list (lambda ()
             (emacsvox-terminal--record-region 1 '(2 . 1) '(4 . 1))
             (emacsvox-terminal-set-focus-region 1))
           '(:speech "Focus region 1") '(:key ?x) "x" '(:wait 120) '(:speech ?x)
           '(:key 13) '(:sent "x\r")
           (lambda () (setq-local emacsvox-eat-verbosity 'terse))
           "\r\nA one\r\n" '(:wait 250) '(:speech)
           (lambda ()
             (emacsvox-terminal-speak-region 1)
             (setq-local emacsvox-eat-verbosity 'normal
                         emacsvox-terminal--alternate-screen-output nil))
           '(:speech "one")
           "\e[2;3Htwo\e[3;1H" '(:wait 250) (if status '(:speech) '(:speech "two"))
           (lambda ()
             (emacsvox-terminal-speak-region 1)
             (setq-local emacsvox-terminal--alternate-screen-output 'automatic))
           '(:speech "two")
           "\e[2;3Hsix\e[3;1H" '(:wait 250) '(:speech "six") '(:sent "")))))

(defun emacsvox-terminal-test--region-after-entry (replay)
  "Use REPLAY to monitor a pane before sending it the first key."
  (emacsvox-terminal-test--shell
   replay
   (lambda (_status)
     (list (lambda ()
             (emacsvox-terminal--record-region 1 '(2 . 1) '(4 . 1))
             (emacsvox-terminal-set-filter-region 1))
           '(:speech "Filter region 1")
           "\e[2;1HA one\e[1;7H" '(:wait 250) '(:speech "one")
           "\e[2;3Htwo\e[1;7H" '(:wait 250) '(:speech "two") '(:sent "")))
   '(tmux screen)))

(defun emacsvox-terminal-test--region-and-input (replay)
  "Use REPLAY to keep editing, completion and review outside a filter."
  (emacsvox-terminal-test--shell
   replay
   (lambda (_status)
     (list (lambda ()
             (emacsvox-terminal--record-region 1 '(0 . 2) '(7 . 2))
             (emacsvox-terminal-set-filter-region 1))
           '(:speech "Filter region 1")
           '(:key ?s) '(:key ?r) "sr" '(:wait 120) '(:speech "sr")
           '(:key ?\t) "c/" '(:wait 120) '(:speech "src/")
           '(:key up) "\rhost$ echo previous\e[K" '(:wait 120) '(:speech "echo previous")
           '(:sent "sr\t\e[A")))))

(defun emacsvox-terminal-test--region-during-output (replay)
  "Use REPLAY to limit a submitted command's reply without changing review."
  (emacsvox-terminal-test--shell
   replay
   (lambda (_status)
     (list (lambda ()
             (emacsvox-terminal--record-region 1 '(2 . 1) '(4 . 1))
             (emacsvox-terminal--record-region 2 '(2 . 2) '(4 . 2))
             (emacsvox-terminal-set-filter-region 1)
             (emacsvox-terminal-set-focus-region 2))
           '(:speech "Filter region 1" "Focus region 2")
           '(:key ?x) "x" '(:wait 120) '(:speech ?x)
           '(:key 13) '(:sent "x\r")
           "\r\nA one\r\nB sky\r\n" '(:wait 300) '(:speech "sky")
           "\e[3;3Hsea\e[4;1H" '(:wait 300) '(:speech)
           "\e[2;3Htwo\e[4;1H" '(:wait 300) '(:speech "sea"))))
  (funcall replay 48 7
           (list "host$ task" '(:wait 200) '(:speech "host$ task")
                 (lambda ()
                   (emacsvox-terminal--record-region 1 '(2 . 1) '(5 . 1))
                   (emacsvox-terminal-set-filter-region 1))
                 '(:speech "Filter region 1") '(:key 13) '(:sent "\r")
                 "\r\nA done tail\r\nignored\r\nhost$ " '(:wait 200) '(:speech "done")
                 #'emacsvox-terminal-review-output '(:speech "A done tail\nignored")
                 "\e[2;3Hwait\e[4;7H" '(:wait 10)
                 #'emacsvox-eat-toggle-interpretation-pause '(:wait 200)
                 '(:speech "Terminal speech paused")
                 "\e[2;3Hidle\e[4;7H" '(:wait 200) '(:speech)
                 #'emacsvox-eat-toggle-interpretation-pause '(:wait 200)
                 '(:speech "Terminal speech resumed")
                 "\e[2;3Hopen\e[4;7H" '(:wait 200) '(:speech "open")
                 (lambda () (setq-local emacsvox-eat-autospeak nil))
                 "\e[2;3Hshut\e[4;7H" '(:wait 200) '(:speech))))

(defun emacsvox-terminal-test--review-and-output (replay)
  "Use REPLAY to inspect a running command without losing its next lines."
  (emacsvox-terminal-test--command
   replay "build"
   (lambda (status)
     (append
      (list "\r\nfirst\r\n" '(:wait 300) '(:speech "first")
            (lambda () (execute-kbd-macro (kbd "C-e q b")))
            '(:speech "host$ build\nfirst")
            "second\r\n" '(:wait 15))
      ;; Review the cursor row while the pane is still receiving output.
      (when status
        (list (lambda () (execute-kbd-macro (kbd "C-e q l")))
              '(:speech "Current terminal row 4 of 8 is blank")))
      (list "third\r\n" '(:wait 400) '(:speech "second\nthird")
            '(:wait 2100) '(:speech)
            (lambda () (execute-kbd-macro (kbd "C-e q b")))
            '(:speech "host$ build\nfirst\nsecond\nthird")
            "last\r\n" '(:wait 400) '(:speech "last")
            "host$ " '(:wait 400) '(:speech "host$ ")
            '(:wait 1700) '(:speech) '(:sent ""))))))

(defun emacsvox-terminal-test--stop-and-output (replay)
  "Use REPLAY to distinguish a pending first reply from new output after Stop."
  (emacsvox-terminal-test--command
   replay "build"
   (lambda (_status)
     (list "\r\nContinue? " '(:wait 15)
           (lambda () (execute-kbd-macro (kbd "C-e s")))
           '(:wait 2400) '(:speech) '(:sent ""))))
  (emacsvox-terminal-test--command
   replay "build"
   (lambda (status)
     (list "\r\nfirst\r\n" '(:wait 300) '(:speech "first")
           (lambda () (execute-kbd-macro (kbd "C-e s")))
           '(:wait 150) '(:speech)
           "second\r\n" '(:wait 400) '(:speech "second")
           "Continue? " '(:wait 400) (list :speech (if status "Continue?" "Continue? "))
           '(:sent "")))))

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

(defun emacsvox-terminal-test--question-and-progress (replay)
  "Use REPLAY to keep a new question ahead of a delayed progress reading."
  (emacsvox-terminal-test--command
   replay "build"
   (lambda (status)
     (list "\r\nProgress 10%" '(:wait 350) '(:speech "10 percent")
           "\rProgress 70%" '(:wait 120) '(:speech)
           "\r\e[KFinished check\r\nContinue? " '(:wait 160)
           (list :speech (concat "Finished check\nContinue?" (unless status " ")))
           (if status '(:icons open-object ask-question) '(:icons))
           ;; Let the progress timer expire before any review or key can cancel it.
           '(:wait 1900) '(:speech) '(:icons)
           (lambda ()
             (let ((why (emacsvox-terminal--explain-view)))
               (should (string-suffix-p
                        "Question. Question or choice selected for speech. Pending progress cancelled"
                        why))
               (should-not (string-match-p "Finished check\\|Continue\\|percent" why))))
           '(:key ?\r) "\r\nResumed\r\n" '(:wait 450) '(:speech "Resumed")
           "host$ " '(:wait 1900) '(:speech "host$ ") '(:sent "\r")))))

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

(defun emacsvox-terminal-test--clear-redraw (status)
  "Check a prompt painted in parts after clear, keeping any STATUS row."
  (list "\r\n\e[?2004l\r" '(:wait 180) '(:speech)
        (if status "\e[H\e[K\e[2;1H\e[K\e[H" "\e[H\e[2J") '(:wait 180) '(:speech)
        "\e[?2004hhos" '(:wait 180) '(:speech)
        "t$ " '(:wait 180) '(:speech "host$ ")
        "\rhost$ " '(:wait 400) '(:speech) '(:sent "")))

(defun emacsvox-terminal-test--cancel-draft (replay)
  "Use REPLAY to cancel a draft without submitting it as a new command."
  (dolist (mode '(text earcon silent))
    (ert-info ((format "Prompt feedback %s" mode))
      (emacsvox-terminal-test--command
       replay "echo one"
       (lambda (status)
         (list "\r\none\r\nhost$ " '(:wait 300)
               (if status '(:speech "one" "host$ ") '(:speech "one\nhost$ "))
               (lambda () (setq-local emacsvox-eat-prompt-feedback mode))
               '(:key ?c) '(:key ?d) "cd" '(:wait 100) '(:speech "cd")
               (lambda () (execute-kbd-macro (kbd "C-c C-c")))
               "^C\r\n" '(:wait 120) "hos" '(:wait 120) '(:speech)
               "t$" '(:wait 110) '(:speech) " " '(:wait 120)
               (pcase mode
                 ('text '(:speech "host$ ")) ('earcon '(:speech ready)) (_ '(:speech)))
               "\rhost$ " '(:wait 180) '(:speech)
               (lambda ()
                 (should (equal '(("one")) (mapcar (lambda (v) (plist-get v :rows))
                                                     (emacsvox-terminal--result-views)))))
               '(:sent "cd\C-c")))))))

(defun emacsvox-terminal-test--clear (replay)
  "Use REPLAY to check a prompt drawn in parts after clear."
  (emacsvox-terminal-test--command replay "clear" #'emacsvox-terminal-test--clear-redraw))

(defun emacsvox-terminal-test--clear-after-output (replay)
  "Check clear after a prompt sharing a row with output using REPLAY."
  (emacsvox-terminal-test--command
   replay "printf short"
   (lambda (status)
     (append
      '("\r\nshorthost$ " (:wait 350) (:speech "short" "host$ ")
        (:key ?c) (:key ?l) (:key ?e) (:key ?a) (:key ?r) "clear"
        (:wait 120) (:speech "clear") (:key 13) (:sent "clear\r"))
      (emacsvox-terminal-test--clear-redraw status)
      (list (lambda ()
              (should (equal (mapcar (lambda (v) (plist-get v :rows))
                                     (emacsvox-terminal--result-views))
                             '(nil ("short"))))))))))

(defun emacsvox-terminal-test--pane-with-output (replay)
  "Use REPLAY to keep pending progress and new history in their own panes."
  (dolist (layout '(tmux screen))
    (ert-info ((format "Split %s" layout))
      (let* ((gnu (eq layout 'screen))
             (keys (if gnu "\C-a\t" "\C-bo"))
             (split (concat "\e[?1049hhost$ build\e[5;1H"
                            (if gnu (format "\e[7m%-40s\e[m" "   0 shell") (make-string 40 ?─))
                            "\e[6;1Hhost$ \e[10;1H"
                            (if gnu (format "\e[7m%-40s\e[m" "   1 work") "[lab] 0:work*")
                            "\e[1;12H")))
        (funcall
         replay 40 10
         (append
          (emacsvox-terminal-test--enter layout)
          (list split '(:wait 130) '(:speech "Terminal application screen entered")
                '(:icons open-object)
                '(:key ?\r) "\r\nProgress 10%" '(:wait 350) '(:speech "10 percent")
                "\rProgress 70%" '(:wait 120) '(:speech)
                (list :key (aref keys 0)) (list :key (aref keys 1)) "\e[6;7H"
                '(:wait 160) (list :speech (if gnu "Window 1, work, bottom region"
                                            "Bottom pane, work"))
                '(:icons select-object) '(:wait 2000) '(:speech)
                (lambda ()
                  (should (string-suffix-p
                           "position selected for speech. The switch cancelled pending progress"
                           (emacsvox-terminal--explain-view))))
                ;; The old pane updates first on Up and last on Down.
                '(:key up) "\e[2;1HFinished check\e[K\e[6;7H" '(:wait 130) '(:speech)
                "echo current" '(:wait 130) '(:speech "echo current")
                (lambda () (execute-kbd-macro (kbd "C-e q e")))
                (list :speech (concat "Terminal profile. "
                                      (if gnu "GNU Screen window 1, bottom region"
                                        "tmux window 0, bottom pane")
                                      ". Shell. Input movement selected for speech"))
                '(:key down) "\e[6;7H\e[K" '(:wait 130) '(:speech "Empty terminal input")
                "\e[3;1Hhost$ \e[6;7H" '(:wait 130) '(:speech)
                ;; A redraw cannot prolong the original arrow's deadline.
                '(:key up) "\e[3;1Hhost$ test\e[6;7H" '(:wait 850)
                "late result" '(:wait 120) '(:speech)
                (list :sent (concat "\r" keys "\e[A\e[B\e[A")))))))))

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
                    '(:wait 100) '(:speech "Terminal application screen entered") '(:key 13)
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
       (lambda ()
         (should (string-suffix-p "Tab went to the program. Inline completion selected for speech"
                                  (emacsvox-terminal--explain-view))))
       (:key up) "\rhost$ echo previous\e[K" (:wait 100) (:speech "echo previous")
       (:key down) "\rhost$ cd src/\e[K" (:wait 100) (:speech "cd src/")
       (:sent "cd sr\t\e[A\e[B")))))

(defun emacsvox-terminal-test--shell-arrows (replay)
  "Read one confirmed step promptly.  Wait for a compound redraw to finish."
  (emacsvox-terminal-test--shell
   replay
   (lambda (status)
     `((:key ?a) (:key ?b) (:key ?c) "abc" (:wait 100) (:speech "abc")
       (:key left) "\b" (:wait 35) (:speech "c")
       (:key left) "\b" (:wait 35) (:speech "b")
       (:key right) "\e[1;9H" (:wait 35) (:speech "c")
       ;; A second paint changes the destination before the quiet check.
       (:key left) "\b" (:wait 10) (:speech) "z\b"
       ;; In a multiplexer a changed field no longer confirms an arrow.
       (:wait 35) (:speech) (:wait 45) ,(if status '(:speech) '(:speech "z"))
       ;; Two quick arrows still describe just the final position.
       (:key right) "\e[1;9H" (:wait 10) (:key right) "\e[1;10H"
       (:wait 35) (:speech) (:wait 45) (:speech "End of terminal row")
       (:sent "abc\e[D\e[D\e[C\e[D\e[C\e[C")
       ;; A second key can arrive before either the second or first paint.
       (:key left) "\b" (:wait 10) (:key left) (:wait 25) (:speech)
       "\b" (:wait 35) (:speech) (:wait 45) (:speech "z")
       (:key right) (:wait 5) (:key right) "\e[1;9H" (:wait 25) (:speech)
       "\e[1;10H" (:wait 35) (:speech) (:wait 45) (:speech "End of terminal row")
       (:sent "\e[D\e[D\e[C\e[C")
       ;; A further Right at the margin may cause no redraw.  Keep the
       ;; original 60 ms deadline for the move that reached the end.
       (:key left) "\b" (:wait 35) (:speech "c")
       (:key right) "\e[1;10H" (:wait 10) (:key right)
       (:wait 25) (:speech) (:wait 30) (:speech "End of terminal row")
       (:sent "\e[D\e[C\e[C")))))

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

(defconst emacsvox-terminal-test--two-matches
  (concat "\e[3;1H▌ beta\r\n▌ \e[7malpha\e[m"
          "\r\n  2/2 ────────────\r\n\e[1m>\e[m ")
  "Finder with alpha selected and two rows available for a preview.")

(defun emacsvox-terminal-test--finder (replay)
  "Use REPLAY to recognise a styled query and follow the selected result."
  (emacsvox-terminal-test--command
   replay "pick"
   (lambda (status)
     (list (concat (if status "\e[H\e[K" "\r\n\e[?1049h")
                   emacsvox-terminal-test--two-matches)
           '(:wait 120) '(:speech "alpha, 2 matches")
           '(:key up) "\e[3;1H▌ \e[7mbeta\e[m\r\n▌ alpha\e[6;3H"
           '(:wait 120) '(:speech "beta") '(:sent "\e[A")))))

(defun emacsvox-terminal-test--finder-after-output (replay)
  "Use REPLAY to hear a result and prompt once after an introductory message."
  (dolist (replace '(nil t))
    (ert-info ((format "Replace introduction %s" replace))
      (emacsvox-terminal-test--command
       replay "pick"
       (lambda (_status)
         (list "\r\nStarting search\r\n" '(:wait 300) '(:speech "Starting search")
               emacsvox-terminal-test--two-matches
               '(:wait 120) '(:speech "alpha, 2 matches")
               '(:key ?\r)
               (concat (when replace "\e[2;1HNew result\e[K")
                       "\e[3;1H\e[Kactual answer\e[4;1H\e[K\e[5;1H\e[K\e[6;1H\e[K\e[3;14H")
               '(:wait 120) '(:speech)
               "\r\nhost$ " '(:wait 450)
               (list :speech (if replace "New result\nactual answer" "actual answer") "host$ ")
               '(:sent "\r")))))))

(defun emacsvox-terminal-test--finder-preview (replay)
  "Use REPLAY to hear only the selection when a preview changes around it."
  (emacsvox-terminal-test--command
   replay "pick"
   (lambda (status)
     (list (concat (if status "\e[H\e[K" "\r\n\e[?1049h")
                   emacsvox-terminal-test--two-matches)
           '(:wait 120) '(:speech "alpha, 2 matches")
           '(:key up) "\e[Hpreview of beta\e[6;3H" '(:wait 120) '(:speech)
           "\e[3;1H▌ \e[7mbeta\e[m\r\n▌ alpha\e[6;3H"
           '(:wait 180) '(:speech "beta")
           (lambda ()
             (should (string-suffix-p "Finder. Current match selected for speech"
                                      (emacsvox-terminal--explain-view))))
           "\e[Hupdated preview\e[6;3H" '(:wait 1100) '(:speech) '(:sent "\e[A")))))

(defun emacsvox-terminal-test--interpreter-repaint (replay)
  "Keep a confirmed prompt through a partial echo, without repeating it."
  (pcase-dolist (`(,command ,prompt ,more ,name)
                 '(("python3 -q" ">>> " "... " "Python")
                   ("psql lab" "lab=> " "lab-> " "psql, lab")))
    (emacsvox-terminal-test--command
     replay command
     (lambda (_status)
       (list (concat "\r\n" prompt) '(:wait 120) (list :speech name)
             (lambda () (setq-local emacsvox-character-echo nil emacsvox-word-echo nil))
             ;; Screen can return to column zero in the middle of an echo.
             '(:key ?x) "x\r" '(:wait 10) '(:key ?y)
             (concat prompt "xy") '(:wait 120) '(:speech)
             '(:key 13) (concat "\r\n" more) '(:wait 120) '(:speech "Continuation")
             ;; A separate redraw can hide the cursor while painting a field.
             "\e[?25l" '(:wait 100) '(:speech)
             "\e[?25h" '(:wait 100) '(:speech)
             '(:key 13) (concat "\r\n5\r\n" prompt) '(:wait 120) (list :speech "5" name)
             '(:sent "xy\r\r"))))))

(defun emacsvox-terminal-test--editor-switch (replay)
  "Use REPLAY to move from the shell through Vim and Nano and back."
  (let ((shell "\e[2J\e[9;1H[lab] 0:work* 1:vi 2:edit\e[Hhost$ ")
        (vim (concat "\e[2J\e[Hone\e[2;1Htwo\e[8;23H1,1           All"
                     "\e[9;1H[lab] 0:work 1:vi* 2:edit\e[H"))
        (nano (concat "\e[2J\e[9;1H[lab] 0:work 1:vi 2:edit*"
                      "\e[H GNU nano 8.7   demo.txt\e[2;1HAlpha beta\e[3;1HSecond field"
                      "\e[7;1H^G Help  ^O Write Out\e[8;1H^X Exit  ^R Read File\e[2;1H")))
    (funcall
     replay 40 9
     (append
      (emacsvox-terminal-test--enter 'tmux)
      (list (concat "\e[?1049h" shell) '(:wait 110)
            '(:speech "Terminal application screen entered")
            '(:key ?\C-b) '(:key ?n) vim '(:wait 120) '(:speech "Window 1, vi, Vim")
            ;; Leave an unfinished Vim deletion behind.  Nano owns its first arrow.
            '(:key ?d) '(:key ?\C-b) '(:key ?n) nano '(:wait 120)
            '(:speech "Window 2, edit, Nano")
            '(:key down) "\e[3;1H" '(:wait 120) '(:speech "Second field")
            '(:key ?\C-b) '(:key ?p) vim '(:wait 120) '(:speech "Window 1, vi, Vim")
            '(:key ?j) "\e[8;23H2,1\e[2;1H" '(:wait 120) '(:speech "two")
            '(:key ?\C-b) '(:key ?p) shell '(:wait 120) '(:speech "Window 0, work, Shell")
            '(:key up) "echo hello" '(:wait 1500) '(:speech "echo hello")
            '(:sent "\C-bnd\C-bn\e[B\C-bpj\C-bp\e[A"))))))

(defun emacsvox-terminal-test--opening-layout (replay)
  "Use REPLAY to attach to a split session painted after a blank grid."
  (dolist (layout '(screen tmux))
    (let* ((gnu (eq layout 'screen))
           (split (concat "\e[Hupper\e[4;1H"
                          (if gnu (format "\e[7m%-40s\e[m" "   0 shell") (make-string 40 ?─))
                          "\e[5;1Hhost$ \e[8;1H"
                          (if gnu (format "\e[7m%-40s\e[m" "   1 work") "[lab] 0:work*")
                          "\e[5;7H"))
           (description (if gnu
                            "GNU Screen. 2 regions. Top region, window 0, shell. Bottom region, window 1, work, selected."
                          "tmux window 0, work. 2 panes. Top pane. Bottom pane, selected."))
           (opening '((:speech "Terminal application screen entered") (:icons open-object))))
      (dolist (timing '(pending deferred expired stopped stopped-late reopened))
        (ert-info ((format "%s, %s" layout timing))
          (funcall
           replay 40 8
           (append
            (emacsvox-terminal-test--enter layout)
            '("\r\n" "\e[?1049h" (:wait 8) (:speech) (:icons))
            (pcase timing
              ('expired (cons '(:wait 2100) opening))
              ((or 'deferred 'stopped-late 'reopened) '((:wait 100) (:speech) (:icons))))
            (pcase timing
              ('reopened '("\e[?1049l" "\e[?1049h"))
              ((or 'stopped 'stopped-late) (list (lambda () (execute-kbd-macro (kbd "C-e s"))))))
            (list split '(:wait 120))
            (pcase timing
              ((or 'pending 'deferred) opening)
              ('reopened '((:speech "Terminal application screen exited" "Terminal application screen entered")
                           (:icons close-object open-object)))
              (_ '((:speech) (:icons))))
            '((:wait 2200) (:speech) (:icons))
            (list #'emacsvox-eat-describe-layout (list :speech description) '(:sent "")))))))))

(defun emacsvox-terminal-test--nested-field (replay outer home)
  "Use REPLAY to type into an inner field before it appears in OUTER.
HOME shows the initial captions.  Only an unexpired request can
identify a field after the first letters or a whole line were sent."
  (let* ((screen (eq outer 'tmux))
         (prefix (if screen ?\C-a ?\C-b))
         (command (if screen "number 1" "select-window -t 1"))
         (part (concat ":" (substring command 0 2)))
         (field (if screen (concat "\e[5;1H\e[7m" part "\e[m")
                  (format "\e[6;1H\e[30;43m%-40s\e[m\e[6;4H" part)))
         (keys (mapcar (lambda (c) (list :key c)) (string-to-list (concat command "\r"))))
         destination deadline)
    (dolist (timing '(typing during submitted expired))
      (ert-info ((symbol-name timing))
        (funcall
         replay 40 7
         (append
          (emacsvox-terminal-test--enter outer)
          (list (concat "\e[?1049hhost$ " home "\e[1;7H")
                '(:wait 110) '(:speech "Terminal application screen entered") '(:icons open-object)
                (list :key prefix) '(:key ?:)
                (lambda ()
                  (let ((request (emacsvox-terminal--mux-current-request)))
                    (setq destination (emacsvox-terminal--mux-path request)
                          deadline (plist-get request :deadline)))))
          (pcase timing
            ('submitted keys)
            ;; A second key before the deadline must not extend it.
            ('expired (list (car keys) '(:wait 500) (cadr keys)))
            (_ (seq-take keys 2)))
          (list (lambda ()
                  (let ((hint (emacsvox-terminal--mux-current-request)))
                    (should (equal (emacsvox-terminal--mux-path hint) destination))
                    (should (= (plist-get hint :deadline) deadline))
                    (should-not (plist-get hint :key))
                    (should-not (plist-get hint :field)))))
          (if (eq timing 'during)
              (cons (list :key (aref command 2) field) (nthcdr 3 keys))
            (append (list (if (eq timing 'expired) '(:wait 500) '(:wait 120))
                          '(:speech) field)
                    (when (eq timing 'typing) (nthcdr 2 keys))))
          (if (eq timing 'expired)
              (list '(:wait 120) '(:speech) '(:icons) (list :sent (concat (string prefix) part)))
            (list (if screen (format "\e[5;1H\e[K\e[6;1H\e[7m%-40s\e[m\e[1;7H" "1 shell")
                    "\e[6;1H[lab] 1:shell*\e[K\e[1;7H")
                  '(:wait 120)
                  (list :speech (if screen "Screen. Window 1, shell" "tmux. Window 1, shell"))
                  '(:icons select-object)
                  (list :sent (concat (string prefix) ":" command "\r"))))))))))

(defun emacsvox-terminal-test--nested (replay)
  "Use REPLAY to address a question and change windows at both levels."
  (dolist (outer '(tmux screen))
    (ert-info ((format "Outer terminal %s" outer))
      (let* ((tmux (eq outer 'tmux))
             (prefix (if tmux ?\C-a ?\C-b))
             (home (if tmux (format "\e[6;1H\e[7m%-40s\e[m\e[7;1H[lab] 0:work*" "0 shell")
                     (format "\e[7;1H\e[7m%-40s\e[m\e[6;1H[lab] 0:shell*\e[K" "0 work"))))
        (emacsvox-terminal-test--nested-field replay outer home)
        (funcall
         replay 40 7
         (append
          (emacsvox-terminal-test--enter outer)
          (list (concat "\e[?1049hhost$ " home "\e[1;7H")
                '(:wait 110) '(:speech "Terminal application screen entered") '(:icons open-object)
                (list :key prefix) (list :key (if tmux ?k ?x))
                (if tmux "\e[5;1H\e[7mReally kill this window [y/n]\e[m"
                  (format "\e[6;1H\e[30;43m%-40s\e[m\e[6;20H" "kill-pane 0? (y/n)"))
                '(:wait 110)
                (list :speech (if tmux "Screen. Kill this window? y for yes, n for no."
                                "tmux. Kill pane 0? Lowercase y for yes, n for no."))
                (list :icons (if tmux 'ask-question 'ask-short-question))
                '(:key ?n) (concat "\e[5;1H\e[K" home "\e[1;7H")
                '(:wait 110) '(:speech "Cancelled") '(:icons n-answer)
                (list :key prefix) '(:key ?n)
                (if tmux (format "\e[6;1H\e[7m%-40s\e[m\e[1;7H" "2 build")
                  "\e[6;1H[lab] 2:build*\e[K\e[1;7H")
                '(:wait 110)
                (list :speech (if tmux "Screen. Window 2, build" "tmux. Window 2, build"))
                (list :key (if tmux ?\C-b ?\C-a)) '(:key ?p)
                (if tmux "\e[7;1H[lab] 3:local*\e[K\e[1;7H"
                  (format "\e[7;1H\e[7m%-40s\e[m\e[1;7H" "3 local"))
                '(:wait 110)
                (list :speech (if tmux "tmux. Window 3, local" "Screen. Window 3, local"))
                (list :sent (if tmux "\C-akn\C-an\C-bp" "\C-bxn\C-bn\C-ap")))))))))

(defun emacsvox-terminal-test--focus-return (replay)
  "Use REPLAY to separate background output from the first reply or paste."
  (dolist (paste '(nil t))
    (ert-info ((if paste "Paste and Return" "Return"))
      (funcall
       replay 48 7
       (append
        '("\e[?2004hlab$ " (:wait 120) (:speech "lab$ ")
          (:away "\r\nbackground\r\nother$ ") (:wait 200) (:speech))
        (when paste
          '((:paste "first\nsecond") (:sent "\e[200~first\nsecond\e[201~")
            "first\r\nsecond" (:wait 150) (:speech)))
        '((:key ?\r) (:sent "\r")
          "\r\nfresh\r\n" (:wait 200) (:speech "fresh")
          (:wait 1000) (:speech)))))))

(defun emacsvox-terminal-test--recording (replay)
  "Time a move with REPLAY, from a redraw during delivery to a late paint."
  (dolist (layout '(tmux screen))
    (dolist (delay '(nil 15 84 180))
      (ert-info ((format "Layout %s, delay %s" layout delay))
        (let* ((during (null delay))
               (gnu (eq layout 'screen))
               (keys (if gnu "\C-a\t" "\C-bo"))
               (split (concat "\e[?1049hhost$ \e[5;1H"
                              (if gnu (format "\e[7m%-40s\e[m" "   0 shell") (make-string 40 ?─))
                              "\e[6;1Hsecret$ \e[10;1H"
                              (if gnu (format "\e[7m%-40s\e[m" "   1 private") "[lab] 0:private*")
                              "\e[1;7H"))
               (destination "\e[6;9H"))
          (funcall
           replay 40 10
           (append
            (emacsvox-terminal-test--enter layout)
            (list split '(:wait 150) '(:speech "Terminal application screen entered")
                  #'emacsvox-terminal--arm-recording
                  (list :key (aref keys 0)) '(:wait 700))
            (if during
                (list (list :key (aref keys 1) destination))
              (list (list :key (aref keys 1)) (list :wait delay) '(:speech) destination))
            (list
             '(:wait 200)
             (list :speech (if gnu "Window 1, private, bottom region" "Bottom pane, private"))
             (list :sent keys)
             (lambda ()
               (let* ((recording (emacsvox-terminal--take-recording))
                      (events (plist-get recording :events))
                      (kinds (mapcar #'cadr events))
                      (checks (mapcar (lambda (item) (emacsvox-terminal--replay-check (cdr item))) events)))
                 (should (eq 'command (car kinds)))
                 (should (equal during (< (cl-position 'redraw kinds) (cl-position 'sent kinds))))
                 (should (memq 'submission kinds))
                 (should (memq 'match checks))
                 (should-not (memq 'mismatch checks))
                 (should (< (caar (last events)) (+ (or delay 0) 110)))
                 (should-not (string-match-p "private\\|secret" (prin1-to-string recording)))
                 (should-not emacsvox-terminal--recording-timer)))
             '(:sent "")))))))))

(defun emacsvox-terminal-test--recording-boundaries (replay)
  "Use REPLAY to stop before a second key, focus loss or password entry."
  (let (first)
    (funcall replay 48 7
             (list "lab$ " '(:wait 120) '(:speech "lab$ ")
                   (lambda () (emacsvox-terminal--arm-recording #'ignore))
                   '(:key ?x) "x" '(:wait 110)
                   (lambda () (setq first (copy-tree (plist-get emacsvox-terminal--recording :events))))
                   '(:key ?y) "y" '(:wait 110) '(:sent "xy")
                   (lambda ()
                     (should first)
                     (should (equal first (plist-get emacsvox-terminal--recording :events))))
                   '(:away "\r\nbackground\r\n") '(:wait 200)
                   (lambda ()
                     (should-not emacsvox-terminal--recording)
                     (should-not emacsvox-terminal--recording-formatter)
                     (emacsvox-terminal--arm-recording #'ignore))
                   '(:password "hidden") '(:sent "hidden\r")
                   (lambda ()
                     (should-not emacsvox-terminal--recording)
                     (should-not emacsvox-terminal--recording-formatter)
                     (should-not emacsvox-terminal--recording-timer))))))

(defun emacsvox-terminal-test--protected-input (replay)
  "Use REPLAY to keep a delayed echo out of automatic speech and progress."
  (funcall replay 48 7
           '("Secure input> " (:wait 120) (:speech "Secure input> ")
             (:password "sample 42%") (:sent "sample 42%\r") (:speech)
             "sample " (:wait 100) "42%" (:wait 1200) (:speech)
             "\r\nWelcome\r\n" (:wait 200) (:speech "Welcome")
             "next\r\n" (:wait 200) (:speech "next") (:sent ""))))

(defun emacsvox-terminal-test--interrupted-redraw (replay)
  "Use REPLAY to cancel a move during a redraw and follow the next arrow."
  (dolist (interrupt '(resize stop))
    (ert-info ((format "Interruption %s" interrupt))
      (emacsvox-terminal-test--command
       replay "pick"
       (lambda (status)
         (let ((first "\e[3;1H▌ beta\r\n▌ \e[7malpha\e[m\e[6;3H")
               (second "\e[3;1H▌ \e[7mbeta\e[m\r\n▌ alpha\e[6;3H"))
           (list (concat (if status "\e[H\e[K" "\r\n\e[?1049h")
                         first "\e[5;1H  2/2 ────────────\r\n\e[1m>\e[m ")
                 '(:wait 120) '(:speech "alpha, 2 matches")
                 '(:key up) "\e[Hpreview\e[6;3H" '(:wait 25) '(:speech)
                 (if (eq interrupt 'resize)
                     (list :resize 55 (if status 8 7))
                   (lambda () (execute-kbd-macro (kbd "C-e s"))))
                 (concat (when (and (eq interrupt 'resize) status
                                    (not (string-prefix-p "[" status)))
                           (format "\e[8;1H\e[7m%-55s\e[m" "0 shell"))
                         second)
                 '(:wait 1100) '(:speech)
                 (lambda ()
                   (should (string-suffix-p
                            (if (eq interrupt 'resize)
                                "Resize cancelled pending application feedback"
                              "Stop cancelled pending application feedback")
                            (emacsvox-terminal--explain-view))))
                 '(:key down) first '(:wait 120) '(:speech "alpha")
                 (lambda ()
                   (should-not (string-search "cancelled" (emacsvox-terminal--explain-view))))
                 '(:sent "\e[A\e[B"))))))))

(defun emacsvox-terminal-test--extra-reader (replay)
  "Use REPLAY to exercise one additional reader with no terminal-specific code."
  (let* ((reader '(sample :library emacsvox-terminal-sample
                          :label "Sample" :reason sample-choice
                          :observe emacsvox-terminal-sample--observe
                          :key emacsvox-terminal-sample--key
                          :result emacsvox-terminal-sample--result
                          :describe emacsvox-terminal-sample--describe
                          :explanations ((sample-choice . "Selection confirmed"))))
         (emacsvox-terminal--readers (cons reader emacsvox-terminal--readers)))
    (emacsvox-terminal--load-reader (cdr reader))
    (should-not (emacsvox-terminal--profile-reader 'sample))
    (emacsvox-terminal-test--command
     replay "demo"
     (lambda (status)
       (list (concat (unless status "\r\n\e[?1049h")
                     "\e[HSample list\e[K\r\n> One\r\n  Two")
             '(:wait 120) '(:speech "One")
             '(:key down) "\e[2;1H  One" '(:wait 80) '(:speech)
             "\e[3;1H> Two" '(:wait 120) '(:speech "Two")
             (lambda ()
               (should (string-suffix-p "Sample. Selection confirmed" (emacsvox-terminal--explain-view))))
             (lambda () (execute-kbd-macro (kbd "C-e q b")))
             '(:speech "Selected Two") '(:sent "\e[B"))))))

(defun emacsvox-terminal-test--line-deletion (replay enter)
  "Use REPLAY and ENTER to check local deletion before and after a redraw."
  (funcall
   replay 48 6
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda ()
           (funcall enter #'ignore)
           (insert "aλbc")
           (backward-char 3)
           (execute-kbd-macro (kbd "C-d")))
         '(:speech deletion ?λ) '(:sent "")
         (lambda () (execute-kbd-macro (kbd "C-e q e")))
         '(:speech "Terminal profile. Main screen. Line mode. Control-D deleted a character")
         "\r\nnotice\r\nwork$ " '(:wait 180) '(:speech "notice\nwork$ ")
         (lambda ()
           (should-not (string-search "Control-D" (emacsvox-terminal--explain-view)))
           (let ((draft (emacsvox-terminal--draft-at-point)))
             (should (equal "abc" (buffer-substring-no-properties (car draft) (cdr draft))))
             (should (= (1+ (car draft)) (point))))
           (execute-kbd-macro (kbd "C-d")))
         '(:speech deletion ?b) '(:sent "")
         (lambda ()
           (let ((emacsvox-terminal--secure-input-active-p t))
             (execute-kbd-macro (kbd "C-d")))
           (let ((draft (emacsvox-terminal--draft-at-point)))
             (should (equal "a" (buffer-substring-no-properties (car draft) (cdr draft))))))
         '(:speech) '(:sent "")
         (lambda ()
           (backward-char)
           (let ((buffer-read-only t))
             (should-error (execute-kbd-macro (kbd "C-d")) :type 'buffer-read-only)))
         '(:speech) '(:sent "")
         (lambda () (execute-kbd-macro (kbd "C-d")))
         '(:speech deletion ?a) '(:sent "")
         (lambda () (execute-kbd-macro (kbd "C-d")))
         '(:wait 100) '(:speech) '(:sent "\C-d")
         (lambda () (should-not (string-search "deleted" (emacsvox-terminal--explain-view)))))))

(defun emacsvox-terminal-test--line-tab (replay enter)
  "Check local Tab and explicit review using REPLAY and ENTER."
  (funcall
   replay 48 6
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda ()
           (funcall enter (lambda () (list (point-min) (point) '("texindex"))))
           (insert "texin")
           (execute-kbd-macro (kbd "C-u C-e q e"))
           (execute-kbd-macro (kbd "TAB"))
           (dotimes (_ 2) (execute-kbd-macro (kbd "C-e q e")))
           (execute-kbd-macro (kbd "C-u C-e q e"))
           (let ((draft (emacsvox-terminal--draft-at-point)))
             (should (equal "texindex" (buffer-substring-no-properties (car draft) (cdr draft))))))
         '(:speech "Recording one terminal interaction. Repeat with prefix to inspect"
                   "Terminal profile. Main screen. Line mode. Tab completed the input"
                   "Terminal profile. Main screen. Line mode. Tab completed the input"
                   "Recording cancelled. No terminal input recorded")
         '(:sent ""))))

(defun emacsvox-terminal-test--line-review (replay enter)
  "Use REPLAY and ENTER to keep an unsent word out of live and frozen output."
  (funcall
   replay 48 6
   (list "first\r\nsecond\r\nthird\r\nfourth\r\nfifth\r\nwork$ "
         '(:wait 180) '(:speech "first\nsecond\nthird\nfourth\nfifth\nwork$ ")
         (lambda ()
           (funcall enter (lambda () (list (point-min) (point) '("texindex"))))
           (insert "texin")
           (execute-kbd-macro (kbd "TAB"))
           (backward-char 2)
           (save-window-excursion (execute-kbd-macro (kbd "C-e q r"))))
         '(:speech "Frozen screen review opened. Terminal row 6 of 6, captured cursor: work$ ")
         "\r\nnotice\r\nwork$ " '(:wait 180) '(:speech "notice\nwork$ ")
         (lambda ()
           (should-not (string-search "Tab completed" (emacsvox-terminal--explain-view)))
           (execute-kbd-macro (kbd "C-e q l"))
           (save-window-excursion
             (pop-to-buffer emacsvox-terminal--review-buffer)
             (should (derived-mode-p 'emacsvox-terminal-review-mode))
             (should (string-search "first" (buffer-string)))
             (should-not (string-match-p "texindex\\|notice" (buffer-string)))
             (execute-kbd-macro (kbd "C-e q e q")))
           (let ((draft (emacsvox-terminal--draft-at-point)))
             (should (equal "texindex" (buffer-substring-no-properties (car draft) (cdr draft))))
             (should (= (point) (- (cdr draft) 2)))))
         '(:speech "Current terminal row 6 of 6: work$ "
                   "Terminal profile. Main screen. Line mode. Tab completed the input"
                   "Frozen screen review closed")
         '(:sent ""))))

(defun emacsvox-terminal-test--line-reset (replay enter)
  "Use REPLAY and ENTER to invalidate a menu on a password prompt or process change."
  (dolist (boundary '(protected process))
    (ert-info ((symbol-name boundary))
      (funcall
       replay 48 6
       (list "work$ " '(:wait 100) '(:speech "work$ ")
             (lambda ()
               (funcall enter (lambda () (list (point-min) (point) '("event" "eval"))))
               (insert "ev")
               (let ((completion-auto-help t) (completion-cycle-threshold nil))
                 (unwind-protect
                     (progn
                       (execute-kbd-macro (kbd "TAB"))
                       (should completion-in-region-mode)
                       (should (string-suffix-p "Line mode. Tab opened the completion list"
                                                (emacsvox-terminal--explain-view)))
                       (pcase boundary
                         ('protected (emacsvox-terminal--clear-sensitive-screen-state t))
                         ('process (emacsvox-terminal--cancel-process)))
                       (should-not completion-in-region-mode)
                       (should-not (emacsvox-terminal--line-result)))
                   (when completion-in-region-mode (completion-in-region-mode -1)))))
             '(:sent ""))))))

(defmacro emacsvox-terminal-test--define-suite (prefix replay &optional enter)
  "Register shared scenarios under PREFIX using REPLAY.
An adapter supplying ENTER also runs the editable line scenarios."
  (let ((line (when enter '(emacsvox-terminal-test--line-deletion
                            emacsvox-terminal-test--line-review
                            emacsvox-terminal-test--line-tab
                            emacsvox-terminal-test--line-reset))))
    (cons
     'progn
     (mapcar
      (lambda (scenario)
        (let* ((suffix (string-remove-prefix "emacsvox-terminal-test--" (symbol-name scenario)))
               (name (intern (format "%s-%s" prefix suffix))))
          `(ert-deftest ,name ()
             (,scenario ,replay ,@(when (memq scenario line) (list enter))))))
      (append
       line
       '(emacsvox-terminal-test--cancel-draft
         emacsvox-terminal-test--clear
         emacsvox-terminal-test--clear-after-output
         emacsvox-terminal-test--confirmation
         emacsvox-terminal-test--editing
         emacsvox-terminal-test--editor-switch
         emacsvox-terminal-test--extra-reader
         emacsvox-terminal-test--finder
         emacsvox-terminal-test--finder-after-output
         emacsvox-terminal-test--finder-preview
         emacsvox-terminal-test--focus-return
         emacsvox-terminal-test--interpreter-repaint
         emacsvox-terminal-test--interrupted-redraw
         emacsvox-terminal-test--joined-prompt-feedback
         emacsvox-terminal-test--nested
         emacsvox-terminal-test--opening-layout
         emacsvox-terminal-test--pager
         emacsvox-terminal-test--pane-with-output
         emacsvox-terminal-test--paste
         emacsvox-terminal-test--protected-input
         emacsvox-terminal-test--question-and-progress
         emacsvox-terminal-test--recording
         emacsvox-terminal-test--recording-boundaries
         emacsvox-terminal-test--results
         emacsvox-terminal-test--results-after-gap
         emacsvox-terminal-test--results-mixed
         emacsvox-terminal-test--results-nested-exchange
         emacsvox-terminal-test--results-no-newline
         emacsvox-terminal-test--results-protected
         emacsvox-terminal-test--results-while-paused
         emacsvox-terminal-test--results-wrapped
         emacsvox-terminal-test--region-reply-after-repaint
         emacsvox-terminal-test--region-review
         emacsvox-terminal-test--region-monitoring
         emacsvox-terminal-test--region-resume
         emacsvox-terminal-test--region-across-panes
         emacsvox-terminal-test--region-preferences
         emacsvox-terminal-test--region-after-entry
         emacsvox-terminal-test--region-and-input
         emacsvox-terminal-test--region-during-output
         emacsvox-terminal-test--review-and-output
         emacsvox-terminal-test--shell-arrows
         emacsvox-terminal-test--stop-and-output
         emacsvox-terminal-test--top
         emacsvox-terminal-test--top-in-a-pane
         emacsvox-terminal-test--visible-progress
         emacsvox-terminal-test--wrapped-output))))))

(provide 'emacsvox-terminal-scenarios)
;;; emacsvox-terminal-scenarios.el ends here
