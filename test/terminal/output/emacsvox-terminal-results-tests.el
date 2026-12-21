;;; emacsvox-terminal-results-tests.el --- Reviewable shell results  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-results-tmux-zoom ()
  "Follow the zoomed pane without confusing it with a former single pane."
  (let ((normal "\e[2J\e[12;1H[0] 0:bash*\e[H")
        (zoom "\e[2J\e[12;1H[0] 0:bash*Z\e[H"))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" normal "host$ task") '(:wait 150) '(:key 13)
           "\r\nbefore split\r\nhost$ " '(:wait 150)
           '(:key ?\C-b) '(:key ?\")
           (emacsvox-eat-test--pane 'tmux-h '("host$ task") "top" t) '(:wait 150)
           '(:key 13) (emacsvox-eat-test--pane 'tmux-h '("host$ task" "bottom" "host$ ") "top" t)
           '(:wait 150) '(:key ?\C-b) '(:key ?z)
           (concat zoom "host$ task\r\nbottom\r\nhost$ ") '(:wait 150)
           (lambda ()
             (should (equal '("bottom") (plist-get (car (emacsvox-terminal--result-views)) :rows))))
           "other" '(:wait 150) '(:key 13) "\r\nzoomed\r\nhost$ " '(:wait 150)
           '(:key ?\C-b) '(:key ?z)
           (emacsvox-eat-test--pane 'tmux-h '("host$ other" "zoomed" "host$ ") "top" t) '(:wait 150)
           (lambda ()
             (should (equal (mapcar (lambda (v) (plist-get v :rows)) (emacsvox-terminal--result-views))
                            '(("zoomed") ("bottom")))))
           '(:key ?\C-b) '(:key ?z) (concat zoom "host$ ") '(:wait 150)
           (lambda () (should (equal '("zoomed") (plist-get (car (emacsvox-terminal--result-views)) :rows))))
           "\e[?1049lhost$ " '(:wait 150)
           (concat "\e[?1049h" zoom "host$ ") '(:wait 150)
           (lambda () (should-not (emacsvox-terminal--result-scope emacsvox-terminal--screen-snapshot)))))))

(ert-deftest emacsvox-eat-results-per-pane ()
  "Follow visible shells across pane changes without borrowing nearby output."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (let ((first '("host$ demo" "one" "host$ ")))
      (emacsvox-eat-test--replay
       41 (if (memq layout '(tmux-v screen-v)) 6 12)
       (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ demo") "left"))
             '(:wait 120) '(:key 13) (emacsvox-eat-test--pane layout first "changed")
             '(:wait 200)
             (lambda () (should (equal '("one") (plist-get (car (emacsvox-terminal--result-views)) :rows))))
             (emacsvox-eat-test--pane layout '("host$ other") "right" t) '(:wait 150)
             (lambda () (should-not (emacsvox-terminal--result-views)))
             '(:key 13) (emacsvox-eat-test--pane layout '("host$ other" "two" "host$ ") "right" t)
             '(:wait 150)
             (lambda () (should (equal '("two") (plist-get (car (emacsvox-terminal--result-views)) :rows))))
             (emacsvox-eat-test--pane layout first "changed") '(:wait 150)
             (lambda ()
               (let ((views (emacsvox-terminal--result-views)))
                 (should (= 1 (length views)))
                 (should (equal '("one") (plist-get (car views) :rows)))))
             "\e[?1049lhost$ " '(:wait 200)
             (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ ") "new session")) '(:wait 150)
             (lambda () (should-not (emacsvox-terminal--result-views))))))))

(ert-deftest emacsvox-eat-results-follow-rotated-and-resized-panes ()
  "Follow the reply through a rotation at the same coordinates and a new split."
  (let ((left '("host$ task" "alpha" "host$ "))
        (right '("host$ task" "bravo" "host$ ")))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ task") "waiting"))
           '(:wait 100) '(:key 13) (emacsvox-eat-test--pane 'tmux-h left "waiting") '(:wait 100)
           (emacsvox-eat-test--pane 'tmux-h '("host$ task") "left" t)
           '(:wait 100) '(:key 13) (emacsvox-eat-test--pane 'tmux-h right "left" t) '(:wait 100)
           (lambda () (setq-local emacsvox-eat-autospeak nil))
           '(:key ?\C-b) '(:key ?\C-o)
           (emacsvox-eat-test--pane 'tmux-h left "right" t) '(:wait 100)
           (lambda () (should (equal '("alpha") (plist-get (car (emacsvox-terminal--result-views)) :rows))))
           (emacsvox-eat-test--pane 'tmux-h right "left") '(:wait 100)
           (lambda () (should (equal '("bravo") (plist-get (car (emacsvox-terminal--result-views)) :rows))))
           '(:resize 41 6) (emacsvox-eat-test--pane 'tmux-v left "right" t) '(:wait 100)
           (lambda () (should (equal '("alpha") (plist-get (car (emacsvox-terminal--result-views)) :rows))))
           "more" '(:wait 100) '(:key 13)
           (emacsvox-eat-test--pane 'tmux-v '("host$ task" "alpha" "host$ more" "again" "host$ ") "right" t)
           '(:wait 120)
           (lambda ()
             (should (equal '(("again") ("alpha"))
                            (mapcar (lambda (v) (plist-get v :rows)) (emacsvox-terminal--result-views)))))))))

(ert-deftest emacsvox-eat-results-reused-window ()
  "A fresh shell in the old window must not inherit previous output."
  (dolist (layout '(screen-h tmux-h))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ demo") "other"))
           '(:wait 100) '(:key 13)
           (emacsvox-eat-test--pane layout '("host$ demo" "prior" "host$ ") "other") '(:wait 100)
           (emacsvox-eat-test--pane layout '("host$ ") "away" t) '(:wait 100)
           (emacsvox-eat-test--pane layout '("host$ ") "other") '(:wait 100)
           (lambda () (should-not (emacsvox-terminal--result-views)))
           "demo" '(:wait 100) '(:key 13)
           (emacsvox-eat-test--pane layout '("host$ demo" "new" "host$ ") "other") '(:wait 100)
           (lambda ()
             (should (equal '(("new"))
                            (mapcar (lambda (v) (plist-get v :rows)) (emacsvox-terminal--result-views)))))))))

(ert-deftest emacsvox-eat-results-single-known-pane ()
  "A swap can displace a pane in which no command has been run."
  (dolist (layout '(tmux-h tmux-v))
    (let ((first '("host$ job" "original" "host$ ")) (empty '("host$ ")))
      (emacsvox-eat-test--replay
       41 (if (eq layout 'tmux-v) 6 12)
       (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ job") empty))
             '(:wait 100) '(:key 13) (emacsvox-eat-test--pane layout first empty) '(:wait 120)
             '(:key ?\C-b) '(:key ?}) (emacsvox-eat-test--pane layout first empty t) '(:wait 120)
             (lambda () (should (equal '("original") (plist-get (car (emacsvox-terminal--result-views)) :rows))))
             (emacsvox-eat-test--pane layout empty first) '(:wait 120)
             (lambda () (should-not (emacsvox-terminal--result-views))))))))

(ert-deftest emacsvox-eat-results-identical-panes ()
  "Seeing the same two rows in a neighbor cannot transfer earlier replies."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (ert-info ((symbol-name layout))
      (let ((same '("host$ check" "ok" "host$ ")))
        (emacsvox-eat-test--replay
         41 (if (memq layout '(tmux-v screen-v)) 6 12)
         (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ first") "other"))
               '(:wait 100) '(:key 13)
               (emacsvox-eat-test--pane layout '("host$ first" "earlier" "host$ ") "other") '(:wait 100)
               "check" '(:wait 100) '(:key 13)
               (emacsvox-eat-test--pane layout '("host$ first" "earlier" "host$ check" "ok" "host$ ") "other")
               '(:wait 100)
               (emacsvox-eat-test--pane layout same same t) '(:wait 100)
               (lambda () (should-not (emacsvox-terminal--result-views)))
               "check" '(:wait 100) '(:key 13)
               (emacsvox-eat-test--pane layout '("host$ check" "ok" "host$ check" "ok" "host$ ") same t)
               '(:wait 100)
               (lambda ()
                 (should (equal '(("ok"))
                                (mapcar (lambda (v) (plist-get v :rows)) (emacsvox-terminal--result-views)))))
               (emacsvox-eat-test--pane layout same same) '(:wait 100)
               (lambda () (should-not (emacsvox-terminal--result-views)))))))))

(ert-deftest emacsvox-eat-results-visible-duplicate ()
  "An old reply still visible elsewhere cannot prove a swap."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (ert-info ((symbol-name layout))
      (let ((first '("host$ job" "alpha" "host$ "))
            (second '("host$ job" "bravo" "host$ ")))
        (emacsvox-eat-test--replay
         41 (if (memq layout '(tmux-v screen-v)) 6 12)
         (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ job") "other"))
               '(:wait 100) '(:key 13) (emacsvox-eat-test--pane layout first "other") '(:wait 120)
               (emacsvox-eat-test--pane layout '("host$ job") first t) '(:wait 100) '(:key 13)
               (emacsvox-eat-test--pane layout second first t) '(:wait 100)
               (emacsvox-eat-test--pane layout first first t) '(:wait 100)
               (lambda () (should-not (emacsvox-terminal--result-views)))))))))

(ert-deftest emacsvox-eat-results-interrupted-pane ()
  "Keep proven lines and mark the break when leaving a running command."
  (dolist (layout '(tmux-h screen-h))
    (let ((running '("host$ task" "started" "")))
      (emacsvox-eat-test--replay
       41 12
       (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ task") "other"))
             '(:wait 100) '(:key 13) (emacsvox-eat-test--pane layout running "other") '(:wait 100)
             (emacsvox-eat-test--pane layout '("host$ ") running t) '(:wait 100)
             (lambda () (should-not (emacsvox-terminal--result-views)))
             (emacsvox-eat-test--pane layout running "other") '(:wait 100)
             (lambda ()
               (let ((view (car (emacsvox-terminal--result-views))))
                 (should (equal '("started" nil) (plist-get view :rows)))
                 (should-not (plist-get view :running)))))))))

(ert-deftest emacsvox-eat-results-interrupted-rotation ()
  "A different shell at the same coordinates cannot own a running reply."
  (let ((running '("host$ task" "started" ""))
        (ready '("host$ check" "other" "host$ ")))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ check") "other"))
           '(:wait 100) '(:key 13) (emacsvox-eat-test--pane 'tmux-h ready "other") '(:wait 120)
           (emacsvox-eat-test--pane 'tmux-h '("host$ task") ready t) '(:wait 120)
           '(:key 13) (emacsvox-eat-test--pane 'tmux-h running ready t) '(:wait 100)
           '(:key ?\C-b) '(:key ?\C-o)
           (emacsvox-eat-test--pane 'tmux-h ready running t) '(:wait 120)
           (lambda ()
             (let ((view (car (emacsvox-terminal--result-views))))
               (should (equal '("other") (plist-get view :rows)))
               (should-not (plist-get view :running))))
           (emacsvox-eat-test--pane 'tmux-h running ready) '(:wait 100)
           (lambda () (should (equal '("started" nil) (plist-get (car (emacsvox-terminal--result-views)) :rows))))))))

(ert-deftest emacsvox-eat-results-joined-pane-prompt ()
  "Follow a prompt sharing its row with output after using another pane."
  (dolist (layout '(tmux-h screen-h))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ task") "other"))
           '(:wait 120) '(:key 13)
           (emacsvox-eat-test--pane layout '("host$ task" "onehost$ ") "other") '(:wait 150)
           (emacsvox-eat-test--pane layout '("host$ other") "first" t) '(:wait 150) '(:key 13)
           (emacsvox-eat-test--pane layout '("host$ other" "two" "host$ ") "first" t) '(:wait 150)
           (emacsvox-eat-test--pane layout '("host$ task" "onehost$ more") "other") '(:wait 150) '(:key 13)
           (emacsvox-eat-test--pane layout '("host$ task" "onehost$ more" "next" "host$ ") "other")
           '(:wait 150)
           (lambda ()
             (should (equal (mapcar (lambda (v) (plist-get v :rows)) (emacsvox-terminal--result-views))
                            '(("next") ("one")))))))))

(ert-deftest emacsvox-eat-results-status-change-at-bottom ()
  "A clock change below the input row cannot prove a scroll."
  (emacsvox-eat-test--replay
   40 6
   (list "\e[?1049hprevious\r\npage\r\nof\r\ntext\r\nhost$ demo\e[6;1H[lab] 0:sh* 12:00\e[5;11H"
         '(:wait 160) '(:key 13) "\e[6;17H1\e[5;11H" '(:wait 150)
         (lambda ()
           (should (plist-get (car (emacsvox-terminal--result-views)) :running))
           (should-not (plist-get (car (emacsvox-terminal--result-views)) :rows)))
         "\e[H\e[Kof\r\n\e[Ktext\r\n\e[Khost$ demo\r\n\e[Kanswer\r\n\e[Khost$ "
         '(:wait 150)
         (lambda () (should (equal '("answer") (plist-get (car (emacsvox-terminal--result-views)) :rows)))))))

(ert-deftest emacsvox-eat-results-marked-prompts ()
  "Keep marked multiline prompts and a following draft out of history."
  (dolist (reply '(("\r\nanswer\r\n" "answer") ("\r\ntext" "text")))
    (emacsvox-eat-test--replay
     40 9
     (list "\e]51;e;B\e\\work ❯ \e]51;e;C\e\\demo" '(:wait 120) '(:key 13)
           (concat "\e]51;e;G\e\\" (car reply)
                   "\e]51;e;H;0\e\\\e]51;e;J\e\\\e]51;e;B\e\\project\r\n")
           '(:wait 100)
           "elsewhere ❯ \e]51;e;C\e\\draft" '(:wait 200)
           (lambda ()
             (let ((view (car (emacsvox-terminal--result-views))))
               (should (equal (plist-get view :rows) (cdr reply)))
               (should-not (plist-get view :running))))))))

(ert-deftest emacsvox-eat-results-after-trim ()
  "Report an erased boundary and retain the provable tail of a long reply."
  (let ((eat-term-scrollback-size 34))
    (emacsvox-eat-test--replay
     40 5
     (list "host$ demo" '(:wait 120) '(:key 13)
           (concat "\r\n" (mapconcat (lambda (n) (format "row %d\r\n" n)) (number-sequence 1 25))
                   "host$ ")
           '(:wait 200)
           (lambda ()
             (let* ((view (car (emacsvox-terminal--result-views))) (rows (plist-get view :rows)))
               (should (equal (last rows 3) '("row 23" "row 24" "row 25")))
               (should (or (plist-get view :truncated) (null (car rows))))
               (should-not (plist-get view :running))))))))

(ert-deftest emacsvox-eat-results-verified-submission ()
  "Exclude failed sends, empty Return, protected input and the next process."
  (emacsvox-eat-test--replay
   40 8
   (list "host$ demo" '(:wait 120)
         (lambda ()
           (should-error (emacsvox-terminal--deliver-input 1 ?\r (lambda () (error "Failed send"))))
           (should-not (emacsvox-terminal--result-views)))
         '(:key 13) "\r\nvisible \e[8mhidden\e[0m\r\nhost$ " '(:wait 200)
         '(:key 13) "\r\nhost$ " '(:wait 160)
         (lambda ()
           (let ((views (emacsvox-terminal--result-views)))
             (should (= 1 (length views)))
             (should (equal "visible" (string-trim (car (plist-get (car views) :rows)))))))
         "login" '(:wait 100) '(:key 13) "\r\nPassword: " '(:wait 100)
         '(:password "sample") "sample\r\nwelcome\r\nhost$ " '(:wait 200)
         (lambda () (should-not emacsvox-terminal--result-history) (should-not emacsvox-terminal--result-pending))
         "retry" '(:wait 100) '(:key 13) "\r\nitem\r\n" '(:wait 180)
         (lambda ()
           (should emacsvox-terminal--result-history)
           (emacsvox-terminal--clear-transient-state)
           (should-not emacsvox-terminal--result-history)
           (should-not emacsvox-terminal--result-pending)))))

(ert-deftest emacsvox-eat-results-after-scrolling ()
  "Recover ordinary scrollback and identify a missed section in a pane."
  (dolist (status '(nil "[lab] 0:sh*" "  0 shell"))
    (emacsvox-eat-test--replay
     40 6
     (list (concat (when status (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row status) "\e[H\e[1;5r"))
                   "host$ demo")
           '(:wait 100) '(:key 13) "\r\none\r\ntwo\r\n" '(:wait 200)
           (lambda ()
             (let ((current (car (emacsvox-terminal--result-views))))
               (should (plist-get current :running))
               (should (equal (plist-get current :rows) '("one" "two")))))
           "three\r\nfour\r\nfive\r\nsix\r\nseven\r\neight\r\nhost$ " '(:wait 200)
           (lambda ()
             (let ((views (emacsvox-terminal--result-views)))
               (should (= 1 (length views)))
               (should-not (plist-get (car views) :running))
               (should (equal (plist-get (car views) :rows)
                              (append '("one" "two") (if status '(nil) '("three" "four"))
                                      '("five" "six" "seven" "eight"))))))))))

(ert-deftest emacsvox-eat-results-ignore-speech-preferences ()
  "Keep output for explicit review even with no automatic speech."
  (emacsvox-eat-test--replay
   40 8
   (list (lambda () (setq-local emacsvox-eat-autospeak nil))
         "host$ first" '(:wait 160) '(:key 13)
         "\r\nsame\r\nsame\r\nhost$ " '(:wait 200)
         "second" '(:wait 100) '(:key 13)
         "\r\nhost$ " '(:wait 200)
         "draft" '(:wait 100) '(:speech)
         (lambda ()
           (let ((views (emacsvox-terminal--result-views)))
             (should (= 2 (length views)))
             (should-not (plist-get (car views) :rows))
             (should (equal (plist-get (cadr views) :rows) '("same" "same")))
             (should-not (string-match-p "host\\|draft\\|first\\|second" (prin1-to-string views)))))
         '(:sent "\r\r"))))

(ert-deftest emacsvox-eat-results-bounded-independently-of-speech ()
  "Keep the recent end of a long result, including repeated and blank lines."
  (let ((emacsvox-terminal--result-limit 2)
        (emacsvox-terminal--result-line-limit 4)
        (emacsvox-terminal--result-character-limit 13))
    (emacsvox-eat-test--replay
     40 12
     (list "host$ first" '(:wait 100) '(:key 13) "\r\nOLD\r\nhost$ " '(:wait 100)
           "next" '(:wait 100) '(:key 13) "\r\n1\r\n2\r\n3\r\n\r\n3\r\nhost$ " '(:wait 160)
           "last" '(:wait 100) '(:key 13) "\r\n0123456789\r\nend\r\nhost$ " '(:wait 160)
           (lambda ()
             (let ((views (emacsvox-terminal--result-views)))
               (should (= 2 (length views)))
               (should (seq-every-p (lambda (view) (plist-get view :truncated)) views))
               (should (equal (plist-get (car views) :rows) '("end")))
               (should (equal (plist-get (cadr views) :rows) '("2" "3" "" "3")))))))))

(provide 'emacsvox-terminal-results-tests)
;;; emacsvox-terminal-results-tests.el ends here
