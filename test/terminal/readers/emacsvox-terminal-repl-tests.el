;;; emacsvox-terminal-repl-tests.el --- Interactive prompts and returning from a pager  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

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
                                 :area (emacsvox-terminal--application-area screen direct))))))
       (resolve (action screen _now)
         (let* ((before (plist-get action :before))
                (origin (plist-get action :origin))
                (start (plist-get origin :cursor-row))
                (returning (eq (plist-get action :operation) 'return))
                (rows (plist-get screen :rows))
                (end (plist-get screen :cursor-row))
                (line (and end (nth end rows))))
           (when (emacsvox-terminal--same-area-p (plist-get before :area)
                               (emacsvox-terminal--application-area screen (plist-get before :direct)))
             (when (or returning (equal (nth start rows) (nth start (plist-get origin :rows))))
               (if (and (emacsvox-terminal--visible-cursor-p screen)
                        (or (equal line primary) (equal line continuation))
                        (= (string-width line) (plist-get screen :cursor-column))
                        (or returning (< start end)))
                   (let ((results (list (if (equal line primary)
                                            (list 'prompt 'ready line)
                                          '(selection continuation "Continuation")))))
                     (when (and (not returning) (< (1+ start) end))
                       (push (list 'output 'collected-output
                                   (emacsvox-terminal--list-slice rows (1+ start) end))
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
                   (emacsvox-terminal--readers
                    (cons (emacsvox-eat-test--repl primary continuation) emacsvox-terminal--readers))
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
    (let* ((emacsvox-terminal--readers (cons (emacsvox-eat-test--repl "db=> " "db-> ") emacsvox-terminal--readers))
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
                 (should-not (plist-get emacsvox-terminal--screen-snapshot :reader-field))
                 (should-not (plist-get emacsvox-terminal--screen-snapshot :activity)))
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
             (let* ((activity (plist-get emacsvox-terminal--screen-snapshot :activity))
                    (caller (plist-get activity :return-to)))
               (should-not (plist-get emacsvox-terminal--screen-snapshot :reader-field))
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
                                             (emacsvox-terminal--before-command)))))
                   ('failure (list (lambda ()
                                     (eat-term-set-parameter
                                      eat-terminal 'input-function (lambda (&rest _) (error "Failed send")))
                                     (should-error (eat-self-input 1 13)))))
                   ('mute (list '(:key 13) (lambda () (emacsvox-terminal--set-alternate-policy 'output nil)))))
                 (list "\r\nprivate result\r\n>>> " '(:wait 150)
                       '(:speech) (lambda () (emacsvox-terminal--set-alternate-policy 'output 'automatic))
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
           (lambda () (should-not (plist-get emacsvox-terminal--screen-snapshot :reader-field)))
           '(:sent "\r")))))

(ert-deftest emacsvox-eat-interpreter-abandoned-repaint ()
  "A partial cursor move cannot authorise a submission or revive stale input."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (dolist (reason '(expired changed-row changed-prompt concealed))
      (ert-info ((format "%s in %s" reason status))
        (emacsvox-eat-test--interpreter
         status "python3"
         (append
          (list "\r\n>>> " '(:wait 120) '(:speech "Python")
                "\r" '(:wait 100)
                (lambda ()
                  (should-not (emacsvox-terminal--repl-open emacsvox-terminal--screen-snapshot nil))
                  (should-not (emacsvox-terminal--repl-key emacsvox-terminal--screen-snapshot ?\C-c nil nil 1))))
          (pcase reason
            ('expired '((:wait 500) "\e[2;2H" (:wait 200) "\e[2;5H"))
            ('changed-row '("\e[3;1H>>> "))
            ('changed-prompt '("... " "\r>>> "))
            ('concealed '("\e[8m>>> \e[0m" "\r>>> ")))
          (list '(:wait 100)
                (lambda ()
                  (should-not (plist-get emacsvox-terminal--screen-snapshot :reader-field)))
                '(:sent "\r"))))))))

(ert-deftest emacsvox-eat-interpreter-repaint-in-another-window ()
  "The same prefix and row in a different window cannot revive a field."
  (emacsvox-eat-test--interpreter
   "[0] 0:work*" "python3"
   (list "\r\n>>> " '(:wait 120) '(:speech "Python")
         "\r" '(:wait 10)
         "\e[2J\e[8;1H[0] 0:work- 1:test*\e[2;1H>>> " '(:wait 310)
         '(:speech "Window 1, test")
         (lambda () (should-not (plist-get emacsvox-terminal--screen-snapshot :reader-field)))
         '(:sent "\r"))
   8))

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
   (list "\e[?1049h\e[6;1H[0] 0:work*\e[Hhost$ pytho" '(:wait 100) '(:speech) ; codespell:ignore pytho
         '(:key ?n) '(:key 13) '(:wait 1500) "n\r\n"
         '(:wait 700) ">>> " '(:wait 120) '(:speech)
         (lambda () (should-not (plist-get emacsvox-terminal--screen-snapshot :reader-field)))
         '(:sent "n\r"))))

(ert-deftest emacsvox-eat-interpreter-late-script-name ()
  "The full command echo can disprove an apparent interactive launch."
  (emacsvox-eat-test--interpreter
   "[0] 0:work*" "python3"
   (list " script.py\r\n>>> " '(:wait 150) '(:speech)
         (lambda () (should-not (plist-get emacsvox-terminal--screen-snapshot :reader-field)))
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
         (lambda () (should-not emacsvox-terminal--activity-action))
         '(:sent "\rx\e[D\C-d"))))

(ert-deftest emacsvox-eat-interpreter-nonpager ()
  "A colon on the last line after a submitted expression is not a page."
  (emacsvox-eat-test--interpreter
   "[0] 0:work*" "python3"
   (list "\r\n>>> " '(:wait 120) '(:speech "Python")
         '(:key ?x) "x" '(:wait 120) '(:speech ?x)
         '(:key 13) "\r\nwaiting\r\n:" '(:wait 300) '(:speech "waiting")
         (lambda () (should-not (plist-get emacsvox-terminal--screen-snapshot :activity)))
         '(:sent "\rx\r"))
   5))

(provide 'emacsvox-terminal-repl-tests)
;;; emacsvox-terminal-repl-tests.el ends here
