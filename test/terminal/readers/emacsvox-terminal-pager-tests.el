;;; emacsvox-terminal-pager-tests.el --- Opening, navigating and leaving documents  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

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
               ('stop (list (lambda () (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command)))))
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
              (setq earlier emacsvox-terminal--activity-action)
              (should earlier)
              (should-not emacsvox-terminal--alternate-submission))
            '(:key ?\s)
            (lambda ()
              (should-not (eq earlier emacsvox-terminal--activity-action))
              (emacsvox-terminal--expire-activity-action
               (current-buffer) emacsvox-terminal--generation earlier #'ert-fail)
              (emacsvox-terminal--expire-activity-action
               (current-buffer) (1- emacsvox-terminal--generation) emacsvox-terminal--activity-action #'ert-fail)))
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
               (should-not emacsvox-terminal--activity-action)
               (error "Failed send")))
            (should-error (eat-self-input 1 ?\s))
            (should-not emacsvox-terminal--activity-action)))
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
              "\e[HINACTIVE\e[7m \e[mone\e[K\r\ntwo\r\nthree\r\nfour\r\n:") ; codespell:ignore mone
            '(:wait 100) '(:speech)
            (lambda ()
              (should (string-match-p "\nINACTIVE" (emacsvox-eat-test--review-text)))))
      '((:key ?\s) "\e[3;1Hfive\e[K\r\nsix\e[K\r\n:" (:wait 100) (:speech)
        (:sent "\r "))))))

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
            (should-not (string-match-p "SECRET" (prin1-to-string emacsvox-terminal--last-screen-diff)))
            (should-not (string-match-p "SECRET" (plist-get emacsvox-terminal--screen-snapshot :text))))))))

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
            (should (equal (seq-take (plist-get emacsvox-terminal--screen-snapshot :rows) 4)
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
                       (emacsvox-terminal--check-foreground))))
           ('focus (lambda ()
                     (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p)
                                (lambda () nil)))
                       (emacsvox-terminal--check-foreground)))))
         (if (eq interrupt 'review) '(:speech "Current terminal row 5 of 6: :") '(:speech)))
        '("\e[3;1Hseven\e[K\r\neight\e[K\e[5;2H" (:wait 100) (:speech)
          (:key ?\s) "\e[Hnine\e[K\r\nten\e[K\r\neleven\e[K\r\ntwelve\e[K\r\n:"
          (:wait 100) (:speech "nine\nten\neleven\ntwelve") (:sent "\r  ")))))))

(ert-deftest emacsvox-eat-alternate-output-less-pages ()
  "Read the document once on entering less and once for each page advance."
  (let ((open "\e[Hfirst\e[K\r\nsecond\r\nthird\r\nfourth\r\n\e[7mnotes.org\e[m")
        (next "\e[Hfifth\e[K\r\nsixth\e[K\r\nseventh\r\neighth\r\n:\e[K")
        (space (lambda () (eat-self-input 1 ?\s))))
    (let ((emacsvox-terminal--maximum-output-lines 2))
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
                 (lambda () (setq emacsvox-terminal--alternate-screen-output nil))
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
                         (when (eq (plist-get args :module) 'terminal)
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
          (emacsvox-terminal--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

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
      (list (lambda () (emacsvox-terminal--set-alternate-policy 'output nil)))
      '((:key down) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:"
        (:wait 100) (:speech) (:sent "\r\e[B"))))))

(ert-deftest emacsvox-eat-pager-arrows-read-only-a-confirmed-scroll ()
  "Follow one exposed row above a pager prompt on either display."
  (dolist (alternate '(t nil))
    (with-temp-buffer
      (let ((eat-terminal (emacsvox-eat-test--make-terminal))
            speech actions)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p) #'always)
                      ((symbol-function 'emacsvox-terminal--following-live-p) #'always)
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
          (emacsvox-terminal--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-pager-fixture-bounds-repaint-and-retains-review ()
  "A less-shaped repaint stays quiet but remains explicitly reviewable."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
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
            (should (plist-get emacsvox-terminal--last-screen-diff :text-changed))
            (should (plist-get emacsvox-terminal--last-changed-screen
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
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-pager-search-fixture-retains-styled-match ()
  "A less-shaped search match is silent automatically but frozen with style."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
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
            (should (plist-get emacsvox-terminal--last-screen-diff :style-changed))
            (should-not emacsvox-terminal--last-likely-focus)
            (should
             (memq
              'inverse-like
              (emacsvox-eat-test--traits-for-text
               emacsvox-terminal--last-changed-screen "42")))
            (emacsvox-eat-speak-last-change)
            (emacsvox-eat-speak-visible-screen)
            (should (= (length submissions) 2))
            (should
             (seq-some
              (lambda (submission)
                (string-match-p "Item 42" (car submission)))
              submissions)))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(provide 'emacsvox-terminal-pager-tests)
;;; emacsvox-terminal-pager-tests.el ends here
