;;; emacsvox-terminal-control-tests.el --- Finders, staging, dialogues and mixers  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-direct-entry-blank-then-finder ()
  "Keep a blank transition out of the first confirmed selection."
  (emacsvox-eat-test--replay
   40 7
   (append (emacsvox-eat-test--shell-start "pick" nil)
           (list '(:key ?\r) "\r\n\e[?1049h\e[2J\e[H" '(:wait 130) '(:speech)
                 (emacsvox-eat-test--finder "" '(alpha "beta") 2 "PRIVATE")
                 '(:wait 120) '(:speech "alpha, 2 matches")
                 '(:wait 2500) '(:speech) '(:sent "\r")))))

(ert-deftest emacsvox-eat-direct-entry-incomplete-control ()
  "Announce unconfirmed displays at the deadline and release their actions."
  (dolist (partial (list "" (emacsvox-eat-test--finder "" '("alpha" "beta") 2)
                         "\e[?25l+---- AlsaMixer v1.2 ----+"))
    (emacsvox-eat-test--replay
     40 12
     (append (emacsvox-eat-test--shell-start "pick" nil)
             (list '(:key ?\r) (concat "\r\n\e[?1049h\e[2J\e[H" partial)
                   '(:wait 130) '(:speech)
                   '(:wait 2500) '(:speech "Terminal application screen entered")
                   (lambda () (should-not emacsvox-terminal--activity-action))
                   '(:wait 2500) '(:speech) '(:sent "\r"))))))

(ert-deftest emacsvox-eat-finder-query-selection-and-preview ()
  "Combine verified typing, filtering, selection and return to the shell."
  (let ((emacsvox-character-echo t) (emacsvox-word-echo nil))
    (dolist (layout '(direct partial "[0] 0:bash*" "   0 bash"))
      (dolist (preview '(nil "PRIVATE"))
        (ert-info ((format "Layout %S preview %S" layout preview))
          (cl-labels ((show (query choices count &optional later)
                        (emacsvox-eat-test--finder query choices count (or later preview))))
            (emacsvox-eat-test--replay
             40 7
             (append
              (emacsvox-eat-test--finder-start layout preview)
              (list '(:key ?b) '(:key ?t) (show "bt" '(beta) 1)
                    '(:wait 100) '(:speech "bt" "beta, 1 match")
                    '(:key ?\C-u) (show "" '(alpha "beta" "gamma") 3)
                    '(:wait 100) '(:speech "bt" "alpha, 3 matches")
                    '(:key up) (show "" '("alpha" beta "gamma") 3)
                    '(:wait 100) '(:speech "beta")
                    (show "" '("alpha" beta "gamma") 3 "STALE")
                    '(:wait 100) '(:speech)
                    '(:key ?z) '(:key ?z) '(:key ?z) (show "zzz" nil 0)
                    '(:wait 100) '(:speech "zzz" "No matches")
                    '(:key 127) (show "zz" nil 0)
                    '(:wait 100) '(:speech deletion ?z)
                    '(:key 127) (show "z" nil 0)
                    '(:wait 100) '(:speech deletion ?z)
                    '(:key 127) (show "" '(alpha "beta" "gamma") 3)
                    '(:wait 100) '(:speech deletion ?z "alpha, 3 matches")
                    '(:key ?\r)
                    (concat (when (eq layout 'direct) "\e[?1049l")
                            "\e[2;1H\e[Jalpha\r\nhost$ "
                            (when (stringp layout)
                              (concat "\e[7;1H" (emacsvox-eat-test--status-row layout) "\e[3;7H")))
                    '(:wait 100)
                    (append '(:speech) (when (eq layout 'direct) '("Terminal application screen exited"))
                            '("alpha" "host$ "))
                    '(:sent "\rbt\C-u\e[Azzz\177\177\177\r"))))))))))

(ert-deftest emacsvox-eat-finder-cancel-and-quiet-echo ()
  "Reverse layout, muted typing, no stale result on cancellation."
  (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
    (emacsvox-eat-test--replay
     40 7
     (append
      (emacsvox-eat-test--finder-start 'partial "private" t)
      (list '(:key ?b) (emacsvox-eat-test--finder "b" '(beta) 1 "private" t)
            '(:wait 100) '(:speech "beta, 1 match")
            '(:key ?\C-c) "\e[2;1H\e[Jhost$ " '(:wait 100) '(:speech "host$ ")
            "echo ok" '(:wait 100) '(:speech)
            '(:key ?\r) "\r\nok\r\nhost$ " '(:wait 100) '(:speech "ok\nhost$ ")
            '(:sent "\rb\C-c\r"))))))

(ert-deftest emacsvox-eat-finder-return-cannot-cross-windows ()
  "Cancel the acceptance even on a switch back before the result settles."
  (emacsvox-eat-test--replay
   40 7
   (append
    (emacsvox-eat-test--finder-start "[0] 0:bash*")
    (list '(:key ?\r)
          "\e[7;1H[0] 1:bash*\e[H\e[Khost$ other\e[2;1H\e[K"
          "\e[H\e[Khost$ pick\e[2;1H\e[Jlate\r\nhost$ \e[7;1H[0] 0:bash*\e[3;7H"
          '(:wait 100) '(:speech) '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-finder-return-cannot-cross-resize ()
  "Discard a result drawn in another layout even if the calling row matches."
  (emacsvox-eat-test--replay
   40 7
   (append
    (emacsvox-eat-test--finder-start "[0] 0:bash*")
    (list '(:key ?\r)
          (lambda () (eat-term-resize eat-terminal 51 7))
          "\e[H\e[Khost$ pick\e[2;1H\e[Jlate\r\nhost$ \e[7;1H[0] 0:bash*\e[3;7H"
          '(:wait 100) '(:speech) '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-finder-fresh-movement-after-resize ()
  "Do not speak an old action on resize. Resume on the next clear movement."
  (emacsvox-eat-test--replay
   40 7
   (append
    (emacsvox-eat-test--finder-start 'direct)
    (list '(:key up)
          (lambda () (eat-term-resize eat-terminal 51 7))
          (emacsvox-eat-test--finder "" '("alpha" beta "gamma") 3)
          '(:wait 100) '(:speech)
          '(:key down) (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3)
          '(:wait 100) '(:speech "alpha") '(:sent "\r\e[A\e[B")))))

(ert-deftest emacsvox-eat-finder-resize-forgets-the-submitted-row ()
  "A fresh acceptance can confirm the prompt but cannot recover old output."
  (emacsvox-eat-test--replay
   40 7
   (append
    (emacsvox-eat-test--finder-start 'direct)
    (list (lambda () (emacsvox-eat-test--alternate-resize 4 40))
          (lambda () (emacsvox-eat-test--alternate-resize 7 40))
          (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3)
          '(:wait 120) '(:speech)
          '(:key up) (emacsvox-eat-test--finder "" '("alpha" beta "gamma") 3)
          '(:wait 120) '(:speech "beta")
          '(:key ?\r) "\e[?1049l\e[H\e[Jhost$ pick\r\nPRIVATE\r\nhost$ "
          '(:wait 120) '(:speech "Terminal application screen exited" "host$ ")
          '(:sent "\r\e[A\r")))))

(ert-deftest emacsvox-eat-finder-wrapped-command-and-delayed-return ()
  "Preserve a caller over an empty line, a wrapped command and a late prompt."
  (dolist (stop '(nil t))
    (let ((command (concat "host$ " (make-string 34 ?x) " pick")))
      (emacsvox-eat-test--replay
       40 7
       (list command '(:wait 100) (list :speech command)
             '(:key ?\r) "\r\n" '(:wait 100) '(:speech)
             (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3 nil nil 1)
             '(:wait 100) '(:speech "alpha, 3 matches")
             '(:key ?\r) "\e[3;1H\e[Jactual answer" '(:wait 100) '(:speech)
             "\r\nhost$ " '(:wait 10)
             (if stop (lambda () (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command)))
               #'ignore)
             '(:wait 100) (if stop '(:speech) '(:speech "actual answer" "host$ "))
             '(:sent "\r\r"))))))

(ert-deftest emacsvox-eat-finder-delayed-highlight ()
  "The count and selection can settle separately or arrive after cancellation."
  (let ((emacsvox-character-echo t))
    (dolist (expired '(nil t))
      (emacsvox-eat-test--replay
       40 7
       (append
        (emacsvox-eat-test--finder-start 'partial)
        (list '(:key ?b)
              (emacsvox-eat-test--finder "b" '("beta") 1 "stale")
              '(:wait 110) '(:speech ?b)
              (if expired '(:wait 2100) '(:wait 90))
              (emacsvox-eat-test--finder "b" '(beta) 1 "private")
              '(:wait 100) (if expired '(:speech) '(:speech "beta, 1 match"))
              '(:sent "\rb")))))))

(ert-deftest emacsvox-eat-finder-guards-and-controls ()
  "Muted finder results cannot fall through to a preview or generic row speech."
  (dolist (muted '(output focus typing paste))
    (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
      (emacsvox-eat-test--replay
       40 7
       (append
        (emacsvox-eat-test--finder-start "0 shell" "private")
        (list (lambda ()
                (pcase muted
                  ('output (setq emacsvox-terminal--alternate-screen-output nil))
                  ('focus (setq emacsvox-eat-autospeak nil))
                  ('typing (setq emacsvox-terminal--alternate-screen-editing nil))
                  ('paste (setq emacsvox-terminal--output-skip-row-p 'protected))))
              '(:key ?b) (emacsvox-eat-test--finder "b" '(beta) 1 "private")
              '(:wait 100) (if (eq muted 'typing) '(:speech "beta, 1 match") '(:speech))
              '(:sent "\rb")))))))

(ert-deftest emacsvox-eat-finder-prompt-beside-query ()
  "Screen can restore a shell immediately beside the last typed query."
  (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
    (emacsvox-eat-test--replay
     40 7
     (append
      (emacsvox-eat-test--finder-start "0 shell")
      (list '(:key ?b) '(:key ?t)
            (emacsvox-eat-test--finder "bt" '(beta) 1)
            '(:wait 100) '(:speech "beta, 1 match")
            '(:key ?\C-c) "host$ " '(:wait 100) '(:speech "host$ ")
            "echo done" '(:wait 100) '(:speech)
            (lambda () (should-not (plist-get emacsvox-terminal--screen-snapshot :activity)))
            '(:key ?\r)
            "\e[1;6r\e[6;16H\r\ndone\r\nhost$ "
            '(:wait 100) '(:speech "done" "host$ ") '(:sent "\rbt\C-c\r"))))))

(ert-deftest emacsvox-eat-finder-split-echo ()
  "A partial query must not announce an intermediate match."
  (let ((emacsvox-character-echo t))
    (emacsvox-eat-test--replay
     40 7
     (append (emacsvox-eat-test--finder-start 'direct nil)
             (list '(:key ?b) '(:key ?t)
                   (emacsvox-eat-test--finder "b" '(beta) 1)
                   '(:wait 170) '(:speech)
                   (emacsvox-eat-test--finder "bt" '(beta) 1)
                   '(:wait 100) '(:speech "bt" "beta, 1 match")
                   '(:sent "\rbt"))))))

(ert-deftest emacsvox-eat-finder-result-beside-preview ()
  "Only a confirmed appended result can be read beside the old preview frame."
  (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
    (dolist (accept '(t nil))
      (emacsvox-eat-test--replay
       40 7
       (append
        (emacsvox-eat-test--finder-start "0 shell" "private")
        (list '(:key ?b) '(:key ?t)
              (emacsvox-eat-test--finder "bt" '(beta) 1 "private")
              '(:wait 100) '(:speech "beta, 1 match")
              (if accept '(:key ?\r) '(:key ?\C-c))
              (if accept "\e[1;6r\e[6;5Hbeta\r\n\e[Khost$ " "host$ ")
              '(:wait 100) (if accept '(:speech "beta" "host$ ") '(:speech "host$ "))
              (if accept '(:sent "\rbt\r") '(:sent "\rbt\C-c"))))))))

(ert-deftest emacsvox-eat-finder-needs-a-styled-field ()
  "Ordinary numbered output ending at a greater-than prompt is not a finder."
  (emacsvox-eat-test--replay
   40 6
   (list "\e[?1049h  0/3 ───────\r\n> " '(:wait 100) '(:speech)
         (lambda () (should-not (plist-get emacsvox-terminal--screen-snapshot :activity)))
         '(:key ?x) "x" '(:wait 100) '(:speech) '(:sent "x"))))

(ert-deftest emacsvox-eat-finder-concealed-and-ambiguous ()
  "A concealed or duplicate match must stay out of automatic speech."
  (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
    (dolist (choices '(("secret") (secret private) (secret)))
      (emacsvox-eat-test--replay
       40 7
       (append
        (emacsvox-eat-test--finder-start 'direct)
        (list '(:key ?s)
              (let ((display (emacsvox-eat-test--finder "s" choices (length choices))))
                (if (equal choices '(secret))
                    ;; EAT needs an explicit background to render
                    ;; concealment on an inverse selection.
                    (string-replace "secret" "\e[48;2;12;24;36;8msecret\e[m" display) display))
              '(:wait 120) '(:speech) '(:sent "\rs")))))))

(ert-deftest emacsvox-eat-finder-interrupted-turn ()
  "The preview cannot finish a move. Stop and explicit review cancel it."
  (dolist (interruption (list (lambda () (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command)))
                              #'emacsvox-eat-test--review-text))
    (emacsvox-eat-test--replay
     40 7
     (append
      (emacsvox-eat-test--finder-start "[0] 0:bash*" "private")
      (list '(:key up) (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3 "stale")
            '(:wait 100) '(:speech) interruption
            (emacsvox-eat-test--finder "" '("alpha" beta "gamma") 3 "private")
            '(:wait 100) '(:speech)
            '(:key down) (emacsvox-eat-test--finder "" '(alpha "beta" "gamma") 3)
            '(:wait 100) '(:speech "alpha") '(:sent "\r\e[A\e[B"))))))

(defun emacsvox-eat-test--staging-question (number total)
  "Render a Git question at hunk NUMBER of TOTAL."
  (format "(%d/%d) Stage this hunk [y,n,q,a,d,k,K,j,J,g,/,e,p,P,?]? " number total))

(defun emacsvox-eat-test--staging-start (&optional status)
  "Open a Git staging question above optional STATUS in a 40 by 28 terminal."
  (append
   (if status
       (list (concat "\e[?1049h\e[28;1H" (emacsvox-eat-test--status-row status)
                     "\e[Hhost$ git add -p")
             '(:wait 100) '(:speech))
     (emacsvox-eat-test--shell-start "git add -p" nil))
   (list '(:key ?\r)
         (concat "\r\ndiff --git a/plan b/plan\r\n--- a/plan\r\n+++ b/plan\r\n"
                 "@@ -1,2 +1,2 @@\r\n same\r\n-old\r\n+new\r\n"
                 (emacsvox-eat-test--staging-question 1 2))
         '(:wait 110) '(:speech "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?"))))

(ert-deftest emacsvox-eat-patch-repeated-question ()
  "Read each real change once and wait for the actual shell to return."
  (dolist (status '(nil "[0] 0:bash*" "0 shell"))
    (emacsvox-eat-test--replay
     40 28
     (append
      (emacsvox-eat-test--staging-start status)
      (list (lambda ()
              (let ((why (emacsvox-terminal--explain-view)))
                (should (string-match-p "Git staging" why))
                (should-not (string-match-p "plan\\|old\\|new" why))))
            #'emacsvox-eat-speak-active-area
            '(:speech "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?")
            '(:key ?n) "n" '(:wait 120) '(:speech)
            '(:key ?\r) "\r\n@@ -10 +10 @@ context\r\n-old\r\n" '(:wait 120) '(:speech)
            (concat "+new\r\n" (emacsvox-eat-test--staging-question 2 2))
            '(:wait 120) '(:speech "plan, hunk 2 of 2\nRemoved old\nAdded new\nStage this hunk?")
            '(:key ?n)
            (concat "n\r\n\r\ndiff --git a/next file b/next file\r\n--- a/next file\r\n"
                    "+++ b/next file\t\r\n@@ -7 +7 @@\r\n-first\r\n+last\r\n"
                    (emacsvox-eat-test--staging-question 1 1))
            '(:wait 120) '(:speech "next file, hunk 1 of 1\nRemoved first\nAdded last\nStage this hunk?")
            '(:key ?q) "q\r\n\r\nhost$ " '(:wait 120) '(:speech "host$ ")
            '(:sent "\rn\rnq"))))))

(ert-deftest emacsvox-eat-patch-no-stale-answers ()
  "A redraw alone cannot answer a question or repeat the last decision."
  (dolist (interrupt '(stop timeout window))
    (emacsvox-eat-test--replay
     40 28
     (append
      (emacsvox-eat-test--staging-start "[0] 0:bash*")
      (list '(:key ?n) "\e[28;1H[0] 0:git* \e[10;16H" '(:wait 120) '(:speech)
            (pcase interrupt
              ('stop (lambda () (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command))))
              ('timeout '(:wait 3200))
              ('window "\e[28;1H[0] 1:bash*\e[10;16H"))
            (concat "n\r\n@@ -20 +20 @@\r\n-stale\r\n+other\r\n"
                    (emacsvox-eat-test--staging-question 2 2))
            '(:wait 120) (if (eq interrupt 'window) '(:speech "Window 1, bash") '(:speech))
            '(:sent "\rn"))))))

(ert-deftest emacsvox-eat-patch-bounded-changes ()
  "Keep the question audible after the ordinary output limit."
  (emacsvox-eat-test--replay
   80 22
   (append
    (emacsvox-eat-test--shell-start "git add --patch" nil)
    (list '(:key ?\r)
          (concat "\r\n--- a/file\r\n+++ b/file\r\n@@ -1 +1,9 @@\r\n-previous\r\n"
                  "+a\r\n+b\r\n+c\r\n+d\r\n+e\r\n+f\r\n+g\r\n+h\r\n+i\r\n"
                  (emacsvox-eat-test--staging-question 1 1))
          '(:wait 110)
          (list :speech (concat "file, hunk 1 of 1\nRemoved previous\nAdded a\nAdded b\nAdded c\n"
                                "Added d\nAdded e\nAdded f\nAdded g\n2 additional lines not spoken\n"
                                "Stage this hunk?"))
          #'emacsvox-eat-speak-active-area
          (list :speech (concat "file, hunk 1 of 1\nRemoved previous\nAdded a\nAdded b\nAdded c\n"
                                "Added d\nAdded e\nAdded f\nAdded g\nAdded h\nAdded i\nStage this hunk?"))
          '(:sent "\r")))))

(ert-deftest emacsvox-eat-patch-margin ()
  "Distinguish an exact fit from a continuation starting with a diff sign."
  (let ((end (make-string 39 ?x)))
    (dolist (tail '("" "end" "+suffix" " and text"))
      (let ((old (concat end tail)))
        (emacsvox-eat-test--replay
         40 14
         (append
          (emacsvox-eat-test--shell-start "git add -p" nil)
          (list '(:key ?\r)
                (concat "\r\n--- a/file\r\n+++ b/file\r\n@@ -1 +1 @@\r\n-" old "\r\n+new\r\n"
                        (emacsvox-eat-test--staging-question 1 1))
                '(:wait 110)
                (list :speech (concat "file, hunk 1 of 1\nRemoved " old "\nAdded new\nStage this hunk?"))
                '(:sent "\r"))))))))

(ert-deftest emacsvox-eat-patch-ambiguous-margin ()
  "Flag uncertain line breaks when more than one full row might wrap."
  (emacsvox-eat-test--replay
   40 14
   (append
    (emacsvox-eat-test--shell-start "git add -p" nil)
    (list '(:key ?\r)
          (concat "\r\n--- a/file\r\n+++ b/file\r\n@@ -1 +1 @@\r\n-" (make-string 39 ?x)
                  "+" (make-string 39 ?y) "\r\n+new\r\n"
                  (emacsvox-eat-test--staging-question 1 1))
          '(:wait 110)
          '(:speech "file, hunk 1 of 1\nLine breaks uncertain. Review the screen\nStage this hunk?")
          '(:sent "\r")))))

(ert-deftest emacsvox-eat-patch-scrolled-header ()
  "Recover the file only where the current output and the visible hunk overlap."
  (emacsvox-eat-test--replay
   80 6
   (append
    (emacsvox-eat-test--shell-start "git add -p" nil)
    (list '(:key ?\r)
          (concat "\r\ndiff --git a/log b/log\r\n--- a/log\r\n+++ b/log\r\n"
                  "@@ -1,3 +1,3 @@\r\n context\r\n-line\r\n+text\r\n more\r\n"
                  (emacsvox-eat-test--staging-question 1 1))
          '(:wait 110) '(:speech "log, hunk 1 of 1\nRemoved line\nAdded text\nStage this hunk?")
          '(:sent "\r")))))

(ert-deftest emacsvox-eat-patch-evidence ()
  "A diff without a staging question and an isolated question stay ordinary output."
  (dolist (text (list "+++ b/path\r\n@@ -1 +1 @@\r\n-old\r\n+new"
                      (emacsvox-eat-test--staging-question 1 1)
                      (concat "@@ -1 +1 @@\r\n-old\r\n+new\r\nunrelated\r\n"
                              (emacsvox-eat-test--staging-question 1 1))
                      (concat "+++ b/path\r\n@@ -1 +1 @@\r\n-old\r\n+new\r\n"
                              (emacsvox-eat-test--staging-question 2 1))))
    (emacsvox-eat-test--replay
     80 12
     (list text '(:wait 120) (lambda () (should-not (plist-get emacsvox-terminal--screen-snapshot :activity)))
           '(:sent "")))))

(ert-deftest emacsvox-eat-patch-late-question ()
  "A partial change that misses its deadline cannot become a fresh launch."
  (emacsvox-eat-test--replay
   40 28
   (append
    (emacsvox-eat-test--staging-start "[0] 0:bash*")
    (list '(:key ?n) "n\r\n@@ -20 +20 @@\r\n-stale\r\n+other\r\n"
          '(:wait 3250) '(:speech)
          (emacsvox-eat-test--staging-question 2 2) '(:wait 110) '(:speech)
          '(:sent "\rn")))))

(ert-deftest emacsvox-eat-patch-split-opening ()
  "Hold a staging diff through a pause before Git draws the question."
  (emacsvox-eat-test--replay
   80 24
   (append
    (emacsvox-eat-test--shell-start "git add -p" nil)
    (list '(:key ?\r) "\r\ndiff --git a/plan b/plan\r\n--- a/plan\r\n+++ b/plan\r\n"
          '(:wait 120) '(:speech)
          "@@ -1 +1 @@\r\n-old\r\n+new\r\n" '(:wait 120) '(:speech)
          (emacsvox-eat-test--staging-question 1 1)
          '(:wait 120) '(:speech "plan, hunk 1 of 1\nRemoved old\nAdded new\nStage this hunk?")
          '(:sent "\r")))))

(defun emacsvox-eat-test--dialogue (lines row column &optional hidden)
  "Frame LINES in a box with the cursor at ROW and COLUMN, possibly HIDDEN.
Each body row has 26 visible cells. Highlighted text uses inverse video."
  (concat "\e[H" (if hidden "\e[?25l" "\e[?25h")
          "┌─────────┤ Trip ├─────────┐\r\n"
          (mapconcat (lambda (line)
                       (let ((width (string-width (replace-regexp-in-string "\e\\[[07]m" "" line))))
                         (concat "│" line (make-string (- 26 width) ?\s) "│\r\n")))
                     lines "")
          "└──────────────────────────┘" (format "\e[%d;%dH" row column)))

(defun emacsvox-eat-test--dialogue-start (box &optional status)
  "Open BOX directly or above an outer STATUS, with automatic feedback."
  (let ((caption (when status (concat "\e[12;1H" (emacsvox-eat-test--status-row status)))))
    (append (if status
                (list (concat "\e[?1049h" caption "\e[Hhost$ choose") '(:wait 100) '(:speech))
              (emacsvox-eat-test--shell-start "choose" nil))
            (list '(:key ?\r) (concat (unless status "\r\n\e[?1049h") "\e[2J" caption box)
                  '(:wait 110)))))

(ert-deftest emacsvox-eat-interpreter-dialogue ()
  "An application can open a menu while a submitted expression is running."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--interpreter
     status "python3"
     (list "\r\n>>> " '(:wait 120) '(:speech "Python")
           '(:key ?x) "x" '(:wait 120) '(:speech ?x) '(:key 13)
           (concat (unless status "\r\n\e[?1049h")
                   (emacsvox-eat-test--dialogue
                    '(" Pick stops" "" "  [*] 1  Beach" "  [ ] 2  Station" ""
                      "    <Ok>    <Cancel>" "") 4 8 t))
           '(:wait 120) '(:speech "Trip\nPick stops\n1 Beach, checked")
           '(:key down) "\e[5;8H" '(:wait 120) '(:speech "2 Station, unchecked")
           '(:sent "\rx\r\e[B"))
     12)))

(ert-deftest emacsvox-eat-dialogue-menu-and-checkbox ()
  "Follow whiptail's hidden cursor and name each changed state once."
  (dolist (status '(nil "[0] 0:bash*" "0 shell"))
    (let* ((box (emacsvox-eat-test--dialogue
                 '(" Pick stops" "" "  [*] 1  Beach" "  [ ] 2  Station" ""
                   "    <Ok>    <Cancel>" "") 4 8 t))
           (first "Trip\nPick stops\n1 Beach, checked"))
      (emacsvox-eat-test--replay
       40 12
       (append (emacsvox-eat-test--dialogue-start box status)
               (list (list :speech first) #'emacsvox-eat-speak-active-area (list :speech first)
                     '(:key down) "\e[5;8H" '(:wait 110) '(:speech "2 Station, unchecked")
                     '(:key 32) "\e[5;5H*\e[5;8H" '(:wait 110) '(:speech "2 Station, checked")
                     "\e[5;5H*\e[5;8H" '(:wait 110) '(:speech)
                     '(:key 9) "\e[7;7H" '(:wait 110) '(:speech "OK button")
                     '(:key 9) "\e[7;15H" '(:wait 110) '(:speech "Cancel button")
                     '(:key 9) "\e[5;8H" '(:wait 110) '(:speech "2 Station, checked")
                     '(:sent "\r\e[B \t\t\t")))))))

(ert-deftest emacsvox-eat-dialogue-list-and-buttons ()
  "Dialog's highlight can move while the cursor stays on the same button."
  (cl-labels ((menu (one two &optional checked)
                (emacsvox-eat-test--dialogue
                 (list " Choose a route" " ┌───────────────────"
                       (if one " │  \e[7m(*) 1  East\e[0m" " │  (*) 1  East")
                       (cond (checked " │  \e[7m(*) 2  West\e[0m")
                             (two " │  \e[7m( ) 2  West\e[0m") (t " │  ( ) 2  West"))
                       " └" "" "    < OK >   <Cancel>") 8 8)))
    (emacsvox-eat-test--replay
     40 12
     (append
      (emacsvox-eat-test--dialogue-start (menu t nil))
      (list '(:speech "Trip\nChoose a route\n1 East, selected")
            '(:key down) (menu t t) '(:wait 110) '(:speech)
            (menu nil t) '(:wait 110) '(:speech "2 West, not selected")
            '(:key 32) (menu nil t t) '(:wait 110) '(:speech "2 West, selected")
            '(:key 9) "\e[8;17H" '(:wait 110) '(:speech "Cancel button")
            '(:key left) "\e[8;8H" '(:wait 110) '(:speech "OK button")
            '(:sent "\r\e[B \t\e[D"))))))

(ert-deftest emacsvox-eat-dialogue-return-after-full-command ()
  "Keep the command when Bash has moved to the next empty row."
  (let ((command (concat "host$ " (make-string 34 ?x)))
        (caption "\e[12;1H[0] 0:bash*")
        (box (emacsvox-eat-test--dialogue '(" Save changes?" "" "    < Yes >   < No >") 4 9)))
    (emacsvox-eat-test--replay
     40 12
     (list (concat "\e[?1049h" caption "\e[H" command "\r\n")
           '(:wait 100) '(:speech)
           '(:key ?\r) (concat "\e[2J" caption box) '(:wait 110)
           '(:speech "Trip\nSave changes?\nYes button")
           '(:key ?\r) (concat "\e[2J" caption "\e[H" command "\r\nhost$ ")
           '(:wait 110) '(:speech "host$ ") '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-dialogue-return-on-padded-last-row ()
  "Screen can pad the previous row and restore the shell on the same row."
  (dolist (prompt '("host$ " "other$ "))
    (dolist (above '("" "earlier output"))
      (let* ((caption (concat "\e[12;1H" (emacsvox-eat-test--status-row "0 shell")))
             (box (emacsvox-eat-test--dialogue '(" Save changes?" "" "    < Yes >   < No >") 4 9)))
        (emacsvox-eat-test--replay
         40 12
         (list (concat "\e[?1049h" caption "\e[10;1H" (format "%-40s" above)
                       "\e[11;1H" (format "%-40s" "host$ choose") "\e[11;13H")
               '(:wait 110) '(:speech)
               '(:key ?\r) (concat "\e[2J" caption box) '(:wait 110)
               '(:speech "Trip\nSave changes?\nYes button")
               '(:key ?\r) (concat "\e[2J" caption "\e[11;1H" prompt) '(:wait 110)
               (if (equal prompt "host$ ") '(:speech "host$ ") '(:speech))
               '(:sent "\r\r")))))))

(ert-deftest emacsvox-eat-dialogue-confirm-and-interrupt ()
  "Do not guess an answer or report a result after review interrupted it."
  (let ((box (emacsvox-eat-test--dialogue '(" Save changes?" "" "    < Yes >   < No >") 4 9)))
    (emacsvox-eat-test--replay
     40 12
     (append
      (emacsvox-eat-test--dialogue-start box)
      (list '(:speech "Trip\nSave changes?\nYes button") '(:key right)
            #'emacsvox-eat-test--review-text "\e[4;18H" '(:wait 110) '(:speech)
            #'emacsvox-eat-speak-active-area '(:speech "Trip\nSave changes?\nNo button")
            '(:key left) "\e[4;9H" '(:wait 110) '(:speech "Yes button")
            '(:key right) "\e[4;18H" '(:wait 110) '(:speech "No button")
            '(:key ?\r) "\e[?1049l\r\nhost$ " '(:wait 110)
            '(:speech "Terminal application screen exited" "host$ ")
            '(:sent "\r\e[C\e[D\e[C\r"))))))

(ert-deftest emacsvox-eat-dialogue-visible-and-protected-fields ()
  "Respect echo preferences. Do not read a field value on entry or review."
  (dolist (hidden '(nil t))
    (let* ((emacsvox-character-echo t) (emacsvox-word-echo nil)
           (opening (if hidden "Trip\nAccess code\nProtected field" "Trip\nDestination\nEdit field"))
           (box (emacsvox-eat-test--dialogue
                 (list (if hidden " Access code" " Destination") ""
                       (if hidden " *****_________" " Paris_________") ""
                       "    <Ok>    <Cancel>") 4 8)))
      (emacsvox-eat-test--replay
       40 12
       (append
        (emacsvox-eat-test--dialogue-start box "[0] 0:bash*")
        (list (list :speech opening)
              (lambda ()
                (let ((text (emacsvox-terminal--explain-view)))
                  (should (string-match-p "Dialogue" text))
                  (should-not (string-match-p "Trip\\|Paris\\|code\\|Destination" text))))
              #'emacsvox-eat-speak-active-area (list :speech opening)
              '(:key left) "\e[4;7H" '(:wait 110) (if hidden '(:speech) '(:speech ?s))
              '(:key right) "\e[4;8H" '(:wait 110) (if hidden '(:speech) '(:speech "End of field"))
              '(:key ?x) (if hidden "*" "x") '(:wait 110) (if hidden '(:speech) '(:speech ?x))
              '(:key 127) "\b_\b" '(:wait 110) (if hidden '(:speech) '(:speech deletion ?x))
              '(:key 9) "\e[?25l\e[6;7H" '(:wait 110) '(:speech "OK button")
              (lambda () (should-not (string-match-p "Paris" (emacsvox-terminal--active-review-text))))
              '(:key 9) "\e[?25h\e[4;8H" '(:wait 110)
              (if hidden '(:speech "Protected field") '(:speech "Edit field"))
              (lambda () (setq emacsvox-character-echo nil))
              '(:key ?y) (if hidden "*" "y") '(:wait 110) '(:speech)
              '(:sent "\r\e[D\e[Cx\177\t\ty")))))))

(ert-deftest emacsvox-eat-dialogue-does-not-repeat-returned-field ()
  "A program can echo its answer on the calling screen after Tab and Return."
  (dolist (label '(" Passphrase" " Enter value"))
    (let ((box (emacsvox-eat-test--dialogue
                (list label "" " *****_________" "" "    <Ok>    <Cancel>") 4 8)))
      (emacsvox-eat-test--replay
       40 12
       (append
        (emacsvox-eat-test--dialogue-start box)
        (list (list :speech (concat "Trip\n" (string-trim label) "\nProtected field"))
              '(:key 9) "\e[?25l\e[6;7H" '(:wait 110) '(:speech "OK button")
              '(:key ?\r) "\e[?25h\e[?1049lPRIVATE\r\nhost$ " '(:wait 110)
              '(:speech "Terminal application screen exited" "host$ ")
              (lambda () (should-not (string-match-p "PRIVATE" (emacsvox-terminal--explain-view))))
              '(:sent "\r\t\r")))))))

(defun emacsvox-eat-test--offset-dialogue ()
  "Return a box on rows five to nine, leaving room for output to its left."
  (let* ((indent (make-string 15 ?\s))
         (box (emacsvox-eat-test--dialogue '(" Save changes?" "" "    <Yes>  <No>") 4 7)))
    (concat "\e[5;1H" indent
            (string-replace "\r\n" (concat "\r\n" indent)
                            (string-replace "\e[4;7H" "\e[8;22H" (substring box 3))))))

(ert-deftest emacsvox-eat-dialogue-return-over-old-box ()
  "Keep the next command usable when tmux leaves the old frame below the prompt."
  (dolist (change '(nil t))
    (let ((box (emacsvox-eat-test--offset-dialogue)))
      (emacsvox-eat-test--replay
       50 12
       (append
        (emacsvox-eat-test--dialogue-start box "[0] 0:bash*")
        (list '(:speech "Trip\nSave changes?\nYes button")
              '(:key ?\r) '(:wait 950) "\e[3;1Hhost$ " '(:wait 100) '(:speech "host$ ")
              "echo work" '(:wait 110) '(:speech)
              '(:key ?\r) (concat (when change "\e[6;20HX\e[3;16H") "\r\nwork\r\nhost$ ")
              '(:wait 110) (if change '(:speech) '(:speech "work" "host$ "))
              '(:wait 250) '(:speech)
              (lambda () (should (string-match-p "Trip" (emacsvox-eat-test--screen-text))))
              "clear" '(:wait 110) '(:speech)
              '(:key ?\r) "\e[H\e[2Jhost$ \e[12;1H[0] 0:bash*\e[1;7H"
              '(:wait 110) (if change '(:speech) '(:speech "host$ "))
              '(:sent "\r\r\r\r")))))))

(ert-deftest emacsvox-eat-dialogue-reply-crosses-bottom-edge ()
  "Read through a verified old box and withhold a reply if a label changed."
  (dolist (change '(nil t))
    (emacsvox-eat-test--replay
     50 12
     (append
      (emacsvox-eat-test--dialogue-start (emacsvox-eat-test--offset-dialogue) "[0] 0:bash*")
      (list '(:speech "Trip\nSave changes?\nYes button")
            '(:key ?\r) "\e[3;1Hhost$ " '(:wait 100) '(:speech "host$ ")
            "seq 6" '(:wait 110) '(:speech)
            '(:key ?\r) (concat (when change "\e[6;20HX\e[3;12H")
                                "\r\n1\r\n2\r\n3\r\n4\r\n5\r\n6\r\nhost$ ")
            '(:wait 110) (if change '(:speech) '(:speech "1\n2\n3\n4\n5\n6" "host$ "))
            (lambda () (should (string-match-p "Trip" (emacsvox-eat-test--screen-text)))))
      (if change '((:sent "\r\r\r"))
        ;; The command starts below the old box.  Scroll its echo up
        ;; by one row while leaving the status line in place.
        '("echo done" (:wait 100) (:speech) (:key ?\r)
          "\e[1;11r\e[10;16H\r\ndone\r\nhost$ "
          (:wait 110) (:speech "done" "host$ ") (:sent "\r\r\r\r")))))))

(ert-deftest emacsvox-eat-dialogue-reply-protects-concealed-text ()
  "A return on the lower border still protects speech and frozen review."
  (emacsvox-eat-test--replay
   50 12
   (append
    (emacsvox-eat-test--dialogue-start (emacsvox-eat-test--offset-dialogue) "[0] 0:bash*")
    (list '(:speech "Trip\nSave changes?\nYes button")
          '(:key ?\r) "\e[9;1Hhost$ " '(:wait 100) '(:speech "host$ ")
          "show" '(:wait 110) '(:speech)
          '(:key ?\r) "\r\nitem\e[8mPRIVATE\e[0m\r\nhost$ "
          '(:wait 110) '(:speech "item" "host$ ")
          (lambda ()
            (should (string-match-p "PRIVATE" (buffer-string)))
            (should-not (string-match-p "PRIVATE" (emacsvox-eat-test--screen-text)))
            (let ((review (save-window-excursion (emacsvox-eat-review-screen))))
              (with-current-buffer review
                (should (string-match-p "Trip" (buffer-string)))
                (should (string-match-p "item" (buffer-string)))
                (should-not (string-match-p "PRIVATE" (buffer-string))))))
          '(:sent "\r\r\r")))))

(defun emacsvox-eat-test--staging-over-box (left context &optional row delayed)
  "Draw a change with CONTEXT over a previous box at LEFT.
ROW is the terminal row where the shell returns after dismissing the box.
With DELAYED, send the index separately before the file headers."
  (let* ((indent (make-string left ?\s))
         (prologue "\r\ndiff --git a/plan b/plan\r\n")
         (caption "\e[18;1H[0] 0:bash*")
         (box (emacsvox-eat-test--dialogue
               '(" Old question" "" "  Old item" "" "    <Yes>  <No>") 6 7))
         (box (concat "\e[7;1H" indent
                      (string-replace "\r\n" (concat "\r\n" indent)
                                      (string-replace "\e[6;7H" (format "\e[12;%dH" (+ left 7))
                                                      (substring box 3))))))
    (append
     (list (concat "\e[?1049h" caption "\e[Hhost$ choose") '(:wait 100) '(:speech)
           '(:key ?\r) (concat "\e[2J" caption box) '(:wait 110)
           '(:speech "Trip\nOld question\nYes button")
           '(:key ?\r) (format "\e[%d;1Hhost$ " (or row 2)) '(:wait 110) '(:speech "host$ ")
           "git add -p" '(:wait 110) '(:speech)
           '(:key ?\r))
     (when delayed
       (list prologue '(:wait 120) '(:speech)
             "index 0123456..89abcde 100644\r\n" '(:wait 120) '(:speech)))
     (list (concat (unless delayed prologue) "--- a/plan\r\n+++ b/plan\r\n"
                   "@@ -1,2 +1,2 @@\r\n " context "\r\n-old\r\n+new\r\n"
                   (emacsvox-eat-test--staging-question 1 2))
           '(:wait 110)))))

(ert-deftest emacsvox-eat-patch-after-dialogue ()
  "Old box labels must not become part of a change or hide Git's question."
  (let ((first "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?"))
    (dolist (finish '(immediate early late covered))
      (emacsvox-eat-test--replay
       80 18
       (append
        (if (eq finish 'covered)
            (emacsvox-eat-test--staging-over-box 21 (make-string 51 ?s))
          (emacsvox-eat-test--staging-over-box 38 "same"))
        (list (list :speech first)
              (lambda () (should (string-match-p "Old question" (emacsvox-eat-test--screen-text))))
              #'emacsvox-eat-speak-active-area (list :speech first))
        (pcase finish
          ('late
           (list '(:key ?n) "n" '(:wait 110) '(:speech)
                 '(:key ?\r) (concat "\r\n@@ -10 +10 @@\r\n-first\r\n+last\r\n"
                                     (emacsvox-eat-test--staging-question 2 2))
                 '(:wait 110) '(:speech "plan, hunk 2 of 2\nRemoved first\nAdded last\nStage this hunk?")
                 '(:key ?q) "q\r\nhost$ " '(:wait 110) '(:speech "host$ ")
                 '(:sent "\r\r\rn\rq")))
          ('early
           '((:key ?q) "q" (:wait 110) (:speech)
             (:key ?\r) "\r\n\r\nhost$ " (:wait 110) (:speech "host$ ") (:sent "\r\r\rq\r")))
          (_ '((:key ?q) "q\r\n\r\nhost$ " (:wait 110) (:speech "host$ ") (:sent "\r\r\rq")))))))))

(ert-deftest emacsvox-eat-patch-beside-dismissed-dialogue ()
  "Ignore the old box when the shell returns to its left, including the title row."
  (dolist (row '(7 8 9))
    (let ((expected "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?"))
      (emacsvox-eat-test--replay
       80 18
       (append (emacsvox-eat-test--staging-over-box 21 "same" row (< row 9))
               (list (list :speech expected)
                     (lambda ()
                       (should (string-match-p "<Yes>  <No>" (emacsvox-eat-test--screen-text))))
                     #'emacsvox-eat-speak-active-area (list :speech expected)
                     '(:sent "\r\r\r")))))))

(ert-deftest emacsvox-eat-patch-cleared-box ()
  "A complete repaint can move the question above its former row."
  (dolist (clear '(t nil))
    (emacsvox-eat-test--replay
     80 18
     (append
      (emacsvox-eat-test--staging-over-box 38 "same")
      (list '(:speech "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?")
            '(:key ?n)
            ;; Both versions replace the question. Only the second leaves
            ;; the old labels to the right of the changed lines.
            (concat (if clear "\e[2J" "\e[6;80H\e[1J\e[9;1H\e[K")
                    "\e[18;1H[0] 0:git* \e[4;1H--- a/next\r\n+++ b/next\r\n"
                    "@@ -1 +1 @@\r\n-a\r\n+b\r\n" (emacsvox-eat-test--staging-question 1 1))
            '(:wait 120)
            (if clear '(:speech "next, hunk 1 of 1\nRemoved a\nAdded b\nStage this hunk?") '(:speech))
            '(:sent "\r\r\rn"))))))

(ert-deftest emacsvox-eat-patch-interrupted-after-dialogue ()
  "A late change must not sound like a new application after an interruption."
  (dolist (boundary '(resize window stop))
    (ert-info ((format "Boundary %s" boundary))
      (emacsvox-eat-test--replay
       80 18
       (append
        (emacsvox-eat-test--staging-over-box 38 "same")
        (list '(:speech "plan, hunk 1 of 2\nRemoved old\nAdded new\nStage this hunk?")
              '(:key ?n)
              (pcase boundary
                ('resize (lambda () (emacsvox-eat-test--alternate-resize 19 40)
                                   (emacsvox-eat-test--alternate-resize 18 80)))
                ('window "\e[18;1H[0] 1:bash*\e[10;56H")
                ('stop (lambda () (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command)))))
              (concat "n\r\n@@ -10 +10 @@\r\n-first\r\n+last\r\n"
                      (emacsvox-eat-test--staging-question 2 2))
              '(:wait 120) (if (eq boundary 'window) '(:speech "Window 1, bash") '(:speech))
              '(:key ?n)
              (concat "\e[2J\e[18;1H[0] " (if (eq boundary 'window) "1" "0") ":git* \e[H"
                      "--- a/next\r\n+++ b/next\r\n@@ -1 +1 @@\r\n-a\r\n+b\r\n"
                      (emacsvox-eat-test--staging-question 1 1))
              '(:wait 120) '(:speech "next, hunk 1 of 1\nRemoved a\nAdded b\nStage this hunk?")
              '(:sent "\r\r\rnn")))))))

(ert-deftest emacsvox-eat-patch-over-uncertain-box ()
  "Do not combine a hunk with a partially overwritten dialogue."
  (emacsvox-eat-test--replay
   80 18
   (append
    (emacsvox-eat-test--staging-over-box 21 (make-string 27 ?s))
    (list '(:speech) "\e[18;1H[0] 0:git* \e[10;56H" '(:wait 120) '(:speech)
          (lambda ()
            (should (string-prefix-p "Active area uncertain" (emacsvox-terminal--active-review-text))))
          '(:key ?n) "n" '(:wait 110) '(:speech)
          (lambda ()
            (should (string-prefix-p "Active area uncertain" (emacsvox-terminal--active-review-text))))
          '(:key ?\r)
          (concat "\e[2J\e[18;1H[0] 0:git* \e[H--- a/plan\r\n+++ b/plan\r\n"
                  "@@ -10 +10 @@\r\n-first\r\n+last\r\n" (emacsvox-eat-test--staging-question 2 2))
          '(:wait 120) '(:speech "plan, hunk 2 of 2\nRemoved first\nAdded last\nStage this hunk?")
          '(:sent "\r\r\rn\r")))))

(ert-deftest emacsvox-eat-dialogue-automatic-and-manual ()
  "Recognising a dialogue does not turn on automatic feedback."
  (dolist (off '(output terse foreground))
    (let* ((box (emacsvox-eat-test--dialogue '(" Continue?" "" "    <Yes>    <No>") 4 7))
           (start (emacsvox-eat-test--dialogue-start box "[0] 0:bash*")))
      (emacsvox-eat-test--replay
       40 12
       (append
        (butlast start 3)
        (list (lambda ()
                (pcase off
                  ('output (setq-local emacsvox-terminal--alternate-screen-output nil))
                  ('terse (setq-local emacsvox-eat-verbosity 'terse))
                  ('foreground (setq-local emacsvox-eat-autospeak nil)))))
        (last start 3)
        (list '(:speech) '(:key right) "\e[4;16H" '(:wait 120) '(:speech)
              #'emacsvox-eat-speak-active-area '(:speech "Trip\nContinue?\nNo button")
              '(:sent "\r\e[C")))))))

(ert-deftest emacsvox-eat-mixer-meter-before-volume ()
  "A meter redraw alone cannot consume the key that changes the level."
  (dolist (status '(nil "[0] 0:bash*" "0 shell"))
    (emacsvox-eat-test--replay
     56 (if status 13 12)
     (append
      (emacsvox-eat-test--mixer-start status)
      (list '(:key up) (emacsvox-eat-test--mixer '(60 60 "OO") nil nil nil "meter")
            '(:wait 120) '(:speech)
            (emacsvox-eat-test--mixer '(61 61 "OO") nil nil nil "moving")
            '(:wait 120) '(:speech "61 percent")
            '(:wait 1000) '(:speech) '(:sent "\r\e[A"))))))

(ert-deftest emacsvox-eat-mixer-value-selection-and-mute ()
  "Read only the selected slider, its final adjustment and real switch state."
  (dolist (status '(nil "[0] 0:bash*" "0 shell"))
    (ert-info ((format "Status %S" status))
      (emacsvox-eat-test--replay
       56 (if status 13 12)
       (append
        (emacsvox-eat-test--mixer-start status)
        (list '(:key up) (emacsvox-eat-test--mixer '(61 61 "OO")) '(:wait 10)
              '(:key up) (emacsvox-eat-test--mixer '(62 62 "OO")) '(:wait 100) '(:speech "62 percent")
              '(:key up) (emacsvox-eat-test--mixer '(62 62 "OO") nil nil nil "meter")
              '(:wait 100) '(:speech)
              '(:key right) (emacsvox-eat-test--mixer '(62 62 "OO") nil t)
              '(:wait 100) '(:speech "Headphone, left 60 percent, right 45 percent, left unmuted, right muted")
              (emacsvox-eat-test--mixer '(63 63 "OO") nil t)
              '(:wait 100) '(:speech) '(:key down)
              (emacsvox-eat-test--mixer '(63 63 "OO") '(59 44 "OM") t)
              '(:wait 100) '(:speech "Left 59 percent, right 44 percent")
              '(:key left) (emacsvox-eat-test--mixer '(63 63 "OO") '(59 44 "OM"))
              '(:wait 100) '(:speech "Master, 63 percent, unmuted")
              '(:key ?0) (emacsvox-eat-test--mixer '(0 0 "OO"))
              '(:wait 100) '(:speech "0 percent")
              '(:key ?m) (emacsvox-eat-test--mixer '(0 0 "MM"))
              '(:wait 100) '(:speech "Muted")
              '(:key ?m) (emacsvox-eat-test--mixer '(0 0 "OO"))
              '(:wait 100) '(:speech "Unmuted")
              '(:sent "\r\e[A\e[A\e[A\e[C\e[B\e[D0mm")))))))

(ert-deftest emacsvox-eat-mixer-view-repaint ()
  "Opening another mixer view can take longer than a single adjustment."
  (dolist (late '(nil t))
    (emacsvox-eat-test--replay
     56 12
     (append
      (emacsvox-eat-test--mixer-start)
      (list '(:key f4) (if late '(:wait 3200) '(:wait 1500)) '(:speech)
            (emacsvox-eat-test--mixer '(46 46 "CAPTURE") '(33 33 "-------") nil t)
            '(:wait 100) (if late '(:speech) '(:speech "Capture. Line, 46 percent, capture enabled")))))))

(ert-deftest emacsvox-eat-mixer-switch-only-and-mono ()
  "Never attribute an adjacent slider's value to a switch or an unpaired channel."
  (emacsvox-eat-test--replay
   56 12
   (append
    (emacsvox-eat-test--mixer-start)
    (list '(:key right)
          (string-replace " 60<>45 " "        " (emacsvox-eat-test--mixer '(60 60 "OO") nil t))
          '(:wait 100) '(:speech "Headphone, left unmuted, right muted")
          '(:key ?m)
          (string-replace " 60<>45 " "        "
                          (emacsvox-eat-test--mixer '(60 60 "OO") '(60 45 "MM") t))
          '(:wait 100) '(:speech "Muted")
          '(:key left) (string-replace " 60<>60 " "   72   " (emacsvox-eat-test--mixer '(60 60 "OO")))
          '(:wait 100) '(:speech "Master, 72 percent, unmuted")))))

(ert-deftest emacsvox-eat-mixer-return-despite-old-controls ()
  "A visible shell cursor can return below a mixer left behind by Screen."
  (emacsvox-eat-test--replay
   56 13
   (append
    (emacsvox-eat-test--mixer-start "0 shell")
    (list '(:key f10) "\e[?25h\e[12;1Hhost$ " '(:wait 100)
          (lambda () (should-not (plist-get emacsvox-terminal--screen-snapshot :activity)))
          '(:speech "host$ ")))))

(ert-deftest emacsvox-eat-mixer-tall-display ()
  "Tall terminals leave unused rows between the controls and bottom border."
  (emacsvox-eat-test--replay
   56 15
   (append
    (emacsvox-eat-test--mixer-start)
    (list '(:key up) (emacsvox-eat-test--mixer '(61 61 "OO"))
          '(:wait 100) '(:speech "61 percent") '(:sent "\r\e[A")))))

(ert-deftest emacsvox-eat-mixer-view-and-capture ()
  "Name the view when it changes. Announce recording only from visible indicators."
  (emacsvox-eat-test--replay
   56 12
   (append
    (emacsvox-eat-test--mixer-start)
    (list '(:key f4) (emacsvox-eat-test--mixer '(46 46 "CAPTURE") '(33 33 "-------") nil t)
          '(:wait 100) '(:speech "Capture. Line, 46 percent, capture enabled")
          '(:key ?\s) (emacsvox-eat-test--mixer '(46 46 "-------") '(33 33 "-------") nil t)
          '(:wait 100) '(:speech "Capture disabled")
          '(:key ?\s) (emacsvox-eat-test--mixer '(46 46 "CAPTURE") '(33 33 "-------") nil t)
          '(:wait 100) '(:speech "Capture enabled")))))

(ert-deftest emacsvox-eat-mixer-interrupt-and-partial-change ()
  "Do not combine a new item with the old slider, or read a cancelled update."
  (dolist (cancel (list (lambda () (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command)))
                        #'emacsvox-eat-test--review-text))
    (emacsvox-eat-test--replay
     56 12
     (append
      (emacsvox-eat-test--mixer-start)
      (list '(:key right)
            (emacsvox-eat-test--mixer '(60 60 "OO") nil nil nil nil "Headphone")
            '(:wait 100) '(:speech)
            (emacsvox-eat-test--mixer '(60 60 "OO") '(40 40 "MM") t)
            '(:wait 100) '(:speech "Headphone, 40 percent, muted")
            '(:key down) cancel (emacsvox-eat-test--mixer '(60 60 "OO") '(39 39 "MM") t)
            '(:wait 100) '(:speech)
            '(:key up) (emacsvox-eat-test--mixer '(60 60 "OO") '(40 40 "MM") t)
            '(:wait 100) '(:speech "40 percent"))))))

(provide 'emacsvox-terminal-control-tests)
;;; emacsvox-terminal-control-tests.el ends here
