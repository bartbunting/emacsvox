;;; emacsvox-terminal-reader-tests.el --- Redacted terminal views  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-pager)
(require 'emacsvox-terminal-mux)
(require 'emacsvox-terminal-layout-review)
(require 'emacsvox-terminal-finder)
(require 'emacsvox-terminal-mixer)
(require 'emacsvox-terminal-process-viewer)
(require 'emacsvox-terminal-midnight-commander)
(require 'emacsvox-terminal-dialogue)
(require 'emacsvox-terminal-git-patch)
(require 'emacsvox-terminal-question)
(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-repl)
(require 'emacsvox-terminal-nano)
(require 'emacsvox-terminal-vim)

(defun emacsvox-eat-reader-test--view (rows &optional row column)
  "Return a display with ROWS and a cursor at ROW and COLUMN."
  (let ((row (or row (1- (length rows)))))
    (list :alternate-screen t :size (cons 40 (length rows))
          :rows rows :text (string-join rows "\n")
          :cursor-row row :cursor-column (or column (string-width (nth row rows)))
          :cursor-type :block)))

(ert-deftest emacsvox-eat-interpreter-simple-commands ()
  "Only a simple interactive invocation suggests an interpreter."
  (dolist (input '("python" "/usr/bin/python3" "python3.14 -q" "python3 -IS"))
    (should (eq (emacsvox-terminal--repl-command input) 'python)))
  (dolist (input '("psql" "psql -X lab" "psql -U reader -d lab" "psql -h /tmp -p 5432"))
    (should (eq (emacsvox-terminal--repl-command input) 'psql)))
  (dolist (input '(nil "echo python3" "python3 demo.py" "python3 -c pass"
                       "python3 -m http.server" "python3 --version" "python3; echo"
                       "cat | psql" "psql -c quit" "psql -f script" "psql > result"))
    (should-not (emacsvox-terminal--repl-command input))))

(ert-deftest emacsvox-eat-interpreter-recovery-needs-a-caller ()
  "A prompt-shaped row is insufficient evidence for an editable field."
  (dolist (rows '((">>> " "[0] 0:work*")
                  ("host$ echo python3" ">>> " "[0] 0:work*")
                  ("host$ python3" "host$ echo output" ">>> " "[0] 0:work*")
                  ("host$ python3" "lab=> " "[0] 0:work*")
                  ("host$ python3" ">>> " "other")))
    (let ((screen (emacsvox-eat-reader-test--view rows (- (length rows) 2))))
      (should-not (emacsvox-terminal--repl-recover screen))))
  (let* ((screen (emacsvox-eat-reader-test--view
                  '("host$ python3" ">>> command" "answer" ">>> " "[0] 0:work*") 3))
         (original (copy-tree screen))
         (field (emacsvox-terminal--repl-recover screen))
         (start (emacsvox-terminal--snapshot-row-start screen 3)))
    (should (eq (plist-get field :language) 'python))
    (should-not (plist-get field :answer))
    (should-not (string-match-p "command" (prin1-to-string field)))
    (should (equal screen original))
    (dolist (change (list '(:cursor-type :invisible) '(:cursor-type :unknown)
                          '(:cursor-column 2) '(:mux-control t)
                          (list :styles '((6 13 (:traits (concealed)))))
                          (list :styles (list (list start (+ start 2) '(:traits (concealed)))))))
      (should-not (emacsvox-terminal--repl-recover
                   (plist-put (copy-sequence screen) (car change) (cadr change)))))))

(ert-deftest emacsvox-eat-interpreter-edits-cannot-authorise-return ()
  "Reader fields supply editing boundaries without permission to send Return."
  (let* ((screen (emacsvox-eat-reader-test--view '(">>> " "[0] 0:work*") 0))
         (field (plist-put screen :reader-field '(:kind repl :prefix ">>> "))))
    (should (= 4 (emacsvox-terminal--shell-input-start field)))
    (should-not (emacsvox-terminal--alternate-prompt field nil 'sending))))

(ert-deftest emacsvox-eat-nano-title-needs-independent-evidence ()
  "Recognise a styled title or a pair of shortcuts, never just a version."
  (let* ((title "  GNU nano 8.7.1        lab notes   ")
         (rows (list title "123 sample" "next" "" ""))
         (plain (emacsvox-eat-reader-test--view rows 1 0))
         (styled (plist-put (copy-sequence plain) :styles '((0 36 (:traits (inverse-like))))))
         (normal (emacsvox-eat-reader-test--view
                  (append rows '("^G Help  ^O Write Out" "^X Exit  ^R Read File")) 1 0)))
    (should-not (emacsvox-terminal--nano-display-p plain))
    (should-not (emacsvox-terminal--nano-display-p
                 (emacsvox-eat-reader-test--view '("shell$ nano --version" " GNU nano 8.7.1" "shell$ ") 2)))
    (dolist (view (list styled normal))
      (should (emacsvox-terminal--nano-display-p view))
      (should (equal (emacsvox-terminal--nano-opening view) "lab notes. 123 sample"))
      (should (equal (emacsvox-terminal--nano-describe nil view) '(:rows ("123 sample" "next"))))
      (dolist (type '(nil :unknown :invisible))
        (should-not (emacsvox-terminal--nano-display-p (plist-put (copy-sequence view) :cursor-type type)))))
    (should-not (emacsvox-terminal--nano-display-p
                 (append '(:rows ("  GNU nano 8.7.1        lab notes" "123 sample" "next" "" "lab$ ")
                           :cursor-row 4 :cursor-column 5)
                         styled)))))

(ert-deftest emacsvox-eat-nano-small-pane-and-numbered-rows ()
  "Recognise a narrow file title, remove only the gutter and keep wide cells."
  (let* ((rows '("      lab notes    Modified" " 1 界 a" " 2 " ""
                 "^G Help   ^O Write Out" "^X Exit   ^R Read File" "[0] 0:work*"))
         (view (emacsvox-eat-reader-test--view rows 1 6))
         (start (emacsvox-terminal--snapshot-row-start view 1)))
    (should-not (emacsvox-terminal--nano-display-p view))
    (setq view (plist-put view :styles
                          (list '(0 27 (:traits (inverse-like)))
                                (list start (+ start 2) '(:traits (inverse-like))))))
    (should (emacsvox-terminal--nano-display-p view))
    (should (equal (emacsvox-terminal--nano-opening view) "lab notes. 界 a"))
    (let ((point (plist-get (emacsvox-terminal--nano-view view) :point)))
      (should (= 3 (plist-get point :column)))
      (should (= 2 (plist-get point :index))))
    (should (equal (emacsvox-terminal--nano-describe nil view) '(:rows (" 1 界 a" " 2 "))))))

(ert-deftest emacsvox-eat-nano-controls-and-modern-shortcuts ()
  "Recognise modern shortcuts, fields and visible choices without live input."
  (cl-flet ((display (line first last &optional editing)
              (emacsvox-eat-reader-test--view
               (list "  GNU nano 8.7.1        New Buffer " "" "body" line first last)
               (if editing 1 3))))
    (let ((view (display "[ Read 2 lines ]" "^H Help    ^W Write Out" "^Q Exit   ^O Read File" t)))
      (should (emacsvox-terminal--nano-display-p view))
      (should (equal (emacsvox-terminal--nano-opening view) "New Buffer. blank")))
    (let* ((view (display "Replace this instance?" " Y Yes   A All" " N No   ^C Cancel"))
           (text "Replace this instance? Y Yes, A All, N No, Control C Cancel"))
      (should (equal text (emacsvox-terminal--nano-entry-prompt view)))
      (should (equal (list :text text) (emacsvox-terminal--nano-describe nil view))))
    (let ((view (display "File Name to Write: two words" "^G Help" "^C Cancel")))
      (should (equal (emacsvox-terminal--nano-cursor-line view) "File Name to Write: two words"))
      (should (equal (plist-get (plist-get (emacsvox-terminal--nano-view view) :point) :line) "two words")))))

(ert-deftest emacsvox-eat-nano-replacement-needs-a-unique-match ()
  "A selected number can be text.  Leave ambiguous locations unannounced."
  (let* ((view (emacsvox-eat-reader-test--view
                '("  GNU nano 8.7    sample" "123 sample" "plain" "Replace this instance?"
                  " Y Yes   A All" " N No   ^C Cancel") 3))
         (pos (emacsvox-terminal--snapshot-row-start view 1))
         (match (list pos (+ pos 3) '(:traits (inverse-like))))
         (other (list (+ pos 5) (+ pos 8) '(:traits (inverse-like)))))
    (setq view (plist-put view :styles (list match)))
    (should (equal (plist-get (emacsvox-terminal--nano-view view) :target) "Row 2, column 1. 123 sample"))
    (setf (plist-get view :styles) (list match other))
    (should-not (plist-get (emacsvox-terminal--nano-view view) :target))
    (should (equal (emacsvox-terminal--nano-entry-prompt view)
                   "Replace this instance? Y Yes, A All, N No, Control C Cancel"))))

(ert-deftest emacsvox-eat-nano-typing-waits-for-visible-text ()
  "A partial remote echo keeps the original deadline and cannot repeat."
  (with-temp-buffer
    (cl-flet ((view (line) (emacsvox-eat-reader-test--view
                            (list "  GNU nano 8.7.1       demo" line "" "^G Help" "^X Exit") 1)))
      (let ((old (view "")) (one (view "A")) (two (view "AB")))
        (emacsvox-terminal--nano-interpret ?A 1 old 1.0)
        (emacsvox-terminal--nano-interpret ?B 1 old 1.1)
        (should (eq 'waiting (plist-get (emacsvox-terminal--nano-resolve old old nil t 1.2 nil) :outcome)))
        (should (equal "A" (nth 2 (car (plist-get (emacsvox-terminal--nano-resolve old one nil t 3.9 nil)
                                                 :results)))))
        (should-not (plist-get (emacsvox-terminal--nano-resolve one two nil t 4.2 nil) :results))
        (should-not (emacsvox-terminal--nano-evidence 4.2))
        (emacsvox-terminal--nano-interpret ?x 1 one 5.0)
        (should-not (plist-get (emacsvox-terminal--nano-resolve one two nil t 5.1 nil) :results))
        (emacsvox-terminal--nano-interpret ?y 1 two 5.15)
        (should (equal "y" (nth 2 (car (plist-get (emacsvox-terminal--nano-resolve two (view "ABy") nil t 5.17 nil)
                                                  :results)))))
        (emacsvox-terminal--nano-interpret ?x 1000000 one 5.2)
        (should-not (emacsvox-terminal--nano-evidence 5.2))))))

(ert-deftest emacsvox-eat-vim-display-needs-cursor-and-ruler ()
  "A confirmed editor and its active review depend only on the visible cells."
  (let* ((view (emacsvox-eat-reader-test--view
                '("first" "second" "" "                      1,1           All") 0 0))
         (original (copy-tree view)))
    (should (emacsvox-terminal--vim-display-p view))
    (should (equal (plist-get (emacsvox-terminal--vim-describe nil view) :rows) '("first" "second")))
    (should (equal (emacsvox-terminal--vim-cursor-line view) "first"))
    (dolist (cursor '(nil :unknown :invisible))
      (should-not (emacsvox-terminal--vim-display-p (plist-put (copy-sequence view) :cursor-type cursor))))
    (should-not (emacsvox-terminal--vim-display-p
                 (emacsvox-eat-reader-test--view '("first" "second" "-- INSERT --") 0 0)))
    (should (equal view original))))

(ert-deftest emacsvox-eat-vim-display-reviews-only-the-current-split ()
  "Recognise a styled divider while preserving a pipe in the document."
  (let* ((view (emacsvox-eat-reader-test--view
                '("left  |RIGHT" "one|a |TWO" "third |FOUR" "") 1 0))
         (starts (emacsvox-terminal--row-start-offsets (plist-get view :text)))
         (styles (cl-loop for row below 3 for at = (+ (aref starts row) 6)
                          collect (list at (1+ at) '(:traits (inverse-like))))))
    (setq view (plist-put view :styles styles))
    (should (equal (plist-get (emacsvox-terminal--vim-describe nil view) :rows)
                   '("left" "one|a" "third")))
    (let ((right (plist-put (copy-sequence view) :cursor-column 7)))
      (should (equal (plist-get (emacsvox-terminal--vim-describe nil right) :rows)
                     '("RIGHT" "TWO" "FOUR"))))))

(ert-deftest emacsvox-eat-vim-reader-late-match-keeps-original-deadline ()
  "Read the ruler first and the matching row once if it arrives in time."
  (let ((start (emacsvox-eat-reader-test--view '("alpha one" "" "rest" "/alpha         1,1 Top") 0 0))
        (moved (emacsvox-eat-reader-test--view '("alpha one" "" "rest" "/alpha         2,1 Top") 1 0))
        (filled (emacsvox-eat-reader-test--view '("alpha one" "alpha again" "rest" "/alpha         2,1 Top") 1 0)))
    (dolist (time '(3.99 4.01))
      (with-temp-buffer
        (emacsvox-terminal--vim-interpret ?n 1 start 1.0)
        (let ((first (emacsvox-terminal--vim-resolve start moved nil t 3.8 nil)))
          (should (equal (plist-get first :results)
                         '((match-location editor "Match on line 2")))))
        (let ((result (emacsvox-terminal--vim-resolve moved filled nil t time nil)))
          (if (< time 4.0)
              (should (equal (seq-take (car (plist-get result :results)) 3)
                             '(row editor "alpha again")))
            (should-not (plist-get result :results))))
        (should-not (plist-get (emacsvox-terminal--vim-resolve filled filled nil t 4.1 nil) :results))))))

(ert-deftest emacsvox-eat-vim-reader-quiet-yank-needs-evidence ()
  "A key sequence alone cannot prove a yank while the mode is unknown."
  (with-temp-buffer
    (let ((first (emacsvox-eat-reader-test--view '("one" "two" "" "1,1 Top") 0 0))
          (second (emacsvox-eat-reader-test--view '("one" "two" "" "2,1 Top") 1 0)))
      (emacsvox-terminal--vim-interpret ?y 1 first 1.0)
      (emacsvox-terminal--vim-interpret ?$ 1 first 1.1)
      (should-not (emacsvox-terminal--vim-quiet-plan))
      (emacsvox-terminal--vim-clear-input)
      (emacsvox-terminal--vim-interpret ?j 1 first 2.0)
      (emacsvox-terminal--vim-resolve first second nil t 2.1 nil)
      (emacsvox-terminal--vim-interpret ?y 1 second 2.2)
      (emacsvox-terminal--vim-interpret ?$ 1 second 2.3)
      (let* ((plan (emacsvox-terminal--vim-quiet-plan))
             (keys (plist-get plan :keys))
             (check (plist-get plan :result)))
        (should (eq check 'yank))
        (should-not (emacsvox-terminal--vim-quiet-result keys check first 2.6))
        (should (equal (plist-get (emacsvox-terminal--vim-quiet-result keys check second 2.7) :results)
                       '((copy editor "Yank to end, two"))))
        (should-not (emacsvox-terminal--vim-quiet-result keys check second 2.8))))))

(ert-deftest emacsvox-eat-pager-reader-checks-original-document-and-deadline ()
  "A partial redraw cannot replace the baseline or extend a page turn."
  (let* ((before (emacsvox-eat-reader-test--view '("one" "two" "three" "four" ":")))
         (before (plist-put before :activity
                            (emacsvox-terminal--pager-context (emacsvox-terminal--application-area before t))))
         (action (plist-put (emacsvox-terminal--pager-key before ?\s nil nil 1) :deadline 2.0))
         (partial (emacsvox-eat-reader-test--view '("five" "six" "three" "four" ":")))
         (page (emacsvox-eat-reader-test--view '("five" "six" "seven" "eight" ":")))
         (original (copy-tree (list before action partial page))))
    (should (eq (plist-get (emacsvox-terminal--pager-resolve action partial 1.5) :outcome) 'waiting))
    (let* ((result (emacsvox-terminal--pager-resolve action page 1.99))
           (activity (plist-get result :activity))
           (description (emacsvox-terminal--pager-describe activity page)))
      (should (equal (plist-get result :results)
                     '((rows pager-page ("five" "six" "seven" "eight")))))
      (should (equal (plist-get description :rows)
                     (caddar (plist-get result :results)))))
    (should-not (emacsvox-terminal--pager-resolve action page 2.0))
    (should (equal (list before action partial page) original))))

(ert-deftest emacsvox-eat-pager-reader-does-not-infer-a-command-from-output ()
  "Only a simple launch can supply the expected opening filename."
  (should (equal "notes" (emacsvox-terminal--less-filename "less -N docs/notes")))
  (dolist (input '(nil "less" "echo less notes" "less notes; ls" "less notes > file"))
    (should-not (emacsvox-terminal--less-filename input))))

(ert-deftest emacsvox-eat-pager-reader-claims-only-confirmed-motions ()
  "Read a verified new line.  Leave a search or another control alone."
  (let* ((before (emacsvox-eat-reader-test--view '("one" "two" "three" "four" ":")))
         (context (emacsvox-terminal--pager-context (emacsvox-terminal--application-area before t)))
         (screen (plist-put (copy-sequence before) :activity context))
         (after (emacsvox-eat-reader-test--view '("two" "three" "four" "five" ":")))
         (action (plist-put (emacsvox-terminal--pager-key screen ?\r 'submit nil 1) :deadline 1.0)))
    (should (equal (plist-get (emacsvox-terminal--pager-resolve action after 0.5) :results)
                   '((line pager-line "five"))))
    (should-not (emacsvox-terminal--pager-key screen ?\r 'submit nil 2))
    (dolist (other '((:kind pager :area (:search t)) (:kind finder :area (:direct t))))
      (should-not (emacsvox-terminal--pager-key (plist-put (copy-sequence screen) :activity other)
                                        ?\r 'submit nil 1)))))

(defun emacsvox-eat-reader-test--finder (choice preview)
  "Return the highlighted CHOICE and ignored PREVIEW as a plain display."
  (let* ((rows (list "> a" " 2/3 ───────" (concat "> alpha     " preview) "> beta"))
         (screen (emacsvox-eat-reader-test--view rows 0 3))
         (start (+ 2 (emacsvox-terminal--snapshot-row-start screen choice)))
         (end (+ start (if (= choice 2) 5 4))))
    (plist-put screen :styles (list '(0 2 (:traits (bold)))
                                    (list start end '(:traits (inverse-like)))))
    (emacsvox-terminal--finder-display screen (emacsvox-terminal--application-area screen t))))

(ert-deftest emacsvox-eat-finder-reader-ignores-preview-redraws ()
  "Neither automatic movement nor active review can expose a preview."
  (let* ((before (emacsvox-eat-reader-test--finder 2 "preview"))
         (paint (emacsvox-eat-reader-test--finder 2 "updated preview"))
         (after (emacsvox-eat-reader-test--finder 3 "updated preview"))
         (move (emacsvox-terminal--finder-key before 'down nil 'down)))
    (should-not (emacsvox-terminal--finder-result before paint move))
    (should (equal "beta" (emacsvox-terminal--finder-result before after move)))
    (should (equal (plist-get (emacsvox-terminal--finder-describe after nil) :rows)
                   '("Filter a" "beta, 2 matches")))
    (should-not (emacsvox-terminal--finder-accepted-rows after "> aalpha"))
    (should (equal (emacsvox-terminal--finder-accepted-rows after "> abeta") '("beta")))))

(ert-deftest emacsvox-eat-question-reader-bounds-answer-and-explanation ()
  "Separate a waiting question from progress and never include its answer."
  (let* ((lines '("10% [####.]" "Reason" "Proceed? "))
         (screen (emacsvox-eat-reader-test--view lines))
         (end (emacsvox-terminal--question-at-cursor screen))
         (question (list :start 0 :row 2 :end end))
         (answered (emacsvox-eat-reader-test--view
                    '("10% [####.]" "Reason" "Proceed? private") 2 9)))
    (should (equal (emacsvox-terminal--question-text screen question) "Reason\nProceed?"))
    (should-not (emacsvox-terminal--question-at-cursor answered))
    (should (equal (emacsvox-terminal--question-text answered question) "Reason\nProceed?"))
    (should (equal (emacsvox-terminal--question-text answered question #'emacsvox-terminal--bounded-output)
                   "10% [####.]\nReason\nProceed?"))))

(ert-deftest emacsvox-eat-prompt-reader-keeps-a-caller-without-the-command ()
  "A reply must keep the original prompt even if output looks like a shell."
  (let* ((view (emacsvox-eat-reader-test--view '("host$ command --argument")))
         (caller (emacsvox-terminal--calling-shell view)))
    (should (equal (plist-get caller :prompt) "host$ "))
    (should-not (string-match-p "argument" (prin1-to-string caller)))
    (should-not (emacsvox-terminal--alternate-prompt
                 (emacsvox-eat-reader-test--view '("host$ command" "other$ "))))
    (should (equal (emacsvox-terminal--alternate-prompt
                    (emacsvox-eat-reader-test--view '("host$ command" "other$ " "host$ ")))
                   "host$ "))))

(ert-deftest emacsvox-eat-mixer-reader-needs-the-selected-value ()
  "Adjusting the volume cannot claim a mute change or a different control."
  (let* ((base '(:control "Master" :level "60 percent" :switch "unmuted"))
         (up (emacsvox-terminal--mixer-operation base 'up nil 'up))
         (muted (plist-put (copy-sequence base) :switch "muted"))
         (louder (plist-put (copy-sequence muted) :level "61 percent"))
         (other (plist-put (copy-sequence louder) :control "Headphone")))
    (should-not (emacsvox-terminal--mixer-result base muted up))
    (should-not (emacsvox-terminal--mixer-result base other up))
    (should (equal (emacsvox-terminal--mixer-result base louder up) "61 percent"))
    (should (equal (plist-get (emacsvox-terminal--mixer-describe louder nil) :rows)
                   '("Master, 61 percent, muted")))))

(ert-deftest emacsvox-eat-highlight-spans-foreground-changes ()
  "Count a marked file as one selection across differently coloured columns."
  (let* ((mark '(:traits (background-color foreground-color)
                 :face (:attributes ((:background . "focus") (:foreground . "mark")))))
         (plain '(:traits (background-color) :face (:attributes ((:background . "focus")))))
         (start (list '(0 4 (:traits (inverse-like))) (list 4 14 mark))))
    (should (equal (emacsvox-terminal--range-highlight
                    (append start (list (list 14 20 plain))) 5 20)
                   '(:background "focus")))
    (dolist (end (list (list 15 20 plain) '(14 20 (:traits (inverse-like)))
                       (list 14 20 (plist-put (copy-sequence plain) :traits '(concealed background-color)))))
      (should-not (emacsvox-terminal--range-highlight (append start (list end)) 5 20)))))

(ert-deftest emacsvox-eat-reader-panel-columns ()
  "Read visible cells independently of terminal width, spacing and box characters."
  (let* ((head "|.n     Name      | Size  |Modify time |")
         (panels (emacsvox-terminal--mc-columns (concat head head "  ")))
         (data "| file            |     90|Apr 21  2026|")
         (wide "| a静|b           |    123|Apr 22 10:15|"))
    (should (equal (emacsvox-terminal--mc-directory "+<- ~/files ----------------------.[^]>+" (car panels))
                   "~/files"))
    (should (equal (emacsvox-terminal--mc-entry (concat wide data) (car panels))
                   '(:name "a静|b" :type "file" :bytes "123" :modified "Apr 22 10:15")))
    (should (equal "file" (plist-get (emacsvox-terminal--mc-entry (concat wide data) (cadr panels)) :name)))
    (should-not (emacsvox-terminal--mc-entry (concat wide "| cropped") (cadr panels)))
    (let ((entry '(:name "go~home_~g_tildes" :type "file")))
      (should (equal "go~home_with_long_tildes"
                     (emacsvox-terminal--mc-long-name entry (car panels) " go~home_with_long_tildes   ")))
      (should-not (emacsvox-terminal--mc-long-name entry (car panels) "/go~home_with_long_tildes"))
      (should-not (emacsvox-terminal--mc-long-name entry (car panels) " go~home_with_long_suffix")))
    (should-not (emacsvox-terminal--mc-columns (concat head data)))))

(ert-deftest emacsvox-eat-reader-file-question ()
  "Respect wide text beside and inside a question, and require a closed frame."
  (let* ((rows '("静+----- Confirm -----+" "  |  Save 静 now?     |" "  |-------------------|"
                 "  |  [ Yes ]  [ No ]  |" "  +-------------------+"))
         (frame (list :cursor-row 3 :cursor-column 16 :rows rows))
         (focus (emacsvox-terminal--mc-dialogue frame 0 5)))
    (should (equal (emacsvox-terminal--mc-dialogue-result nil focus 'open)
                   "Confirm. Save 静 now?\nNo button"))
    (should-not (emacsvox-terminal--mc-dialogue frame 0 4))
    (should-not (emacsvox-terminal--mc-dialogue (plist-put frame :cursor-column 1) 0 5))))

(defun emacsvox-eat-reader-test--process-list (header process &optional tree)
  "Show HEADER and a highlighted PROCESS in list or TREE view."
  (let* ((rows (list header process "     24   1.0  0.1 other"
                     (concat "F1Help  F2Setup F3SearchF4FilterF5" (if tree "List" "Tree"))))
         (view (emacsvox-eat-reader-test--view rows))
         (start (1+ (length header)))
         (end (+ start (length process)))
         (style '(:traits (background-color) :face (:attributes ((:background . "cyan"))))))
    (plist-put view :cursor-type :invisible)
    (plist-put view :styles (list (list start (+ start 10) style)
                                  (list (+ start 10) end style)))))

(ert-deftest emacsvox-eat-top-reader-requires-interactive-display ()
  "Leave batch listings, clipped headings and uncertain areas unclaimed."
  (let* ((rows '("top - 01:23:45 up 2 days" "Threads: 1 total, 1 running"
                 "    PID  %CPU %MEM COMMAND" "     42 124,5  0,4 /bin/job arg"))
         (screen (emacsvox-eat-reader-test--view rows))
         (area (emacsvox-terminal--application-area screen)))
    (setf (plist-get screen :alternate-screen) nil)
    (should-not (emacsvox-terminal--top-display screen area nil))
    (setf (plist-get screen :cursor-type) :invisible)
    (let ((activity (emacsvox-terminal--top-display screen area nil)))
      (should (equal (emacsvox-terminal--top-result nil activity 'open)
                     "Top, 1 thread, 1 running. job, PID 42, CPU 124,5 percent, memory 0,4 percent"))
      (should-not (string-search "arg" (prin1-to-string activity))))
    (let ((short (plist-put (copy-sequence screen) :rows
                            (append (seq-take rows 2) '(" %CPU %MEM" "124,5  0,4")))))
      (should (equal (emacsvox-terminal--top-result nil (emacsvox-terminal--top-display short area nil) 'open)
                     "Top, 1 thread, 1 running. CPU 124,5 percent, memory 0,4 percent")))
    (dolist (replacement '((0 "host$ top -b") (1 "unrelated") (2 "    PID  %CPU %MEM COMM")
                           (2 "    PID  PID") (2 " %CPU  PID")))
      (let ((lines (copy-sequence rows)))
        (setf (nth (car replacement) lines) (cadr replacement))
        (should-not (emacsvox-terminal--top-display (plist-put (copy-sequence screen) :rows lines) area nil))))
    (should-not (emacsvox-terminal--top-display screen (plist-put area :layout '((uncertain))) nil))))

(ert-deftest emacsvox-eat-htop-reader-uses-rendered-columns ()
  "Read a coloured row across style runs. Never retain the argument in focus."
  (dolist (header '("    PID+ CPU% MEM% Command" "    PID  CPU%▽MEM% Command"
                    "    PID  CPU% MEM%▽Command"))
    (let* ((screen (emacsvox-eat-reader-test--process-list
                    header "    123 124.5  0.4 /bin/app payload"))
           (activity (emacsvox-terminal--htop-display screen (emacsvox-terminal--application-area screen) nil)))
      (should (equal (emacsvox-terminal--htop-result nil activity 'open)
                     "app, PID 123, CPU 124.5 percent, memory 0.4 percent"))
      (should-not (string-search "payload" (prin1-to-string activity)))
      (should (equal (plist-get (emacsvox-terminal--process-describe activity screen) :rows)
                     '("/bin/app payload, PID 123, CPU 124.5 percent, memory 0.4 percent"))))))

(ert-deftest emacsvox-eat-htop-reader-tree-command ()
  "Skip visible branches in tree view and leave a clipped name unconfirmed."
  (dolist (prefix '("" "│  │     ├─ " "   └─ " "│  ├+ " "|  |     `- " "   `+ "))
    (let* ((screen (emacsvox-eat-reader-test--process-list
                    "    PID  CPU% MEM% Command"
                    (concat "    123 124.5  0.4 " prefix "/bin/app data") t))
           (process (emacsvox-terminal--htop-display screen (emacsvox-terminal--application-area screen) nil)))
      (should (equal (plist-get process :name) "app"))
      (should (equal (plist-get (emacsvox-terminal--process-describe process screen) :rows)
                     '("/bin/app data, PID 123, CPU 124.5 percent, memory 0.4 percent")))))
  (dolist (prefix '("│  │" "   └" "│  ├─" "   `- " "|  |    "))
    (let* ((screen (emacsvox-eat-reader-test--process-list
                    "    PID  CPU% MEM% Command" (concat "    123 124.5  0.4 " prefix) t))
           (process (emacsvox-terminal--htop-display screen (emacsvox-terminal--application-area screen) nil)))
      (should (plist-get process :incomplete))
      (should-not (emacsvox-terminal--process-describe process screen))))
  (let* ((screen (emacsvox-eat-reader-test--process-list
                  "    PID  CPU% MEM% Command" "    123 124.5  0.4 ├─ argument"))
         (process (emacsvox-terminal--htop-display screen (emacsvox-terminal--application-area screen) nil)))
    (should (equal (plist-get process :name) "├─"))))

(ert-deftest emacsvox-eat-htop-reader-requires-a-single-visible-selection ()
  "Reject ambiguous, concealed, incomplete and unhighlighted rows."
  (dolist (condition '(double concealed gap plain clipped figure))
    (let* ((screen (emacsvox-eat-reader-test--process-list
                    "    PID  CPU% MEM% Command"
                    (pcase condition
                      ('clipped "    123 124.5  0.4")
                      ('figure "    123     ?  0.4 app")
                      (_ "    123 124.5  0.4 app"))))
           (runs (plist-get screen :styles))
           (start (1+ (cadr (cadr runs)))))
      (pcase condition
        ('double (setcdr (last runs)
                         (list (list start (+ start (length (nth 2 (plist-get screen :rows))))
                                     '(:traits (inverse-like))))))
        ('concealed (setf (caddr (cadr runs)) '(:traits (inverse-like concealed))))
        ('gap (cl-incf (car (cadr runs))))
        ('plain (plist-put screen :styles nil)))
      (let ((activity (emacsvox-terminal--htop-display screen (emacsvox-terminal--application-area screen) nil)))
        (should (plist-get activity :incomplete))
        (should-not (emacsvox-terminal--htop-result nil activity 'open))
        (should-not (emacsvox-terminal--process-describe activity screen))))))

(ert-deftest emacsvox-eat-htop-reader-confirms-the-view ()
  "A command name, table header or status line alone cannot establish focus."
  (let* ((screen (emacsvox-eat-reader-test--process-list
                  "    PID  CPU% MEM% Command" "    123 124.5  0.4 htop"))
         (area (emacsvox-terminal--application-area screen)))
    (dolist (change '((:cursor-type :block) (:alternate-screen nil)
                      (:rows ("host$ htop" "data" "row" "F1Help  F2Setup F3SearchF4Filter"))
                      (:rows ("    PID  CPU% MEM% Command" "data" "row" "host$ "))))
      (should-not (emacsvox-terminal--htop-display
                   (plist-put (copy-sequence screen) (car change) (cadr change)) area nil)))
    (should-not (emacsvox-terminal--htop-display screen (plist-put area :layout '((uncertain))) nil))))

(ert-deftest emacsvox-eat-dialogue-reader-protects-covered-cells ()
  "Keep old box cells for review and exclude them from the returned prompt."
  (let* ((display (emacsvox-eat-reader-test--view '("old" "host$   │private│") 1 6))
         (view (plist-put display :covered-rows '(1 8)))
         (copy (copy-tree view)))
    (should (equal (plist-get (emacsvox-terminal--uncovered-view view) :rows) '("old" "host$ ")))
    (should (equal copy view))
    (should (equal (emacsvox-terminal--alternate-prompt (emacsvox-terminal--uncovered-view view)) "host$ "))))

(ert-deftest emacsvox-eat-patch-reader-verifies-scrolled-rows ()
  "Use a scrolled filename only when the rendered diff overlaps visible rows."
  (let* ((question "(1/1) Stage this hunk [y,n,q,a,?]? ")
         (view (emacsvox-eat-reader-test--view (list "@@ -1 +1 @@" "-old" "+new" question)))
         (main (plist-put view :alternate-screen nil))
         (area (emacsvox-terminal--application-area main))
         (evidence '(:rendered (4 "+++ b/file" "@@ -1 +1 @@" "-old" "+new")))
         (copy (copy-tree (list main evidence)))
         (activity (emacsvox-terminal--patch-observe main area evidence))
         (description (emacsvox-terminal--patch-result nil activity 'open)))
    (should (equal description '(:prefix "file, hunk 1 of 1\n"
                                 :rows ("Removed old" "Added new") :suffix "\nStage this hunk?")))
    (should (equal description (emacsvox-terminal--patch-describe activity main)))
    (should (equal copy (list main evidence)))
    (should-not (emacsvox-terminal--patch-result activity activity (emacsvox-terminal--patch-key activity ?y nil nil)))
    (should-not (plist-get (emacsvox-terminal--patch-observe
                            main area '(:rendered (4 "+++ b/wrong" "other" "-old" "+new")))
                           :file))))

(ert-deftest emacsvox-eat-mux-redraw-boundaries ()
  "Distinguish a lost caption from a move and a refresh outside the pane."
  (let* ((old (emacsvox-eat-reader-test--view '("row" "" "[lab] 0:work*") 0))
         (same (emacsvox-eat-reader-test--view '("new" "" "[lab] 0:work*") 0))
         (other (emacsvox-eat-reader-test--view '("row" "" "[lab] 1:work*") 0))
         (missing (emacsvox-eat-reader-test--view '("row" "" "") 0))
         (main (plist-put (copy-sequence missing) :alternate-screen nil))
         (copy (copy-tree (list old same other missing main))))
    (should-not (emacsvox-terminal--mux-boundary old nil same nil nil))
    (should-not (emacsvox-terminal--mux-boundary old nil main nil nil))
    (should (eq 'obscured (emacsvox-terminal--mux-boundary old nil missing nil nil)))
    (should (eq 'leave (emacsvox-terminal--mux-boundary old nil missing nil t)))
    (should (eq 'leave (emacsvox-terminal--mux-boundary old nil other nil nil)))
    (should (eq 'inactive (emacsvox-terminal--mux-boundary old old old same nil)))
    (should-not (emacsvox-terminal--mux-boundary old old old old nil))
    (should (equal copy (list old same other missing main)))))

(ert-deftest emacsvox-eat-mux-entry-uses-the-outer-size ()
  "A new pane can be smaller than its shell without resizing the terminal."
  (let* ((main (plist-put (emacsvox-eat-reader-test--view '("host$ tmux" "" "" "" "") 0)
                          :alternate-screen nil))
         (outer (plist-put (emacsvox-eat-reader-test--view
                            (list "upper" "" (make-string 40 ?─) "lower" "[lab] 0:work*") 0 0)
                           :cursor-offset 0))
         (pane (emacsvox-terminal--active-screen outer))
         (blank (emacsvox-eat-reader-test--view '("" "" "" "" "") 0))
         (known (emacsvox-eat-reader-test--view '("host$ " "" "" "" "[lab] 1:other*") 0))
         (resized (plist-put (copy-sequence main) :size '(39 . 5)))
         (previous (plist-put (copy-sequence main) :generation 1)))
    (should (equal (plist-get pane :size) '(40 . 2)))
    (should (eq 'enter (emacsvox-terminal--mux-boundary main nil pane outer nil)))
    (should (eq 'enter (emacsvox-terminal--mux-boundary blank nil pane outer nil t)))
    (should (eq 'leave (emacsvox-terminal--mux-boundary blank nil pane outer nil)))
    (should (eq 'leave (emacsvox-terminal--mux-boundary known nil pane outer nil t)))
    (should (eq 'leave (emacsvox-terminal--mux-boundary blank nil pane outer t t)))
    (should (eq 'leave (emacsvox-terminal--mux-boundary
                        (plist-put (copy-sequence blank) :size '(39 . 5)) nil pane outer nil t)))
    (should-not (emacsvox-terminal--mux-boundary resized nil pane outer nil))
    (should-not (emacsvox-terminal--mux-boundary previous nil pane outer nil))
    (should-not (emacsvox-terminal--mux-boundary main nil pane nil nil))))

(ert-deftest emacsvox-eat-mux-key-addresses-one-window ()
  "Only the addressed level can receive a forwarded prefix or its command."
  (let* ((outer '((tmux "outer" "1") (0 0 15 80) (0 0 7 80)))
         (inner '((tmux "inner" "0") (0 0 6 80) (0 0 6 80)))
         (control (list :kind 'notice :origin (list inner) :parents (list outer)))
         (screen (list :mux-control control))
         (copy (copy-tree screen))
         (first (plist-get (emacsvox-terminal--mux-key ?\C-b nil 1 screen nil 0) :prefix))
         (second (plist-get (emacsvox-terminal--mux-key ?\C-b first 1 screen nil 0) :prefix))
         (request (plist-get (emacsvox-terminal--mux-key ?x second 1 screen nil 0) :request)))
    (should (equal first (list 1 outer)))
    (should (equal second (list 1 outer inner)))
    (should (eq (plist-get request :command) 'confirm))
    (should (equal (plist-get request :parents) (list outer)))
    (should (equal (plist-get request :origin) (list inner)))
    (should-not (emacsvox-terminal--mux-key ?\C-a nil 1 screen nil 0))
    (should (equal (emacsvox-terminal--mux-key ?x second 2 screen nil 0) '(:consumed t)))
    (let* ((field (plist-put (copy-sequence control) :kind 'rename-window))
           (view (list :mux-control field)))
      (should (equal (emacsvox-terminal--mux-key ?x second 1 view nil 0) '(:consumed t)))
      (should (equal (emacsvox-terminal--mux-key ?\C-b first 1 view nil 0)
                     (list :control field :forward ?\C-b))))
    (should (equal screen copy))))

(ert-deftest emacsvox-eat-mux-screen-waits-only-for-a-missing-reply ()
  "Screen can hold a status message longer than its own Escape timeout."
  (let* ((path '(((screen "1") (0 0 15 80) (0 0 15 80))))
         (screen (list :mux-control (list :tool 'screen :kind 'notice :origin path
                                          :hold-until 12.0 :text "Private message")))
         (prefix (plist-get (emacsvox-terminal--mux-key ?\C-a nil 1 screen nil 11.0) :prefix))
         (request (plist-get (emacsvox-terminal--mux-key 'escape prefix 1 screen nil 11.0) :request))
         (hint (emacsvox-terminal--mux-opening-hint (append request '(:deadline 12.2)) 'screen-request)))
    (should (eq (plist-get request :command) 'copy))
    (should (= (emacsvox-terminal--mux-wait-until request 2 nil) 12.0))
    (should-not (emacsvox-terminal--mux-wait-until request 2 '(:mux-control (:kind copy))))
    (should-not (string-search "Private" (prin1-to-string request)))
    (should (= (plist-get hint :deadline) 12.2))
    (should-not (plist-get hint :label))
    (should-not (emacsvox-terminal--mux-opening-hint hint 'screen-request))))

(ert-deftest emacsvox-eat-reader-reviews-selected-pane-and-layout ()
  "Describe the layout and read only the selected pane without a keymap."
  (let* ((raw (emacsvox-eat-reader-test--view
               (list "other pane" "" (make-string 40 ?─) "first" "second" ""
                     "[lab] 0:work*") 4 0))
         (raw (plist-put raw :cursor-offset (string-search "second" (plist-get raw :text))))
         (view (emacsvox-terminal--active-screen raw))
         (description (emacsvox-terminal--pane-description view)))
    (should (equal (emacsvox-terminal--layout-description raw nil)
                   "tmux window 0, work. 2 panes. Top pane. Bottom pane, selected."))
    (should (equal (emacsvox-terminal--render-description
                    description #'emacsvox-terminal--bounded-review-output)
                   "first\nsecond"))
    (should-not (emacsvox-terminal--pane-description raw))
    (let ((main (plist-put (copy-sequence raw) :alternate-screen nil)))
      (should (equal (emacsvox-terminal--layout-description main nil) "Terminal main screen."))
      (should (equal (emacsvox-terminal--layout-description main nil "Lab") "Lab main screen.")))))

(ert-deftest emacsvox-eat-reader-keeps-blank-and-unidentified-areas-distinct ()
  "Only a known, empty pane can be described as blank."
  (let ((raw (emacsvox-eat-reader-test--view '("" "" "[lab] 0:work*") 0 0)))
    (should (equal (emacsvox-terminal--pane-description raw) '(:rows nil)))
    (should-not (emacsvox-terminal--pane-description
                 (plist-put (copy-sequence raw) :mux-control '(:tool tmux :kind confirm))))
    (should-not (emacsvox-terminal--pane-description
                 (emacsvox-eat-reader-test--view '("unconfirmed" "" ""))))
    (should-not (emacsvox-terminal--pane-description
                 (plist-put raw :layout '((uncertain)))))))

(ert-deftest emacsvox-eat-mux-review-of-an-inner-page ()
  "Place review at the first visible row without adding surrounding text."
  (let* ((page '(:tool screen :kind help :text "Screen help" :rows ("next  n")
                 :parents (((tmux "test" "0") (0 0 24 80) (12 0 24 80)))
                 :origin (((screen "1") (0 0 11 80) (4 0 11 80)))))
         (label '(:tool tmux :kind confirm :text "Kill pane?" :rows ("Private line"))))
    (should (equal (emacsvox-terminal--mux-review-placement page) '(:same-window t :row 16)))
    (should (equal (emacsvox-terminal--mux-describe page)
                   (list :rows (list "After control a" (concat "next, " (emacsvox-terminal--mux-key-name "n"))))))
    (should-not (emacsvox-terminal--mux-review-placement label))
    (should (equal (emacsvox-terminal--mux-describe label) "Kill pane?"))))

(ert-deftest emacsvox-eat-mux-reader-keeps-control-and-geometry-together ()
  "Resolve a confirmation without changing the caller's view or publishing it."
  (let* ((before (emacsvox-eat-reader-test--view '("host$ " "" "[test] 0:work*") 0 6))
         (old (emacsvox-terminal--active-screen before))
         (question (format "%-40s" "kill-pane 0? (y/n)"))
         (raw (emacsvox-eat-reader-test--view (list "host$ " "" question) 2 18))
         (views (emacsvox-terminal--layout-views raw nil before))
         (request (list :tool 'tmux :command 'confirm :origin (emacsvox-terminal--window-locations old before)))
         (arguments (list old before views request 1.0))
         (copy (copy-tree arguments))
         (result (apply #'emacsvox-terminal--mux-view arguments))
         (active (plist-get result :active))
         (control (plist-get active :mux-control))
         (geometry (plist-get (plist-get result :outer) :mux-control)))
    (should (equal copy arguments))
    (should (eq 'confirm (plist-get control :kind)))
    (should (equal (plist-get control :text) "Kill pane 0? Lowercase y for yes, n for no."))
    (should (equal geometry '(:row 2 :window (tmux "test" "0") :kind confirm)))
    (should (string-empty-p (plist-get active :text)))
    (should (equal (plist-get raw :text) (plist-get (plist-get result :outer) :text)))))

(ert-deftest emacsvox-eat-mux-reader-loses-the-parent ()
  "A lost inner window invalidates the request without claiming an outer prompt."
  (let* ((before (emacsvox-eat-reader-test--view '("host$ " "" "[test] 0:work*") 0 6))
         (raw (emacsvox-eat-reader-test--view '("host$ " "[test] 0:work*") 0 6))
         (views (emacsvox-terminal--layout-views raw))
         (request '(:tool screen :command select :parents (((tmux "test" "0")))))
         (result (emacsvox-terminal--mux-view (emacsvox-terminal--active-screen before) before views request 1.0)))
    (should (plist-get result :drop-request))
    (should-not (plist-get views :drop-request))
    (should (eq (plist-get views :active) (plist-get result :active)))
    (should-not (plist-get (plist-get result :active) :mux-control))))

(ert-deftest emacsvox-eat-reader-tmux-unconfirmed-list-keeps-the-original-pane ()
  "A chooser can zoom temporarily and a menu can obscure a divider."
  (let* ((bar "[lab] 0:work*")
         (before (emacsvox-eat-reader-test--view
                  (list "(0) output" "" (make-string 40 ?─) "lower" "" bar) 0 0))
         (before (plist-put before :cursor-offset 0))
         (old (emacsvox-terminal--active-screen before))
         (origin (emacsvox-terminal--window-locations old before)))
    (dolist (example '((?w "" "Windows requested")
                       (?w "(0) - PRIVATE: 1 windows (attached)" "Windows requested")
                       (?= "(0) PRIVATE: 10:12: contents" "Paste buffers requested")
                       (?< "│ Kill       (X) │" "Window menu requested")
                       (?> "│ Horizontal Split (h) │" "Pane menu requested")))
      (pcase-let* ((`(,key ,line ,expected) example)
                   (binding (emacsvox-terminal--tmux-binding key))
                   (request (list :tool 'tmux :command (cadr binding) :label (caddr binding)
                                  :origin origin :key key :serial 1))
                   (status (if (memq key '(?w ?=)) (concat bar "Z") bar)))
        (dolist (state '(nil :unknown :block))
          (let* ((raw (emacsvox-eat-reader-test--view (list line "" "" "" "" status) 0 0))
                 (raw (plist-put raw :cursor-offset 0))
                 (raw (plist-put raw :cursor-type state))
                 (views (emacsvox-terminal--mux-view old before (emacsvox-terminal--layout-views raw nil before) request 1.0))
                 (active (plist-get views :active))
                 (outer (plist-get views :outer))
                 (control (plist-get active :mux-control))
                 (move (list :tool 'tmux :key 'down :control control :serial 2))
                 (quit (list :tool 'tmux :key ?q :control control :serial 3)))
            (should (equal (emacsvox-terminal--mux-feedback origin active outer nil request 2)
                           (list 'tmux-request expected)))
            (should (equal (plist-get control :origin) origin))
            (should-not (string-search "PRIVATE" (prin1-to-string control)))
            (should (equal (plist-get outer :rows) (plist-get raw :rows)))
            (should-not (emacsvox-terminal--mux-feedback origin active outer nil move 3))
            (let ((closed (emacsvox-terminal--mux-view active outer (emacsvox-terminal--layout-views before nil outer) quit 1.5)))
              (should-not (plist-get (plist-get closed :active) :mux-control))
              (should-not (emacsvox-terminal--mux-feedback origin (plist-get closed :active)
                                         (plist-get closed :outer) nil quit 4)))))))))

(ert-deftest emacsvox-eat-reader-unknown-cursor-does-not-confirm-a-control ()
  "A row and column alone cannot confirm a visible prompt or a hidden chooser."
  (let* ((question (format "%-40s" "kill-pane 0? (y/n)"))
         (raw (emacsvox-eat-reader-test--view (list "host$ " "" question) 2 18)))
    (should (emacsvox-terminal--tmux-status-control raw 2 nil nil))
    (dolist (state '(nil :unknown))
      (let ((view (plist-put (copy-sequence raw) :cursor-type state)))
        (should-not (emacsvox-terminal--tmux-status-control view 2 nil nil))
        (should-not (emacsvox-terminal--tmux-list view nil '(:command windows)))
        (should-not (emacsvox-terminal--alternate-prompt
                     (plist-put (emacsvox-eat-reader-test--view '("host$ ")) :cursor-type state)))))))

(provide 'emacsvox-terminal-reader-tests)
;;; emacsvox-terminal-reader-tests.el ends here
