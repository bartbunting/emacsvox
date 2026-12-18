;;; emacsvox-eat-reader-tests.el --- Redacted terminal views  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-eat-pager)
(require 'emacsvox-eat-mux)
(require 'emacsvox-eat-finder)
(require 'emacsvox-eat-mixer)
(require 'emacsvox-eat-dialogue)
(require 'emacsvox-eat-patch)
(require 'emacsvox-eat-question)
(require 'emacsvox-eat-prompt)
(require 'emacsvox-eat-vim)

(defun emacsvox-eat-reader-test--view (rows &optional row column)
  "Return a display with ROWS and a cursor at ROW and COLUMN."
  (let ((row (or row (1- (length rows)))))
    (list :alternate-screen t :size (cons 40 (length rows))
          :rows rows :text (string-join rows "\n")
          :cursor-row row :cursor-column (or column (string-width (nth row rows)))
          :cursor-type :block)))

(ert-deftest emacsvox-eat-vim-display-needs-cursor-and-ruler ()
  "A confirmed editor and its active review depend only on the visible cells."
  (let* ((view (emacsvox-eat-reader-test--view
                '("first" "second" "" "                      1,1           All") 0 0))
         (original (copy-tree view)))
    (should (emacsvox-eat--vim-display-p view))
    (should (equal (plist-get (emacsvox-eat--vim-describe nil view) :rows) '("first" "second")))
    (should (equal (emacsvox-eat--vim-cursor-line view) "first"))
    (dolist (cursor '(nil :unknown :invisible))
      (should-not (emacsvox-eat--vim-display-p (plist-put (copy-sequence view) :cursor-type cursor))))
    (should-not (emacsvox-eat--vim-display-p
                 (emacsvox-eat-reader-test--view '("first" "second" "-- INSERT --") 0 0)))
    (should (equal view original))))

(ert-deftest emacsvox-eat-vim-display-reviews-only-the-current-split ()
  "Recognise a styled divider while preserving a pipe in the document."
  (let* ((view (emacsvox-eat-reader-test--view
                '("left  |RIGHT" "one|a |TWO" "third |FOUR" "") 1 0))
         (starts (emacsvox-eat--row-start-offsets (plist-get view :text)))
         (styles (cl-loop for row below 3 for at = (+ (aref starts row) 6)
                          collect (list at (1+ at) '(:traits (inverse-like))))))
    (setq view (plist-put view :styles styles))
    (should (equal (plist-get (emacsvox-eat--vim-describe nil view) :rows)
                   '("left" "one|a" "third")))
    (let ((right (plist-put (copy-sequence view) :cursor-column 7)))
      (should (equal (plist-get (emacsvox-eat--vim-describe nil right) :rows)
                     '("RIGHT" "TWO" "FOUR"))))))

(ert-deftest emacsvox-eat-vim-reader-late-match-keeps-original-deadline ()
  "Read the ruler first and the matching row once if it arrives in time."
  (let ((start (emacsvox-eat-reader-test--view '("alpha one" "" "rest" "/alpha         1,1 Top") 0 0))
        (moved (emacsvox-eat-reader-test--view '("alpha one" "" "rest" "/alpha         2,1 Top") 1 0))
        (filled (emacsvox-eat-reader-test--view '("alpha one" "alpha again" "rest" "/alpha         2,1 Top") 1 0)))
    (dolist (time '(3.99 4.01))
      (with-temp-buffer
        (emacsvox-eat--vim-interpret ?n 1 start 1.0)
        (let ((first (emacsvox-eat--vim-resolve start moved nil t 3.8 nil)))
          (should (equal (plist-get first :results)
                         '((match-location editor "Match on line 2")))))
        (let ((result (emacsvox-eat--vim-resolve moved filled nil t time nil)))
          (if (< time 4.0)
              (should (equal (seq-take (car (plist-get result :results)) 3)
                             '(row editor "alpha again")))
            (should-not (plist-get result :results))))
        (should-not (plist-get (emacsvox-eat--vim-resolve filled filled nil t 4.1 nil) :results))))))

(ert-deftest emacsvox-eat-vim-reader-quiet-yank-needs-evidence ()
  "A key sequence alone cannot prove a yank while the mode is unknown."
  (with-temp-buffer
    (let ((first (emacsvox-eat-reader-test--view '("one" "two" "" "1,1 Top") 0 0))
          (second (emacsvox-eat-reader-test--view '("one" "two" "" "2,1 Top") 1 0)))
      (emacsvox-eat--vim-interpret ?y 1 first 1.0)
      (emacsvox-eat--vim-interpret ?$ 1 first 1.1)
      (should-not (emacsvox-eat--vim-quiet-plan))
      (emacsvox-eat--vim-clear-input)
      (emacsvox-eat--vim-interpret ?j 1 first 2.0)
      (emacsvox-eat--vim-resolve first second nil t 2.1 nil)
      (emacsvox-eat--vim-interpret ?y 1 second 2.2)
      (emacsvox-eat--vim-interpret ?$ 1 second 2.3)
      (let* ((plan (emacsvox-eat--vim-quiet-plan))
             (keys (plist-get plan :keys))
             (check (plist-get plan :result)))
        (should (eq check 'yank))
        (should-not (emacsvox-eat--vim-quiet-result keys check first 2.6))
        (should (equal (plist-get (emacsvox-eat--vim-quiet-result keys check second 2.7) :results)
                       '((copy editor "Yank to end, two"))))
        (should-not (emacsvox-eat--vim-quiet-result keys check second 2.8))))))

(ert-deftest emacsvox-eat-pager-reader-checks-original-document-and-deadline ()
  "A partial redraw cannot replace the baseline or extend a page turn."
  (let* ((before (emacsvox-eat-reader-test--view '("one" "two" "three" "four" ":")))
         (before (plist-put before :activity
                            (emacsvox-eat--pager-context (emacsvox-eat--application-area before t))))
         (action (plist-put (emacsvox-eat--pager-key before ?\s nil nil 1) :deadline 2.0))
         (partial (emacsvox-eat-reader-test--view '("five" "six" "three" "four" ":")))
         (page (emacsvox-eat-reader-test--view '("five" "six" "seven" "eight" ":")))
         (original (copy-tree (list before action partial page))))
    (should (eq (plist-get (emacsvox-eat--pager-resolve action partial 1.5) :outcome) 'waiting))
    (let* ((result (emacsvox-eat--pager-resolve action page 1.99))
           (activity (plist-get result :activity))
           (description (emacsvox-eat--pager-describe activity page)))
      (should (equal (plist-get result :results)
                     '((rows pager-page ("five" "six" "seven" "eight")))))
      (should (equal (plist-get description :rows)
                     (caddar (plist-get result :results)))))
    (should-not (emacsvox-eat--pager-resolve action page 2.0))
    (should (equal (list before action partial page) original))))

(ert-deftest emacsvox-eat-pager-reader-does-not-infer-a-command-from-output ()
  "Only a simple launch can supply the expected opening filename."
  (should (equal "notes" (emacsvox-eat--less-filename "less -N docs/notes")))
  (dolist (input '(nil "less" "echo less notes" "less notes; ls" "less notes > file"))
    (should-not (emacsvox-eat--less-filename input))))

(ert-deftest emacsvox-eat-pager-reader-claims-only-confirmed-motions ()
  "Read a verified new line.  Leave a search or another control alone."
  (let* ((before (emacsvox-eat-reader-test--view '("one" "two" "three" "four" ":")))
         (context (emacsvox-eat--pager-context (emacsvox-eat--application-area before t)))
         (screen (plist-put (copy-sequence before) :activity context))
         (after (emacsvox-eat-reader-test--view '("two" "three" "four" "five" ":")))
         (action (plist-put (emacsvox-eat--pager-key screen ?\r 'submit nil 1) :deadline 1.0)))
    (should (equal (plist-get (emacsvox-eat--pager-resolve action after 0.5) :results)
                   '((line pager-line "five"))))
    (should-not (emacsvox-eat--pager-key screen ?\r 'submit nil 2))
    (dolist (other '((:kind pager :area (:search t)) (:kind finder :area (:direct t))))
      (should-not (emacsvox-eat--pager-key (plist-put (copy-sequence screen) :activity other)
                                        ?\r 'submit nil 1)))))

(defun emacsvox-eat-reader-test--finder (choice preview)
  "Return the highlighted CHOICE and ignored PREVIEW as a plain display."
  (let* ((rows (list "> a" " 2/3 ───────" (concat "> alpha     " preview) "> beta"))
         (screen (emacsvox-eat-reader-test--view rows 0 3))
         (start (+ 2 (emacsvox-eat--snapshot-row-start screen choice)))
         (end (+ start (if (= choice 2) 5 4))))
    (plist-put screen :styles (list '(0 2 (:traits (bold)))
                                    (list start end '(:traits (inverse-like)))))
    (emacsvox-eat--finder-display screen (emacsvox-eat--application-area screen t))))

(ert-deftest emacsvox-eat-finder-reader-ignores-preview-redraws ()
  "Neither automatic movement nor active review can expose a preview."
  (let* ((before (emacsvox-eat-reader-test--finder 2 "preview"))
         (paint (emacsvox-eat-reader-test--finder 2 "updated preview"))
         (after (emacsvox-eat-reader-test--finder 3 "updated preview"))
         (move (emacsvox-eat--finder-key before 'down nil 'down)))
    (should-not (emacsvox-eat--finder-result before paint move))
    (should (equal "beta" (emacsvox-eat--finder-result before after move)))
    (should (equal (plist-get (emacsvox-eat--finder-describe after nil) :rows)
                   '("Filter a" "beta, 2 matches")))
    (should-not (emacsvox-eat--finder-accepted-rows after "> aalpha"))
    (should (equal (emacsvox-eat--finder-accepted-rows after "> abeta") '("beta")))))

(ert-deftest emacsvox-eat-question-reader-bounds-answer-and-explanation ()
  "Separate a waiting question from progress and never include its answer."
  (let* ((lines '("10% [####.]" "Reason" "Proceed? "))
         (screen (emacsvox-eat-reader-test--view lines))
         (end (emacsvox-eat--question-at-cursor screen))
         (question (list :start 0 :row 2 :end end))
         (answered (emacsvox-eat-reader-test--view
                    '("10% [####.]" "Reason" "Proceed? private") 2 9)))
    (should (equal (emacsvox-eat--question-text screen question) "Reason\nProceed?"))
    (should-not (emacsvox-eat--question-at-cursor answered))
    (should (equal (emacsvox-eat--question-text answered question) "Reason\nProceed?"))
    (should (equal (emacsvox-eat--question-text answered question #'emacsvox-eat--bounded-output)
                   "10% [####.]\nReason\nProceed?"))))

(ert-deftest emacsvox-eat-prompt-reader-keeps-a-caller-without-the-command ()
  "A reply must keep the original prompt even if output looks like a shell."
  (let* ((view (emacsvox-eat-reader-test--view '("host$ command --argument")))
         (caller (emacsvox-eat--calling-shell view)))
    (should (equal (plist-get caller :prompt) "host$ "))
    (should-not (string-match-p "argument" (prin1-to-string caller)))
    (should-not (emacsvox-eat--alternate-prompt
                 (emacsvox-eat-reader-test--view '("host$ command" "other$ "))))
    (should (equal (emacsvox-eat--alternate-prompt
                    (emacsvox-eat-reader-test--view '("host$ command" "other$ " "host$ ")))
                   "host$ "))))

(ert-deftest emacsvox-eat-mixer-reader-needs-the-selected-value ()
  "Adjusting the volume cannot claim a mute change or a different control."
  (let* ((base '(:control "Master" :level "60 percent" :switch "unmuted"))
         (up (emacsvox-eat--mixer-operation base 'up nil 'up))
         (muted (plist-put (copy-sequence base) :switch "muted"))
         (louder (plist-put (copy-sequence muted) :level "61 percent"))
         (other (plist-put (copy-sequence louder) :control "Headphone")))
    (should-not (emacsvox-eat--mixer-result base muted up))
    (should-not (emacsvox-eat--mixer-result base other up))
    (should (equal (emacsvox-eat--mixer-result base louder up) "61 percent"))
    (should (equal (plist-get (emacsvox-eat--mixer-describe louder nil) :rows)
                   '("Master, 61 percent, muted")))))

(ert-deftest emacsvox-eat-dialogue-reader-protects-covered-cells ()
  "Keep old box cells for review and exclude them from the returned prompt."
  (let* ((display (emacsvox-eat-reader-test--view '("old" "host$   │private│") 1 6))
         (view (plist-put display :covered-rows '(1 8)))
         (copy (copy-tree view)))
    (should (equal (plist-get (emacsvox-eat--uncovered-view view) :rows) '("old" "host$ ")))
    (should (equal copy view))
    (should (equal (emacsvox-eat--alternate-prompt (emacsvox-eat--uncovered-view view)) "host$ "))))

(ert-deftest emacsvox-eat-patch-reader-verifies-scrolled-rows ()
  "Use a scrolled filename only when the rendered diff overlaps visible rows."
  (let* ((question "(1/1) Stage this hunk [y,n,q,a,?]? ")
         (view (emacsvox-eat-reader-test--view (list "@@ -1 +1 @@" "-old" "+new" question)))
         (main (plist-put view :alternate-screen nil))
         (area (emacsvox-eat--application-area main))
         (evidence '(:rendered (4 "+++ b/file" "@@ -1 +1 @@" "-old" "+new")))
         (copy (copy-tree (list main evidence)))
         (activity (emacsvox-eat--patch-observe main area evidence))
         (description (emacsvox-eat--patch-result nil activity 'open)))
    (should (equal description '(:prefix "file, hunk 1 of 1\n"
                                 :rows ("Removed old" "Added new") :suffix "\nStage this hunk?")))
    (should (equal description (emacsvox-eat--patch-describe activity main)))
    (should (equal copy (list main evidence)))
    (should-not (emacsvox-eat--patch-result activity activity (emacsvox-eat--patch-key activity ?y nil nil)))
    (should-not (plist-get (emacsvox-eat--patch-observe
                            main area '(:rendered (4 "+++ b/wrong" "other" "-old" "+new")))
                           :file))))

(ert-deftest emacsvox-eat-mux-reader-keeps-control-and-geometry-together ()
  "Resolve a confirmation without changing the caller's view or publishing it."
  (let* ((before (emacsvox-eat-reader-test--view '("host$ " "" "[test] 0:work*") 0 6))
         (old (emacsvox-eat--active-screen before))
         (question (format "%-40s" "kill-pane 0? (y/n)"))
         (raw (emacsvox-eat-reader-test--view (list "host$ " "" question) 2 18))
         (views (emacsvox-eat--layout-views raw nil before))
         (request (list :tool 'tmux :command 'confirm :origin (emacsvox-eat--window-locations old before)))
         (arguments (list old before views request 1.0))
         (copy (copy-tree arguments))
         (result (apply #'emacsvox-eat--mux-view arguments))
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
         (views (emacsvox-eat--layout-views raw))
         (request '(:tool screen :command select :parents (((tmux "test" "0")))))
         (result (emacsvox-eat--mux-view (emacsvox-eat--active-screen before) before views request 1.0)))
    (should (plist-get result :drop-request))
    (should-not (plist-get views :drop-request))
    (should (eq (plist-get views :active) (plist-get result :active)))
    (should-not (plist-get (plist-get result :active) :mux-control))))

(ert-deftest emacsvox-eat-reader-unknown-cursor-does-not-confirm-a-control ()
  "A row and column alone cannot confirm a visible prompt or a hidden chooser."
  (let* ((question (format "%-40s" "kill-pane 0? (y/n)"))
         (raw (emacsvox-eat-reader-test--view (list "host$ " "" question) 2 18)))
    (should (emacsvox-eat--tmux-status-control raw 2 nil nil))
    (dolist (state '(nil :unknown))
      (let ((view (plist-put (copy-sequence raw) :cursor-type state)))
        (should-not (emacsvox-eat--tmux-status-control view 2 nil nil))
        (should-not (emacsvox-eat--tmux-list view nil '(:command windows)))
        (should-not (emacsvox-eat--alternate-prompt
                     (plist-put (emacsvox-eat-reader-test--view '("host$ ")) :cursor-type state)))))))

(provide 'emacsvox-eat-reader-tests)
;;; emacsvox-eat-reader-tests.el ends here
