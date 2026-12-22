;;; emacsvox-terminal-controls-tests.el --- Read multiplexer controls in isolation  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-tmux-fields)
(require 'emacsvox-terminal-tmux-chooser)
(require 'emacsvox-terminal-gnu-screen-pages)
(require 'emacsvox-terminal-gnu-screen-status)

(ert-deftest emacsvox-eat-controls-rename ()
  "Identify a session field by the command and read its existing name."
  (let ((line "(rename-session) work"))
    (should-not (emacsvox-terminal--tmux-field line 17 nil nil))
    (should (equal '(tmux-control "Rename session, work" ask-question)
                   (emacsvox-terminal--tmux-field-result
                    (emacsvox-terminal--tmux-field line 17 nil '(:command rename-session))
                    nil ?$)))))

(ert-deftest emacsvox-eat-controls-copy-search ()
  "Keep selection and position through successive updates to a search."
  (let* ((source '(:kind copy :line 4 :column 2 :text "Document"))
         (mark (emacsvox-terminal--tmux-copy-input source ?\C-\s))
         (first (emacsvox-terminal--tmux-field "(search down) a" 15 mark nil))
         (next (emacsvox-terminal--tmux-field "(search down) ab" 16 first nil))
         (before (plist-get next :document)))
    (should-not (plist-get source :selecting))
    (should (plist-get before :selecting))
    (should (equal '(4 2) (list (plist-get before :line) (plist-get before :column))))
    (should (eq 'copy (plist-get next :parent)))))

(ert-deftest emacsvox-eat-controls-tree ()
  "A move in the window chooser reads the new row without the title."
  (should (equal '(tmux-control "Window 2" item)
                 (emacsvox-terminal--tmux-list-result
                  '(:kind windows :title "Windows" :text "Window 2" :line 3)
                  '(:kind windows :title "Windows" :text "Window 1" :line 2) 'down nil))))

(ert-deftest emacsvox-eat-controls-pane-close ()
  "Zoom and window changes cannot confirm the loss of a pane."
  (let ((before '(:panes 2)) (origin '(((tmux . "1")))))
    (should (= 1 (emacsvox-terminal--tmux-remaining-panes before origin '((tmux . "1") nil nil (0 . 0)))))
    (should-not (emacsvox-terminal--tmux-remaining-panes before origin '((tmux . "1") nil nil zoomed)))
    (should-not (emacsvox-terminal--tmux-remaining-panes before origin '((tmux . "2") nil nil (0 . 0))))))

(ert-deftest emacsvox-eat-controls-screen-find ()
  "A find target that is also a command must remain a single target."
  (let* ((copy '(:kind copy :hold-until 5.0))
         (find (emacsvox-terminal--gnu-screen-copy-action copy ?f))
         (target (emacsvox-terminal--gnu-screen-copy-action (plist-get find :next) ?q)))
    (should (equal "Find forward" (plist-get find :label)))
    (should (equal "Find character" (plist-get target :label)))
    (should-not (plist-get target :wait-until))
    (should-not (plist-get (plist-get target :next) :find))
    (should (= 5.0 (plist-get (emacsvox-terminal--gnu-screen-copy-action copy ?q) :wait-until)))))

(ert-deftest emacsvox-eat-controls-screen-search ()
  "Announce a failed search once and read the first new match."
  (let ((before '(:kind isearch)) (failed '(:kind isearch :failed t)))
    (should (equal '(screen-control "Pattern not found" warn-user)
                   (emacsvox-terminal--gnu-screen-isearch-result failed before)))
    (should-not (emacsvox-terminal--gnu-screen-isearch-result failed failed))
    (should (equal '(screen-control "Line reached" item)
                   (emacsvox-terminal--gnu-screen-isearch-result
                    '(:kind isearch :match "Line reached") failed)))))

(ert-deftest emacsvox-eat-controls-screen-page ()
  "Keep the help table for review and announce the new page and keys."
  (let* ((screen '(:rows ("Screen key bindings, page 2 of 3." "Bindings"
                         "[Press Space for next page]" "")
                         :size (80 . 4) :cursor-row 3 :cursor-column 0))
         (page (emacsvox-terminal--gnu-screen-page screen 'help nil)))
    (should (equal '("Bindings") (plist-get page :rows)))
    (should (equal '(screen-control "Screen help, page 2 of 3. Space for next page, Return to close."
                                    scroll)
                   (emacsvox-terminal--gnu-screen-page-result page '(:kind help :page "1 of 3") ?\s)))
    (should-not (emacsvox-terminal--gnu-screen-page-result page page ?\s))))

(ert-deftest emacsvox-eat-controls-screen-window-status ()
  "A list shows which numbered window is current after a failed selection."
  (let ((line "0$ shell  1*$ editor"))
    (should (equal '("Window 3 not selected. Current window 1, editor" warn-user)
                   (emacsvox-terminal--gnu-screen-notice line 'window '(:key ?3))))
    (should-not (emacsvox-terminal--gnu-screen-title-p line 'copy))
    (should-not (emacsvox-terminal--gnu-screen-window-list "0$ shell  1$ editor" "1"))))

(provide 'emacsvox-terminal-controls-tests)
;;; emacsvox-terminal-controls-tests.el ends here
