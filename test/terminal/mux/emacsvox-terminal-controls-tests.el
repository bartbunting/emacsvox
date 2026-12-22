;;; emacsvox-terminal-controls-tests.el --- Read multiplexer controls in isolation  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-tmux-fields)
(require 'emacsvox-terminal-tmux-chooser)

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

(provide 'emacsvox-terminal-controls-tests)
;;; emacsvox-terminal-controls-tests.el ends here
