;;; emacsvox-terminal-reply-tests.el --- Reply evidence in saved displays  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-reply)

(ert-deftest emacsvox-terminal-reply-after-wide-output ()
  "Use characters for the join and cells for the cursor after wide output."
  (let* ((joined '(3 . "$ "))
         (screen '(:size (24 . 1) :rows ("界$ ") :cursor-type :block
                   :cursor-row 0 :cursor-column 4))
         (draft (append '(:rows ("界$ git") :cursor-column 7) screen)))
    (should (equal "界" (emacsvox-terminal--reply-ready screen "$ " nil)))
    (should (emacsvox-terminal--reply-joined-prompt screen joined "wrapped界" t))
    (should-not (emacsvox-terminal--reply-joined-prompt screen joined "other" t))
    (should-not (emacsvox-terminal--reply-joined-prompt
                 (append '(:cursor-column 3) screen) joined "界"))
    (should (emacsvox-terminal--reply-joined-prompt draft joined "界"))
    (should-not (emacsvox-terminal--reply-joined-prompt draft joined "界" t))
    (should-not (emacsvox-terminal--reply-submitted-prompt screen nil joined nil))
    (should (equal "$ " (emacsvox-terminal--reply-submitted-prompt draft nil joined nil)))))

(ert-deftest emacsvox-terminal-reply-new-mark-with-draft ()
  "Accept a changed marked prompt without treating the next draft as output."
  (let ((screen '(:size (24 . 1) :rows ("new$ next") :cursor-type :block
                  :cursor-row 0 :cursor-column 9)))
    (should-not (emacsvox-terminal--reply-ready screen "old$ " nil))
    (should (equal "" (emacsvox-terminal--reply-ready screen "old$ " "path\nnew$ ")))
    (should (equal "new$ " (emacsvox-terminal--reply-submitted-prompt
                            screen nil nil "path\nnew$ ")))
    (should-not (emacsvox-terminal--reply-ready
                 (append '(:cursor-type :invisible) screen) "old$ " "path\nnew$ "))))

(ert-deftest emacsvox-terminal-reply-repaint-retains-the-command ()
  "Confirm a returning prompt only if the same command is still visible."
  (let* ((before '(:size (20 . 3) :cursor-row 2 :cursor-column 0 :cursor-type :block
                   :rows ("host$ command" "early" "")))
         (after (append '(:rows ("host$ command" "changed" "host$ ") :cursor-column 6) before))
         (other (append '(:rows ("host$ different" "changed" "host$ ")) after))
         (area (emacsvox-terminal--application-area after)))
    (should (eq 'returned (emacsvox-terminal--repainted-reply before after area 0 "host$ ")))
    (should-not (emacsvox-terminal--repainted-reply before after area 0 nil))
    (should-not (emacsvox-terminal--repainted-reply before after area 0 "other$ "))
    (should (eq 'lost (emacsvox-terminal--repainted-reply before other area 0 "host$ ")))))

(provide 'emacsvox-terminal-reply-tests)
;;; emacsvox-terminal-reply-tests.el ends here
