;;; emacsvox-terminal-review-display-tests.el --- Frozen screens in isolation  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-review-display)

(ert-deftest emacsvox-terminal-review-display-switch-views ()
  "Preserve screen cells, anchors and highlighting while reviewing a list."
  (with-temp-buffer
    (let ((original (list :text "one\ntwo\n" :rows (list "one" (copy-sequence "two") "")
                          :cursor-row 1 :styles '((4 7 (:face (:faces (bold))))))))
      (setq emacsvox-terminal-review--snapshot (emacsvox-terminal-review--copy-data original)
            emacsvox-terminal-review--focus '(:row-start 1 :row-end 1 :confidence high)
            emacsvox-terminal-review--completion '(:rows ("choice")))
      (aset (nth 1 (plist-get original :rows)) 0 ?X))
    (setq buffer-read-only t)
    (emacsvox-terminal-review--render 'screen)
    (should (equal '(0 . :first) (emacsvox-terminal-review--goto-row -1)))
    (should (equal '(2 . :last) (emacsvox-terminal-review--goto-row 3)))
    (goto-char (point-max))
    (should (equal "" (plist-get (emacsvox-terminal-review--current-row) :text)))
    (emacsvox-terminal-review--render 'completion)
    (let ((row (emacsvox-terminal-review--current-row)))
      (should (equal "choice" (plist-get row :text)))
      (should-not (or (plist-get row :cursor) (plist-get row :focus))))
    (emacsvox-terminal-review--render 'screen)
    (emacsvox-terminal-review--goto-row 1)
    (let* ((row (emacsvox-terminal-review--current-row))
           (text (plist-get row :text)))
      (should (equal "two" text))
      (should (eq 'bold (get-text-property 0 'face text)))
      (should (plist-get row :cursor))
      (should (eq 'high (plist-get (plist-get row :focus) :confidence))))
    (should-not (buffer-modified-p))))

(provide 'emacsvox-terminal-review-display-tests)
;;; emacsvox-terminal-review-display-tests.el ends here
