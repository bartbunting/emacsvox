;;; emacsvox-eat-reader-tests.el --- Redacted terminal views  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-eat-pager)

(defun emacsvox-eat-reader-test--view (rows &optional row column)
  "Return a display with ROWS and a cursor at ROW and COLUMN."
  (let ((row (or row (1- (length rows)))))
    (list :alternate-screen t :size (cons 40 (length rows))
          :rows rows :text (string-join rows "\n")
          :cursor-row row :cursor-column (or column (string-width (nth row rows)))
          :cursor-type :block)))

(ert-deftest emacsvox-eat-pager-reader-checks-original-document-and-deadline ()
  "A partial redraw cannot replace the baseline or extend a page turn."
  (let* ((before (emacsvox-eat-reader-test--view '("one" "two" "three" "four" ":")))
         (area (emacsvox-eat--application-area before t))
         (action (list :area area :deadline 2.0))
         (partial (emacsvox-eat-reader-test--view '("five" "six" "three" "four" ":")))
         (page (emacsvox-eat-reader-test--view '("five" "six" "seven" "eight" ":")))
         (original (copy-tree (list before action partial page))))
    (should-not (emacsvox-eat--pager-result action before partial 1.5))
    (should (equal (cdr (emacsvox-eat--pager-result action before page 1.99))
                   '(:less-page ("five" "six" "seven" "eight"))))
    (should-not (emacsvox-eat--pager-result action before page 2.0))
    (should (equal (list before action partial page) original))))

(ert-deftest emacsvox-eat-pager-reader-does-not-infer-a-command-from-output ()
  "Only a simple launch can supply the expected opening filename."
  (should (equal "notes" (emacsvox-eat--less-filename "less -N docs/notes")))
  (dolist (input '(nil "less" "echo less notes" "less notes; ls" "less notes > file"))
    (should-not (emacsvox-eat--less-filename input))))

(provide 'emacsvox-eat-reader-tests)
;;; emacsvox-eat-reader-tests.el ends here
