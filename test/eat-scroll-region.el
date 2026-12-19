;;; eat-scroll-region.el --- Check line editing in EAT alone  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Load this standalone test with EAT on the load path.  It uses only
;; the public terminal API.  The first two regions reproduce a split
;; tmux viewer and the GNU Screen example in EAT issue 111.

;;; Code:

(require 'eat)
(require 'ert)
(require 'cl-lib)
(require 'subr-x)

(defun eat-scroll-test--expected (first last row operation count)
  "Compute the expected rows after OPERATION at ROW, between FIRST and LAST.
Clamp COUNT to the part of the region that can change."
  (let* ((rows (mapcar (lambda (n) (format "row%02d" n)) (number-sequence 1 47)))
         (affected (and (<= first row last) (cl-subseq rows (1- row) last)))
         (n (min count (length affected)))
         (blanks (make-list n "")))
    (if (null affected) rows
      (append (take (1- row) rows)
              (if (eq operation ?L)
                  (append blanks (butlast affected n))
                (append (nthcdr n affected) blanks))
              (nthcdr last rows)))))

(defun eat-scroll-test--check (operation)
  "Check OPERATION inside and outside scrolling regions with and without colour."
  (dolist (region '((26 45 26) (27 31 27) (26 45 35) (26 45 45)
                    (26 45 25) (26 45 46) (1 45 26) (8 42 17) (5 11 5) (7 13 9)))
    (pcase-let ((`(,first ,last ,row) region))
      (dolist (count '(1 2 10 20 80))
        (dolist (background '(nil t))
          (ert-info ((format "Region %s, row %d, count %d, background %s"
                             (list first last) row count background))
            (with-temp-buffer
              (let ((term (eat-term-make (current-buffer) (point-min))))
                (unwind-protect
                    (progn
                      (eat-term-resize term 87 47)
                      (eat-term-process-output
                       term (concat "\e[?1049h"
                                    (mapconcat (lambda (n) (format "row%02d" n))
                                               (number-sequence 1 47) "\r\n")
                                    (format "\e[%d;%dr\e[%d;1H%s\e[%d%c"
                                            first last row (if background "\e[44m" "") count operation)))
                      (eat-term-redisplay term)
                      (let* ((start (eat-term-display-beginning term))
                             (text (buffer-substring-no-properties start (eat-term-end term)))
                             (rows (mapcar #'string-trim-right (split-string text "\n"))))
                        (should (equal rows (eat-scroll-test--expected first last row operation count)))
                        (goto-char start)
                        (forward-line (1- row))
                        (should (= (point) (eat-term-display-cursor term)))))
                  (eat-term-delete term))))))))))

(ert-deftest eat-scroll-test-insert-lines ()
  "Insert only as many lines as will fit and preserve the footer."
  (eat-scroll-test--check ?L))

(ert-deftest eat-scroll-test-delete-lines ()
  "Delete lines without moving the other pane or the footer."
  (eat-scroll-test--check ?M))

(provide 'eat-scroll-region)
;;; eat-scroll-region.el ends here
