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

(defun eat-scroll-test--check-fill (lines row last count)
  "Check the coloured blanks in LINES after deleting COUNT lines at ROW.
LAST is the last row in the scrolling region."
  (let ((blank (make-string 87 ?\s))
        (blue (face-foreground 'eat-term-color-4 nil t)))
    (dolist (line (cl-subseq lines (max (1- row) (- last count)) last))
      (should (equal line blank))
      (should (equal (plist-get (get-text-property 0 'face line) :background) blue))
      (should-not (next-single-property-change 0 'face line)))))

(defun eat-scroll-test--case (operation region count background)
  "Run OPERATION in REGION with COUNT and optional blue BACKGROUND.
REGION lists the top margin, bottom margin and cursor row."
  (ert-info ((format "Region %s, count %d, background %s" region count background))
    (with-temp-buffer
      (pcase-let ((`(,first ,last ,row) region)
                  (term (eat-term-make (current-buffer) (point-min))))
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
                     (lines (split-string (buffer-substring start (eat-term-end term)) "\n"))
                     (rows (mapcar #'string-trim-right lines)))
                (should (= start (point-min)))
                ;; EAT can leave plain trailing blank rows implicit.
                (when (and (= last 47) (not background) (< (length rows) 47))
                  (setq rows (append rows (make-list (- 47 (length rows)) ""))))
                (should (equal rows (eat-scroll-test--expected first last row operation count)))
                (when (and background (= operation ?M) (<= first row last))
                  (eat-scroll-test--check-fill lines row last count))
                (goto-char start)
                (should (zerop (forward-line (1- row))))
                (should (= (point) (eat-term-display-cursor term)))))
          (eat-term-delete term))))))

(defun eat-scroll-test--check (operation)
  "Check OPERATION inside and outside scrolling regions with and without colour."
  (dolist (region '((26 45 26) (27 31 27) (26 45 35) (26 45 45)
                    (26 45 25) (26 45 46) (1 45 26) (8 42 17) (5 11 5) (7 13 9)))
    (dolist (count '(1 2 10 20 80))
      (dolist (background '(nil t))
        (eat-scroll-test--case operation region count background)))))

(ert-deftest eat-scroll-test-insert-lines ()
  "Insert only as many lines as will fit and preserve the footer."
  (eat-scroll-test--check ?L))

(ert-deftest eat-scroll-test-delete-lines ()
  "Delete lines without moving the other pane or the footer."
  (eat-scroll-test--check ?M))

(ert-deftest eat-scroll-test-delete-through-bottom ()
  "Delete one line, all remaining lines or more than fit, including at row one."
  (dolist (region '((1 45 1) (1 47 1) (1 47 47) (26 47 26) (26 47 47)
                    (26 45 26) (26 45 45) (1 2 1) (2 3 2)))
    (pcase-let ((`(,_ ,last ,row) region))
      (dolist (count (delete-dups (list 1 (1+ (- last row)) 80)))
        (dolist (background '(nil t))
          (eat-scroll-test--case ?M region count background))))))

(provide 'eat-scroll-region)
;;; eat-scroll-region.el ends here
