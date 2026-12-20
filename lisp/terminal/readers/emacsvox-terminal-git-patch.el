;;; emacsvox-terminal-git-patch.el --- Read Git staging decisions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
;; URL: https://github.com/bartbunting/emacsvox

;; This file is part of Emacsvox.
;;
;; Emacsvox is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.
;;
;; Emacsvox is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with Emacsvox.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A staging question can repeat verbatim for every hunk. Pair the
;; question at the cursor with its file and unified diff. Never send an
;; answer. A local echo alone does not advance the interaction.

;;; Code:

(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-coverage)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--patch-question-pattern
  (rx string-start "(" (group (+ digit)) "/" (group (+ digit)) ") Stage this hunk [y,n,q,"
      (+ (any alpha ",/")) "?]? " (group (* (not blank))) string-end)
  "Git staging question, optionally followed by a pending answer.")

(defun emacsvox-terminal--patch-question (screen area)
  "Find a possibly wrapped staging question ending at the cursor in AREA of SCREEN."
  (when-let* ((rows (plist-get screen :rows))
              (y (plist-get screen :cursor-row))
              ((<= (plist-get area :top) y (1- (plist-get area :bottom))))
              ((emacsvox-terminal--visible-cursor-p screen))
              (width (car (plist-get screen :size)))
              (line (nth y rows))
              (column (if (plist-get screen :cursor-past-margin) width (plist-get screen :cursor-column)))
              (offset (emacsvox-terminal--column-index line column))
              ((string-blank-p (substring line offset)))
              (text (substring line 0 offset)))
    (let ((case-fold-search nil))
      (while (and (> y (plist-get area :top)) (< (length text) 96)
                  (not (string-prefix-p "(" text))
                  (= (string-width (nth (1- y) rows)) width))
        (setq text (concat (nth (cl-decf y) rows) text)))
      (when (string-match emacsvox-terminal--patch-question-pattern text)
        (let ((number (string-to-number (match-string 1 text)))
              (total (string-to-number (match-string 2 text))))
          (when (<= 1 number total)
            (list :row y :number number :total total
                  :answered (not (string-empty-p (match-string 3 text))))))))))

(defun emacsvox-terminal--patch-rows (screen area question &optional rendered)
  "Recover the rows above QUESTION from AREA of SCREEN.
RENDERED can supply a count and lines that have scrolled away.
Join the two sources only at their expected overlap."
  (let* ((shown (emacsvox-terminal--list-slice (plist-get screen :rows) (plist-get area :top)
                                            (plist-get question :row)))
         (collected (cdr rendered))
         (missing (and rendered (- (car rendered) (length shown)))))
    (if-let* (((not (plist-get screen :alternate-screen)))
              (missing)
              ((< 0 missing (length collected)))
              (overlap (nthcdr missing collected))
              ((equal overlap (seq-take shown (length overlap)))))
        (append (seq-take collected missing) shown)
      shown)))

(defun emacsvox-terminal--obscured-patch (old new area box)
  "Keep a staging question in AREA uncertain while BOX obscures its diff.
A status refresh or an echoed answer leaves the same affected rows
above the question in OLD and NEW."
  (when-let* ((question (emacsvox-terminal--patch-question new area))
              ((or box (equal (emacsvox-terminal--patch-rows old area question)
                              (emacsvox-terminal--patch-rows new area question)))))
    '(:kind patch :incomplete t :obscured t)))

(defun emacsvox-terminal--patch-file (rows index previous question)
  "Identify the file just above INDEX in ROWS.
A subsequent QUESTION can omit the file header. Reuse PREVIOUS
only for another hunk in the same sequence."
  (let ((line (and (> index 0) (string-trim-right (nth (1- index) rows)))))
    (cond
     ((and line (string-prefix-p "+++ " line))
      (let ((name (substring line 4)))
        (if (and (equal name "/dev/null") (> index 1)
                 (string-prefix-p "--- " (nth (- index 2) rows)))
            (string-remove-prefix "a/" (string-trim-right (substring (nth (- index 2) rows) 4)))
          (string-remove-prefix "b/" name))))
     ((and previous (eql (plist-get previous :total) (plist-get question :total))
           (or (and line (string-match-p (rx string-start "(" (+ digit) "/" (+ digit)
                                             ") Stage this hunk [y,n,q,") line))
               (> (plist-get question :number) 1)))
      (plist-get previous :file)))))

(defconst emacsvox-terminal--patch-header-pattern
  (rx string-start "@@ -" (+ digit) (? "," (group (+ digit)))
      " +" (+ digit) (? "," (group (+ digit))) " @@")
  "Unified diff header with the number of old and new lines.")

(defun emacsvox-terminal--patch-changes (rows width header &optional join)
  "Describe changed lines of a unified diff in ROWS within WIDTH.
A line that fills the last column may end there. If the next row
starts with a diff marker, check the counts in HEADER before treating
it as a new line. Retry once with JOIN to test a soft wrap."
  (let ((rest rows) (old 0) (new 0) ambiguous changes)
    (catch 'unrelated
      (while rest
        (let* ((part (string-trim-right (pop rest)))
               (line part))
          (while (and rest (= (string-width part) width)
                      (or (not (string-match-p (rx string-start (or (any " +-") "\\ " string-end))
                                               (car rest)))
                          (progn (setq ambiguous t) join)))
            (setq part (string-trim-right (pop rest))
                  line (concat line part)))
          (cond
           ((string-match (rx string-start (group (any "+-")) (group (* anything))) line)
            (let ((added (equal (match-string 1 line) "+"))
                  (text (match-string 2 line)))
              (if added (cl-incf new) (cl-incf old))
              (push (concat (if added "Added " "Removed ")
                            (if (string-empty-p text) "blank line" text)) changes)))
           ((or (string-empty-p line) (string-prefix-p " " line))
            (cl-incf old)
            (cl-incf new))
           ((string-prefix-p "\\ " line))
           (t (throw 'unrelated nil)))))
      (cond
       ((or (not ambiguous)
            (and header (string-match emacsvox-terminal--patch-header-pattern header)
                 (= old (string-to-number (or (match-string 1 header) "1")))
                 (= new (string-to-number (or (match-string 2 header) "1")))))
        (nreverse changes))
       ((and header (not join)) (emacsvox-terminal--patch-changes rows width header t))
       (changes (list "Line breaks uncertain. Review the screen"))))))

(defun emacsvox-terminal--patch-complete (screen area previous rendered)
  "Read one Git staging question and its hunk from AREA of SCREEN.
Only PREVIOUS in this same area can supply an earlier file name.
RENDERED supplies evidence of scrolled rows."
  (when-let* ((question (emacsvox-terminal--patch-question screen area))
              ((or previous (not (plist-get question :answered))))
              (rows (emacsvox-terminal--patch-rows screen area question rendered)))
    (let ((start (cl-loop for i downfrom (1- (length rows)) to 0
                          when (string-match-p emacsvox-terminal--patch-header-pattern (nth i rows))
                          return i)))
      (cond
       ((and (plist-get previous :number) (equal (string-trim-right (car (last rows))) "? - print help")
             (= (plist-get question :number) (plist-get previous :number))
             (= (plist-get question :total) (plist-get previous :total)))
        (let ((help (seq-filter (lambda (line) (string-match-p (rx string-start (any alpha "/?") " - ") line))
                                rows)))
          (append (list :kind 'patch :help help :file (plist-get previous :file)) question)))
       (t
        (when-let* ((index (or start
                              ;; The first rows may have scrolled off a short screen.
                              (and (= (1+ (plist-get screen :cursor-row)) (plist-get area :bottom)) -1)))
                    (header (and start (nth start rows)))
                    (changes (emacsvox-terminal--patch-changes (nthcdr (1+ index) rows)
                                                         (car (plist-get screen :size)) header)))
          (append (list :kind 'patch :file (emacsvox-terminal--patch-file rows index previous question)
                        :hunk header :changes changes)
                  question)))))))

(defun emacsvox-terminal--patch-launch-p (rows parent)
  "Check ROWS for a staging command at PARENT followed by Git's diff.
This is enough to hold a partial redraw, never to announce a question."
  (when-let* ((index (plist-get parent :row))
              (line (nth index rows))
              ((equal (secure-hash 'sha256 line) (plist-get parent :fingerprint)))
              (diff (nth (1+ index) rows)))
    (and (string-prefix-p "diff --git " diff)
         (string-match-p (rx string-start "git" (+ blank) "add" (+ blank)
                             (or "-p" "--patch") (or blank string-end))
                         (string-remove-prefix (plist-get parent :prompt) line)))))

(defun emacsvox-terminal--patch-display (screen area previous parent operation rendered)
  "Identify a complete or partial staging view in AREA of SCREEN.
PARENT can confirm an opening diff.  RENDERED can supply scrolled rows.
Keep PREVIOUS across a partial redraw until OPERATION expires or the
calling shell returns."
  (or (emacsvox-terminal--patch-complete screen area previous rendered)
      (when-let* ((operation)
                  (rows (plist-get screen :rows))
                  ((or (and parent (emacsvox-terminal--patch-launch-p rows parent))
                       (and previous
                            (seq-some
                             (lambda (line)
                               (string-match-p (rx string-start (or "@@ -" "diff --git "
                                                                    (seq "(" (+ digit) "/" (+ digit)
                                                                         ") Stage this hunk [")))
                                               line))
                             (emacsvox-terminal--list-slice rows (plist-get area :top)
                                                      (1+ (plist-get screen :cursor-row)))))))
                  ((not (emacsvox-terminal--alternate-prompt screen))))
        (list :kind 'patch :incomplete t :file (plist-get previous :file)
              :number (plist-get previous :number) :total (plist-get previous :total)))))

(defun emacsvox-terminal--patch-body-limits (old new area box parent)
  "Verify the visible change in AREA after Git overwrites part of BOX.
Only a confirmed launch at PARENT can put the diff and index lines
outside the spoken change.  Keep the earlier bounds on those rows.
Compare every row from the file headers onward in OLD and NEW."
  (or (emacsvox-terminal--covered-rows old new box area 'question)
      (when-let* ((box) (parent)
                  (rows (plist-get (emacsvox-terminal--uncovered-view new box) :rows))
                  ((emacsvox-terminal--patch-launch-p rows parent))
                  (index (+ (plist-get parent :row) 2))
                  (start (if (string-prefix-p "index " (or (nth index rows) ""))
                             (1+ index) index))
                  ((> start (car box)))
                  (offset (1+ (- start (car box))))
                  (tail (emacsvox-terminal--covered-rows
                         old new (cons start (nthcdr offset box)) area 'question)))
        (append (seq-take box offset) (cdr tail)))))

(defun emacsvox-terminal--patch-observe (new area evidence)
  "Check NEW in AREA for staging, using previous view and row EVIDENCE."
  (let* ((old (plist-get evidence :old))
         (operation (plist-get evidence :operation))
         (previous (plist-get evidence :previous))
         (prior (and (eq (plist-get previous :kind) 'patch) previous))
         (box (plist-get evidence :box))
         ;; Git can overwrite part of an earlier box on the question row.
         ;; Use the wider limits only for a confirmed staging view.
         (limits (or (plist-get evidence :remains)
                     (and (plist-get old :covered-rows)
                          (or (eq operation 'launch) prior)
                          (emacsvox-terminal--patch-body-limits
                           old new area box (or (plist-get evidence :parent)
                                                (plist-get prior :parent)))))))
    (if (and box (not limits))
        (emacsvox-terminal--obscured-patch old new area box)
      (or (and (not limits) (plist-get prior :obscured)
               (emacsvox-terminal--obscured-patch old new area nil))
          (when-let* ((view (emacsvox-terminal--uncovered-view new limits))
                      (current (emacsvox-terminal--patch-display
                                view area
                                (and (eq (plist-get old :alternate-screen)
                                         (plist-get new :alternate-screen)) prior)
                                (plist-get evidence :parent) operation (plist-get evidence :rendered))))
            (if limits (plist-put current :covered-rows limits) current))))))

(defun emacsvox-terminal--patch-key (_activity event action _direction)
  "Interpret EVENT with ACTION at the staging question."
  (cond ((memq event '(3 7)) 'cancel)
        ((or (eq action 'submit) (and (characterp event) (>= event 32))) 'accept)))

(defun emacsvox-terminal--patch-limits (old new activity operation)
  "Account for an echoed answer to OPERATION in staging ACTIVITY.
When the next question or prompt appears in NEW along with that echo,
include its cell before verifying the OLD drawing."
  (when-let* ((box (plist-get old :covered-rows))
              ((eq operation 'accept))
              ((not (or (plist-get activity :incomplete) (plist-get activity :answered))))
              ((< (plist-get old :cursor-row) (plist-get new :cursor-row)))
              (i (1+ (- (plist-get old :cursor-row) (car box))))
              (limit (and (> i 0) (nth i box)))
              ((= limit (plist-get old :cursor-column))))
    (let ((adjusted (copy-sequence box)))
      (setf (nth i adjusted) (1+ limit))
      adjusted)))

(defun emacsvox-terminal--patch-describe (activity _screen)
  "Keep the question in ACTIVITY separate from the bounded diff or help."
  (list :prefix (format "%s, hunk %d of %d\n%s"
                        (or (plist-get activity :file) "File name off screen")
                        (plist-get activity :number) (plist-get activity :total)
                        (if (or (plist-get activity :hunk) (plist-get activity :help))
                            "" "Hunk starts off screen\n"))
        :rows (or (plist-get activity :help) (plist-get activity :changes))
        :suffix "\nStage this hunk?"))

(defun emacsvox-terminal--patch-result (before after operation)
  "Identify the new change from BEFORE to AFTER for OPERATION."
  (when (and (not (plist-get after :answered))
             (or (eq operation 'open)
                 (and (eq operation 'accept)
                      (seq-some (lambda (key) (not (equal (plist-get before key) (plist-get after key))))
                                '(:file :number :total :hunk :changes :help)))))
    (emacsvox-terminal--patch-describe after nil)))

(provide 'emacsvox-terminal-git-patch)
;;; emacsvox-terminal-git-patch.el ends here
