;;; emacsvox-terminal-comparison.el --- Compare terminal snapshots  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

;; Compare rows, scrolling, styles and text in two redacted snapshots.

;;; Code:

(require 'emacsvox-terminal-snapshot)

(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--row-prefix-table (rows)
  "Return the KMP prefix table for the row sequence ROWS."
  (let* ((sequence (vconcat rows))
         (table (make-vector (length sequence) 0))
         (index 1)
         matched)
    (while (< index (length sequence))
      (setq matched (aref table (1- index)))
      (while (and (> matched 0)
                  (not (equal (aref sequence index)
                              (aref sequence matched))))
        (setq matched (aref table (1- matched))))
      (when (equal (aref sequence index) (aref sequence matched))
        (setq matched (1+ matched)))
      (aset table index matched)
      (setq index (1+ index)))
    table))

(defun emacsvox-terminal--suffix-prefix-row-overlap (old-rows new-rows)
  "Return how many leading NEW-ROWS are an unchanged suffix of OLD-ROWS."
  (let* ((old (vconcat old-rows))
         (new (vconcat new-rows))
         (new-length (length new))
         (table (emacsvox-terminal--row-prefix-table new-rows))
         (matched 0)
         (index 0))
    (while (and (> new-length 0) (< index (length old)))
      (while (and (> matched 0)
                  (or (= matched new-length)
                      (not (equal (aref old index) (aref new matched)))))
        (setq matched (aref table (1- matched))))
      (when (and (< matched new-length)
                 (equal (aref old index) (aref new matched)))
        (setq matched (1+ matched)))
      (setq index (1+ index)))
    matched))

(defun emacsvox-terminal--exposed-row (old new direction)
  "Return the single row exposed from OLD to NEW in DIRECTION.
Both lists cover the same document area, excluding the prompt.
Require two distinct nonblank rows in common to rule out repeated
padding and reject shifts that could go either way."
  (when-let* ((earlier (if (eq direction 'down) old new))
              (later (if (eq direction 'down) new old))
              (shared (cdr earlier))
              ((equal shared (butlast later)))
              ((not (equal (cdr later) (butlast earlier))))
              (first (seq-find (lambda (row) (not (string-blank-p row))) shared))
              ((seq-some (lambda (row) (and (not (string-blank-p row))
                                            (not (equal first row))))
                         shared)))
    (if (eq direction 'down) (car (last later)) (car earlier))))

(defun emacsvox-terminal--sequence-change (old new)
  "Return the smallest changed span between OLD and NEW sequences.
The returned start and end offsets are zero-based and end-exclusive."
  (let* ((old-sequence (if (listp old) (vconcat old) old))
         (new-sequence (if (listp new) (vconcat new) new))
         (old-length (length old-sequence))
         (new-length (length new-sequence))
         (shared-length (min old-length new-length))
         (start 0)
         (suffix 0))
    (while (and (< start shared-length)
                (equal (aref old-sequence start)
                       (aref new-sequence start)))
      (setq start (1+ start)))
    (while (and (< suffix (- old-length start))
                (< suffix (- new-length start))
                (equal (aref old-sequence (- old-length suffix 1))
                       (aref new-sequence (- new-length suffix 1))))
      (setq suffix (1+ suffix)))
    (unless (and (= start old-length) (= start new-length))
      (list
       :start start
       :old-end (- old-length suffix)
       :new-end (- new-length suffix)))))

(defun emacsvox-terminal--row-change (old-rows new-rows)
  "Return the smallest changed row window between OLD-ROWS and NEW-ROWS."
  (when-let* ((span (emacsvox-terminal--sequence-change old-rows new-rows)))
    (let ((start (plist-get span :start))
          (old-end (plist-get span :old-end))
          (new-end (plist-get span :new-end)))
      (append
       span
       (list
        :old-rows (emacsvox-terminal--list-slice old-rows start old-end)
        :new-rows (emacsvox-terminal--list-slice new-rows start new-end))))))

(defun emacsvox-terminal--style-cells (snapshot)
  "Expand SNAPSHOT's sparse style runs into a bounded cell vector."
  (let* ((length (length (plist-get snapshot :text)))
         (cells (make-vector length nil)))
    (dolist (run (plist-get snapshot :styles))
      (let ((start (max 0 (car run)))
            (end (min length (cadr run)))
            (style (caddr run)))
        (while (< start end)
          (aset cells start style)
          (setq start (1+ start)))))
    cells))

(defun emacsvox-terminal--screen-diff (old new)
  "Return a pure, data-only classification of OLD and NEW screen snapshots.
Snapshots from different terminal generations are intentionally not compared."
  (let* ((initial-p (null old))
         (generation-changed
          (and old
               (not
                (equal
                 (plist-get old :generation)
                 (plist-get new :generation)))))
         (comparable-p (and old (not generation-changed)))
         (text-changed
          (and comparable-p
               (not (equal (plist-get old :text)
                           (plist-get new :text)))))
         (style-changed
          (and comparable-p
               (not (equal (plist-get old :styles)
                           (plist-get new :styles)))))
         (cursor-moved
          (and comparable-p
               (not
                (equal
                 (list (plist-get old :cursor-row)
                       (plist-get old :cursor-column)
                       (plist-get old :cursor-past-margin))
                 (list (plist-get new :cursor-row)
                       (plist-get new :cursor-column)
                       (plist-get new :cursor-past-margin))))))
         (cursor-type-changed
          (and comparable-p
               (not (equal (plist-get old :cursor-type)
                           (plist-get new :cursor-type)))))
         (size-changed
          (and comparable-p
               (not (equal (plist-get old :size)
                           (plist-get new :size)))))
         (alternate-screen-changed
          (and comparable-p
               (not (eq (plist-get old :alternate-screen)
                        (plist-get new :alternate-screen)))))
         (command-completed
          (and comparable-p
               (memq (plist-get new :prompt-status) '(success failure))
               (> (or (plist-get new :prompt-result-serial) 0)
                  (or (plist-get old :prompt-result-serial) 0))))
         (prompt-status-changed
          (and comparable-p
               (or command-completed
                   (not (eq (plist-get old :prompt-status)
                            (plist-get new :prompt-status))))))
         (title-changed
          (and comparable-p
               (not (equal (plist-get old :title)
                           (plist-get new :title)))))
         (cwd-changed
          (and comparable-p
               (not (equal (plist-get old :cwd)
                           (plist-get new :cwd)))))
         changes)
    (dolist (change
             `((initial . ,initial-p)
               (generation . ,generation-changed)
               (text . ,text-changed)
               (style . ,style-changed)
               (cursor . ,cursor-moved)
               (cursor-type . ,cursor-type-changed)
               (size . ,size-changed)
               (alternate-screen . ,alternate-screen-changed)
               (prompt-status . ,prompt-status-changed)
               (title . ,title-changed)
               (cwd . ,cwd-changed)))
      (when (cdr change) (push (car change) changes)))
    (setq changes (nreverse changes))
    (list
     :initial initial-p
     :comparable comparable-p
     :generation-changed generation-changed
     :text-changed text-changed
     :text-change
     (and text-changed
          (emacsvox-terminal--sequence-change
           (plist-get old :text) (plist-get new :text)))
     :old-rows (and comparable-p (plist-get old :rows))
     :old-cursor-row (and comparable-p (plist-get old :cursor-row))
     :new-rows (and comparable-p (plist-get new :rows))
     :row-change
     (and text-changed
          (emacsvox-terminal--row-change
           (plist-get old :rows) (plist-get new :rows)))
     :style-changed style-changed
     :style-change
     (and style-changed
          (emacsvox-terminal--sequence-change
           (emacsvox-terminal--style-cells old)
           (emacsvox-terminal--style-cells new)))
     :cursor-moved cursor-moved
     :cursor-type-changed cursor-type-changed
     :size-changed size-changed
     :alternate-screen-changed alternate-screen-changed
     :command-completed command-completed
     :prompt-status-changed prompt-status-changed
     :old-prompt-status (and comparable-p (plist-get old :prompt-status))
     :new-prompt-status (and comparable-p (plist-get new :prompt-status))
     :title-changed title-changed
     :cwd-changed cwd-changed
     :changes changes
     :unchanged (null changes))))

(defun emacsvox-terminal--complete-output-rows (diff snapshot)
  "Return conservative complete output rows represented by DIFF and SNAPSHOT.
Only newly inserted main-screen rows before the terminal cursor qualify."
  (when (and (plist-get diff :text-changed)
             (not (plist-get diff :size-changed))
             (not (plist-get diff :alternate-screen-changed))
             (not (plist-get snapshot :alternate-screen)))
    (when-let* ((change (plist-get diff :row-change))
                (cursor-row (plist-get snapshot :cursor-row)))
      (let* ((old-rows (plist-get diff :old-rows))
             (new-rows (plist-get diff :new-rows))
             (changed-old-rows (plist-get change :old-rows))
             (changed-new-rows (plist-get change :new-rows))
             (overlap
              (and old-rows new-rows
                   (emacsvox-terminal--suffix-prefix-row-overlap
                    old-rows new-rows)))
             (start
              (cond
               ((null changed-old-rows)
                (plist-get change :start))
               ;; Some terminals append output by replacing one trailing
               ;; empty placeholder.  Its match with a leading empty screen
               ;; row is not useful evidence of scrolling.
               ((and
                 (= (length changed-old-rows) 1)
                 (> (length changed-new-rows) 1)
                 (string-empty-p (car changed-old-rows)))
                (plist-get change :start))
               ;; A final echoed input character and the command output can
               ;; arrive in the same burst.  Skip only that continued row.
               ((and
                 (plist-get diff :user-input)
                 (= (length changed-old-rows) 1)
                 (> (length changed-new-rows) 1)
                 (not (string-empty-p (car changed-old-rows)))
                 (string-prefix-p
                  (car changed-old-rows) (car changed-new-rows)))
                (1+ (plist-get change :start)))
               ;; A padded screen can end with the same rows it starts
               ;; with.  Only infer a scroll when the match reaches into
               ;; the changed rows.  Otherwise a single Tab at the prompt
               ;; could count unchanged history as fresh output.
               ((and overlap (> overlap (plist-get change :start))) overlap)))
             (end (and start (min cursor-row (length new-rows)))))
        (when (and start end (> end start))
          (emacsvox-terminal--list-slice new-rows start end))))))

(provide 'emacsvox-terminal-comparison)
;;; emacsvox-terminal-comparison.el ends here
