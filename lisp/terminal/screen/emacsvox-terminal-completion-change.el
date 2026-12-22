;;; emacsvox-terminal-completion-change.el --- Recognise terminal completions  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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

;; Compare the public rows around a shell prompt.  Distinguish an inline
;; expansion from a candidate list or help rows after scrolling and wrapping.

;;; Code:

(require 'emacsvox-terminal-comparison)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-prompt)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--screen-cursor-input (snapshot)
  "Return SNAPSHOT's wrapped visual input facts through the terminal cursor.
Full-width rows immediately before the cursor row are treated as visual wraps.
Infer wrapping only from the public screen."
  (when-let* ((text (plist-get snapshot :text))
              (offset (emacsvox-terminal--navigation-coordinate snapshot :cursor-offset))
              (cursor-row (plist-get snapshot :cursor-row))
              (size (plist-get snapshot :size))
              (width (car size))
              ((integerp offset))
              ((<= 0 offset (length text)))
              ((integerp cursor-row))
              ((> width 0)))
    (let* ((rows (plist-get snapshot :rows))
           (prefix-rows
            (emacsvox-terminal--split-screen-rows (substring text 0 offset)))
           (start cursor-row))
      (when (and (< cursor-row (length rows))
                 (= (length prefix-rows) (1+ cursor-row)))
        (while (and (> start 0)
                    (>= (string-width (nth (1- start) rows)) width))
          (setq start (1- start)))
        (list :text (mapconcat #'identity (nthcdr start prefix-rows) "")
              :leading (emacsvox-terminal--list-slice rows 0 start))))))

(defun emacsvox-terminal--completion-leading-rows-compatible-p (old new)
  "Return non-nil if the rows above the prompt in NEW were visible in OLD."
  (or (equal old new)
      (let ((overlap (emacsvox-terminal--suffix-prefix-row-overlap old new)))
        (and (> overlap 0) (<= (length new) overlap)))))

(defun emacsvox-terminal--escaped-character-p (text index)
  "Return non-nil when the character at TEXT INDEX is backslash-escaped."
  (let ((backslashes 0)
        (position (1- index)))
    (while (and (>= position 0) (= (aref text position) ?\\))
      (setq backslashes (1+ backslashes)
            position (1- position)))
    (= (% backslashes 2) 1)))

(defun emacsvox-terminal--completion-display-field (prefix)
  "Return a conservative final displayed field from cursor PREFIX.
Backslash-escaped whitespace remains part of the field.  Quote-bearing input
returns nil because recognizing its logical word would require shell grammar."
  (unless (string-match-p "['\"]" prefix)
    (let* ((end (string-match-p "[[:space:]]*\\'" prefix))
           (start end))
      (while
          (and (> start 0)
               (let* ((index (1- start))
                      (character (aref prefix index)))
                 (or (not (memq character '(?\s ?\t ?\n ?\r)))
                     (emacsvox-terminal--escaped-character-p prefix index))))
        (setq start (1- start)))
      (and (< start end) (substring prefix start end)))))

(defun emacsvox-terminal--completion-label (displayed-field)
  "Return a concise path-aware label for DISPLAYED-FIELD."
  (let* ((length (length displayed-field))
         (directory-p
          (and (> length 0) (= (aref displayed-field (1- length)) ?/)))
         (trimmed
          (if directory-p (substring displayed-field 0 -1) displayed-field))
         (component (file-name-nondirectory trimmed)))
    (concat (if (zerop (length component)) trimmed component)
            (if directory-p "/" ""))))

(defun emacsvox-terminal--alternate-completion-change (old new)
  "Recognise an extension of the same shell row on alternate screens OLD and NEW."
  (when-let* (((equal (plist-get old :size) (plist-get new :size)))
              (row (plist-get old :cursor-row))
              ((eql row (plist-get new :cursor-row)))
              (before (emacsvox-terminal--shell-command-line old row))
              (after (emacsvox-terminal--shell-command-line new row))
              ((string-prefix-p before after))
              ((not (string-blank-p (substring after (length before)))))
              (input (emacsvox-terminal--alternate-shell-input new))
              (field (emacsvox-terminal--completion-display-field input)))
    (list :text (emacsvox-terminal--completion-label field))))

(defun emacsvox-terminal--completion-input-compatible-p (old-input new-input)
  "Return non-nil when NEW-INPUT can be a redraw of OLD-INPUT."
  (or (equal old-input new-input)
      (when-let* ((change
                   (and old-input new-input
                        (emacsvox-terminal--sequence-change old-input new-input))))
        (and (> (plist-get change :start) 0)
             (>= (length new-input) (length old-input))))))

(defun emacsvox-terminal--completion-row-items (row)
  "Return conservatively inferred candidate items from terminal ROW.
Two or more spaces may separate columns.  A resulting cell containing any
whitespace is treated as descriptive or ambiguous, so the row is not split."
  (let* ((trimmed (string-trim row))
         (items (and (not (string-empty-p trimmed))
                     (split-string trimmed "[ \t]\\{2,\\}" t))))
    (when (and items
               (cl-every
                (lambda (item) (not (string-match-p "[[:space:]]" item)))
                items))
      items)))

(defun emacsvox-terminal--completion-candidates (old old-leading new-leading)
  "Find candidate rows above the redrawn prompt in NEW-LEADING.
Compare with OLD through its cursor row to account for scrolling.
If only the history in OLD-LEADING remains, wait for another redraw.
If the prompt has scrolled away, the visible count is a lower bound."
  (let* ((through-input (emacsvox-terminal--list-slice
                         (plist-get old :rows) 0 (1+ (plist-get old :cursor-row))))
         (overlap (emacsvox-terminal--suffix-prefix-row-overlap through-input new-leading))
         (rows (cond ((> overlap 0) (nthcdr overlap new-leading))
                     ((equal old-leading new-leading) nil)
                     (t new-leading)))
         (content (cl-remove-if (lambda (row) (string-empty-p (string-trim row))) rows)))
    (when content
      (let* ((groups (mapcar #'emacsvox-terminal--completion-row-items content))
             (items (unless (memq nil groups) (apply #'append groups))))
        (list :rows (copy-sequence rows) :row-count (length content)
              :items items :item-count (and items (length items))
              :layout (if items 'items 'rows)
              :confidence (if (> overlap 0) 'anchored 'unanchored))))))

(defun emacsvox-terminal--main-completion-change (old new diff)
  "Recognise an inline expansion or candidate rows in DIFF between OLD and NEW."
  (when-let* ((before (emacsvox-terminal--screen-cursor-input old))
              (after (emacsvox-terminal--screen-cursor-input new))
              (prefix (plist-get before :text))
              (input (plist-get after :text))
              ((emacsvox-terminal--completion-input-compatible-p prefix input)))
    (let ((old-leading (plist-get before :leading))
          (new-leading (plist-get after :leading)))
      (or (when (and (not (equal prefix input))
                     (emacsvox-terminal--completion-leading-rows-compatible-p old-leading new-leading)
                     (not (emacsvox-terminal--complete-output-rows diff new)))
            (let* ((field (emacsvox-terminal--completion-display-field input))
                   (text (if field (emacsvox-terminal--completion-label field)
                           (string-trim-right input))))
              (unless (string-empty-p text) (list :text text))))
          (when-let* ((output (emacsvox-terminal--completion-candidates old old-leading new-leading)))
            (list :candidates output))))))

(defun emacsvox-terminal--completion-change (old new)
  "Compare OLD at Tab with NEW and return one confirmed result, or nil.
The result has inline `:text' or a list of `:candidates'.  Only the
screen reader needs the accompanying `:diff' to record the change."
  (when (and old new
             (equal (plist-get old :generation) (plist-get new :generation))
             (eq (plist-get old :alternate-screen) (plist-get new :alternate-screen)))
    (let* ((diff (emacsvox-terminal--screen-diff old new))
           (result (if (plist-get old :alternate-screen)
                       (emacsvox-terminal--alternate-completion-change old new)
                     (emacsvox-terminal--main-completion-change old new diff))))
      (when result
        (plist-put result :diff (plist-put diff :user-input t))))))

(provide 'emacsvox-terminal-completion-change)
;;; emacsvox-terminal-completion-change.el ends here
