;;; emacsvox-terminal-pager.el --- Recognise pager documents and movement  -*- lexical-binding: t; -*-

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

;; Compare redacted views with the display at the key press.  The caller
;; supplies the clock and owns the pending action and its deadline.

;;; Code:

(require 'emacsvox-terminal-comparison)
(require 'emacsvox-terminal-area)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--less-filename (input)
  "Return the final filename from a simple less command in visible INPUT."
  (when-let* ((input)
              ((string-prefix-p "less " input))
              ((not (string-match-p "[;&<>]" input)))
              ((string-match (rx (or blank "/") (group (+ (not (any "/ "))))
                                 (* blank) string-end)
                             input)))
    (match-string 1 input)))

(defun emacsvox-terminal--pager-prompt (screen)
  "Return the unpadded text on the cursor row of SCREEN."
  (string-trim-right (nth (plist-get screen :cursor-row) (plist-get screen :rows))))

(defun emacsvox-terminal--pager-document (screen area)
  "Return the document when the cursor is on the prompt row of AREA in SCREEN."
  (when-let* (((plist-get screen :alternate-screen))
              ((emacsvox-terminal--visible-cursor-p screen))
              (rows (plist-get screen :rows))
              (row (plist-get screen :cursor-row))
              ((and (= (length rows) (cdr (plist-get screen :size)))
                    (= row (1- (plist-get area :bottom)))
                    (>= (- row (plist-get area :top)) 2)))
              (body (emacsvox-terminal--document-rows area rows))
              ((or (plist-get area :direct)
                   (not (emacsvox-terminal--divided-area-p screen area body)))))
    body))

(defun emacsvox-terminal--less-name-p (name filename)
  "Whether NAME ends with the complete path component FILENAME."
  (or (equal name filename) (string-suffix-p (concat "/" filename) name)))

(defun emacsvox-terminal--less-margin-p (screen area prompt filename)
  "Check an opening FILENAME at the right margin of AREA in SCREEN.
When less fills its highlighted PROMPT, the cursor can stay on the
final cell.  GNU Screen can also omit that one cell."
  (when-let* ((width (car (plist-get screen :size)))
              ((= (1- width) (plist-get screen :cursor-column)))
              (start (emacsvox-terminal--snapshot-row-start screen (plist-get screen :cursor-row)))
              ((emacsvox-terminal--inverse-range-p screen start (+ start (length prompt)))))
    (if (= (string-width prompt) width)
        (emacsvox-terminal--less-name-p (string-remove-suffix " (END)" prompt) filename)
      (and (= (string-width prompt) (1- width))
           (emacsvox-terminal--last-cell-may-clip-p area)
           (or (and (string-suffix-p " (END" prompt)
                    (emacsvox-terminal--less-name-p (string-remove-suffix " (END" prompt) filename))
               (and (> (length filename) 1) (= (string-width (substring filename -1)) 1)
                    (string-suffix-p (concat "/" (substring filename 0 -1)) prompt)))))))

(defun emacsvox-terminal--less-end-p (prompt)
  "Whether a confirmed less PROMPT shows the end of the document."
  (or (equal prompt "(END)") (string-suffix-p " (END)" prompt)
      (string-suffix-p " (END" prompt)))

(defun emacsvox-terminal--less-opening-offset (before area body)
  "Count rows above a short document in the opening BODY of AREA.
GNU Screen can leave shell history visible.  Require an exact match
through the submitted command in BEFORE.  Other displays can pad
the opening page with empty rows."
  (let ((overlap
         (and (plist-get before :alternate-screen)
              (emacsvox-terminal--suffix-prefix-row-overlap
               (emacsvox-terminal--list-slice (plist-get before :rows) (plist-get area :top)
                            (1+ (plist-get before :cursor-row)))
               body))))
    (if (and overlap (> overlap 0)) overlap
      (cl-loop for row in body while (string-blank-p row) count t))))

(defun emacsvox-terminal--less-page-rows (area body prompt)
  "Return the same document rows for speech and review of BODY in AREA.
Remove tilde padding only at a confirmed end PROMPT."
  (let ((rows (nthcdr (or (plist-get area :document-offset) 0) body)))
    (if (emacsvox-terminal--less-end-p prompt)
        (reverse (seq-drop-while (lambda (row) (equal row "~")) (reverse rows)))
      rows)))

(defun emacsvox-terminal--less-prompt-p (screen area &optional filename)
  "Check a navigation prompt in AREA of SCREEN or an opening FILENAME."
  (let ((status (emacsvox-terminal--pager-prompt screen)))
    (or (and (= (string-width status) (plist-get screen :cursor-column))
             (or (member status '(":" "(END)"))
                 (and filename
                      (emacsvox-terminal--less-name-p (string-remove-suffix " (END)" status) filename))))
        (and filename (emacsvox-terminal--less-margin-p screen area status filename)))))

(defun emacsvox-terminal--less-body (screen area &optional filename)
  "Return the document above a confirmed less prompt in AREA of SCREEN.
The opening prompt can show FILENAME."
  (when-let* ((body (emacsvox-terminal--pager-document screen area))
              ((emacsvox-terminal--less-prompt-p screen area filename)))
    body))

(defun emacsvox-terminal--continuing-pager (old new pending)
  "Follow the pager from OLD to NEW through search or a bell for PENDING."
  (when-let* ((area (plist-get (plist-get old :activity) :area))
              ((equal (plist-get old :size) (plist-get new :size))))
    (if (and (or (plist-get area :notice) pending)
             (emacsvox-terminal--bottom-notice-p old new area))
        ;; Keep the original bounds and window for checking the next key.
        (plist-put (copy-sequence area) :notice t)
      (emacsvox-terminal--visible-pager old new area))))

(defun emacsvox-terminal--pager-start (screen top bottom)
  "Return rows from TOP through two distinct nonblank lines before BOTTOM.
Include leading and intervening blanks so a redraw must match the
original document in SCREEN from its first row."
  (let (first)
    (cl-loop for line in (nthcdr top (plist-get screen :rows))
             for row from top below bottom
             unless (string-blank-p line) do
             (cond ((not first) (setq first line))
                   ((not (equal first line))
                    (cl-return (emacsvox-terminal--list-slice
                                (plist-get screen :rows) top (1+ row))))))))

(defun emacsvox-terminal--pager-bottom-rows-p (old new)
  "Whether NEW retains the bottom rows of OLD or repeats that same paint."
  (let* ((before (plist-get old :size))
         (after (plist-get new :size))
         (lost (- (cdr before) (cdr after))))
    (and (>= lost 0) (= (car before) (car after))
         (equal (nthcdr lost (plist-get old :rows)) (plist-get new :rows)))))

(defun emacsvox-terminal--resize-pager (old new now timeout)
  "Reidentify a pager in NEW after a resize from OLD at NOW within TIMEOUT.
EAT can truncate the bottom while Ghostel can drop the first rows.
Wait for the original document start and a navigation prompt.  Never
carry a pending key to the new size."
  (let ((pending (plist-get old :reader-hint)))
    (when-let* ((area (plist-get (or pending (plist-get old :activity)) :area))
                ((or pending (not (equal (plist-get old :size) (plist-get new :size)))))
                ((plist-get new :alternate-screen))
                ((not (or (plist-get area :search) (plist-get area :notice))))
                ((or (plist-get area :direct) (plist-get area :window)))
                (deadline (emacsvox-terminal--redraw-deadline
                           old new now timeout (plist-get pending :deadline)))
                (current (emacsvox-terminal--application-area new (plist-get area :direct)))
                ((or (not (plist-get current :window))
                     (emacsvox-terminal--same-window-p area current)))
                (top (plist-get area :top))
                (bottom (1- (min (plist-get area :bottom) (plist-get current :bottom))))
                (start (or (plist-get pending :start)
                           (emacsvox-terminal--pager-start old top bottom))))
      (let ((matches (equal start (emacsvox-terminal--pager-start new top bottom))))
        (cond
         ((and matches (emacsvox-terminal--same-window-p area current)
               (emacsvox-terminal--less-body new current))
          (list :activity (emacsvox-terminal--pager-context current)))
         ((or matches (emacsvox-terminal--pager-bottom-rows-p old new))
          (list :reader-hint (or pending (list :kind 'pager :area area :start start
                                               :deadline deadline)))))))))

(defun emacsvox-terminal--visible-pager (old new area)
  "Check the current pager prompt in NEW against AREA from OLD."
  (when-let* ((current (emacsvox-terminal--application-area new (plist-get area :direct)))
              ((emacsvox-terminal--same-area-p area current))
              (body (emacsvox-terminal--pager-document new current))
              (prompt (emacsvox-terminal--pager-prompt new)))
    (when (and (plist-get area :document-offset)
               (equal body (emacsvox-terminal--document-rows area (plist-get old :rows))))
      (setq current (plist-put current :document-offset (plist-get area :document-offset))))
    (cond
     ((or (emacsvox-terminal--less-prompt-p new current)
          (and (not (plist-get area :search))
               (equal prompt (emacsvox-terminal--pager-prompt old))
               (= (plist-get old :cursor-column) (plist-get new :cursor-column))))
      current)
     ;; A query or its error can take several updates.  Keep only the
     ;; fact that search owns the keys, without copying the search text.
     ((and (or (string-match-p (rx string-start (any "/?")) prompt)
               (and (plist-get area :search) (string-suffix-p "(press RETURN)" prompt)))
           (or (plist-get area :search)
               (equal body (emacsvox-terminal--document-rows area (plist-get old :rows)))))
      (plist-put current :search t)))))

(defun emacsvox-terminal--page-complete-p (action before old body prompt)
  "Whether BODY and PROMPT complete ACTION after the OLD rows in BEFORE.
If the old prompt remains in place, a change at just one end of the
document can be half a redraw.  Ignore unchanged blank margins when
checking the extent of the change, but keep them in the spoken page."
  (or (plist-get action :filename)
      (plist-get action :prompt-cleared)
      (and (not (plist-get (plist-get (plist-get action :before) :area) :notice))
           (not (equal prompt (emacsvox-terminal--pager-prompt before))))
      (when-let* ((span (emacsvox-terminal--sequence-change old body))
                  (start (plist-get span :start))
                  (end (plist-get span :old-end)))
        (and (> (- end start) 1)
             (seq-every-p #'string-blank-p (seq-take old start))
             (seq-every-p #'string-blank-p (nthcdr end old))))))

(defun emacsvox-terminal--pager-context (area)
  "Describe a document in AREA for navigation and review."
  (list :kind 'pager :area area :direct (plist-get area :direct)
        :label (if (plist-get area :search) "Pager search" "Pager")))

(defun emacsvox-terminal--pager-open (screen input)
  "Suggest a document from visible INPUT in SCREEN, pending confirmation."
  (when-let* ((filename (emacsvox-terminal--less-filename input)))
    (emacsvox-terminal--pager-plan
     screen (emacsvox-terminal--application-area screen (not (plist-get screen :alternate-screen)))
     filename nil)))

(defun emacsvox-terminal--pager-key (screen event action direction count)
  "Interpret COUNT copies of EVENT, ACTION and DIRECTION on a document."
  (when-let* (((equal count 1))
              ((or (memq event '(?q ?\s up down)) (eq action 'submit)))
              (area (emacsvox-terminal--pager-at-prompt screen)))
    (if (eq event ?q)
        'return
      ;; At the document prompt Return asks for the same movement as Down.
      (emacsvox-terminal--pager-plan screen area nil (if (eq action 'submit) 'down direction)))))

(defun emacsvox-terminal--pager-plan (screen area filename direction)
  "Describe a launch of FILENAME or movement in DIRECTION in AREA of SCREEN."
  (list :before (emacsvox-terminal--pager-context area)
        :operation (cond (filename 'open) (direction 'scroll) (t 'page))
        :track t :origin screen :filename filename :direction direction
        :timeout (if filename 'completion 'navigation)
        :interruption (if direction 'scroll 'page)
        :incomplete-note (unless direction "No complete page was confirmed. ")
        :waiting (if direction 'waiting-for-scroll 'waiting-for-pager)
        :expiry (if direction 'scroll-unconfirmed 'page-incomplete)
        :prompt-cleared nil))

(defun emacsvox-terminal--pager-update (action old new current)
  "Classify evidence for ACTION from OLD to NEW with CURRENT document bounds."
  (let ((area (plist-get (plist-get action :before) :area)))
    (cond
     ((or (plist-get current :notice)
          (and (plist-get old :alternate-screen) (not (plist-get new :alternate-screen)))
          (not (equal (plist-get old :size) (plist-get new :size)))
          (not (emacsvox-terminal--same-area-p area (emacsvox-terminal--application-area new (plist-get area :direct)))))
      'cancel)
     ((string-blank-p (or (nth (1- (plist-get area :bottom)) (plist-get new :rows)) ""))
      'cleared))))

(defun emacsvox-terminal--pager-result (action before screen now)
  "Check ACTION from BEFORE against SCREEN at NOW.
Compare with the screen at the key press even across several redraws."
  (when-let* ((action)
              ((or (eq (plist-get action :timeout) 'reply)
                   (< now (plist-get action :deadline))))
              (previous (plist-get (plist-get action :before) :area))
              (area (emacsvox-terminal--application-area screen (plist-get previous :direct)))
              ((emacsvox-terminal--same-area-p previous area))
              (body (emacsvox-terminal--less-body screen area (plist-get action :filename)))
              (old (emacsvox-terminal--document-rows previous (plist-get before :rows)))
              ((not (equal body old)))
              (prompt (emacsvox-terminal--pager-prompt screen)))
    (if-let* ((direction (plist-get action :direction)))
        (when-let* ((row (emacsvox-terminal--exposed-row old body direction)))
          (list :outcome 'results :activity (emacsvox-terminal--pager-context area)
                :results (list (list 'line 'pager-line row))))
      (when (emacsvox-terminal--page-complete-p action before old body prompt)
        (when (and (plist-get action :filename) (emacsvox-terminal--less-end-p prompt))
          (let ((offset (emacsvox-terminal--less-opening-offset before area body)))
            (when (> offset 0)
              (setq area (plist-put area :document-offset offset)))))
        (setq body (emacsvox-terminal--less-page-rows area body prompt))
        (and body (list :outcome 'results :activity (emacsvox-terminal--pager-context area)
                        :results (list (list 'rows 'pager-page body))))))))

(defun emacsvox-terminal--pager-at-prompt (screen)
  "Return a pager ready for navigation or recover one after a resize."
  (if-let* ((current (plist-get screen :activity)))
      (when-let* (((eq (plist-get current :kind) 'pager))
                  (area (plist-get current :area))
                  ((not (plist-get area :search))))
        area)
    (when-let* ((area (emacsvox-terminal--application-area screen))
                ((emacsvox-terminal--active-title-p screen area "less"))
                ((emacsvox-terminal--less-body screen area)))
      area)))

(defun emacsvox-terminal--pager-observe (old new action now timeout)
  "Follow a document from OLD to NEW, checking ACTION and resize TIMEOUT at NOW."
  (let* ((area (emacsvox-terminal--continuing-pager old new action))
         (update (and action (emacsvox-terminal--pager-update action old new area)))
         (view (cond
                (area (list :activity (emacsvox-terminal--pager-context area)))
                ((or (plist-get old :activity) (plist-get old :reader-hint))
                 (emacsvox-terminal--resize-pager old new now timeout)))))
    (pcase update
      ('cancel (cons :cancel (cons t view)))
      ('cleared (cons :evidence (cons '(:prompt-cleared t) view)))
      (_ view))))

(defun emacsvox-terminal--pager-resolve (action screen now)
  "Resolve ACTION against SCREEN at NOW, preserving partial redraws."
  (when (< now (plist-get action :deadline))
    (or (emacsvox-terminal--pager-result action (plist-get action :origin) screen now)
        (when (plist-get screen :alternate-screen)
          (list :outcome 'waiting :reason (plist-get action :waiting)
                :note (plist-get action :incomplete-note))))))

(defun emacsvox-terminal--pager-describe (activity screen)
  "Return the document rows in ACTIVITY for explicit review of SCREEN."
  (let* ((area (plist-get activity :area))
         (body (emacsvox-terminal--pager-document screen area)))
    (when body
      (let ((rows (emacsvox-terminal--less-page-rows area body (emacsvox-terminal--pager-prompt screen))))
        (and rows (list :rows (reverse (seq-drop-while #'string-blank-p (reverse rows)))))))))

(defun emacsvox-terminal--pager-recover (screen)
  "Recover a document from a visible prompt in SCREEN without a saved context."
  (when-let* ((area (emacsvox-terminal--pager-at-prompt screen)))
    (emacsvox-terminal--pager-context area)))

(provide 'emacsvox-terminal-pager)
;;; emacsvox-terminal-pager.el ends here
