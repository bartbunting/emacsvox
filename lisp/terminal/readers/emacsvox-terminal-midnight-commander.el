;;; emacsvox-terminal-midnight-commander.el --- Read Midnight Commander  -*- lexical-binding: t; -*-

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

;; A panel switch and a directory change both move the selection.
;; Identify it from the visible panel, directory and entry. The cursor
;; usually stays in the command field. Never look up files on this host.

;;; Code:

(require 'emacsvox-terminal-comparison)
(require 'emacsvox-terminal-midnight-commander-dialogue)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--mc-types
  '((?\s . "file") (?/ . "directory") (?* . "executable") (?@ . "link")
    (?~ . "link to directory") (?! . "broken link") (?= . "socket")
    (?- . "character device") (?+ . "block device") (?| . "pipe"))
  "File types identified by the first cell of a panel entry.")

(defun emacsvox-terminal--mc-foreground (runs offset)
  "Return the visible foreground in ordered RUNS at OFFSET."
  (while (and runs (<= (cadar runs) offset)) (setq runs (cdr runs)))
  (when-let* ((run (car runs)) ((<= (car run) offset))
              (style (nth 2 run)) ((not (memq 'concealed (plist-get style :traits)))))
    (alist-get :foreground (plist-get (plist-get style :face) :attributes))))

(defun emacsvox-terminal--mc-columns (line)
  "Find the borders of two standard file panels in heading LINE."
  (let ((bars (cl-loop for i from 0 below (length line)
                       when (memq (aref line i) '(?│ ?|)) collect i)))
    (when (and (= (length bars) 8) (zerop (car bars))
               (= (1+ (nth 3 bars)) (nth 4 bars))
               (string-blank-p (substring line (1+ (nth 7 bars)))))
      (let ((panels (list (take 4 bars) (nthcdr 4 bars))))
        (and (cl-every
              (lambda (panel)
                (cl-loop for (from to) on panel
                         for label in '("Name" "Size" "Modify")
                         always (string-match-p label (substring line (1+ from) to))))
              panels)
             panels)))))

(defun emacsvox-terminal--mc-directory (title panel)
  "Read the visible directory in PANEL from TITLE."
  (when-let* ((slice (emacsvox-terminal--column-slice title (car panel) (1+ (nth 3 panel))))
              ((string-match (rx string-start (any "┌+") "<" (+ (any "─-")) " "
                                 (group (+? nonl)) " " (* (any "─-"))
                                 ".[^]>" (any "┐+") string-end)
                             slice)))
    (match-string 1 slice)))

(defun emacsvox-terminal--mc-entry (line panel)
  "Read a selected entry on LINE according to PANEL's column boundaries."
  (let ((cells (mapcar (lambda (col) (emacsvox-terminal--column-index line col)) panel)))
    (when (cl-every (lambda (i) (and i (< i (length line)) (memq (aref line i) '(?│ ?|)))) cells)
      (cl-destructuring-bind (left size time end) cells
        (let* ((type (alist-get (aref line (1+ left)) emacsvox-terminal--mc-types))
               (name (string-trim-right (substring line (+ left 2) size)))
               (bytes (string-trim (substring line (1+ size) time)))
               (modified (string-join (split-string (substring line (1+ time) end)) " ")))
          (when (and type (not (string-blank-p name)))
            (list :name name :type type :bytes bytes :modified modified)))))))

(defun emacsvox-terminal--mc-selection (rows panels starts runs first end)
  "Find one highlighted entry in PANELS between FIRST and END.
ROWS, STARTS and RUNS use the original screen coordinates. Treat a
second highlight or an unreadable selected row as ambiguous."
  (let (found)
    (cl-loop for line in (nthcdr first rows) for row from first below end
             for offset = (aref starts row)
             do (while (and runs (<= (cadar runs) offset)) (setq runs (cdr runs)))
             (dolist (panel panels)
               (when-let* ((left (emacsvox-terminal--column-index line (car panel)))
                           (right (emacsvox-terminal--column-index line (nth 3 panel)))
                           ((< (1+ left) right (length line)))
                           (start (+ offset left 1))
                           (focus (emacsvox-terminal--range-highlight runs start (+ offset right)))
                           ((not (equal focus (emacsvox-terminal--range-highlight runs (1- start) start)))))
                 (when found (cl-return nil))
                 (let ((entry (emacsvox-terminal--mc-entry line panel)))
                   (unless entry (cl-return nil))
                   (setq found (list panel entry (emacsvox-terminal--mc-foreground runs start) row)))))
             finally return found)))

(defun emacsvox-terminal--mc-long-name (entry panel detail)
  "Find a longer version of ENTRY's name in the DETAIL line of PANEL.
The type and the text on both sides of a shortening tilde must match.
A name can also contain literal tildes."
  (when-let* ((name (plist-get entry :name))
              ((string-search "~" name))
              (width (- (nth 1 panel) (car panel) 2))
              ((>= (string-width name) (1- width)))
              ((and detail (> (length detail) 1)))
              ((equal (plist-get entry :type) (alist-get (aref detail 0) emacsvox-terminal--mc-types)))
              (long (string-trim-right (substring detail 1)))
              ((> (string-width long) width)))
    (cl-loop for i from 1 below (1- (length name))
             when (and (= (aref name i) ?~)
                       (string-prefix-p (substring name 0 i) long)
                       (string-suffix-p (substring name (1+ i)) long))
             return long)))

(defun emacsvox-terminal--mc-marks (summary panel runs offset foreground)
  "Check the marked count and FOREGROUND against PANEL's SUMMARY at OFFSET.
The colour of marked text follows the current skin."
  (when-let* ((left (emacsvox-terminal--column-index summary (car panel)))
              (right (emacsvox-terminal--column-index summary (nth 3 panel)))
              (line (substring summary left right))
              ((string-match (rx " in " (group (+ digit)) " file" (? "s") word-end) line)))
    (let* ((count (string-to-number (match-string 1 line)))
           (color (emacsvox-terminal--mc-foreground runs (+ offset left (match-beginning 1)))))
      (list :marked-count count :marked (and color (equal color foreground))
            :summary (string-trim line "[├| ─-]+" "[ ─-]+")))))

(defun emacsvox-terminal--mc-command (screen bottom)
  "Find the command field above BOTTOM when it contains the cursor in SCREEN."
  (when-let* ((row (plist-get screen :cursor-row))
              ((= row (- bottom 2)))
              (column (plist-get screen :cursor-column))
              (line (nth row (plist-get screen :rows)))
              ((string-match (rx string-start (*? nonl) (any "$#%>❯") " " (group (*? nonl))
                                 (? "[^]") string-end) line))
              (text (match-string 1 line))
              (width (string-width (substring line 0 (match-beginning 1))))
              ((>= column width))
              (point (emacsvox-terminal--column-index text (- column width))))
    (list :field (substring text 0 (max point (length (string-trim-right text)))) :point point)))

(defun emacsvox-terminal--mc-panel (screen top bottom starts)
  "Use row STARTS to find the current panel in SCREEN between TOP and BOTTOM."
  (when-let* ((rows (plist-get screen :rows))
              (panels (emacsvox-terminal--mc-columns (nth (+ top 2) rows)))
              (first (+ top 3))
              (end (cl-loop for i from first below (- bottom 2)
                            for line in (nthcdr first rows)
                            when (string-match-p (rx string-start (any "├|+") (+ (any "─-"))) line)
                            return i))
              (runs (plist-get screen :styles))
              (picked (emacsvox-terminal--mc-selection rows panels starts runs first end))
              (panel (car picked))
              (row (nth 3 picked))
              (side (if (zerop (car panel)) "Left" "Right"))
              (dir (emacsvox-terminal--mc-directory (nth (1+ top) rows) panel))
              (entry (nth 1 picked)))
    (let* ((marks (emacsvox-terminal--mc-marks (nth end rows) panel runs (aref starts end) (nth 2 picked)))
           (detail (emacsvox-terminal--column-slice (nth (1+ end) rows) (1+ (car panel)) (nth 3 panel)))
           (target (and detail (string-prefix-p "-> " detail) (string-trim-right (substring detail 3))))
           (short (plist-get entry :name))
           (name (or (emacsvox-terminal--mc-long-name entry panel detail) short))
           ;; Even the detail line can abbreviate two names identically.
           (position
            (and (string-match-p ".~." name)
                 (cl-loop for line in (nthcdr first rows) for i from first below end
                          thereis (and (/= i row)
                                       (equal short (plist-get (emacsvox-terminal--mc-entry line panel) :name))))
                 (1+ (- row first)))))
      (setf (plist-get entry :name) name)
      (append (list :role 'panel :side side :directory dir :target target :panel-row position
                    :selection-id (list side dir name position (plist-get marks :marked)))
              ;; A subshell can supply its own prompt. Only command
              ;; editing needs a confirmed start for the field.
              entry marks (emacsvox-terminal--mc-command screen bottom)))))

(defun emacsvox-terminal--mc-file-description (entry orient &optional review)
  "Describe ENTRY, including its panel for ORIENT and visible details for REVIEW."
  (let* ((name (plist-get entry :name))
         (parent (equal name ".."))
         (size (plist-get entry :bytes))
         (modified (plist-get entry :modified))
         (target (plist-get entry :target))
         (field (plist-get entry :field)))
    (string-join
     (delq nil
           (list (and orient (concat (plist-get entry :side) " panel"))
                 (and orient (plist-get entry :directory))
                 (if parent "Parent directory" name)
                 (when-let* ((row (plist-get entry :panel-row))) (format "panel row %d" row))
                 (unless parent (plist-get entry :type))
                 (and (plist-get entry :marked) "marked")
                 (unless (member size '("" "UP--DIR" "SUB-DIR"))
                   (if (string-match-p (rx string-start (+ digit) string-end) size)
                       (concat size (if (equal size "1") " byte" " bytes")) size))
                 (unless (string-empty-p modified) (concat "modified " modified))
                 (and review target (concat "points to " target))
                 (and review (plist-get entry :summary))
                 (and review field (not (string-empty-p field)) (concat "Command " field))))
     ", ")))

(defun emacsvox-terminal--mc-panel-result (before after operation)
  "Confirm the panel selection AFTER OPERATION against BEFORE."
  (let* ((entering (or (eq operation 'open) (not (eq (plist-get before :role) 'panel))
                       (not (equal (plist-get before :side) (plist-get after :side)))
                       (not (equal (plist-get before :directory) (plist-get after :directory)))))
         (delta (- (or (plist-get after :marked-count) 0) (or (plist-get before :marked-count) 0)))
         (mark (and (not entering) (eq operation 'mark)
                    (pcase delta (1 "Marked ") (-1 "Unmarked ")))))
    (when (or entering mark (not (equal (plist-get before :selection-id) (plist-get after :selection-id))))
      (concat (and mark (concat mark (plist-get before :name) ". "))
              (emacsvox-terminal--mc-file-description after entering)))))

(defun emacsvox-terminal--mc-file-screen-p (header footer overlay)
  "Check the menu HEADER and key FOOTER, allowing an OVERLAY over known panels."
  (and (or (string-match-p (rx string-start (* blank) "1Help" (* blank) "2Menu"
                               (* blank) "3View" (* blank) "4Edit" (* blank) "5Copy") footer)
           ;; A list or menu can reach the last row of a short pane.
           (and overlay (string-match-p (rx string-start (* blank) "1Help" (* nonl)
                                            "10Quit" (* blank) string-end) footer)))
       (string-match-p (rx string-start (* blank) "Left" (+ blank) "File" (+ blank)
                           "Command" (+ blank) "Options" (+ blank) "Right" (* blank) string-end)
                       header)))

(defun emacsvox-terminal--mc-viewer-p (header footer)
  "Identify the internal text viewer by its HEADER and FOOTER."
  (and (string-match-p (rx string-start (* blank) "1Help" (* blank) "2" (? "Un") "Wrap"
                           (* blank) "3Quit" (* blank) "4Hex" (* blank) "5Goto"
                           (* nonl) "7Search" (* nonl) "10Quit" (* blank) string-end) footer)
       (string-match-p (rx (+ blank) (+ digit) "/" (+ digit) (+ blank)
                           (repeat 1 3 digit) "%" (* blank) string-end) header)))

(defun emacsvox-terminal--mc-viewer (rows top bottom)
  "Keep the file rows between TOP and BOTTOM, excluding the viewer status and keys."
  (let* ((body (mapcar #'string-trim-right (emacsvox-terminal--list-slice rows (1+ top) (1- bottom))))
         (page (reverse (seq-drop-while #'string-blank-p (reverse body))))
         (empty (string-match-p (rx (+ blank) "0/0" (+ blank) "100%") (nth top rows))))
    (list :role 'viewer :body body :page (or page (list (if empty "Empty file" "Blank page")))
          :selection-id (list 'viewer (secure-hash 'sha256 (string-join body "\n"))))))

(defun emacsvox-terminal--mc-viewer-result (before after operation)
  "Report a page or a confirmed single line from BEFORE to AFTER for OPERATION."
  (let ((old (plist-get before :body)) (new (plist-get after :body)))
    (when (or (eq operation 'open) (not (equal old new)))
      (if (and old (memq operation '(up down)))
          (when-let* ((line (emacsvox-terminal--exposed-row old new operation)))
            (list :outcome 'results :results (list (list 'line 'file-viewer-line line))))
        (list :outcome 'results :results (list (list 'rows 'file-viewer-page (plist-get after :page))))))))

(defun emacsvox-terminal--mc-display (screen area evidence)
  "Identify Midnight Commander from the visible contents of AREA in SCREEN."
  (when-let* (((plist-get screen :alternate-screen))
              ((not (memq (caar (plist-get area :layout)) '(uncertain multiplexer))))
              (rows (plist-get screen :rows))
              (top (plist-get area :top)) (bottom (plist-get area :bottom))
              ((<= (+ top 7) bottom (length rows)))
              (header (nth top rows)) (footer (nth (1- bottom) rows))
              (cursor (plist-get screen :cursor-row))
              (view (cond ((emacsvox-terminal--mc-viewer-p header footer) 'viewer)
                          ((emacsvox-terminal--mc-file-screen-p
                            header footer (eq (plist-get (plist-get evidence :previous) :kind) 'mc))
                           'files))))
    (append (list :kind 'mc :exit-row (1- bottom) :exit-command "mc")
            (or (cond
                 ((eq view 'viewer)
                  (if (or (= cursor top) (= cursor (1- bottom)))
                      (emacsvox-terminal--mc-viewer rows top bottom)
                    (emacsvox-terminal--mc-dialogue screen top bottom)))
                 ((/= cursor (- bottom 2)) (emacsvox-terminal--mc-dialogue screen top bottom))
                 (t (when-let* ((starts (emacsvox-terminal--row-start-offsets (plist-get screen :text)))
                                ((<= bottom (length starts))))
                      (or (emacsvox-terminal--mc-menu screen top bottom starts)
                          (emacsvox-terminal--mc-panel screen top bottom starts)))))
                '(:incomplete t)))))

(defun emacsvox-terminal--mc-key (activity event action direction)
  "Classify EVENT, ACTION and DIRECTION for the visible control in ACTIVITY."
  (cond
   ((eq event 'f10) 'cancel)
   ;; Page keys share the direction of the arrows. Only these events
   ;; ask for a one-line scroll in the text viewer.
   ((and (eq (plist-get activity :role) 'viewer) (eq action 'submit)) 'down)
   ((and (eq (plist-get activity :role) 'viewer) (memq event '(up down 16 14))) direction)
   ((and (eq event 'insert) (eq (plist-get activity :role) 'panel)) 'mark)
   ((and (memq direction '(left right)) (not (string-empty-p (or (plist-get activity :field) ""))))
    direction)
   ((or direction (memq event '(tab 9 backtab home end prior next f1 f2 f3 f4 f5 f6 f7 f8 f9 escape 27 7))
        (eq action 'submit)) 'move)
   ((plist-get activity :field) 'edit)
   ((characterp event) 'move)))

(defun emacsvox-terminal--mc-result (before after operation)
  "Return a confirmed result for OPERATION from BEFORE to AFTER."
  (pcase (plist-get after :role)
    ('panel (emacsvox-terminal--mc-panel-result before after operation))
    ('viewer (emacsvox-terminal--mc-viewer-result before after operation))
    ('menu (emacsvox-terminal--mc-menu-result before after operation))
    ('dialogue (emacsvox-terminal--mc-dialogue-result before after operation))))

(defun emacsvox-terminal--mc-describe (activity _screen)
  "Describe the selected item in ACTIVITY for explicit review."
  (pcase (plist-get activity :role)
    ('panel (list :text (emacsvox-terminal--mc-file-description activity t t)))
    ('viewer (list :rows (plist-get activity :page)))
    ('menu (list :text (emacsvox-terminal--mc-menu-result nil activity 'review)))
    ('dialogue (list :text (emacsvox-terminal--mc-dialogue-result nil activity 'review)))))

(provide 'emacsvox-terminal-midnight-commander)
;;; emacsvox-terminal-midnight-commander.el ends here
