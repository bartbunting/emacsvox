;;; emacsvox-terminal-process-viewer.el --- Read top and htop process tables  -*- lexical-binding: t; -*-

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

;; htop highlights one process. In top, scrolling changes the first
;; visible process. Both tables can reorder on a timer. Read their
;; displayed columns without querying processes on either host.

;;; Code:

(require 'emacsvox-terminal-snapshot)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--process-columns (line headings)
  "Locate process columns in LINE using the four groups in HEADINGS.
PID, CPU and memory align right. The command starts at its heading."
  (when (string-match headings line)
    (mapcar (lambda (end) (and end (string-width (substring line 0 end))))
            (list (match-end 1) (match-end 2) (match-end 3) (match-beginning 4)))))

(defun emacsvox-terminal--process-number (line end)
  "Read a complete numeric field in LINE ending at display column END."
  (when-let* ((cut (emacsvox-terminal--column-index line end))
              ((< cut (length line)))
              ((eq (aref line cut) ?\s))
              (prefix (substring line 0 cut))
              ((string-match (rx (or string-start blank)
                                 (group (+ digit) (? (any ".,") (+ digit))) string-end)
                             prefix)))
    (match-string 1 prefix)))

(defun emacsvox-terminal--process-command-index (line column tree)
  "Find the program in LINE at COLUMN, past any TREE connectors.
When the pane cuts through a branch there is no visible program yet."
  (when-let* ((start (emacsvox-terminal--column-index line column)))
    (if (not tree) start
      (let ((field (substring line start)))
        (cond
         ((string-match (rx string-start (* (any " │|"))
                            (or (seq (any "├└┌") (any "─+"))
                                (seq "`" (any "-+")))
                            (+ blank))
                        field)
          (+ start (match-end 0)))
         ((string-match-p (rx string-start (* blank) (any "│|├└┌`")) field) nil)
         (t start))))))

(defun emacsvox-terminal--process-name (line index)
  "Read just the program name from the command at INDEX in LINE."
  (when (string-match (rx (+ (not blank))) line index)
    (let ((word (match-string 0 line)))
      (if (string-match (rx string-start (or "/" "./" "../")) word)
          (when (string-match (rx (+ (not (any "/"))) string-end) word)
            (match-string 0 word))
        word))))

(defun emacsvox-terminal--process-row (line row columns &optional tree label)
  "Read a process LINE at ROW using COLUMNS from its heading.
Require each field whose heading is visible.  Keep the command
position after any TREE connectors for review.  LABEL identifies
the first field when neither the command nor the PID is visible."
  (pcase-let* ((`(,pid-end ,cpu-end ,memory-end ,command) columns)
               (pid (and pid-end (emacsvox-terminal--process-number line pid-end)))
               (cpu (and cpu-end (emacsvox-terminal--process-number line cpu-end)))
               (memory (and memory-end (emacsvox-terminal--process-number line memory-end)))
               (index (and command (emacsvox-terminal--process-command-index line command tree)))
               (name (if index (emacsvox-terminal--process-name line index) label)))
    (when (and (or name pid cpu memory)
               (or (not pid-end) (and pid (string-match-p (rx string-start (+ digit) string-end) pid)))
               (or (not cpu-end) cpu)
               (or (not memory-end) memory)
               (or (not command) name))
      (list :pid pid :cpu cpu :memory memory :name name :row row :command-index index
            ;; A resize can clip the command without changing the process.
            :selection-id (if pid (cons 'pid pid) (cons 'field name))))))

(defun emacsvox-terminal--process-summary (process name)
  "Report NAME and the visible measurements of PROCESS."
  (let ((pid (plist-get process :pid))
        (cpu (plist-get process :cpu))
        (memory (plist-get process :memory)))
    (string-join (delq nil (list name (and pid (concat "PID " pid))
                                 (and cpu (concat "CPU " cpu " percent"))
                                 (and memory (concat "memory " memory " percent"))))
                 ", ")))

(defun emacsvox-terminal--process-describe (activity screen)
  "Read the visible command or empty list in SCREEN on review of ACTIVITY."
  (when-let* ((text (or (plist-get activity :no-command)
                        (and (plist-get activity :empty) (plist-get activity :counts))
                        (when-let* ((row (plist-get activity :row))
                                    (line (nth row (plist-get screen :rows))))
                          (if-let* ((index (plist-get activity :command-index)))
                              (emacsvox-terminal--process-summary activity (string-trim (substring line index)))
                            (string-trim line))))))
    (list :rows (list text))))

(defconst emacsvox-terminal--htop-headings
  (rx string-start (* blank) (group "PID") (any " △▽+-")
      (*? nonl) (group "CPU%") (any " △▽+-")
      (*? nonl) (group "MEM%") (any " △▽+-")
      (*? nonl) (group "Command") (or blank string-end))
  "Process headings with room for an optional htop sort marker.")

(defun emacsvox-terminal--htop-selection (screen first bottom columns tree)
  "Find one highlighted process in SCREEN from FIRST up to BOTTOM.
Visit the ordered style runs once in list or TREE view. Reject ambiguous
selections even if only one of the rows has complete COLUMNS."
  (let ((starts (emacsvox-terminal--row-start-offsets (plist-get screen :text)))
        (runs (plist-get screen :styles))
        found)
    (cl-loop for line in (nthcdr first (plist-get screen :rows))
             for row from first below bottom
             for start = (aref starts row)
             do (while (and runs (<= (cadar runs) start)) (setq runs (cdr runs)))
             when (and (string-match-p (rx string-start (* blank) digit) line)
                       (emacsvox-terminal--range-highlight runs start (+ start (length (string-trim-right line)))))
             do (when found (cl-return nil))
             (setq found (emacsvox-terminal--process-row line row columns tree))
             (unless found (cl-return nil))
             finally return found)))

(defun emacsvox-terminal--htop-display (screen area _evidence)
  "Identify the htop table and current process in AREA of SCREEN."
  (when-let* (((plist-get screen :alternate-screen))
              ((eq (plist-get screen :cursor-type) :invisible))
              ((not (memq (caar (plist-get area :layout)) '(uncertain multiplexer))))
              (rows (plist-get screen :rows))
              (top (plist-get area :top))
              (bottom (1- (plist-get area :bottom)))
              (footer (nth bottom rows))
              ((string-match-p (rx string-start "F1Help" (* blank) "F2Setup" (* blank)
                                   "F3Search" (* blank) "F4Filter")
                               footer)))
    (let ((case-fold-search nil)
          (tree (string-match-p "F5List" footer)))
      (cl-loop for line in (nthcdr top rows) for row from top below (1- bottom)
               for columns = (emacsvox-terminal--process-columns line emacsvox-terminal--htop-headings)
               when columns
               return (append (list :kind 'htop :exit-row bottom)
                              (or (emacsvox-terminal--htop-selection screen (1+ row) bottom columns tree)
                                  '(:incomplete t)))))))

(defun emacsvox-terminal--htop-key (_activity event _action direction)
  "Classify EVENT and DIRECTION while the process list has focus."
  (cond
   ((memq event '(?q f10 3)) 'cancel)
   ((or (memq direction '(up down)) (memq event '(home end prior next ?\M-j ?\M-k))
        (and (characterp event) (<= ?0 event ?9)))
    'move)))

(defun emacsvox-terminal--htop-result (before after operation)
  "Confirm the selected process AFTER OPERATION against BEFORE.
Following a PID across a sort or an update never counts as a move."
  (when (and (plist-get after :pid)
             (or (eq operation 'open)
                 (and (eq operation 'move)
                      (not (equal (plist-get before :pid) (plist-get after :pid))))))
    (emacsvox-terminal--process-summary after (plist-get after :name))))

(defconst emacsvox-terminal--top-headings
  (rx string-start (* blank) (group "PID") blank
      (*? nonl) (group "%CPU") blank
      (*? nonl) (group "%MEM") blank
      (*? nonl) (group "COMMAND") (or blank string-end))
  "Process headings in the usual English procps top display.")

(defconst emacsvox-terminal--top-column-names
  '(("PID" . "PID") ("USER" . "User") ("PR" . "Priority") ("NI" . "Nice")
    ("VIRT" . "Virtual memory") ("RES" . "Resident memory") ("SHR" . "Shared memory")
    ("S" . "State") ("%CPU" . "CPU percent") ("%MEM" . "Memory percent")
    ("TIME+" . "CPU time") ("COMMAND" . "Command"))
  "Default column order in top and the spoken name of each column.")

(defun emacsvox-terminal--top-columns (line)
  "Locate the process fields in LINE, allowing a slice of the usual table.
Right can hide PID at the same time as the pane width hides COMMAND."
  (or (emacsvox-terminal--process-columns line emacsvox-terminal--top-headings)
      (let ((titles (split-string line)))
        (when (and (or (cdr titles) (equal titles '("COMMAND")))
                   (cl-loop with names = (mapcar #'car emacsvox-terminal--top-column-names)
                            for title in titles for rest = (member title names)
                            always (prog1 rest (setq names (cdr rest)))))
          (list (and (string-match "PID" line) (match-end 0))
                (and (string-match "%CPU" line) (match-end 0))
                (and (string-match "%MEM" line) (match-end 0))
                (string-search "COMMAND" line))))))

(defun emacsvox-terminal--top-row (line row columns heading)
  "Identify the process in LINE at ROW under HEADING with COLUMNS.
Without a command, each heading needs one value.  The last number
can end at the pane edge without its usual trailing space."
  (if (nth 3 columns)
      (emacsvox-terminal--process-row line row columns)
    (let ((titles (split-string heading)) (values (split-string line)))
      (when (= (length titles) (length values))
        (emacsvox-terminal--process-row
         (concat line " ") row columns nil
         (unless (member (car titles) '("PID" "%CPU" "%MEM"))
           (concat (cdr (assoc (car titles) emacsvox-terminal--top-column-names))
                   " " (car values))))))))

(defun emacsvox-terminal--top-counts (line)
  "Read the total and running counts from a top summary LINE."
  (when (and line
             (string-match (rx string-start (group (or "Tasks" "Threads")) ":"
                               (+ blank) (group (+ digit)) " total,"
                               (+ blank) (group (+ digit)) " running" (or "," string-end))
                           line))
    (let ((total (match-string 2 line))
          (unit (downcase (match-string 1 line))))
      (list :counts (format "Top, %s %s, %s running" total
                            (if (equal total "1") (substring unit 0 -1) unit)
                            (match-string 3 line))
            :empty (equal total "0")))))

(defun emacsvox-terminal--top-display (screen area _evidence)
  "Find the first visible process in the top display in AREA of SCREEN.
Interactive top normally draws on the main grid. Require its hidden
cursor and summary at the top of the area to exclude batch output."
  (let ((case-fold-search nil))
    (when-let* (((eq (plist-get screen :cursor-type) :invisible))
                ((not (memq (caar (plist-get area :layout)) '(uncertain multiplexer))))
                (top (plist-get area :top))
                (bottom (plist-get area :bottom))
                (rows (nthcdr top (plist-get screen :rows)))
                ((string-match-p (rx string-start "top - " (= 2 digit) ":" (= 2 digit) ":" (= 2 digit))
                                 (car rows)))
                (counts (emacsvox-terminal--top-counts (cadr rows))))
      (cl-loop for (line first) on (cddr rows) for row from (+ top 3) below bottom
               for columns = (emacsvox-terminal--top-columns line)
               when columns
               return (append (list :kind 'top :exit-row (1- bottom)
                                    :first-column (car (split-string line))) counts
                              (cond
                               ((plist-get counts :empty) '(:selection-id empty))
                               ((and first (emacsvox-terminal--top-row first row columns line)))
                               ;; With only COMMAND left, Right scrolls its text.
                               ((and (eq (nth 3 columns) 0) first (string-blank-p first))
                                '(:selection-id blank :no-command "No command text visible"))
                               (t '(:incomplete t))))))))

(defun emacsvox-terminal--top-key (_activity event _action direction)
  "Identify scrolling or quitting top from EVENT and DIRECTION."
  (cond
   ((memq event '(?q 3)) 'cancel)
   ((or (memq direction '(up down left right)) (memq event '(home end prior next))) 'move)))

(defun emacsvox-terminal--top-result (before after operation)
  "Compare BEFORE and AFTER a scroll or open OPERATION in top.
Sorting during a scroll can put the same PID first again. The reader
receives a fresh display for the key and stays quiet on idle refreshes."
  (when (memq operation '(open move))
    (cond
     ((and (eq operation 'move)
           (not (equal (plist-get before :first-column) (plist-get after :first-column))))
      (concat "First column, " (cdr (assoc (plist-get after :first-column) emacsvox-terminal--top-column-names))))
     ((plist-get after :empty) (plist-get after :counts))
     ((plist-get after :no-command))
     ((plist-get after :row)
      (concat (when (eq operation 'open) (concat (plist-get after :counts) ". "))
              (emacsvox-terminal--process-summary after (plist-get after :name)))))))

(provide 'emacsvox-terminal-process-viewer)
;;; emacsvox-terminal-process-viewer.el ends here
