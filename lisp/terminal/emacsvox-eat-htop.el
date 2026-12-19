;;; emacsvox-eat-htop.el --- Follow the selected process in EAT  -*- lexical-binding: t; -*-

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

;; The process cursor is a rendered highlight. The terminal cursor is
;; hidden and the order and measurements can change on every refresh.
;; Read the displayed columns without querying processes on either host.

;;; Code:

(require 'emacsvox-eat-screen)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-eat--htop-columns (line)
  "Return the display columns of the process table headings in LINE.
Numbers align with the right of each heading. A sort marker may
occupy the space before the next heading."
  (when (string-match
         (rx string-start (* blank) (group "PID") (any " △▽+-")
             (*? nonl) (group "CPU%") (any " △▽+-")
             (*? nonl) (group "MEM%") (any " △▽+-")
             (*? nonl) (group "Command") (or blank string-end))
         line)
    (mapcar (lambda (end) (string-width (substring line 0 end)))
            (list (match-end 1) (match-end 2) (match-end 3) (match-beginning 4)))))

(defun emacsvox-eat--htop-number (line end)
  "Read a complete numeric field in LINE ending at display column END."
  (when-let* ((cut (emacsvox-eat--column-index line end))
              ((< cut (length line)))
              ((eq (aref line cut) ?\s))
              (prefix (substring line 0 cut))
              ((string-match (rx (or string-start blank)
                                 (group (+ digit) (? (any ".,") (+ digit))) string-end)
                             prefix)))
    (match-string 1 prefix)))

(defun emacsvox-eat--htop-command-index (line column tree)
  "Find the program in LINE at COLUMN, past any TREE connectors.
When the pane cuts through a branch there is no visible program yet."
  (when-let* ((start (emacsvox-eat--column-index line column)))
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

(defun emacsvox-eat--htop-process (line row columns tree)
  "Read a highlighted LINE at ROW using COLUMNS from its heading.
Keep the command position after any TREE connectors for review.
Retain only the first visible program name for automatic feedback."
  (when-let* ((pid (emacsvox-eat--htop-number line (nth 0 columns)))
              ((string-match-p (rx string-start (+ digit) string-end) pid))
              (cpu (emacsvox-eat--htop-number line (nth 1 columns)))
              (memory (emacsvox-eat--htop-number line (nth 2 columns)))
              (index (emacsvox-eat--htop-command-index line (nth 3 columns) tree))
              (command (substring line index))
              ((string-match (rx string-start (* blank) (group (+ (not blank)))) command))
              (word (match-string 1 command))
              (name (if (string-match (rx string-start (or "/" "./" "../")) word)
                        (when (string-match (rx (+ (not (any "/"))) string-end) word)
                          (match-string 0 word))
                      word)))
    (list :pid pid :cpu cpu :memory memory :name name :row row :command-index index
          :selection-id (list pid name))))

(defun emacsvox-eat--htop-highlight-p (runs start end)
  "Whether a single visible highlight covers START through END in RUNS."
  (let ((signature (emacsvox-eat--highlight-signature (caddar runs))))
    (when signature
      (while (and (< start end) runs
                  (<= (caar runs) start) (< start (cadar runs))
                  (equal signature (emacsvox-eat--highlight-signature (caddar runs))))
        (setq start (cadar runs) runs (cdr runs)))
      (>= start end))))

(defun emacsvox-eat--htop-selection (screen first bottom columns tree)
  "Find one highlighted process in SCREEN from FIRST up to BOTTOM.
Visit the ordered style runs once in list or TREE view. Reject ambiguous
selections even if only one of the rows has complete COLUMNS."
  (let ((starts (emacsvox-eat--row-start-offsets (plist-get screen :text)))
        (runs (plist-get screen :styles))
        found)
    (cl-loop for line in (nthcdr first (plist-get screen :rows))
             for row from first below bottom
             for start = (aref starts row)
             do (while (and runs (<= (cadar runs) start)) (setq runs (cdr runs)))
             when (and (string-match-p (rx string-start (* blank) digit) line)
                       (emacsvox-eat--htop-highlight-p runs start (+ start (length (string-trim-right line)))))
             do (when found (cl-return nil))
             (setq found (emacsvox-eat--htop-process line row columns tree))
             (unless found (cl-return nil))
             finally return found)))

(defun emacsvox-eat--htop-display (screen area _evidence)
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
               for columns = (emacsvox-eat--htop-columns line)
               when columns
               return (append (list :kind 'htop :exit-row bottom)
                              (or (emacsvox-eat--htop-selection screen (1+ row) bottom columns tree)
                                  '(:incomplete t)))))))

(defun emacsvox-eat--htop-key (_activity event _action direction)
  "Classify EVENT and DIRECTION while the process list has focus."
  (cond
   ((memq event '(?q f10 3)) 'cancel)
   ((or (memq direction '(up down)) (memq event '(home end prior next ?\M-j ?\M-k))
        (and (characterp event) (<= ?0 event ?9)))
    'move)))

(defun emacsvox-eat--htop-summary (process name)
  "Report NAME and the visible measurements of PROCESS."
  (format "%s, PID %s, CPU %s percent, memory %s percent"
          name (plist-get process :pid) (plist-get process :cpu) (plist-get process :memory)))

(defun emacsvox-eat--htop-result (before after operation)
  "Confirm the selected process AFTER OPERATION against BEFORE.
Following a PID across a sort or an update never counts as a move."
  (when (and (plist-get after :pid)
             (or (eq operation 'open)
                 (and (eq operation 'move)
                      (not (equal (plist-get before :pid) (plist-get after :pid))))))
    (emacsvox-eat--htop-summary after (plist-get after :name))))

(defun emacsvox-eat--htop-describe (activity screen)
  "Read the visible command in SCREEN on explicit review of ACTIVITY."
  (when-let* ((index (plist-get activity :command-index))
              (line (nth (plist-get activity :row) (plist-get screen :rows)))
              (command (string-trim (substring line index)))
              (name (plist-get activity :name)))
    (list :rows (list (emacsvox-eat--htop-summary activity command))
          :summary (unless (equal name command)
                     (concat (emacsvox-eat--htop-summary activity name)
                             ". Command details omitted while logging")))))

(provide 'emacsvox-eat-htop)
;;; emacsvox-eat-htop.el ends here
