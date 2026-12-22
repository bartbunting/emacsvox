;;; emacsvox-terminal-review-feedback.el --- Describe terminal rows and replies  -*- lexical-binding: t; -*-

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

;; Describe supplied rows, screen differences and command replies.
;; Keep the wording independent of live buffers, frozen views, keymaps
;; and delivery.  Callers choose when to interrupt a previous reading.

;;; Code:

(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-output)

(defun emacsvox-terminal--row-range-label (start end)
  "Return a human one-based row label for zero-based START through END."
  (if (= start end)
      (format "row %d" (1+ start))
    (format "rows %d through %d" (1+ start) (1+ end))))

(defun emacsvox-terminal-review--row-label (row)
  "Describe the position of a live, frozen or completion ROW."
  (let ((number (1+ (plist-get row :index)))
        (count (plist-get row :count)))
    (pcase (plist-get row :view)
      ('live (format "Current terminal row %d of %d" number count))
      ('completion (format "Completion row %d of %d" number count))
      (_ (concat
          (format "Terminal row %d of %d" number count)
          (when (plist-get row :cursor) ", captured cursor")
          (when-let* ((focus (plist-get row :focus)))
            (format ", likely focus, %s confidence"
                    (or (plist-get focus :confidence) 'unknown))))))))

(defun emacsvox-terminal-review--row-description (row &optional text-only)
  "Describe styled ROW, omitting its position for TEXT-ONLY movement."
  (let ((text (plist-get row :text))
        (label (unless text-only (emacsvox-terminal-review--row-label row))))
    (if (string-blank-p text)
        (if label (concat label " is blank")
          (propertize "Blank" 'emacsvox-aural-facts
                      (list :line-condition (if (string-empty-p text) 'empty 'whitespace-only))))
      (concat (when label (concat label ": ")) (emacsvox-terminal--speech-row text)))))

(defun emacsvox-terminal-review--styled-description (text index count first last)
  "Describe styled TEXT at zero-based INDEX of COUNT, on rows FIRST to LAST."
  (let* ((trimmed (string-trim text))
         (limit emacsvox-terminal--maximum-focus-characters))
    (concat (format "Selection-like styled region %d of %d, %s: "
                    (1+ index) count (emacsvox-terminal--row-range-label first last))
            (if (> (length trimmed) limit)
                (concat (substring trimmed 0 limit) "…")
              trimmed))))

(defun emacsvox-terminal--style-change-row-label (diff snapshot)
  "Return the retained row label for a style-only DIFF at SNAPSHOT."
  (when-let* ((change (plist-get diff :style-change))
              (text (plist-get snapshot :text))
              ((stringp text))
              (start (plist-get change :start))
              (new-end (plist-get change :new-end))
              ((integerp start))
              ((integerp new-end)))
    (let* ((starts (emacsvox-terminal--row-start-offsets text))
           (first (emacsvox-terminal--row-for-offset starts start))
           (last
            (emacsvox-terminal--row-for-offset
             starts (max start (1- new-end)))))
      (emacsvox-terminal--row-range-label first last))))

(defun emacsvox-terminal--last-change-description (diff snapshot)
  "Return an explicit-review description of retained DIFF at SNAPSHOT."
  (cond
   ((plist-get diff :alternate-screen-changed)
    (if (plist-get snapshot :alternate-screen)
        "The last terminal change entered an application screen"
      "The last terminal change returned to the main screen"))
   ((plist-get diff :generation-changed)
    "The last terminal change started a new display generation")
   ((plist-get diff :prompt-status-changed)
    (if-let* ((status
               (emacsvox-terminal--prompt-status-text
                (plist-get diff :new-prompt-status))))
        (format "The terminal prompt reports: %s" status)
      "The terminal prompt status is no longer available"))
   ((plist-get diff :text-changed)
    (let* ((change (plist-get diff :row-change))
           (start (or (plist-get change :start) 0))
           (rows (plist-get change :new-rows))
           (end (max start (+ start (length rows) -1)))
           (label (emacsvox-terminal--row-range-label start end))
           (content (emacsvox-terminal--bounded-review-output rows)))
      (cond
       (content
        (format "Last terminal text change, %s:\n%s" label content))
       (rows
        (format "The last terminal text change left %s blank" label))
       (t
        (format "The last terminal text change removed content at %s"
                label)))))
   ((plist-get diff :style-changed)
    (if-let* ((label
               (emacsvox-terminal--style-change-row-label diff snapshot)))
        (format "The last terminal change affected styling on %s" label)
      "The last terminal change affected terminal styling"))
   ((plist-get diff :cursor-moved)
    (let ((row (plist-get snapshot :cursor-row))
          (column (plist-get snapshot :cursor-column)))
      (if (and (integerp row) (integerp column))
          (format "The terminal cursor last moved to row %d, column %d"
                  (1+ row) (1+ column))
        "The last terminal change moved the cursor")))
   ((plist-get diff :size-changed)
    (if-let* ((size (plist-get snapshot :size)))
        (format "The terminal was resized to %d columns by %d rows"
                (car size) (cdr size))
      "The terminal size changed"))
   ((or (plist-get diff :title-changed) (plist-get diff :cwd-changed))
    (cond
     ((and (plist-get diff :title-changed) (plist-get diff :cwd-changed))
      "The terminal title and working directory changed")
     ((plist-get diff :title-changed) "The terminal title changed")
     (t "The terminal working directory changed")))
   ((plist-get diff :cursor-type-changed)
    "The terminal cursor style changed")
   (t "No classified terminal screen change is retained")))

(defconst emacsvox-terminal-review--gap "Some output was missed"
  "Mark a break between observed lines of a command result.")

(defun emacsvox-terminal-review--result-description (result &optional heading text)
  "Qualify HEADING or TEXT with the limits of RESULT.  Omit exit status."
  (let ((rows (plist-get result :rows)))
    (string-join
     (delq nil
           (list heading
                 (when (plist-get result :truncated) "Earlier output omitted")
                 ;; A short reading may end before the gap.  In the browser
                 ;; announce it when landing on the first surviving row.
                 (when (and (memq nil rows) (or (car rows) (cdr rows))
                            (not (and text (string-search emacsvox-terminal-review--gap text))))
                   "Incomplete output")
                 (when (plist-get result :running) "No final prompt detected yet")
                 text))
     ". ")))

(defun emacsvox-terminal-review--result-lines (result)
  "Return review lines for RESULT, marking each gap in place."
  (if-let* ((rows (plist-get result :rows)))
      (mapcar (lambda (row) (or row emacsvox-terminal-review--gap)) rows)
    (list (if (plist-get result :running) "No complete lines yet" "No command output"))))

(provide 'emacsvox-terminal-review-feedback)
;;; emacsvox-terminal-review-feedback.el ends here
