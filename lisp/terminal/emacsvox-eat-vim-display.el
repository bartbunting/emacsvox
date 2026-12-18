;;; emacsvox-eat-vim-display.el --- Read visible Vim windows and status  -*- lexical-binding: t; -*-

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

;; Identify the active window, editor mode, prompt and selection in a
;; redacted display.  Explicit review uses the same bounds as movement.

;;; Code:

(require 'emacsvox-eat-focus)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-eat--vim-ruler
  "\\([0-9]+\\),\\([0-9]+\\)\\(?:-\\([0-9]+\\)\\)?[ \t]+\\(?:Top\\|Bot\\|All\\|[0-9]+%\\)[ \t]*\\'")
(defconst emacsvox-eat--vim-modes
  '(("INSERT" . "Insert") ("REPLACE" . "Replace") ("VREPLACE" . "Virtual Replace")
    ("VISUAL" . "Visual") ("VISUAL LINE" . "Visual line") ("VISUAL BLOCK" . "Visual block")
    ("SELECT" . "Select") ("SELECT LINE" . "Select line") ("SELECT BLOCK" . "Select block")))

(defun emacsvox-eat--vim-status-index (screen)
  "Locate Vim's command row inside the active terminal area."
  (let* ((rows (plist-get screen :rows))
         (bottom (1- (plist-get (emacsvox-eat--application-area screen) :bottom)))
         (line (nth bottom rows)) (previous (and (> bottom 0) (nth (1- bottom) rows))))
    (cond
     ;; Retain the Vim-specific fallback for custom status rows.
     ((and line previous (= bottom (1- (cdr (plist-get screen :size))))
             (or (string-match-p "\\`\\[[^]\n]+\\] +[0-9]+:" line)
                 (and (string-match-p emacsvox-eat--vim-ruler previous)
                      (not (string-match-p emacsvox-eat--vim-ruler line))
                      (let ((offset (- (length (plist-get screen :text)) (length line))))
                        (cl-some (lambda (run)
                                   (and (<= (car run) offset) (>= (cadr run) (+ offset (length line)))
                                        (emacsvox-eat--highlight-signature (caddr run))))
                                 (plist-get screen :styles))))))
      (1- bottom))
     (t bottom))))

(defun emacsvox-eat--vim-buffer-list (rows end)
  "Read the visible Vim buffer list immediately above the prompt at END in ROWS."
  (let ((above (reverse (seq-take rows end))) entries)
    (while (and above
                (string-match
                 (rx string-start (* blank) (group (+ digit)) (+ blank)
                     (group (* (any ?- "u%#ah=+xRF? "))) "\"" (group (* nonl)) "\""
                     (+ blank) "line" (+ blank) (group (+ digit)) (* blank) string-end)
                 (car above)))
      (let* ((line (pop above)) (number (match-string 1 line)) (flags (match-string 2 line))
             (name (match-string 3 line)) (position (match-string 4 line)))
        (push (concat "Buffer " number ", " name
                      (when (string-search "%" flags) ", current")
                      (when (string-search "#" flags) ", alternate")
                      (when (string-search "+" flags) ", modified")
                      (unless (equal position "0") (concat ", line " position)))
              entries)))
    (when (and entries
               (or (null above)
                   (string-match-p (rx string-start ":" (or "ls" "buffers" "files")
                                       (or string-end "!" blank)) (string-trim (car above)))))
      (string-replace "\n" ". " (emacsvox-eat--bounded-output entries)))))

(defun emacsvox-eat--vim-table-result (rows end)
  "Read visible marks or registers under their table heading before END in ROWS."
  (let* ((above (seq-take rows end))
         (marks (rx string-start (* blank) "mark" (+ blank) "line" (+ blank) "col" (+ blank) "file/text" (* blank) string-end))
         (regs (rx string-start (* blank) "Type" (+ blank) "Name" (+ blank) "Content" (* blank) string-end))
         (heading (cl-position-if (lambda (s) (or (string-match-p marks s) (string-match-p regs s)))
                                  above :from-end t)))
    (when heading
      (let ((mark-table (string-match-p marks (nth heading above))) entries)
        (dolist (s (nthcdr (1+ heading) above))
          (cond
           ((and mark-table
                 (string-match (rx string-start (* blank) (group (not blank)) (+ blank) (group (+ digit))
                                   (+ blank) (group (+ digit)) (+ blank) (group (* nonl))) s))
            (push (format "Mark %s, line %s, column %s, %s" (match-string 1 s) (match-string 2 s)
                          (match-string 3 s) (string-trim-right (match-string 4 s))) entries))
           ((and (not mark-table)
                 (string-match (rx string-start (* blank) (any "clb") (+ blank) "\"" (group (not blank))
                                   (+ blank) (group (* nonl))) s))
            (push (format "Register %s, %s" (match-string 1 s) (string-trim-right (match-string 2 s))) entries))))
        (when entries (string-replace "\n" ". " (emacsvox-eat--bounded-output (nreverse entries))))))))

(defun emacsvox-eat--vim-confirmation (screen row ruler question)
  "Describe QUESTION and its visible substitution match above ROW on SCREEN."
  (let* ((hits (cl-remove-if-not
                (lambda (region)
                  (and (< (plist-get region :row-start) row)
                       (or (not ruler) (= (plist-get region :column-start) (1- (cdr ruler))))))
                (emacsvox-eat--highlight-regions screen)))
         (hit (and (length= hits 1) (car hits)))
         (point (when hit
                  (let ((view (copy-sequence screen)))
                    (setq view (plist-put view :cursor-row (plist-get hit :row-start))
                          view (plist-put view :cursor-column (plist-get hit :column-start)))
                    (emacsvox-eat--vim-point view)))))
    (string-join
     (delq nil (list (when ruler (format "Line %d, column %d" (car ruler) (cdr ruler)))
                     (when point (emacsvox-eat--vim-row-text (plist-get point :line)))
                     question))
     ". ")))

(defun emacsvox-eat--vim-swap-prompt (rows row)
  "Read the available choices in a Vim swap question ending on ROW of ROWS."
  (let ((text (mapconcat #'identity (seq-subseq rows (max 0 (- row 6)) (1+ row)) "")))
    (when (string-match (rx (group (any "[(") "O" (any "])") "pen Read-Only, " (* nonl)
                                    (any "[(") "A" (any "])") "bort:") (* blank) string-end) text)
      (let ((choices (match-string 1 text)))
        (concat "Swap file already exists. "
                (string-join
                 (cl-loop for (key . label) in '(("O" . "O open read-only") ("E" . "E edit anyway")
                                                 ("R" . "R recover") ("D" . "D delete it")
                                                 ("Q" . "Q quit") ("A" . "A abort"))
                          when (or (string-search (concat "(" key ")") choices)
                                   (string-search (concat "[" key "]") choices))
                          collect label) ", "))))))

(defun emacsvox-eat--vim-recovery-choices (lines width pager)
  "Describe visible swap files in LINES of WIDTH columns, bottom row first.
A PAGER needs evidence of a swap listing because other Vim lists also page."
  (let (choices details listing continuation)
    (while lines
      (let ((line (string-trim-right (concat (pop lines) continuation))))
        (setq continuation nil)
        (cond
         ((string-match (rx string-start (group (+ digit)) ".    " (group (+ nonl))) line)
          (push (string-join (cons (concat (match-string 1 line) ", " (match-string 2 line))
                                   details) ", ") choices)
          (setq details nil))
         ((string-match (rx string-start (+ blank) (optional "owned by:" (* nonl) blank)
                            "dated:" (+ blank) (group (+ nonl))) line)
          (setq listing t)
          (push (concat "dated " (match-string 1 line)) details))
         ((string-match (rx string-start (+ blank) "modified: " (group (or "YES" "no")) string-end) line)
          (push (if (equal (match-string 1 line) "YES") "modified" "unmodified") details))
         ((string-match (rx string-start (+ blank) "process ID: " (group (+ digit)) " (STILL RUNNING)") line)
          (push (format "process %s still running" (match-string 1 line)) details))
         ((string-match-p (rx string-start (+ blank) "[" (+ nonl) "]" string-end) line)
          (push (string-trim line) details))
         ((equal line "Swap files found:") (setq listing t lines nil))
         ((or (string-empty-p line)
              (string-match-p (rx string-start (+ blank)
                                  (or "owned by:" "file name:" "user name:" "host name:" "process ID:"
                                      "Using specified name:"
                                      "In current directory:" "In directory " "-- none --")) line)))
         ;; A filename or date may continue at the left margin. Recognise
         ;; field labels first, even when the preceding row was exactly full.
         ((and lines (= width (string-width (car lines)))) (setq continuation line))
         (t (setq lines nil)))))
    (when (or (not pager) (and listing choices))
      (string-join
       (delq nil
             (list (if pager "Swap files. Press Space for the next page."
                     "Enter the swap file number, or 0 to quit, then press Enter.")
                   (when choices
                     (string-replace "\n" ". " (emacsvox-eat--bounded-output choices)))))
       " "))))

(defun emacsvox-eat--vim-recovery-prompt (rows row width &optional pager)
  "Read a swap-file selector or its PAGER at ROW in a WIDTH-column display."
  (let* ((question "Enter number of swap file to use (0 to quit):")
         (above (reverse (seq-take rows (1+ row))))
         (prompt (string-trim-right (pop above) "[0-9 \t]+")))
    ;; The menu can resize EAT after Vim wraps the question. Use the
    ;; displayed break and ignore any number already entered at the prompt.
    (while (and (not pager) above (not (string-empty-p (car above)))
                (not (equal prompt question)) (string-suffix-p prompt question))
      (setq width (string-width (car above))
            prompt (string-trim-right (concat (pop above) prompt) "[0-9 \t]+")))
    (when (or pager (equal prompt question))
      (emacsvox-eat--vim-recovery-choices above width pager))))

(defun emacsvox-eat--vim-wrapped-line (screen row prefix)
  "Read a line ending on ROW of SCREEN whose first row matches PREFIX.
Join only adjacent rows that filled the available width.  At a vertical
border the pane projection can have trimmed a single trailing space."
  (let* ((rows (plist-get screen :rows))
         (width (car (plist-get screen :size)))
         (top (plist-get (emacsvox-eat--application-area screen) :top))
         (line (and (>= row top) (nth row rows)))
         (parts (list line)))
    (while (and line (not (string-match-p prefix line)) (> row top))
      (setq row (1- row) line (nth row rows))
      (when line
        (let ((gap (- width (string-width line))))
          (cond ((zerop gap) (push line parts))
                ((and (= gap 1) (plist-get screen :layout)) (push (concat line " ") parts))
                (t (setq line nil))))))
    (when (and line (string-match-p prefix line))
      (cons row (string-trim-right (apply #'concat parts))))))

(defun emacsvox-eat--vim-continue (screen)
  "Return the starting row and full Vim continuation question at the cursor."
  (when-let* ((row (plist-get screen :cursor-row))
              (line (nth row (plist-get screen :rows)))
              (tail (string-trim-right line))
              ((not (string-empty-p tail)))
              ((or (string-suffix-p tail "Press ENTER or type command to continue")
                   (string-suffix-p tail "Press ENTER to continue")))
              (width (car (plist-get screen :size)))
              ;; A cursor at the right margin can remain on the last cell.
              ((>= (plist-get screen :cursor-column)
                   (min (1- width) (string-width tail))))
              (prompt (emacsvox-eat--vim-wrapped-line screen row (rx string-start "Press ENTER")))
              ((member (cdr prompt) '("Press ENTER or type command to continue"
                                      "Press ENTER to continue"))))
    prompt))

(defun emacsvox-eat--vim-blocking-prompt (screen)
  "Read a Vim startup or continuation prompt at the cursor on SCREEN.
After the profile menu resizes EAT, the prompt can sit above the last row."
  (let* ((rows (plist-get screen :rows)) (row (plist-get screen :cursor-row))
         (line (and row (nth row rows)))
         (end (and line (string-trim-right line)))
         (width (car (plist-get screen :size))))
    (when (and end (>= (plist-get screen :cursor-column) (string-width end)))
      (cond
       ((string-prefix-p "-- More --" end)
        (or (emacsvox-eat--vim-recovery-prompt rows row width t)
            (let ((top (plist-get (emacsvox-eat--application-area screen) :top)))
              (when (and (> row (1+ top))
                         (equal (string-trim-right (nth top rows)) "E325: ATTENTION")
                         (string-prefix-p "Found a swap file" (nth (1+ top) rows)))
                "Swap file already exists. Press Space for the next page."))
            end))
       ((string-match-p (rx (or string-start ":") (* blank) (* digit) string-end) end)
        (or (and (string-suffix-p ":" end) (emacsvox-eat--vim-swap-prompt rows row))
            (emacsvox-eat--vim-recovery-prompt rows row width)))))))

(defun emacsvox-eat--vim-read-ruler (line)
  "Return the file line and display column at the end of LINE, leaving match data."
  (when (and line (string-match emacsvox-eat--vim-ruler line))
    (cons (string-to-number (match-string 1 line))
          (string-to-number (or (match-string 3 line) (match-string 2 line))))))

(defun emacsvox-eat--vim-ruler-position-p (line start width)
  "Check that the ruler at START in LINE occupies Vim's right margin.
Vim normally reserves 18 columns.  The last cell can be empty or
padded by a multiplexer.  A short numeric example in a list is not
enough to start the reader."
  (and (<= (- width 19) (string-width (substring line 0 start)) (- width 16))
       (<= (- width 2) (string-width (string-trim-right line)) width)))

(defun emacsvox-eat--vim-window-ruler (screen command-row &optional discovering)
  "Read the ruler in the first styled status line below the cursor on SCREEN.
Use only the cursor's pane and stop before COMMAND-ROW.  When DISCOVERING
an editor, also check the ruler's position in this pane."
  (let ((cursor (plist-get screen :cursor-row))
        (rows (plist-get screen :rows)) pane starts)
    (when (and cursor (< cursor command-row))
      (cl-loop for row from (1+ cursor) below command-row
               for line in (nthcdr (1+ cursor) rows)
               ;; A vertical split can have more than one ruler on a row.
               when (string-match-p "[0-9],[0-9]" line)
               thereis
               (progn
                 (unless pane
                   (setq pane (or (emacsvox-eat--vim-window screen)
                                  (cons 0 (car (plist-get screen :size))))))
                 (let ((part (truncate-string-to-width line (cdr pane) (car pane))))
                   (when-let* ((ruler (emacsvox-eat--vim-read-ruler part)))
                     (let ((index (match-beginning 0)))
                       (unless starts (setq starts (emacsvox-eat--row-start-offsets (plist-get screen :text))))
                       (let ((offset (+ (aref starts row) (length (truncate-string-to-width line (car pane))) index)))
                         (when (and (or (not discovering)
                                        (emacsvox-eat--vim-ruler-position-p part index (- (cdr pane) (car pane))))
                                    (cl-some (lambda (run)
                                               (and (<= (car run) offset) (< offset (cadr run))
                                                    (emacsvox-eat--highlight-signature (caddr run))))
                                             (plist-get screen :styles)))
                           ruler))))))))))

(defun emacsvox-eat--vim-status (screen)
  "Return visible mode, prompt, command result and ruler facts on SCREEN."
  (let* ((rows (plist-get screen :rows))
         (row (emacsvox-eat--vim-status-index screen))
         (line (or (nth row rows) ""))
         (case-fold-search nil)
         (ruler (if-let* ((position (emacsvox-eat--vim-read-ruler line)))
                    (prog1 position (setq line (substring line 0 (match-beginning 0))))
                  (emacsvox-eat--vim-window-ruler screen row)))
         (text (string-trim-right line))
         (at-command (= (or (plist-get screen :cursor-row) -1) row))
         (completion (when (string-match (rx string-start "-- "
                                             (or "Keyword completion (^N^P)" "File name completion (^F^N^P)")
                                             (+ blank) (group (+ nonl))) text)
                       (match-string 1 text)))
         (mode (cond (completion "Insert")
                     ((string-match "\\`-- \\([A-Z ]+\\) --" text)
                      (cdr (assoc (match-string 1 text) emacsvox-eat--vim-modes)))))
         (can-block (or at-command (not (or mode ruler))))
         (continue (and can-block (emacsvox-eat--vim-continue screen)))
         (blocking (or (cdr continue) (and can-block (emacsvox-eat--vim-blocking-prompt screen))))
         (prompt (and at-command (string-match-p "\\`[:/?]" text) (aref text 0)))
         (confirmation
          (when (and at-command (string-match (rx string-start "replace with " (group (* nonl))
                                                   " (y/n/a/q/l/" (* nonl) ")?") text))
            (let ((replacement (match-string 1 text)))
              (emacsvox-eat--vim-confirmation
               screen row ruler
               (concat (if (string-empty-p replacement) "Replace with empty text"
                         (concat "Replace with " replacement))
                       "? y yes, n no, a all, q quit, l last, Control E or Y to scroll")))))
         (message
          (cond
           (confirmation confirmation)
           ((string-match-p (rx string-start (+ digit) blank
                                (or "match" "matches" "substitution" "substitutions")
                                " on " (+ digit) " line" (optional "s") string-end) text) text)
           ((or continue (string-match-p "\\`\\(?:Press ENTER\\|-- More --\\)" text))
            (let ((end (or (car continue) row)))
              (if-let* ((result (or (cdr (emacsvox-eat--vim-wrapped-line
                                          screen (1- end) (rx string-start (any "EW") (+ digit) ":")))
                                    (emacsvox-eat--vim-buffer-list rows end)
                                    (emacsvox-eat--vim-table-result rows end))))
                  (concat result ". " (or (cdr continue) text)) (or blocking text))))
           ((string-match-p "\\`\\(?:[EW][0-9]+:\\|search hit \\|Pattern not found\\)" text) text)
           (blocking)
           ((and (string-prefix-p "\"" text)
                 (string-match-p "\\b\\(?:written\\|appended\\)\\'" text)) text))))
    (list :mode mode :completion completion :prompt prompt :message message :ruler ruler :text text
          :blocking blocking :continue-row (car continue)
          :recording (when (string-match (rx (or string-start blank) "recording @" (group alnum)
                                             (* blank) string-end) text) (match-string 1 text))
          :file-completion (and completion (string-prefix-p "-- File name completion" text))
          :pager (or (consp continue) (string-match-p (rx string-start (or "Press ENTER" "-- More --")) text))
          :confirmation confirmation
          :command (and (string-prefix-p ":" text) text)
          :pending-yank (string-match-p (rx (or string-start blank) (* digit) "y" (* digit) string-end) text)
          :search (when (string-match "\\`[/?]\\(.+\\)" text) (match-string 1 text)))))

(defun emacsvox-eat--vim-entry-prompt (screen)
  "Read a pending question on SCREEN when selecting the Vim profile."
  (when screen
    (let ((state (emacsvox-eat--vim-status screen)))
      (when (or (plist-get state :blocking) (plist-get state :pager) (plist-get state :confirmation))
        (plist-get state :message)))))

(defun emacsvox-eat--vim-display-p (screen)
  "Recognise a new Vim display in the active application area of SCREEN.
Starting a reader requires stronger evidence than following an existing
one.  A mode label or a line of example text can appear in any document."
  (let* ((case-fold-search nil)
         (area (emacsvox-eat--application-area screen))
         (bottom (1- (plist-get area :bottom)))
         (cursor (plist-get screen :cursor-row))
         (width (car (plist-get screen :size)))
         (line (nth bottom (plist-get screen :rows))))
    (and cursor line (<= (plist-get area :top) cursor bottom)
         (emacsvox-eat--visible-cursor-p screen)
         (or (and (< cursor bottom)
                  (or (and (emacsvox-eat--vim-read-ruler line)
                           (emacsvox-eat--vim-ruler-position-p line (match-beginning 0) width))
                      ;; With split editor windows the active ruler is in
                      ;; the highlighted status line above the command row.
                      (and (plist-get screen :styles)
                           (string-match-p "[0-9],[0-9]" (plist-get screen :text))
                           (emacsvox-eat--vim-window-ruler screen bottom t))))
             ;; A swap question can precede the first file redraw.
             (when-let* ((prompt (emacsvox-eat--vim-blocking-prompt screen)))
               (not (string-prefix-p "-- More --" prompt)))))))

(defun emacsvox-eat--vim-visible-p (screen)
  "Whether SCREEN shows fresh Vim evidence in the new terminal window."
  (let ((status (emacsvox-eat--vim-status screen)))
    (or (plist-get status :ruler) (plist-get status :mode)
        (plist-get status :confirmation)
        (and (plist-get status :blocking) (not (plist-get status :continue-row))
             (not (string-prefix-p "-- More --" (plist-get status :blocking)))))))

(defun emacsvox-eat--vim-window (screen)
  "Return the pane around the cursor when adjacent rows show matching dividers."
  (let* ((rows (plist-get screen :rows)) (row (plist-get screen :cursor-row))
         (column (plist-get screen :cursor-column)) (line (and row (nth row rows))))
    (when (and column line (string-match-p "[|│┃]" line))
      (let* ((text (plist-get screen :text)) (starts (emacsvox-eat--row-start-offsets text))
             (first (max 0 (1- row))) (last (min (1+ row) (1- (length starts))))
             (lower (aref starts first)) (limit (+ (aref starts last) (length (nth last rows))))
             current neighbours left right)
        ;; Walk the ordered runs once.  Plain pipes in file text have no
        ;; individual divider style and need no display-column calculation.
        (cl-loop for (start end style) in (plist-get screen :styles) while (< start limit)
                 when (and (>= start lower) (= end (1+ start))
                           (memq (aref text start) '(?| ?│ ?┃))
                           (emacsvox-eat--highlight-signature style))
                 do (let* ((n (cond ((< start (aref starts row)) first)
                                    ((and (> last row) (>= start (aref starts last))) last)
                                    (t row)))
                           (col (string-width (substring text (aref starts n) start))))
                      (if (= row n) (push col current) (push col neighbours))))
        (dolist (col current)
          (when (memq col neighbours)
            (if (< col column) (setq left (max (or left 0) (1+ col)))
              (setq right (min (or right col) col)))))
        (when (or left right) (cons (or left 0) (or right (car (plist-get screen :size)))))))))

(defun emacsvox-eat--vim-line (screen row window)
  "Return the visible portion of ROW in WINDOW on SCREEN."
  (when-let* ((line (and (natnump row) (nth row (plist-get screen :rows)))))
    (if window (truncate-string-to-width line (cdr window) (car window)) line)))

(defun emacsvox-eat--vim-review-rows (screen)
  "Return visible rows in the active Vim window or question on SCREEN.
Stop at styled status rows and changes of vertical split.  Only inspect
other rows on an explicit review request."
  (let* ((rows (plist-get screen :rows))
         (row (plist-get screen :cursor-row))
         (status (emacsvox-eat--vim-status screen))
         (command (emacsvox-eat--vim-status-index screen))
         (window (emacsvox-eat--vim-window screen))
         (top (plist-get (emacsvox-eat--application-area screen) :top))
         (bottom (min command (length rows))))
    (cond
     ((or (plist-get status :blocking) (plist-get status :confirmation))
      (list (plist-get status :message)))
     ((= row command) (list (plist-get status :text)))
     ((<= top row (1- bottom))
      (cl-labels
          ((boundary (n)
             (let* ((line (nth n rows))
                    (start (emacsvox-eat--snapshot-row-start screen n)))
               (or (not (equal window (emacsvox-eat--vim-window (append (list :cursor-row n) screen))))
                   (and start (not (string-empty-p line))
                        (or (emacsvox-eat--vim-read-ruler line)
                            (= (string-width line) (car (plist-get screen :size))))
                        (emacsvox-eat--inverse-range-p screen start (+ start (length line))))))))
        (let ((first row) (last row))
          (while (and (> first top) (not (boundary (1- first)))) (cl-decf first))
          (while (and (< (1+ last) bottom) (not (boundary (1+ last)))) (cl-incf last))
          (cl-loop for n from first to last
                   for line = (string-trim-right (emacsvox-eat--vim-line screen n window))
                   ;; Vim pads the view below the end of the file with styled tildes.
                   until (and (> n row) (equal line "~")
                              (let ((at (+ (emacsvox-eat--snapshot-row-start screen n)
                                           (length (truncate-string-to-width
                                                    (nth n rows) (or (car window) 0))))))
                                (cl-some (lambda (run)
                                           (and (<= (car run) at) (< at (cadr run))
                                                (memq 'foreground-color (plist-get (caddr run) :traits))))
                                         (plist-get screen :styles))))
                   collect line)))))))

(defun emacsvox-eat--vim-number-margin (screen row pane line column status)
  "Identify the line-number margin in LINE at ROW and COLUMN within PANE.
Use the file column in STATUS or the styling Vim gives its number cells."
  (when (string-match (rx string-start (* space) (+ digit) (group (+ space))) line)
    (let* ((minimum (1+ (match-beginning 1))) (maximum (match-end 1))
           (ruler (if status (plist-get status :ruler)
                    (emacsvox-eat--vim-read-ruler
                     (nth (emacsvox-eat--vim-status-index screen) (plist-get screen :rows)))))
           (width (and ruler (- (1+ column) (cdr ruler)))))
      (cond
       ((and width (<= minimum width maximum)) width)
       ((and (or (null width) (/= width 0)) (>= column minimum))
        (let* ((full (nth row (plist-get screen :rows)))
               (start (+ (aref (emacsvox-eat--row-start-offsets (plist-get screen :text)) row)
                         (length (truncate-string-to-width full (or (car pane) 0)))))
               (end start))
          (cl-loop for (a b style) in (plist-get screen :styles) while (<= a end)
                   when (and (< end b) (<= b (+ start maximum)) (plist-get style :traits))
                   do (setq end b))
          (when (<= minimum (- end start) column) (- end start))))))))

(defun emacsvox-eat--vim-cursor-line (screen)
  "Return the current Vim window's editable row from SCREEN."
  (plist-get (emacsvox-eat--vim-point screen) :line))

(defun emacsvox-eat--vim-point (screen &optional status)
  "Describe the terminal cursor and editable text inside the active window.
STATUS supplies an already parsed ruler when available."
  (let* ((row (plist-get screen :cursor-row)) (col (plist-get screen :cursor-column))
         (window (emacsvox-eat--vim-window screen))
         (line (emacsvox-eat--vim-line screen row window))
         (left (or (car window) 0))
         (column (and col (- col left))))
    (when (and line column (>= column 0))
      (let* ((margin (emacsvox-eat--vim-number-margin screen row window line column status))
             (bounds (if margin (cons (+ left margin) (or (cdr window) (car (plist-get screen :size)))) window)))
        (when margin (setq line (substring line margin) column (- column margin)))
        (list :row row :column column :window window :text-window bounds :line line
              :index (length (truncate-string-to-width line column)))))))

(defun emacsvox-eat--vim-row-text (line)
  "Return a bounded spoken form of a Vim LINE, including an empty row."
  (or (emacsvox-eat--bounded-output (list (string-trim-right line))) "blank"))

(defun emacsvox-eat--vim-describe (_context screen)
  "Describe the active editor area of SCREEN for explicit review."
  (when-let* ((rows (emacsvox-eat--vim-review-rows screen)))
    (list :rows (reverse (seq-drop-while #'string-blank-p (reverse rows))))))

(defun emacsvox-eat--vim-selection-position (status point)
  "Return a comparable file or screen position from STATUS and POINT."
  (if-let* ((ruler (plist-get status :ruler))) (list 'file (car ruler) (cdr ruler))
    (list 'screen (plist-get point :row) (plist-get point :column))))

(defun emacsvox-eat--vim-selection-row-text (line)
  "Describe LINE with an explicit description of selected trailing spaces."
  (if (string-empty-p line) "blank line"
    (let* ((body (string-trim-right line " +"))
           (spaces (- (length line) (length body))))
      (if (zerop spaces) line
        (concat (unless (string-empty-p body) (concat body ", "))
                (if (= spaces 1) "space" (format "%d spaces" spaces)))))))

(defun emacsvox-eat--vim-selection-rows (screen status anchor)
  "Read contiguous visible selection spans in the cursor's pane on SCREEN.
STATUS is the parsed Vim footer or nil.  ANCHOR can identify a single cell."
  (let* ((state (or status (emacsvox-eat--vim-status screen)))
         (mode (plist-get state :mode)))
    (when (and mode (string-match-p (rx string-start (or "Visual" "Select")) mode))
      (let* ((point (emacsvox-eat--vim-point screen state)) (row (plist-get point :row))
             (col (plist-get screen :cursor-column)) (pane (plist-get point :text-window))
             (left (or (car pane) 0)) (right (or (cdr pane) (car (plist-get screen :size))))
             (line (plist-get point :line)) (index (plist-get point :index))
             (cell (if (< index (length line)) (max 1 (char-width (aref line index))) 1))
             (bottom (emacsvox-eat--vim-status-index screen))
             (regions (emacsvox-eat--highlight-regions screen))
             ;; Vim often draws the cursor cell without the Visual face.
             (near (cl-find-if (lambda (r)
                                 (and (= row (plist-get r :row-start) (plist-get r :row-end))
                                      (< (plist-get r :column-start) right)
                                      (> (plist-get r :column-end) left)
                                      (<= (plist-get r :column-start) (+ col cell))
                                      (>= (plist-get r :column-end) col))) regions))
             (signature (or (plist-get near :signature)
                            (and (= col left)
                                 (plist-get
                                  (cl-find-if (lambda (r)
                                                (and (= (plist-get r :row-start) (1- row))
                                                     (<= left (plist-get r :column-start))
                                                     (< (plist-get r :column-start) right))) regions)
                                  :signature))))
             (spans (make-hash-table :test #'eql))
             (first row) (last row) result)
        (when signature
          (dolist (r regions)
            (let* ((n (plist-get r :row-start)) (a (max left (plist-get r :column-start)))
                   (b (min right (plist-get r :column-end))) (span (gethash n spans)))
              (when (and (< a b) (= n (plist-get r :row-end)) (< n bottom)
                         (equal signature (plist-get r :signature))
                         (or (not span) (= a (cdr span))
                             (and (= n row) (= (cdr span) col) (= a (+ col cell)))))
                (puthash n (cons (if span (car span) a) b) spans))))
          (while (gethash (1- first) spans) (cl-decf first))
          (while (gethash (1+ last) spans) (cl-incf last)))
        (let ((span (gethash row spans))
              (count (when (string-match (rx "--" (+ blank) (group (+ digit)) (optional "-" (+ digit)) (* blank) string-end)
                                         (plist-get state :text))
                       (string-to-number (match-string 1 (plist-get state :text))))))
          (when (or span (< first row) (eql count 1) (string-suffix-p "line" mode)
                    (equal anchor (emacsvox-eat--vim-selection-position state point)))
            (cond
             ((string-suffix-p "line" mode) (puthash row (cons left right) spans))
             ((or (not span) (/= first last) (not count) (> count (- (cdr span) (car span))))
              (puthash row (cons (min col (or (car span) col))
                                 (max (+ col cell) (or (cdr span) col))) spans)))
            (cl-loop for n from first to last for bounds = (gethash n spans)
                     for selected = (truncate-string-to-width (nth n (plist-get screen :rows))
                                                              (cdr bounds) (car bounds))
                     do (push (if (string-suffix-p "line" mode) (string-trim-right selected) selected) result))
            (nreverse result)))))))

(defun emacsvox-eat--vim-navigation-line (point)
  "Return a bounded row at POINT with the file indentation in columns."
  (let* ((text (emacsvox-eat--vim-row-text (plist-get point :line)))
         (first (string-match "[^ ]" text)))
    (if (and first (> first 0)) (propertize text 'emacsvox-eat--editor-part first) text)))

(provide 'emacsvox-eat-vim-display)
;;; emacsvox-eat-vim-display.el ends here
