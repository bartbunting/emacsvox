;;; emacsvox-eat-screen.el --- EAT screen snapshots and differences  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eat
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
;; Compare redacted terminal views without inspecting live buffers.

;;; Code:

(require 'seq)
(require 'subr-x)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-eat--maximum-metadata-characters 256
  "Maximum characters retained from one terminal metadata value.")

(defun emacsvox-eat--visible-cursor-p (view)
  "Whether VIEW reports a visible cursor.
Adapters without visibility information use nil or `:unknown'.  Such
a cursor confirms neither a visible input field nor a hidden menu."
  (not (memq (plist-get view :cursor-type) '(nil :unknown :invisible))))

(defun emacsvox-eat--split-screen-rows (text)
  "Split terminal TEXT into rows while preserving empty rows."
  (let ((start 0)
        rows)
    (while (string-match "\n" text start)
      (push (substring text start (match-beginning 0)) rows)
      (setq start (match-end 0)))
    (push (substring text start) rows)
    (nreverse rows)))

(defun emacsvox-eat--sanitize-metadata-value (value)
  "Return a bounded, control-free copy of terminal metadata VALUE."
  (when (stringp value)
    (let* ((length (length value))
           (limit emacsvox-eat--maximum-metadata-characters)
           (truncated-p (> length limit))
           (text
            (substring-no-properties value 0 (min length limit))))
      (setq text
            (string-trim
             (replace-regexp-in-string
              "[[:cntrl:]]+" " " text nil 'literal)))
      (if truncated-p (concat text "…") text))))

(defun emacsvox-eat--tmux-current-field (line)
  "Return session, number and title bounds of the active window in LINE.
The title can contain spaces.  Require a single active flag and take
the last numbered field before it, excluding flags and other windows."
  (when-let* ((line)
              ((string-match (rx string-start "[" (group (+ (not (any "]")))) "]") line))
              (session (match-string 1 line))
              (start (match-end 0))
              (flag (rx "*" (* (any "!#~MZ-")) (or blank string-end)))
              ((string-match flag line start))
              (end (match-beginning 0))
              ((not (string-match-p flag line (match-end 0)))))
    (let (number)
      (while (and (string-match (rx blank (group (+ digit)) ":") line start)
                  (<= (match-end 0) end))
        (setq number (match-string 1 line) start (match-end 0)))
      (when number (list session number start end)))))

(defun emacsvox-eat--tmux-window (line)
  "Identify the session and active window on a default tmux status LINE.
The program title and clock can change without switching windows."
  (when line
    (if-let* ((field (emacsvox-eat--tmux-current-field line)))
        (list 'tmux (car field) (cadr field))
      ;; On narrow displays the default clock can displace every window
      ;; number. Do not infer a window or program name from the clock.
      (when (string-match (rx string-start "[" (group (+ (not (any "]")))) "]" blank
                              (* anything) (= 2 digit) ":" (= 2 digit) blank
                              (= 2 digit) "-" (= 3 alpha) "-" (= 2 digit) (* blank) string-end)
                          line)
        (list 'tmux (match-string 1 line) nil)))))

(defun emacsvox-eat--snapshot-range-concealed-p (snapshot start end)
  "Return non-nil when SNAPSHOT range START through END is concealed."
  (cl-some
   (lambda (run)
     (and (< start (cadr run))
          (< (car run) end)
          (memq 'concealed (plist-get (caddr run) :traits))))
   (plist-get snapshot :styles)))

(defun emacsvox-eat--column-index (row column)
  "Return the character boundary at display COLUMN in ROW.
Keep combining marks with their base.  Refuse cuts through a wide cell."
  (if (not (string-match-p "[^[:ascii:]]" row))
      (min column (length row))
    (let ((i 0) (width 0))
      (while (and (< i (length row))
                  (or (< width column) (= (char-width (aref row i)) 0)))
        (cl-incf width (char-width (aref row i)))
        (cl-incf i))
      (and (<= width column) i))))

(defun emacsvox-eat--column-slice (line from to)
  "Read display columns FROM up to TO of LINE without splitting a wide cell."
  (when-let* ((start (emacsvox-eat--column-index line from))
              (end (emacsvox-eat--column-index line to))
              ((< start end)))
    (substring line start end)))

(defun emacsvox-eat--highlight-signature (style)
  "Return a conservative selection-like signature for rendered STYLE."
  (let* ((traits (plist-get style :traits))
         (attributes
          (plist-get (plist-get style :face) :attributes))
         (foreground (alist-get :foreground attributes))
         (background (alist-get :background attributes)))
    (unless (memq 'concealed traits)
      (cond
       ((memq 'inverse-like traits)
        (list :inverse-like t
              :foreground foreground :background background))
       ((and (memq 'background-color traits) background)
        (list :background background))))))

(defun emacsvox-eat--range-highlight (runs start end)
  "Return the common highlight across START up to END in ordered RUNS.
Pass the remaining runs when scanning successive rows. A gap, a
concealed cell or a change of highlight breaks the range."
  (while (and runs (<= (cadar runs) start)) (setq runs (cdr runs)))
  (when-let* (((< start end))
              (signature (emacsvox-eat--highlight-signature (caddar runs))))
    (while (and (< start end) runs
                (<= (caar runs) start) (< start (cadar runs))
                (equal signature (emacsvox-eat--highlight-signature (caddar runs))))
      (setq start (cadar runs) runs (cdr runs)))
    (and (>= start end) signature)))

(defun emacsvox-eat--inverse-range-p (screen start end)
  "Whether adjacent inverse runs cover START through END exclusive in SCREEN.
Restoring part of a caption can split the highlighting into several runs."
  (seq-some (lambda (run)
              (when (and (<= (car run) start) (< start (cadr run))
                         (memq 'inverse-like (plist-get (caddr run) :traits)))
                (setq start (cadr run))
                (>= start end)))
            (plist-get screen :styles)))

(defun emacsvox-eat--caption-window (caption)
  "Return the GNU Screen window number at the start of CAPTION."
  (and (string-match (rx string-start (* blank) (group (+ digit)) (+ blank) (not blank))
                     caption)
       (match-string 1 caption)))

(defun emacsvox-eat--empty-caption-p (caption)
  "Whether CAPTION shows the marker for an empty GNU Screen region."
  (string-match-p (rx string-start (* blank) "--" (* blank) string-end) caption))

(defun emacsvox-eat--other-caption-p (screen)
  "Check for a numbered, full-width inverse caption elsewhere in SCREEN."
  (cl-loop for line in (plist-get screen :rows)
           with start = 0
           thereis (and (emacsvox-eat--caption-window line)
                        (= (string-width line) (car (plist-get screen :size)))
                        (emacsvox-eat--inverse-range-p screen start (+ start (length line))))
           do (cl-incf start (1+ (length line)))))

(defun emacsvox-eat--screen-caption (screen line &optional offset)
  "Identify a GNU Screen caption LINE at OFFSET or at the bottom of SCREEN.
The default window number is padded.  Require a full inverse row so
ordinary numbered text remains part of the application.  Empty regions
need a neighbouring number or a previously verified split display."
  (when-let* ((line)
              ((string-match-p (rx string-start (* blank) (or digit "--")) line))
              ((= (string-width line) (car (plist-get screen :size))))
              (start (or offset (- (length (plist-get screen :text)) (length line))))
              ((emacsvox-eat--inverse-range-p screen start (+ start (length line)))))
    (if-let* ((number (emacsvox-eat--caption-window line)))
        (list 'screen number)
      (when (or (and (not offset) (not (plist-get screen :layout)) (plist-get screen :screen-empty-captions))
                (string-match-p (rx string-start (* blank) "--" (+ blank) (+ digit) blank (not blank)) line)
                (and (emacsvox-eat--empty-caption-p line) (emacsvox-eat--other-caption-p screen)))
        '(screen nil)))))

(defun emacsvox-eat--application-area (screen &optional direct)
  "Locate the application rows in SCREEN, with an exclusive bottom.
DIRECT means the application took over the main terminal itself.
Otherwise recognise one outer status row or a numbered Screen caption.
Keep the original screen intact for explicit review."
  (let* ((rows (plist-get screen :rows))
         (height (cdr (plist-get screen :size)))
         (outer (and (not direct) (plist-get screen :alternate-screen)))
         ;; A tmux notice covers one status row on the full display.
         ;; Its identity must not become a status row inside a pane.
         (notice (and outer (not (plist-get screen :layout)) (plist-get screen :tmux-notice)))
         (top (and outer (or (and (eq (car notice) 0) (cadr notice))
                             (emacsvox-eat--tmux-window (car rows))
                             (emacsvox-eat--screen-caption screen (car rows) 0))))
         (last (and outer (nth (1- height) rows)))
         ;; Only the comparison screen can have a covered caption. Its
         ;; identity comes from the restored numbered window.
         (bottom (and last
                      (or (plist-get screen :covered-caption)
                          (and (eq (car notice) (1- height)) (cadr notice))
                          (emacsvox-eat--tmux-window last)
                          (emacsvox-eat--screen-caption screen last))))
         (inside (and top bottom (not (plist-get screen :layout))
                      (eq (car bottom) (plist-get screen :outer-bottom)))))
    (list :top (if (and top (not inside)) 1 0)
          :bottom (if (or bottom
                          (and last (string-match-p
                                     (rx string-start "[" (+ (not (any "]"))) "]"
                                         (* blank) string-end)
                                     last)))
                      (1- height) height)
          :window (if inside bottom (or top bottom)) :inner-top inside
          :direct direct :layout (plist-get screen :layout))))

(defun emacsvox-eat--bottom-notice-p (old new area)
  "Check for a padded inverse message below or over AREA in NEW.
GNU Screen can replace the caption or application prompt with a visual
bell.  The cursor follows the message.  All rows above it must match OLD."
  (when-let* (((not (plist-get area :direct)))
              ((memq (car (plist-get area :window)) '(nil screen)))
              ((plist-get new :alternate-screen))
              (rows (plist-get new :rows))
              ((= (1+ (plist-get new :cursor-row)) (length rows)
                  (cdr (plist-get new :size))))
              (line (car (last rows)))
              (text (string-trim-right line))
              ((string-prefix-p " " text))
              ((< (string-width text) (plist-get new :cursor-column)))
              (start (- (length (plist-get new :text)) (length line))))
    (and (emacsvox-eat--inverse-range-p new start (+ start (length text)))
         (not (plist-get (emacsvox-eat--application-area new) :window))
         (equal (butlast rows) (butlast (plist-get old :rows))))))

(defun emacsvox-eat--area-status-row (screen area)
  "Return the outer status row for AREA in SCREEN, if present."
  (nth (if (zerop (plist-get area :top)) (plist-get area :bottom) 0)
       (plist-get screen :rows)))

(defun emacsvox-eat--shared-caption-p (caption)
  "Return non-nil for a CAPTION shared by several Screen regions."
  (string-match-p (rx (not blank) (+ blank)
                      (or (seq (+ digit) blank (not blank)) (seq "--" (* blank) string-end)))
                  caption))

(defun emacsvox-eat--divided-area-p (screen area rows)
  "Check for multiple panes in ROWS starting at the top of AREA in SCREEN.
GNU Screen stacks captions between regions or puts several numbered
titles on the same inverse row.  Its vertical border can be a space."
  (let* ((offset (if (zerop (plist-get area :top)) 0
                   (1+ (length (car (plist-get screen :rows))))))
         (caption (and (eq (car (plist-get area :window)) 'screen)
                       (emacsvox-eat--area-status-row screen area))))
    (or (and caption (emacsvox-eat--shared-caption-p caption))
        (seq-some
         (lambda (line)
           (prog1 (or (string-match-p "[│┃║─━═]" line)
                      (emacsvox-eat--screen-caption screen line offset)
                      (emacsvox-eat--tmux-window line))
             (cl-incf offset (1+ (length line)))))
         rows))))

(defun emacsvox-eat--border-resume-offset (_activity old row line)
  "Recognise a returning prompt over the bottom of OLD at ROW in LINE."
  (when (and (string-match-p (rx string-start "└" (+ "─") "┘" string-end)
                             (nth row (plist-get old :rows)))
             (string-suffix-p "─┘" line))
    0))

(defun emacsvox-eat--covered-row-limit (old new limit width)
  "Check the old drawing from LIMIT onwards in NEW against OLD.
A question can replace a whole row up to WIDTH.  Only release that
row if the last visible cell of the old frame has gone too."
  (cond
   ((or (equal old new)
        (when-let* ((i (emacsvox-eat--column-index old limit))
                    (j (emacsvox-eat--column-index new limit)))
          (equal (substring old i) (substring new j))))
    limit)
   (width
    (let* ((edge (string-trim-right old))
           (x (1- (string-width edge)))
           (i (and (>= x 0) (emacsvox-eat--column-index new x))))
      (when (and i (or (= i (length new))
                       (/= (aref new i) (aref edge (1- (length edge))))))
        width)))))

(defun emacsvox-eat--covered-rows (old new box area &optional question)
  "Verify the remaining rows of BOX in AREA against OLD and NEW.
A candidate QUESTION can extend through the old frame to the cursor.
Check the remaining suffix there as well.  A shell reply can pass
the bottom of a box if the whole drawing stays in place."
  (when-let* ((box)
              ((equal (plist-get old :size) (plist-get new :size)))
              ((emacsvox-eat--same-area-p (emacsvox-eat--application-area old) area))
              (row (plist-get new :cursor-row)))
    (let ((column (plist-get new :cursor-column))
          (width (and question (car (plist-get new :size))))
          limits)
      (catch 'uncertain
        (cl-loop for limit in (cdr box) for y from (car box)
                 for a = (nth y (plist-get old :rows))
                 for b = (nth y (plist-get new :rows))
                 do (unless (and limit a b) (throw 'uncertain nil))
                 (when (and (= row y) (> column limit))
                   (unless question (throw 'uncertain nil))
                   (setq limit column))
                 (if-let* ((cut (emacsvox-eat--covered-row-limit a b limit width)))
                     (push cut limits)
                   (throw 'uncertain nil)))
        ;; A question can move upwards after a complete repaint. If any
        ;; old cells remain, their vertical position is no longer certain.
        (when (or (not (plist-get old :covered-rows))
                  (<= (plist-get old :cursor-row) row)
                  (and width (seq-every-p (lambda (cut) (= cut width)) limits)))
          (cons (car box) (nreverse limits)))))))

(defun emacsvox-eat--uncovered-view (screen &optional bounds)
  "Exclude verified old box cells from a reply or question at BOUNDS.
Keep SCREEN intact for review and all decisions about sending input."
  (if-let* ((box (or bounds (plist-get screen :covered-rows))))
      (let ((limits (cdr box))
            (row (plist-get screen :cursor-row))
            (column (plist-get screen :cursor-column)))
        ;; Scroll alignment compares the complete redacted rows, even
        ;; when the application no longer covers the same place.
        (plist-put
         (plist-put (copy-sequence screen) :display-rows (plist-get screen :rows)) :rows
         (cl-loop for line in (plist-get screen :rows) for y from 0
                  for cut = (and (>= y (car box)) limits (emacsvox-eat--column-index line (pop limits)))
                  for visible = (if cut (substring line 0 cut) line)
                  for end = (length (string-trim-right visible))
                  collect (substring visible 0
                                     (if (= y row)
                                         (max end (or (emacsvox-eat--column-index visible column) 0))
                                       end)))))
    screen))

(defun emacsvox-eat--reply-history (screen top end)
  "Return the original redacted rows from TOP up to END for alignment."
  (emacsvox-eat--list-slice (or (plist-get screen :display-rows) (plist-get screen :rows))
               top end))

(defun emacsvox-eat--compatible-coverage-p (before after)
  "Whether a reply can exclude the same cells in BEFORE and AFTER.
Changes to an old box above the command cannot contaminate its reply."
  (let ((box (plist-get before :covered-rows)))
    (or (not box) (equal box (plist-get after :covered-rows))
        (>= (plist-get before :cursor-row) (+ (car box) (length (cdr box)))))))

(defun emacsvox-eat--same-window-p (before after)
  "Check the window in AFTER against any known identity in BEFORE."
  (and (equal (plist-get before :layout) (plist-get after :layout))
       (or (null (plist-get before :window))
           (equal (plist-get before :window) (plist-get after :window)))))

(defun emacsvox-eat--same-area-p (before after)
  "Whether application areas BEFORE and AFTER still agree."
  (and (= (plist-get before :top) (plist-get after :top))
       (= (plist-get before :bottom) (plist-get after :bottom))
       (emacsvox-eat--same-window-p before after)))

(defun emacsvox-eat--shared-edit-area (old new)
  "Return the area where an edit can ignore a confirmed outer status row.
Keep both cursors inside the same window.  A change to the number of
characters above the input would invalidate saved text offsets."
  (when-let* (((plist-get old :alternate-screen))
              ((plist-get new :alternate-screen))
              ((equal (plist-get old :size) (plist-get new :size)))
              ((equal (plist-get old :generation) (plist-get new :generation)))
              (area (emacsvox-eat--application-area old))
              ((plist-get area :window))
              ((emacsvox-eat--same-area-p area (emacsvox-eat--application-area new)))
              (top (plist-get area :top))
              (last (1- (plist-get area :bottom)))
              (before (plist-get old :cursor-row))
              (after (plist-get new :cursor-row))
              ((and (<= top before last) (<= top after last)))
              ((or (zerop top)
                   (= (length (car (plist-get old :rows)))
                      (length (car (plist-get new :rows)))))))
    area))

(defun emacsvox-eat--status-refresh-p (old new &optional allow-motion)
  "Whether a status refresh leaves the application in OLD and NEW unchanged.
With ALLOW-MOTION, the cursor can move within the application."
  (when-let* (((plist-get old :alternate-screen))
              ((not (equal (plist-get old :text) (plist-get new :text))))
              ((or allow-motion
                   (and (equal (plist-get old :cursor-offset) (plist-get new :cursor-offset))
                        (eq (plist-get old :cursor-past-margin)
                            (plist-get new :cursor-past-margin)))))
              ((equal (plist-get old :styles) (plist-get new :styles)))
              (area (emacsvox-eat--shared-edit-area old new))
              (top (plist-get area :top))
              (bottom (plist-get area :bottom)))
    (equal (emacsvox-eat--list-slice (plist-get old :rows) top bottom)
           (emacsvox-eat--list-slice (plist-get new :rows) top bottom))))

(defun emacsvox-eat--window-changed-p (old new)
  "Whether a previously identified window in OLD has changed in NEW."
  (and (plist-get old :alternate-screen) (plist-get new :alternate-screen)
       (let ((area (or (plist-get (plist-get old :activity) :area)
                       (emacsvox-eat--application-area old))))
         (and (plist-get area :window)
              (not (emacsvox-eat--same-window-p area (emacsvox-eat--application-area new)))))))

(defun emacsvox-eat--row-prefix-table (rows)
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

(defun emacsvox-eat--suffix-prefix-row-overlap (old-rows new-rows)
  "Return how many leading NEW-ROWS are an unchanged suffix of OLD-ROWS."
  (let* ((old (vconcat old-rows))
         (new (vconcat new-rows))
         (new-length (length new))
         (table (emacsvox-eat--row-prefix-table new-rows))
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

(defun emacsvox-eat--document-rows (area rows)
  "Return ROWS within AREA above its navigation prompt."
  (emacsvox-eat--list-slice rows (plist-get area :top) (1- (plist-get area :bottom))))

(defun emacsvox-eat--exposed-row (old new direction)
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

(defun emacsvox-eat--last-cell-may-clip-p (area)
  "Whether the layout of AREA can hide the final cell of a full row."
  (or (eq (car (plist-get area :window)) 'screen)
      (assq 'screen (plist-get area :layout))))

(defun emacsvox-eat--active-title-p (screen area title)
  "Whether the status row in SCREEN identifies TITLE as active in AREA."
  (when-let* ((window (plist-get area :window))
              ((and (eq (car window) 'tmux) (nth 2 window)))
              (status (emacsvox-eat--area-status-row screen area)))
    (string-match-p (rx blank (literal (nth 2 window)) ":" (literal title)
                        "*" (or blank string-end))
                    status)))

(defun emacsvox-eat--sequence-change (old new)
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

(defun emacsvox-eat--list-slice (items start end)
  "Return the elements of ITEMS from START through END, excluding END."
  (let ((tail (nthcdr start items))
        (remaining (- end start))
        result)
    (while (> remaining 0)
      (push (car tail) result)
      (setq tail (cdr tail)
            remaining (1- remaining)))
    (nreverse result)))

(defun emacsvox-eat--row-change (old-rows new-rows)
  "Return the smallest changed row window between OLD-ROWS and NEW-ROWS."
  (when-let* ((span (emacsvox-eat--sequence-change old-rows new-rows)))
    (let ((start (plist-get span :start))
          (old-end (plist-get span :old-end))
          (new-end (plist-get span :new-end)))
      (append
       span
       (list
        :old-rows (emacsvox-eat--list-slice old-rows start old-end)
        :new-rows (emacsvox-eat--list-slice new-rows start new-end))))))

(defun emacsvox-eat--style-cells (snapshot)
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

(defun emacsvox-eat--screen-diff (old new)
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
          (emacsvox-eat--sequence-change
           (plist-get old :text) (plist-get new :text)))
     :old-rows (and comparable-p (plist-get old :rows))
     :old-cursor-row (and comparable-p (plist-get old :cursor-row))
     :new-rows (and comparable-p (plist-get new :rows))
     :row-change
     (and text-changed
          (emacsvox-eat--row-change
           (plist-get old :rows) (plist-get new :rows)))
     :style-changed style-changed
     :style-change
     (and style-changed
          (emacsvox-eat--sequence-change
           (emacsvox-eat--style-cells old)
           (emacsvox-eat--style-cells new)))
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

(defun emacsvox-eat--row-start-offsets (text)
  "Return a vector containing each logical row start offset in TEXT."
  (let ((position 0)
        (starts (list 0)))
    (while (string-match "\n" text position)
      (setq position (match-end 0))
      (push position starts))
    (vconcat (nreverse starts))))

(defun emacsvox-eat--snapshot-row-start (snapshot row)
  "Return the text offset at which ROW begins in SNAPSHOT, or nil."
  (when-let* ((text (plist-get snapshot :text))
              ((integerp row)))
    (let ((starts (emacsvox-eat--row-start-offsets text)))
      (when (< -1 row (length starts)) (aref starts row)))))

(provide 'emacsvox-eat-screen)
;;; emacsvox-eat-screen.el ends here
