;;; emacsvox-eat-focus.el --- EAT focus inference and navigation feedback  -*- lexical-binding: t; -*-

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
;; EAT focus inference and navigation feedback.
;; Load `emacsvox-eat' rather than requiring this module directly.

;;; Code:

(require 'emacsvox-eat-output)
(eval-when-compile (require 'cl-lib))

;; Observation and presentation state is initialized and cleared by core.
(defvar emacsvox-eat--update-serial)
(defvar emacsvox-eat--last-focus-presentation-identity)
(declare-function emacsvox-eat--alternate-editing-p "emacsvox-eat-core" ())
(declare-function emacsvox-eat--facts "emacsvox-eat-presentation"
                  (role event &optional operation properties))
(declare-function emacsvox-eat--submit "emacsvox-eat-presentation"
                  (content facts occasion &optional icon delivery-policy replacement-key))
(declare-function emacsvox-eat--terminal-delivery-key "emacsvox-eat-presentation" (kind))

(defconst emacsvox-eat--maximum-focus-characters 240
  "Maximum characters retained for one inferred terminal focus object.")

(defun emacsvox-eat--row-for-offset (starts offset)
  "Return the row in STARTS containing character OFFSET."
  (let ((low 0)
        (high (1- (length starts))))
    (while (< low high)
      (let ((middle (/ (+ low high 1) 2)))
        (if (<= (aref starts middle) offset)
            (setq low middle)
          (setq high (1- middle)))))
    low))

(defun emacsvox-eat--offset-coordinates (text starts offset)
  "Return zero-based row and display column for OFFSET in TEXT using STARTS."
  (let* ((bounded (max 0 (min offset (length text))))
         (row (emacsvox-eat--row-for-offset starts bounded))
         (row-start (aref starts row)))
    (cons row (string-width (substring text row-start bounded)))))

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

(defun emacsvox-eat--mux-copy-span (view row line)
  "Return the highlighted range at the copy cursor on ROW in VIEW.
The cursor can be immediately after the selection.  Exclude padding
and any position indicator beyond LINE.  Keep no selected text."
  (when-let* ((start (emacsvox-eat--snapshot-row-start view row))
              (index (emacsvox-eat--column-index line (plist-get view :cursor-column)))
              (cursor (+ start index))
              (limit (+ start (length line))))
    (cl-loop for (a b style) in (plist-get view :styles)
             when (and (< a limit) (> b start) (<= a cursor b)
                       (emacsvox-eat--highlight-signature style))
             return (list row (max 0 (- a start)) (- (min b limit) start)))))

(defun emacsvox-eat--mux-copy-destination (control unit)
  "Read the UNIT reached in CONTROL at a rendered character boundary.
An Emacs forward word ends just after the word.  A vi end motion
stops on its final character.  A space-delimited word can also
be identified by the blank before it or after it."
  (let* ((line (plist-get control :content))
         (index (and line (emacsvox-eat--column-index line (plist-get control :column))))
         (target (cond ((not index) nil)
                       ((eq unit 'after-word) (max 0 (1- index)))
                       ((eq unit 'before-space-word) (or (string-match (rx (not blank)) line index) index))
                       ((eq unit 'after-space-word)
                        (if (or (= index (length line)) (memq (aref line index) '(?\s ?\t)))
                            (max 0 (1- (length (string-trim-right (substring line 0 index)))))
                          index))
                       (t index))))
    (cond
     ((or (eq unit 'line) (not target)) (plist-get control :text))
     ((>= target (length line)) "End of line")
     ((eq unit 'character) (aref line target))
     (t
      (let ((pattern (if (memq unit '(space-word before-space-word after-space-word)) (rx (+ (not blank)))
                       (rx (or (+ (any word "_")) (+ (not (any word "_" blank)))))))
            (start 0) result)
        (while (and (<= start target) (string-match pattern line start))
          (setq start (match-end 0))
          (when (<= (match-beginning 0) target (1- start))
            (setq result (emacsvox-eat--bounded-output (list (match-string 0 line))))))
        (or result (aref line target)))))))

(defun emacsvox-eat--mux-copy-cue (control prior)
  "Cue only a changed highlight at a selection endpoint in CONTROL.
PRIOR may already show syntax colours or a search match."
  (and (plist-get control :selecting) (plist-get control :span)
       (not (equal (plist-get control :span) (plist-get prior :span)))
       'mark-object))

(defun emacsvox-eat--highlight-regions (snapshot)
  "Return compact selection-like rendered regions from SNAPSHOT."
  (let* ((text (or (plist-get snapshot :text) ""))
         (starts (emacsvox-eat--row-start-offsets text))
         regions)
    (dolist (run (plist-get snapshot :styles))
      (let* ((start (max 0 (car run)))
             (end (min (length text) (cadr run)))
             (style (caddr run))
             (signature (emacsvox-eat--highlight-signature style)))
        (when (and signature (< start end))
          (let* ((start-coordinates
                  (emacsvox-eat--offset-coordinates text starts start))
                 (end-coordinates
                  (emacsvox-eat--offset-coordinates
                   text starts (max start (1- end))))
                 (region
                  (list
                   :start start :end end
                   :row-start (car start-coordinates)
                   :row-end (car end-coordinates)
                   :column-start (cdr start-coordinates)
                   :column-end
                   (cdr
                    (emacsvox-eat--offset-coordinates text starts end))
                   :signature signature
                   :traits (copy-sequence (plist-get style :traits)))))
            (if-let* ((previous (car regions))
                      ((= (plist-get previous :end) start))
                      ((= (plist-get previous :row-end)
                          (plist-get region :row-start)))
                      ((equal (plist-get previous :signature) signature)))
                (setcar
                 regions
                 (plist-put
                  (plist-put
                   (plist-put
                    previous :end end)
                   :column-end (plist-get region :column-end))
                  :traits
                  (delete-dups
                   (append (plist-get previous :traits)
                           (plist-get region :traits)))))
              (push region regions))))))
    (mapcar
     (lambda (region)
       (plist-put
        region :text
        (string-trim
         (substring
          text (plist-get region :start) (plist-get region :end)))))
     (nreverse regions))))

(defun emacsvox-eat--same-highlight-region-p (left right)
  "Return non-nil when LEFT and RIGHT identify the same styled region."
  (and (= (plist-get left :start) (plist-get right :start))
       (= (plist-get left :end) (plist-get right :end))
       (equal (plist-get left :signature)
              (plist-get right :signature))))

(defun emacsvox-eat--coordinate-direction-p
    (direction old-row old-column new-row new-column)
  "Return non-nil when OLD to NEW coordinates agree with DIRECTION."
  (when (and (integerp old-row) (integerp old-column)
             (integerp new-row) (integerp new-column))
    (pcase direction
      ('up (< new-row old-row))
      ('down (> new-row old-row))
      ('left (and (= new-row old-row) (< new-column old-column)))
      ('right (and (= new-row old-row) (> new-column old-column)))
      ('forward
       (or (> new-row old-row)
           (and (= new-row old-row) (> new-column old-column))))
      ('backward
       (or (< new-row old-row)
           (and (= new-row old-row) (< new-column old-column)))))))

(defun emacsvox-eat--bounded-focus-text (text)
  "Return bounded, control-free terminal focus TEXT, or nil when unusable."
  (let ((sanitized
         (string-trim (emacsvox-eat--sanitize-output-row text))))
    (when (and (not (string-empty-p sanitized))
               (string-match-p "[[:alnum:]]" sanitized))
      (if (> (length sanitized) emacsvox-eat--maximum-focus-characters)
          (concat
           (substring sanitized 0 emacsvox-eat--maximum-focus-characters)
           "…")
        sanitized))))

(defun emacsvox-eat--style-focus-change (old new diff navigation)
  "Return a conservative paired-style focus change from OLD to NEW.
DIFF and content-free NAVIGATION provide causal evidence."
  (when (and old new navigation
             (plist-get diff :style-changed)
             (not (plist-get diff :text-changed))
             (not (plist-get diff :size-changed))
             (not (plist-get diff :alternate-screen-changed))
             (equal (plist-get old :generation)
                    (plist-get new :generation)))
    (let ((old-regions (emacsvox-eat--highlight-regions old))
          (new-regions (emacsvox-eat--highlight-regions new))
          gained lost)
      ;; Each screen supplies non-overlapping regions in display order.
      ;; Walk them together and stop as soon as a move is ambiguous.
      (while (and (or old-regions new-regions) (not (cdr gained)) (not (cdr lost)))
        (cond
         ((and old-regions new-regions
               (emacsvox-eat--same-highlight-region-p
                (car old-regions) (car new-regions)))
          (pop old-regions)
          (pop new-regions))
         ((or (null old-regions)
              (and new-regions
                   (< (plist-get (car new-regions) :start)
                      (plist-get (car old-regions) :start))))
          (push (pop new-regions) gained))
         (t (push (pop old-regions) lost))))
      (when (and (= (length gained) 1) (= (length lost) 1))
        (let* ((new-region (car gained))
               (old-region (car lost))
               (direction (plist-get navigation :direction))
               (signature (plist-get new-region :signature))
               (text (emacsvox-eat--bounded-focus-text
                      (plist-get new-region :text)))
               (row-span
                (1+ (- (plist-get new-region :row-end)
                       (plist-get new-region :row-start))))
               (region-direction-p
                (emacsvox-eat--coordinate-direction-p
                 direction
                 (plist-get old-region :row-start)
                 (plist-get old-region :column-start)
                 (plist-get new-region :row-start)
                 (plist-get new-region :column-start)))
               (cursor-row (plist-get new :cursor-row))
               (cursor-proximity
                (cond
                 ((and (integerp cursor-row)
                       (<= (plist-get new-region :row-start) cursor-row)
                       (<= cursor-row (plist-get new-region :row-end)))
                  'within)
                 ((and (integerp cursor-row)
                       (<=
                        (min
                         (abs (- cursor-row
                                 (plist-get new-region :row-start)))
                         (abs (- cursor-row
                                 (plist-get new-region :row-end))))
                        1))
                  'adjacent)))
               (cursor-direction-p
                (or
                 (not (plist-get diff :cursor-moved))
                 (emacsvox-eat--coordinate-direction-p
                  direction
                  (plist-get old :cursor-row)
                  (plist-get old :cursor-column)
                  (plist-get new :cursor-row)
                  (plist-get new :cursor-column))))
               (score
                (+ 4
                   (if (plist-get signature :inverse-like) 2 1)
                   (if (eq cursor-proximity 'within) 2
                     (if (eq cursor-proximity 'adjacent) 1 0))
                   (if region-direction-p 2 0)
                   (if (and (plist-get diff :cursor-moved)
                            cursor-direction-p)
                       1 0)
                   (if (<= row-span 2) 1 0))))
          (when (and text
                     (<= row-span 2)
                     region-direction-p
                     cursor-direction-p
                     (>= score 8))
            (list
             :kind 'highlight
             :text text
             :row-start (plist-get new-region :row-start)
             :row-end (plist-get new-region :row-end)
             :column-start (plist-get new-region :column-start)
             :column-end (plist-get new-region :column-end)
             :traits (plist-get new-region :traits)
             :direction direction
             :score score
             :confidence (if (>= score 10) 'high 'medium)
             :generation (plist-get new :generation)
             :screen-serial emacsvox-eat--update-serial
             :observed-at (float-time)
             :identity
             (list
              'highlight (plist-get new :generation)
              (plist-get new-region :row-start)
              (plist-get new-region :column-start)
              signature text))))))))

(defun emacsvox-eat--alternate-horizontal-p (navigation diff snapshot)
  "Whether NAVIGATION is a verified horizontal edit movement on SNAPSHOT.
Ignore Tab, a selection change or a text redraw in DIFF."
  (and (emacsvox-eat--alternate-editing-p)
       (or (memq (plist-get navigation :direction) '(left right))
           (eq (plist-get navigation :unit) 'word))
       (equal (plist-get navigation :cursor-row) (plist-get snapshot :cursor-row))
       (or (not (plist-get diff :text-changed)) (plist-get diff :status-refresh))
       (not (plist-get diff :style-changed))))

(defun emacsvox-eat--alternate-history-start (old new navigation)
  "Locate recalled input when NAVIGATION replaces one shell field in OLD.
The prompt and the rest of the active region must survive in NEW.  A
clock update or output in a neighbouring pane can accompany the recall."
  (when-let* (((memq (plist-get navigation :direction) '(up down)))
              ((memq (plist-get navigation :unit) '(arrow history)))
              ((and (plist-get old :alternate-screen) (plist-get new :alternate-screen)))
              ((not (or (plist-get old :activity) (plist-get new :activity)
                        emacsvox-eat--alternate-multiline-input-p)))
              ((emacsvox-eat--alternate-editing-p))
              ((equal (plist-get old :size) (plist-get new :size)))
              (row (plist-get new :cursor-row))
              ((equal row (plist-get old :cursor-row)))
              ((equal row (plist-get navigation :cursor-row)))
              (start (emacsvox-eat--shell-input-start old))
              ((equal start (emacsvox-eat--shell-input-start new)))
              (area (emacsvox-eat--application-area new))
              ((emacsvox-eat--same-area-p (emacsvox-eat--application-area old) area))
              (top (plist-get area :top))
              (bottom (plist-get area :bottom))
              ((<= top row (1- bottom)))
              (before (plist-get old :rows))
              (after (plist-get new :rows))
              ((= (length before) (length after)))
              ((not (equal (nth row before) (nth row after))))
              ((equal (substring (nth row before) 0 start) (substring (nth row after) 0 start))))
    (when (cl-loop for y from top below bottom
                   for a on (nthcdr top before) for b on (nthcdr top after)
                   always (or (= row y) (equal (car a) (car b))))
      start)))

(defun emacsvox-eat--cursor-row-focus-change (old new diff navigation)
  "Return a conservative alternate-screen cursor-row change from OLD to NEW."
  (let ((direction (plist-get navigation :direction)))
    (when (and old new navigation
               (plist-get new :alternate-screen)
               (plist-get diff :cursor-moved)
               (not (plist-get diff :text-changed))
               (not (plist-get diff :style-changed))
               (not (plist-get diff :size-changed))
               (not (plist-get diff :alternate-screen-changed))
               (memq direction '(up down forward backward))
               (not (emacsvox-eat--alternate-horizontal-p navigation diff new))
               (emacsvox-eat--coordinate-direction-p
                direction
                (plist-get old :cursor-row)
                (plist-get old :cursor-column)
                (plist-get new :cursor-row)
                (plist-get new :cursor-column)))
      (when-let* ((row (plist-get new :cursor-row))
                  ((< -1 row (length (plist-get new :rows))))
                  (text
                   (emacsvox-eat--bounded-focus-text
                    (nth row (plist-get new :rows)))))
        (list
         :kind 'cursor-row
         :text text
         :row-start row :row-end row
         :column-start 0 :column-end (string-width text)
         :direction direction
         :score 8 :confidence 'medium
         :generation (plist-get new :generation)
         :screen-serial emacsvox-eat--update-serial
         :observed-at (float-time)
         :identity
         (list 'cursor-row (plist-get new :generation) row text))))))

(defun emacsvox-eat--likely-focus-change (old new diff navigation)
  "Return the strongest conservative focus inference from OLD to NEW."
  (or (emacsvox-eat--style-focus-change old new diff navigation)
      (emacsvox-eat--cursor-row-focus-change old new diff navigation)))

(defun emacsvox-eat--menu-choices (rows row cursor-row width expo)
  "Read choices from ROWS at ROW and verify CURSOR-ROW for this menu.
Expo parks the cursor below the list.  Survey puts it on the selected row."
  (let ((prefix (if expo
                    (rx string-start (group (any "❯ ")) "   " (group (+ not-newline)))
                  (rx string-start (group (any "> ")) " " (group (+ not-newline)))))
        choices index selected-row ambiguous)
    (while (and rows (not (string-blank-p (car rows)))
                (string-match prefix (car rows)))
      (let* ((selected (not (equal (match-string 1 (car rows)) " ")))
             (label (match-string 2 (car rows)))
             (line (pop rows)))
        (when selected
          (setq ambiguous (numberp index) index (length choices) selected-row row))
        (cl-incf row)
        ;; Descriptions and labels in the Expo list can wrap over several rows.
        (while (and expo width (= (string-width line) width)
                    (car rows) (not (string-blank-p (car rows)))
                    (not (string-match-p prefix (car rows))))
          (setq line (pop rows) label (concat label line))
          (cl-incf row))
        (push (string-trim label) choices)))
    (when (and index (not ambiguous) (cdr choices)
               (if expo
                   (and (equal cursor-row row) (car rows) (string-blank-p (car rows)))
                 (or (null cursor-row) (= cursor-row selected-row))))
      (list :choices (nreverse choices) :index index :row selected-row :expo expo))))

(defun emacsvox-eat--question-menu (rows &optional cursor-row width)
  "Recognize a Survey or Expo arrow-choice question in ROWS at CURSOR-ROW.
Use WIDTH to join wrapped rows.  Require the navigation hint and one marker."
  (let ((row 0) menu)
    (while (and rows (not menu))
      (when (string-prefix-p "? " (car rows))
        (let* ((tail rows)
               (line (pop tail))
               (heading line)
               (start (1+ row))
               (hint (rx string-start "? " (group (+? not-newline))
                         (or "  [Use arrows to move, type to filter]"
                             (group " › - Use arrow-keys. Return to submit." (* blank) string-end)))))
          (while (and (not (string-match hint heading))
                      width (= (string-width line) width) tail)
            (setq line (pop tail) heading (concat heading line))
            (cl-incf start))
          (when (string-match hint heading)
            (let ((question (match-string 1 heading))
                  (expo (not (null (match-beginning 2)))))
              (when-let* ((choices (emacsvox-eat--menu-choices
                                    tail start cursor-row width expo)))
                (setq menu (append choices (list :question question :question-row row))))))))
      (setq rows (cdr rows) row (1+ row)))
    menu))

(defun emacsvox-eat--earlier-menu-row-p (snapshot row)
  "Check whether ROW in SNAPSHOT started before foreground speech resumed."
  (when-let* ((boundary emacsvox-eat--foreground-start)
              (begin (plist-get snapshot :display-beginning))
              ((< begin boundary)))
    (save-restriction
      (widen)
      (save-excursion
        (goto-char begin)
        (forward-line row)
        (< (point) boundary)))))

(defun emacsvox-eat--question-menu-feedback (diff snapshot)
  "Return feedback for a menu change in DIFF and SNAPSHOT.
Return `earlier-menu' to suppress an entry whose selection was already
visible before automatic speech resumed.  Arrows still read the new choice."
  (when (and (not (plist-get snapshot :alternate-screen))
             (not (plist-get diff :alternate-screen-changed)))
    (when-let* ((menu (emacsvox-eat--question-menu
                      (plist-get snapshot :rows)
                      (plist-get snapshot :cursor-row)
                      (car (plist-get snapshot :size))))
                (label (nth (plist-get menu :index) (plist-get menu :choices)))
                (choice (emacsvox-eat--bounded-focus-text
                         (if (and (plist-get menu :expo) (string-match " - " label))
                             (substring label 0 (match-beginning 0))
                           label))))
      (let ((old (emacsvox-eat--question-menu
                  (plist-get diff :old-rows) (plist-get diff :old-cursor-row)
                  (car (plist-get snapshot :size))))
            (navigation (plist-get diff :navigation)))
        (cond
         ((not (equal (plist-get old :question) (plist-get menu :question)))
          (unless (plist-get diff :size-changed)
            (cond
             ((emacsvox-eat--earlier-menu-row-p snapshot (plist-get menu :row)) 'earlier-menu)
             ((emacsvox-eat--earlier-menu-row-p snapshot (plist-get menu :question-row)) choice)
             (t (concat (emacsvox-eat--bounded-focus-text (plist-get menu :question))
                        " " choice)))))
         ;; Expo may resize while redrawing. The same question and choices
         ;; with a new marker still identify the destination of the arrow.
         ((and (or (not (plist-get diff :size-changed)) (plist-get menu :expo))
               (equal (plist-get old :choices) (plist-get menu :choices))
               (/= (plist-get old :index) (plist-get menu :index))
               (not (plist-get navigation :ambiguous))
               (memq (plist-get navigation :direction) '(up down)))
          choice))))))

(defun emacsvox-eat--question-input-feedback (diff snapshot)
  "Return a new rendered question prompt at the cursor after a menu redraw.
Read only an unanswered question ending in a colon, never input after it."
  (when (and (not (plist-get snapshot :alternate-screen))
             (not (plist-get diff :size-changed))
             (not (plist-get diff :alternate-screen-changed)))
    (when-let* ((row (plist-get snapshot :cursor-row))
                (text (nth row (plist-get snapshot :rows)))
                (prompt (string-trim-right text))
                ((not (seq-some
                       (lambda (old) (equal prompt (string-trim-right old)))
                       (plist-get diff :old-rows))))
                ((string-match "\\`? \\([^:]+:\\)\\'" prompt)))
      (emacsvox-eat--bounded-focus-text (match-string 1 prompt)))))

(defun emacsvox-eat--arrow-scroll-area (snapshot)
  "Locate the document bounds for a generic scroll in SNAPSHOT.
Respect the output choice inside recognised windows. Elsewhere a
single verified shift can be useful even in an unknown application."
  (let* ((pager (plist-get snapshot :pager))
         (area (or pager (emacsvox-eat--application-area snapshot))))
    (cond
     ((or (plist-get pager :search) (plist-get pager :notice)) nil)
     ((plist-get pager :direct) pager)
     ((or pager (plist-get area :window) (plist-get area :layout))
      (and (emacsvox-eat--alternate-feedback-p emacsvox-eat--alternate-screen-output area) area))
     (t (list :top 0 :bottom (cdr (plist-get snapshot :size)))))))

(defun emacsvox-eat--arrow-scroll-row (diff snapshot)
  "Return the row exposed by a single vertical arrow in DIFF and SNAPSHOT.
Require a stationary cursor on the last application row."
  (when-let* ((navigation (plist-get diff :navigation))
              ((eq (plist-get navigation :unit) 'arrow))
              ((equal (plist-get navigation :count) 1))
              ((not (plist-get navigation :ambiguous)))
              ((plist-get diff :text-changed))
              ((not (plist-get diff :size-changed)))
              ((not (plist-get diff :alternate-screen-changed)))
              (height (cdr (plist-get snapshot :size)))
              (area (emacsvox-eat--arrow-scroll-area snapshot))
              (prompt (1- (plist-get area :bottom)))
              ((>= (- prompt (plist-get area :top)) 3))
              ((not (or (plist-get diff :prompt-output)
                        (plist-get diff :command-completed))))
              ((equal prompt (plist-get navigation :cursor-row)))
              ((equal prompt (plist-get diff :old-cursor-row)))
              ((equal prompt (plist-get snapshot :cursor-row)))
              (old (plist-get diff :old-rows))
              (new (plist-get snapshot :rows))
              ((= height (length old) (length new)))
              (direction (plist-get navigation :direction))
              ((memq direction '(up down))))
    (emacsvox-eat--exposed-row (emacsvox-eat--document-rows area old)
                               (emacsvox-eat--document-rows area new)
                               direction)))

(defun emacsvox-eat--present-arrow-scroll (diff snapshot)
  "Present a confirmed single-row scroll in DIFF and SNAPSHOT."
  (when-let* ((row (or (plist-get diff :pager-line)
                       (emacsvox-eat--arrow-scroll-row diff snapshot))))
    (let ((key (emacsvox-eat--terminal-delivery-key 'focus)))
      (if-let* ((text (emacsvox-eat--bounded-output (list (string-trim-right row)))))
          (emacsvox-eat--submit
           text (emacsvox-eat--facts 'command-output 'focus-entered 'output-navigation)
           'navigation nil 'replaceable key)
        (emacsvox-aural-submit-actions
         :facts (emacsvox-eat--facts 'command-output 'focus-entered 'output-navigation
                                     '(:line-condition empty))
         :module 'eat :occasion 'navigation :lane 'main
         :delivery-policy 'replaceable :replacement-key key)))
    t))

(defun emacsvox-eat--navigation-coordinate (position key)
  "Return the logical column or offset KEY at terminal POSITION.
EAT displays a cursor past the right margin on the last character."
  (when-let* ((value (plist-get position key)))
    (if (plist-get position :cursor-past-margin) (1+ value) value)))

(defun emacsvox-eat--main-screen-navigation-text (diff snapshot)
  "Return conservative terminal editing feedback for DIFF and SNAPSHOT.
Left and right movement name the rendered character reached.  Word movement
returns the exact rendered span crossed.  Up and down movement return the
resulting rendered input or history row without its observed prompt prefix."
  (when-let* ((navigation (plist-get diff :navigation))
              ((not (plist-get navigation :ambiguous)))
              ((or (not (plist-get snapshot :alternate-screen))
                   (plist-get diff :history-start)
                   (emacsvox-eat--alternate-horizontal-p navigation diff snapshot)))
              ((not (plist-get diff :size-changed)))
              ((not (plist-get diff :alternate-screen-changed)))
              (direction (plist-get navigation :direction))
              (old-row (plist-get navigation :cursor-row))
              (old-column (emacsvox-eat--navigation-coordinate navigation :cursor-column))
              (new-row (plist-get snapshot :cursor-row))
              (new-column (emacsvox-eat--navigation-coordinate snapshot :cursor-column)))
    (pcase direction
      ((or 'left 'right 'forward 'backward)
       (when (and
              (plist-get diff :cursor-moved)
              (emacsvox-eat--coordinate-direction-p
               (if (memq direction '(left backward)) 'backward 'forward)
               old-row old-column new-row new-column))
         (let* ((text (plist-get snapshot :text))
                (offset (emacsvox-eat--navigation-coordinate snapshot :cursor-offset))
                (old-offset (emacsvox-eat--navigation-coordinate navigation :cursor-offset))
                (word-movement-p (eq (plist-get navigation :unit) 'word))
                (wrap-limit (plist-get navigation :wrap-limit))
                (word
                 (and word-movement-p
                      (integerp old-offset)
                      (integerp offset)
                      (<= 0 old-offset (length text))
                      (<= 0 offset (length text))
                      (< (min old-offset offset) (max old-offset offset))
                      (string-trim
                       (substring
                        text (min old-offset offset) (max old-offset offset)))))
                (character
                 (and (integerp offset)
                      (< -1 offset (length text))
                      (aref text offset))))
           (cond
            ((and word (not (string-empty-p word)))
             (emacsvox-eat--bounded-output
              (if (and wrap-limit (/= old-row new-row)
                       (not (plist-get diff :text-changed))
                       (<= (min old-row wrap-limit) new-row (max old-row wrap-limit)))
                  (list (string-replace "\n" "" word))
                (emacsvox-eat--split-screen-rows word))))
            (word-movement-p nil)
            ;; A tmux status line below the input adds a row separator
            ;; even when the command ends at the cursor.
            ((or (plist-get snapshot :cursor-past-margin)
                 (and (integerp offset) (= offset (length text)))
                 (and (plist-get snapshot :alternate-screen) (eq character ?\n)))
             "End of terminal row")
            (character
             (or (tts-char-to-speech character)
                 (char-to-string character)))))))
      ((or 'up 'down)
       (when-let* ((rows (plist-get snapshot :rows))
                   ((< -1 new-row (length rows)))
                   (row-text (nth new-row rows))
                   (old-rows (plist-get diff :old-rows))
                   (old-row-text
                    (and (integerp old-row)
                         (< -1 old-row (length old-rows))
                         (nth old-row old-rows)))
                   (input-row-offset (or (plist-get diff :history-start)
                                         (plist-get navigation :input-row-offset)))
                   (input-start-row (if (plist-get diff :history-start) new-row
                                      (plist-get navigation :input-start-row)))
                   ((or
                     (and
                      (plist-get diff :cursor-moved)
                      (emacsvox-eat--coordinate-direction-p
                       direction old-row old-column new-row new-column))
                     (not (equal old-row-text row-text)))))
         (let ((input
                (if (and (integerp input-start-row)
                         (= input-start-row old-row new-row)
                         (integerp input-row-offset)
                         (<= 0 input-row-offset (length row-text)))
                    (substring row-text input-row-offset)
                  row-text)))
           (or (emacsvox-eat--bounded-output (list input))
               "Empty terminal input")))))))

(defun emacsvox-eat--present-main-screen-navigation (diff snapshot)
  "Present observed terminal editing movement in DIFF and SNAPSHOT."
  (when-let* ((content
               (emacsvox-eat--main-screen-navigation-text diff snapshot)))
    (emacsvox-eat--diagnose-output 'presentation-selected 'input-movement)
    (emacsvox-eat--submit
     content
     (emacsvox-eat--facts
      'command-input 'focus-entered 'command-navigation
      '(:command-input-origin current))
     'navigation nil 'replaceable
     (emacsvox-eat--terminal-delivery-key 'main-navigation))
    t))

(defun emacsvox-eat--automatic-focus-p (focus)
  "Return non-nil when FOCUS has enough evidence for automatic speech."
  (or (eq (plist-get focus :kind) 'cursor-row)
      (and (eq (plist-get focus :kind) 'highlight)
           (eq (plist-get focus :confidence) 'high))))

(defun emacsvox-eat--present-likely-focus (focus)
  "Present non-repeated FOCUS as replaceable terminal navigation."
  (let ((identity (plist-get focus :identity)))
    (when (and (emacsvox-eat--automatic-focus-p focus)
               identity
               (not
                (equal identity
                       emacsvox-eat--last-focus-presentation-identity)))
      (emacsvox-eat--diagnose-output 'presentation-selected 'focus)
      (emacsvox-eat--submit
       (format
        (if (eq (plist-get focus :kind) 'highlight)
            "Highlight: %s"
          "Terminal row: %s")
        (plist-get focus :text))
       (emacsvox-eat--facts
        'command-output 'focus-entered 'output-navigation)
       'navigation nil 'replaceable
       (emacsvox-eat--terminal-delivery-key 'focus))
      (setq emacsvox-eat--last-focus-presentation-identity identity)
      t)))

(provide 'emacsvox-eat-focus)
;;; emacsvox-eat-focus.el ends here
