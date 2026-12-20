;;; emacsvox-eat-layout.el --- Locate the active EAT terminal pane -*- lexical-binding: t; -*-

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

;; Work only with rendered, redacted cells.  A pane has its own coordinates.
;; Keep the complete terminal separately for explicit screen review.

;;; Code:

(require 'emacsvox-eat-screen)
(eval-when-compile (require 'cl-lib))

(declare-function tts-char-to-speech "tts-speak" (char))
(declare-function ems-canonicalize-key-description "emacsvox-advice-help" (desc))

(defun emacsvox-eat--mux-key-name (key)
  "Name a printed KEY with the ordinary Emacsvox key reader."
  (cond ((fboundp 'ems-canonicalize-key-description) (ems-canonicalize-key-description key))
        ((and (length= key 1) (fboundp 'tts-char-to-speech))
         (string-trim (tts-char-to-speech (aref key 0))))
        (t key)))

(defun emacsvox-eat--pane-screen (screen layer &optional purpose)
  "Extract the rows, styles and relative cursor in LAYER of SCREEN.
Bounds are half open and measured in terminal cells.  Trailing padding
before a vertical border is outside the input.  Keep spaces up to the
cursor and never copy styles from a neighbouring pane.  PURPOSE
`nested' retains status line padding.  Use `document' only with verified
bounds when a separate field holds the cursor.  It omits the cursor."
  (pcase-let* ((`(,_ ,_ ,top ,left ,bottom ,right) layer)
               (row (unless (eq purpose 'document) (plist-get screen :cursor-row)))
               (column (plist-get screen :cursor-column))
               (styles (plist-get screen :styles))
               (starts (emacsvox-eat--row-start-offsets (plist-get screen :text)))
               (source (nthcdr top (plist-get screen :rows)))
               (pos 0) (lines nil) (runs nil) (cursor nil))
    (catch 'invalid
      (unless (or (eq purpose 'document) (and (<= top row (1- bottom)) (<= left column right)))
        (throw 'invalid nil))
      (cl-loop for y from top below bottom
               ;; EAT can omit trailing empty rows below a top caption.
               for line = (or (pop source) "")
               for begin = (if (< y (length starts)) (aref starts y) (length (plist-get screen :text)))
               for a = (emacsvox-eat--column-index line left)
               for b = (emacsvox-eat--column-index line right)
               do
               (unless (and a b) (throw 'invalid nil))
               (let* ((raw (substring line a b))
                      (offset (and row (= y row) (- (plist-get screen :cursor-offset) begin a)))
                      (trim (if (or purpose (= right (car (plist-get screen :size)))
                                    (and (emacsvox-eat--caption-window raw)
                                         (emacsvox-eat--inverse-range-p screen (+ begin a) (+ begin b))))
                                (length raw)
                              (length (string-trim-right raw))))
                      (len (max trim (or offset 0))))
                 (when offset
                   (unless (<= 0 offset (length raw)) (throw 'invalid nil))
                   ;; After painting the last cell, tmux can leave a hidden
                   ;; cursor on the divider. A visible cursor there still
                   ;; needs a full highlighted prompt. Exclude the divider.
                   (when (= column right)
                     (unless (and (eq (car layer) 'tmux) (= row (1- bottom))
                                  (= offset (length raw)) (= (string-width raw) (- right left))
                                  (or (emacsvox-eat--inverse-range-p screen (+ begin a) (+ begin b))
                                      (and (eq (plist-get screen :cursor-type) :invisible)
                                           (emacsvox-eat--identified-window-p (cadr layer))
                                           (< right (car (plist-get screen :size))))))
                       (throw 'invalid nil)))
                   (setq cursor (+ pos offset)))
                 (push (substring raw 0 len) lines)
                 (let ((start (+ begin a)) (end (+ begin a len)))
                   (while (and styles (<= (cadar styles) start)) (pop styles))
                   (cl-loop for (from to face) in styles while (< from end)
                            for lo = (max start from) for hi = (min end to)
                            when (< lo hi)
                            do (push (list (+ pos (- lo start)) (+ pos (- hi start)) face) runs)))
                 (cl-incf pos (1+ len))))
      (setq lines (nreverse lines))
      (let ((view (copy-sequence screen))
            (fields (list :rows lines :text (string-join lines "\n") :styles (nreverse runs)
                          :size (cons (- right left) (- bottom top))
                          :cursor-row (and row (- row top)) :cursor-column (and row (- column left))
                          :cursor-offset cursor
                          :layout (append (plist-get screen :layout) (list layer)))))
        (while fields
          (setq view (plist-put view (pop fields) (pop fields))))
        view))))

(defun emacsvox-eat--identified-window-p (id)
  "Whether ID identifies an active window, even when the title changes."
  (pcase id
    (`(tmux ,_ ,(pred stringp)) t)
    (`(screen ,(pred stringp)) t)))

(defun emacsvox-eat--alternate-feedback-p (policy area)
  "Whether POLICY allows speech inside the active terminal AREA.
Automatic needs a window identity.  A partial clock, a hidden status
line or a box drawn in a document cannot enable speech on its own."
  (and (not (memq (caar (plist-get area :layout)) '(uncertain multiplexer)))
       (or (eq policy t)
           (and (eq policy 'automatic)
                (or (emacsvox-eat--identified-window-p (plist-get area :window))
                    (seq-some (lambda (layer) (emacsvox-eat--identified-window-p (cadr layer)))
                              (plist-get area :layout)))))))

(defun emacsvox-eat--display-policy-p (policy screen)
  "Check POLICY against the status row and enclosing panes in SCREEN."
  (emacsvox-eat--alternate-feedback-p
   policy (and (plist-get screen :alternate-screen) (plist-get screen :size)
               (emacsvox-eat--application-area screen))))

(defun emacsvox-eat--border-columns (line)
  "Return the display columns of potential tmux dividers in LINE."
  (let ((pos 0) (column 0) columns)
    (while (string-match "[│┃║┼┤├╬╣╠]" line pos)
      (cl-incf column (string-width (substring line pos (match-beginning 0))))
      (push column columns)
      (setq pos (match-end 0))
      (cl-incf column))
    (nreverse columns)))

(defun emacsvox-eat--tmux-columns (lines)
  "Find vertical borders that continue through every row of LINES."
  (let ((columns (emacsvox-eat--border-columns (car lines))))
    (while (and columns (setq lines (cdr lines)))
      (let ((more (emacsvox-eat--border-columns (car lines))))
        (setq columns (seq-filter (lambda (x) (memq x more)) columns))))
    columns))

(defun emacsvox-eat--tmux-horizontal-border-p (line width)
  "Whether LINE is a horizontal divider spanning WIDTH cells."
  (and (string-match-p (rx string-start (+ (any "─━═┬┴┼╦╩╬")) string-end) line)
       (= (string-width line) width)))

(defun emacsvox-eat--screen-columns (screen lines top caption starts)
  "Locate GNU Screen borders in LINES beside a confirmed CAPTION.
They are inverse spaces at one column on every row.  Require a caption
on each side.  A highlighted space in a file is insufficient."
  (when (emacsvox-eat--shared-caption-p caption)
    (let ((pos 0) (first (car lines)) columns)
      (while (string-match " " first pos)
        (let* ((index (match-beginning 0))
               (x (string-width (substring first 0 index)))
               (cut (emacsvox-eat--column-index caption x)))
          (setq pos (1+ index))
          (when (and cut (< cut (1- (length caption)))
                     (= (aref caption cut) ?\s)
                     (let ((left (substring caption 0 cut)) (right (substring caption (1+ cut))))
                       (and (or (emacsvox-eat--caption-window left)
                                (emacsvox-eat--empty-caption-p left))
                            (or (emacsvox-eat--caption-window right)
                                (emacsvox-eat--empty-caption-p right))))
                     (cl-loop for line in lines for y from top
                              for i = (emacsvox-eat--column-index line x)
                              always (and i (< i (length line)) (= (aref line i) ?\s)
                                          (let ((offset (+ (aref starts y) i)))
                                            (emacsvox-eat--inverse-range-p
                                             screen offset (1+ offset))))))
            (push x columns))))
      (nreverse columns))))

(defun emacsvox-eat--measurement-row-p (text left above)
  "Check two decimal fields in TEXT against a percentage heading ABOVE.
TEXT begins at display column LEFT. A window title can include numbers
too, so require both fields to align with the same heading row."
  (when (string-match
         (rx (+ blank) (group (+ digit) (any ".,") (+ digit))
             (+ blank) (group (+ digit) (any ".,") (+ digit)) blank)
         text)
    (let ((columns (mapcar (lambda (end) (+ left (1- (string-width (substring text 0 end)))))
                           (list (match-end 1) (match-end 2)))))
      (seq-some
       (lambda (line)
         (and (string-search "%" line)
              (cl-every (lambda (column)
                          (when-let* ((i (emacsvox-eat--column-index line column)))
                            (and (< i (length line)) (eq (aref line i) ?%))))
                        columns)))
       above))))

(defun emacsvox-eat--screen-column-caption (screen line row starts top left right)
  "Test for a caption from LEFT to RIGHT within a confirmed Screen column.
Use STARTS to check the full inverse span of LINE at ROW in SCREEN.
Look for a table heading only as far back as the current region's TOP."
  (when-let* ((a (emacsvox-eat--column-index line left))
              (b (emacsvox-eat--column-index line right))
              ((< a b))
              (start (aref starts row))
              (text (substring line a b)))
    (and (or (emacsvox-eat--caption-window text) (emacsvox-eat--empty-caption-p text))
         (= (string-width text) (- right left))
         (emacsvox-eat--inverse-range-p screen (+ start a) (+ start b))
         (not (emacsvox-eat--measurement-row-p text left (seq-subseq (plist-get screen :rows) top row))))))

(defun emacsvox-eat--pane-layer (screen area &optional row column)
  "Identify the rectangle at ROW and COLUMN inside AREA of SCREEN.
Default to the cursor.  Layout review can inspect other regions.
Use only complete borders. Screen captions can be above or below the
region. Return `uncertain' for a shared caption with no reliable cut."
  (when-let* ((size (plist-get screen :size))
              (width (car size))
              (rows (plist-get screen :rows))
              (row (or row (plist-get screen :cursor-row)))
              (col (or column (plist-get screen :cursor-column)))
              (top (plist-get area :top))
              (bottom (plist-get area :bottom))
              ((<= top row (1- bottom))))
    (let* ((id (plist-get area :window))
           (gnu (eq (car id) 'screen))
           (above (and gnu (= top 1)))
           (starts (and gnu (emacsvox-eat--row-start-offsets (plist-get screen :text))))
           (left 0) (right width) divided)
      (cl-loop for line in (nthcdr top rows) for y from top below bottom
               when (if gnu
                        (emacsvox-eat--screen-column-caption screen line y starts top 0 width)
                      (emacsvox-eat--tmux-horizontal-border-p line width))
               do (setq divided t)
               (if (< y row) (setq top (1+ y)) (setq bottom y) (cl-return)))
      (when (<= top row (1- bottom))
        (let* ((lines (seq-take (nthcdr top rows) (- bottom top)))
               (caption (and gnu (nth (if above (1- top) bottom) rows)))
               (columns (and (>= (length lines) 2) (= (length lines) (- bottom top))
                             (if caption (emacsvox-eat--screen-columns screen lines top caption starts)
                               (emacsvox-eat--tmux-columns lines)))))
          (dolist (x columns)
            (if (< x col) (setq left (1+ x)) (setq right (min x right))))
          ;; A later horizontal split can divide just one column.  Its
          ;; caption stops at the vertical border, unlike a whole row.
          (when (and gnu columns)
            (cl-loop for line in lines for y from top
                     when (emacsvox-eat--screen-column-caption screen line y starts top left right)
                     do (if (< y row) (setq top (1+ y)) (setq bottom y) (cl-return)))
            (setq caption (nth (if above (1- top) bottom) rows)))
          (cond
           ((not (and (<= top row (1- bottom)) (<= left col (if gnu (1- right) right)))) 'uncertain)
           (caption
            (let* ((a (emacsvox-eat--column-index caption left))
                   (b (emacsvox-eat--column-index caption right))
                   (title (and a b (substring caption a b)))
                   (number (and title (emacsvox-eat--caption-window title))))
              (cond
               ((or (not title) (emacsvox-eat--shared-caption-p title)
                    (not (or number (emacsvox-eat--empty-caption-p title))))
                'uncertain)
               ((or divided columns)
                (list 'screen (list 'screen number) top left bottom right)))))
           ((or divided columns) (list 'tmux id top left bottom right))))))))

(defun emacsvox-eat--multiplexer-controls-p (screen area)
  "Whether a window chooser or command prompt owns SCREEN in AREA."
  (let* ((rows (plist-get screen :rows))
         (window (car (plist-get area :window)))
         (row (plist-get screen :cursor-row))
         (line (nth row rows))
         (first (nth (plist-get area :top) rows))
         (last (1- (plist-get area :bottom))))
    (or (and (eq window 'tmux) first
             (string-match-p (rx string-start "(" (+ digit) ")" blank (any "+-") blank)
                             first)
             (string-search ":[tmux]*" (emacsvox-eat--area-status-row screen area)))
        (and (string-match-p (rx string-start (* blank) "Num" (+ blank) "Name"
                                 (+ blank) "Flags" (* blank) string-end) (car rows))
             line (emacsvox-eat--screen-caption screen line (emacsvox-eat--snapshot-row-start screen row)))
        ;; The default command prompt in both programs is an inverse
        ;; colon. A regular less navigation prompt is unstyled.
        (and (= row last) line (string-prefix-p ":" line)
             (or (eq window 'screen)
                 (= (string-width line) (car (plist-get screen :size))))
             (when-let* ((start (emacsvox-eat--snapshot-row-start screen row)))
               (emacsvox-eat--inverse-range-p screen start (1+ start)))))))

(defun emacsvox-eat--next-layer (screen &optional geometry-only)
  "Find a split or a second application boundary in redacted SCREEN.
Keep a solitary outer line for the ordinary application area checks.
Peel adjacent lines one at a time so each window has its own identity.
GEOMETRY-ONLY checks enclosing panes while a control obscures an inner
bar.  It must never supply application text."
  (let* ((area (emacsvox-eat--application-area screen))
         (id (plist-get area :window))
         (top (plist-get area :top))
         (bottom (plist-get area :bottom))
         (width (car (plist-get screen :size)))
         (height (cdr (plist-get screen :size)))
         (rows (plist-get screen :rows)))
    (when (and (> height 2) rows (integerp (plist-get screen :cursor-row)))
      (or
       (and (not geometry-only) (emacsvox-eat--multiplexer-controls-p screen area) 'multiplexer)
       (and (plist-get area :inner-top)
            (or (emacsvox-eat--pane-layer screen area)
                (list (car id) id 0 0 bottom width)))
       ;; A Screen caption at the bottom can belong to just the lower
       ;; pane of a tmux window with a status bar at the top.
       (and (> top 0) (< bottom height)
            (or (and (eq (car id) 'tmux)
                     (emacsvox-eat--screen-caption screen (nth bottom rows))
                     (emacsvox-eat--pane-layer screen (plist-put (copy-sequence area) :bottom height)))
                (list (car id) id 1 0 height width)))
       (and (or (eq (car id) 'screen) (string-match-p "[│┃║─━═]" (plist-get screen :text)))
            (emacsvox-eat--pane-layer screen area))
       (when (or (> top 0) (< bottom height))
         (let* ((y (if (> top 0) top (1- bottom)))
                (line (nth y rows)))
           (and line
                (or (emacsvox-eat--tmux-window line)
                    (and (or (eq (car id) 'tmux) (emacsvox-eat--caption-window line))
                         (emacsvox-eat--screen-caption
                          screen line (emacsvox-eat--snapshot-row-start screen y))))
                (list (or (car id) 'status) id top 0 bottom width))))))))

(defun emacsvox-eat--control-views (raw control geometry)
  "Return a control and its geometry as one proposed pair of views.
Keep CONTROL on the active view and only GEOMETRY on the full RAW
display used by layout review.  Never edit the preceding display."
  (list :active (plist-put (emacsvox-eat--unresolved-view raw 'multiplexer) :mux-control control)
        :outer (plist-put (copy-sequence raw) :mux-control geometry)))

(defun emacsvox-eat--with-view-property (views key value)
  "Return VIEWS with KEY set to VALUE in a new active view."
  (plist-put (copy-sequence views) :active
             (plist-put (copy-sequence (plist-get views :active)) key value)))

(defun emacsvox-eat--unresolved-view (screen reason)
  "Retain no automatic text while REASON prevents identifying a region in SCREEN."
  (list :generation (plist-get screen :generation) :alternate-screen t
        :size '(1 . 1) :text "" :rows '("") :cursor-type :invisible
        :cursor-offset 0 :cursor-row 0 :cursor-column 0
        :layout (list (list reason nil 0 0 1 1))))

(defun emacsvox-eat--active-screen (screen &optional geometry-only)
  "Follow complete boundaries from SCREEN to the innermost active region.
A failed cut must never widen the text available to automatic feedback.
Use GEOMETRY-ONLY solely to validate enclosing rectangles."
  (let ((view screen) layer)
    (when (plist-get screen :alternate-screen)
      (while (setq layer (emacsvox-eat--next-layer view geometry-only))
        (setq view (or (and (consp layer) (< (length (plist-get view :layout)) 8)
                            (emacsvox-eat--pane-screen view layer))
                       (emacsvox-eat--unresolved-view
                        screen (if (eq layer 'multiplexer) layer 'uncertain))))))
    view))

(defun emacsvox-eat--tmux-status-address (previous screen)
  "Locate the status row of PREVIOUS on a compatible SCREEN.
Keep its window identity through a series of notices and prompts."
  (when-let* (((and (plist-get previous :alternate-screen) (plist-get screen :alternate-screen)))
              ((equal (plist-get previous :generation) (plist-get screen :generation)))
              ((equal (plist-get previous :size) (plist-get screen :size))))
    (or (let ((control (plist-get previous :mux-control)))
          (and (not (plist-get control :parents)) (not (eq (plist-get control :tool) 'screen)) control))
        (when-let* ((area (emacsvox-eat--application-area previous))
                    (id (plist-get area :window))
                    ((eq (car id) 'tmux)) ((emacsvox-eat--identified-window-p id)))
          (list :row (if (zerop (plist-get area :top)) (plist-get area :bottom) 0)
                :window id)))))

(defun emacsvox-eat--tmux-status-line (screen row)
  "Return a full-width, unconcealed status line of SCREEN at ROW."
  (when-let* ((line (nth row (plist-get screen :rows)))
              ((= (string-width line) (car (plist-get screen :size))))
              (start (emacsvox-eat--snapshot-row-start screen row))
              ((not (emacsvox-eat--snapshot-range-concealed-p screen start (+ start (length line))))))
    line))

(defun emacsvox-eat--tmux-notice-content (text id control)
  "Recognise a complete tmux message in TEXT replacing window ID.
CONTROL identifies a prompt that expects a particular reply.  Never
read arbitrary text simply because it appeared in the status row."
  (let (case-fold-search)
    (cond
     ((or (member text '("No next window" "No previous window" "No last window" "No last pane"
                         "No buffer" "Can't find next session" "Can't find previous session"
                         "Can't find last session" "No current client" "No marked pane"
                         "Pane too small" "No space for new pane"))
          (string-match-p (rx string-start "Can't find " (or "window" "pane") ": " (+ digit) string-end) text))
      (list text 'warn-user))
     ((and (eq control 'key)
           (string-match-p (rx string-start (or "C-b " "Unknown key: ") (+ nonl) string-end) text))
      (list (emacsvox-eat--sanitize-metadata-value text) (if (string-prefix-p "C-b " text) 'help 'warn-user)))
     ((and (memq control '(command find-window move-window index rename-session rename-window))
           (string-match-p (rx string-start (or "Unknown command:" "Syntax error" "Bad window index"
                                               "Can't find window:" "Window not found:" "No windows matching"
                                               "Duplicate session:" "Index in use:" "Ambiguous command:")) text))
      (list (emacsvox-eat--sanitize-metadata-value text) 'warn-user))
     ((and (string-match
            (rx string-start "[" (group (+ (not (any "]")))) "] " (group (+ digit)) ":"
                (group (+ nonl)) ", current pane " (group (+ digit)) " - (" (= 2 digit) ":" (= 2 digit)
                (optional " " (= 2 digit) "-" (= 3 alpha) "-" (= 2 digit)) ")" string-end) text)
           (equal (match-string 1 text) (cadr id)) (equal (match-string 2 text) (caddr id)))
      (list (format "Window %s, %s, pane %s" (caddr id) (match-string 3 text) (match-string 4 text)) 'item)))))

(defun emacsvox-eat--tmux-window-notice (previous screen)
  "Return the row, window identity, message and cue for a known notice.
tmux hides the cursor and covers the bar from PREVIOUS briefly."
  (when-let* (((eq (plist-get screen :cursor-type) :invisible))
              (address (emacsvox-eat--tmux-status-address previous screen))
              (id (plist-get address :window)) (row (plist-get address :row))
              (line (emacsvox-eat--tmux-status-line screen row))
              (notice (emacsvox-eat--tmux-notice-content
                       (string-trim-right line) id (plist-get address :kind))))
    (append (list row id) notice)))

(defun emacsvox-eat--bottom-owner (previous)
  "Identify the program already using the bottom edge of PREVIOUS.
When both edges carry a status line, their order can only be learned
from the earlier layout.  A prompt may temporarily cover either bar."
  (let* ((control (plist-get previous :mux-control))
         (location (car (or (plist-get control :parents) (plist-get control :origin)))))
    (cond
     (location (when (zerop (car (cadr location))) (caar location)))
     ((plist-get control :row) (unless (zerop (plist-get control :row)) 'tmux))
     (t (let ((area (emacsvox-eat--application-area previous)))
          (when (zerop (plist-get area :top)) (car (plist-get area :window))))))))

(defun emacsvox-eat--layout-views (raw &optional direct previous)
  "Return the active and outer views of RAW without changing PREVIOUS.
DIRECT means a confirmed application owns the entire display.
PREVIOUS identifies a status bar temporarily covered by a notice."
  (when-let* ((previous) ((not direct))
              (notice (emacsvox-eat--tmux-window-notice previous raw)))
    (setq raw (plist-put (copy-sequence raw) :tmux-notice notice)))
  (when-let* ((previous) ((not direct)) ((plist-get raw :alternate-screen))
              ((plist-get previous :alternate-screen))
              ((equal (plist-get previous :generation) (plist-get raw :generation)))
              (size (plist-get raw :size)) ((equal size (plist-get previous :size)))
              (area (emacsvox-eat--application-area raw))
              ((and (> (plist-get area :top) 0) (< (plist-get area :bottom) (cdr size))))
              (owner (emacsvox-eat--bottom-owner previous)))
    (setq raw (plist-put (copy-sequence raw) :outer-bottom owner)))
  ;; After splitting one column, both lower captions can be empty
  ;; while a numbered caption spans only part of a row above them.
  ;; Only follow that arrangement from a known Screen display. The
  ;; pane reader still requires a continuous vertical separator.
  (when-let* ((previous) ((not direct)) ((plist-get raw :alternate-screen))
              ((equal (plist-get previous :generation) (plist-get raw :generation)))
              (size (plist-get raw :size))
              ((equal (plist-get previous :size) size))
              (line (nth (1- (cdr size)) (plist-get raw :rows)))
              ((string-match-p (rx string-start (* blank) "--" (+ (seq (+ blank) "--"))
                                   (* blank) string-end) line))
              ((or (eq (plist-get (plist-get previous :mux-control) :tool) 'screen)
                   (eq (car (plist-get (emacsvox-eat--application-area previous) :window)) 'screen))))
    (setq raw (plist-put (copy-sequence raw) :screen-empty-captions t)))
  (let ((view (if direct raw (emacsvox-eat--active-screen raw))))
    (list :active view :outer (unless (eq raw view) raw))))

(defun emacsvox-eat--tmux-dividers (screen bounds)
  "Count horizontal and vertical dividers crossing the axes of BOUNDS.
Only compare counts along the unchanged dimension of a possible split."
  (pcase-let ((`(,top ,left ,bottom ,right) bounds)
              (rows (plist-get screen :rows)))
    (cons (cl-count-if
           (lambda (row)
             (and (string-match-p "[─━═]" row)
                  (emacsvox-eat--tmux-horizontal-border-p
                   (truncate-string-to-width row right left) (- right left))))
           rows)
          (length (emacsvox-eat--tmux-columns (seq-take (nthcdr top rows) (- bottom top)))))))

(defun emacsvox-eat--window-title (screen area id bounds)
  "Read the visible title for ID in BOUNDS from the settled SCREEN.
A tmux status line covers AREA.  GNU Screen gives each region its
own caption.  Exclude padding, neighbouring titles and hidden text."
  (let* ((tmux (eq (car id) 'tmux))
         (row (if tmux
                  (if (zerop (plist-get area :top)) (plist-get area :bottom) 0)
                (if (zerop (plist-get area :top)) (nth 2 bounds) (1- (car bounds)))))
         (line (nth row (plist-get screen :rows))))
    (when-let* ((line)
                (start (emacsvox-eat--snapshot-row-start screen row))
                (span
                 (if tmux
                     (and (equal id (plist-get area :window))
                          (cddr (emacsvox-eat--tmux-current-field line)))
                   (when-let* ((left (emacsvox-eat--column-index line (nth 1 bounds)))
                               (right (emacsvox-eat--column-index line (nth 3 bounds)))
                               (caption (substring line left right))
                               ((string-match (rx string-start (* blank) (group (+ digit)) (+ blank)) caption))
                               ((equal (cadr id) (match-string 1 caption))))
                     (list (+ left (match-end 0)) right))))
                (a (car span)) (b (cadr span))
                ((not (emacsvox-eat--snapshot-range-concealed-p screen (+ start a) (+ start b))))
                (name (emacsvox-eat--sanitize-metadata-value (string-trim (substring line a b))))
                ((not (string-empty-p name))))
      name)))

(defun emacsvox-eat--tmux-zoomed-p (screen area)
  "Check the active window flags in AREA of SCREEN for tmux zoom."
  (when-let* ((line (emacsvox-eat--area-status-row screen area))
              (field (emacsvox-eat--tmux-current-field line)))
    (string-match-p (rx string-start "*" (* (any "!#~M-")) "Z")
                    (substring line (nth 3 field)))))

(defun emacsvox-eat--tmux-rectangles (rows bounds depth)
  "Find visible tmux panes in BOUNDS of ROWS at split DEPTH.
Cut along complete dividers first.  A partial divider in a T-shaped
split spans the smaller rectangle on the next pass."
  (pcase-let* ((`(,top ,left ,bottom ,right) bounds)
               (lines
                (cl-loop for line in (nthcdr top rows) repeat (- bottom top)
                         for a = (emacsvox-eat--column-index line left)
                         for b = (emacsvox-eat--column-index line right)
                         unless (and a b) do (throw 'uncertain nil)
                         collect (substring line a b)))
               (horizontal
                (cl-loop for line in lines for y from top
                         when (emacsvox-eat--tmux-horizontal-border-p line (- right left))
                         collect y))
               (cuts (or horizontal
                         (and (>= (length lines) 2) (= (length lines) (- bottom top))
                              (mapcar (lambda (x) (+ left x)) (emacsvox-eat--tmux-columns lines))))))
    (cond
     ((null cuts) (list bounds))
     ((>= depth 8) (throw 'uncertain nil))
     (t
      (cl-loop with start = (if horizontal top left)
               for end in (append cuts (list (if horizontal bottom right)))
               unless (< start end) do (throw 'uncertain nil)
               append (emacsvox-eat--tmux-rectangles
                       rows (if horizontal (list start left end right) (list top start bottom end))
                       (1+ depth))
               do (setq start (1+ end)))))))

(defun emacsvox-eat--screen-regions (screen area window)
  "Follow numbered captions across WINDOW in AREA of GNU Screen SCREEN."
  (pcase-let ((`(,row ,left ,bottom ,right) window) (regions nil))
    (while (< row bottom)
      (let ((col left) end)
        (while (< col right)
          (let ((layer (emacsvox-eat--pane-layer screen area row col)))
            (unless (and (eq (car-safe layer) 'screen)
                         (<= (nth 2 layer) row) (= (nth 3 layer) col)
                         (< row (nth 4 layer)) (< col (nth 5 layer)))
              (throw 'uncertain nil))
            ;; Visit the shortest band first and count each spanning
            ;; region only on the band where it starts.
            (when (= (nth 2 layer) row)
              (push (list (cddr layer) (cadr layer)
                          (emacsvox-eat--window-title screen area (cadr layer) (cddr layer)))
                    regions))
            (setq end (min (or end bottom) (nth 4 layer)) col (1+ (nth 5 layer)))))
        (setq row (1+ end))))
    (nreverse regions)))

(defun emacsvox-eat--label-regions (regions window tool)
  "Label fresh REGIONS of WINDOW for TOOL, numbering repeated positions.
The ordinal counts matching labels in display order.  It is independent
of the indices assigned by the multiplexer."
  (let ((groups (make-hash-table :test #'equal)))
    (dolist (region regions)
      (push region (gethash (emacsvox-eat--region-name window (car region) tool) groups)))
    (maphash
     (lambda (name group)
       (cl-loop with count = (length group) for region in group for i downfrom count
                do (push (if (= count 1) name (format "%s %d of %d" name i count))
                         (cdr region))))
     groups)
    regions))

(defun emacsvox-eat--visible-regions (screen area id window bounds)
  "List visible rectangles and position labels in display order in WINDOW.
Include separate region identities and titles for GNU Screen.  Require
the same focused BOUNDS and ID as automatic feedback in AREA of SCREEN."
  (catch 'uncertain
    (let ((regions
           (if (eq (car id) 'screen)
               (emacsvox-eat--screen-regions screen area window)
             (mapcar #'list
                     (sort (emacsvox-eat--tmux-rectangles (plist-get screen :rows) window 0)
                           (lambda (a b) (or (< (car a) (car b))
                                             (and (= (car a) (car b)) (< (cadr a) (cadr b))))))))))
      (when-let* ((focus (assoc bounds regions))
                  ((or (null (cdr focus)) (equal id (cadr focus)))))
        (emacsvox-eat--label-regions regions window (car id))))))

(defun emacsvox-eat--window-locations (view outer &optional titles)
  "Return active windows from OUTER down to VIEW, in outside-in order.
Each entry gives identity, usable window, focused bounds, tmux divider
counts or `zoomed', optional title and visible regions.  Request TITLES
only at presentation time for tmux pane labels and the active window
title.  Use `layout' to include other GNU Screen captions in review.
Several cuts through a T-shaped tmux split belong to one window."
  (let ((layers (plist-get view :layout))
        (screen (and (plist-get view :alternate-screen) (or outer view)))
        locations)
    (while screen
      (let* ((area (emacsvox-eat--application-area screen))
             (layer (pop layers))
             (id (if layer (cadr layer) (plist-get area :window)))
             (top (plist-get area :top))
             (bottom (plist-get area :bottom))
             (width (car (plist-get screen :size))))
        (if (not (and (or (emacsvox-eat--identified-window-p id)
                          (and layer (equal id '(screen nil))))
                      (<= top (plist-get screen :cursor-row) (1- bottom))))
            (setq screen nil)
          ;; A status at the other end belongs to a nested application.
          (when (and layer (> top 0) (< bottom (cdr (plist-get screen :size))))
            (setq bottom (cdr (plist-get screen :size))))
          (let* ((window (list top 0 bottom width))
                 (bounds (or (cddr layer) window))
                 (tmux (eq (car id) 'tmux))
                 (next (and layer (if layers (emacsvox-eat--pane-screen screen layer) view))))
            (while (and tmux (eq (caar layers) 'tmux) (not (cadar layers)))
              (let ((cut (pop layers)))
                (pcase-let ((`(,y ,x ,_ ,_) bounds) (`(,a ,b ,c ,d) (cddr cut)))
                  (setq bounds (list (+ y a) (+ x b) (+ y c) (+ x d))
                        next (if layers (emacsvox-eat--pane-screen next cut) view)))))
            (push (list id window bounds
                        ;; Restoring a zoomed pane reveals existing dividers.
                        (when tmux
                          (cond ((emacsvox-eat--tmux-zoomed-p screen area) 'zoomed)
                                ((equal bounds window) '(0 . 0))
                                (t (emacsvox-eat--tmux-dividers screen bounds))))
                        (and titles (emacsvox-eat--identified-window-p id)
                             (emacsvox-eat--window-title screen area id bounds))
                        (and titles (or tmux (eq titles 'layout)) (not (equal bounds window))
                             (emacsvox-eat--visible-regions screen area id window bounds)))
                  locations)
            (setq screen next)))))
    (nreverse locations)))

(defun emacsvox-eat--mux-path (context)
  "Return the path from the outermost window to CONTEXT's local origin."
  (append (plist-get context :parents) (plist-get context :origin)))

(defun emacsvox-eat--mux-prefix-current-p (prefix generation path)
  "Check that PREFIX still addresses the same windows in GENERATION and PATH."
  (and (equal (car prefix) generation)
       (equal (cdr prefix) (seq-take path (length (cdr prefix))))))

(defun emacsvox-eat--mux-inside (raw parents)
  "Return the local display inside PARENTS if RAW still confirms every cut.
An inner prompt can cover its own status bar.  It cannot identify an
enclosing pane.  Compare the path again before extracting any text."
  (when (and raw (or (not parents)
                     (let* ((view (emacsvox-eat--active-screen raw t))
                            (path (emacsvox-eat--window-locations view raw)))
                       (equal parents (seq-take path (length parents))))))
    (catch 'invalid
      (dolist (parent parents)
        (let ((layer (append (list (caar parent) (car parent)) (nth 2 parent))))
          (setq raw (or (emacsvox-eat--pane-screen raw layer 'nested) (throw 'invalid nil)))
          ;; The inner reader uses coordinates local to this rectangle.
          (dolist (property '(:layout :mux-control :tmux-notice :screen-empty-captions :outer-bottom))
            (setq raw (plist-put raw property nil)))))
      raw)))

(defun emacsvox-eat--region-name (window bounds tool)
  "Name the pane or region at BOUNDS within WINDOW for TOOL."
  (pcase-let ((`(,top ,left ,bottom ,right) window)
              (`(,y ,x ,end ,edge) bounds))
    (string-join
     (delq nil (list (cond ((and (= top y) (= end bottom)) nil)
                           ((= top y) "top") ((= end bottom) "bottom") (t "middle"))
                     (cond ((and (= left x) (= edge right)) nil)
                           ((= left x) "left") ((= edge right) "right") (t "centre"))
                     (if (eq tool 'tmux) "pane" "region")))
     " ")))

(defun emacsvox-eat--mux-name (tool)
  "Return the spoken name of a recognised multiplexer TOOL."
  (pcase tool ('tmux "tmux") ('screen "GNU Screen")))

(defun emacsvox-eat--row-range-label (start end)
  "Return a human one-based row label for zero-based START through END."
  (if (= start end)
      (format "row %d" (1+ start))
    (format "rows %d through %d" (1+ start) (1+ end))))

(defun emacsvox-eat--layout-coordinates (bounds row column)
  "Describe BOUNDS relative to terminal offsets ROW and COLUMN."
  (pcase-let ((`(,top ,left ,bottom ,right) bounds))
    (concat ", " (emacsvox-eat--row-range-label (+ row top) (+ row bottom -1))
            (if (= (1+ left) right)
                (format ", column %d" (+ column right))
              (format ", columns %d through %d" (+ column left 1) (+ column right))))))

(defun emacsvox-eat--layout-window (location details row column)
  "Describe one LOCATION at ROW and COLUMN with optional coordinate DETAILS."
  (pcase-let* ((`(,id ,window ,focus ,dividers ,title ,regions) location)
               (tmux (eq (car id) 'tmux))
               (single (equal window focus)))
    (concat
     (emacsvox-eat--mux-name (car id))
     (when (and (or tmux single) (emacsvox-eat--identified-window-p id))
       (concat " window " (car (last id)) (when title (concat ", " title))))
     ". "
     (cond
      ((or single (eq dividers 'zoomed))
       (concat (cond ((eq dividers 'zoomed) "Zoomed pane")
                     ((equal id '(screen nil)) "One region, empty")
                     (tmux "One pane") (t "One region"))
               (when details (emacsvox-eat--layout-coordinates window row column)) "."))
      ((not regions) "Region boundaries uncertain.")
      (t
       (concat
        (format "%d %s. " (length regions) (if tmux "panes" "regions"))
        (mapconcat
         (lambda (region)
           (pcase-let ((`(,bounds ,label ,region-id ,name) region))
             (concat (upcase (substring label 0 1)) (substring label 1)
                     (unless tmux
                       (if (cadr region-id)
                           (concat ", window " (cadr region-id) (when name (concat ", " name)))
                         ", empty"))
                     (when (equal bounds focus) ", selected")
                     (when details (emacsvox-eat--layout-coordinates bounds row column))
                     ".")))
         regions " ")))))))

(defun emacsvox-eat--blank-location (screen control)
  "Return the location of a confirmed empty region in SCREEN for CONTROL."
  (pcase-let* ((`(,id ,window ,bounds) (car (plist-get control :origin)))
               (area (list :window id :top (car window) :bottom (nth 2 window)))
               (regions (unless (equal bounds window)
                          (emacsvox-eat--visible-regions screen area id window bounds))))
    (list id window bounds nil nil regions)))

(defun emacsvox-eat--layout-description (screen details &optional terminal)
  "Describe visible windows in retained SCREEN with optional DETAILS.
Only the selected path can expose a nested multiplexer.
TERMINAL can name the emulator on the main screen or in a direct application."
  (let* ((terminal (or terminal "Terminal"))
         (size (plist-get screen :size))
         (control (plist-get screen :mux-control))
         (parents (plist-get control :parents))
         (local (and parents (emacsvox-eat--mux-inside screen parents)))
         (direct (plist-get (plist-get screen :activity) :direct))
         (view (and size (not direct) (or (not control) local)
                    (emacsvox-eat--active-screen screen (and local t))))
         (locations (and view (emacsvox-eat--window-locations view screen 'layout)))
         (blank (and (eq (plist-get control :kind) 'blank)
                     (or (not parents) local)
                     (emacsvox-eat--blank-location (or local screen) (or (plist-get control :local) control))))
         (covered (when (and control (not blank))
                    (concat (emacsvox-eat--mux-name (plist-get control :tool)) " controls cover the layout."))))
    (when parents (setq locations (seq-take locations (length parents))))
    (when blank (setq locations (append locations (list blank))))
    (cond
     ((not size) "No terminal screen snapshot is available")
     ((or locations covered)
      (let ((row 0) (column 0))
        (string-join
         (append (mapcar
                  (lambda (location)
                    (prog1 (emacsvox-eat--layout-window location details row column)
                      (cl-incf row (car (nth 2 location)))
                      (cl-incf column (cadr (nth 2 location)))))
                  locations)
                 (when covered (list covered)))
         " Inside, ")))
     (t
      (concat (cond ((not (plist-get screen :alternate-screen)) (concat terminal " main screen"))
                    (direct (concat "Direct " terminal " application"))
                    ((eq (caar (plist-get view :layout)) 'multiplexer) "Multiplexer controls")
                    ((plist-get view :layout) "Layout uncertain")
                    (t "Unidentified alternate screen"))
              (when details (emacsvox-eat--layout-coordinates (list 0 0 (cdr size) (car size)) 0 0))
              ".")))))

(defun emacsvox-eat--pane-description (screen &optional area)
  "Describe the visible rows in SCREEN or its known application AREA.
Return nil for a covered or uncertain pane.  A blank pane has no rows."
  (let ((layout (plist-get screen :layout)))
    (when (and (plist-get screen :size)
               (not (plist-get screen :mux-control))
               (not (memq (caar layout) '(uncertain multiplexer))))
      (let* ((area (or area (emacsvox-eat--application-area screen)))
             (rows (plist-get screen :rows))
             (body (emacsvox-eat--list-slice
                    rows (plist-get area :top) (min (length rows) (plist-get area :bottom)))))
        (when (and body
                   (or (not (plist-get screen :alternate-screen))
                       (and (or (plist-get area :window) layout)
                            (not (emacsvox-eat--divided-area-p screen area body)))))
          (list :rows (reverse (seq-drop-while #'string-blank-p (reverse body)))))))))

(defun emacsvox-eat--location-description (location)
  "Describe LOCATION for review without the session or window title."
  (pcase-let ((`(,id ,window ,bounds . ,_) location))
    (concat (emacsvox-eat--mux-name (car id))
            (when (emacsvox-eat--identified-window-p id)
              (concat " window " (car (last id))))
            (when (eq (nth 3 location) 'zoomed) ", zoomed")
            (unless (equal window bounds)
              (concat ", " (emacsvox-eat--region-name window bounds (car id))))
            (when (equal id '(screen nil)) ", empty"))))

(defun emacsvox-eat--window-transition (before after)
  "Return the first confirmed change between location paths BEFORE and AFTER.
Return its kind and the two locations.  A moving divider can change both
rectangles without moving focus.  A zoom changes the view of the same pane."
  (while (and before after (equal (seq-take (car before) 3) (seq-take (car after) 3)))
    (pop before)
    (pop after))
  (when (and before after (equal (butlast (caar before)) (butlast (caar after)))
             (equal (cadar before) (cadar after)))
    (pcase-let* ((`(,prior ,_ (,top ,left ,bottom ,right) ,previous . ,_) (car before))
                 (`(,id ,_ (,y ,x ,end ,edge) ,dividers . ,_) (car after))
                 (kind
                  (cond
                   ((and (not (equal prior id)) (emacsvox-eat--identified-window-p id)) 'window)
                   ((eq dividers 'zoomed) 'zoom)
                   ((eq previous 'zoomed) 'unzoom)
                   ((or (not (equal prior id)) (<= bottom y) (<= end top) (<= right x) (<= edge left))
                    'pane)
                   ((and previous dividers (<= top y) (<= end bottom) (<= left x) (<= edge right)
                         (or (and (= left x) (= right edge) (< (- end y) (- bottom top))
                                  (> (car dividers) (car previous)))
                             (and (= top y) (= bottom end) (< (- edge x) (- right left))
                                  (> (cdr dividers) (cdr previous)))))
                    'split))))
      (when kind (list kind (car before) (car after))))))

(defun emacsvox-eat--window-change (before after icon)
  "Describe the first changed window or region from BEFORE to AFTER with ICON.
Return the presentation reason, text, cue and an optional `window'
marker for a numbered destination.  Pane moves omit the marker."
  (when-let* ((move (emacsvox-eat--window-transition before after)))
    (pcase-let* ((`(,kind ,from (,id ,window ,bounds ,dividers ,title ,regions)) move)
                 (region (or (cadr (assoc bounds regions))
                             (emacsvox-eat--region-name window bounds (car id))))
                 (text
                  (pcase kind
                    ('window
                     (string-join (delq nil (list (concat "Window " (car (last id))) title
                                                  (cond ((eq dividers 'zoomed) "zoomed")
                                                        ((not (equal window bounds)) region)))) ", "))
                    ('zoom
                     (string-join (delq nil (list "Zoomed"
                                                  (emacsvox-eat--region-name window (nth 2 from) 'tmux)
                                                  title)) ", "))
                    ('unzoom (string-join (delq nil (list "Zoom off" region title)) ", "))
                    ('pane
                     (concat (upcase (substring region 0 1)) (substring region 1)
                             (when (and (eq (car id) 'tmux) title) (concat ", " title))
                             (when (equal id '(screen nil)) ", empty")))
                    ('split (concat "Split, " region)))))
      (list (if (eq (car id) 'tmux) 'tmux-position 'screen-position) text icon
            (and (eq kind 'window) 'window)))))

(defun emacsvox-eat--window-feedback (origin view outer cycle icon)
  "Describe a settled move from ORIGIN into VIEW within OUTER.
Use ICON for the result.  CYCLE requests the single-pane response only
for an unchanged display."
  (let* ((destination (emacsvox-eat--window-locations view outer t))
         (window (car destination)))
    (or (emacsvox-eat--window-change origin destination icon)
        (when (and cycle window (equal (caar origin) (car window))
                   (equal (nth 3 window) '(0 . 0)))
          (list 'tmux-position (string-join (delq nil (list "Only one pane" (nth 4 window))) ", ") icon)))))

(defun emacsvox-eat--inactive-refresh-p (before old new outer)
  "Whether only OUTER changed from BEFORE while OLD became NEW.
Leave the active timer and keys alone. An identical redraw of the
whole terminal can still answer a deliberate clear or Vim command."
  (and before outer
       (or (not (equal (plist-get before :text) (plist-get outer :text)))
           (not (equal (plist-get before :styles) (plist-get outer :styles))))
       (cl-every (lambda (key) (equal (plist-get old key) (plist-get new key)))
                 '(:generation :layout :size :cursor-offset :cursor-type :cursor-past-margin
                   :display-beginning :text :styles :tmux-notice :screen-notice :mux-control))))

(provide 'emacsvox-eat-layout)
;;; emacsvox-eat-layout.el ends here
