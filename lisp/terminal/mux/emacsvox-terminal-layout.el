;;; emacsvox-terminal-layout.el --- Identify terminal panes and regions  -*- lexical-binding: t; -*-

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

;; Locate the active view inside a multiplexer.  Keep the outer views
;; for layout review and commands that target a different layer.

;;; Code:

(require 'emacsvox-terminal-area)
(eval-when-compile (require 'cl-lib))

(declare-function tts-char-to-speech "tts-speak" (char))
(declare-function ems-canonicalize-key-description "emacsvox-advice-help" (desc))

(defun emacsvox-terminal--mux-key-name (key)
  "Name a printed KEY with the ordinary Emacsvox key reader."
  (cond ((fboundp 'ems-canonicalize-key-description) (ems-canonicalize-key-description key))
        ((and (length= key 1) (fboundp 'tts-char-to-speech))
         (string-trim (tts-char-to-speech (aref key 0))))
        (t key)))

(defun emacsvox-terminal--pane-screen (screen layer &optional purpose)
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
               (starts (emacsvox-terminal--row-start-offsets (plist-get screen :text)))
               (source (nthcdr top (plist-get screen :rows)))
               (pos 0) (lines nil) (runs nil) (cursor nil))
    (catch 'invalid
      (unless (or (eq purpose 'document) (and (<= top row (1- bottom)) (<= left column right)))
        (throw 'invalid nil))
      (cl-loop for y from top below bottom
               ;; EAT can omit trailing empty rows below a top caption.
               for line = (or (pop source) "")
               for begin = (if (< y (length starts)) (aref starts y) (length (plist-get screen :text)))
               for a = (emacsvox-terminal--column-index line left)
               for b = (emacsvox-terminal--column-index line right)
               do
               (unless (and a b) (throw 'invalid nil))
               (let* ((raw (substring line a b))
                      (offset (and row (= y row) (- (plist-get screen :cursor-offset) begin a)))
                      (trim (if (or purpose (= right (car (plist-get screen :size)))
                                    (and (emacsvox-terminal--caption-window raw)
                                         (emacsvox-terminal--inverse-range-p screen (+ begin a) (+ begin b))))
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
                                  (or (emacsvox-terminal--inverse-range-p screen (+ begin a) (+ begin b))
                                      (and (eq (plist-get screen :cursor-type) :invisible)
                                           (emacsvox-terminal--identified-window-p (cadr layer))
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

(defun emacsvox-terminal--identified-window-p (id)
  "Whether ID identifies an active window, even when the title changes."
  (pcase id
    (`(tmux ,_ ,(pred stringp)) t)
    (`(screen ,(pred stringp)) t)))

(defun emacsvox-terminal--alternate-feedback-p (policy area)
  "Whether POLICY allows speech inside the active terminal AREA.
Automatic needs a window identity.  A partial clock, a hidden status
line or a box drawn in a document cannot enable speech on its own."
  (and (not (memq (caar (plist-get area :layout)) '(uncertain multiplexer)))
       (or (eq policy t)
           (and (eq policy 'automatic)
                (or (emacsvox-terminal--identified-window-p (plist-get area :window))
                    (seq-some (lambda (layer) (emacsvox-terminal--identified-window-p (cadr layer)))
                              (plist-get area :layout)))))))

(defun emacsvox-terminal--display-policy-p (policy screen)
  "Check POLICY against the status row and enclosing panes in SCREEN."
  (emacsvox-terminal--alternate-feedback-p
   policy (and (plist-get screen :alternate-screen) (plist-get screen :size)
               (emacsvox-terminal--application-area screen))))

(defun emacsvox-terminal--border-columns (line)
  "Return the display columns of potential tmux dividers in LINE."
  (let ((pos 0) (column 0) columns)
    (while (string-match "[│┃║┼┤├╬╣╠]" line pos)
      (cl-incf column (string-width (substring line pos (match-beginning 0))))
      (push column columns)
      (setq pos (match-end 0))
      (cl-incf column))
    (nreverse columns)))

(defun emacsvox-terminal--tmux-columns (lines)
  "Find vertical borders that continue through every row of LINES."
  (let ((columns (emacsvox-terminal--border-columns (car lines))))
    (while (and columns (setq lines (cdr lines)))
      (let ((more (emacsvox-terminal--border-columns (car lines))))
        (setq columns (seq-filter (lambda (x) (memq x more)) columns))))
    columns))

(defun emacsvox-terminal--tmux-horizontal-border-p (line width)
  "Whether LINE is a horizontal divider spanning WIDTH cells."
  (and (string-match-p (rx string-start (+ (any "─━═┬┴┼╦╩╬")) string-end) line)
       (= (string-width line) width)))

(defun emacsvox-terminal--screen-columns (screen lines top caption starts)
  "Locate GNU Screen borders in LINES beside a confirmed CAPTION.
They are inverse spaces at one column on every row.  Require a caption
on each side.  A highlighted space in a file is insufficient."
  (when (emacsvox-terminal--shared-caption-p caption)
    (let ((pos 0) (first (car lines)) columns)
      (while (string-match " " first pos)
        (let* ((index (match-beginning 0))
               (x (string-width (substring first 0 index)))
               (cut (emacsvox-terminal--column-index caption x)))
          (setq pos (1+ index))
          (when (and cut (< cut (1- (length caption)))
                     (= (aref caption cut) ?\s)
                     (let ((left (substring caption 0 cut)) (right (substring caption (1+ cut))))
                       (and (or (emacsvox-terminal--caption-window left)
                                (emacsvox-terminal--empty-caption-p left))
                            (or (emacsvox-terminal--caption-window right)
                                (emacsvox-terminal--empty-caption-p right))))
                     (cl-loop for line in lines for y from top
                              for i = (emacsvox-terminal--column-index line x)
                              always (and i (< i (length line)) (= (aref line i) ?\s)
                                          (let ((offset (+ (aref starts y) i)))
                                            (emacsvox-terminal--inverse-range-p
                                             screen offset (1+ offset))))))
            (push x columns))))
      (nreverse columns))))

(defun emacsvox-terminal--measurement-row-p (text left above)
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
                          (when-let* ((i (emacsvox-terminal--column-index line column)))
                            (and (< i (length line)) (eq (aref line i) ?%))))
                        columns)))
       above))))

(defun emacsvox-terminal--screen-column-caption (screen line row starts top left right)
  "Test for a caption from LEFT to RIGHT within a confirmed Screen column.
Use STARTS to check the full inverse span of LINE at ROW in SCREEN.
Look for a table heading only as far back as the current region's TOP."
  (when-let* ((a (emacsvox-terminal--column-index line left))
              (b (emacsvox-terminal--column-index line right))
              ((< a b))
              (start (aref starts row))
              (text (substring line a b)))
    (and (or (emacsvox-terminal--caption-window text) (emacsvox-terminal--empty-caption-p text))
         (= (string-width text) (- right left))
         (emacsvox-terminal--inverse-range-p screen (+ start a) (+ start b))
         (not (emacsvox-terminal--measurement-row-p text left (seq-subseq (plist-get screen :rows) top row))))))

(defun emacsvox-terminal--pane-layer (screen area &optional row column)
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
           (starts (and gnu (emacsvox-terminal--row-start-offsets (plist-get screen :text))))
           (left 0) (right width) divided)
      (cl-loop for line in (nthcdr top rows) for y from top below bottom
               when (if gnu
                        (emacsvox-terminal--screen-column-caption screen line y starts top 0 width)
                      (emacsvox-terminal--tmux-horizontal-border-p line width))
               do (setq divided t)
               (if (< y row) (setq top (1+ y)) (setq bottom y) (cl-return)))
      (when (<= top row (1- bottom))
        (let* ((lines (seq-take (nthcdr top rows) (- bottom top)))
               (caption (and gnu (nth (if above (1- top) bottom) rows)))
               (columns (and (>= (length lines) 2) (= (length lines) (- bottom top))
                             (if caption (emacsvox-terminal--screen-columns screen lines top caption starts)
                               (emacsvox-terminal--tmux-columns lines)))))
          (dolist (x columns)
            (if (< x col) (setq left (1+ x)) (setq right (min x right))))
          ;; A later horizontal split can divide just one column.  Its
          ;; caption stops at the vertical border, unlike a whole row.
          (when (and gnu columns)
            (cl-loop for line in lines for y from top
                     when (emacsvox-terminal--screen-column-caption screen line y starts top left right)
                     do (if (< y row) (setq top (1+ y)) (setq bottom y) (cl-return)))
            (setq caption (nth (if above (1- top) bottom) rows)))
          (cond
           ((not (and (<= top row (1- bottom)) (<= left col (if gnu (1- right) right)))) 'uncertain)
           (caption
            (let* ((a (emacsvox-terminal--column-index caption left))
                   (b (emacsvox-terminal--column-index caption right))
                   (title (and a b (substring caption a b)))
                   (number (and title (emacsvox-terminal--caption-window title))))
              (cond
               ((or (not title) (emacsvox-terminal--shared-caption-p title)
                    (not (or number (emacsvox-terminal--empty-caption-p title))))
                'uncertain)
               ((or divided columns)
                (list 'screen (list 'screen number) top left bottom right)))))
           ((or divided columns) (list 'tmux id top left bottom right))))))))

(defun emacsvox-terminal--multiplexer-controls-p (screen area)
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
             (string-search ":[tmux]*" (emacsvox-terminal--area-status-row screen area)))
        (and (string-match-p (rx string-start (* blank) "Num" (+ blank) "Name"
                                 (+ blank) "Flags" (* blank) string-end) (car rows))
             line (emacsvox-terminal--screen-caption screen line (emacsvox-terminal--snapshot-row-start screen row)))
        ;; The default command prompt in both programs is an inverse
        ;; colon. A regular less navigation prompt is unstyled.
        (and (= row last) line (string-prefix-p ":" line)
             (or (eq window 'screen)
                 (= (string-width line) (car (plist-get screen :size))))
             (when-let* ((start (emacsvox-terminal--snapshot-row-start screen row)))
               (emacsvox-terminal--inverse-range-p screen start (1+ start)))))))

(defun emacsvox-terminal--next-layer (screen &optional geometry-only)
  "Find a split or a second application boundary in redacted SCREEN.
Keep a solitary outer line for the ordinary application area checks.
Peel adjacent lines one at a time so each window has its own identity.
GEOMETRY-ONLY checks enclosing panes while a control obscures an inner
bar.  It must never supply application text."
  (let* ((area (emacsvox-terminal--application-area screen))
         (id (plist-get area :window))
         (top (plist-get area :top))
         (bottom (plist-get area :bottom))
         (width (car (plist-get screen :size)))
         (height (cdr (plist-get screen :size)))
         (rows (plist-get screen :rows)))
    (when (and (> height 2) rows (integerp (plist-get screen :cursor-row)))
      (or
       (and (not geometry-only) (emacsvox-terminal--multiplexer-controls-p screen area) 'multiplexer)
       (and (plist-get area :inner-top)
            (or (emacsvox-terminal--pane-layer screen area)
                (list (car id) id 0 0 bottom width)))
       ;; A Screen caption at the bottom can belong to just the lower
       ;; pane of a tmux window with a status bar at the top.
       (and (> top 0) (< bottom height)
            (or (and (eq (car id) 'tmux)
                     (emacsvox-terminal--screen-caption screen (nth bottom rows))
                     (emacsvox-terminal--pane-layer screen (plist-put (copy-sequence area) :bottom height)))
                (list (car id) id 1 0 height width)))
       (and (or (eq (car id) 'screen) (string-match-p "[│┃║─━═]" (plist-get screen :text)))
            (emacsvox-terminal--pane-layer screen area))
       (when (or (> top 0) (< bottom height))
         (let* ((y (if (> top 0) top (1- bottom)))
                (line (nth y rows)))
           (and line
                (or (emacsvox-terminal--tmux-window line)
                    (and (or (eq (car id) 'tmux) (emacsvox-terminal--caption-window line))
                         (emacsvox-terminal--screen-caption
                          screen line (emacsvox-terminal--snapshot-row-start screen y))))
                (list (or (car id) 'status) id top 0 bottom width))))))))

(defun emacsvox-terminal--control-views (raw control geometry)
  "Return a control and its geometry as one proposed pair of views.
Keep CONTROL on the active view and only GEOMETRY on the full RAW
display used by layout review.  Never edit the preceding display."
  (list :active (plist-put (emacsvox-terminal--unresolved-view raw 'multiplexer) :mux-control control)
        :outer (plist-put (copy-sequence raw) :mux-control geometry)))

(defun emacsvox-terminal--with-view-property (views key value)
  "Return VIEWS with KEY set to VALUE in a new active view."
  (plist-put (copy-sequence views) :active
             (plist-put (copy-sequence (plist-get views :active)) key value)))

(defun emacsvox-terminal--unresolved-view (screen reason)
  "Retain no automatic text while REASON prevents identifying a region in SCREEN."
  (list :generation (plist-get screen :generation) :alternate-screen t
        :size '(1 . 1) :text "" :rows '("") :cursor-type :invisible
        :cursor-offset 0 :cursor-row 0 :cursor-column 0
        :layout (list (list reason nil 0 0 1 1))))

(defun emacsvox-terminal--unresolved-view-p (view)
  "Whether VIEW is an empty placeholder for a control or an uncertain region."
  (memq (caar (plist-get view :layout)) '(uncertain multiplexer)))

(defun emacsvox-terminal--active-screen (screen &optional geometry-only)
  "Follow complete boundaries from SCREEN to the innermost active region.
A failed cut must never widen the text available to automatic feedback.
Use GEOMETRY-ONLY solely to validate enclosing rectangles."
  (let ((view screen) layer)
    (when (plist-get screen :alternate-screen)
      (while (setq layer (emacsvox-terminal--next-layer view geometry-only))
        (setq view (or (and (consp layer) (< (length (plist-get view :layout)) 8)
                            (emacsvox-terminal--pane-screen view layer))
                       (emacsvox-terminal--unresolved-view
                        screen (if (eq layer 'multiplexer) layer 'uncertain))))))
    view))

(defun emacsvox-terminal--tmux-status-address (previous screen)
  "Locate the status row of PREVIOUS on a compatible SCREEN.
Keep its window identity through a series of notices and prompts."
  (when-let* (((and (plist-get previous :alternate-screen) (plist-get screen :alternate-screen)))
              ((equal (plist-get previous :generation) (plist-get screen :generation)))
              ((equal (plist-get previous :size) (plist-get screen :size))))
    (or (let ((control (plist-get previous :mux-control)))
          (and (not (plist-get control :parents)) (not (eq (plist-get control :tool) 'screen)) control))
        (when-let* ((area (emacsvox-terminal--application-area previous))
                    (id (plist-get area :window))
                    ((eq (car id) 'tmux)) ((emacsvox-terminal--identified-window-p id)))
          (list :row (if (zerop (plist-get area :top)) (plist-get area :bottom) 0)
                :window id)))))

(defun emacsvox-terminal--tmux-status-line (screen row)
  "Return a full-width, unconcealed status line of SCREEN at ROW."
  (when-let* ((line (nth row (plist-get screen :rows)))
              ((= (string-width line) (car (plist-get screen :size))))
              (start (emacsvox-terminal--snapshot-row-start screen row))
              ((not (emacsvox-terminal--snapshot-range-concealed-p screen start (+ start (length line))))))
    line))

(defun emacsvox-terminal--tmux-notice-content (text id control)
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
      (list (emacsvox-terminal--sanitize-metadata-value text) (if (string-prefix-p "C-b " text) 'help 'warn-user)))
     ((and (memq control '(command find-window move-window index rename-session rename-window))
           (string-match-p (rx string-start (or "Unknown command:" "Syntax error" "Bad window index"
                                               "Can't find window:" "Window not found:" "No windows matching"
                                               "Duplicate session:" "Index in use:" "Ambiguous command:")) text))
      (list (emacsvox-terminal--sanitize-metadata-value text) 'warn-user))
     ((and (string-match
            (rx string-start "[" (group (+ (not (any "]")))) "] " (group (+ digit)) ":"
                (group (+ nonl)) ", current pane " (group (+ digit)) " - (" (= 2 digit) ":" (= 2 digit)
                (optional " " (= 2 digit) "-" (= 3 alpha) "-" (= 2 digit)) ")" string-end) text)
           (equal (match-string 1 text) (cadr id)) (equal (match-string 2 text) (caddr id)))
      (list (format "Window %s, %s, pane %s" (caddr id) (match-string 3 text) (match-string 4 text)) 'item)))))

(defun emacsvox-terminal--tmux-window-notice (previous screen)
  "Return the row, window identity, message and cue for a known notice.
tmux hides the cursor and covers the bar from PREVIOUS briefly."
  (when-let* (((eq (plist-get screen :cursor-type) :invisible))
              (address (emacsvox-terminal--tmux-status-address previous screen))
              (id (plist-get address :window)) (row (plist-get address :row))
              (line (emacsvox-terminal--tmux-status-line screen row))
              (notice (emacsvox-terminal--tmux-notice-content
                       (string-trim-right line) id (plist-get address :kind))))
    (append (list row id) notice)))

(defun emacsvox-terminal--bottom-owner (previous)
  "Identify the program already using the bottom edge of PREVIOUS.
When both edges carry a status line, their order can only be learned
from the earlier layout.  A prompt may temporarily cover either bar."
  (let* ((control (plist-get previous :mux-control))
         (location (car (or (plist-get control :parents) (plist-get control :origin)))))
    (cond
     (location (when (zerop (car (cadr location))) (caar location)))
     ((plist-get control :row) (unless (zerop (plist-get control :row)) 'tmux))
     (t (let ((area (emacsvox-terminal--application-area previous)))
          (when (zerop (plist-get area :top)) (car (plist-get area :window))))))))

(defun emacsvox-terminal--layout-views (raw &optional direct previous)
  "Return the active and outer views of RAW without changing PREVIOUS.
DIRECT means a confirmed application owns the entire display.
PREVIOUS identifies a status bar temporarily covered by a notice."
  (when-let* ((previous) ((not direct))
              (notice (emacsvox-terminal--tmux-window-notice previous raw)))
    (setq raw (plist-put (copy-sequence raw) :tmux-notice notice)))
  (when-let* ((previous) ((not direct)) ((plist-get raw :alternate-screen))
              ((plist-get previous :alternate-screen))
              ((equal (plist-get previous :generation) (plist-get raw :generation)))
              (size (plist-get raw :size)) ((equal size (plist-get previous :size)))
              (area (emacsvox-terminal--application-area raw))
              ((and (> (plist-get area :top) 0) (< (plist-get area :bottom) (cdr size))))
              (owner (emacsvox-terminal--bottom-owner previous)))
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
                   (eq (car (plist-get (emacsvox-terminal--application-area previous) :window)) 'screen))))
    (setq raw (plist-put (copy-sequence raw) :screen-empty-captions t)))
  (let ((view (if direct raw (emacsvox-terminal--active-screen raw))))
    (list :active view :outer (unless (eq raw view) raw))))

(defun emacsvox-terminal--tmux-dividers (screen bounds)
  "Count horizontal and vertical dividers crossing the axes of BOUNDS.
Only compare counts along the unchanged dimension of a possible split."
  (pcase-let ((`(,top ,left ,bottom ,right) bounds)
              (rows (plist-get screen :rows)))
    (cons (cl-count-if
           (lambda (row)
             (and (string-match-p "[─━═]" row)
                  (emacsvox-terminal--tmux-horizontal-border-p
                   (truncate-string-to-width row right left) (- right left))))
           rows)
          (length (emacsvox-terminal--tmux-columns (seq-take (nthcdr top rows) (- bottom top)))))))

(defun emacsvox-terminal--window-title (screen area id bounds)
  "Read the visible title for ID in BOUNDS from the settled SCREEN.
A tmux status line covers AREA.  GNU Screen gives each region its
own caption.  Exclude padding, neighbouring titles and hidden text."
  (let* ((tmux (eq (car id) 'tmux))
         (row (if tmux
                  (if (zerop (plist-get area :top)) (plist-get area :bottom) 0)
                (if (zerop (plist-get area :top)) (nth 2 bounds) (1- (car bounds)))))
         (line (nth row (plist-get screen :rows))))
    (when-let* ((line)
                (start (emacsvox-terminal--snapshot-row-start screen row))
                (span
                 (if tmux
                     (and (equal id (plist-get area :window))
                          (cddr (emacsvox-terminal--tmux-current-field line)))
                   (when-let* ((left (emacsvox-terminal--column-index line (nth 1 bounds)))
                               (right (emacsvox-terminal--column-index line (nth 3 bounds)))
                               (caption (substring line left right))
                               ((string-match (rx string-start (* blank) (group (+ digit)) (+ blank)) caption))
                               ((equal (cadr id) (match-string 1 caption))))
                     (list (+ left (match-end 0)) right))))
                (a (car span)) (b (cadr span))
                ((not (emacsvox-terminal--snapshot-range-concealed-p screen (+ start a) (+ start b))))
                (name (emacsvox-terminal--sanitize-metadata-value (string-trim (substring line a b))))
                ((not (string-empty-p name))))
      name)))

(defun emacsvox-terminal--tmux-zoomed-p (screen area)
  "Check the active window flags in AREA of SCREEN for tmux zoom."
  (when-let* ((line (emacsvox-terminal--area-status-row screen area))
              (field (emacsvox-terminal--tmux-current-field line)))
    (string-match-p (rx string-start "*" (* (any "!#~M-")) "Z")
                    (substring line (nth 3 field)))))

(defun emacsvox-terminal--tmux-rectangles (rows bounds depth)
  "Find visible tmux panes in BOUNDS of ROWS at split DEPTH.
Cut along complete dividers first.  A partial divider in a T-shaped
split spans the smaller rectangle on the next pass."
  (pcase-let* ((`(,top ,left ,bottom ,right) bounds)
               (lines
                (cl-loop for line in (nthcdr top rows) repeat (- bottom top)
                         for a = (emacsvox-terminal--column-index line left)
                         for b = (emacsvox-terminal--column-index line right)
                         unless (and a b) do (throw 'uncertain nil)
                         collect (substring line a b)))
               (horizontal
                (cl-loop for line in lines for y from top
                         when (emacsvox-terminal--tmux-horizontal-border-p line (- right left))
                         collect y))
               (cuts (or horizontal
                         (and (>= (length lines) 2) (= (length lines) (- bottom top))
                              (mapcar (lambda (x) (+ left x)) (emacsvox-terminal--tmux-columns lines))))))
    (cond
     ((null cuts) (list bounds))
     ((>= depth 8) (throw 'uncertain nil))
     (t
      (cl-loop with start = (if horizontal top left)
               for end in (append cuts (list (if horizontal bottom right)))
               unless (< start end) do (throw 'uncertain nil)
               append (emacsvox-terminal--tmux-rectangles
                       rows (if horizontal (list start left end right) (list top start bottom end))
                       (1+ depth))
               do (setq start (1+ end)))))))

(defun emacsvox-terminal--screen-regions (screen area window)
  "Follow numbered captions across WINDOW in AREA of GNU Screen SCREEN."
  (pcase-let ((`(,row ,left ,bottom ,right) window) (regions nil))
    (while (< row bottom)
      (let ((col left) end)
        (while (< col right)
          (let ((layer (emacsvox-terminal--pane-layer screen area row col)))
            (unless (and (eq (car-safe layer) 'screen)
                         (<= (nth 2 layer) row) (= (nth 3 layer) col)
                         (< row (nth 4 layer)) (< col (nth 5 layer)))
              (throw 'uncertain nil))
            ;; Visit the shortest band first and count each spanning
            ;; region only on the band where it starts.
            (when (= (nth 2 layer) row)
              (push (list (cddr layer) (cadr layer)
                          (emacsvox-terminal--window-title screen area (cadr layer) (cddr layer)))
                    regions))
            (setq end (min (or end bottom) (nth 4 layer)) col (1+ (nth 5 layer)))))
        (setq row (1+ end))))
    (nreverse regions)))

(defun emacsvox-terminal--label-regions (regions window tool)
  "Label fresh REGIONS of WINDOW for TOOL, numbering repeated positions.
The ordinal counts matching labels in display order.  It is independent
of the indices assigned by the multiplexer."
  (let ((groups (make-hash-table :test #'equal)))
    (dolist (region regions)
      (push region (gethash (emacsvox-terminal--region-name window (car region) tool) groups)))
    (maphash
     (lambda (name group)
       (cl-loop with count = (length group) for region in group for i downfrom count
                do (push (if (= count 1) name (format "%s %d of %d" name i count))
                         (cdr region))))
     groups)
    regions))

(defun emacsvox-terminal--visible-regions (screen area id window bounds)
  "List visible rectangles and position labels in display order in WINDOW.
Include separate region identities and titles for GNU Screen.  Require
the same focused BOUNDS and ID as automatic feedback in AREA of SCREEN."
  (catch 'uncertain
    (let ((regions
           (if (eq (car id) 'screen)
               (emacsvox-terminal--screen-regions screen area window)
             (mapcar #'list
                     (sort (emacsvox-terminal--tmux-rectangles (plist-get screen :rows) window 0)
                           (lambda (a b) (or (< (car a) (car b))
                                             (and (= (car a) (car b)) (< (cadr a) (cadr b))))))))))
      (when-let* ((focus (assoc bounds regions))
                  ((or (null (cdr focus)) (equal id (cadr focus)))))
        (emacsvox-terminal--label-regions regions window (car id))))))

(defun emacsvox-terminal--window-locations (view outer &optional titles)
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
      (let* ((area (emacsvox-terminal--application-area screen))
             (layer (pop layers))
             (id (if layer (cadr layer) (plist-get area :window)))
             (top (plist-get area :top))
             (bottom (plist-get area :bottom))
             (width (car (plist-get screen :size))))
        (if (not (and (or (emacsvox-terminal--identified-window-p id)
                          (and layer (equal id '(screen nil))))
                      (<= top (plist-get screen :cursor-row) (1- bottom))))
            (setq screen nil)
          ;; A status at the other end belongs to a nested application.
          (when (and layer (> top 0) (< bottom (cdr (plist-get screen :size))))
            (setq bottom (cdr (plist-get screen :size))))
          (let* ((window (list top 0 bottom width))
                 (bounds (or (cddr layer) window))
                 (tmux (eq (car id) 'tmux))
                 (next (and layer (if layers (emacsvox-terminal--pane-screen screen layer) view))))
            (while (and tmux (eq (caar layers) 'tmux) (not (cadar layers)))
              (let ((cut (pop layers)))
                (pcase-let ((`(,y ,x ,_ ,_) bounds) (`(,a ,b ,c ,d) (cddr cut)))
                  (setq bounds (list (+ y a) (+ x b) (+ y c) (+ x d))
                        next (if layers (emacsvox-terminal--pane-screen next cut) view)))))
            (push (list id window bounds
                        ;; Restoring a zoomed pane reveals existing dividers.
                        (when tmux
                          (cond ((emacsvox-terminal--tmux-zoomed-p screen area) 'zoomed)
                                ((equal bounds window) '(0 . 0))
                                (t (emacsvox-terminal--tmux-dividers screen bounds))))
                        (and titles (emacsvox-terminal--identified-window-p id)
                             (emacsvox-terminal--window-title screen area id bounds))
                        (and titles (or tmux (eq titles 'layout)) (not (equal bounds window))
                             (emacsvox-terminal--visible-regions screen area id window bounds)))
                  locations)
            (setq screen next)))))
    (nreverse locations)))

(defvar-local emacsvox-terminal--unzoomed-location nil
  "Last pane geometry before zoom, without terminal text or window titles.")

(defun emacsvox-terminal--shell-location (view outer)
  "Identify the active shell in VIEW using its enclosing windows in OUTER.
GNU Screen can show one window in several regions.  In tmux, each pane
of a window can have a different shell.  A zoomed pane needs evidence
of its original position in the same window."
  (when-let* (((plist-get view :cursor-row))
              ((or (not outer) (plist-get outer :cursor-row)))
              (path (emacsvox-terminal--window-locations view outer)))
    (when (seq-some (lambda (entry) (eq 'zoomed (nth 3 entry))) path)
      (setq path (when (equal (mapcar #'car path) (mapcar #'car emacsvox-terminal--unzoomed-location))
                   emacsvox-terminal--unzoomed-location)))
    (when (seq-every-p (lambda (entry) (emacsvox-terminal--identified-window-p (car entry))) path)
      (mapcar (lambda (entry)
                (let ((id (car entry)) (window (nth 1 entry)) (bounds (nth 2 entry)))
                  (if (or (eq 'screen (car id)) (equal bounds window)) id
                    (cons id bounds))))
              path))))

(defun emacsvox-terminal--mux-path (context)
  "Return the path from the outermost window to CONTEXT's local origin."
  (append (plist-get context :parents) (plist-get context :origin)))

(defun emacsvox-terminal--mux-prefix-current-p (prefix generation path)
  "Check that PREFIX still addresses the same windows in GENERATION and PATH."
  (and (equal (car prefix) generation)
       (equal (cdr prefix) (seq-take path (length (cdr prefix))))))

(defun emacsvox-terminal--mux-inside (raw parents)
  "Return the local display inside PARENTS if RAW still confirms every cut.
An inner prompt can cover its own status bar.  It cannot identify an
enclosing pane.  Compare the path again before extracting any text."
  (when (and raw (or (not parents)
                     (let* ((view (emacsvox-terminal--active-screen raw t))
                            (path (emacsvox-terminal--window-locations view raw)))
                       (equal parents (seq-take path (length parents))))))
    (catch 'invalid
      (dolist (parent parents)
        (let ((layer (append (list (caar parent) (car parent)) (nth 2 parent))))
          (setq raw (or (emacsvox-terminal--pane-screen raw layer 'nested) (throw 'invalid nil)))
          ;; The inner reader uses coordinates local to this rectangle.
          (dolist (property '(:layout :mux-control :tmux-notice :screen-empty-captions :outer-bottom))
            (setq raw (plist-put raw property nil)))))
      raw)))

(defun emacsvox-terminal--region-name (window bounds tool)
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

(provide 'emacsvox-terminal-layout)
;;; emacsvox-terminal-layout.el ends here
