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

(defvar-local emacsvox-eat--outer-screen nil
  "Redacted full display for explicit review when automatic speech uses a pane.")

(defvar-local emacsvox-eat--pending-tmux-origin nil
  "Window and bounds before a tmux change, without any pane contents.")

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

(defun emacsvox-eat--pane-screen (screen layer)
  "Extract the rows, styles and relative cursor in LAYER of SCREEN.
Bounds are half open and measured in terminal cells.  Trailing padding
before a vertical border is outside the input.  Keep spaces up to the
cursor and never copy styles from a neighbouring pane."
  (pcase-let* ((`(,_ ,_ ,top ,left ,bottom ,right) layer)
               (row (plist-get screen :cursor-row))
               (column (plist-get screen :cursor-column))
               (styles (plist-get screen :styles))
               (starts (emacsvox-eat--row-start-offsets (plist-get screen :text)))
               (source (nthcdr top (plist-get screen :rows)))
               (pos 0) (lines nil) (runs nil) (cursor nil))
    (catch 'invalid
      (unless (and (<= top row (1- bottom)) (<= left column right))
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
                      (offset (and (= y row) (- (plist-get screen :cursor-offset) begin a)))
                      (trim (if (or (= right (car (plist-get screen :size)))
                                    (and (emacsvox-eat--caption-window raw)
                                         (emacsvox-eat--inverse-range-p screen (+ begin a) (+ begin b))))
                                (length raw)
                              (length (string-trim-right raw))))
                      (len (max trim (or offset 0))))
                 (when offset
                   (unless (<= 0 offset (length raw)) (throw 'invalid nil))
                   ;; tmux can put the cursor just beyond a full highlighted
                   ;; prompt, on the divider.  Never include the divider.
                   (when (= column right)
                     (unless (and (eq (car layer) 'tmux) (= row (1- bottom))
                                  (= offset (length raw)) (= (string-width raw) (- right left))
                                  (emacsvox-eat--inverse-range-p screen (+ begin a) (+ begin b)))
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
                          :cursor-row (- row top) :cursor-column (- column left)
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
  "Locate GNU Screen borders in LINES beside the numbered CAPTION.
They are inverse spaces at one column on every row.  Require a window
title on each side.  A highlighted space in a file is insufficient."
  (when (emacsvox-eat--shared-caption-p caption)
    (let ((pos 0) (first (car lines)) columns)
      (while (string-match " " first pos)
        (let* ((index (match-beginning 0))
               (x (string-width (substring first 0 index)))
               (cut (emacsvox-eat--column-index caption x)))
          (setq pos (1+ index))
          (when (and cut (< cut (1- (length caption)))
                     (= (aref caption cut) ?\s)
                     (emacsvox-eat--caption-window (substring caption 0 cut))
                     (emacsvox-eat--caption-window (substring caption (1+ cut)))
                     (cl-loop for line in lines for y from top
                              for i = (emacsvox-eat--column-index line x)
                              always (and i (< i (length line)) (= (aref line i) ?\s)
                                          (let ((offset (+ (aref starts y) i)))
                                            (emacsvox-eat--inverse-range-p
                                             screen offset (1+ offset))))))
            (push x columns))))
      (nreverse columns))))

(defun emacsvox-eat--pane-layer (screen area)
  "Identify the rectangle containing the cursor inside AREA of SCREEN.
Use only complete borders. Screen captions can be above or below the
region. Return `uncertain' for a shared caption with no reliable cut."
  (when-let* ((size (plist-get screen :size))
              (width (car size))
              (rows (plist-get screen :rows))
              (row (plist-get screen :cursor-row))
              (col (plist-get screen :cursor-column))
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
                        (emacsvox-eat--screen-caption screen line (aref starts y))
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
          (cond
           ((not (<= left col (if gnu (1- right) right))) 'uncertain)
           (caption
            (let* ((a (emacsvox-eat--column-index caption left))
                   (b (emacsvox-eat--column-index caption right))
                   (title (and a b (substring caption a b)))
                   (number (and title (emacsvox-eat--caption-window title))))
              (cond
               ((or (not number) (emacsvox-eat--shared-caption-p title)) 'uncertain)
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

(defun emacsvox-eat--next-layer (screen)
  "Find a split or a second application boundary in redacted SCREEN.
Keep a solitary outer line for the ordinary application area checks.
Peel adjacent lines one at a time so each window has its own identity."
  (let* ((area (emacsvox-eat--application-area screen))
         (id (plist-get area :window))
         (top (plist-get area :top))
         (bottom (plist-get area :bottom))
         (width (car (plist-get screen :size)))
         (height (cdr (plist-get screen :size)))
         (rows (plist-get screen :rows)))
    (when (and (> height 2) rows (integerp (plist-get screen :cursor-row)))
      (or
       (and (emacsvox-eat--multiplexer-controls-p screen area) 'multiplexer)
       ;; A caption at one end and another status at the other.
       (and (> top 0) (< bottom height) (list (car id) id 1 0 height width))
       (and (or (eq (car id) 'screen) (string-match-p "[│┃║─━═]" (plist-get screen :text)))
            (emacsvox-eat--pane-layer screen area))
       (when (or (> top 0) (< bottom height))
         (let* ((y (if (> top 0) top (1- bottom)))
                (line (nth y rows)))
           (and line
                (or (emacsvox-eat--tmux-window line)
                    (and (emacsvox-eat--caption-window line)
                         (emacsvox-eat--screen-caption
                          screen line (emacsvox-eat--snapshot-row-start screen y))))
                (list (or (car id) 'status) id top 0 bottom width))))))))

(defun emacsvox-eat--unresolved-view (screen reason)
  "Retain no automatic text while REASON prevents identifying a region in SCREEN."
  (list :generation (plist-get screen :generation) :alternate-screen t
        :size '(1 . 1) :text "" :rows '("") :cursor-type :invisible
        :cursor-offset 0 :cursor-row 0 :cursor-column 0
        :layout (list (list reason nil 0 0 1 1))))

(defun emacsvox-eat--active-screen (screen)
  "Follow complete boundaries from SCREEN to the innermost active region.
A failed cut must never widen the text available to automatic feedback."
  (let ((view screen) layer)
    (when (plist-get screen :alternate-screen)
      (while (setq layer (emacsvox-eat--next-layer view))
        (setq view (or (and (consp layer) (< (length (plist-get view :layout)) 8)
                            (emacsvox-eat--pane-screen view layer))
                       (emacsvox-eat--unresolved-view
                        screen (if (eq layer 'multiplexer) layer 'uncertain))))))
    view))

(defun emacsvox-eat--capture-view (&optional retain direct)
  "Capture the active region, keeping the original on RETAIN for review.
DIRECT means a confirmed direct pager owns the entire document."
  (let* ((raw (emacsvox-eat--capture-screen))
         (view (if direct raw (emacsvox-eat--active-screen raw))))
    (when retain (setq emacsvox-eat--outer-screen (unless (eq raw view) raw)))
    view))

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

(defun emacsvox-eat--tmux-location (view outer)
  "Return the numbered tmux window, usable bounds, pane and divider counts.
OUTER is the original display when VIEW has been narrowed.  A T-shaped
split may need several cuts before reaching the active rectangle."
  (when-let* (((plist-get view :alternate-screen))
              (screen (or outer view))
              (area (emacsvox-eat--application-area screen))
              (id (plist-get area :window))
              ((and (eq (car id) 'tmux) (emacsvox-eat--identified-window-p id)))
              (top (plist-get area :top))
              (bottom (plist-get area :bottom))
              (row (plist-get screen :cursor-row))
              ((<= top row (1- bottom)))
              (window (list top 0 bottom (car (plist-get screen :size)))))
    (let* ((layers (plist-get view :layout))
           (bounds (if layers (and (equal (cadar layers) id) (cddar layers)) window)))
      (while (and bounds (setq layers (cdr layers))
                  (eq (caar layers) 'tmux) (not (cadar layers)))
        (pcase-let ((`(,y ,x ,_ ,_) bounds)
                    (`(,a ,b ,c ,d) (cddar layers)))
          (setq bounds (list (+ y a) (+ x b) (+ y c) (+ x d)))))
      (when bounds
        ;; Restoring a zoomed pane reveals existing dividers.
        (list id window bounds
              (unless (string-search "*Z" (emacsvox-eat--area-status-row screen area))
                (if (equal bounds window) '(0 . 0)
                  (emacsvox-eat--tmux-dividers screen bounds))))))))

(defun emacsvox-eat--tmux-pane-name (window bounds)
  "Name BOUNDS by their position within WINDOW, excluding the status bar."
  (pcase-let ((`(,top ,left ,bottom ,right) window)
              (`(,y ,x ,end ,edge) bounds))
    (string-join
     (delq nil (list (cond ((and (= top y) (= end bottom)) nil)
                           ((= top y) "top") ((= end bottom) "bottom") (t "middle"))
                     (cond ((and (= left x) (= edge right)) nil)
                           ((= left x) "left") ((= edge right) "right") (t "centre"))
                     "pane"))
     " ")))

(defun emacsvox-eat--tmux-change (before after)
  "Describe a confirmed move or split from BEFORE to AFTER.
Compare only locations within the same session and terminal size.
Overlapping rectangles can result from moving an existing divider."
  (when (and before after (equal (cadar before) (cadar after))
             (equal (cadr before) (cadr after)))
    (pcase-let* ((`((tmux ,_ ,number) ,window ,bounds ,dividers) after)
                 (`(,_ ,_ (,top ,left ,bottom ,right) ,previous) before)
                 (`(,y ,x ,end ,edge) bounds)
                 (pane (emacsvox-eat--tmux-pane-name window bounds)))
      (cond
       ((not (equal (car before) (car after)))
        (concat "Window " number (unless (equal window bounds) (concat ", " pane))))
       ((or (<= bottom y) (<= end top) (<= right x) (<= edge left))
        (concat (upcase (substring pane 0 1)) (substring pane 1)))
       ((and previous dividers (<= top y) (<= end bottom) (<= left x) (<= edge right)
             (or (and (= left x) (= right edge) (< (- end y) (- bottom top))
                      (> (car dividers) (car previous)))
                 (and (= top y) (= bottom end) (< (- edge x) (- right left))
                      (> (cdr dividers) (cdr previous)))))
        (concat "Split, " pane))))))

(defun emacsvox-eat--inactive-refresh-p (before old new)
  "Whether only the surroundings changed from BEFORE while OLD became NEW.
Leave the active timer and keys alone. An identical redraw of the
whole terminal can still answer a deliberate clear or Vim command."
  (and before emacsvox-eat--outer-screen
       (or (not (equal (plist-get before :text) (plist-get emacsvox-eat--outer-screen :text)))
           (not (equal (plist-get before :styles) (plist-get emacsvox-eat--outer-screen :styles))))
       (cl-every (lambda (key) (equal (plist-get old key) (plist-get new key)))
                 '(:generation :layout :size :cursor-offset :cursor-type :cursor-past-margin
                   :display-beginning :text :styles))))

(provide 'emacsvox-eat-layout)
;;; emacsvox-eat-layout.el ends here
