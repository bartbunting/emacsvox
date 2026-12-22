;;; emacsvox-terminal-windows.el --- Trace windows and visible regions  -*- lexical-binding: t; -*-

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

;; Follow the selected path through nested windows.  Collect titles and
;; neighbouring regions only when a caller requests them.

;;; Code:

(require 'emacsvox-terminal-layout)

(eval-when-compile (require 'cl-lib))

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

(defun emacsvox-terminal--visible-regions (screen area id window bounds)
  "List rectangles in display order in WINDOW, without spoken labels.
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
        regions))))

(defun emacsvox-terminal--window-locations (view outer &optional titles)
  "Return active windows from OUTER down to VIEW, in outside-in order.
Each entry gives identity, usable window, focused bounds, tmux divider
counts or `zoomed', optional title and visible regions.  Each region
holds bounds followed by any GNU Screen identity and title.  Request TITLES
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

(defun emacsvox-terminal--mux-path (context)
  "Return the path from the outermost window to CONTEXT's local origin."
  (append (plist-get context :parents) (plist-get context :origin)))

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

(provide 'emacsvox-terminal-windows)
;;; emacsvox-terminal-windows.el ends here
