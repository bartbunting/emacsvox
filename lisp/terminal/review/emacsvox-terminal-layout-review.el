;;; emacsvox-terminal-layout-review.el --- Describe a retained terminal layout  -*- lexical-binding: t; -*-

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

;; Describe the whole layout or just the selected pane from a saved
;; screen.  Use the original coordinates when reporting nested panes.

;;; Code:

(require 'emacsvox-terminal-navigation)

(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--row-range-label (start end)
  "Return a human one-based row label for zero-based START through END."
  (if (= start end)
      (format "row %d" (1+ start))
    (format "rows %d through %d" (1+ start) (1+ end))))

(defun emacsvox-terminal--layout-coordinates (bounds row column)
  "Describe BOUNDS relative to terminal offsets ROW and COLUMN."
  (pcase-let ((`(,top ,left ,bottom ,right) bounds))
    (concat ", " (emacsvox-terminal--row-range-label (+ row top) (+ row bottom -1))
            (if (= (1+ left) right)
                (format ", column %d" (+ column right))
              (format ", columns %d through %d" (+ column left 1) (+ column right))))))

(defun emacsvox-terminal--layout-window (location details row column)
  "Describe one LOCATION at ROW and COLUMN with optional coordinate DETAILS."
  (pcase-let* ((`(,id ,window ,focus ,dividers ,title ,regions) location)
               (tmux (eq (car id) 'tmux))
               (single (equal window focus)))
    (concat
     (emacsvox-terminal--mux-name (car id))
     (when (and (or tmux single) (emacsvox-terminal--identified-window-p id))
       (concat " window " (car (last id)) (when title (concat ", " title))))
     ". "
     (cond
      ((or single (eq dividers 'zoomed))
       (concat (cond ((eq dividers 'zoomed) "Zoomed pane")
                     ((equal id '(screen nil)) "One region, empty")
                     (tmux "One pane") (t "One region"))
               (when details (emacsvox-terminal--layout-coordinates window row column)) "."))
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
                     (when details (emacsvox-terminal--layout-coordinates bounds row column))
                     ".")))
         (emacsvox-terminal--named-regions location) " ")))))))

(defun emacsvox-terminal--blank-location (screen control)
  "Return the location of a confirmed empty region in SCREEN for CONTROL."
  (pcase-let* ((`(,id ,window ,bounds) (car (plist-get control :origin)))
               (area (list :window id :top (car window) :bottom (nth 2 window)))
               (regions (unless (equal bounds window)
                          (emacsvox-terminal--visible-regions screen area id window bounds))))
    (list id window bounds nil nil regions)))

(defun emacsvox-terminal--layout-description (screen details &optional terminal)
  "Describe visible windows in retained SCREEN with optional DETAILS.
Only the selected path can expose a nested multiplexer.
TERMINAL can name the emulator on the main screen or in a direct application."
  (let* ((terminal (or terminal "Terminal"))
         (size (plist-get screen :size))
         (control (plist-get screen :mux-control))
         (parents (plist-get control :parents))
         (local (and parents (emacsvox-terminal--mux-inside screen parents)))
         (direct (plist-get (plist-get screen :activity) :direct))
         (view (and size (not (plist-get screen :review-only)) (not direct) (or (not control) local)
                    (emacsvox-terminal--active-screen screen (and local t))))
         (locations (and view (emacsvox-terminal--window-locations view screen 'layout)))
         (blank (and (eq (plist-get control :kind) 'blank)
                     (or (not parents) local)
                     (emacsvox-terminal--blank-location (or local screen) (or (plist-get control :local) control))))
         (covered (when (and control (not blank))
                    (concat (emacsvox-terminal--mux-name (plist-get control :tool)) " controls cover the layout."))))
    (when parents (setq locations (seq-take locations (length parents))))
    (when blank (setq locations (append locations (list blank))))
    (cond
     ((not size) "No terminal screen snapshot is available")
     ((plist-get screen :review-only) "Layout uncertain")
     ((or locations covered)
      (let ((row 0) (column 0))
        (string-join
         (append (mapcar
                  (lambda (location)
                    (prog1 (emacsvox-terminal--layout-window location details row column)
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
              (when details (emacsvox-terminal--layout-coordinates (list 0 0 (cdr size) (car size)) 0 0))
              ".")))))

(defun emacsvox-terminal--pane-description (screen &optional area)
  "Describe the visible rows in SCREEN or its known application AREA.
Return nil for a covered or uncertain pane.  A blank pane has no rows."
  (let ((layout (plist-get screen :layout)))
    (when (and (plist-get screen :size)
               (not (plist-get screen :mux-control))
               (not (memq (caar layout) '(uncertain multiplexer))))
      (let* ((area (or area (emacsvox-terminal--application-area screen)))
             (rows (plist-get screen :rows))
             (body (emacsvox-terminal--list-slice
                    rows (plist-get area :top) (min (length rows) (plist-get area :bottom)))))
        (when (and body
                   (or (not (plist-get screen :alternate-screen))
                       (and (or (plist-get area :window) layout)
                            (not (emacsvox-terminal--divided-area-p screen area body)))))
          (list :rows (reverse (seq-drop-while #'string-blank-p (reverse body)))))))))

(defun emacsvox-terminal--location-description (location)
  "Describe LOCATION for review without the session or window title."
  (pcase-let ((`(,id ,window ,bounds . ,_) location))
    (concat (emacsvox-terminal--mux-name (car id))
            (when (emacsvox-terminal--identified-window-p id)
              (concat " window " (car (last id))))
            (when (eq (nth 3 location) 'zoomed) ", zoomed")
            (unless (equal window bounds)
              (concat ", " (emacsvox-terminal--region-name window bounds (car id))))
            (when (equal id '(screen nil)) ", empty"))))

(provide 'emacsvox-terminal-layout-review)
;;; emacsvox-terminal-layout-review.el ends here
