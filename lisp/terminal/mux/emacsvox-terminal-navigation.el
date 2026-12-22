;;; emacsvox-terminal-navigation.el --- Describe terminal window and pane changes  -*- lexical-binding: t; -*-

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

;; Compare the origin and destination of a move.  Describe the visible
;; windows, panes and regions on request, with optional coordinates.

;;; Code:

(require 'emacsvox-terminal-layout)
(require 'emacsvox-terminal-multiplexers)

(eval-when-compile (require 'cl-lib))

(declare-function tts-char-to-speech "tts-speak" (char))
(declare-function ems-canonicalize-key-description "emacsvox-advice-help" (desc))

(defun emacsvox-terminal--mux-key-name (key)
  "Name a printed KEY with the ordinary Emacsvox key reader."
  (cond ((fboundp 'ems-canonicalize-key-description) (ems-canonicalize-key-description key))
        ((and (length= key 1) (fboundp 'tts-char-to-speech))
         (string-trim (tts-char-to-speech (aref key 0))))
        (t key)))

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

(defun emacsvox-terminal--named-regions (location)
  "Label a copy of the visible regions of LOCATION for speech.
The ordinal counts matching labels in display order.  It is independent
of the indices assigned by the multiplexer."
  (let ((window (nth 1 location))
        (tool (caar location))
        (regions (mapcar #'copy-sequence (nth 5 location)))
        (groups (make-hash-table :test #'equal)))
    (dolist (region regions)
      (push region (gethash (emacsvox-terminal--region-name window (car region) tool) groups)))
    (maphash
     (lambda (name group)
       (cl-loop with count = (length group) for region in group for i downfrom count
                do (push (if (= count 1) name (format "%s %d of %d" name i count))
                         (cdr region))))
     groups)
    regions))

(defun emacsvox-terminal--focused-region-name (location)
  "Name the active region of LOCATION, qualifying duplicate positions."
  (let ((bounds (nth 2 location)))
    (or (and (nth 5 location)
             (cadr (assoc bounds (emacsvox-terminal--named-regions location))))
        (emacsvox-terminal--region-name (nth 1 location) bounds (caar location)))))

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

(defun emacsvox-terminal--window-transition (before after)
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
                   ((and (not (equal prior id)) (emacsvox-terminal--identified-window-p id)) 'window)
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

(defun emacsvox-terminal--window-change (before after icon)
  "Describe the first changed window or region from BEFORE to AFTER with ICON.
Return the presentation reason, text, cue and an optional `window'
marker for a numbered destination.  Pane moves omit the marker."
  (when-let* ((move (emacsvox-terminal--window-transition before after)))
    (pcase-let* ((`(,kind ,from ,to) move)
                 (`(,id ,window ,bounds ,dividers ,title . ,_) to)
                 (region (emacsvox-terminal--focused-region-name to))
                 (text
                  (pcase kind
                    ('window
                     (string-join (delq nil (list (concat "Window " (car (last id))) title
                                                  (cond ((eq dividers 'zoomed) "zoomed")
                                                        ((not (equal window bounds)) region)))) ", "))
                    ('zoom
                     (string-join (delq nil (list "Zoomed"
                                                  (emacsvox-terminal--region-name window (nth 2 from) 'tmux)
                                                  title)) ", "))
                    ('unzoom (string-join (delq nil (list "Zoom off" region title)) ", "))
                    ('pane
                     (concat (upcase (substring region 0 1)) (substring region 1)
                             (when (and (emacsvox-terminal--mux-option (car id) :pane-title) title) (concat ", " title))
                             (when (equal id '(screen nil)) ", empty")))
                    ('split (concat "Split, " region)))))
      (list (emacsvox-terminal--mux-reason (car id) 'position) text icon
            (and (eq kind 'window) 'window)))))

(defun emacsvox-terminal--window-feedback (origin view outer cycle icon)
  "Describe a settled move from ORIGIN into VIEW within OUTER.
Use ICON for the result.  CYCLE requests the single-pane response only
for an unchanged display."
  (let* ((destination (emacsvox-terminal--window-locations view outer t))
         (window (car destination)))
    (or (emacsvox-terminal--window-change origin destination icon)
        (when (and cycle window (equal (caar origin) (car window))
                   (equal (nth 3 window) '(0 . 0)))
          (list (emacsvox-terminal--mux-reason (caar window) 'position)
                (string-join (delq nil (list "Only one pane" (nth 4 window))) ", ") icon)))))

(defun emacsvox-terminal--inactive-refresh-p (before old new outer)
  "Whether only OUTER changed from BEFORE while OLD became NEW.
Leave the active timer and keys alone. An identical redraw of the
whole terminal can still answer a deliberate clear or Vim command."
  (and before outer
       (or (not (equal (plist-get before :text) (plist-get outer :text)))
           (not (equal (plist-get before :styles) (plist-get outer :styles))))
       (cl-every (lambda (key) (equal (plist-get old key) (plist-get new key)))
                 '(:generation :layout :size :cursor-offset :cursor-type :cursor-past-margin
                   :display-beginning :text :styles :tmux-notice :screen-notice :mux-control))))

(provide 'emacsvox-terminal-navigation)
;;; emacsvox-terminal-navigation.el ends here
