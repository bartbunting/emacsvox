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

;; Compare the origin and destination of a move.  Use the same region
;; names for movement feedback and explicit layout review.

;;; Code:

(require 'emacsvox-terminal-windows)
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
