;;; emacsvox-terminal-tmux-windows.el --- Recognise tmux pane and window changes  -*- lexical-binding: t; -*-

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

;; Compare pane geometry, marks and window identities before reporting a
;; change.  Read numbered overlays and the clock from their visible cells.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-focus)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--tmux-mark (raw)
  "Return the mark flag of the current window in RAW or nil if unknown."
  (when-let* ((line (emacsvox-terminal--area-status-row raw (emacsvox-terminal--application-area raw)))
              (field (emacsvox-terminal--tmux-current-field line)))
    (if (string-match-p (rx string-start "*" (* (any "!#~Z-")) "M") (substring line (nth 3 field)))
        'marked 'clear)))

(defun emacsvox-terminal--tmux-pane-count (location)
  "Count visible panes in a complete unzoomed tmux LOCATION."
  (when (and (eq (caar location) 'tmux) (not (eq (nth 3 location) 'zoomed)))
    (cond ((nth 5 location) (length (nth 5 location)))
          ((equal (nth 3 location) '(0 . 0)) 1))))

(defconst emacsvox-terminal--tmux-digits
  '((31 17 17 17 31) (1 1 1 1 1) (31 1 31 16 31) (31 1 31 1 31) (17 17 31 1 1)
    (31 16 31 1 31) (31 16 31 17 31) (31 1 1 1 1) (31 17 31 17 31) (31 17 31 1 31))
  "Five rows of five bits per digit in the large tmux number display.
Set bits are coloured spaces, with the leftmost cell in the high bit.")

(defun emacsvox-terminal--tmux-block-row (screen starts cells y x width)
  "Read WIDTH background blocks at Y, X in SCREEN as a bit mask.
Use row STARTS and style CELLS to reject concealed or ambiguous text."
  (when-let* ((line (nth y (plist-get screen :rows)))
              (left (emacsvox-terminal--column-index line x))
              (right (emacsvox-terminal--column-index line (+ x width)))
              ;; EAT omits trailing unstyled spaces.  A digit such as
              ;; 2 can leave just its leftmost cell on the fourth row.
              (padding (max 0 (- (+ x width) (string-width line))))
              ((= (+ (- right left) padding) width))
              (offset (aref starts y)))
    (let ((mask 0))
      (cl-loop for index from left below right
               for style = (aref cells (+ offset index))
               for traits = (plist-get style :traits)
               if (memq 'concealed traits) return nil
               else do (setq mask (+ (ash mask 1)
                                     (if (and (eq (aref line index) ?\s) (memq 'background-color traits))
                                         1 0)))
               finally return (ash mask padding)))))

(defun emacsvox-terminal--tmux-block-digits (screen starts cells y x count)
  "Read COUNT complete large digits at Y, X using SCREEN, STARTS and CELLS."
  (catch 'incomplete
    (let (digits)
      (dotimes (i count)
        (let* ((left (+ x (* i 6)))
               (rows (cl-loop for r from y below (+ y 5)
                              collect (emacsvox-terminal--tmux-block-row screen starts cells r left 5)))
               (digit (cl-position rows emacsvox-terminal--tmux-digits :test #'equal)))
          (unless digit (throw 'incomplete nil))
          (push (+ ?0 digit) digits)))
      (apply #'string (nreverse digits)))))

(defun emacsvox-terminal--tmux-pane-number (screen starts cells bounds)
  "Read a centred pane number in BOUNDS using SCREEN, STARTS and CELLS.
Try complete numbers before shorter ones.  Pane indices are independent
of the visible reading order and can start above zero."
  (pcase-let ((`(,top ,left ,bottom ,right) bounds))
    (when (>= (- bottom top) 5)
      (cl-loop with y = (+ top (/ (- bottom top) 2) -2)
               with centre = (+ left (/ (- right left) 2))
               for n downfrom (min 10 (/ (- right left) 6)) to 1
               thereis (emacsvox-terminal--tmux-block-digits screen starts cells y (- centre (* n 3)) n)))))

(defun emacsvox-terminal--tmux-numbers (screen location)
  "Describe the numbers painted on SCREEN over the panes of LOCATION."
  (when-let* ((bounds (nth 2 location))
              (regions (or (nth 5 location) (and (equal (nth 1 location) bounds) (list (list bounds)))))
              (starts (emacsvox-terminal--row-start-offsets (plist-get screen :text)))
              (cells (emacsvox-terminal--style-cells screen)))
    (catch 'incomplete
      (let (numbers labels active)
        (dolist (region regions)
          (let ((number (emacsvox-terminal--tmux-pane-number screen starts cells (car region))))
            (when (or (not number) (member number numbers)) (throw 'incomplete nil))
            (push number numbers)
            (when (equal bounds (car region)) (setq active number))
            (push (if (not (cadr region)) (concat "Pane " number)
                    (concat number ", " (cadr region) (when (equal bounds (car region)) ", active")))
                  labels)))
        (list :indices numbers :active active
              :text (if (length= labels 1) (car labels)
                      (concat "Pane numbers. " (string-join (nreverse labels) ". "))))))))

(defun emacsvox-terminal--tmux-clock (screen bounds)
  "Read an unambiguous time from the clock face in BOUNDS of SCREEN."
  (pcase-let* ((`(,top ,left ,bottom ,right) bounds)
               (width (- right left)) (height (- bottom top))
               (centre (+ top (/ height 2))))
    (if (and (>= width 30) (>= height 6))
        (when-let* ((y (+ top (/ (- height 6) 2))) (x (+ left (/ (- width 30) 2)))
                    (starts (emacsvox-terminal--row-start-offsets (plist-get screen :text)))
                    (cells (emacsvox-terminal--style-cells screen))
                    (hour (emacsvox-terminal--tmux-block-digits screen starts cells y x 2))
                    (minute (emacsvox-terminal--tmux-block-digits screen starts cells y (+ x 18) 2))
                    ((< (string-to-number hour) 24)) ((< (string-to-number minute) 60)))
          (concat hour ":" minute))
      (when-let* ((line (nth centre (plist-get screen :rows)))
                  (a (emacsvox-terminal--column-index line left))
                  (b (emacsvox-terminal--column-index line right))
                  (text (string-trim (substring line a b)))
                  ((string-match-p (rx string-start (= 2 digit) ":" (= 2 digit)
                                       (optional " " (or "AM" "PM")) string-end) text)))
        text))))

(defun emacsvox-terminal--tmux-overlay (raw old before prior request)
  "Follow a temporary number or clock overlay covering RAW.
Use the geometry from OLD and BEFORE, never the overlay cursor.  Only
a delivered REQUEST or an existing overlay in PRIOR can identify one."
  (when-let* ((kind (or (plist-get request :command) (plist-get prior :kind)))
              ((memq kind '(numbers clock))) ((eq (plist-get raw :cursor-type) :invisible))
              (location (or (plist-get prior :geometry)
                            (car (emacsvox-terminal--window-locations old before (eq kind 'numbers))))))
    (let* ((numbers (eq kind 'numbers))
           (result (if numbers (emacsvox-terminal--tmux-numbers raw location)
                     (emacsvox-terminal--tmux-clock raw (nth 2 location)))))
      (when (or result (not prior))
        ;; Retain bounds and region labels without the window title.
        (unless prior (setf (nth 4 location) nil))
        (append (list :kind kind :geometry location :unconfirmed (not result))
                (cond ((not result) (list :text (if numbers "Pane numbers requested" "Clock requested")))
                      (numbers result) (t (list :text (concat "Clock, " result)))))))))

(defun emacsvox-terminal--tmux-remaining-panes (prior origin location)
  "Return the pane count if LOCATION lost a pane since PRIOR at ORIGIN."
  (when-let* (((equal (caar origin) (car location)))
              (count (emacsvox-terminal--tmux-pane-count location))
              ((equal (plist-get prior :panes) (1+ count))))
    count))

(defun emacsvox-terminal--tmux-pane-closed (prior origin location icon)
  "Describe one pane disappearing since PRIOR at ORIGIN, with LOCATION and ICON."
  (when-let* ((count (emacsvox-terminal--tmux-remaining-panes prior origin location)))
    (let ((region (if (= count 1) "One pane"
                    (emacsvox-terminal--region-name (nth 1 location) (nth 2 location) 'tmux))))
      (list 'tmux-position (concat "Pane closed. " region
                                   (when-let* ((name (nth 4 location))) (concat ", " name)))
            icon))))

(defun emacsvox-terminal--tmux-number-result (prior key origin view outer)
  "Orient the listener when KEY dismissed PRIOR without changing panes.
Report only the position confirmed by VIEW in OUTER relative to ORIGIN."
  (when-let* (((integerp key)) ((<= ?0 key ?9))
              (after (emacsvox-terminal--window-locations view outer t))
              (location (car after))
              ((equal (seq-take (car origin) 3) (seq-take location 3))))
    (let* ((indices (plist-get prior :indices))
           (index (char-to-string key))
           (missing (and indices (not (member index indices))))
           (position (unless (equal (nth 1 location) (nth 2 location))
                       (emacsvox-terminal--region-name (nth 1 location) (nth 2 location) 'tmux))))
      (list 'tmux-position
            (string-join
             (delq nil (list (cond (missing (concat "Pane " index " not displayed"))
                                   ((equal index (plist-get prior :active)) (concat "Pane " index))
                                   (t (concat "Pane " index " requested")))
                             position (nth 4 location))) ", ")
            (if missing 'warn-user 'select-object)))))

(defun emacsvox-terminal--tmux-destination (location session)
  "Name the active window at LOCATION, including its SESSION when needed."
  (pcase-let ((`((tmux ,name ,number) ,window ,bounds ,dividers ,title ,regions) location))
    (list 'tmux-position
          (string-join
           (delq nil (list (when session (concat "Session " name))
                           (concat (if session "window " "Window ") number) title
                           (cond ((eq dividers 'zoomed) "zoomed")
                                 ((not (equal window bounds))
                                  (or (cadr (assoc bounds regions))
                                      (emacsvox-terminal--region-name window bounds 'tmux)))))) ", ")
          'select-object 'window)))

(defun emacsvox-terminal--tmux-position-cue (action)
  "Choose the same cue for ACTION from a menu or a prefix key."
  (pcase action
    ((or 'split 'create) 'open-object)
    ('zoom 'window-resize)
    (_ 'select-object)))

(defun emacsvox-terminal--tmux-dimensions (location)
  "Describe the size and position of the active pane at LOCATION."
  (pcase-let* ((`(,_ ,window ,bounds . ,_) location)
               (`(,y ,x ,bottom ,right) bounds)
               (region (emacsvox-terminal--region-name window bounds 'tmux))
               (rows (- bottom y)) (columns (- right x)))
    (format "%s, %d %s, %d %s" (concat (upcase (substring region 0 1)) (substring region 1))
            rows (if (= rows 1) "row" "rows") columns (if (= columns 1) "column" "columns"))))

(defun emacsvox-terminal--tmux-command-result (request origin view outer)
  "Name a verified effect of REQUEST since ORIGIN in VIEW within OUTER."
  (let ((command (plist-get request :command)))
    (when-let* (((memq command '(mark resize layout swap rotate session)))
                (location (car (emacsvox-terminal--window-locations view outer t)))
                ((eq (caar location) 'tmux))
                ((equal (cadar origin) (cadr location))))
      (cond
       ((not (equal (caar origin) (car location)))
        (when (eq command 'session)
          (emacsvox-terminal--tmux-destination location t)))
       ((eq command 'mark)
        (let ((before (plist-get request :mark))
              (after (emacsvox-terminal--tmux-mark (or outer view))))
          (when (and before after (not (eq before after)))
            (if (eq after 'marked)
                (list 'tmux-control "Pane marked" 'mark-object)
              (list 'tmux-control "Pane mark cleared" 'deselect-object)))))
       ((and (memq command '(resize layout swap rotate))
             (not (equal (nth 2 (car origin)) (nth 2 location))))
        (list 'tmux-position
              (concat (when (eq command 'layout) "Layout changed. ")
                      (emacsvox-terminal--tmux-dimensions location))
              (if (memq command '(resize layout)) 'window-resize 'select-object)))))))

(defun emacsvox-terminal--tmux-exit (screen request)
  "Describe a shell return in SCREEN after a delivered tmux REQUEST.
Use only the last visible result, allowing a wrapped job command.
Never include job arguments, earlier shell output or the paste buffer."
  (let ((command (plist-get request :command))
        (kind (plist-get (plist-get request :control) :kind)))
    (when (or (memq command '(detach suspend))
              (memq kind '(confirm pane-menu window-menu sessions clients windows)))
      (let* ((rows (plist-get screen :rows))
             (cursor (plist-get screen :cursor-row))
             (y (max 0 (if (string-prefix-p "[" (or (nth cursor rows) "")) cursor (1- cursor))))
             (width (car (plist-get screen :size)))
             (line (string-trim-right (or (nth y rows) ""))))
        (cond
         ((equal line "[exited]")
          (list "tmux exited" (if (and (eq kind 'confirm) (eq (plist-get request :key) ?y))
                                  'y-answer 'close-object)))
         ((string-match-p (rx string-start "[detached" (optional " (from session " (+ nonl) ")")
                              "]" string-end) line)
          (list "tmux detached" 'close-object))
         ((eq command 'suspend)
          (while (and (> y 0) (< (- cursor y) 4)
                      (= (string-width (nth (1- y) rows)) width))
            (setq line (concat (nth (cl-decf y) rows) line)))
          (if (string-match-p (rx string-start "[" (+ digit) "]" (optional (any "+-")) (+ blank)
                                  (or "Stopped" "Suspended") (+ blank) "tmux" (or blank string-end)) line)
              (list "tmux suspended" 'close-object)
            (list "Suspend requested")))
         ((eq command 'detach) (list "Detach requested")))))))

(provide 'emacsvox-terminal-tmux-windows)
;;; emacsvox-terminal-tmux-windows.el ends here
