;;; emacsvox-terminal-area.el --- Identify a terminal application area  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

;; Recognise window identity, captions and status rows.  Supply the
;; bounds and identity used to keep comparisons within an application.

;;; Code:

(require 'emacsvox-terminal-snapshot)

(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--tmux-current-field (line)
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

(defun emacsvox-terminal--tmux-window (line)
  "Identify the session and active window on a default tmux status LINE.
The program title and clock can change without switching windows."
  (when line
    (if-let* ((field (emacsvox-terminal--tmux-current-field line)))
        (list 'tmux (car field) (cadr field))
      ;; On narrow displays the default clock can displace every window
      ;; number. Do not infer a window or program name from the clock.
      (when (string-match (rx string-start "[" (group (+ (not (any "]")))) "]" blank
                              (* anything) (= 2 digit) ":" (= 2 digit) blank
                              (= 2 digit) "-" (= 3 alpha) "-" (= 2 digit) (* blank) string-end)
                          line)
        (list 'tmux (match-string 1 line) nil)))))

(defun emacsvox-terminal--caption-window (caption)
  "Return the GNU Screen window number at the start of CAPTION."
  (and (string-match (rx string-start (* blank) (group (+ digit)) (+ blank) (not blank))
                     caption)
       (match-string 1 caption)))

(defun emacsvox-terminal--empty-caption-p (caption)
  "Whether CAPTION shows the marker for an empty GNU Screen region."
  (string-match-p (rx string-start (* blank) "--" (* blank) string-end) caption))

(defun emacsvox-terminal--other-caption-p (screen)
  "Check for a numbered, full-width inverse caption elsewhere in SCREEN."
  (cl-loop for line in (plist-get screen :rows)
           with start = 0
           thereis (and (emacsvox-terminal--caption-window line)
                        (= (string-width line) (car (plist-get screen :size)))
                        (emacsvox-terminal--inverse-range-p screen start (+ start (length line))))
           do (cl-incf start (1+ (length line)))))

(defun emacsvox-terminal--possible-caption-p (screen line)
  "Check the shape of LINE before locating its style runs in SCREEN."
  (and line (plist-get screen :styles)
       (string-match-p (rx string-start (* blank) (or digit "--")) line)
       (= (string-width line) (car (plist-get screen :size)))))

(defun emacsvox-terminal--caption-at (screen line start &optional bottom)
  "Check a possible caption LINE at START in SCREEN, optionally at BOTTOM.
The default window number is padded.  Require a full inverse row so
ordinary numbered text remains part of the application.  Empty regions
need a neighbouring number or a previously verified split display."
  (when (and start (emacsvox-terminal--inverse-range-p screen start (+ start (length line))))
    (if-let* ((number (emacsvox-terminal--caption-window line)))
        (list 'screen number)
      (when (or (and bottom (not (plist-get screen :layout)) (plist-get screen :screen-empty-captions))
                (string-match-p (rx string-start (* blank) "--" (+ blank) (+ digit) blank (not blank)) line)
                (and (emacsvox-terminal--empty-caption-p line) (emacsvox-terminal--other-caption-p screen)))
        '(screen nil)))))

(defun emacsvox-terminal--screen-caption (screen line &optional row)
  "Identify a GNU Screen caption LINE at ROW or at the bottom of SCREEN."
  (when (emacsvox-terminal--possible-caption-p screen line)
    (emacsvox-terminal--caption-at
     screen line (cond ((not row) (- (length (plist-get screen :text)) (length line)))
                       ((zerop row) 0)
                       (t (emacsvox-terminal--snapshot-row-start screen row)))
     (not row))))

(defun emacsvox-terminal--application-area (screen &optional direct)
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
                             (emacsvox-terminal--tmux-window (car rows))
                             (emacsvox-terminal--screen-caption screen (car rows) 0))))
         (last (and outer (nth (1- height) rows)))
         ;; Only the comparison screen can have a covered caption. Its
         ;; identity comes from the restored numbered window.
         (bottom (and last
                      (or (plist-get screen :covered-caption)
                          (and (eq (car notice) (1- height)) (cadr notice))
                          (emacsvox-terminal--tmux-window last)
                          (emacsvox-terminal--screen-caption screen last))))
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

(defun emacsvox-terminal--bottom-notice-p (old new area)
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
    (and (emacsvox-terminal--inverse-range-p new start (+ start (length text)))
         (not (plist-get (emacsvox-terminal--application-area new) :window))
         (equal (butlast rows) (butlast (plist-get old :rows))))))

(defun emacsvox-terminal--area-status-row (screen area)
  "Return the outer status row for AREA in SCREEN, if present."
  (nth (if (zerop (plist-get area :top)) (plist-get area :bottom) 0)
       (plist-get screen :rows)))

(defun emacsvox-terminal--shared-caption-p (caption)
  "Return non-nil for a CAPTION shared by several Screen regions."
  (string-match-p (rx (not blank) (+ blank)
                      (or (seq (+ digit) blank (not blank)) (seq "--" (* blank) string-end)))
                  caption))

(defun emacsvox-terminal--divided-area-p (screen area rows &optional start)
  "Check for multiple panes in ROWS from AREA in SCREEN.
START is the first row number, defaulting to the top of the area.
GNU Screen stacks captions between regions or puts several numbered
titles on the same inverse row.  Its vertical border can be a space."
  (let ((caption (and (eq (car (plist-get area :window)) 'screen)
                      (emacsvox-terminal--area-status-row screen area))))
    (or (and caption (emacsvox-terminal--shared-caption-p caption))
        ;; Use original row positions even if old box cells were excluded.
        ;; A page of numbered rows needs only one scan of the styled text.
        (cl-loop with starts for line in rows for row from (or start (plist-get area :top))
                 thereis (or (string-match-p "[│┃║─━═]" line)
                             (when (emacsvox-terminal--possible-caption-p screen line)
                               (unless starts
                                 (setq starts (emacsvox-terminal--row-start-offsets (plist-get screen :text))))
                               (and (< row (length starts))
                                    (emacsvox-terminal--caption-at screen line (aref starts row))))
                             (emacsvox-terminal--tmux-window line))))))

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

(defun emacsvox-terminal--same-window-p (before after)
  "Check the window in AFTER against any known identity in BEFORE."
  (and (equal (plist-get before :layout) (plist-get after :layout))
       (or (null (plist-get before :window))
           (equal (plist-get before :window) (plist-get after :window)))))

(defun emacsvox-terminal--same-area-p (before after)
  "Whether application areas BEFORE and AFTER still agree."
  (and (= (plist-get before :top) (plist-get after :top))
       (= (plist-get before :bottom) (plist-get after :bottom))
       (emacsvox-terminal--same-window-p before after)))

(defun emacsvox-terminal--shared-edit-area (old new)
  "Return the area where an edit can ignore a confirmed outer status row.
Keep both cursors inside the same window.  A change to the number of
characters above the input would invalidate saved text offsets."
  (when-let* (((plist-get old :alternate-screen))
              ((plist-get new :alternate-screen))
              ((equal (plist-get old :size) (plist-get new :size)))
              ((equal (plist-get old :generation) (plist-get new :generation)))
              (area (emacsvox-terminal--application-area old))
              ((plist-get area :window))
              ((emacsvox-terminal--same-area-p area (emacsvox-terminal--application-area new)))
              (top (plist-get area :top))
              (last (1- (plist-get area :bottom)))
              (before (plist-get old :cursor-row))
              (after (plist-get new :cursor-row))
              ((and (<= top before last) (<= top after last)))
              ((or (zerop top)
                   (= (length (car (plist-get old :rows)))
                      (length (car (plist-get new :rows)))))))
    area))

(defun emacsvox-terminal--status-refresh-p (old new &optional allow-motion)
  "Whether a status refresh leaves the application in OLD and NEW unchanged.
With ALLOW-MOTION, the cursor can move within the application."
  (when-let* (((plist-get old :alternate-screen))
              ((not (equal (plist-get old :text) (plist-get new :text))))
              ((or allow-motion
                   (and (equal (plist-get old :cursor-offset) (plist-get new :cursor-offset))
                        (eq (plist-get old :cursor-past-margin)
                            (plist-get new :cursor-past-margin)))))
              ((equal (plist-get old :styles) (plist-get new :styles)))
              (area (emacsvox-terminal--shared-edit-area old new))
              (top (plist-get area :top))
              (bottom (plist-get area :bottom)))
    (equal (emacsvox-terminal--list-slice (plist-get old :rows) top bottom)
           (emacsvox-terminal--list-slice (plist-get new :rows) top bottom))))

(defun emacsvox-terminal--window-changed-p (old new)
  "Whether a previously identified window in OLD has changed in NEW."
  (and (plist-get old :alternate-screen) (plist-get new :alternate-screen)
       (let ((area (or (plist-get (plist-get old :activity) :area)
                       (emacsvox-terminal--application-area old))))
         (and (plist-get area :window)
              (not (emacsvox-terminal--same-window-p area (emacsvox-terminal--application-area new)))))))

(defun emacsvox-terminal--document-rows (area rows)
  "Return ROWS within AREA above its navigation prompt."
  (emacsvox-terminal--list-slice rows (plist-get area :top) (1- (plist-get area :bottom))))

(defun emacsvox-terminal--last-cell-may-clip-p (area)
  "Whether the layout of AREA can hide the final cell of a full row."
  (or (eq (car (plist-get area :window)) 'screen)
      (assq 'screen (plist-get area :layout))))

(defun emacsvox-terminal--active-title-p (screen area title)
  "Whether the status row in SCREEN identifies TITLE as active in AREA."
  (when-let* ((window (plist-get area :window))
              ((and (eq (car window) 'tmux) (nth 2 window)))
              (status (emacsvox-terminal--area-status-row screen area)))
    (string-match-p (rx blank (literal (nth 2 window)) ":" (literal title)
                        "*" (or blank string-end))
                    status)))

(provide 'emacsvox-terminal-area)
;;; emacsvox-terminal-area.el ends here
