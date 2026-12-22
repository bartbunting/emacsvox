;;; emacsvox-terminal-gnu-screen-windows.el --- Follow GNU Screen windows and regions  -*- lexical-binding: t; -*-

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

;; Check the visible window number, region bounds and caption before
;; describing the result of a command or returning from a control.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-gnu-screen-display)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--gnu-screen-window-list (text requested)
  "Describe the active window in TEXT after a list or a REQUESTED number."
  (let ((entries (split-string text (rx (>= 2 blank)) t)) current name windows)
    (when (and entries
               (cl-every
                (lambda (item)
                  (when (string-match (rx string-start (group (+ digit)) (group (* (any "*$!@&LZ-")))
                                          blank (group (+ nonl)) string-end) item)
                    (let ((n (match-string 1 item)) (flags (match-string 2 item))
                          (title (match-string 3 item)))
                      (when (string-search "*" flags) (setq current n name title))
                      (push (concat n ", " title) windows))))
                entries)
               current)
      (if (and requested (not (equal requested current)))
          (list (concat "Window " requested " not selected. Current window " current ", " name) 'warn-user)
        (list (concat "Windows. " (string-join (nreverse windows) ". ") ". Current window " current) 'item)))))

(defun emacsvox-terminal--gnu-screen-blank (raw location)
  "Follow a confirmed Screen LOCATION into a display of only empty regions.
Lone dashes never establish a new Screen session.  Require the old
geometry, a full inverse caption and an otherwise empty display in RAW."
  (let* ((window (nth 1 location)) (bottom (nth 2 window))
         (rows (plist-get raw :rows)) (line (nth bottom rows))
         (area (list :window '(screen nil) :top 0 :bottom bottom)))
    (when (and (zerop (car window)) (= (1+ bottom) (cdr (plist-get raw :size)))
               line (= (string-width line) (car (plist-get raw :size)))
               (string-match-p (rx string-start (+ (seq (* blank) "--")) (* blank) string-end) line)
               (emacsvox-terminal--gnu-screen-highlight raw bottom 0 (length line))
               (cl-every (lambda (s) (string-match-p (rx string-start (* (or blank "--")) string-end) s)) rows))
      (let* ((layer (emacsvox-terminal--pane-layer raw area))
             (bounds (if layer (and (consp layer) (cddr layer)) window)))
        (when bounds
          (list :kind 'blank :text "Empty region" :origin (list (list '(screen nil) window bounds))))))))

(defun emacsvox-terminal--gnu-screen-body-id (screen cursor)
  "Fingerprint the rows above SCREEN's bottom caption.
Screen can clear the search field by writing a row of spaces. Ignore
only final padding beyond the original application CURSOR."
  (when-let* ((last (1- (cdr (plist-get screen :size))))
              (caption (emacsvox-terminal--snapshot-row-start screen last))
              (end (1- caption)) (text (plist-get screen :text))
              ((and (integerp cursor) (<= 0 cursor end))))
    (while (and (> end cursor) (eq (aref text (1- end)) ?\s)) (cl-decf end))
    (secure-hash 'sha256 text 0 end)))

(defun emacsvox-terminal--gnu-screen-return-point (before origin)
  "Remember the cursor in BEFORE when its numbered region matches ORIGIN.
Keep no application or caption text while a control owns the display."
  (when-let* ((location (car origin))
              ((null (cdr origin)))
              ((emacsvox-terminal--identified-window-p (car location)))
              (window (nth 1 location))
              ((= (nth 2 window) (1- (cdr (plist-get before :size)))))
              ((equal origin (emacsvox-terminal--window-locations (emacsvox-terminal--active-screen before) before)))
              (body (emacsvox-terminal--gnu-screen-body-id before (plist-get before :cursor-offset))))
    (list :body body :cursor-row (plist-get before :cursor-row)
          :cursor-column (plist-get before :cursor-column)
          :cursor-offset (plist-get before :cursor-offset)
          :cursor-past-margin (plist-get before :cursor-past-margin))))

(defun emacsvox-terminal--gnu-screen-place (location)
  "Read the window and active region in LOCATION without application text."
  (pcase-let ((`((screen ,number) ,window ,bounds ,_ ,title . ,_) location))
    (string-join (delq nil (list (if number (concat "Window " number) "Empty region")
                                 title (unless (equal window bounds)
                                         (emacsvox-terminal--region-name window bounds 'screen)))) ", ")))

(defun emacsvox-terminal--gnu-screen-position (origin after command)
  "Describe a region or window change from ORIGIN to AFTER following COMMAND."
  (when (and (eq (caaar after) 'screen) (equal (cadar origin) (cadar after)))
    (let* ((location (car after)) (bounds (nth 2 location)) (window (nth 1 location))
           (previous (nth 2 (car origin))) (same (equal (caar origin) (car location)))
           (change (emacsvox-terminal--window-change origin after (if (eq command 'create) 'open-object 'select-object))))
      (cond
       ((and (eq command 'split) same (not (equal bounds previous))
             (<= (car previous) (car bounds)) (<= (cadr previous) (cadr bounds))
             (<= (nth 2 bounds) (nth 2 previous)) (<= (nth 3 bounds) (nth 3 previous)))
        (list 'screen-position (concat "Split, " (emacsvox-terminal--region-name window bounds 'screen)) 'open-object))
       ((and (memq command '(remove only)) (not (equal previous bounds))
             (or (eq command 'remove) (equal bounds window)))
        (list 'screen-position
              (concat (if (eq command 'only) "One region. " "Region removed. ")
                      (emacsvox-terminal--gnu-screen-place location)) 'close-object))
       (change)
       ((and (memq command '(focus remove only)) (equal previous window) (equal bounds window))
        '(screen-position "Only one region" warn-user))
       ((memq command '(title select))
        (list 'screen-position (emacsvox-terminal--gnu-screen-place location) 'select-object 'window))))))

(defun emacsvox-terminal--gnu-screen-exit (screen request)
  "Identify the reply to REQUEST in SCREEN without reading shell arguments."
  (let* ((command (plist-get request :command))
         (kind (plist-get (plist-get request :control) :kind))
         (rows (plist-get screen :rows))
         (cursor (plist-get screen :cursor-row))
         (row (max 0 (if (string-prefix-p "[" (or (nth cursor rows) "")) cursor (1- cursor))))
         (line (string-trim-right (or (nth row rows) ""))))
    (cond
     ((eq command 'lock) '("Lock requested"))
     ((and (eq kind 'confirm) (equal line "[screen is terminating]"))
      '("Screen exited" y-answer))
     ((and (memq command '(detach suspend))
           (string-match-p (rx string-start "[detached" (optional " from " (+ nonl)) "]" string-end) line))
      '("Screen detached" close-object))
     ((eq command 'suspend)
      (while (and (> row 0) (< (- cursor row) 4)
                  (= (string-width (nth (1- row) rows)) (car (plist-get screen :size))))
        (setq line (concat (nth (cl-decf row) rows) line)))
      (if (string-match-p (rx string-start "[" (+ digit) "]" (optional (any "+-")) (+ blank)
                              (or "Stopped" "Suspended") (+ blank) "screen" (or blank string-end)) line)
          '("Screen suspended" close-object)
        '("Suspend requested")))
     ((eq command 'detach) '("Detach requested")))))

(provide 'emacsvox-terminal-gnu-screen-windows)
;;; emacsvox-terminal-gnu-screen-windows.el ends here
