;;; emacsvox-eat-tmux.el --- Follow tmux controls in EAT -*- lexical-binding: t; -*-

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

;; Interpret a redacted display, including remote tmux sessions.  A
;; control can cover the status line or obscure the current split.
;; Keep its origin for orientation when the control closes.  Never send
;; a key, query a server, or interpret the covered pane as a response.

;;; Code:

(require 'emacsvox-eat-layout)
(require 'emacsvox-eat-presentation)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-eat--tmux-request nil
  "Most recent delivered action in a recognised tmux window.")

(defvar emacsvox-eat--navigation-timeout)

(defun emacsvox-eat--tmux-confirmation (text)
  "Describe a complete tmux confirmation in TEXT, including the answer keys."
  (when (string-match (rx string-start "kill-" (group (or "pane" "window"))
                          " " (group (+ anything)) "? (y/n)" string-end) text)
    (let ((target (match-string 1 text))
          (name (emacsvox-eat--sanitize-metadata-value (match-string 2 text))))
      (when (and name (or (equal target "window")
                          (string-match-p (rx string-start (+ digit) string-end) name)))
        (list :kind 'confirm :target target
              :text (format "Kill %s %s? Lowercase y for yes, n for no." target name))))))

(defun emacsvox-eat--tmux-status-control (screen row)
  "Find a prompt replacing the status line of SCREEN at ROW."
  (when-let* (((eq row (plist-get screen :cursor-row)))
              ((not (eq (plist-get screen :cursor-type) :invisible)))
              (line (nth row (plist-get screen :rows)))
              ((= (string-width line) (car (plist-get screen :size))))
              (start (emacsvox-eat--snapshot-row-start screen row))
              ((not (emacsvox-eat--snapshot-range-concealed-p screen start (+ start (length line))))))
    (emacsvox-eat--tmux-confirmation (string-trim-right line))))

(defun emacsvox-eat--tmux-pane-count (location)
  "Count visible panes in a complete unzoomed tmux LOCATION."
  (when (and (eq (caar location) 'tmux) (not (eq (nth 3 location) 'zoomed)))
    (cond ((nth 5 location) (length (nth 5 location)))
          ((equal (nth 3 location) '(0 . 0)) 1))))

(defun emacsvox-eat--tmux-view (old before new)
  "Give a tmux control precedence over the apparent pane in NEW.
OLD and BEFORE are the preceding active and full displays.  Only a
numbered tmux window can establish the position of its status row."
  (let* ((previous (or before old))
         (raw (or emacsvox-eat--outer-screen new))
         (prior (plist-get old :tmux-control)))
    (if-let* ((new) ((plist-get previous :alternate-screen))
              ((plist-get raw :alternate-screen))
              ((equal (plist-get previous :generation) (plist-get raw :generation)))
              ((equal (plist-get previous :size) (plist-get raw :size)))
              (area (emacsvox-eat--application-area previous))
              (id (or (plist-get prior :window) (plist-get area :window)))
              ((eq (car id) 'tmux)) ((emacsvox-eat--identified-window-p id))
              (row (or (plist-get prior :row)
                       (if (zerop (plist-get area :top)) (plist-get area :bottom) 0)))
              (control (emacsvox-eat--tmux-status-control raw row))
              (origin (or (plist-get prior :origin) (emacsvox-eat--window-locations old before))))
        (let ((panes (if prior (plist-get prior :panes)
                       (emacsvox-eat--tmux-pane-count (car (emacsvox-eat--window-locations old before t))))))
          (setq emacsvox-eat--outer-screen (plist-put raw :tmux-control (list :row row :window id)))
          (plist-put (emacsvox-eat--unresolved-view raw 'multiplexer) :tmux-control
                     (append control (list :row row :window id :origin origin :panes panes))))
      new)))

(defun emacsvox-eat--tmux-control-result (control prior key origin view outer)
  "Report CONTROL or the verified return from PRIOR after KEY.
Compare ORIGIN with the destination VIEW within OUTER before naming
the result of a destructive command."
  (cond
   ((eq (plist-get control :kind) 'confirm)
    (list 'tmux-question (plist-get control :text) 'ask-short-question))
   ((eq (plist-get prior :kind) 'confirm)
    (let* ((after (emacsvox-eat--window-locations view outer t))
           (location (car after))
           (change (emacsvox-eat--window-change origin after))
           (count (emacsvox-eat--tmux-pane-count location))
           (icon (pcase key (?y 'y-answer) ((or ?n ?N) 'n-answer) (_ 'close-object))))
      (cond
       ((not (eq (caar location) 'tmux)) nil)
       ((memq key '(?n ?N ?\e escape ?\C-g))
        (list 'tmux-cancelled "Cancelled" icon))
       ((and (eq key ?y) (equal (caar origin) (car location))
             (equal (plist-get prior :target) "pane")
             count (equal (plist-get prior :panes) (1+ count)))
        (let ((region (if (= count 1) "One pane"
                        (emacsvox-eat--region-name (nth 1 location) (nth 2 location) 'tmux))))
          (list 'tmux-position (concat "Pane closed. " region
                                       (when-let* ((name (nth 4 location))) (concat ", " name)))
                icon)))
       (change (list (car change) (cdr change) icon))
       (t (list 'tmux-control "Confirmation closed" icon)))))))

(defun emacsvox-eat--tmux-feedback (origin view outer cycle request)
  "Describe a settled display after REQUEST with the existing window policy.
ORIGIN, VIEW, OUTER and CYCLE have the meaning in `emacsvox-eat--window-feedback'."
  (let* ((control (plist-get view :tmux-control))
         (prior (plist-get request :control))
         (key (plist-get request :key)))
    (or (emacsvox-eat--tmux-control-result control prior key origin view outer)
        (when-let* ((change (emacsvox-eat--window-feedback origin view outer cycle)))
          (list (car change) (cdr change))))))

(provide 'emacsvox-eat-tmux)
;;; emacsvox-eat-tmux.el ends here
