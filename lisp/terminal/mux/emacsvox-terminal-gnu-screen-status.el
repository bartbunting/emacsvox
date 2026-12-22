;;; emacsvox-terminal-gnu-screen-status.el --- Interpret GNU Screen status messages  -*- lexical-binding: t; -*-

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

;; A status message can occupy a caption or the terminal title.  Check
;; the command and region before accepting a title as a response.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-gnu-screen-display)
(require 'emacsvox-terminal-gnu-screen-copy)
(require 'emacsvox-terminal-gnu-screen-windows)

(defun emacsvox-terminal--gnu-screen-notice (text command request)
  "Recognise Screen response TEXT after COMMAND in REQUEST."
  (let (case-fold-search)
    (cond
     ((member text '("No other window." "No more windows." "No window available."
                     "No window selected." "No other region." "No room for new region."))
      (list text 'warn-user))
     ((equal text "empty buffer") '("Empty paste buffer" warn-user))
     ((equal text "Detach aborted.") '("Cancelled" n-answer))
     ((string-match (rx string-start "Width " (group (+ digit)) " chars too small" string-end) text)
      (let ((n (match-string 1 text)))
        (list (concat "Region too narrow by " n (if (equal n "1") " column" " columns")) 'warn-user)))
     ((string-match-p (rx string-start ": " (+ (any lower "_")) ": window required" string-end) text)
      '("Empty region. Select a window first." warn-user))
     ((string-prefix-p "Copybuffer written to \"" text) '("Exchange file written" save-object))
     ((string-match (rx string-start "Slurped " (group (+ digit)) " characters into buffer" string-end) text)
      (list (concat "Read " (match-string 1 text) " characters into paste buffer") 'item))
     ((and (eq command 'remove-file) (string-suffix-p " removed" text)) '("Exchange file removed" close-object))
     ((string-match (rx string-start "This " (or "is" "IS") " window " (group (+ digit))
                        " (" (group (* nonl)) ")." string-end) text)
      (list (concat "Window " (match-string 1 text) ", " (match-string 2 text)) 'item))
     ((string-match (rx string-start "Window " (group (+ digit)) " (" (* nonl) ") killed." string-end) text)
      (list (concat "Window " (match-string 1 text) " killed") 'y-answer))
     ((string-match (rx string-start (group (any "+-")) (group (or "flow" "wrap"))
                        (group (optional "(auto)")) string-end) text)
      (list (concat (if (equal (match-string 2 text) "wrap") "Wrap" "Flow control")
                    (if (equal (match-string 1 text) "+") " on" " off")
                    (unless (string-empty-p (match-string 3 text)) ", automatic")) 'item))
     ((string-match (rx string-start "switched to " (group (or "audible" "visual")) " bell." string-end) text)
      (list (concat (capitalize (match-string 1 text)) " bell") 'item))
     ((string-match-p (rx string-start (or "The window" (seq "Window " (+ digit) " (" (* nonl) ")"))
                          " is " (or "now" "no longer") " being monitored for "
                          (or "activity" "all activity" (seq (optional (+ digit) " sec. ") "silence"))
                          "." string-end) text)
      (list text 'item))
     ((string-match-p (rx string-start "Your termcap does not specify how to change the terminal's width") text)
      '("Terminal width change unavailable" warn-user))
     ((string-match-p (rx string-start ": unknown command ") text) '("Unknown Screen command" warn-user))
     ((string-match (rx string-start (group (= 2 digit) ":" (= 2 digit) ":" (= 2 digit))
                        blank (= 3 alpha) (+ blank) (repeat 1 2 digit) blank) text)
      (list (match-string 1 text) 'time))
     ((string-match (rx string-start "screen " (group (+ (any digit "."))) " (GNU)") text)
      (list (concat "GNU Screen " (match-string 1 text)) 'item))
     ((string-match (rx string-start "(" (group (+ digit)) "," (group (+ digit)) ")/("
                        (group (+ digit)) "," (group (+ digit)) ")" (* nonl) blank
                        (group (+ digit)) "(" (group (* nonl)) ")" string-end) text)
      (list (format "Window %s, %s. %s columns, %s rows. Row %s, column %s"
                    (match-string 5 text) (match-string 6 text) (match-string 3 text)
                    (match-string 4 text) (match-string 2 text) (match-string 1 text)) 'item))
     ((string-prefix-p "Screen image written to \"" text) '("Screen image written" save-object))
     ((string-prefix-p "Termcap entry written to \"" text) '("Termcap entry written" save-object))
     ((string-match-p (rx string-start (or "Creating" "Appending to") " logfile \"" (+ nonl) "\"." string-end)
                      text)
      '("Logging on" item))
     ((string-match-p (rx string-start "Logfile \"" (+ nonl) "\" closed." string-end) text)
      '("Logging off" item))
     ((string-match-p (rx (or " -- no slurp: " " not removed: ")) text)
      '("Exchange file unavailable" warn-user))
     ((memq command '(list window select last))
      (let ((key (plist-get request :key)) (field (plist-get (plist-get request :control) :field)))
        (emacsvox-terminal--gnu-screen-window-list
         text (cond ((and (eq command 'window) (integerp key) (<= ?0 key ?9)) (string key))
                    ((and (eq command 'select) field (string-match-p (rx string-start (+ digit) string-end) field))
                     field))))))))

(defun emacsvox-terminal--gnu-screen-wait-until (screen command event now)
  "Allow for Screen's key and status timers for COMMAND and EVENT in SCREEN at NOW."
  (let ((until (plist-get (or (plist-get screen :screen-notice)
                              (plist-get screen :mux-control)) :hold-until)))
    ;; With hardstatus, Screen can hold one message for a second
    ;; before replacing it.  A real reply ends the wait immediately.
    (when (and until (<= until now)) (setq until nil))
    ;; The default maptimeout for Escape is 300 milliseconds.
    (if (and (eq command 'copy) (memq event '(27 escape)))
        (max (or until 0) (+ now 0.45))
      until)))

(defun emacsvox-terminal--gnu-screen-title-p (title command)
  "Whether a changed terminal TITLE could answer the delivered COMMAND.
Screen can put messages in a terminal title instead of the caption.
An application can change that same title at any time."
  (or (string-match-p (rx string-start "Width " (+ digit) " chars too small" string-end) title)
      (pcase command
        ((or 'window 'select 'list 'number)
         (string-match-p (rx string-start (or "This " "No other window." digit)) title))
        ('copy (emacsvox-terminal--gnu-screen-copy-message title))
        ('wrap (string-match-p (rx string-start (any "+-") "wrap") title))
        ('flow (string-match-p (rx string-start (any "+-") "flow") title))
        ('bell (string-prefix-p "switched to " title))
        ('monitor (string-prefix-p "Window " title))
        ('silence (string-prefix-p "The window " title))
        ('time (string-match-p (rx string-start (= 2 digit) ":") title))
        ('info (string-prefix-p "(" title))
        ('version (string-prefix-p "screen " title))
        ('width (string-prefix-p "Your termcap " title))
        ('hardcopy (string-prefix-p "Screen image " title))
        ('termcap (string-prefix-p "Termcap entry " title))
        ('log (string-match-p (rx string-start (or "Logfile " "Creating logfile " "Appending to logfile ")) title))
        ((or 'paste 'write) (or (equal title "empty buffer") (string-prefix-p "Copybuffer written " title)))
        ('read (or (string-prefix-p "Slurped " title) (string-search " -- no slurp: " title)))
        ('remove-file (or (string-suffix-p " removed" title) (string-search " not removed: " title)))
        ('power (equal title "Detach aborted."))
        ('kill (string-suffix-p ") killed." title))
        ((or 'command 'last) t))))

(defun emacsvox-terminal--gnu-screen-status (raw view before location command prior request now)
  "Read a message in RAW or a title change since BEFORE at LOCATION.
Check VIEW and COMMAND against the original REQUEST and PRIOR control.
NOW dates a held message."
  (let* ((overlay (emacsvox-terminal--gnu-screen-message raw))
         (title (plist-get raw :title))
         (status (and (not overlay) request title (not (equal title (plist-get before :title)))
                      (emacsvox-terminal--gnu-screen-title-p title command)
                      (equal (seq-take location 3)
                             (seq-take (car (emacsvox-terminal--window-locations view raw)) 3))
                      title))
         (message (or overlay status))
         (copy (and message (eq command 'copy) (emacsvox-terminal--gnu-screen-copy-message message)))
         (notice (and message (not copy) (emacsvox-terminal--gnu-screen-notice message command request))))
    (when (or copy notice overlay)
      (append (or copy (list :kind 'notice :text (or (car notice) "Screen message") :icon (cadr notice)))
              (and (eq (plist-get copy :kind) 'copy) (plist-get prior :selecting) '(:selecting t))
              (when status (list :hold-until (+ now 1.10)))))))

(provide 'emacsvox-terminal-gnu-screen-status)
;;; emacsvox-terminal-gnu-screen-status.el ends here
