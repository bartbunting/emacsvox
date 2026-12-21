;;; emacsvox-terminal-vim-window.el --- Identify Vim windows and destinations  -*- lexical-binding: t; -*-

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

;; Compare cursors and labels for window, tab, buffer and quickfix
;; navigation. Keep enough tab history for a monochrome display.

;;; Code:

(require 'emacsvox-terminal-vim-command)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--vim-tabs nil
  "Last identified tab and its visible neighbours on a plain Vim tab line.")

(defun emacsvox-terminal--vim-clear-tabs ()
  "Release the earlier tab name and order on leaving Vim."
  (setq emacsvox-terminal--vim-tabs nil))

(defun emacsvox-terminal--vim-active-tab (screen)
  "Read the active label from a stock Vim tab line on SCREEN."
  (let ((line (car (plist-get screen :rows))))
    (when (and line (string-suffix-p "X" (string-trim-right line)))
      (cl-loop for (start end style) in (plist-get screen :styles)
               while (< start (length line))
               when (and (memq 'bold (plist-get style :traits)) (<= end (length line))
                         (not (memq 'concealed (plist-get style :traits))))
               return (string-trim (substring line start end))))))

(defun emacsvox-terminal--vim-tab-name (screen reported tail changed)
  "Identify the tab on SCREEN after TAIL, using a newly REPORTED filename.
On monochrome terminals, follow the visible order only if the body CHANGED
and the preceding tab was identified on the same tab line."
  (let* ((line (car (plist-get screen :rows)))
         (names (when (and line (string-match (rx string-start (group (+? nonl)) (+ "_") "X" (* blank) string-end) line))
                  (split-string (string-trim (match-string 1 line)) " +| +" t)))
         (previous (when (and names (equal names (cdr emacsvox-terminal--vim-tabs)))
                     (cl-position (car emacsvox-terminal--vim-tabs) names :test #'equal)))
         (name (or (emacsvox-terminal--vim-active-tab screen) reported
                   (and previous changed (member tail '((?g ?t) (?g ?T)))
                        (nth (mod (+ previous (if (eq (cadr tail) ?T) -1 1)) (length names)) names)))))
    (setq emacsvox-terminal--vim-tabs (and name (member name names) (= (cl-count name names :test #'equal) 1)
                                           (cons name names)))
    name))

(defun emacsvox-terminal--vim-opening-help-p (command after screen to)
  "Whether a help COMMAND on SCREEN still awaits its split.
Check the cursor AFTER and footer TO before reading a new window."
  ;; Vim can print the help filename before it draws and enters the split.
  (and command (string-match-p (rx string-start (or "h" "help") (or blank string-end)) command)
       after (= (plist-get after :row) (emacsvox-terminal--vim-status-index screen))
       (not (plist-get to :message))))

(defun emacsvox-terminal--vim-destination (keys command from to screen after origin)
  "Describe a visible destination reached with KEYS or submitted COMMAND.
FROM and TO describe the footers. AFTER is the cursor on SCREEN.
ORIGIN is the display before the first key, when available."
  (let* ((text (plist-get to :text)) (ruler (plist-get to :ruler))
         (verb (and command (car (split-string command "[ !]+" t))))
         (tail (emacsvox-terminal--vim-command-tail keys))
         (tab (or (member verb '("tabnew" "tabedit" "tabe" "tabnext" "tabn" "tabprevious" ; codespell:ignore tabe
                                 "tabp" "tabfirst" "tablast" "tabclose" "tabonly"))
                  (and (not (or (plist-get from :prompt) (plist-get from :mode)))
                       (member tail '((?g ?t) (?g ?T))))))
         (location (and ruler (format "line %d, column %d" (car ruler) (cdr ruler))))
         (line (string-trim (plist-get after :line))))
    (cond
     ((and command
           (string-match (rx string-start "(" (group (+ digit)) " of " (group (+ digit)) ")"
                             (* (any ": ")) (group (* nonl)) string-end) text)
           (member verb '("cn" "cnext" "cp" "cprev" "cprevious" "cc" "cfirst" "clast"
                          "vimgrep" "grep" "lnext" "lprevious")))
      (string-join (delq nil (list (format "Result %s of %s" (match-string 1 text) (match-string 2 text))
                                   location (match-string 3 text))) ", "))
     ((or tab (member verb '("e" "edit" "enew" "b" "buffer" "bn" "bnext" "bp" "bprev" ; codespell:ignore enew
                             "bprevious" "bf" "bfirst" "blast" "h" "help" "helpc" "helpclose")))
      (let* ((help (member verb '("h" "help")))
             (help-line (and help (cl-find-if (lambda (s) (string-match-p (rx "[Help]") s))
                                               (nthcdr (plist-get after :row) (plist-get screen :rows)))))
             (reported (and (or (not tab) (member verb '("tabedit" "tabe" "tabnew"))) ; codespell:ignore tabe
                            (string-match (rx string-start "\"" (group (+ (not (any "\"")))) "\""
                                              (+ blank)) text)
                            (match-string 1 text)))
             (name (if tab (emacsvox-terminal--vim-tab-name
                            screen reported tail
                            (and origin
                                 (not (equal after (emacsvox-terminal--vim-point origin)))))
                     reported)))
        (when (and help-line (string-match emacsvox-terminal--vim-ruler help-line))
          (setq location (format "line %s, column %s" (match-string 1 help-line)
                                 (or (match-string 3 help-line) (match-string 2 help-line)))))
        (string-join
         (delq nil (list (string-join (delq nil (list (cond (tab "Tab") (help "Help") (t "Buffer")) name)) " ")
                         location (emacsvox-terminal--editor-row-text line))) ", "))))))

(defun emacsvox-terminal--vim-window-switch (keys before after)
  "Describe a window switch in KEYS using the rendered windows in BEFORE and AFTER."
  (when (and (cdr keys) (eq (car (last keys 2)) 23)
             (memq (car (last keys)) '(?w ?W ?p ?h ?j ?k ?l 23 left right up down)))
    (let* ((left (or (car (plist-get before :window)) 0))
           (new-left (or (car (plist-get after :window)) 0))
           (row (plist-get before :row)) (new-row (plist-get after :row))
           (direction (cond ((< left new-left) "Right") ((> left new-left) "Left")
                            ((< row new-row) "Lower") ((> row new-row) "Upper"))))
      (when direction
        (list 'navigation (concat direction " window, "
                                  (emacsvox-terminal--editor-navigation-line after)))))))

(provide 'emacsvox-terminal-vim-window)
;;; emacsvox-terminal-vim-window.el ends here
