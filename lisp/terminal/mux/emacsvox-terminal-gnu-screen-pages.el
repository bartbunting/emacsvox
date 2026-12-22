;;; emacsvox-terminal-gnu-screen-pages.el --- Read GNU Screen pages and choosers  -*- lexical-binding: t; -*-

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

;; Follow a page of bindings, a licence, a window list or a display list.
;; Describe changes to the page separately from moving its selection.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-gnu-screen-display)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--gnu-screen-list-motions
  '(up down home end next prior ?j ?k ?\C-a ?\C-e ?\C-n ?\C-p ?\C-b ?\C-f ?\C-u ?\C-d ?n ?N)
  "Screen list keys that can leave the highlight on the same item.")

(defun emacsvox-terminal--gnu-screen-page-label (control event)
  "Name the list action requested by EVENT in CONTROL."
  (cond
   ((memq event emacsvox-terminal--gnu-screen-list-motions) "Move in list")
   ((eq (plist-get control :kind) 'displays) (and (eq event ?\s) "Refresh"))
   ((and (integerp event) (<= ?0 event ?9)) "Window choice")
   (t (pcase event
        (?m "Window order toggle") (?g "Group nesting toggle") (?a "All windows")
        ((or ?\C-h 'backspace 127) "Parent group")
        ((or ?, ?.) "Window number swap")))))

(defun emacsvox-terminal--gnu-screen-key (key)
  "Speak a KEY printed in Screen help using its terminal spelling."
  (pcase key
    ("sp" "Space") ("^?" "Delete") ("^[" "Escape") ("^I" "Tab") ("^M" "Return")
    (":kB:" "Shift Tab")
    (_ (if (and (length= key 2) (= (aref key 0) ?^))
           (concat "control " (emacsvox-terminal--mux-key-name (downcase (substring key 1))))
         (emacsvox-terminal--mux-key-name key)))))

(defun emacsvox-terminal--gnu-screen-binding-row (row)
  "Read a single ROW of Screen help in its displayed order.
The grid shows command then keys.  Bindings with arguments follow
the grid and put the key first."
  (let ((case-fold-search nil) (pos 0) cells)
    (if (string-match (rx string-start (group (+ (not blank))) (+ blank)
                          (group (+ (any lower "_")) blank (+ nonl)) string-end) row)
        (let ((key (match-string 1 row)) (action (match-string 2 row)))
          (concat (emacsvox-terminal--gnu-screen-key key) ", " action))
      (while (string-match (rx (or string-start (>= 2 blank))
                               (group (+ (any lower "_"))) (+ blank)
                               (group (+ (not blank)) (* " " (+ (not blank))))) row pos)
        (let ((command (match-string 1 row)) (keys (match-string 2 row)))
          (setq pos (match-end 0))
          (push (concat command ", "
                        (mapconcat #'emacsvox-terminal--gnu-screen-key (split-string keys) " or ")) cells)))
      (if cells (string-join (nreverse cells) ". ") (string-trim row)))))

(defun emacsvox-terminal--gnu-screen-page (region command prior)
  "Identify a help or licence page in REGION for COMMAND following PRIOR."
  (when (memq command '(help license))
    (let* ((rows (plist-get region :rows))
           (end (- (cdr (plist-get region :size)) 2))
           (footer (string-trim (or (and (> end 0) (nth end rows)) "")))
           (header (string-trim (or (car rows) "")))
           (keys (cond ((string-prefix-p "[Press Space for next" footer)
                        "Space for next page, Return to close.")
                       ((string-prefix-p "[Press Space or Return" footer)
                        "Space or Return to close."))))
      (when (and keys (zerop (plist-get region :cursor-column))
                 (= (1+ end) (plist-get region :cursor-row)))
        (cond
         ((and (eq command 'help) (string-prefix-p "Screen key bindings," header))
          (let ((page (cond ((string-match (rx "page " (group (+ digit) " of " (+ digit)) ".") header)
                             (match-string 1 header))
                            ((string-match (rx "page " (group (+ digit)) blank) header)
                             (match-string 1 header)))))
            (list :kind 'help :title "Screen help" :page page
                  :text (concat "Screen help" (when page (concat ", page " page)) ". " keys)
                  :rows (seq-remove (lambda (s) (or (string-blank-p s) (string-search "Command key:" s)))
                                    (seq-subseq rows 1 end)))))
         ((and (eq command 'license)
               (or (eq (plist-get prior :kind) 'license)
                   (string-prefix-p "GNU Screen version " (or (cadr rows) ""))))
          (list :kind 'license :title "Screen licence" :text (concat "Screen licence. " keys)
                :rows (seq-remove #'string-blank-p (seq-take rows end)))))))))

(defun emacsvox-terminal--gnu-screen-choice (region command)
  "Read only the highlighted choice in the window or display list in REGION.
Match the heading and row to COMMAND.  Omit device and account names."
  (when-let* (((memq command '(windows displays)))
              (rows (plist-get region :rows)) (header (car rows))
              (y (plist-get region :cursor-row)) ((>= y 2))
              ((zerop (plist-get region :cursor-column)))
              (line (nth y rows))
              ;; Screen leaves a plain dollar sign in the last column
              ;; when the display list does not fit the region.
              (end (if (and (eq command 'displays) (string-suffix-p "$" line)
                            (= (string-width line) (car (plist-get region :size))))
                       (1- (length line))
                     (length (string-trim-right line))))
              ((emacsvox-terminal--gnu-screen-highlight region y 0 end)))
    (cond
     ((and (eq command 'windows)
           (string-match (rx string-start (* blank) "Num Name" (+ blank) "Flags" (* blank) string-end) header))
      (let* ((limit (emacsvox-terminal--column-index line (string-search "Flags" header)))
             (item (and limit (string-trim-right (substring line 0 limit)))))
        (when (and item (string-match (rx string-start (* blank) (group (+ digit)) (+ blank)
                                          (group (+ nonl)) string-end) item))
          (let ((number (match-string 1 item)) (name (match-string 2 item)))
            (list :kind 'windows :title "Windows" :number number
                  :order (cl-loop for row in rows
                                  when (string-match (rx string-start (* blank) (group (+ digit)) blank) row)
                                  collect (match-string 1 row))
                  :text (concat "Window " number ", " (emacsvox-terminal--sanitize-metadata-value name)))))))
     ((and (eq command 'displays)
           (string-match-p (rx string-start "term-type" (+ blank) "size" (+ blank)) header)
           (string-prefix-p "[Press Space to ref" (string-trim (car (last rows))))
           (string-match (rx string-start (* blank) (+ (not blank)) (+ blank)
                             (group (+ digit)) "x" (group (+ digit)) (+ blank) (+ nonl)) line))
      (list :kind 'displays :title "Displays"
            :text (format "Display %d, %s columns, %s rows" (1- y) (match-string 1 line) (match-string 2 line)))))))

(defun emacsvox-terminal--gnu-screen-page-result (control prior key)
  "Announce the page or selected item in CONTROL after KEY from PRIOR."
  (let ((kind (plist-get control :kind)) (from (plist-get prior :kind))
        (text (plist-get control :text)))
    (pcase kind
      ((or 'help 'license)
       (cond
        ((not (eq from kind))
         (list 'screen-control
               (concat text (when (eq kind 'help) " Control e q b for bindings, control e q r to browse."))
               'help))
        ((and (eq key ?\s) (not (equal control prior))) (list 'screen-control text 'scroll))))
      ((or 'windows 'displays)
       (cond
        ((and (eq from 'confirm) (memq key '(?n ?N ?\C-g)))
         (list 'screen-cancelled (concat "Cancelled. " text) 'n-answer))
        ((and (not (eq from kind)) (not (plist-get prior :parent)))
         (list 'screen-control
               (if (eq kind 'windows) (concat "Windows. " text ". Return to select.")
                 (concat "Displays. " text ". Space to refresh, Return to close.")) 'open-object))
        ((and (eq key ?m) (eq from 'windows)
              (not (equal (plist-get prior :order) (plist-get control :order))))
         (list 'screen-control (concat "Window order changed. " text) 'item))
        ((or (not (equal (plist-get prior :text) text)) (and (eq kind 'displays) (eq key ?\s)))
         (list 'screen-control text 'select-object))
        ((memq key emacsvox-terminal--gnu-screen-list-motions) (list 'screen-control text 'item)))))))

(provide 'emacsvox-terminal-gnu-screen-pages)
;;; emacsvox-terminal-gnu-screen-pages.el ends here
