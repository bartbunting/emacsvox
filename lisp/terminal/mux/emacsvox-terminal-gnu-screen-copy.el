;;; emacsvox-terminal-gnu-screen-copy.el --- Read GNU Screen copy mode  -*- lexical-binding: t; -*-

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

;; Track a selection, single-character find or incremental search.
;; Report copy confirmations without repeating the selected text.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-mux-copy)
(require 'emacsvox-terminal-gnu-screen-display)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--gnu-screen-find-keys
  '((?f . "Find forward") (?F . "Find backward") (?t . "Until forward") (?T . "Until backward"))
  "Copy motions that silently wait for one target character.")

(defun emacsvox-terminal--gnu-screen-copy-label (control event)
  "Name the copy action requested by EVENT in CONTROL."
  (cond
   ((plist-get control :find) "Find character")
   ((alist-get event emacsvox-terminal--gnu-screen-find-keys))
   ((memq event '(?\s ?\r return ?Y ?W ?A ?>)) "Copy selection")
   ((memq event '(?n ?N)) "Repeat search")
   ((memq event '(?\; ?,)) "Repeat find")
   ((memq event '(?o ?x)) "Other end")
   ((eq event ?c) "Left margin") ((eq event ?C) "Right margin")
   ((eq event ?\C-l) "Refresh")))

(defun emacsvox-terminal--gnu-screen-copy-action (control key)
  "Describe a delivered KEY in CONTROL, including any wait for hardstatus.
The target of a silent find is one character, even if it is a command key."
  (let* ((find (and (not (plist-get control :find)) (alist-get key emacsvox-terminal--gnu-screen-find-keys)))
         (wait (and (not (plist-get control :find))
                    (memq key '(?\s ?\r return ?q ?\C-g ?A ?Y ?W ?> ?a ?J ?v ?V))
                    (plist-get control :hold-until)))
         (next (if (or find (plist-get control :find))
                   (plist-put (copy-sequence control) :find find)
                 control)))
    (list :next next :wait-until wait :label (emacsvox-terminal--gnu-screen-copy-label control key))))

(defconst emacsvox-terminal--gnu-screen-copy-settings
  '((":set append" . "Append on") (":set noappend" . "Append off")
    (":set nu" . "Skip line numbers") (":set nonu" . "Include line numbers")
    ("Lines joined" . "Lines joined") ("Lines joined with blanks" . "Lines joined with blanks")
    ("Lines joined with comma" . "Lines joined with comma") ("Multiple lines (LF)" . "Separate lines"))
  "Screen copy settings that leave the selection active.")

(defun emacsvox-terminal--gnu-screen-copy-message (message)
  "Describe a copy-mode MESSAGE without quoting the selection."
  (cond
   ((string-match (rx string-start (group (or "Copy mode" "First mark set")) " - Column "
                      (group (+ digit)) " Line " (group (+ digit)) (or "(" string-end)) message)
    (let ((opening (equal (match-string 1 message) "Copy mode")))
      (list :kind 'copy :title "Copy mode"
            :text (format "%s. Row %s, column %s" (if opening "Copy mode" "First mark set")
                          (match-string 3 message) (match-string 2 message))
            :row (1- (string-to-number (match-string 3 message)))
            :column (1- (string-to-number (match-string 2 message)))
            :selecting (not opening)
            :icon (if opening 'open-object 'mark-object))))
   ((string-match (rx string-start (group (or "Copied" "Appended")) " " (group (+ digit))
                      " character" (optional "s") (or " into buffer" " to buffer") string-end) message)
    (let ((n (match-string 2 message)))
      (list :kind 'notice :text (concat (match-string 1 message) " " n
                                      (if (equal n "1") " character" " characters"))
            :icon 'save-object)))
   ((equal message "Copy mode aborted") '(:kind notice :text "Copy mode cancelled" :icon close-object))
   ((equal message "Pattern not found")
    '(:kind copy :title "Copy mode" :text "Pattern not found" :icon warn-user))
   ((assoc message emacsvox-terminal--gnu-screen-copy-settings)
    (list :kind 'copy :title "Copy mode" :icon 'item
          :text (cdr (assoc message emacsvox-terminal--gnu-screen-copy-settings))))
   ((string-match (rx string-start "Column " (group (+ digit))
                      (optional "(" (group (+ digit)) ".." (group (+ digit)) ")")
                      " Line " (group (+ digit)) "(") message)
    (list :kind 'copy :title "Copy mode" :icon 'item
          :text (concat (format "Row %s, column %s" (match-string 4 message) (match-string 1 message))
                        (when (match-string 2 message)
                          (format ", margins %s to %s" (match-string 2 message) (match-string 3 message))))))))

(defun emacsvox-terminal--gnu-screen-isearch (region prior key)
  "Read the incremental search prompt in REGION after KEY in PRIOR.
The cursor follows the match, so the query ends at the last inverse cell."
  (when-let* ((row (1- (cdr (plist-get region :size))))
              (line (nth row (plist-get region :rows)))
              ((string-match (rx string-start (group (optional "failing ")) "I-search"
                                 (group (optional " backward")) ": ") line))
              (start (match-end 0))
              (status (match-string 1 line))
              (direction (match-string 2 line))
              (offset (emacsvox-terminal--snapshot-row-start region row))
              (end (cl-loop with pos = offset
                            for (a b style) in (plist-get region :styles)
                            while (<= a pos)
                            when (and (< pos b) (memq 'inverse-like (plist-get style :traits)))
                            do (setq pos b)
                            finally return (min (length line) (- pos offset))))
              ((<= start end)) ((emacsvox-terminal--gnu-screen-highlight region row 0 end)))
    (let* ((query (emacsvox-terminal--sanitize-output-row (substring line start end)))
           (backward (not (string-empty-p direction)))
           (cursor (plist-get region :cursor-row))
           (match (and (eq (plist-get prior :kind) 'isearch) (memq key '(?\C-s ?\C-r))
                       (string-empty-p status) (not (string-empty-p query)) (< cursor row)
                       (nth cursor (plist-get region :rows)))))
      (list :kind 'isearch :parent 'copy :field query :point (length query)
            :text (if backward "Incremental search backward" "Incremental search forward")
            :match (and match (emacsvox-terminal--bounded-output (list (string-trim-right match))))
            :selecting (plist-get prior :selecting)
            :failed (not (string-empty-p status)) :backward backward))))

(defun emacsvox-terminal--gnu-screen-isearch-result (control prior)
  "Announce a changed Screen incremental search in CONTROL relative to PRIOR."
  (let ((text (plist-get control :text)))
    (cond ((and (plist-get control :failed) (not (plist-get prior :failed)))
           '(screen-control "Pattern not found" warn-user))
          ((or (not (eq (plist-get prior :kind) 'isearch))
               (not (eq (plist-get control :backward) (plist-get prior :backward))))
           (list 'screen-control (if-let* ((match (plist-get control :match)))
                                    (concat text ". " match) text) 'ask-question))
          ((plist-get control :match) (list 'screen-control (plist-get control :match) 'item)))))

(defun emacsvox-terminal--gnu-screen-copy-row (region prior request)
  "Track REGION after the temporary notice in PRIOR clears following REQUEST."
  (let* ((row (plist-get region :cursor-row))
         (line (string-trim-right (or (nth row (plist-get region :rows)) ""))))
    (list :kind 'copy :title "Copy mode" :row row :column (plist-get region :cursor-column)
          :text (if (string-blank-p line) "Blank" (emacsvox-terminal--bounded-output (list line)))
          :find (plist-get prior :find)
          :selecting (or (plist-get prior :selecting)
                         (and (eq (plist-get prior :kind) 'copy) (eq (plist-get request :key) ?y)))
          :span (emacsvox-terminal--mux-copy-span region row line)
          :content line :hold-until (plist-get prior :hold-until))))

(defun emacsvox-terminal--gnu-screen-copy-result (control prior key unchanged)
  "Speak the copy-mode CONTROL reached by KEY in PRIOR.
Ignore stale notices when the display is UNCHANGED."
  (let* ((find (plist-get prior :find))
         (prompt (and (not find) (alist-get key emacsvox-terminal--gnu-screen-find-keys)))
         (same-row (or (not (plist-get prior :row)) (equal (plist-get control :row) (plist-get prior :row))))
         (cue (and (not (memq key '(?o ?x))) (emacsvox-terminal--mux-copy-cue control prior))))
    (cond
     ((and prompt (eq (plist-get prior :kind) 'copy))
      (list 'screen-control (concat prompt ", press a character") 'ask-question))
     ((and (plist-get control :icon) (not unchanged))
      (list 'screen-control (plist-get control :text) (plist-get control :icon)))
     ((and (eq (plist-get prior :parent) 'copy) (eq key ?\C-g))
      '(screen-cancelled "Cancelled" close-object))
     ((or unchanged (not (plist-get control :content))) nil)
     ((and cue (eq key ?y) (not find)) (list 'screen-control "Line selected" cue))
     (t
      (let ((unit (cond ((eq (plist-get prior :parent) 'copy) 'line)
                        ((or find (memq key '(?\; ?,))) 'character)
                        ((memq key '(?w ?b ?e)) 'word)
                        ((eq key ?B) 'before-space-word)
                        ((eq key ?E) 'after-space-word)
                        ((and same-row (memq key '(left right ?h ?l ?0 ?$ ?^ ?| ?\C-a ?\C-h ?x ?o)))
                         'character)
                        ((memq key '(up down left right home end prior next ?k ?j ?h ?l ?g ?G ?H ?M ?L
                                       ?n ?N ?+ ?- ?% ?x ?o ?\C-u ?\C-d ?\C-b ?\C-f ?\C-p ?\C-n ?\C-y ?\C-e))
                         'line))))
        (when unit
          (list 'screen-control (emacsvox-terminal--mux-copy-destination control unit)
                (or cue (and (memq key '(prior next ?\C-u ?\C-d ?\C-b ?\C-f)) 'scroll)))))))))

(provide 'emacsvox-terminal-gnu-screen-copy)
;;; emacsvox-terminal-gnu-screen-copy.el ends here
