;;; emacsvox-terminal-nano.el --- Interpret GNU nano input and visible results  -*- lexical-binding: t; -*-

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

;; Associate delivered editing keys with evidence from the active view.
;; Use the same comparisons and ordered feedback as the Vim reader.  Only
;; the adapter consults a live clock or speaks the results.

;;; Code:

(require 'emacsvox-terminal-nano-display)
(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-comparison)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--nano-input nil
  "Oldest unconfirmed screen, delivered keys and deadline for this editor.")

(defun emacsvox-terminal--nano-clear-input ()
  "Forget this editor's pending input and comparison screen."
  (setq emacsvox-terminal--nano-input nil))

(defun emacsvox-terminal--nano-evidence (now)
  "Describe the input still awaiting a repaint at NOW."
  (when-let* ((deadline (plist-get emacsvox-terminal--nano-input :deadline)))
    (list :input (< now deadline) :deadline deadline)))

(defun emacsvox-terminal--nano-printable-p (key)
  "Whether KEY can contribute to a run of inserted text."
  (and (characterp key) (>= key 32) (/= key 127)))

(defun emacsvox-terminal--nano-interpret (event count screen now)
  "Remember a delivered EVENT repeated COUNT times at NOW on SCREEN.
Consecutive text keys can share a repaint.  A new command starts its
own comparison so a silent movement cannot consume the next edit."
  (let* ((count (or count 1))
         (key (pcase event
                ((or 13 10 'linefeed) 'return)
                (127 'backspace)
                (_ event)))
         (pending (plist-get emacsvox-terminal--nano-input :keys))
         (prior (and (plist-get (emacsvox-terminal--nano-evidence now) :input)
                     (emacsvox-terminal--nano-printable-p key)
                     (emacsvox-terminal--nano-printable-p (car pending))
                     emacsvox-terminal--nano-input))
         (keys (plist-get prior :keys)))
    (setq emacsvox-terminal--nano-input
          (when (and key screen (> count 0) (<= (+ count (length keys)) emacsvox-terminal--editor-input-limit))
            (list :origin (or (plist-get prior :origin) screen)
                  :keys (nconc keys (make-list count key))
                  :deadline (+ now emacsvox-terminal--editor-input-timeout))))))

(defun emacsvox-terminal--nano-shell-return-p (screen prompt now caller override)
  "Check SCREEN for a return to PROMPT at NOW, possibly under OVERRIDE.
CALLER can confirm a restored shell across intervening output.  GNU
Screen can leave the old document above a prompt on the last row."
  (let ((key (car (last (plist-get emacsvox-terminal--nano-input :keys)))))
    (and (or override
             (and (plist-get (emacsvox-terminal--nano-evidence now) :input)
                  (memq key '(24 17 return ?y ?Y ?n ?N))))
         (not (emacsvox-terminal--nano-view screen))
         (or prompt
             (let ((area (emacsvox-terminal--application-area screen)))
               (or (emacsvox-terminal--restored-shell-prompt screen area (1- (plist-get area :bottom)) "nano")
                   (when-let* (((consp caller)) (hash (plist-get caller :prompt-hash))
                               (visible (emacsvox-terminal--alternate-prompt screen)))
                     (equal hash (secure-hash 'sha256 visible)))))))))

(defun emacsvox-terminal--nano-row (view &optional prefix repeat)
  "Describe the reached row in VIEW with optional spoken PREFIX.
REPEAT allows a successful search to reach the last line spoken."
  (when-let* ((point (plist-get view :point)))
    (list 'row 'editor (emacsvox-terminal--editor-navigation-line point)
          point (plist-get view :number) prefix repeat)))

(defun emacsvox-terminal--nano-word (line index)
  "Name the visible word beginning at INDEX in LINE, or the cell reached."
  (if (and (string-match (rx (+ (or alnum "_"))) line index) (= index (match-beginning 0)))
      (list 'navigation 'editor (match-string 0 line))
    (list 'character 'editor (or (and (< index (length line)) (aref line index)) ?\s))))

(defun emacsvox-terminal--nano-moved-p (before after)
  "Whether BEFORE and AFTER place the cursor in different text cells."
  (or (/= (plist-get before :row) (plist-get after :row))
      (/= (plist-get before :column) (plist-get after :column))))

(defun emacsvox-terminal--nano-repeat-search (from to status)
  "Describe a repeated search from FROM to TO, including any wrap STATUS."
  (let* ((before (plist-get from :point)) (after (plist-get to :point))
         (same-line (and (= (plist-get before :row) (plist-get after :row))
                         (equal (plist-get before :line) (plist-get after :line))
                         (equal (plist-get from :number) (plist-get to :number)))))
    (when (or (not same-line) (emacsvox-terminal--nano-moved-p before after))
      (let ((column (when same-line (format "Column %d" (1+ (plist-get after :column))))))
        (emacsvox-terminal--nano-row to (if (and status column) (concat status ". " column) (or status column)) t)))))

(defun emacsvox-terminal--nano-motion (key old new from to)
  "Describe a confirmed move by KEY from OLD to NEW with views FROM and TO."
  (let* ((before (plist-get from :point)) (after (plist-get to :point))
         (row (plist-get before :row)) (target (plist-get after :row))
         (line (plist-get after :line)) (index (plist-get after :index))
         (direction (cond ((memq key '(down 14)) 'down) ((memq key '(up 16)) 'up)))
         (renumbered (not (equal (plist-get from :number) (plist-get to :number))))
         (moved (or renumbered (emacsvox-terminal--nano-moved-p before after))))
    (cond
     ((and (eq (plist-get to :kind) 'field) (memq key '(up down 16 14))
           (not (equal line (plist-get before :line))))
      (list 'navigation 'editor (emacsvox-terminal--editor-row-text line)))
     ((and direction
           (or (emacsvox-terminal--editor-row-motion-p old new row target (plist-get after :text-window) direction)
               ;; Nano may centre the reached line when it scrolls.
               (and (not (equal (plist-get old :rows) (plist-get new :rows)))
                    (or (/= row target) renumbered))))
      (emacsvox-terminal--nano-row to))
     ((and (or (memq key '(prior next 25 C-home C-end ?\M-\\ ?\M-/))
               (and (eq key 22) (not (plist-get from :modern))))
           (or moved (not (equal line (plist-get before :line)))))
      (emacsvox-terminal--nano-row to))
     ((and (memq key '(C-left C-right))
           (or moved (emacsvox-terminal--editor-row-motion-p
                      old new row target (plist-get after :text-window)
                      (if (eq key 'C-right) 'down 'up))))
      (emacsvox-terminal--nano-word line index))
     ((and moved (memq key '(left right home end 1 2 5 6)))
      (if (/= row target) (emacsvox-terminal--nano-row to)
        (list 'character 'editor (if (< index (length line)) (aref line index) ?\s)))))))

(defun emacsvox-terminal--nano-edit (key old new from to)
  "Describe a visible edit by KEY from OLD to NEW with views FROM and TO."
  (let* ((before (plist-get from :point)) (after (plist-get to :point))
         (a (plist-get before :line)) (b (plist-get after :line))
         (i (plist-get before :index)) (j (plist-get after :index))
         (row (plist-get before :row)) (target (plist-get after :row))
         (window (plist-get after :text-window))
         (back (memq key '(backspace 8)))
         (delete (memq key '(delete 4))))
    (cond
     ((and (or back delete)
           (or (not (equal a b)) (and back (< j i)))
           (when-let* ((removed (emacsvox-terminal--editor-row-deletion before after back)))
             (list (car removed) 'editor (cadr removed)))))
     ((and back (zerop i) (emacsvox-terminal--editor-joined-p before after))
      (list 'deletion 'editor ?\n))
     ((and delete (= row target) (= i j) (= i (length a))
           (not (equal a b)) (string-prefix-p a b))
      (list 'deletion 'editor ?\n))
     ((and (memq key '(tab 9)) (emacsvox-terminal--editor-indent-p before after))
      (list 'indent 'editor (format "Column %d" (1+ (plist-get after :column)))))
     ((and (eq key 'return) (eq (plist-get to :kind) 'document)
           (when-let* ((line (emacsvox-terminal--editor-split-line before after old new)))
             (list 'new-line 'editor line))))
     ((and (memq key '(21 22)) (< row target) (equal a b)
           (equal i j) (zerop i))
      (let ((lines (cl-loop for n from row below target
                            collect (emacsvox-terminal--editor-line new n window))))
        (list 'paste 'editor (or (emacsvox-terminal--bounded-output lines) "blank"))))
     ((and (memq key '(11 24 21 22)) (not (equal a b)))
      (let* ((change (emacsvox-terminal--sequence-change a b))
             (start (plist-get change :start))
             (old-end (plist-get change :old-end)) (new-end (plist-get change :new-end)))
        (cond
         ((and (memq key '(11 24)) (equal b (emacsvox-terminal--editor-line old (1+ row) window)))
          (list 'deletion 'editor (emacsvox-terminal--editor-row-text a)))
         ((and (memq key '(11 24))
               (when-let* ((removed (emacsvox-terminal--editor-row-deletion before after (< j i))))
                 (list (car removed) 'editor (cadr removed)))))
         ((and (memq key '(21 22)) (= start i old-end) (< start new-end))
          (list 'paste 'editor (emacsvox-terminal--editor-row-text (substring b start new-end))))
         (t (emacsvox-terminal--nano-row to))))))))

(defun emacsvox-terminal--nano-help (key old new from to)
  "Read the help page or first visible line reached by KEY.
OLD and NEW contain the screens described by FROM and TO."
  (let* ((body (emacsvox-terminal--list-slice (plist-get new :rows) (plist-get to :top) (plist-get to :end)))
         (opening (not (eq (plist-get from :kind) 'help))))
    (when (or opening (not (equal body (emacsvox-terminal--list-slice
                                        (plist-get old :rows) (plist-get from :top) (plist-get from :end)))))
      (if (and (not opening) (memq key '(up down 16 14)))
          (list 'navigation 'editor (emacsvox-terminal--editor-row-text (car body)))
        (when-let* ((text (emacsvox-terminal--bounded-output body)))
          (list 'navigation 'editor (concat (when opening "Help. ") (string-trim text))))))))

(defun emacsvox-terminal--nano-status (key from to)
  "Return a new visible notice from FROM to TO after KEY.
Continuous cursor coordinates only speak on a location request."
  (when-let* ((status (plist-get to :status))
              ((not (equal status (plist-get from :status)))))
    (unless (and (string-match-p (rx string-start "line" (+ blank) digit (+ nonl) "col") status)
                 (not (eq key (if (plist-get from :modern) 16 3))))
      (string-clean-whitespace status))))

(defun emacsvox-terminal--nano-return (key from to status)
  "Check what returned to the document from FROM after KEY.
The prompt can disappear before a write confirmation or cancellation
arrives.  Wait for STATUS before describing the result in TO."
  (cond
   ((plist-get from :help) (emacsvox-terminal--nano-row to "Help closed"))
   ((and status (not (equal status "Search Wrapped"))) (list 'status 'editor status))
   ((or (eq key 3)
        (and (eq key 'return)
             (string-match-p (rx string-start (or "Write to File" "File Name to Write"
                                                   "Append to File" "Prepend to File"))
                             (or (plist-get from :field) ""))))
    nil)
   (t (emacsvox-terminal--nano-row to status t))))

(defun emacsvox-terminal--nano-prompt-result (from to)
  "Compare the controls in FROM and TO without repeating field edits."
  (let ((question (plist-get to :question)) (kind (plist-get to :kind))
        (target (plist-get to :target)))
    (cond
     ((and target (plist-get from :target) (not (equal target (plist-get from :target))))
      (list 'navigation 'editor target))
     ((and question
           (or (not (eq (plist-get from :kind) kind))
               (not (equal (plist-get from :field) (plist-get to :field)))
               (and (eq kind 'question) (not (equal question (plist-get from :question))))))
      (list 'question 'editor question)))))

(defun emacsvox-terminal--nano-resolve (baseline screen diff automatic now _bell)
  "Resolve input on BASELINE against SCREEN and DIFF at time NOW.
AUTOMATIC permits a newly visible question without a delivered key."
  (when (or (plist-get diff :size-changed)
            (not (plist-get (emacsvox-terminal--nano-evidence now) :input)))
    (emacsvox-terminal--nano-clear-input))
  (let* ((keys (plist-get emacsvox-terminal--nano-input :keys)) (key (car (last keys)))
         (old (or (plist-get emacsvox-terminal--nano-input :origin) baseline))
         (from (emacsvox-terminal--nano-view old)) (to (emacsvox-terminal--nano-view screen))
         (kind (plist-get to :kind)) (prior (plist-get from :kind))
         (before (plist-get from :point)) (after (plist-get to :point))
         (status (emacsvox-terminal--nano-status key from to))
         (changed (or (not (equal (plist-get old :size) (plist-get screen :size)))
                      (not (eq (plist-get old :alternate-screen) (plist-get screen :alternate-screen)))))
         (compatible (and keys from to (not changed)))
         remaining
         (result
          (cond
           ((and (or compatible automatic) (emacsvox-terminal--nano-prompt-result from to)))
           ((not compatible) nil)
           ((eq kind 'help) (emacsvox-terminal--nano-help key old screen from to))
           ((and (eq kind 'document) (memq prior '(field question help)))
            (emacsvox-terminal--nano-return key from to status))
           ((and before after (eq kind 'document) (memq key '(?\M-w ?\M-q))
                 (or (not status) (equal status "Search Wrapped"))
                 (emacsvox-terminal--nano-repeat-search from to status)))
           (status (list (if (equal status "Mark Set") 'selection-start 'status) 'editor status))
           ((and before after (eq prior kind))
            (or (when-let* (((emacsvox-terminal--nano-printable-p key))
                            (echo (emacsvox-terminal--editor-echo keys before after old screen nil)))
                  (setq remaining (cdr echo))
                  (list 'echo 'editor (car echo) after))
                (emacsvox-terminal--nano-motion key old screen from to)
                (emacsvox-terminal--nano-edit key old screen from to))))))
    (cond
     (remaining
      (setf (plist-get emacsvox-terminal--nano-input :origin) screen
            (plist-get emacsvox-terminal--nano-input :keys) remaining))
     ;; A repaint with different text and a new cursor position can
     ;; contradict the pending letters.  Start the next run afresh.
     ((or result changed
          (and compatible before after (emacsvox-terminal--nano-printable-p key)
               (not (equal (plist-get before :line) (plist-get after :line)))
               (emacsvox-terminal--nano-moved-p before after)))
      (emacsvox-terminal--nano-clear-input)))
    (list :outcome (cond (result 'results) (emacsvox-terminal--nano-input 'waiting) (t 'quiet))
          :status (or (plist-get to :question) status) :results (and result (list result)))))

(provide 'emacsvox-terminal-nano)
;;; emacsvox-terminal-nano.el ends here
