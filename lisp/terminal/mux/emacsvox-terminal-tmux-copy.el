;;; emacsvox-terminal-tmux-copy.el --- Read tmux copy mode and scrollable views  -*- lexical-binding: t; -*-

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

;; Follow the document, search and selection across changes to the visible
;; rows.  Keep only the information needed to return from a search.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-mux-copy)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--tmux-scroll-views
  '((bindings . "Key bindings") (copy . "Copy mode")
    (messages . "Messages") (list-buffers . "Paste buffers"))
  "tmux views with a scroll indicator in the first row of the active pane.")

(defun emacsvox-terminal--tmux-binding-line (text)
  "Read one binding from tmux help TEXT, including punctuation keys."
  (let (case-fold-search)
    (when (string-match (rx string-start "C-b " (group (+ (not blank))) (+ blank)
                            (group (+ nonl)) string-end) text)
      (let ((key (match-string 1 text)) (description (match-string 2 text)))
        (concat "control b " (emacsvox-terminal--mux-key-name key) ", " description)))))

(defun emacsvox-terminal--tmux-copy-label (control key)
  "Name a default copy-mode KEY sent to a recognised CONTROL.
The selection can be empty and copying is not visible on the screen."
  (when (assq (plist-get control :kind) emacsvox-terminal--tmux-scroll-views)
    (pcase key
      ((or 0 ?\C-\s) "Start selection")
      (?\C-g "Clear selection")
      ((or ?\C-w ?\M-w) "Copy")
      (?\C-k "Copy to end of line")
      ((or ?\r ?\n 'return) (and (or (plist-get control :vi) (plist-get control :selecting)) "Copy"))
      (?A (and (plist-get control :vi) "Append selection"))
      (?D (and (plist-get control :vi) "Copy to end of line"))
      (?\s (and (plist-get control :vi) "Start selection"))
      ((or ?\e 'escape) (and (plist-get control :vi) "Clear selection"))
      ((or ?R ?v) "Rectangle toggle")
      (?\C-v (and (plist-get control :vi) "Rectangle toggle"))
      (?X "Set mark") (?\M-x "Jump to mark")
      (?P "Position toggle") (?r "Refresh")
      (?n "Repeat search") (?N "Reverse search")
      (?\; "Repeat jump") (?, "Reverse jump"))))

(defun emacsvox-terminal--tmux-incremental-search-p (control)
  "Whether CONTROL can show incremental matches in a copy pane."
  (and (eq (plist-get control :parent) 'copy)
       (memq (plist-get control :kind) '(search-up search-down))
       (not (plist-get (plist-get control :document) :vi))))

(defun emacsvox-terminal--tmux-copy-input (control key)
  "Describe a delivered KEY in CONTROL, including a possible empty selection.
An empty selection can leave the display unchanged.  Only a subsequent
change in the highlight can confirm it."
  (let ((next control))
    (when (and (assq (plist-get control :kind) emacsvox-terminal--tmux-scroll-views)
               (or (memq key '(0 ?\C-\s ?\C-g))
                   (and (plist-get control :vi) (memq key '(?\s ?\e escape)))))
      (setq next (plist-put (copy-sequence control) :selecting (not (memq key '(?\C-g ?\e escape))))))
    next))

(defun emacsvox-terminal--tmux-scroll-marker (view row)
  "Locate the styled tmux scroll counter at the right edge of ROW in VIEW.
Return the document text, the scroll position and any match count."
  (when-let* ((line (nth row (plist-get view :rows)))
              ((= (string-width line) (car (plist-get view :size))))
              ((string-match
                (rx (optional (= 2 digit) ":" (= 2 digit) " ")
                    "[" (group (+ digit)) "/" (+ digit) "]"
                    (optional " (" (group (+ digit)) " result" (optional "s") ")") string-end) line))
              (left (match-beginning 0)) (counter (list (match-string 1 line) (match-string 2 line)))
              (offset (emacsvox-terminal--snapshot-row-start view row))
              ((cl-some (lambda (run)
                          (and (<= (car run) (+ offset left) (1- (cadr run)))
                               (emacsvox-terminal--highlight-signature (nth 2 run))))
                        (plist-get view :styles))))
    (cons (string-trim-right (substring line 0 left)) counter)))

(defun emacsvox-terminal--tmux-hidden-position-p (view outer prior request)
  "Keep the same scroll view if P hid its indicator in VIEW.
Require the window and pane in PRIOR to match OUTER.  Stop following on an exit
key in REQUEST, even if leaving copy mode makes no visible change."
  (let* ((key (plist-get request :key))
         (document (or (plist-get prior :document) prior))
         (field (plist-get prior :field)))
    (and (or (plist-get document :hidden)
             (and (eq key ?P) (assq (plist-get prior :kind) emacsvox-terminal--tmux-scroll-views)))
         (or field
             (not (or (memq key '(?q ?\C-c ?\C-k ?\C-w ?\M-w ?\r ?\n return ?D ?A))
                      (and (memq key '(?\e escape)) (not (plist-get document :vi))))))
         (equal (seq-take (car (plist-get prior :origin)) 3)
                (seq-take (car (emacsvox-terminal--window-locations view outer)) 3)))))

(defun emacsvox-terminal--tmux-document-line (kind text)
  "Describe TEXT from a document of KIND.  Omit paste buffer contents."
  (cond
   ((string-blank-p text) "Blank")
   ((eq kind 'bindings) (or (emacsvox-terminal--tmux-binding-line text) text))
   ((eq kind 'list-buffers)
    (if (string-match (rx string-start (group (+ (not (any ":"))))
                          ": " (group (+ digit)) " byte" (optional "s") ":") text)
        (let ((name (match-string 1 text)) (size (match-string 2 text)))
          (format "%s, %s %s" name size (if (equal size "1") "byte" "bytes")))
      "Buffer details unavailable"))
   (t (emacsvox-terminal--bounded-output (list text)))))

(defun emacsvox-terminal--tmux-scroll-view (view outer prior request)
  "Identify a tmux scroll VIEW reached from PRIOR or by REQUEST.
Use OUTER to verify the active pane.  The default help list is also recognisable
when speech resumes after the list was opened."
  (when-let* (((emacsvox-terminal--visible-cursor-p view))
              (rows (plist-get view :rows))
              (y (plist-get view :cursor-row))
              (top (if (plist-get view :layout) 0 (plist-get (emacsvox-terminal--application-area view) :top)))
              (marker (or (emacsvox-terminal--tmux-scroll-marker view top)
                          (and prior (emacsvox-terminal--tmux-hidden-position-p view outer prior request)
                               (list (nth top rows)))))
              (kind (or (car (assq (plist-get request :command) emacsvox-terminal--tmux-scroll-views))
                        (car (assq (plist-get prior :kind) emacsvox-terminal--tmux-scroll-views))
                        (plist-get prior :parent)
                        (and (emacsvox-terminal--tmux-binding-line (car marker))
                             (emacsvox-terminal--tmux-binding-line (or (nth (1+ top) rows) "")) 'bindings)))
              (title (alist-get kind emacsvox-terminal--tmux-scroll-views))
              (line (if (= y top) (car marker) (nth y rows)))
              (text (emacsvox-terminal--sanitize-output-row (string-trim-right line))))
    (let* ((key (and (or (not (plist-get prior :field)) (eq (plist-get prior :kind) 'repeat))
                     (plist-get request :key)))
           (document (or (plist-get prior :document) prior))
           (span (emacsvox-terminal--mux-copy-span view y text))
           (vi (or (plist-get document :vi)
                   (and (memq key '(?k ?j ?h ?l ?w ?W ?e ?E ?b ?B ?V ?o ?v))
                        (or (not (equal y (plist-get prior :line)))
                            (not (equal (plist-get view :cursor-column) (plist-get prior :column)))
                            (not (equal span (plist-get prior :span))))))))
      (list :kind kind :title title :line y :column (plist-get view :cursor-column)
            :position (cadr marker) :matches (nth 2 marker) :hidden (null (cdr marker)) :vi vi :span span
            :selecting (or (plist-get document :selecting)
                           (and span (or (eq key ?V)
                                         (and (eq key ?\s) (equal y (plist-get prior :line))
                                              (equal (cadr marker) (plist-get prior :position))))))
            :content (unless (eq kind 'list-buffers) text)
            :text (emacsvox-terminal--tmux-document-line kind text)))))

(defun emacsvox-terminal--tmux-search-match (pane marker query known)
  "Locate the distinct highlight for QUERY in PANE with scroll MARKER.
The field holds the cursor.  Compare the styles of visible occurrences
without assuming particular colours.  With only two matches, require
the KNOWN highlight from an earlier view of this search."
  (let* ((needle (downcase query))
         (hits (seq-filter
                (lambda (region)
                  (and (equal (downcase (plist-get region :text)) needle)
                       (or (> (plist-get region :row-start) 0)
                           (<= (plist-get region :end) (length (car marker))))))
                (emacsvox-terminal--highlight-regions pane)))
         (groups (seq-group-by (lambda (hit) (plist-get hit :signature)) hits))
         (single (seq-filter (lambda (group) (length= (cdr group) 1)) groups)))
    (when (and (<= (length hits) (string-to-number (nth 2 marker)))
               (<= (length groups) 2))
      (cond
       (known (cadr (assoc known single)))
       ((equal (nth 2 marker) "1") (car hits))
       ((and (length= groups 2) (length= single 1)) (cadar single))))))

(defun emacsvox-terminal--tmux-search-hit (raw control origin prior)
  "Find a confirmed match in RAW behind CONTROL from ORIGIN.
Use PRIOR only while the query is unchanged.  Keep the location
so moving between identical lines also counts."
  (when-let* ((location (car origin))
              (window (nth 1 location)) (bounds (nth 2 location))
              (query (plist-get control :field)) ((not (string-blank-p query)))
              ((member bounds (catch 'uncertain
                                (emacsvox-terminal--tmux-rectangles (plist-get raw :rows) window 0))))
              (pane (emacsvox-terminal--pane-screen raw (append (list 'tmux (car location)) bounds) 'document))
              (marker (emacsvox-terminal--tmux-scroll-marker pane 0))
              (count (nth 2 marker)))
    (if (equal count "0") '(:failed t)
      (let ((known (and (equal query (plist-get prior :field))
                        (plist-get (plist-get prior :search-hit) :signature))))
        (when-let* ((hit (emacsvox-terminal--tmux-search-match pane marker query known))
                    (row (plist-get hit :row-start))
                    (line (if (zerop row) (car marker) (nth row (plist-get pane :rows)))))
          (list :text (emacsvox-terminal--tmux-document-line 'copy (string-trim-right line))
                :position (list (cadr marker) row (plist-get hit :column-start))
                :signature (plist-get hit :signature)))))))

(defun emacsvox-terminal--tmux-copy-return (control field)
  "Describe the destination in CONTROL after the copy-mode FIELD closes."
  (let* ((document (plist-get field :document))
         (count (plist-get control :matches))
         (moved (seq-some (lambda (property)
                            (not (equal (plist-get document property) (plist-get control property))))
                          '(:line :column :position))))
    (pcase (plist-get field :kind)
      ((or 'jump-forward 'jump-backward 'jump-to-forward 'jump-to-backward)
       (if moved (list 'tmux-control (emacsvox-terminal--mux-copy-destination control 'character) 'item)
         '(tmux-request "Jump requested")))
      ((or 'search-up 'search-down)
       (cond ((equal count "0") '(tmux-control "No matches" warn-user))
             (count (list 'tmux-control
                          (concat count (if (equal count "1") " match. " " matches. ")
                                  (plist-get control :text)) 'item))
             (moved (list 'tmux-control (plist-get control :text) 'item))
             (t '(tmux-request "Search requested"))))
      (_ (list 'tmux-control (plist-get control :text) 'item)))))

(defun emacsvox-terminal--tmux-scroll-result (control prior key)
  "Present the confirmed change in CONTROL after KEY in PRIOR."
  (let* ((kind (plist-get control :kind)) (from (plist-get prior :kind))
         (field (eq kind (plist-get prior :parent)))
         (changed-row (or (not (equal (plist-get prior :line) (plist-get control :line)))
                          (not (equal (plist-get prior :position) (plist-get control :position)))
                          (not (equal (plist-get prior :text) (plist-get control :text)))))
         (moved (or changed-row (not (equal (plist-get prior :column) (plist-get control :column)))))
         (cue (and (not (eq key ?o)) (emacsvox-terminal--mux-copy-cue control prior))))
    (cond
     ((not (or (eq kind from) field))
      (let ((title (plist-get control :title)))
        (list 'tmux-control (if (eq kind 'messages) title (concat title ". " (plist-get control :text)))
              (if (eq kind 'bindings) 'help 'open-object))))
     ((and field (memq key '(?\C-g ?\e escape ?\C-c))) '(tmux-cancelled "Cancelled" close-object))
     ((and field (not (eq from 'repeat))) (emacsvox-terminal--tmux-copy-return control prior))
     ((and (eq key ?P) (not (eq (plist-get control :hidden) (plist-get prior :hidden))))
      (list 'tmux-control (if (plist-get control :hidden) "Position hidden" "Position shown") 'item))
     ((and cue (memq key '(0 ?\C-\s ?\s ?V)))
      (list 'tmux-control (if (eq key ?V) "Line selected" "Selection started") cue))
     ((and (memq key '(?\C-g ?\e escape)) (plist-get prior :selecting)
           (plist-get prior :span) (not (plist-get control :span)))
      '(tmux-control "Selection cleared" deselect-object))
     ;; Clearing a selection can move the cursor off the right margin.
     ((memq key '(0 ?\C-\s ?\C-g ?\C-w ?\M-w ?\C-k ?R ?v ?X ?r)) nil)
     ((and moved (or changed-row (plist-get control :content)))
      (let ((unit (cond ((eq key ?\M-f) 'after-word)
                        ((memq key '(?\M-b ?w ?b ?e)) 'word)
                        ((memq key '(?W ?B ?E)) 'space-word)
                        ((or changed-row (memq key '(?n ?N ?* ?#))) 'line)
                        (t 'character))))
        (list 'tmux-control (emacsvox-terminal--mux-copy-destination control unit)
              (or cue (and (memq key '(prior next ?\M-v ?\C-v ?\C-u ?\C-d)) 'scroll))))))))

(defun emacsvox-terminal--tmux-copy-origin (prior)
  "Keep the document location in PRIOR while a field overlays it."
  (or (plist-get prior :document)
      (and (assq (plist-get prior :kind) emacsvox-terminal--tmux-scroll-views)
           (list :line (plist-get prior :line) :column (plist-get prior :column)
                 :position (plist-get prior :position) :hidden (plist-get prior :hidden)
                 :selecting (plist-get prior :selecting) :span (plist-get prior :span)
                 :vi (plist-get prior :vi)))))

(provide 'emacsvox-terminal-tmux-copy)
;;; emacsvox-terminal-tmux-copy.el ends here
