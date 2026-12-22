;;; emacsvox-terminal-tmux.el --- Follow tmux controls  -*- lexical-binding: t; -*-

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

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-focus)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--tmux-bindings
  '((?x confirm "Pane confirmation") (?& confirm "Window confirmation")
    (?: command "tmux command") (?, rename-window "Rename window")
    (?$ rename-session "Rename session") (?' index "Window index")
    (?. move-window "Move window") (?f find-window "Find window") (?/ key "Key help")
    (?w windows "Windows") (?s sessions "Sessions") (?D clients "Clients")
    (?= buffers "Paste buffers") (?C options "Options")
    (?< window-menu "Window menu") (?> pane-menu "Pane menu")
    (?\[ copy "Copy mode") (prior copy "Copy mode")
    (?? bindings "Key bindings") (?# list-buffers "Buffer list") (?~ messages "Messages")
    (?q numbers "Pane numbers") (?t clock "Clock") (?i info "Window information")
    (?m mark "Toggle pane mark") (?M mark "Clear pane mark")
    (?z zoom "Zoom toggle") (?E layout "Even spacing") (?\s layout "Next layout")
    (?\M-1 layout "Even horizontal layout") (?\M-2 layout "Even vertical layout")
    (?\M-3 layout "Main horizontal layout") (?\M-4 layout "Main vertical layout")
    (?\M-5 layout "Tiled layout") (?\M-6 layout "Mirrored main horizontal layout")
    (?\M-7 layout "Mirrored main vertical layout")
    (?{ swap "Swap with previous pane") (?} swap "Swap with next pane")
    (?\C-o rotate "Rotate panes") (?\M-o rotate "Reverse rotation")
    (?\" split "Horizontal split") (?% split "Vertical split") (?! break "Separate window")
    (?o cycle "Next pane") (?\; pane "Last pane")
    (up pane "Pane above") (down pane "Pane below")
    (left pane "Pane to the left") (right pane "Pane to the right")
    (C-up resize "Resize up") (C-down resize "Resize down")
    (C-left resize "Resize left") (C-right resize "Resize right")
    (M-up resize "Resize up five rows") (M-down resize "Resize down five rows")
    (M-left resize "Resize left five columns") (M-right resize "Resize right five columns")
    (S-up pan "Pan up") (S-down pan "Pan down") (S-left pan "Pan left") (S-right pan "Pan right")
    (?c create "New window") (?n window "Next window") (?p window "Previous window")
    (?\M-n window "Next window with alerts") (?\M-p window "Previous window with alerts")
    (?l window "Last window") (?\( session "Previous session") (?\) session "Next session")
    (?L session "Last session") (?d detach "Detach") (?\C-z suspend "Suspend")
    (?- delete-buffer "Delete buffer") (?\] paste "Paste")
    (?r refresh "Refresh") (delete reset-pan "Reset panning")
    (?\C-b send-prefix "Send prefix"))
  "Default tmux prefix bindings other than digits.
Each entry gives a delivered event, an interaction and an optional
request label.  A binding alone never proves a change took place.")

(defun emacsvox-terminal--tmux-binding (event)
  "Find the default binding for one input EVENT following C-b."
  (if (and (integerp event) (<= ?0 event ?9))
      (list event 'window (format "Window %c" event))
    (assq (if (eq event 'deletechar) 'delete event) emacsvox-terminal--tmux-bindings)))

(defun emacsvox-terminal--tmux-prepare (request screen outer _now)
  "Keep the notice and any prior pane mark for REQUEST in SCREEN and OUTER."
  (list :notice (and (plist-get screen :tmux-notice) t)
        :mark (when (eq (plist-get request :command) 'mark)
                (emacsvox-terminal--tmux-mark (emacsvox-terminal--mux-inside
                               (or outer screen) (plist-get request :parents))))))

(defun emacsvox-terminal--tmux-closing-p (prior)
  "Whether PRIOR may be closing a pane under the active control."
  (or (equal (plist-get prior :target) "pane") (eq (plist-get prior :kind) 'pane-menu)))

(defun emacsvox-terminal--tmux-inner-notice (before current request prior)
  "Read an inner notice in CURRENT since BEFORE, preserving REQUEST or PRIOR."
  (when-let* ((notice (emacsvox-terminal--tmux-window-notice before current)))
    (list :tool 'tmux :kind 'notice :notice notice :text (nth 2 notice)
          :window (nth 1 notice) :row (car notice)
          :origin (or (plist-get request :origin) (plist-get prior :origin)))))

(defun emacsvox-terminal--tmux-mark (raw)
  "Return the mark flag of the current window in RAW or nil if unknown."
  (when-let* ((line (emacsvox-terminal--area-status-row raw (emacsvox-terminal--application-area raw)))
              (field (emacsvox-terminal--tmux-current-field line)))
    (if (string-match-p (rx string-start "*" (* (any "!#~Z-")) "M") (substring line (nth 3 field)))
        'marked 'clear)))

(defun emacsvox-terminal--tmux-confirmation (text)
  "Describe a complete tmux confirmation in TEXT, including the answer keys."
  (when (string-match (rx string-start "kill-" (group (or "pane" "window"))
                          " " (group (+ anything)) "? (y/n)" string-end) text)
    (let ((target (match-string 1 text))
          (name (emacsvox-terminal--sanitize-metadata-value (match-string 2 text))))
      (when (and name (or (equal target "window")
                          (string-match-p (rx string-start (+ digit) string-end) name)))
        (list :kind 'confirm :target target
              :text (format "Kill %s %s? Lowercase y for yes, n for no." target name))))))

(defconst emacsvox-terminal--tmux-scroll-views
  '((bindings . "Key bindings") (copy . "Copy mode")
    (messages . "Messages") (list-buffers . "Paste buffers"))
  "tmux views with a scroll indicator in the first row of the active pane.")

(defconst emacsvox-terminal--tmux-fields
  '((command ":" "tmux command")
    (rename-window "(rename-window) " "Rename window")
    (rename-session "(rename-session) " "Rename session")
    (index "index " "Window index")
    (move-window "(move-window) " "Move window")
    (find-window "(find-window) " "Find window")
    (key "key " "Key help, press a key")
    (search "(search) " "Search")
    (filter "(filter) " "Filter")
    (order "(order) " "Sort order")
    (search-down "(search down) " "Search down")
    (search-up "(search up) " "Search up")
    (goto "(goto line) " "Go to line")
    (repeat "(repeat) " "Repeat")
    (jump-forward "(jump forward) " "Jump forward, press a character")
    (jump-backward "(jump backward) " "Jump backward, press a character")
    (jump-to-forward "(jump to forward) " "Jump to next character")
    (jump-to-backward "(jump to backward) " "Jump to previous character"))
  "Visible prompts and their spoken headings on the tmux status line.")

(defun emacsvox-terminal--tmux-chooser-field (line prior)
  "Match a dynamic prompt in LINE to the chooser in PRIOR."
  (pcase (or (plist-get prior :parent) (plist-get prior :kind))
    ('options
     (when (string-match (rx string-start "(" (group (+ (any alnum "_@-"))) ") ") line)
       (let ((name (match-string 1 line)) (prefix (match-string 0 line)))
         (when (or (string-prefix-p (concat name ":") (plist-get prior :text))
                   (equal (concat "Edit " name) (plist-get prior :heading)))
           (list 'option-edit prefix (concat "Edit " name))))))
    ((or 'windows 'sessions)
     (cond
      ((string-prefix-p "(current) " line) '(current "(current) " "Command for current item"))
      ((string-match (rx string-start "(" (group (+ digit)) " tagged) ") line)
       (let ((n (match-string 1 line)))
         (list 'tagged (match-string 0 line)
               (concat "Command for " n " tagged " (if (equal n "1") "item" "items")))))))))

(defun emacsvox-terminal--tmux-field (line column prior request)
  "Read the field before and after COLUMN in LINE for PRIOR and REQUEST.
Short labels need the corresponding key or an existing field.  A
copy-mode search retains the view to return to when it closes."
  (when-let* ((spec (or (emacsvox-terminal--tmux-chooser-field line prior)
                        (seq-find (lambda (item) (string-prefix-p (cadr item) line))
                                  emacsvox-terminal--tmux-fields)))
              (kind (car spec)) (prefix (cadr spec)) (title (nth 2 spec))
              (index (emacsvox-terminal--column-index line column))
              ((<= (length prefix) index))
              ((or (eq kind (plist-get request :command)) (eq kind (plist-get prior :kind))
                   (and prior (string-prefix-p "(" prefix)))))
    (let* ((end (max index (length (string-trim-right line))))
           (field (emacsvox-terminal--sanitize-output-row (substring line (length prefix) end)))
           (parent (or (plist-get prior :parent) (plist-get prior :kind))))
      (list :kind kind :heading title :field field :point (- index (length prefix))
            :parent (unless (eq kind parent) parent)
            :document (or (plist-get prior :document)
                          (and (assq (plist-get prior :kind) emacsvox-terminal--tmux-scroll-views)
                               (list :line (plist-get prior :line) :column (plist-get prior :column)
                                     :position (plist-get prior :position)
                                     :hidden (plist-get prior :hidden) :selecting (plist-get prior :selecting)
                                     :span (plist-get prior :span) :vi (plist-get prior :vi))))
            :text (if (string-empty-p field) title (concat title ", " field))))))

(defun emacsvox-terminal--tmux-list-question (text prior)
  "Read a complete question in TEXT from the chooser in PRIOR."
  (let ((parent (or (plist-get prior :parent) (plist-get prior :kind))))
    (when (pcase parent
            ((or 'sessions 'windows)
             (string-match-p (rx string-start "Kill " (or (seq (+ digit) " tagged")
                                                           (seq (or "pane" "window" "session")
                                                                " " (+ nonl))) "?" string-end) text))
            ('options
             (string-match-p (rx string-start (or (seq "Reset " (+ nonl) " to default")
                                                  (seq (or "Unset " "Unbind ") (+ nonl)))
                                 "?" string-end) text))
            ('clients (string-match-p (rx string-start "Detach client " (+ nonl) "?" string-end) text)))
      (list :kind 'confirm :parent parent
            :text (concat text " Lowercase y for yes, n for no.")))))

(defun emacsvox-terminal--tmux-status-control (screen row prior request)
  "Find a prompt replacing ROW of SCREEN in response to PRIOR or REQUEST."
  (when-let* (((eq row (plist-get screen :cursor-row)))
              ((emacsvox-terminal--visible-cursor-p screen))
              (line (emacsvox-terminal--tmux-status-line screen row))
              (text (string-trim-right line)))
    (or (emacsvox-terminal--tmux-confirmation text)
        (emacsvox-terminal--tmux-list-question text prior)
        (emacsvox-terminal--tmux-field line (plist-get screen :cursor-column) prior request))))

(defun emacsvox-terminal--tmux-pane-count (location)
  "Count visible panes in a complete unzoomed tmux LOCATION."
  (when (and (eq (caar location) 'tmux) (not (eq (nth 3 location) 'zoomed)))
    (cond ((nth 5 location) (length (nth 5 location)))
          ((equal (nth 3 location) '(0 . 0)) 1))))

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

(defun emacsvox-terminal--tmux-control-action (control key)
  "Describe a delivered KEY in CONTROL, including a possible empty selection.
An empty selection can leave the display unchanged.  Only a subsequent
change in the highlight can confirm it."
  (let ((next control))
    (when (and (assq (plist-get control :kind) emacsvox-terminal--tmux-scroll-views)
               (or (memq key '(0 ?\C-\s ?\C-g))
                   (and (plist-get control :vi) (memq key '(?\s ?\e escape)))))
      (setq next (plist-put (copy-sequence control) :selecting (not (memq key '(?\C-g ?\e escape))))))
    (list :next next :label (or (and (emacsvox-terminal--tmux-incremental-search-p control)
                                     (pcase key (?\C-r "Search up") (?\C-s "Search down")))
                                (emacsvox-terminal--tmux-copy-label control key)
                                (emacsvox-terminal--tmux-list-label (plist-get control :kind) key)))))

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

(defconst emacsvox-terminal--tmux-lists
  '((windows . "Windows") (sessions . "Sessions") (clients . "Clients")
    (options . "Options") (buffers . "Paste buffers")
    (window-menu . "Window menu") (pane-menu . "Pane menu"))
  "tmux lists that put a hidden cursor on the highlighted item.")

(defconst emacsvox-terminal--tmux-list-motions
  '(up down prior next home end ?\C-p ?\C-n ?j ?k ?\t tab)
  "Chooser and menu motions that can stay on the current item.")

(defun emacsvox-terminal--tmux-list-label (kind key)
  "Name a KEY in the tmux list of KIND if its effect can be invisible."
  (when (assq kind emacsvox-terminal--tmux-lists)
    (cond
     ((memq key emacsvox-terminal--tmux-list-motions) "Move in list")
     ((memq kind '(window-menu pane-menu)) nil)
     ((eq key ?t) "Tag toggle") ((eq key ?T) "Clear tags") ((eq key ?\C-t) "Tag all")
     ((eq key ?v) "Preview toggle") ((eq key ?n) "Repeat search") ((eq key ?N) "Reverse search")
     ((and (eq key ?O) (not (eq kind 'options))) "Sort field change")
     ((and (eq key ?r) (not (eq kind 'options))) "Reverse sort")
     ((and (eq kind 'buffers) (memq key '(?d ?D))) "Delete buffer")
     ((memq kind '(sessions windows))
      (pcase key
        (?m "Mark pane") (?M "Clear pane mark")
        ((or ?< ?>) "Scroll previews")
        ((or 'S-up 'S-down) "Swap windows")
        ((or ?+ ?\M-+ 'right) "Expand") ((or ?- ?\M-- 'left) "Collapse"))))))

(defun emacsvox-terminal--tmux-highlighted-item (screen menu)
  "Read the highlighted item at the hidden cursor in SCREEN.
For a popup MENU cut at both borders, excluding the pane outside it."
  (when-let* (((eq (plist-get screen :cursor-type) :invisible))
              (y (plist-get screen :cursor-row))
              (line (nth y (plist-get screen :rows)))
              (x (emacsvox-terminal--column-index line (plist-get screen :cursor-column)))
              (start (emacsvox-terminal--snapshot-row-start screen y))
              (run (cl-find-if (lambda (r) (and (<= (car r) (+ start x) (1- (cadr r)))
                                                (emacsvox-terminal--highlight-signature (nth 2 r))))
                               (plist-get screen :styles)))
              (a (if menu (1- (- (car run) start)) 0))
              (b (if menu (- (cadr run) start) (length line)))
              ((or (and (not menu) (zerop x))
                   (and menu (<= 0 a) (< b (length line))
                        (= (aref line a) ?│) (= (aref line b) ?│))))
              ((not (emacsvox-terminal--snapshot-range-concealed-p screen (+ start a) (+ start b)))))
    (emacsvox-terminal--sanitize-output-row (string-trim (substring line (if menu (1+ a) a) b)))))

(defun emacsvox-terminal--tmux-menu-item (kind line)
  "Name the label and key of a popup item on LINE for KIND.
The standard Kill and Respawn entries run without a second prompt."
  (when (string-match (rx string-start (group (+ nonl)) (+ blank)
                          "(" (group (+ (not (any ")")))) ")" string-end) line)
    (let* ((label (string-trim-right (match-string 1 line)))
           (key (emacsvox-terminal--mux-key-name (match-string 2 line)))
           (warning (member label '("Kill" "Respawn")))
           (target (if (eq kind 'pane-menu) " pane" " window")))
      (list :text (concat label (when warning target) ", " key (when warning ". No confirmation"))
            :item label :warning (and warning t)))))

(defun emacsvox-terminal--tmux-marked-item-p (item)
  "Check for the mark flag among the window or pane flags on ITEM."
  (string-match-p (rx (any "*-") (* (any "!#~Z-")) "M" (* (any "!#~Z-")) string-end) item))

(defun emacsvox-terminal--tmux-tree-item (kind item)
  "Name a window, pane, session or option ITEM in a chooser of KIND."
  (let* ((branch (string-match (rx string-start (* (any "│ ")) (any "└├") "─> " (* blank)) item))
         (label (if branch (substring item (match-end 0)) item))
         (state (cond ((string-prefix-p "+ " label) "collapsed")
                      ((string-prefix-p "- " label) "expanded")))
         (name (if state (substring label 2) label))
         (tagged (when (string-match (rx string-start (+ (not (any ":"))) (group "*") ": ") name)
                   (setq name (replace-match "" t t name 1))
                   "tagged")))
    (cond
     ((eq kind 'options) (string-join (delq nil (list name state tagged)) ", "))
     ((and (not branch) (string-match (rx string-start (group (+ nonl)) ": " (group (+ digit))
                                          " windows" (optional " (attached)") string-end) name))
      (let ((session (match-string 1 name)) (n (match-string 2 name)))
        (string-join (delq nil (list (concat "Session " session)
                                     (concat n (if (equal n "1") " window" " windows"))
                                     (when (string-suffix-p " (attached)" name) "attached") state tagged)) ", ")))
     ((and branch (string-match (rx string-start (group (+ digit)) ": " (group (+ nonl)) string-end) name))
      (let* ((number (match-string 1 name)) (title (match-string 2 name))
             (flags (rx (any "*-") (* (any "!#~MZ-")) string-end))
           (active (and (not state) (string-match-p (rx "*" (* (any "!#~MZ-")) string-end) title)))
             (marked (emacsvox-terminal--tmux-marked-item-p title)))
        (string-join (delq nil (list (concat (if state "Window " "Pane ") number)
                                     (replace-regexp-in-string flags "" title)
                                     (if active "active" state) (when marked "marked") tagged)) ", "))))))

(defun emacsvox-terminal--tmux-chooser-item (kind line)
  "Describe one numbered chooser LINE of KIND without the preview."
  (when (string-match (rx string-start "(" (+ (not (any ")"))) ")" (+ blank) (group (+ nonl))) line)
    (let ((item (match-string 1 line)))
      (pcase kind
        ('buffers
         ;; The summary after the time may include escaped newlines.
         ;; Never use it as a spoken sample of the buffer.
         (when (string-match (rx ": " (= 2 digit) ":" (= 2 digit) ":") item)
           (let* ((label (substring item 0 (match-beginning 0)))
                  (tag (string-suffix-p "*" label))
                  (name (string-remove-suffix "*" label)))
             (list :name name :text (concat "Buffer " name (when tag ", tagged"))))))
        ('clients
         (when (string-match (rx string-start (group (+ nonl)) ": " (= 2 digit) ":" (= 2 digit)
                                 ": session " (group (+ nonl))) item)
           (let ((client (match-string 1 item)) (session (match-string 2 item)))
             (list :text (concat "Client " (string-remove-suffix "*" client) ", session " session
                                 (when (string-suffix-p "*" client) ", tagged"))))))
        (_ (when-let* ((text (emacsvox-terminal--tmux-tree-item kind item)))
             (list :text text :marked (and (memq kind '(windows sessions))
                                           (emacsvox-terminal--tmux-marked-item-p item) t))))))))

(defun emacsvox-terminal--tmux-list-details (raw kind)
  "Collect visible tag positions and the preview frame in RAW for KIND.
Stop at the first frame.  Its contents can resemble tagged items or
even another chooser.  Keep no unselected names or paste summaries."
  (let ((rows (plist-get raw :rows)) (y (plist-get raw :cursor-row))
        tags preview order)
    (cl-loop for line in rows for i from 0 until preview do
             (cond
              ((and (> i y) (string-prefix-p "┌ " line) (string-suffix-p "┐" line))
               (setq preview i)
               (when (and (not (eq kind 'options))
                          (string-match (rx " (sort: " (group (or "name" "size" "creation" "activity" "index" "time")
                                                              (optional ", reversed"))
                                            ")" (* (any " ─")) "┐" string-end) line))
                 (setq order (match-string 1 line))))
              ((string-match-p (rx string-start "(" (+ (not (any ")"))) ")" (+ blank)
                                   (+ (not (any ":"))) "*: ") line)
               (push i tags))))
    (list :tags tags :preview preview :sort order)))

(defun emacsvox-terminal--tmux-list-cover-p (raw menu)
  "Whether RAW still resembles a requested chooser or popup MENU.
A preview can set the zoom flag and a popup can hide a divider.
Neither proves that a particular item is selected."
  (let ((rows (plist-get raw :rows)))
    (if menu
        (seq-some (lambda (line)
                    (string-match-p
                     (rx "│" (+ blank) (+ (not (any "│"))) " (" (+ (not (any ")│"))) ")" (+ blank) "│")
                     line))
                  rows)
      (when-let* ((area (emacsvox-terminal--application-area raw))
                  (first (nth (plist-get area :top) rows)))
        (or (string-match-p (rx string-start "(" (+ alnum) ")" (+ blank) (not blank)) first)
            ;; The temporary zoom can arrive before the first item.
            (and (string-blank-p first) (emacsvox-terminal--tmux-zoomed-p raw area)))))))

(defun emacsvox-terminal--tmux-list (raw prior request)
  "Recognise a list item or a pending cover in RAW for REQUEST or PRIOR."
  (when-let* ((kind (or (plist-get request :command) (plist-get prior :candidate)
                         (plist-get prior :parent) (plist-get prior :kind)))
              (title (alist-get kind emacsvox-terminal--tmux-lists)))
    (let* ((menu (memq kind '(window-menu pane-menu)))
           (line (emacsvox-terminal--tmux-highlighted-item raw menu)))
      (if-let* ((line) (item (if menu (emacsvox-terminal--tmux-menu-item kind line)
                               (emacsvox-terminal--tmux-chooser-item kind line))))
          (append (list :kind kind :title title :line (plist-get raw :cursor-row)) item
                  (if menu (list :mark (emacsvox-terminal--tmux-mark raw))
                    (emacsvox-terminal--tmux-list-details raw kind)))
        ;; A restored application can itself start with a numbered row.
        (when (and (not (memq (plist-get request :key) '(?q ?\e escape ?\C-c ?\C-g)))
                   (emacsvox-terminal--tmux-list-cover-p raw menu))
          (list :kind 'pending-list :candidate kind :text (concat title " requested")))))))

(defun emacsvox-terminal--tmux-preview-line (raw control)
  "Read one visible preview line when RAW identifies CONTROL's buffer by name."
  (when-let* ((name (plist-get control :name))
              (prefix (concat "┌ " name " (sort: "))
              (heading (plist-get control :preview))
              ((string-prefix-p prefix (nth heading (plist-get raw :rows))))
              (line (emacsvox-terminal--tmux-status-line raw (1+ heading)))
              ((string-prefix-p "│ " line)) ((string-suffix-p " │" line))
              (text (string-trim-right (substring line 2 -2))))
    (if (string-blank-p text) "Blank" (emacsvox-terminal--bounded-output (list text)))))

(defun emacsvox-terminal--tmux-tag-result (control prior key)
  "Report a visible tag change from PRIOR to CONTROL following KEY.
A single toggle may advance the highlight.  Totals describe only the
visible part of the list, since a tree can hide tagged descendants."
  (let* ((old (plist-get prior :tags)) (new (plist-get control :tags))
         (source (plist-get prior :line)) (text (plist-get control :text)))
    (cond
     ((and (eq key ?t) (xor (memq source old) (memq source new)))
      (let ((tag (memq source new)))
        (list 'tmux-control
              (concat (if tag "Tagged" "Untagged")
                      (unless (equal source (plist-get control :line)) (concat ". " text)))
              (if tag 'mark-object 'deselect-object))))
     ((and (eq key ?T) old (not new)) '(tmux-control "Visible tags cleared" deselect-object))
     ((and (eq key ?\C-t) new (not (equal old new)))
      (list 'tmux-control (format "%d visible %s" (length new) (if (cdr new) "tags" "tag")) 'mark-object)))))

(defun emacsvox-terminal--tmux-list-result (control prior key outer)
  "Announce entry or movement from PRIOR to CONTROL after KEY in OUTER."
  (let* ((kind (plist-get control :kind))
         (entry (not (eq kind (plist-get prior :kind))))
         (text (plist-get control :text))
         (changed (or (not (equal text (plist-get prior :text)))
                      (not (equal (plist-get prior :line) (plist-get control :line)))))
         (frame (plist-get control :preview)) (before (plist-get prior :preview))
         (order (plist-get control :sort))
         (label (emacsvox-terminal--tmux-list-label kind key))
         (preview (and (not entry) (eq kind 'buffers)
                       (or (memq key emacsvox-terminal--tmux-list-motions) (memq key '(?n ?N)))
                       (not (equal (plist-get control :name) (plist-get prior :name)))
                       (emacsvox-terminal--tmux-preview-line outer control))))
    (cond
     (entry (list 'tmux-control (concat (plist-get control :title) ". " text)
                  (if (plist-get control :warning) 'warn-user 'open-object)))
     ((emacsvox-terminal--tmux-tag-result control prior key))
     ((and (eq key ?m) (plist-get control :marked) (not (plist-get prior :marked)))
      (list 'tmux-control text 'mark-object))
     ((and (eq key ?M) (plist-get prior :marked) (not (plist-get control :marked))
           (equal (plist-get prior :line) (plist-get control :line)))
      '(tmux-control "Pane mark cleared" deselect-object))
     ((and (eq key ?v) (not (equal before frame)))
      (list 'tmux-control
            (cond ((not frame) "Preview hidden") ((not before) "Preview shown")
                  ((< frame before) "Preview larger") (t "Preview smaller"))
            (cond ((not frame) 'close-object) ((not before) 'open-object) (t 'window-resize))))
     ((and (memq key '(?O ?r)) order (not (equal order (plist-get prior :sort))))
      (list 'tmux-control (concat "Sorted by " order) 'item))
     ((and label (not (memq key emacsvox-terminal--tmux-list-motions)) (not changed)) nil)
     ((and (eq kind 'buffers) (memq key '(?d ?D))) (list 'tmux-request (concat label " requested. " text)))
     (t (list 'tmux-control (concat text (when preview (concat ". " preview)))
              (if (plist-get control :warning) 'warn-user 'item))))))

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

(defun emacsvox-terminal--tmux-opening-hint (request)
  "Keep the expected display in the original window of REQUEST until its deadline.
A remote terminal can paint this after the request acknowledgement."
  (let* ((kind (plist-get request :command))
         (field (assq kind emacsvox-terminal--tmux-fields))
         (id (caar (plist-get request :origin))))
    (when (or field (assq kind emacsvox-terminal--tmux-lists)
              (assq kind emacsvox-terminal--tmux-scroll-views) (memq kind '(numbers clock)))
      (list :tool 'tmux :command kind :window id :deadline (plist-get request :deadline)
            :await-field (and field t)
            :parents (plist-get request :parents) :origin (plist-get request :origin)))))

(defun emacsvox-terminal--tmux-view (old before views request _now)
  "Propose a tmux control over the apparent pane in VIEWS following REQUEST.
OLD and BEFORE are the preceding active and full displays.  Only a
numbered tmux window can establish the position of its status row."
  (let* ((previous (or before old))
         (new (plist-get views :active))
         (outer (plist-get views :outer))
         (raw (or outer new))
         (prior (plist-get old :mux-control)))
    (if-let* ((new)
              (address (or (emacsvox-terminal--tmux-status-address previous raw)
                           ;; A resize can displace the bar just as help
                           ;; arrives.  The new frame can identify itself
                           ;; only while its numbered bar is still visible.
                           (emacsvox-terminal--tmux-status-address raw raw)))
              (id (plist-get address :window)) (row (plist-get address :row))
              ((or (not (plist-get request :window)) (equal id (plist-get request :window))))
              (control (or (emacsvox-terminal--tmux-status-control raw row prior request)
                           (and (equal id (plist-get (emacsvox-terminal--application-area raw) :window))
                                (or (emacsvox-terminal--tmux-overlay raw old before prior request)
                                    (emacsvox-terminal--tmux-list raw prior request)
                                    (emacsvox-terminal--tmux-scroll-view new outer prior request)))))
              (origin (or (plist-get request :origin) (plist-get prior :origin)
                          (emacsvox-terminal--window-locations old before)
                          (emacsvox-terminal--window-locations new raw))))
        (let ((panes (if prior (plist-get prior :panes)
                       (emacsvox-terminal--tmux-pane-count (car (emacsvox-terminal--window-locations old before t))))))
          ;; The field cursor can stay still while only the match moves.
          (when (emacsvox-terminal--tmux-incremental-search-p control)
            (setq control (plist-put control :search-hit
                                     (emacsvox-terminal--tmux-search-hit raw control origin prior))))
          (emacsvox-terminal--control-views
           raw (append control (list :tool 'tmux :row row :window id :origin origin :panes panes))
           (list :row row :window id :kind (plist-get control :kind))))
      views)))

(defun emacsvox-terminal--tmux-field-return (prior key origin view outer)
  "Read the visible result of KEY leaving PRIOR for VIEW in OUTER from ORIGIN."
  (let* ((after (emacsvox-terminal--window-locations view outer t))
         (location (car after))
         (id (car location))
         (title (nth 4 location))
         (field (plist-get prior :field))
         (kind (plist-get prior :kind))
         (change (emacsvox-terminal--window-change origin after 'select-object)))
    (when (eq (car id) 'tmux)
      (cond
       ((memq key '(?\C-g ?\e escape ?\C-c)) (list 'tmux-cancelled "Cancelled" 'close-object))
       (change)
       ((not (memq key '(?\r ?\n return))) nil)
       ((and (eq kind 'rename-session) (equal field (cadr id)))
        (list 'tmux-position (format "Session %s, window %s" field (caddr id)) 'select-object 'window))
       ((and (eq kind 'rename-window) (equal field title))
        (list 'tmux-position (format "Window %s, %s" (caddr id) title) 'select-object 'window))
       (t (list 'tmux-request (if (eq kind 'command) "tmux command sent"
                               (concat (plist-get prior :heading) " requested"))))))))

(defun emacsvox-terminal--tmux-pane-closed-p (prior origin location)
  "Return the pane count if LOCATION lost a pane since PRIOR at ORIGIN."
  (when-let* (((equal (caar origin) (car location)))
              (count (emacsvox-terminal--tmux-pane-count location))
              ((equal (plist-get prior :panes) (1+ count))))
    count))

(defun emacsvox-terminal--tmux-pane-closed (prior origin location icon)
  "Describe one pane disappearing since PRIOR at ORIGIN, with LOCATION and ICON."
  (when-let* ((count (emacsvox-terminal--tmux-pane-closed-p prior origin location)))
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

(defun emacsvox-terminal--tmux-menu-action (menu key)
  "Identify the default action of KEY in MENU, including Return."
  (when (memq (plist-get menu :kind) '(pane-menu window-menu))
    (if (memq key '(?\r ?\n return))
        (pcase (plist-get menu :item)
          ((or "Mark" "Unmark") 'mark) ("Kill" 'kill) ("Respawn" 'respawn)
          ((or "Horizontal Split" "Vertical Split") 'split) ("Zoom" 'zoom))
      (pcase key
        (?m 'mark) (?R 'respawn) (?X 'kill) (?z 'zoom) ((or ?h ?v) 'split)))))

(defun emacsvox-terminal--tmux-control-result (control prior key origin view outer)
  "Report CONTROL or the verified return from PRIOR after KEY.
Compare ORIGIN with the destination VIEW within OUTER before naming
the result of a destructive command."
  (cond
   ((eq (plist-get control :kind) 'confirm)
    (list 'tmux-question (plist-get control :text) 'ask-short-question))
   ((eq (plist-get control :kind) 'pending-list)
    (unless prior (list 'tmux-request (plist-get control :text))))
   ((plist-get control :unconfirmed) (list 'tmux-request (plist-get control :text)))
   ((memq (plist-get control :kind) '(numbers clock))
    (list 'tmux-control (plist-get control :text) (if (eq (plist-get control :kind) 'clock) 'time 'item)))
   ((eq (plist-get prior :kind) 'clock) (list 'tmux-control "Clock closed" 'close-object))
   ((eq (plist-get prior :kind) 'numbers)
    (emacsvox-terminal--tmux-number-result prior key origin view outer))
   ((plist-get control :field)
    (cond
     ((not (eq (plist-get control :kind) (plist-get prior :kind)))
      (list 'tmux-control (plist-get control :text) 'ask-question))
     ((and (memq key '(?\C-r ?\C-s)) (emacsvox-terminal--tmux-incremental-search-p prior))
      (let ((hit (plist-get control :search-hit)))
        (cond ((plist-get hit :failed) '(tmux-control "No matches" warn-user))
              ((and hit (not (equal hit (plist-get prior :search-hit))))
               (list 'tmux-control (plist-get hit :text) 'item)))))
     ((memq key '(up down ?\C-p ?\C-n ?\t tab))
      (list 'tmux-control (plist-get control :field) 'item))))
   ((assq (plist-get control :kind) emacsvox-terminal--tmux-scroll-views)
    (emacsvox-terminal--tmux-scroll-result control prior key))
   ((and control (eq (plist-get control :kind) (plist-get prior :parent)))
    (if (or (memq key '(?\C-g ?\e escape ?\C-c))
            (and (eq (plist-get prior :kind) 'confirm) (memq key '(?n ?N))))
        (list 'tmux-cancelled "Cancelled" (if (memq key '(?n ?N)) 'n-answer 'close-object))
      (list 'tmux-control (plist-get control :text) 'item)))
   ((assq (plist-get control :kind) emacsvox-terminal--tmux-lists)
    (emacsvox-terminal--tmux-list-result control prior key outer))
   ((assq (plist-get prior :kind) emacsvox-terminal--tmux-lists)
    (let* ((after (emacsvox-terminal--window-locations view outer t))
           (menu (emacsvox-terminal--tmux-menu-action prior key))
           (destination (car after))
           (change (emacsvox-terminal--window-change origin after (emacsvox-terminal--tmux-position-cue menu)))
           (session-change (not (equal (cadar destination) (cadr (caar origin))))))
      (cond
       ((and (memq (plist-get prior :kind) '(windows sessions))
             (eq (caar destination) 'tmux) (equal (cadar origin) (cadr destination))
             (or session-change (memq key '(?\r ?\n return)) (and (integerp key) (<= ?0 key ?9))))
        (emacsvox-terminal--tmux-destination
         destination (or session-change (eq (plist-get prior :kind) 'sessions))))
       ((and (eq (plist-get prior :kind) 'pane-menu) (eq menu 'kill)
             (emacsvox-terminal--tmux-pane-closed prior origin (car after) 'close-object)))
       (change)
       ((and after (eq menu 'mark))
        (or (emacsvox-terminal--tmux-command-result (list :command 'mark :mark (plist-get prior :mark))
                                                    origin view outer)
            '(tmux-request "Toggle pane mark requested")))
       ((and after (memq menu '(kill respawn)))
        (list 'tmux-request (concat (if (eq menu 'kill) "Kill" "Respawn")
                                    (if (eq (plist-get prior :kind) 'pane-menu) " pane" " window")
                                    " requested")))
       ((and after (memq key '(?q ?\e escape ?\C-g ?\C-c)))
        (list 'tmux-control (concat (plist-get prior :title) " closed") 'close-object))
       ((and after (eq (plist-get prior :kind) 'buffers)
             (or (memq key '(?\r ?\n return ?p ?P)) (and (integerp key) (<= ?0 key ?9))))
        (list 'tmux-request "Paste requested"))
       (after (list 'tmux-control (concat (plist-get prior :title) " closed") 'close-object)))))
   ((and (assq (plist-get prior :kind) emacsvox-terminal--tmux-scroll-views)
         (memq key '(?q ?\e escape ?\C-c)))
    (list 'tmux-control (concat (plist-get prior :title) " closed") 'close-object))
   ((plist-get prior :field) (emacsvox-terminal--tmux-field-return prior key origin view outer))
   ((eq (plist-get prior :kind) 'confirm)
    (let* ((after (emacsvox-terminal--window-locations view outer t))
           (location (car after))
           (icon (pcase key (?y 'y-answer) ((or ?n ?N) 'n-answer) (_ 'close-object)))
           (change (emacsvox-terminal--window-change origin after icon)))
      (cond
       ((not (eq (caar location) 'tmux)) nil)
       ((memq key '(?n ?N ?\e escape ?\C-g))
        (list 'tmux-cancelled "Cancelled" icon))
       ((and (eq key ?y) (equal (plist-get prior :target) "pane")
             (emacsvox-terminal--tmux-pane-closed prior origin location icon)))
       (change)
       (t (list 'tmux-control "Confirmation closed" icon)))))))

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

(defun emacsvox-terminal--tmux-leaving (screen request transitions)
  "Resolve REQUEST on SCREEN when TRANSITIONS confirm a shell return."
  (when (equal transitions '(nil))
    (emacsvox-terminal--tmux-exit screen request)))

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

(defun emacsvox-terminal--tmux-feedback (origin view outer unchanged request serial)
  "Describe the settled VIEW in OUTER relative to ORIGIN.
Prefer the rendered effect to an acknowledgement of REQUEST.  Only
an UNCHANGED screen can justify a single-pane reply.  SERIAL identifies
the display update that supplied the response."
  (let* ((control (plist-get view :mux-control))
         (prior (plist-get request :control))
         (key (plist-get request :key))
         (command (plist-get request :command))
         (notice (or (plist-get view :tmux-notice) (plist-get control :notice))))
    (or (and notice (not (equal (plist-get request :serial) serial))
             (list 'tmux-window-notice
                   (or (and (eq (nth 3 notice) 'help) (emacsvox-terminal--tmux-binding-line (nth 2 notice)))
                       (nth 2 notice))
                   (nth 3 notice)))
        (emacsvox-terminal--tmux-control-result control prior key origin view outer)
        (emacsvox-terminal--tmux-command-result request origin view outer)
        (emacsvox-terminal--window-feedback
         origin view outer (and unchanged (eq command 'cycle)) (emacsvox-terminal--tmux-position-cue command))
        (when (and (plist-get request :label)
                   (or prior unchanged (plist-get request :notice)
                       (memq command '(mark refresh paste delete-buffer pan rotate swap layout resize reset-pan)))
                   (equal (caar origin) (or (plist-get control :window)
                                            (caar (emacsvox-terminal--window-locations view outer)))))
          (list 'tmux-request (concat (plist-get request :label) " requested"))))))

(provide 'emacsvox-terminal-tmux)
;;; emacsvox-terminal-tmux.el ends here
