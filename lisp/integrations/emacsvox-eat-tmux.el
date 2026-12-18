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
(declare-function ems-canonicalize-key-description "emacsvox-advice-help" (desc))

(defconst emacsvox-eat--tmux-bindings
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
    (?c window "New window") (?n window "Next window") (?p window "Previous window")
    (?\M-n window "Next window with alerts") (?\M-p window "Previous window with alerts")
    (?l window "Last window") (?\( session "Previous session") (?\) session "Next session")
    (?L session "Last session") (?d detach "Detach") (?\C-z suspend "Suspend")
    (?- delete-buffer "Delete buffer") (?\] paste "Paste")
    (?r refresh "Refresh") (delete reset-pan "Reset panning")
    (?\C-b send-prefix))
  "Default tmux prefix bindings other than digits.
Each entry gives a delivered event, an interaction and an optional
request label.  A binding alone never proves a change took place.")

(defun emacsvox-eat--tmux-binding (event)
  "Find the default binding for one EAT input EVENT following C-b."
  (if (and (integerp event) (<= ?0 event ?9))
      (list event 'window (format "Window %c" event))
    (assq (if (eq event 'deletechar) 'delete event) emacsvox-eat--tmux-bindings)))

(defun emacsvox-eat--tmux-current-request ()
  "Return this terminal's most recent action while it can still explain a redraw."
  (when (and emacsvox-eat--tmux-request
             (<= (float-time) (plist-get emacsvox-eat--tmux-request :deadline)))
    emacsvox-eat--tmux-request))

(defun emacsvox-eat--tmux-mark (raw)
  "Return the mark flag of the current window in RAW or nil if unknown."
  (when-let* ((line (emacsvox-eat--area-status-row raw (emacsvox-eat--application-area raw)))
              (field (emacsvox-eat--tmux-current-field line)))
    (if (string-match-p (rx string-start "*" (* (any "!#~Z-")) "M") (substring line (nth 3 field)))
        'marked 'clear)))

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

(defconst emacsvox-eat--tmux-fields
  '((command ":" "tmux command")
    (rename-window "(rename-window) " "Rename window")
    (rename-session "(rename-session) " "Rename session")
    (index "index " "Window index")
    (move-window "(move-window) " "Move window")
    (find-window "(find-window) " "Find window")
    (key "key " "Key help, press a key")
    (search-down "(search down) " "Search down")
    (search-up "(search up) " "Search up")
    (goto "(goto line) " "Go to line")
    (jump-forward "(jump forward) " "Jump forward, press a character")
    (jump-backward "(jump backward) " "Jump backward, press a character")
    (jump-to-forward "(jump to forward) " "Jump to next character")
    (jump-to-backward "(jump to backward) " "Jump to previous character"))
  "Visible prompts and their spoken headings on the tmux status line.")

(defun emacsvox-eat--tmux-field (line column prior request)
  "Read the field before and after COLUMN in LINE for PRIOR and REQUEST.
Short labels need the corresponding key or an existing field.  A
copy-mode search retains the view to return to when it closes."
  (when-let* ((spec (seq-find (lambda (item) (string-prefix-p (cadr item) line))
                              emacsvox-eat--tmux-fields))
              (kind (car spec)) (prefix (cadr spec)) (title (nth 2 spec))
              (index (emacsvox-eat--column-index line column))
              ((<= (length prefix) index))
              ((or (eq kind (plist-get request :command)) (eq kind (plist-get prior :kind))
                   (and prior (string-prefix-p "(" prefix)))))
    (let* ((end (max index (length (string-trim-right line))))
           (field (emacsvox-eat--sanitize-output-row (substring line (length prefix) end)))
           (parent (or (plist-get prior :parent) (plist-get prior :kind))))
      (list :kind kind :heading title :field field :point (- index (length prefix))
            :parent (unless (eq kind parent) parent)
            :text (if (string-empty-p field) title (concat title ", " field))))))

(defun emacsvox-eat--tmux-status-control (screen row prior request)
  "Find a prompt replacing ROW of SCREEN in response to PRIOR or REQUEST."
  (when-let* (((eq row (plist-get screen :cursor-row)))
              ((not (eq (plist-get screen :cursor-type) :invisible)))
              (line (emacsvox-eat--tmux-status-line screen row)))
    (or (emacsvox-eat--tmux-confirmation (string-trim-right line))
        (emacsvox-eat--tmux-field line (plist-get screen :cursor-column) prior request))))

(defun emacsvox-eat--tmux-pane-count (location)
  "Count visible panes in a complete unzoomed tmux LOCATION."
  (when (and (eq (caar location) 'tmux) (not (eq (nth 3 location) 'zoomed)))
    (cond ((nth 5 location) (length (nth 5 location)))
          ((equal (nth 3 location) '(0 . 0)) 1))))

(defun emacsvox-eat--tmux-key-name (key)
  "Name a printed tmux KEY with the ordinary Emacsvox key reader."
  (cond ((fboundp 'ems-canonicalize-key-description) (ems-canonicalize-key-description key))
        ((length= key 1) (string-trim (tts-char-to-speech (aref key 0))))
        (t key)))

(defun emacsvox-eat--tmux-binding-line (text)
  "Read one binding from tmux help TEXT, including punctuation keys."
  (let (case-fold-search)
    (when (string-match (rx string-start "C-b " (group (+ (not blank))) (+ blank)
                            (group (+ nonl)) string-end) text)
      (let ((key (match-string 1 text)) (description (match-string 2 text)))
        (concat "control b " (emacsvox-eat--tmux-key-name key) ", " description)))))

(defconst emacsvox-eat--tmux-scroll-views
  '((bindings . "Key bindings") (copy . "Copy mode")
    (messages . "Messages") (list-buffers . "Paste buffers"))
  "tmux views with a scroll indicator in the first row of the active pane.")

(defun emacsvox-eat--tmux-scroll-marker (view row)
  "Locate the styled tmux scroll counter at the right edge of ROW in VIEW.
Return the document text before the counter and the scroll position."
  (when-let* ((line (nth row (plist-get view :rows)))
              ((= (string-width line) (car (plist-get view :size))))
              ((string-match
                (rx (optional (= 2 digit) ":" (= 2 digit) " ")
                    "[" (group (+ digit)) "/" (+ digit) "]"
                    (optional " (" (+ digit) " result" (optional "s") ")") string-end) line))
              (left (match-beginning 0)) (position (match-string 1 line))
              (offset (emacsvox-eat--snapshot-row-start view row))
              ((cl-some (lambda (run)
                          (and (<= (car run) (+ offset left) (1- (cadr run)))
                               (emacsvox-eat--highlight-signature (nth 2 run))))
                        (plist-get view :styles))))
    (cons (string-trim-right (substring line 0 left)) position)))

(defun emacsvox-eat--tmux-scroll-view (view prior request)
  "Identify a tmux scroll VIEW reached from PRIOR or by REQUEST.
Use the active pane only.  The default help list is also recognisable
when speech resumes after the list was opened."
  (when-let* (((not (eq (plist-get view :cursor-type) :invisible)))
              (rows (plist-get view :rows))
              (y (plist-get view :cursor-row))
              (top (if (plist-get view :layout) 0 (plist-get (emacsvox-eat--application-area view) :top)))
              (marker (emacsvox-eat--tmux-scroll-marker view top))
              (kind (or (car (assq (plist-get request :command) emacsvox-eat--tmux-scroll-views))
                        (car (assq (plist-get prior :kind) emacsvox-eat--tmux-scroll-views))
                        (plist-get prior :parent)
                        (and (emacsvox-eat--tmux-binding-line (car marker))
                             (emacsvox-eat--tmux-binding-line (or (nth (1+ top) rows) "")) 'bindings)))
              (title (alist-get kind emacsvox-eat--tmux-scroll-views))
              (line (if (= y top) (car marker) (nth y rows)))
              (text (emacsvox-eat--sanitize-output-row (string-trim-right line))))
    (list :kind kind :title title :line y :column (plist-get view :cursor-column)
          :position (cdr marker) :content text
          :text (cond ((string-blank-p text) "Blank")
                      ((eq kind 'bindings) (or (emacsvox-eat--tmux-binding-line text) text))
                      ((and (eq kind 'list-buffers)
                            (string-match (rx string-start (group (+ (not (any ":"))))
                                              ": " (group (+ digit)) " byte" (optional "s") ":") text))
                       (format "%s, %s bytes" (match-string 1 text) (match-string 2 text)))
                      (t (emacsvox-eat--bounded-output (list text)))))))

(defun emacsvox-eat--tmux-scroll-result (control prior key)
  "Present only the new row or character of CONTROL after KEY in PRIOR."
  (let* ((kind (plist-get control :kind))
         (text (plist-get control :text))
         (title (plist-get control :title)))
    (cond
     ((not (eq kind (plist-get prior :kind)))
      (list 'tmux-control (if (eq kind 'messages) title (concat title ". " text))
            (if (eq kind 'bindings) 'help 'open-object)))
     ((or (not (equal (plist-get prior :line) (plist-get control :line)))
          (not (equal (plist-get prior :position) (plist-get control :position)))
          (not (equal (plist-get prior :text) text)))
      (list 'tmux-control text (and (memq key '(prior next)) 'scroll)))
     ((not (equal (plist-get prior :column) (plist-get control :column)))
      (let* ((line (plist-get control :content))
             (index (emacsvox-eat--column-index line (plist-get control :column))))
        (list 'tmux-control (if (and index (< index (length line))) (aref line index) "End of line")))))))

(defun emacsvox-eat--tmux-view (old before new)
  "Give a tmux control precedence over the apparent pane in NEW.
OLD and BEFORE are the preceding active and full displays.  Only a
numbered tmux window can establish the position of its status row."
  (let* ((previous (or before old))
         (raw (or emacsvox-eat--outer-screen new))
         (prior (plist-get old :tmux-control))
         (request (emacsvox-eat--tmux-current-request)))
    (if-let* ((new)
              (address (or (emacsvox-eat--tmux-status-address previous raw)
                           ;; A resize can displace the bar just as help
                           ;; arrives.  The new frame can identify itself
                           ;; only while its numbered bar is still visible.
                           (emacsvox-eat--tmux-status-address raw raw)))
              (id (plist-get address :window)) (row (plist-get address :row))
              (control (or (emacsvox-eat--tmux-status-control raw row prior request)
                           (and (equal id (plist-get (emacsvox-eat--application-area raw) :window))
                                (emacsvox-eat--tmux-scroll-view new prior request))))
              (origin (or (plist-get prior :origin) (emacsvox-eat--window-locations old before)
                          (emacsvox-eat--window-locations new raw))))
        (let ((panes (if prior (plist-get prior :panes)
                       (emacsvox-eat--tmux-pane-count (car (emacsvox-eat--window-locations old before t))))))
          (setq emacsvox-eat--outer-screen
                (plist-put raw :tmux-control (list :row row :window id :kind (plist-get control :kind))))
          (plist-put (emacsvox-eat--unresolved-view raw 'multiplexer) :tmux-control
                     (append control (list :row row :window id :origin origin :panes panes))))
      new)))

(defun emacsvox-eat--tmux-field-return (prior key origin view outer)
  "Read the visible result of KEY leaving PRIOR for VIEW in OUTER from ORIGIN."
  (let* ((after (emacsvox-eat--window-locations view outer t))
         (location (car after))
         (id (car location))
         (title (nth 4 location))
         (field (plist-get prior :field))
         (kind (plist-get prior :kind))
         (change (emacsvox-eat--window-change origin after)))
    (when (eq (car id) 'tmux)
      (cond
       ((memq key '(?\C-g ?\e escape ?\C-c)) (list 'tmux-cancelled "Cancelled" 'close-object))
       (change (list (car change) (cdr change) 'select-object))
       ((not (memq key '(?\r ?\n return))) nil)
       ((and (eq kind 'rename-session) (equal field (cadr id)))
        (list 'tmux-position (format "Session %s, window %s" field (caddr id)) 'select-object))
       ((and (eq kind 'rename-window) (equal field title))
        (list 'tmux-position (format "Window %s, %s" (caddr id) title) 'select-object))
       (t (list 'tmux-request (if (eq kind 'command) "tmux command sent"
                               (concat (plist-get prior :heading) " requested"))))))))

(defun emacsvox-eat--tmux-control-result (control prior key origin view outer)
  "Report CONTROL or the verified return from PRIOR after KEY.
Compare ORIGIN with the destination VIEW within OUTER before naming
the result of a destructive command."
  (cond
   ((eq (plist-get control :kind) 'confirm)
    (list 'tmux-question (plist-get control :text) 'ask-short-question))
   ((plist-get control :field)
    (cond
     ((not (eq (plist-get control :kind) (plist-get prior :kind)))
      (list 'tmux-control (plist-get control :text) 'ask-question))
     ((memq key '(up down ?\C-p ?\C-n ?\t tab))
      (list 'tmux-control (plist-get control :field) 'item))))
   ((and control (eq (plist-get control :kind) (plist-get prior :parent)))
    (if (memq key '(?\C-g ?\e escape ?\C-c))
        (list 'tmux-cancelled "Cancelled" 'close-object)
      (list 'tmux-control (plist-get control :text) 'item)))
   ((assq (plist-get control :kind) emacsvox-eat--tmux-scroll-views)
    (emacsvox-eat--tmux-scroll-result control prior key))
   ((and (assq (plist-get prior :kind) emacsvox-eat--tmux-scroll-views)
         (memq key '(?q ?\e escape ?\C-c)))
    (list 'tmux-control (concat (plist-get prior :title) " closed") 'close-object))
   ((plist-get prior :field) (emacsvox-eat--tmux-field-return prior key origin view outer))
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

(defun emacsvox-eat--tmux-dimensions (location)
  "Describe the size and position of the active pane at LOCATION."
  (pcase-let* ((`(,_ ,window ,bounds . ,_) location)
               (`(,y ,x ,bottom ,right) bounds)
               (region (emacsvox-eat--region-name window bounds 'tmux))
               (rows (- bottom y)) (columns (- right x)))
    (format "%s, %d %s, %d %s" (concat (upcase (substring region 0 1)) (substring region 1))
            rows (if (= rows 1) "row" "rows") columns (if (= columns 1) "column" "columns"))))

(defun emacsvox-eat--tmux-command-result (request origin view outer)
  "Name a verified effect of REQUEST since ORIGIN in VIEW within OUTER."
  (let ((command (plist-get request :command)))
    (when-let* (((memq command '(mark resize layout swap rotate session)))
                (location (car (emacsvox-eat--window-locations view outer t)))
                ((eq (caar location) 'tmux))
                ((equal (cadar origin) (cadr location))))
      (cond
       ((not (equal (caar origin) (car location)))
        (when (eq command 'session)
          (list 'tmux-position
                (string-join (delq nil (list (concat "Session " (cadr (car location)))
                                             (concat "window " (caddar location)) (nth 4 location))) ", ")
                'select-object)))
       ((eq command 'mark)
        (let ((before (plist-get request :mark))
              (after (emacsvox-eat--tmux-mark (or outer view))))
          (when (and before after (not (eq before after)))
            (if (eq after 'marked)
                (list 'tmux-control "Pane marked" 'mark-object)
              (list 'tmux-control "Pane mark cleared" 'deselect-object)))))
       ((and (memq command '(resize layout swap rotate))
             (not (equal (nth 2 (car origin)) (nth 2 location))))
        (list 'tmux-position
              (concat (when (eq command 'layout) "Layout changed. ")
                      (emacsvox-eat--tmux-dimensions location))
              (if (memq command '(resize layout)) 'window-resize 'select-object)))))))

(defun emacsvox-eat--tmux-feedback (origin view outer unchanged request)
  "Describe the settled VIEW in OUTER relative to ORIGIN.
Prefer the rendered effect to an acknowledgement of REQUEST.  Only
an UNCHANGED screen can justify a single-pane reply."
  (let* ((control (plist-get view :tmux-control))
         (prior (plist-get request :control))
         (key (plist-get request :key))
         (command (plist-get request :command))
         (notice (plist-get view :tmux-notice)))
    (or (and notice (list 'tmux-window-notice
                          (or (and (eq (nth 3 notice) 'help) (emacsvox-eat--tmux-binding-line (nth 2 notice)))
                              (nth 2 notice))
                          (nth 3 notice)))
        (emacsvox-eat--tmux-control-result control prior key origin view outer)
        (emacsvox-eat--tmux-command-result request origin view outer)
        (when-let* ((change (emacsvox-eat--window-feedback
                             origin view outer (and unchanged (eq command 'cycle)))))
          (list (car change) (cdr change)
                (when (eq (car change) 'tmux-position)
                  (if (eq command 'split) 'open-object 'select-object))))
        (when (and command (not (eq command 'cycle))
                   (or unchanged (plist-get request :notice)
                       (memq command '(mark refresh paste delete-buffer pan rotate swap layout resize reset-pan)))
                   (equal (caar origin) (caar (emacsvox-eat--window-locations view outer))))
          (list 'tmux-request (concat (plist-get request :label) " requested"))))))

(provide 'emacsvox-eat-tmux)
;;; emacsvox-eat-tmux.el ends here
