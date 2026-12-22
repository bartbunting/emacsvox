;;; emacsvox-terminal-tmux-chooser.el --- Read tmux choosers and menus  -*- lexical-binding: t; -*-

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

;; Identify a highlighted row or menu item and follow its selection.
;; Check the resulting display before describing a window operation.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-tmux-windows)
(eval-when-compile (require 'cl-lib))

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

(defun emacsvox-terminal--tmux-menu-action (menu key)
  "Identify the default action of KEY in MENU, including Return."
  (when (memq (plist-get menu :kind) '(pane-menu window-menu))
    (if (memq key '(?\r ?\n return))
        (pcase (plist-get menu :item)
          ((or "Mark" "Unmark") 'mark) ("Kill" 'kill) ("Respawn" 'respawn)
          ((or "Horizontal Split" "Vertical Split") 'split) ("Zoom" 'zoom))
      (pcase key
        (?m 'mark) (?R 'respawn) (?X 'kill) (?z 'zoom) ((or ?h ?v) 'split)))))

(defun emacsvox-terminal--tmux-list-return (prior key origin view outer)
  "Report KEY leaving chooser PRIOR for VIEW inside OUTER from ORIGIN."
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

(provide 'emacsvox-terminal-tmux-chooser)
;;; emacsvox-terminal-tmux-chooser.el ends here
