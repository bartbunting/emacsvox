;;; emacsvox-terminal-gnu-screen.el --- Follow GNU Screen controls  -*- lexical-binding: t; -*-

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

;; Interpret only the redacted display of a recognised Screen window.
;; Interpret visible updates without sending input or querying a server.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-gnu-screen-display)
(require 'emacsvox-terminal-gnu-screen-pages)
(require 'emacsvox-terminal-gnu-screen-copy)
(require 'emacsvox-terminal-gnu-screen-windows)
(require 'emacsvox-terminal-gnu-screen-status)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--gnu-screen-bindings
  '(((?c ?\C-c) create "New window") ((?n ?\C-n ?\s 0) window "Next window")
    ((?p ?\C-p ?\C-h 127 backspace) window "Previous window") ((?\C-a) window "Other window")
    ((?-) blank "Empty region") ((?w ?\C-w) list "Window list") ((?N) number "Window number")
    ((?S) split "Horizontal split") ((?|) split "Vertical split")
    ((?\t tab) focus "Next region") ((backtab S-tab) focus "Previous region")
    ((?X) remove "Remove region") ((?Q) only "One region") ((?F) fit "Fit window")
    ((?A) title "Window title") ((?') select "Window selection") ((?:) command "Screen command")
    ((?\C-v) digraph "Digraph") ((?k ?K ?\C-k) kill "Window confirmation")
    ((?\\ ?\C-\\) quit "Quit confirmation") ((?D) power "Power detach confirmation")
    ((?d ?\C-d) detach "Detach") ((?z ?\C-z) suspend "Suspend") ((?x ?\C-x) lock "Lock")
    ((?\") windows "Window list") ((?*) displays "Display list")
    ((??) help "Screen help") ((?,) license "Screen licence")
    ((?\[ 27 escape) copy "Copy mode") ((?\] ?\C-\]) paste "Paste")
    ((?{ ?}) history "History copy") ((?<) read "Read exchange file")
    ((?>) write "Write exchange file") ((?=) remove-file "Remove exchange file")
    ((?h) hardcopy "Hardcopy") ((?.) termcap "Termcap dump") ((?H) log "Log toggle")
    ((?l ?\C-l) redisplay "Redisplay") ((?C) clear "Clear") ((?Z) reset "Reset")
    ((?b ?\C-b) break "Break") ((?B) power-break "Power break") ((?a) send-prefix "Send control a")
    ((?q ?\C-q) xon "Resume output") ((?s ?\C-s) xoff "Pause output")
    ((?r ?\C-r) wrap "Wrap toggle") ((?f ?\C-f) flow "Flow control")
    ((?\C-g) bell "Bell toggle") ((?W) width "Width change")
    ((?M) monitor "Activity monitor toggle") ((?_) silence "Silence monitor toggle")
    ((?t ?\C-t) time "Time") ((?v) version "Version") ((?i) info "Window information")
    ((?m ?\r return) last "Last message"))
  "GNU Screen prefix keys, actions and request labels.
Include both original and distribution bindings.  Neither spelling
of a destructive command authorises a question or confirms success.")

(defun emacsvox-terminal--gnu-screen-binding (event)
  "Describe the delivered EVENT after the default Screen prefix."
  (if (and (integerp event) (<= ?0 event ?9))
      (list event 'window (format "Window %c" event))
    (seq-find (lambda (entry) (memq event (car entry))) emacsvox-terminal--gnu-screen-bindings)))

(defun emacsvox-terminal--gnu-screen-control-action (control key)
  "Describe KEY in CONTROL and any wait for the result."
  (if (eq (plist-get control :kind) 'copy)
      (emacsvox-terminal--gnu-screen-copy-action control key)
    (list :next control :wait-until nil
          :label (pcase (plist-get control :kind)
                   ((or 'displays 'windows) (emacsvox-terminal--gnu-screen-page-label control key))
                   (kind (emacsvox-terminal--gnu-screen-field-label kind key))))))

(defun emacsvox-terminal--gnu-screen-prepare (request screen _outer now)
  "Keep the time to wait for REQUEST in SCREEN, measured from NOW."
  (list :wait-until (emacsvox-terminal--gnu-screen-wait-until
                     screen (plist-get request :command) (plist-get request :key) now)))

(defun emacsvox-terminal--gnu-screen-review-placement (control)
  "Keep CONTROL at its current width and align the first row of a help page."
  (list :same-window t
        :row (when-let* (((memq (plist-get control :kind) '(help license)))
                         (bounds (nth 2 (car (plist-get control :origin)))))
               (+ (car bounds)
                  (cl-loop for parent in (plist-get control :parents) sum (car (nth 2 parent)))))))

(defun emacsvox-terminal--gnu-screen-opening-hint (request)
  "Keep the original deadline for a delayed Screen reply to REQUEST.
Retain no field contents and never repeat an acknowledgement."
  (when-let* ((command (plist-get request :command)) ((plist-get request :label)))
    (list :tool 'screen :command command :origin (plist-get request :origin)
          ;; The window list only has a field after starting a search.
          :await-field (and (not (eq command 'windows))
                            (assq command emacsvox-terminal--gnu-screen-fields) t)
          :parents (plist-get request :parents)
          :deadline (plist-get request :deadline))))

(defun emacsvox-terminal--gnu-screen-describe (control)
  "Describe CONTROL for active review, including the bindings on a help page."
  (if-let* ((rows (plist-get control :rows)))
      (list :rows (if (eq (plist-get control :kind) 'help)
                      (cons "After control a" (mapcar #'emacsvox-terminal--gnu-screen-binding-row rows))
                    rows))
    (plist-get control :text)))

(defun emacsvox-terminal--gnu-screen-control (raw view before origin prior request now)
  "Identify a Screen control in RAW and VIEW relative to BEFORE and ORIGIN.
PRIOR and REQUEST identify the control and key.  NOW dates a held notice.
Only the caption message belongs to the whole display.  Inspect local
controls within the original active rectangle, even when the new view
temporarily hides its caption."
  (let* ((command (or (plist-get request :command) (plist-get prior :parent) (plist-get prior :target)
                      (plist-get prior :kind)))
         (location (car origin)))
    (cond
     ((emacsvox-terminal--gnu-screen-status raw view before location command prior request now))
     ((and (or (memq command '(blank remove only)) (equal (car location) '(screen nil)))
           (emacsvox-terminal--gnu-screen-blank raw location)))
     (t
      (when-let* ((region (emacsvox-terminal--pane-screen
                           raw (append (list 'screen (car location)) (nth 2 location)))))
        (or (and (eq command 'copy)
                 (or (eq (plist-get prior :kind) 'isearch)
                     (and (eq (plist-get prior :kind) 'copy) (memq (plist-get request :key) '(?\C-r ?\C-s))))
                 (emacsvox-terminal--gnu-screen-isearch region prior (plist-get request :key)))
            (and (or (not (eq command 'copy))
                     (eq (plist-get prior :parent) 'copy)
                     (and (eq (plist-get prior :kind) 'copy) (memq (plist-get request :key) '(?/ ??))))
                 (emacsvox-terminal--gnu-screen-prompt region command))
            (emacsvox-terminal--gnu-screen-page region command prior)
            (emacsvox-terminal--gnu-screen-choice region command)
            (and (eq command 'copy)
                 (or (eq (plist-get prior :kind) 'copy) (eq (plist-get prior :parent) 'copy))
                 (equal (seq-take location 3)
                        (seq-take (car (emacsvox-terminal--window-locations view raw)) 3))
                 (emacsvox-terminal--gnu-screen-copy-row region prior request))))))))

(defun emacsvox-terminal--gnu-screen-resume (prior before new outer)
  "Recover the application behind PRIOR's notice when NEW and OUTER confirm it.
BEFORE still contains the visible rows above that notice.  Use them
only when they match the application at the original cursor."
  (when-let* ((point (plist-get prior :return-point))
              (outer (or outer new))
              ((equal (plist-get before :generation) (plist-get outer :generation)))
              ((equal (plist-get before :size) (plist-get outer :size)))
              ((equal (emacsvox-terminal--mux-path prior) (emacsvox-terminal--window-locations new outer)))
              (local (emacsvox-terminal--mux-inside before (plist-get prior :parents)))
              ((equal (plist-get point :body)
                      (emacsvox-terminal--gnu-screen-body-id local (plist-get point :cursor-offset))))
              (location (car (plist-get prior :origin)))
              (view (copy-sequence local)))
    (dolist (key '(:cursor-row :cursor-column :cursor-offset :cursor-past-margin))
      (setq view (plist-put view key (plist-get point key))))
    ;; A split always needs the original cut, even if the notice
    ;; covered a different region's caption.
    (setq view (plist-put view :mux-control nil)
          view (if (equal (nth 1 location) (nth 2 location))
                   (plist-put view :covered-caption (car location))
                 (emacsvox-terminal--pane-screen view (append (list 'screen (car location)) (nth 2 location)))))
    (when (and view (equal (plist-get view :size) (plist-get new :size)))
      (plist-put view :layout (plist-get new :layout)))))

(defun emacsvox-terminal--gnu-screen-view (old before views request now)
  "Find Screen controls in VIEWS at NOW, checking dimensions against BEFORE.
OLD can retain the original position across a notice and REQUEST
identifies a delivered key."
  (let* ((prior (or (plist-get old :mux-control) (plist-get request :control)))
         (new (plist-get views :active))
         (raw (or (plist-get views :outer) new)))
    (if-let* ((new) ((plist-get raw :alternate-screen))
              ((eq (plist-get raw :alternate-screen) (plist-get before :alternate-screen)))
              ((equal (plist-get raw :generation) (plist-get before :generation)))
              ((equal (plist-get raw :size) (plist-get before :size)))
              ((emacsvox-terminal--visible-cursor-p raw))
              (origin (or (plist-get request :origin) (plist-get prior :origin)))
              ((eq (caaar origin) 'screen))
              (control (emacsvox-terminal--gnu-screen-control raw new before origin prior request now)))
        (if (and (eq (plist-get control :kind) 'notice) (plist-get control :hold-until))
            ;; A title message leaves the application and caption usable.
            (emacsvox-terminal--with-view-property views :screen-notice control)
          (emacsvox-terminal--control-views
           raw (append control (list :tool 'screen :origin origin
                                     :return-point (if prior (plist-get prior :return-point)
                                                     (emacsvox-terminal--gnu-screen-return-point before origin))))
           (list :tool 'screen :kind (plist-get control :kind)
                 :origin (or (plist-get control :origin) origin))))
      views)))

(defun emacsvox-terminal--gnu-screen-feedback (origin view outer unchanged request serial)
  "Describe a settled Screen response to REQUEST from ORIGIN.
Use VIEW and OUTER for the new position.  On an UNCHANGED display,
keep the request distinct from an observed effect.  SERIAL identifies
the display update that supplied the response."
  (let* ((control (or (plist-get view :mux-control) (plist-get view :screen-notice)))
         (kind (plist-get control :kind))
         (prior (plist-get request :control))
         (from (plist-get prior :kind))
         (key (plist-get request :key))
         (command (plist-get request :command))
         (after (cond ((eq kind 'blank) (plist-get control :origin))
                      ((not control) (emacsvox-terminal--window-locations view outer t))))
         (text (plist-get control :text)))
    (or
     (cond
      ((and (eq kind 'notice) request (plist-get control :icon)
            (not (equal (plist-get request :serial) serial)))
       (list 'screen-control (emacsvox-terminal--sanitize-metadata-value text) (plist-get control :icon)))
      ((and (eq kind 'blank) (eq command 'blank)) (list 'screen-position text 'select-object))
      ((and (eq kind 'copy) request)
       (emacsvox-terminal--gnu-screen-copy-result
        control prior key (equal (plist-get request :serial) serial)))
      ((and (eq kind 'isearch) request)
       (emacsvox-terminal--gnu-screen-isearch-result control prior))
      ((and (eq kind 'confirm) (not (eq from kind)) request) (list 'screen-question text 'ask-question))
      ((and (plist-get control :field) (not (eq from kind)) request) (list 'screen-control text 'ask-question))
      ((and (memq from '(help license displays)) after)
       (list 'screen-control (concat (plist-get prior :title) " closed") 'close-object))
      ((and (eq from 'windows) after (memq key '(?\s ?\r return)))
       (list 'screen-position (emacsvox-terminal--gnu-screen-place (car after)) 'select-object 'window))
      ((and from after (memq key '(?\C-g ?\e escape ?\C-c))) '(screen-cancelled "Cancelled" close-object))
      ((and (eq from 'confirm) after)
       (if (memq key '(?y ?Y ?D))
           '(screen-control "Confirmation closed" y-answer)
         '(screen-cancelled "Cancelled" n-answer)))
      ((and (eq from 'digraph) after) '(screen-control "Digraph closed" close-object)))
     (and request (emacsvox-terminal--gnu-screen-page-result control prior key))
     (emacsvox-terminal--gnu-screen-position origin after (or command (and (memq key '(?\r return)) from)))
     (when (and (plist-get request :label) (or unchanged control (equal (caar origin) (caar after))))
       (list 'screen-request (concat (plist-get request :label) " requested"))))))

(defun emacsvox-terminal--gnu-screen-leaving (screen request transitions)
  "Resolve REQUEST on SCREEN when TRANSITIONS show a return or a lock."
  (when (or (equal transitions '(nil))
            (and (equal transitions '(nil t)) (eq (plist-get request :command) 'lock)))
    (emacsvox-terminal--gnu-screen-exit screen request)))

(provide 'emacsvox-terminal-gnu-screen)
;;; emacsvox-terminal-gnu-screen.el ends here
