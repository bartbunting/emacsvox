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

(defconst emacsvox-terminal--gnu-screen-find-keys
  '((?f . "Find forward") (?F . "Find backward") (?t . "Until forward") (?T . "Until backward"))
  "Copy motions that silently wait for one target character.")

(defun emacsvox-terminal--gnu-screen-control-action (control key)
  "Describe a delivered KEY in CONTROL, including any wait for hardstatus.
The target of a silent find is one character, even if it is a command key."
  (let* ((copy (eq (plist-get control :kind) 'copy))
         (find (and copy (not (plist-get control :find)) (alist-get key emacsvox-terminal--gnu-screen-find-keys)))
         (wait (and copy (not (plist-get control :find))
                    (memq key '(?\s ?\r return ?q ?\C-g ?A ?Y ?W ?> ?a ?J ?v ?V))
                    (plist-get control :hold-until)))
         (next (if (or find (plist-get control :find))
                   (plist-put (copy-sequence control) :find find)
                 control)))
    (list :next next :wait-until wait :label (emacsvox-terminal--gnu-screen-control-label control key))))

(defconst emacsvox-terminal--gnu-screen-list-motions
  '(up down home end next prior ?j ?k ?\C-a ?\C-e ?\C-n ?\C-p ?\C-b ?\C-f ?\C-u ?\C-d ?n ?N)
  "Screen list keys that can leave the highlight on the same item.")

(defun emacsvox-terminal--gnu-screen-control-label (control event)
  "Return a request label if EVENT in CONTROL can have an invisible result."
  (pcase (plist-get control :kind)
    ((or 'displays 'windows)
     (cond
      ((memq event emacsvox-terminal--gnu-screen-list-motions) "Move in list")
      ((eq (plist-get control :kind) 'displays) (and (eq event ?\s) "Refresh"))
      ((and (integerp event) (<= ?0 event ?9)) "Window choice")
      (t (pcase event
           (?m "Window order toggle") (?g "Group nesting toggle") (?a "All windows")
           ((or ?\C-h 'backspace 127) "Parent group")
           ((or ?, ?.) "Window number swap")))))
    ('copy
     (cond
      ((plist-get control :find) "Find character")
      ((alist-get event emacsvox-terminal--gnu-screen-find-keys))
      ((memq event '(?\s ?\r return ?Y ?W ?A ?>)) "Copy selection")
      ((memq event '(?n ?N)) "Repeat search")
      ((memq event '(?\; ?,)) "Repeat find")
      ((memq event '(?o ?x)) "Other end")
      ((eq event ?c) "Left margin") ((eq event ?C) "Right margin")
      ((eq event ?\C-l) "Refresh")))
    (kind (when (memq event '(?\r return))
            (pcase kind
              ('command "Screen command") ('title "Title change") ('select "Window selection"))))))

(defun emacsvox-terminal--gnu-screen-highlight (screen row from to)
  "Check the visible character range FROM to TO of ROW in SCREEN."
  (when-let* ((start (emacsvox-terminal--snapshot-row-start screen row))
              ((< from to)))
    (and (emacsvox-terminal--inverse-range-p screen (+ start from) (+ start to))
         (not (emacsvox-terminal--snapshot-range-concealed-p screen (+ start from) (+ start to))))))

(defun emacsvox-terminal--gnu-screen-message (raw)
  "Extract the highlighted notice ending at the cursor on RAW.
A short message leaves two spaces and the tail of an older caption."
  (when-let* ((row (plist-get raw :cursor-row))
              ((= row (1- (cdr (plist-get raw :size)))))
              (line (nth row (plist-get raw :rows)))
              (index (emacsvox-terminal--column-index line (plist-get raw :cursor-column)))
              ((emacsvox-terminal--gnu-screen-highlight raw row 0 index))
              ((or (= index (length line))
                   (not (emacsvox-terminal--gnu-screen-highlight raw row index (1+ index))))))
    (string-trim-right (substring line 0 index))))

(defun emacsvox-terminal--gnu-screen-window-list (text requested)
  "Describe the active window in TEXT after a list or a REQUESTED number."
  (let ((entries (split-string text (rx (>= 2 blank)) t)) current name windows)
    (when (and entries
               (cl-every
                (lambda (item)
                  (when (string-match (rx string-start (group (+ digit)) (group (* (any "*$!@&LZ-")))
                                          blank (group (+ nonl)) string-end) item)
                    (let ((n (match-string 1 item)) (flags (match-string 2 item))
                          (title (match-string 3 item)))
                      (when (string-search "*" flags) (setq current n name title))
                      (push (concat n ", " title) windows))))
                entries)
               current)
      (if (and requested (not (equal requested current)))
          (list (concat "Window " requested " not selected. Current window " current ", " name) 'warn-user)
        (list (concat "Windows. " (string-join (nreverse windows) ". ") ". Current window " current) 'item)))))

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

(defconst emacsvox-terminal--gnu-screen-fields
  '((title "Set window's title to: " "Window title")
    (select "Switch to window: " "Switch to window")
    (command ":" "Screen command") (digraph "Enter digraph: " "Enter digraph")
    (windows "Search: " "Find window")
    (search-down "/" "Search forward") (search-up "?" "Search backward"))
  "Literal prompts in the last row of a region and their spoken headings.")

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

(defun emacsvox-terminal--gnu-screen-prompt (region command)
  "Recognise the prompt for COMMAND in the last application row of REGION."
  (when-let* ((y (plist-get region :cursor-row))
              ((= y (1- (cdr (plist-get region :size)))))
              (line (nth y (plist-get region :rows)))
              (index (emacsvox-terminal--column-index line (plist-get region :cursor-column)))
              (end (max index (length (string-trim-right line))))
              ((emacsvox-terminal--gnu-screen-highlight region y 0 end)))
    (let* ((text (substring line 0 end))
           (question (pcase (cons command text)
                       (`(kill . "Really kill this window [y/n]") "Kill this window? y for yes, n for no.")
                       (`(quit . "Really quit and kill all your windows [y/n]")
                        "Quit Screen and kill all windows? y for yes, n for no.")
                       (`(power . "D") "Power detach can log you out. Capital D to continue, n to cancel."))))
      (cond
       (question (list :kind 'confirm :target command :text question))
       ((and (eq command 'windows)
             (string-match (rx string-start "Really kill window " (group (+ digit)) " ("
                               (group (+ nonl)) ") [y/n]" string-end) text))
        (list :kind 'confirm :parent 'windows
              :text (format "Kill window %s, %s? y for yes, n for no."
                            (match-string 1 text) (match-string 2 text))))
       (t
        (when-let* ((kind (if (eq command 'copy)
                              (cond ((string-prefix-p "/" text) 'search-down)
                                    ((string-prefix-p "?" text) 'search-up))
                            command))
                    (spec (assq kind emacsvox-terminal--gnu-screen-fields))
                    (prefix (cadr spec)) (heading (nth 2 spec))
                    ((and (string-prefix-p prefix text) (<= (length prefix) index))))
          (let ((field (emacsvox-terminal--sanitize-output-row (substring text (length prefix)))))
            (list :kind (if (eq command 'windows) 'search kind)
                  :parent (and (memq command '(windows copy)) command)
                  :heading heading :field field :point (- index (length prefix))
                  :text (if (string-empty-p field) heading (concat heading ", " field))))))))))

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

(defun emacsvox-terminal--gnu-screen-describe (control)
  "Describe CONTROL for active review, including the bindings on a help page."
  (if-let* ((rows (plist-get control :rows)))
      (list :rows (if (eq (plist-get control :kind) 'help)
                      (cons "After control a" (mapcar #'emacsvox-terminal--gnu-screen-binding-row rows))
                    rows))
    (plist-get control :text)))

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

(defun emacsvox-terminal--gnu-screen-blank (raw location)
  "Follow a confirmed Screen LOCATION into a display of only empty regions.
Lone dashes never establish a new Screen session.  Require the old
geometry, a full inverse caption and an otherwise empty display in RAW."
  (let* ((window (nth 1 location)) (bottom (nth 2 window))
         (rows (plist-get raw :rows)) (line (nth bottom rows))
         (area (list :window '(screen nil) :top 0 :bottom bottom)))
    (when (and (zerop (car window)) (= (1+ bottom) (cdr (plist-get raw :size)))
               line (= (string-width line) (car (plist-get raw :size)))
               (string-match-p (rx string-start (+ (seq (* blank) "--")) (* blank) string-end) line)
               (emacsvox-terminal--gnu-screen-highlight raw bottom 0 (length line))
               (cl-every (lambda (s) (string-match-p (rx string-start (* (or blank "--")) string-end) s)) rows))
      (let* ((layer (emacsvox-terminal--pane-layer raw area))
             (bounds (if layer (and (consp layer) (cddr layer)) window)))
        (when bounds
          (list :kind 'blank :text "Empty region" :origin (list (list '(screen nil) window bounds))))))))

(defun emacsvox-terminal--gnu-screen-control (raw view before origin prior request now)
  "Identify a Screen control in RAW and VIEW relative to BEFORE and ORIGIN.
PRIOR and REQUEST identify the control and key.  NOW dates a held notice.
Only the caption message belongs to the whole display.  Inspect local
controls within the original active rectangle, even when the new view
temporarily hides its caption."
  (let* ((command (or (plist-get request :command) (plist-get prior :parent) (plist-get prior :target)
                      (plist-get prior :kind)))
         (location (car origin))
         (overlay (emacsvox-terminal--gnu-screen-message raw))
         (title (plist-get raw :title))
         (status (and (not overlay) request title (not (equal title (plist-get before :title)))
                      (emacsvox-terminal--gnu-screen-title-p title command)
                      (equal (seq-take location 3)
                             (seq-take (car (emacsvox-terminal--window-locations view raw)) 3))
                      title))
         (message (or overlay status))
         (copy (and message (eq command 'copy) (emacsvox-terminal--gnu-screen-copy-message message)))
         (notice (and message (not copy) (emacsvox-terminal--gnu-screen-notice message command request))))
    (cond
     ((or copy notice overlay)
      (append (or copy (list :kind 'notice :text (or (car notice) "Screen message") :icon (cadr notice)))
              (and (eq (plist-get copy :kind) 'copy) (plist-get prior :selecting) '(:selecting t))
              (when status (list :hold-until (+ now 1.10)))))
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

(defun emacsvox-terminal--gnu-screen-body-id (screen cursor)
  "Fingerprint the rows above SCREEN's bottom caption.
Screen can clear the search field by writing a row of spaces. Ignore
only final padding beyond the original application CURSOR."
  (when-let* ((last (1- (cdr (plist-get screen :size))))
              (caption (emacsvox-terminal--snapshot-row-start screen last))
              (end (1- caption)) (text (plist-get screen :text))
              ((and (integerp cursor) (<= 0 cursor end))))
    (while (and (> end cursor) (eq (aref text (1- end)) ?\s)) (cl-decf end))
    (secure-hash 'sha256 text 0 end)))

(defun emacsvox-terminal--gnu-screen-return-point (before origin)
  "Remember the cursor in BEFORE when its numbered region matches ORIGIN.
Keep no application or caption text while a control owns the display."
  (when-let* ((location (car origin))
              ((null (cdr origin)))
              ((emacsvox-terminal--identified-window-p (car location)))
              (window (nth 1 location))
              ((= (nth 2 window) (1- (cdr (plist-get before :size)))))
              ((equal origin (emacsvox-terminal--window-locations (emacsvox-terminal--active-screen before) before)))
              (body (emacsvox-terminal--gnu-screen-body-id before (plist-get before :cursor-offset))))
    (list :body body :cursor-row (plist-get before :cursor-row)
          :cursor-column (plist-get before :cursor-column)
          :cursor-offset (plist-get before :cursor-offset)
          :cursor-past-margin (plist-get before :cursor-past-margin))))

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

(defun emacsvox-terminal--gnu-screen-place (location)
  "Read the window and active region in LOCATION without application text."
  (pcase-let ((`((screen ,number) ,window ,bounds ,_ ,title . ,_) location))
    (string-join (delq nil (list (if number (concat "Window " number) "Empty region")
                                 title (unless (equal window bounds)
                                         (emacsvox-terminal--region-name window bounds 'screen)))) ", ")))

(defun emacsvox-terminal--gnu-screen-position (origin after command)
  "Describe a region or window change from ORIGIN to AFTER following COMMAND."
  (when (and (eq (caaar after) 'screen) (equal (cadar origin) (cadar after)))
    (let* ((location (car after)) (bounds (nth 2 location)) (window (nth 1 location))
           (previous (nth 2 (car origin))) (same (equal (caar origin) (car location)))
           (change (emacsvox-terminal--window-change origin after (if (eq command 'create) 'open-object 'select-object))))
      (cond
       ((and (eq command 'split) same (not (equal bounds previous))
             (<= (car previous) (car bounds)) (<= (cadr previous) (cadr bounds))
             (<= (nth 2 bounds) (nth 2 previous)) (<= (nth 3 bounds) (nth 3 previous)))
        (list 'screen-position (concat "Split, " (emacsvox-terminal--region-name window bounds 'screen)) 'open-object))
       ((and (memq command '(remove only)) (not (equal previous bounds))
             (or (eq command 'remove) (equal bounds window)))
        (list 'screen-position
              (concat (if (eq command 'only) "One region. " "Region removed. ")
                      (emacsvox-terminal--gnu-screen-place location)) 'close-object))
       (change)
       ((and (memq command '(focus remove only)) (equal previous window) (equal bounds window))
        '(screen-position "Only one region" warn-user))
       ((memq command '(title select))
        (list 'screen-position (emacsvox-terminal--gnu-screen-place location) 'select-object 'window))))))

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
       (cond ((and (plist-get control :failed) (not (plist-get prior :failed)))
              '(screen-control "Pattern not found" warn-user))
             ((or (not (eq from kind)) (not (eq (plist-get control :backward) (plist-get prior :backward))))
              (list 'screen-control (if-let* ((match (plist-get control :match)))
                                       (concat text ". " match) text) 'ask-question))
             ((plist-get control :match) (list 'screen-control (plist-get control :match) 'item))))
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

(defun emacsvox-terminal--gnu-screen-exit (screen request)
  "Identify the reply to REQUEST in SCREEN without reading shell arguments."
  (let* ((command (plist-get request :command))
         (kind (plist-get (plist-get request :control) :kind))
         (rows (plist-get screen :rows))
         (cursor (plist-get screen :cursor-row))
         (row (max 0 (if (string-prefix-p "[" (or (nth cursor rows) "")) cursor (1- cursor))))
         (line (string-trim-right (or (nth row rows) ""))))
    (cond
     ((eq command 'lock) '("Lock requested"))
     ((and (eq kind 'confirm) (equal line "[screen is terminating]"))
      '("Screen exited" y-answer))
     ((and (memq command '(detach suspend))
           (string-match-p (rx string-start "[detached" (optional " from " (+ nonl)) "]" string-end) line))
      '("Screen detached" close-object))
     ((eq command 'suspend)
      (while (and (> row 0) (< (- cursor row) 4)
                  (= (string-width (nth (1- row) rows)) (car (plist-get screen :size))))
        (setq line (concat (nth (cl-decf row) rows) line)))
      (if (string-match-p (rx string-start "[" (+ digit) "]" (optional (any "+-")) (+ blank)
                              (or "Stopped" "Suspended") (+ blank) "screen" (or blank string-end)) line)
          '("Screen suspended" close-object)
        '("Suspend requested")))
     ((eq command 'detach) '("Detach requested")))))

(provide 'emacsvox-terminal-gnu-screen)
;;; emacsvox-terminal-gnu-screen.el ends here
