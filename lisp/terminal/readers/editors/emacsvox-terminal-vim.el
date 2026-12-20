;;; emacsvox-terminal-vim.el --- Interpret Vim commands and display changes  -*- lexical-binding: t; -*-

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

;; Interpret delivered keys against a redacted terminal snapshot.
;; The editor may run on another host or inside a terminal multiplexer.

;;; Code:

(require 'emacsvox-terminal-vim-display)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--vim-keys nil
  "Delivered keys awaiting visible evidence, oldest first.")
(defvar-local emacsvox-terminal--vim-origin nil
  "Screen as it looked before the oldest pending key.")
(defvar-local emacsvox-terminal--vim-deadline 0.0)
(defvar-local emacsvox-terminal--vim-quiet-announced nil
  "Whether a request has been announced while awaiting the editor's reply.")
(defvar-local emacsvox-terminal--vim-normal-evidence nil
  "Whether an observed Normal action permits feedback for a silent replay.")
(defvar-local emacsvox-terminal--vim-awaiting-match nil
  "Non-nil after a search announces its ruler while the match row is missing.")
(defvar-local emacsvox-terminal--vim-quitting nil
  "Non-nil while a delivered quit awaits evidence of a return to the shell.")
(defvar-local emacsvox-terminal--vim-shell-command-until nil
  "Deadline for an observed :! command to leave Vim's alternate screen.")
(defvar-local emacsvox-terminal--vim-anchor nil
  "File or screen coordinates at the observed start of a Visual selection.")
(defvar-local emacsvox-terminal--vim-last-selection nil
  "Mode and endpoints of the last observed Visual selection, for gv.")
(defvar-local emacsvox-terminal--vim-tabs nil
  "Last identified tab and its visible neighbours on a plain Vim tab line.")
(defvar-local emacsvox-terminal--vim-keywords nil
  "Observed iskeyword entries and their character table for this Vim buffer.")
(defvar-local emacsvox-terminal--vim-keyword-query-until nil
  "Deadline for the displayed value of a submitted local iskeyword query.")
(defvar-local emacsvox-terminal--vim-last-boundary nil
  "Last confirmed file boundary and the screen where Vim reached it.")

(defun emacsvox-terminal--vim-clear-input ()
  "Discard keys and their original screen."
  (setq emacsvox-terminal--vim-keys nil emacsvox-terminal--vim-origin nil
        emacsvox-terminal--vim-awaiting-match nil emacsvox-terminal--vim-quitting nil
        emacsvox-terminal--vim-quiet-announced nil emacsvox-terminal--vim-deadline 0.0))

(defun emacsvox-terminal--vim-clear-state ()
  "Forget all keyboard and selection evidence for this terminal."
  (emacsvox-terminal--vim-clear-input)
  (setq emacsvox-terminal--vim-anchor nil emacsvox-terminal--vim-last-selection nil
        emacsvox-terminal--vim-normal-evidence nil
        emacsvox-terminal--vim-shell-command-until nil emacsvox-terminal--vim-keyword-query-until nil
        emacsvox-terminal--vim-tabs nil emacsvox-terminal--vim-keywords nil emacsvox-terminal--vim-last-boundary nil))

(defun emacsvox-terminal--vim-word-arrows-p (keys)
  "Whether KEYS contains only Control word arrows."
  (and keys (cl-every (lambda (key) (memq key '(C-left C-right))) keys)))

(defun emacsvox-terminal--vim-interpret (event count screen now)
  "Remember COUNT copies of EVENT delivered at SCREEN at time NOW."
  (setq emacsvox-terminal--vim-shell-command-until nil emacsvox-terminal--vim-keyword-query-until nil)
  (unless (memq event '(?g ?G)) (setq emacsvox-terminal--vim-last-boundary nil))
  (when (or emacsvox-terminal--vim-awaiting-match emacsvox-terminal--vim-quitting
            emacsvox-terminal--vim-quiet-announced
            (> now emacsvox-terminal--vim-deadline)
            ;; A search with just one match or a motion at a boundary can
            ;; leave no repaint.  Start a new Ex command in Normal mode.
            (and (eq event ?:)
                 emacsvox-terminal--vim-keys screen
                 (equal (emacsvox-terminal--vim-command-tail
                         (append emacsvox-terminal--vim-keys '(?:))) '(?:))
                 (let ((state (emacsvox-terminal--vim-status screen)))
                   (not (or (plist-get state :mode) (plist-get state :prompt)))))
            ;; An earlier word may already be on screen awaiting speech.
            ;; Start the new key at the latest rendered cursor.
            (and (emacsvox-terminal--vim-word-arrows-p emacsvox-terminal--vim-keys)
                 (or (not (memq event '(C-left C-right)))
                     (and (not (eq screen emacsvox-terminal--vim-origin))
                          (not (equal (emacsvox-terminal--vim-point screen)
                                      (emacsvox-terminal--vim-point emacsvox-terminal--vim-origin)))))))
    (emacsvox-terminal--vim-clear-input))
  (let ((count (or count 1))
        (key (pcase event
               ((or 13 10 'linefeed) 'return)
               (27 'escape)
               (127 'backspace)
               (_ event))))
    (cond
     ((or (null screen) (<= count 0) (null event)
          (> (+ count (length emacsvox-terminal--vim-keys)) emacsvox-terminal--editor-input-limit))
      (emacsvox-terminal--vim-clear-input))
     (t
      (unless emacsvox-terminal--vim-keys (setq emacsvox-terminal--vim-origin screen))
      (setq emacsvox-terminal--vim-keys (nconc emacsvox-terminal--vim-keys (make-list count key))
            emacsvox-terminal--vim-deadline (+ now emacsvox-terminal--editor-input-timeout))
      (when (and emacsvox-terminal--vim-normal-evidence
                 (memq key '(?i ?I ?a ?A ?o ?O ?c ?C ?s ?S ?R))
                 (eq key (car (emacsvox-terminal--vim-command-tail emacsvox-terminal--vim-keys))))
        ;; The peer can enter Insert even if it hides the mode label.
        (setq emacsvox-terminal--vim-normal-evidence nil))
      (when (memq key '(return ?Z ?Q))
        (let ((from (emacsvox-terminal--vim-status emacsvox-terminal--vim-origin)))
          (setq emacsvox-terminal--vim-quitting (emacsvox-terminal--vim-quit-command-p from emacsvox-terminal--vim-keys))
          (when-let* (((eq key 'return)) ((not (plist-get from :mode)))
                      (command (emacsvox-terminal--vim-submitted-command from emacsvox-terminal--vim-keys)))
            (cond ((string-prefix-p "!" command)
                   (setq emacsvox-terminal--vim-shell-command-until emacsvox-terminal--vim-deadline))
                  ((string-match-p (rx string-start (or "set" "setl" "setlocal") (+ blank)
                                       (or "iskeyword" "isk") (optional "?") string-end) command)
                   (setq emacsvox-terminal--vim-keyword-query-until emacsvox-terminal--vim-deadline))))))))))

(defun emacsvox-terminal--vim-resuming-p (now)
  "Whether Return at a continuation question can restore the display at NOW."
  (and (equal emacsvox-terminal--vim-keys '(return)) (<= now emacsvox-terminal--vim-deadline)
       (emacsvox-terminal--vim-continue emacsvox-terminal--vim-origin)))

(defun emacsvox-terminal--vim-shell-output (screen end command now)
  "Find a shell COMMAND reply before the question at END on SCREEN at NOW.
Screen may keep the echoed command above the reply.  A restored shell
instead shows the invocation, an empty row and the output.  Never read
back through an unidentified boundary into the file or shell history."
  (when (and end command (string-prefix-p "!" command)
             emacsvox-terminal--vim-shell-command-until (<= now emacsvox-terminal--vim-shell-command-until))
    (let* ((rows (plist-get screen :rows))
           (top (plist-get (emacsvox-terminal--application-area screen) :top))
           (echo (concat ":" command))
           (bottom (if (and (> end top) (string-blank-p (nth (1- end) rows))) (1- end) end))
           (start bottom))
      (while (and (> start top)
                  (let ((line (nth (1- start) rows)))
                    (not (or (string-blank-p line) (string-prefix-p ":!" line)))))
        (setq start (1- start)))
      (when (and (< start bottom)
                 (or (and (= start top) (= bottom (1+ top))
                          (not (plist-get screen :alternate-screen))
                          (not (string-match-p (rx (any "$#%>❯") (* blank)
                                                   (or "vi" "vim" "nvim") word-end)
                                               (nth top rows))))
                     (and (> start top) (equal (string-trim-right (nth (1- start) rows)) echo))
                     (and (> start (1+ top)) (string-blank-p (nth (1- start) rows))
                          (emacsvox-terminal--vim-wrapped-line
                           screen (- start 2)
                           (rx (any "$#%>❯") (* blank) (or "vi" "vim" "nvim") word-end)))))
        (emacsvox-terminal--bounded-output (seq-subseq rows start bottom))))))

(defun emacsvox-terminal--vim-evidence (now)
  "Report which parts of the interaction remain active at time NOW.
A shell escape may briefly leave the alternate screen.  A continuation
question can bring the editor back without a new launch."
  (list :input (and emacsvox-terminal--vim-keys t)
        :deadline (and emacsvox-terminal--vim-keys emacsvox-terminal--vim-deadline)
        :unchanged (and emacsvox-terminal--vim-keys (emacsvox-terminal--vim-unchanged-input-p))
        :resuming (emacsvox-terminal--vim-resuming-p now)
        :temporary (and emacsvox-terminal--vim-shell-command-until (<= now emacsvox-terminal--vim-shell-command-until))))

(defun emacsvox-terminal--vim-quit-command-p (state keys)
  "Whether KEYS submit a Vim quit from the command or editing screen in STATE."
  (let* ((prompt (plist-get state :prompt))
         (input (butlast keys)))
    (and (not (plist-get state :mode))
         (or (and (not prompt) (member keys '((?Z ?Z) (?Z ?Q))))
             (and (eq (car (last keys)) 'return) (cl-every #'characterp input)
                  (or (eq prompt ?:) (and (not prompt) (eq (car input) ?:)))
                  (string-match-p
                   (rx string-start ":" (* blank)
                       (or "q" "qu" "qui" "quit" "qa" "qall" "quitall" "wq" "wqa" "wqall"
                           "x" "xit" "exit" "xa" "xall")
                       (optional "!") (* blank) string-end)
                   (concat (when prompt (plist-get state :command)) (apply #'string input))))))))

(defun emacsvox-terminal--vim-shell-return-p (screen integrated-prompt now &optional caller override)
  "Confirm a quit at NOW using SCREEN or a newly reported INTEGRATED-PROMPT.
CALLER can identify the shell even when launch messages intervened.
Under a Terminal OVERRIDE the editor reader did not track the quit keys."
  (when (or override (and emacsvox-terminal--vim-quitting (<= now emacsvox-terminal--vim-deadline)))
    (or integrated-prompt
        (let* ((state (emacsvox-terminal--vim-status screen))
               (rows (plist-get screen :rows)) (row (plist-get screen :cursor-row))
               (line (and row (nth row rows)))
               (command-row (emacsvox-terminal--vim-status-index screen)))
          (and line (not (or (plist-get state :mode) (plist-get state :ruler)
                             (plist-get state :command) (plist-get state :message)))
               (string-match-p (rx (any "$#%>❯") (* blank) string-end) line)
               (>= (plist-get screen :cursor-column) (string-width (string-trim-right line)))
               (or (= row command-row)
                   (when-let* (((consp caller)) (prompt (emacsvox-terminal--alternate-prompt screen))
                               (start (plist-get caller :row)) ((< start row)))
                     (and (equal (secure-hash 'sha256 prompt) (plist-get caller :prompt-hash))
                          (equal (secure-hash 'sha256 (nth start rows)) (plist-get caller :fingerprint))))
                   ;; A restored pane can put the prompt anywhere on screen.
                   (let ((launch (rx string-start (literal line) (*? nonl) word-start
                                     (or "vi" "vim" "nvim") word-end)))
                     (or (emacsvox-terminal--vim-wrapped-line screen (1- row) launch)
                         ;; A completed :! command can remain in the restored shell.
                         (and (> row 0)
                              (emacsvox-terminal--vim-wrapped-line screen (1- row) (rx string-start "Press ENTER"))
                              (seq-some (lambda (s) (string-match-p launch s)) (seq-take rows row)))))
                   (and (< command-row (1- (length rows)))
                        (string-match-p
                         (rx (+ digit) ":" (or "sh" "bash" "dash" "zsh" "ksh" "fish") "*")
                         (car (last rows))))))))))

(defun emacsvox-terminal--vim-file-boundary (tail)
  "Return the buffer percentage requested by a plain gg or G in TAIL."
  (cond ((equal tail '(?g ?g)) 0) ((equal tail '(?G)) 100)))

(defun emacsvox-terminal--vim-at-file-boundary-p (percent screen)
  "Whether SCREEN already places the cursor at the file boundary PERCENT."
  (let* ((state (emacsvox-terminal--vim-status screen)) (ruler (plist-get state :ruler))
         (row (plist-get screen :cursor-row)) (saved (cdr emacsvox-terminal--vim-last-boundary)))
    (and ruler row (not (or (plist-get state :mode) (plist-get state :prompt)
                            (plist-get state :message) (plist-get state :confirmation)))
         (or (zerop (car ruler))
             (if (zerop percent) (= (car ruler) 1)
               (or (and (eql percent (car emacsvox-terminal--vim-last-boundary))
                        (equal row (plist-get saved :cursor-row))
                        (equal (plist-get screen :rows) (plist-get saved :rows)))
                   (and (< row (1- (emacsvox-terminal--vim-status-index screen)))
                        (equal "~" (string-trim-right
                                    (or (emacsvox-terminal--editor-line screen (1+ row)
                                          (emacsvox-terminal--vim-window screen)) ""))))))))))

(defun emacsvox-terminal--vim-keyword-entries (value)
  "Split Vim's iskeyword VALUE, preserving literal commas and numeric ranges."
  (let ((start 0) entries)
    (while (and (< start (length value))
                (string-match (rx (group (optional "^") (or (+ digit) nonl)
                                         (optional "-" (or (+ digit) nonl)))
                                  (or "," string-end)) value start)
                (= (match-beginning 0) start))
      (push (match-string 1 value) entries)
      (setq start (match-end 0)))
    (when (= start (length value)) (nreverse entries))))

(defun emacsvox-terminal--vim-keyword-table (entries)
  "Build the keyword table for byte values from Vim's ordered ENTRIES."
  (let ((table (make-bool-vector 256 nil)))
    (dolist (entry entries)
      (let* ((include (not (and (> (length entry) 1) (eq (aref entry 0) ?^))))
             (item (if include entry (substring entry 1))))
        (cond
         ((equal item "@")
          (dotimes (char 256)
            (when (string-match-p "[[:alpha:]]" (string char)) (aset table char include))))
         ((string-match (rx string-start (group (or (+ digit) nonl))
                            (optional "-" (group (or (+ digit) nonl))) string-end) item)
          (let* ((low (match-string 1 item)) (high (or (match-string 2 item) low))
                 (first (if (<= ?0 (aref low 0) ?9) (string-to-number low) (aref low 0)))
                 (last (if (<= ?0 (aref high 0) ?9) (string-to-number high) (aref high 0))))
            (cl-loop for char from first to (min 255 last) do (aset table char include)))))))
    table))

(defun emacsvox-terminal--vim-observe-keywords (command from to keys now)
  "Follow an iskeyword change or query visible at NOW between FROM and TO.
COMMAND is the submitted Ex command, when known.  KEYS can switch buffers."
  (let* ((text (plist-get to :text))
         (ex (and (not (or (plist-get from :mode) (plist-get to :mode)))
                  (or (and emacsvox-terminal--vim-keyword-query-until
                           (< now emacsvox-terminal--vim-keyword-query-until)
                           (string-prefix-p "iskeyword=" (string-trim-left text))
                           "setlocal iskeyword?")
                      command
                      (and (not (plist-get to :prompt)) (not (equal text (plist-get from :text)))
                           (string-prefix-p ":" text) (substring text 1)))))
         (case-fold-search nil))
    (cond
     ((or (and (not (or (plist-get to :mode) (plist-get to :prompt)))
               (or (eq (car (last keys 2)) 23) (equal keys '(30)) (member keys '((?g ?t) (?g ?T)))))
          (and ex (string-match-p (rx string-start (or "e" "edit" "enew" "b" "buffer" "bn" "bnext" "bp" ; codespell:ignore enew
                                                       "bprev" "bprevious" "bf" "bfirst" "blast" "h" "help"
                                                       "split" "vsplit" "new" "vnew" (seq "tab" (* alpha))
                                                       "next" "previous" "cnext" "cprevious" "filetype")
                                      (or (not alpha) string-end)) ex)))
      (setq emacsvox-terminal--vim-keywords nil emacsvox-terminal--vim-last-selection nil))
     ((and ex (not (plist-get to :prompt)) (not (plist-get to :message))
           (string-match (rx string-start (or "set" "setlocal" "setl") (+ blank) (or "iskeyword" "isk")
                             (group (or "+=" "-=" "^=" "=" "?" "&")) (group (* (not (any " |"))))
                             (* blank) (or "|" string-end)) ex))
      (let* ((op (match-string 1 ex)) (arg (match-string 2 ex))
             (base (if emacsvox-terminal--vim-keywords (car emacsvox-terminal--vim-keywords) '("@" "48-57" "_" "192-255")))
             (value (if (equal op "?")
                        (and (string-match (rx string-start (* blank) "iskeyword=" (group (* nonl)) string-end) text)
                             (match-string 1 text))
                      arg))
             (items (and value (emacsvox-terminal--vim-keyword-entries value))))
        (cond ((equal op "&") (setq emacsvox-terminal--vim-keywords nil))
              ((and value (or items (string-empty-p value)))
               (let ((entries (pcase op
                                ("+=" (append base (seq-remove (lambda (item) (member item base)) items)))
                                ("^=" (append (seq-remove (lambda (item) (member item base)) items) base))
                                ("-=" (seq-remove (lambda (item) (member item items)) base))
                                (_ items))))
                 (setq emacsvox-terminal--vim-keyword-query-until nil
                       emacsvox-terminal--vim-keywords (cons entries (emacsvox-terminal--vim-keyword-table entries)))))))))))

(defun emacsvox-terminal--vim-word-class (char big)
  "Classify CHAR for a Vim word or BIG nonblank word."
  (cond ((memq char '(?\s ?\t)) nil)
        (big 'word)
        ;; Vim gives these UTF-8 ranges distinct classes even when two
        ;; adjacent characters both have word syntax in Emacs.
        ((<= #x2070 char #x207f) 'superscript)
        ((<= #x2080 char #x2094) 'subscript)
        ((<= #x2800 char #x28ff) 'braille)
        ((<= #x3040 char #x309f) 'hiragana)
        ((<= #x30a0 char #x30ff) 'katakana)
        ((<= #xac00 char #xd7a3) 'hangul)
        ((or (<= #x3300 char #x9fff) (<= #xf900 char #xfaff)
             (<= #x20000 char #x2a6df) (<= #x2a700 char #x2b81f)
             (<= #x2f800 char #x2fa1f)) 'ideograph)
        ((if (and emacsvox-terminal--vim-keywords (< char 256))
             (aref (cdr emacsvox-terminal--vim-keywords) char)
           (string-match-p "[[:alnum:]_]" (string char))) 'word)
        (t 'punctuation)))

(defun emacsvox-terminal--vim-word (line index big)
  "Read the displayed word at INDEX in LINE.  BIG groups nonblank characters."
  (if (>= index (length line)) "blank"
    (let* ((char (aref line index)) (class (emacsvox-terminal--vim-word-class char big))
           (start index) (end (1+ index)))
      (if (null class) (emacsvox-terminal--editor-character char)
        (while (and (> start 0) (eq class (emacsvox-terminal--vim-word-class (aref line (1- start)) big)))
          (cl-decf start))
        (while (and (< end (length line)) (eq class (emacsvox-terminal--vim-word-class (aref line end) big)))
          (cl-incf end))
        (emacsvox-terminal--editor-row-text (substring line start end))))))

(defun emacsvox-terminal--vim-motion-word (keys before after from to)
  "Read the destination word, identifying a fragment proved by a single motion.
Vim's b starts at the preceding character, and e at the following one.
If that character belongs to the word but lies outside the new pane, the
visible text cannot be the whole word."
  (let* ((key (car (last keys))) (big (memq key '(?B ?W ?E)))
         (line (plist-get after :line)) (i (plist-get after :index))
         (word (emacsvox-terminal--vim-word line i big))
         (old (plist-get before :line)) (j (plist-get before :index))
         (back (memq key '(?b ?B))) (adjacent (if back (1- j) (1+ j)))
         (origin (plist-get from :ruler)) (target (plist-get to :ruler)))
    (if (and (length= keys 1) (memq key '(?b ?B ?e ?E)) origin target
             (= (car origin) (car target)) (= (plist-get before :row) (plist-get after :row))
             (<= 0 adjacent) (< adjacent (length old)) (< i (length line))
             (not (memq (aref line i) '(?\s ?\t)))
             (eq (emacsvox-terminal--vim-word-class (aref line i) big)
                 (emacsvox-terminal--vim-word-class (aref old adjacent) big)))
        (cond
         ((and back (equal (substring line i) word)
               (>= (- (cdr origin) (char-width (aref old adjacent)))
                   (+ (cdr target) (string-width word))))
          (cons 'continues-offscreen word))
         ((and (not back) (equal (substring line 0 (1+ i)) word)
               (< (+ (cdr origin) (char-width (aref old j)))
                  (- (cdr target) (string-width (substring line 0 i)))))
          (cons 'starts-offscreen word))
         (t (cons 'navigation word)))
      (cons 'navigation word))))

(defun emacsvox-terminal--vim-search-p (keys from)
  "Whether KEYS repeat a search or submit the search prompt visible in FROM."
  (let ((key (car (last keys))))
    (or (memq key '(?n ?N ?* ?#))
        (and (eq key 'return)
             (or (memq (plist-get from :prompt) '(?/ ??)) (memq (car keys) '(?/ ??)))))))

(defun emacsvox-terminal--vim-search-ready-p (line from to)
  "Whether LINE can be the result of the visible search in FROM or TO.
A partially redrawn empty row cannot satisfy a nonempty literal search."
  (let ((pattern (or (plist-get to :search) (plist-get from :search))))
    (or (not (string-empty-p (string-trim line)))
        (and pattern (not (string-match-p (rx string-start (optional "\\<") (+ (or alnum "_"))
                                             (optional "\\>") string-end) pattern))))))

(defun emacsvox-terminal--vim-motion (keys old new before after from to)
  "Describe a movement supported by KEYS and the rendered cursor and text.
OLD and NEW are screens, BEFORE and AFTER their cursor facts, FROM and TO
their respective command rows."
  (let* ((key (car (last keys)))
         (row (plist-get after :row)) (line (plist-get after :line))
         (index (plist-get after :index)) (origin (plist-get before :row))
         (column (plist-get before :index))
         (moved (or (/= row origin) (/= index column)
                    (and (plist-get to :ruler)
                         (not (equal (plist-get from :ruler) (plist-get to :ruler))))))
         (direction (cond ((memq key '(?j down)) 'down) ((memq key '(?k up)) 'up)))
         (find-key (and (cdr keys) (car (last keys 2))))
         (ruler (plist-get to :ruler)) (old-ruler (plist-get from :ruler))
         (tail (emacsvox-terminal--vim-command-tail keys))
         (boundary (emacsvox-terminal--vim-file-boundary tail))
         (mark (and (length= tail 2) (characterp key)
                    (string-match-p (rx string-start alpha string-end) (string key)))))
    (cond
     ((and boundary (or moved (not (equal line (plist-get before :line)))
                        (emacsvox-terminal--vim-at-file-boundary-p boundary new)))
      (cons 'file-boundary boundary))
     ((and ruler (memq key '(?g ?G)) (characterp (car tail)) (<= ?1 (car tail) ?9)
           (cl-every #'characterp tail)
           (string-match-p (rx string-start (+ digit) (or "gg" "G") string-end) (apply #'string tail)))
      (let ((location (format "Line %d" (car ruler))))
        (if (string-blank-p line) (cons 'blank-location location)
          (cons 'jump (concat location ", " (emacsvox-terminal--editor-navigation-line after))))))
     ((and (memq key '(C-left C-right)) moved)
      (cond
       ((string-blank-p line) (cons 'row "blank"))
       ((>= index (length line)) (cons 'navigation "End of line"))
       (t
        (let ((word (emacsvox-terminal--vim-word line index (not (or (plist-get to :mode) (plist-get to :prompt))))))
          (if (or (memq (aref line index) '(?\s ?\t))
                  (and (length= word 1) (not (string-match-p "[[:alnum:]_]" word))))
              (cons 'character (aref line index))
            (cons 'navigation word))))))
     ((and mark (eq (car tail) ?m) (equal before after)
           (not (plist-get to :prompt)) ruler)
      (cons 'mark (format "Mark %c requested at line %d, column %d" key (car ruler) (cdr ruler))))
     ((and (or (memq key '(4 21 6 2 15 9 tab ?H ?M ?L))
               (and (memq (car tail) '(?\' ?\x60)) (length= tail 2)))
           (or moved (not (equal line (plist-get before :line)))
               (and ruler (memq key '(?H ?M ?L)))))
      (let ((location (format "%s, column %d" (if ruler (format "Line %d" (car ruler)) (format "Row %d" (1+ row)))
                              (or (cdr ruler) (1+ (plist-get after :column))))))
        (if (string-blank-p line) (cons 'blank-location location)
          (cons 'jump (concat location ", " (emacsvox-terminal--editor-navigation-line after))))))
     ((and moved (memq key '(?\; ?,)) (= origin row) (< index (length line))
           (equal line (plist-get before :line)))
      (cons 'character (aref line index)))
     ((eq key 12)
      (if (and ruler (string-empty-p (string-trim line)))
          (cons 'navigation (format "Line %d, no text displayed" (car ruler)))
        (cons 'navigation (emacsvox-terminal--editor-navigation-line after))))
     ((and moved (memq find-key '(?f ?F ?t ?T)) (characterp key)
           (= origin row) (equal line (plist-get before :line)))
      (let ((found (+ index (pcase find-key (?t 1) (?T -1) (_ 0)))))
        (when (and (<= 0 found) (< found (length line)) (= (aref line found) key)
                   (< index (length line)))
          (cons 'character (aref line index)))))
     ((and moved (memq key '(?\( ?\)))
           (cl-every (lambda (k) (and (characterp k) (<= ?0 k ?9))) (butlast tail)))
      (let ((location (format "%s %d, column %d" (if ruler "Line" "Row")
                              (or (car ruler) (1+ row))
                              (or (cdr ruler) (1+ (plist-get after :column))))))
        (if (string-blank-p line) (cons 'blank-location location)
          (cons 'jump (concat location ", "
                              (if (< index (length line)) (emacsvox-terminal--editor-row-text (substring line index))
                                "end of line"))))))
     ((and moved (memq key '(?% ?{ ?})))
      (let ((location (if ruler (format "Line %d" (car ruler)) (format "Row %d" (1+ row)))))
        (if (string-blank-p line) (cons 'blank-location location)
          (cons 'navigation
            (concat location
                    (if (and (eq key ?%) (< index (length line)))
                        (format ", column %d, %s" (or (cdr ruler) (1+ (plist-get after :column)))
                                (emacsvox-terminal--editor-character (aref line index)))
                      (concat ", " (emacsvox-terminal--editor-navigation-line after))))))))
     ((and direction
           (or (and ruler old-ruler (= origin row)
                    (if (eq direction 'down) (> (car ruler) (car old-ruler))
                      (< (car ruler) (car old-ruler))))
               (emacsvox-terminal--editor-row-motion-p old new origin row (plist-get after :text-window) direction)))
      (cons 'row (emacsvox-terminal--editor-navigation-line after)))
     ((and moved (emacsvox-terminal--vim-search-p keys from)
           (not (emacsvox-terminal--vim-search-ready-p line from to))
           (plist-get to :ruler))
      (cons 'match-location (format "Match on line %d" (car (plist-get to :ruler)))))
     ((and (or moved (not (equal line (plist-get before :line))))
           (or (eq key ?G) (equal (last keys 2) '(?g ?g))
               (and (emacsvox-terminal--vim-search-p keys from)
                    (emacsvox-terminal--vim-search-ready-p line from to))))
      (cons 'row (emacsvox-terminal--editor-navigation-line after)))
     ((and (equal tail '(?$)) ruler old-ruler (= (car ruler) (car old-ruler))
           (> (cdr ruler) (cdr old-ruler)) (= row origin)
           (= (plist-get after :column) (string-width line))
           (equal (string-trim-right line) (string-trim-right (plist-get before :line))))
      ;; EAT can omit the blank cell under the final cursor.
      (cons 'character 32))
     ((and moved
           (or (equal line (emacsvox-terminal--editor-line old row (plist-get after :text-window)))
               ;; The same file line can pan horizontally in a nowrap window.
               (and ruler old-ruler (= (car ruler) (car old-ruler)) (= origin row)
                    (/= (- (cdr ruler) (plist-get after :column))
                        (- (cdr old-ruler) (plist-get before :column))))))
      (cond
       ((or (memq key '(?h ?l left right ?0 ?^ ?$ home end)) (equal (last tail 2) '(?g ?_)))
        (if (< index (length line)) (cons 'character (aref line index)) (cons 'navigation "blank")))
       ((memq key '(?b ?w ?e ?B ?W ?E))
        (emacsvox-terminal--vim-motion-word keys before after from to)))))))

(defun emacsvox-terminal--vim-command-tail (keys)
  "Skip completed positioning keys before the final command in KEYS.
Motions at a boundary can leave no repaint to consume their input."
  (while (and (cdr keys)
              (cond ((and (eq (car keys) ?g) (eq (cadr keys) ?g) (cddr keys))
                     (setq keys (cddr keys)))
                    ((memq (car keys) '(?0 ?^ ?$ ?h ?j ?k ?l ?G ?n ?N ?* ?#
                                        ?b ?B ?e ?E ?w ?W home end left right up down))
                     (setq keys (cdr keys))))))
  keys)

(defun emacsvox-terminal--vim-yank-command (keys)
  "Return the motion and combined count of a supported yank in KEYS."
  (when (and (memq ?y keys) (cl-every #'characterp keys))
    (let ((command (apply #'string keys)) (case-fold-search nil))
      (when (string-match (rx string-start (group (optional (any "1-9") (* digit))) "y"
                              (group (optional (any "1-9") (* digit))) (group (any "yw$0^")) string-end)
                          command)
        (let ((motion (aref (match-string 3 command) 0))
              (outer (match-string 1 command)) (inner (match-string 2 command)))
          ;; After a nonzero motion count, 0 extends the count (y10w).
          (unless (and (eq motion ?0) (not (string-empty-p inner)))
            (cons motion (* (max 1 (string-to-number outer)) (max 1 (string-to-number inner))))))))))

(defun emacsvox-terminal--vim-yank-feedback (keys before after from to)
  "Describe a yank request using the visible motion, cursor and Vim's report."
  (when-let* ((command (emacsvox-terminal--vim-yank-command (emacsvox-terminal--vim-command-tail keys)))
              ((not (plist-get to :pending-yank)))
              ((not (or (plist-get from :mode) (plist-get to :mode) (plist-get from :prompt)
                        (plist-get to :prompt) (plist-get to :message))))
              ((or emacsvox-terminal--vim-normal-evidence (plist-get to :ruler) (plist-get from :pending-yank)))
              ((= (plist-get before :row) (plist-get after :row)))
              (line (plist-get before :line))
              (motion (car command)) (count (cdr command))
              (index (plist-get before :index))
              ((or (memq motion '(?0 ?^)) (= index (plist-get after :index))))
              ((or (equal (string-trim-right line) (string-trim-right (plist-get after :line)))
                   (and (memq motion '(?0 ?^)) (plist-get from :ruler) (plist-get to :ruler)
                        (= (car (plist-get from :ruler)) (car (plist-get to :ruler)))))))
    (let* ((status (plist-get to :text))
           (label
            (cond
             ((and (string-match-p (rx string-start (+ digit) " lines yanked" string-end) status)
                   (not (equal status (plist-get from :text)))) status)
             ((and (> count 1) (memq motion '(?y ?w ?$)))
              (format (pcase motion (?y "Yank %d lines") (?w "Yank %d words") (?$ "Yank through %d lines")) count))
             ((eq motion ?y) (concat "Yank line, " (emacsvox-terminal--editor-row-text line)))
             ((eq motion ?w) (concat "Yank word, " (emacsvox-terminal--vim-word (substring line index) 0 nil)))
             (t
              (let* ((direction (pcase motion (?$ "end") (?0 "start") (?^ "first nonblank")))
                     (label (concat "Yank to " direction))
                     (ruler (plist-get from :ruler))
                     (left-visible (and ruler (= (cdr ruler) (1+ (plist-get before :column)))))
                     (target (pcase motion
                               (?$ (length line))
                               (?0 (and left-visible 0))
                               (?^ (and left-visible (string-match "[^ ]" line)))))
                     (text (and target (/= index target)
                                (substring line (min index target) (max index target)))))
                (if (and text (not (and (eq motion ?$) (string-blank-p text))))
                    (concat label ", " (emacsvox-terminal--editor-row-text
                                        (if (eq motion ?$) text (emacsvox-terminal--vim-selection-row-text text))))
                  label))))))
      (list 'copy label))))

(defun emacsvox-terminal--vim-unchanged-input-p ()
  "Whether a pending Vim command may finish without changing a cell."
  (let ((keys (emacsvox-terminal--vim-command-tail emacsvox-terminal--vim-keys)))
    (or (emacsvox-terminal--vim-file-boundary keys)
        (emacsvox-terminal--vim-yank-command keys)
        (member keys '((12) (?H) (?M) (?L) (9) (tab)))
        (and (eq (car keys) ?m) (length= keys 2)))))

(defun emacsvox-terminal--vim-replay-label (keys)
  "Name the replay requested by KEYS, including a repeat of the last macro."
  (let ((tail (emacsvox-terminal--vim-command-tail keys)))
    (while (and (characterp (car tail)) (<= ?0 (car tail) ?9)) (setq tail (cdr tail)))
    (when (and (eq (car tail) ?@) (length= tail 2) (characterp (cadr tail)))
      (cond ((eq (cadr tail) ?@) "Replay last macro")
            ((string-match-p (rx string-start (or alnum "\"") string-end) (string (cadr tail)))
             (format "Replay register %c" (cadr tail)))))))

(defun emacsvox-terminal--vim-quiet-result (keys result screen now)
  "Check KEYS and RESULT against a still cursor in SCREEN at time NOW.
RESULT is a boundary percentage, a replay label or the symbol `yank'."
  (when (and (or (numberp result) emacsvox-terminal--vim-normal-evidence)
             (equal emacsvox-terminal--vim-keys keys) (< now emacsvox-terminal--vim-deadline)
             (equal (emacsvox-terminal--vim-point emacsvox-terminal--vim-origin) (emacsvox-terminal--vim-point screen)))
    (when-let*
        ((item
          (cond
           ((numberp result)
            (when (emacsvox-terminal--vim-at-file-boundary-p result screen)
              (setq emacsvox-terminal--vim-last-boundary (cons result screen))
              (emacsvox-terminal--vim-clear-input)
              (list 'file-boundary 'editor result (emacsvox-terminal--vim-point screen))))
           ((eq result 'yank)
            (let* ((origin emacsvox-terminal--vim-origin)
                   (from (emacsvox-terminal--vim-status origin)) (to (emacsvox-terminal--vim-status screen))
                   (point (emacsvox-terminal--vim-point screen to)))
              (when-let* (((equal (plist-get origin :size) (plist-get screen :size)))
                          ((eq (plist-get origin :alternate-screen) (plist-get screen :alternate-screen)))
                          (point)
                          (feedback (emacsvox-terminal--vim-yank-feedback keys point point from to)))
                (emacsvox-terminal--vim-clear-input)
                (list 'copy 'editor (cadr feedback)))))
           (t
            ;; Keep the original screen for a late SSH result until another key.
            (setq emacsvox-terminal--vim-quiet-announced t)
            (list 'edit 'editor (concat result " requested"))))))
      (list :outcome 'results :results (list item)))))

(defun emacsvox-terminal--vim-quiet-plan ()
  "Propose a check for a quiet yank, replay or jump to an existing boundary."
  (let* ((keys emacsvox-terminal--vim-keys)
         (boundary (and (memq (car (last keys)) '(?G ?g))
                        (emacsvox-terminal--vim-file-boundary (emacsvox-terminal--vim-command-tail keys))))
         (result (cond ((and boundary (emacsvox-terminal--vim-at-file-boundary-p boundary emacsvox-terminal--vim-origin))
                        boundary)
                       ((and emacsvox-terminal--vim-normal-evidence (memq ?@ keys))
                        (emacsvox-terminal--vim-replay-label keys))
                       ((and emacsvox-terminal--vim-normal-evidence
                             (emacsvox-terminal--vim-yank-command (emacsvox-terminal--vim-command-tail keys)))
                        'yank))))
    (when result (list :delay 0.35 :keys (copy-sequence keys) :result result))))

(defun emacsvox-terminal--vim-normal-edit (keys a b i j next status)
  "Describe a Normal command in KEYS using rows A, B, indexes I, J and NEXT.
STATUS contains Vim's rendered command row."
  (setq keys (emacsvox-terminal--vim-command-tail keys))
  (let ((a (string-trim-right a)) (b (string-trim-right b))
        (command (when (cl-every #'characterp keys) (apply #'string keys))))
    (when command
      (cond
       ((and (or (and (length= keys 2) (eq (car keys) ?r)) (equal command "~"))
             (< i (length a)) (< i (length b)) (/= (aref a i) (aref b i))
             (or (equal command "~") (= (cadr keys) (aref b i)))
             (equal (substring a 0 i) (substring b 0 i))
             (equal (substring a (1+ i)) (substring b (1+ i))))
        (if (equal command "~")
            (list (if (= (upcase (aref b i)) (aref b i)) 'uppercase 'lowercase)
                  (emacsvox-terminal--editor-character (aref b i)))
          (format "Replaced %s with %s" (emacsvox-terminal--editor-character (aref a i))
                  (emacsvox-terminal--editor-character (aref b i)))))
       ((and (member command '("D" "d$")) (< i (length a)) (equal (string-trim-right (substring a 0 i)) b))
        (emacsvox-terminal--editor-deletion (substring a i)))
       ((and (equal command "diw") (<= j i) (< i (length a)))
        (let ((end (+ j (- (length a) (length b)))))
          (when (and (< i end) (<= end (length a))
                     (equal b (concat (substring a 0 j) (substring a end))))
            (emacsvox-terminal--editor-deletion (substring a j end)))))
       ((and (string-match-p (rx string-start (+ digit) "dd" string-end) command)
             (string-match (rx string-start (group (+ digit)) " fewer lines" string-end)
                           (plist-get status :text)))
        (list 'deletion (format "%s lines deleted, %s" (match-string 1 (plist-get status :text))
                                (emacsvox-terminal--editor-row-text b))))
       ((and (equal command "J") next (not (equal a b)) (string-prefix-p a b)
             (string-suffix-p (string-trim next) b))
        (concat "Joined, " (emacsvox-terminal--editor-row-text b)))
       ((and (member command '(">>" "<<")) (not (equal a b))
             (equal (string-trim-left a) (string-trim-left b)))
        (list 'indent (format "Column %d" (1+ (- (string-width b) (string-width (string-trim-left b)))))))))))

(defun emacsvox-terminal--vim-edit (keys old new before after inserting status)
  "Describe an edit confirmed between OLD and NEW at BEFORE and AFTER.
INSERTING means the visible mode or command prompt accepts text.
STATUS describes the command row on NEW."
  (let* ((key (car (last keys))) (row (plist-get before :row)) (target (plist-get after :row))
         (a (plist-get before :line)) (b (plist-get after :line))
         (i (plist-get before :index)) (j (plist-get after :index))
         (window (plist-get after :text-window))
         (next (emacsvox-terminal--editor-line old (1+ row) window))
         (same-row (= row target))
         (delete-word (and (not inserting) (eq (car (last keys 2)) ?d)
                           (memq key '(?w ?W ?e ?E ?b ?B))))
         (change (and same-row (emacsvox-terminal--sequence-change (string-trim-right a)
                                                             (string-trim-right b)))))
    (cond
     ((and (not inserting) same-row
           (emacsvox-terminal--vim-normal-edit keys a b i j next status)))
     ((and same-row (equal (plist-get status :mode) "Insert")
           (memq key '(21 23)) (< j i) (<= i (length a))
           (equal (string-trim-right (concat (substring a 0 j) (substring a i)))
                  (string-trim-right b)))
      (emacsvox-terminal--editor-deletion (substring a j i)))
     ((and (equal (plist-get status :mode) "Insert") (memq key '(9 tab))
           (emacsvox-terminal--editor-indent-p before after))
      (list 'indent (format "Column %d" (or (cdr (plist-get status :ruler)) (1+ (plist-get after :column))))))
     ((and (not inserting) (memq key '(?x ?X)) same-row
           (string-empty-p (string-trim a)) (not (string-empty-p (string-trim b))))
      ;; A terminal can leave a row empty until Vim edits it after closing a split.
      (concat "Current row, " (emacsvox-terminal--editor-row-text b)))
     ((and (not inserting) (equal (emacsvox-terminal--vim-command-tail keys) '(?x))
           same-row (= j (1- i)) (<= i (length a))
           (string-match-p (rx string-start (* space) string-end) (substring a i))
           (equal (string-trim-right a) (string-trim-right b)))
      ;; Normal x steps back when it removes the last character.  The
      ;; final space can be indistinguishable from terminal padding.
      (emacsvox-terminal--editor-deletion " "))
     ((and (eq key 'backspace) (equal (plist-get status :mode) "Insert")
           same-row (< j i) (<= i (length a)) (equal a b)
           (string-match-p (rx string-start (+ space) string-end) (substring a j)))
      ;; Erasing trailing spaces can leave identical blank terminal cells.
      (emacsvox-terminal--editor-deletion (substring a j i)))
     ((and (or delete-word (memq key '(backspace delete ?x ?X)))
           (or (not inserting) (memq key '(backspace delete)))
           same-row (not (equal a b)))
      (emacsvox-terminal--editor-row-deletion before after (memq key '(backspace ?X ?b ?B))))
     ((and inserting (eq key 'backspace) (emacsvox-terminal--editor-joined-p before after))
      (emacsvox-terminal--editor-deletion "\n"))
     ((and inserting (eq key 'return)
           (when-let* ((line (emacsvox-terminal--editor-split-line before after old new)))
             (list 'new-line line))))
     ((and (not inserting) (equal (last keys 2) '(?d ?d))
           (or (and same-row next (equal (string-trim-right b) (string-trim-right next)))
               (and (= (1+ target) row)
                    (equal b (emacsvox-terminal--editor-line old target window)))))
      (list 'deletion (emacsvox-terminal--editor-row-text a)))
     ((and (not inserting) (memq key '(?p ?P)))
      (when-let* ((added
                   (cond
                    ((and change (= (plist-get change :start) (plist-get change :old-end)))
                     (substring b (plist-get change :start) (plist-get change :new-end)))
                    ((and (or (= target (1+ row)) (and same-row change))
                          (equal (emacsvox-terminal--editor-line old target window)
                                 (emacsvox-terminal--editor-line new (1+ target) window))) b))))
        (list 'paste (emacsvox-terminal--editor-row-text added))))
     ((and (not inserting) (memq key '(?u 18 ?.)) (or change (not same-row)))
      (if (eq key ?.) (concat "Repeated change, " (emacsvox-terminal--editor-row-text b))
        (list 'row (emacsvox-terminal--editor-row-text b)))))))

(defun emacsvox-terminal--vim-selection (mode position visible status)
  "Describe the selected extent using Vim's STATUS, anchor and VISIBLE rows."
  (let* ((anchor (and (eq (car position) (car emacsvox-terminal--vim-anchor))
                      emacsvox-terminal--vim-anchor))
         (rows (and anchor (1+ (abs (- (nth 1 position) (nth 1 anchor))))))
         (cols (and anchor (1+ (abs (- (nth 2 position) (nth 2 anchor))))))
         (text (plist-get status :text)))
    ;; A restored selection may have started outside the visible window.
    (cond
     ((string-suffix-p "line" mode)
      (when (string-match (rx "--" (+ blank) (group (+ digit)) string-end) text)
        (setq rows (string-to-number (match-string 1 text)))))
     ((string-suffix-p "block" mode)
      (when (string-match (rx "--" (+ blank) (group (+ digit)) "x" (group (+ digit)) string-end) text)
        (setq rows (string-to-number (match-string 1 text))
              cols (string-to-number (match-string 2 text))))))
    (cond ((string-suffix-p "block" mode)
           (when (and rows cols) (format "Selection, %d by %d" rows cols)))
          ((or (string-suffix-p "line" mode) (and rows (> rows 1)))
           (when rows (format "%d %s selected" rows (if (= rows 1) "line" "lines"))))
          ((and rows cols)
           (when (and (length= visible 1) (not (string-empty-p (car visible))))
             (setq cols (string-width (car visible))))
           (format "%d %s selected" cols (if (= cols 1) "column" "columns"))))))

(defun emacsvox-terminal--vim-selected-rows (screen &optional status)
  "Return the selection on SCREEN with the recorded anchor and optional STATUS."
  (emacsvox-terminal--vim-selection-rows screen status emacsvox-terminal--vim-anchor))

(defun emacsvox-terminal--vim-after-entry (keys mode prompt &optional command)
  "Return KEYS still pending after entry into MODE or PROMPT.
An Ex COMMAND can arrive in the same repaint as its opening colon."
  (let ((entry (cond (prompt (list prompt))
                     ((equal mode "Insert") '(?i ?I ?a ?A ?o ?O ?s ?S ?c))
                     ((member mode '("Replace" "Virtual Replace")) '(?R))
                     ((and mode (string-match-p "\\`\\(?:Visual\\|Select\\)" mode)) '(?v ?V 22))
                     (t '(escape 3 ?v ?V ?y ?d ?x ?p ?P)))))
    (when-let* ((tail (cl-loop for pending on keys when (memq (car pending) entry) return pending)))
      (cond
       ((and (eq prompt ?:) command (equal (seq-take tail (length command)) (string-to-list command)))
        (nthcdr (length command) tail))
       ((and (eq (car tail) ?c) (equal mode "Insert") (not prompt))
        ;; A change enters Insert after its motion or text object.
        (let ((motion (seq-drop-while (lambda (k) (and (integerp k) (<= ?0 k ?9)))
                                      (cdr tail))))
          (nthcdr (if (memq (car motion) '(?i ?a ?f ?F ?t ?T ?g)) 2 1) motion)))
       (t (cdr tail))))))

(defun emacsvox-terminal--vim-file-argument (state)
  "Return the displayed filename argument in an active Ex file prompt STATE."
  (when-let* (((eq (plist-get state :prompt) ?:)) (command (plist-get state :command))
              ((string-match (rx string-start ":" (* blank)
                                 (or "e" "edit" "tabedit" "tabe" "split" "vsplit" "read" "write") ; codespell:ignore tabe
                                 (optional "!") (+ blank) (group (* nonl)) string-end) command)))
    (string-replace "\\ " " " (match-string 1 command))))

(defun emacsvox-terminal--vim-file-candidate (screen before after)
  "Read the completed filename at AFTER on SCREEN, using BEFORE for a single match."
  (let* ((prefix (substring (plist-get after :line) 0 (plist-get after :index)))
         (initial (substring (plist-get before :line) 0 (plist-get before :index)))
         (candidates
          (cl-loop for r in (emacsvox-terminal--highlight-regions screen)
                   for name = (plist-get r :text)
                   when (and (not (= (plist-get after :row) (plist-get r :row-start)))
                             (not (string-empty-p name)) (string-suffix-p name prefix))
                   collect name)))
    (or (car (sort candidates :key #'length :lessp #'>))
        (let ((start (if (string-match (rx (* (not blank)) string-end) initial) (match-beginning 0) 0)))
          (when (and (< start (length prefix)) (string-prefix-p (substring initial 0 start) prefix))
            (substring prefix start))))))

(defun emacsvox-terminal--vim-completion (status before after)
  "Read the keyword Vim inserted and the match position displayed in STATUS."
  (let ((position (string-remove-prefix "match " status))
        (prefix (substring (plist-get after :line) 0 (plist-get after :index))))
    (if (and (or (string-prefix-p "match " status) (equal status "The only match"))
             (not (equal before after))
             (string-match (rx (group (+ (or alnum "_"))) string-end) prefix))
        (concat (match-string 1 prefix) ", " position)
      status)))

(defun emacsvox-terminal--vim-fold-summary (point)
  "Return the line count and description of a stock closed fold at POINT."
  (let ((line (plist-get point :line)))
    (when (string-match (rx string-start (* blank) "+" (+ "-") (+ blank) (group (+ digit))
                            " line" (optional "s") ":" (* blank) (group (* nonl))) line)
      (let ((count (match-string 1 line)) (label (match-string 2 line)))
        (cons count (string-trim-right label (rx (+ (any "-─ ")) string-end)))))))

(defun emacsvox-terminal--vim-fold (keys before after)
  "Describe opening or closing a fold when KEYS and both rendered rows agree."
  (let* ((tail (emacsvox-terminal--vim-command-tail keys)) (op (cadr tail)))
    (when (and (eq (car tail) ?z) (memq op '(?f ?o ?O ?c ?C ?a ?A))
               (not (equal (plist-get before :line) (plist-get after :line))))
      (let ((old (emacsvox-terminal--vim-fold-summary before)) (new (emacsvox-terminal--vim-fold-summary after)))
        (cond
         ((and new (memq op '(?f ?c ?C ?a ?A)))
          (list 'fold-closed (format "Fold %s, %s lines, %s" (if (eq op ?f) "created" "closed")
                                     (car new) (emacsvox-terminal--editor-row-text (cdr new)))))
         ((and old (memq op '(?o ?O ?a ?A)))
          (list 'fold-opened (format "Fold opened, %s lines, %s" (car old)
                                     (emacsvox-terminal--editor-row-text (plist-get after :line))))))))))

(defun emacsvox-terminal--vim-replay-result (label old new before after from to)
  "Describe the visible result of LABEL between OLD and NEW.
BEFORE and AFTER are cursor views.  FROM and TO describe their command rows."
  (if (or (not (equal before after)) (not (equal (plist-get from :ruler) (plist-get to :ruler))))
      (concat label ", " (emacsvox-terminal--editor-row-text (plist-get after :line)))
    (let ((window (plist-get after :text-window)) changes)
      (dotimes (row (emacsvox-terminal--vim-status-index new))
        (let ((a (emacsvox-terminal--editor-line old row window)) (b (emacsvox-terminal--editor-line new row window)))
          (when (and a b (not (equal (string-trim-right a) (string-trim-right b))))
            (push (cons (1+ row) b) changes))))
      (when changes
        (let ((first (car (last changes))))
          (format "%s, %d visible %s changed. Row %d, %s" label (length changes)
                  (if (length= changes 1) "row" "rows") (car first)
                  (emacsvox-terminal--editor-row-text (cdr first))))))))

(defun emacsvox-terminal--vim-feedback (keys old new before after from to bell-at)
  "Return feedback for KEYS between screens OLD and NEW and bell time BELL-AT.
BEFORE and AFTER give the cursors.  FROM and TO are the parsed footers."
  (let* ((mode (plist-get to :mode))
         (prompt (plist-get to :prompt))
         (typing (or prompt (member mode '("Insert" "Replace" "Virtual Replace"))))
         (new-mode (not (equal mode (plist-get from :mode))))
         (selection (and mode (string-match-p "\\`\\(?:Visual\\|Select\\)" mode)))
         (replace (member mode '("Replace" "Virtual Replace")))
         (entry (and (or new-mode (not (plist-get from :mode)))
                     (emacsvox-terminal--vim-after-entry keys (or mode "Insert") prompt)))
         (echo-before (if (and prompt (not (plist-get from :prompt)))
                          (list :line (char-to-string prompt) :index 1 :row (plist-get after :row))
                        before))
         (echo (and (not selection)
                    (or (and entry (emacsvox-terminal--editor-echo
                                    entry echo-before after old new replace
                                    (and (equal mode "Insert") (eq (car keys) ?c))))
                        (emacsvox-terminal--editor-echo keys before after old new replace)))))
    (cond
     ((plist-get to :blocking)
      (when (equal (plist-get from :blocking) (plist-get to :blocking))
        (cond
         ((and echo (string-match-p (rx string-start (+ digit) string-end) (car echo)))
          (list 'echo (car echo) (cdr echo)))
         ((memq (car (last keys)) '(backspace delete))
          (emacsvox-terminal--vim-edit keys old new before after typing to)))))
     ((and (plist-get from :blocking) keys (plist-get to :ruler) (not (or mode prompt)))
      (list 'row (emacsvox-terminal--editor-row-text (plist-get after :line))))
     ((and (not (or typing selection (plist-get from :prompt))) (not (plist-get from :completion))
           (emacsvox-terminal--vim-fold keys before after)))
     ((and (memq (car (last keys)) '(escape 5)) (not (plist-get to :prompt))
           (emacsvox-terminal--vim-file-argument from)
           (cl-some (lambda (r) (= (plist-get r :row-start) (1- (plist-get before :row))))
                    (emacsvox-terminal--highlight-regions old)))
      (list 'edit "Filename completion cancelled"))
     ((and (memq (car (last keys)) '(9 tab)) (emacsvox-terminal--vim-file-argument to))
      (let ((name (emacsvox-terminal--vim-file-argument to)))
        (cond ((not (equal name (emacsvox-terminal--vim-file-argument from)))
               (list 'completion name))
              ((and bell-at
                    (>= bell-at (- emacsvox-terminal--vim-deadline emacsvox-terminal--editor-input-timeout)))
               (list 'completion "No filename match")))))
     ((and (plist-get to :file-completion) (memq (car (last keys)) '(6 14 16)))
      (let ((status (plist-get to :completion)))
        (list 'completion
              (if (or (string-prefix-p "match " status) (equal status "The only match"))
                  (string-join (delq nil (list (emacsvox-terminal--vim-file-candidate new before after)
                                                (string-remove-prefix "match " status))) ", ")
                status))))
     ((and (plist-get to :completion) (memq (car (last keys)) '(14 16)))
      (list 'completion (emacsvox-terminal--vim-completion (plist-get to :completion) before after)))
     ((and (plist-get from :completion) (not (plist-get to :completion)) (equal mode "Insert"))
      (pcase (car (last keys))
        (25 (list 'edit "Completion accepted"))
        (5 (list 'edit "Completion cancelled"))
        (_ (when echo (list 'echo (car echo) (cdr echo))))))
     (echo (list 'echo (car echo) (cdr echo)))
     ((and (not (or typing selection new-mode (plist-get from :prompt)))
           (emacsvox-terminal--vim-replay-label keys))
      (when-let* ((result (emacsvox-terminal--vim-replay-result (emacsvox-terminal--vim-replay-label keys)
                                                                old new before after from to)))
        (list 'edit result)))
     ((and (not (or typing selection new-mode (plist-get from :prompt)))
           (emacsvox-terminal--vim-yank-feedback keys before after from to)))
     ((and new-mode (not mode) (eq (car (last keys)) ?y)
           (string-prefix-p "Visual" (or (plist-get from :mode) "")))
      (list 'copy "Yanked selection"))
     ((and new-mode (not mode) (memq (car (last keys)) '(?d ?x))
           (string-prefix-p "Visual" (or (plist-get from :mode) "")))
      (let* ((window (plist-get after :text-window)) (row (plist-get after :row))
             (line (plist-get after :line)) (original (emacsvox-terminal--editor-line old row window))
             (change (and original (emacsvox-terminal--sequence-change
                                    (string-trim-right original) (string-trim-right line)))))
        (when change
          (if (= (plist-get change :start) (plist-get change :new-end))
              (emacsvox-terminal--editor-deletion (substring original (plist-get change :start)
                                                     (plist-get change :old-end)))
            (list 'deletion (concat "Selection deleted. " (emacsvox-terminal--editor-row-text line)))))))
     ((and selection (not new-mode) (not (equal before after)))
      (when (and (eq (car (last keys)) ?o) (not (equal before after)))
        (setq emacsvox-terminal--vim-anchor (emacsvox-terminal--vim-selection-position from before)))
      (let* ((rows (emacsvox-terminal--vim-selected-rows new to))
             (position (emacsvox-terminal--vim-selection-position to after))
             (extent (emacsvox-terminal--vim-selection mode position rows to)))
        (when extent
          (list 'navigation
                (if (and rows (<= (length rows) 2)
                         emacsvox-terminal--vim-anchor
                         (< (abs (- (nth 1 position) (nth 1 emacsvox-terminal--vim-anchor))) 2)
                         (<= (apply #'+ (mapcar #'length rows)) 48))
                    (concat extent ", " (string-join (mapcar #'emacsvox-terminal--vim-selection-row-text rows) ". "))
                  extent)))))
     ((and new-mode (not (or mode prompt)) (memq (car keys) '(escape 3)) (cdr keys))
      ;; Vim can wait for the next key before interpreting Escape.
      ;; Leaving Insert can move left by itself.  Require a verified row
      ;; motion before consuming the following keys in this repaint.
      (when-let* ((motion (emacsvox-terminal--vim-motion (cdr keys) old new before after from to))
                  ((eq (car motion) 'row)))
        (list 'row (cdr motion))))
     ((and (not selection) (not new-mode))
      (if-let* ((edit (emacsvox-terminal--vim-edit keys old new before after typing to)))
          (if (consp edit) edit (list 'edit edit))
        (when (or (not typing)
                  (memq (car (last keys)) '(C-left C-right))
                  (and (not prompt) (memq (car (last keys)) '(left right up down))))
          (when-let* ((motion (emacsvox-terminal--vim-motion keys old new before after from to)))
            (list (car motion) (cdr motion)))))))))

(defun emacsvox-terminal--vim-submitted-command (from keys)
  "Return the Ex command submitted by KEYS from the displayed prompt FROM."
  (when (eq (car (last keys)) 'return)
    (let ((input (butlast keys)) (prompt (plist-get from :prompt)))
      (when (and (cl-every #'characterp input)
                 (or (eq prompt ?:) (and (not prompt) (eq (car input) ?:))))
        (string-trim (substring (concat (and prompt (plist-get from :command))
                                        (apply #'string input)) 1))))))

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

(defun emacsvox-terminal--vim-destination (keys command from to screen after)
  "Describe a visible destination reached with KEYS or submitted COMMAND.
FROM and TO describe the footers.  AFTER is the cursor on SCREEN."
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
                            (and emacsvox-terminal--vim-origin
                                 (not (equal after (emacsvox-terminal--vim-point emacsvox-terminal--vim-origin)))))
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

(defun emacsvox-terminal--vim-resolve (baseline screen diff automatic now bell-at)
  "Return ordered observations for a Vim repaint from BASELINE to SCREEN.
Use DIFF, time NOW and the last bell at BELL-AT to evaluate pending keys.
AUTOMATIC permits unsolicited messages."
  (when (> now emacsvox-terminal--vim-deadline)
    (emacsvox-terminal--vim-clear-input))
  (let* (results
         (keys emacsvox-terminal--vim-keys)
         (old (or emacsvox-terminal--vim-origin baseline))
         (from (emacsvox-terminal--vim-status old)) (to (emacsvox-terminal--vim-status screen))
         (previous (if (eq old baseline) from (emacsvox-terminal--vim-status baseline)))
         (prior-message (plist-get previous :message))
         (mode (plist-get to :mode)) (prior-mode (plist-get previous :mode))
         (prompt (plist-get to :prompt))
         (command (and keys (not prompt) (emacsvox-terminal--vim-submitted-command from keys)))
         (after (emacsvox-terminal--vim-point screen to))
         ;; Vim can print the help filename before it draws and enters the split.
         (opening-help (and command (string-match-p (rx string-start (or "h" "help") (or blank string-end)) command)
                            after (= (plist-get after :row) (emacsvox-terminal--vim-status-index screen))
                            (not (plist-get to :message))))
         (message (or (plist-get to :message)
                      (and command (string-match-p (rx string-start (or "set" "setlocal" "setglobal")
                                                       (+ blank) (+ (or alnum "_")) "?" string-end) command)
                           (string-match-p (rx string-start (* blank) (+ (or alnum "_"))
                                               (optional "=" (* nonl)) string-end) (plist-get to :text))
                           (string-trim (plist-get to :text)))
                      (and after keys (not (or prompt mode opening-help))
                           (emacsvox-terminal--vim-destination keys command from to screen after))))
         (submitted (and (memq 'return keys) (not prompt)
                         (or (plist-get from :prompt)
                             (and (memq (car keys) '(?: ?/ ??))
                                  (or message (plist-get to :command) (plist-get to :search))))))
         (before (and keys (emacsvox-terminal--vim-point old from)))
         (same-display (and before after (equal (plist-get old :size) (plist-get screen :size))
                            (eq (plist-get old :alternate-screen) (plist-get screen :alternate-screen))))
         (compatible (and same-display
                          (equal (plist-get before :window) (plist-get after :window))))
         (wrapped-search
          (and compatible (not (or mode prompt)) (emacsvox-terminal--vim-search-p keys from)
               (member message '("search hit BOTTOM, continuing at TOP" "search hit TOP, continuing at BOTTOM"))))
         (announcement
          (cond
           ((and message (not (equal message prior-message))
                 ;; A resize can hide a result above its continuation prompt.
                 (not (and (null keys) (plist-get diff :size-changed) prior-message
                           (equal message (plist-get to :blocking))
                           (string-suffix-p (concat ". " message) prior-message)))
                 (not (and prior-message (string-prefix-p (concat message ". ") prior-message))))
            (if (plist-get to :pager) message (emacsvox-terminal--editor-row-text message)))
           ((and (plist-get from :confirmation) (not (plist-get to :confirmation))
                 (memq (car (last keys)) '(?q escape ?y ?n ?a ?l)))
            (if (memq (car (last keys)) '(?q escape)) "Substitution stopped" "Substitution finished"))
           ((and (plist-get to :recording) (not (equal (plist-get to :recording) (plist-get previous :recording))))
            (concat "Recording register " (plist-get to :recording)))
           ((and (plist-get previous :recording) (not (plist-get to :recording))
                 (eq (car (last keys)) ?q) (not (or mode prompt)))
            "Recording stopped")
           ((and mode (not (equal mode prior-mode))) (concat mode " mode"))
           ((and prompt (not (eq prompt (plist-get previous :prompt))))
            (if (= prompt ?:) "Command" (if (= prompt ??) "Search backward" "Search forward")))
           ((and prior-mode (not mode) (not prompt)
                 (or (memq 'escape keys) (memq 3 keys)
                     (and (string-match-p "\\`\\(?:Visual\\|Select\\)" prior-mode)
                          (memq (car (last keys)) '(?v ?V ?y ?d ?x ?p ?P)))))
            "Normal mode")))
         (same-match (and emacsvox-terminal--vim-awaiting-match compatible
                          (not (or prompt mode (and message (not wrapped-search))))
                          (equal (plist-get from :ruler) (plist-get to :ruler))
                          (= (plist-get before :row) (plist-get after :row))
                          (= (plist-get before :column) (plist-get after :column))))
         (feedback (if emacsvox-terminal--vim-awaiting-match
                       (when (and same-match (not (string-empty-p (string-trim (plist-get after :line)))))
                         (list 'row (emacsvox-terminal--editor-navigation-line after)))
                     (or (when wrapped-search
                           (cond ((emacsvox-terminal--vim-search-ready-p (plist-get after :line) from to)
                                  (list 'navigation (concat message ". " (emacsvox-terminal--editor-navigation-line after))))
                                 ((plist-get to :ruler)
                                  (list 'match-location (format "%s. Match on line %d" message
                                                                (car (plist-get to :ruler)))))))
                         (and after (plist-get to :ruler) (not (or mode prompt message))
                              (not same-display) (emacsvox-terminal--vim-resuming-p now)
                              (list 'row (emacsvox-terminal--editor-navigation-line after)))
                         (and same-display (not mode) (not prompt) (not (and announcement message))
                              (emacsvox-terminal--vim-window-switch keys before after))
                         (and compatible (not (or (plist-get from :confirmation) (plist-get to :confirmation)))
                              (not (and announcement message))
                              (emacsvox-terminal--vim-feedback keys old screen before after from to bell-at)))))
         ;; A new navigation request interrupts an earlier mode announcement.
         ;; Combine them for speech while keeping the row and status distinct for review.
         (row-mode (and (eq (car feedback) 'row) prior-mode (not (or mode message)) announcement))
         (remaining (cond ((and emacsvox-terminal--vim-quitting (not (or message mode))
                                (or prompt (not (plist-get to :ruler)))) keys)
                          ((eq (car feedback) 'match-location) keys)
                          ;; A peer may deliver a separate redraw for each arrow.
                          ((and (memq (car feedback) '(navigation character row))
                                (cdr keys) (emacsvox-terminal--vim-word-arrows-p keys))
                           (cdr keys))
                          (feedback (nth 2 feedback))
                          ((or submitted (and announcement message)) (cdr (memq 'return keys)))
                          (announcement (emacsvox-terminal--vim-after-entry keys mode prompt (plist-get to :command))))))
    (emacsvox-terminal--vim-observe-keywords command from to keys now)
    (cond ((or mode prompt (plist-get to :confirmation) (eq (car feedback) 'echo))
           (setq emacsvox-terminal--vim-normal-evidence nil))
          ((or feedback submitted (plist-get to :recording) (equal announcement "Normal mode")
               (equal announcement "Recording stopped"))
           (setq emacsvox-terminal--vim-normal-evidence t)))
    (unless (equal mode prior-mode)
      (let ((selecting (rx string-start (or "Visual" "Select"))))
        (cond
         ((and prior-mode (string-match-p selecting prior-mode)
               (not (and mode (string-match-p selecting mode))))
          (setq emacsvox-terminal--vim-last-selection
                (when-let* ((anchor emacsvox-terminal--vim-anchor)
                            (point (emacsvox-terminal--vim-point baseline previous)))
                  (list prior-mode (emacsvox-terminal--vim-selection-position previous point) anchor))
                emacsvox-terminal--vim-anchor nil))
         ((and after mode (string-match-p selecting mode)
               (not (and prior-mode (string-match-p selecting prior-mode))))
          (let ((position (emacsvox-terminal--vim-selection-position to after)))
            (setq emacsvox-terminal--vim-anchor
                  (if (equal (last keys 2) '(?g ?v))
                      (pcase emacsvox-terminal--vim-last-selection
                        (`(,(pred (equal mode)) ,(pred (equal position)) ,anchor) anchor))
                    position)))))))
    (when (and announcement (or automatic keys) (not row-mode) (not (and wrapped-search feedback)))
      (when-let* ((automatic) (reply (emacsvox-terminal--vim-shell-output screen (plist-get to :continue-row) command now)))
        (push (list 'output 'editor reply) results))
      (let ((content
             (if (and message prior-message (string-prefix-p (concat prior-message ". ") message))
                 (substring message (+ 2 (length prior-message))) announcement))
            (kind
             (cond
              ((and (equal mode "Insert") (not prior-mode) compatible
                    (memq (car (emacsvox-terminal--vim-command-tail keys)) '(?o ?O))
                    (or (/= (plist-get before :row) (plist-get after :row))
                        (not (equal (plist-get old :rows) (plist-get screen :rows)))))
               'line-created)
              ((and (plist-get to :recording) (not (plist-get previous :recording))) 'recording)
              ((and (plist-get previous :recording) (not (plist-get to :recording))) 'recording-ended)
              ((and mode (string-prefix-p "Visual" mode) (not prior-mode)) 'selection-start)
              (t 'status))))
        (push (list kind 'editor content) results)))
    (when feedback
      (let ((kind (car feedback)) (value (cadr feedback)))
        (pcase kind
          ('file-boundary (setq emacsvox-terminal--vim-last-boundary (cons value screen)))
          ('match-location (setq emacsvox-terminal--vim-awaiting-match t)))
        (push (append (list kind 'editor value)
                      (pcase kind
                        ((or 'echo 'file-boundary) (list after))
                        ('row (list after (car (plist-get to :ruler)) row-mode))))
              results)))
    (cond
     (opening-help)
     (remaining
      (setq emacsvox-terminal--vim-keys remaining emacsvox-terminal--vim-origin screen))
     (emacsvox-terminal--vim-quitting (emacsvox-terminal--vim-clear-input))
     ((and emacsvox-terminal--vim-awaiting-match (not same-match)) (emacsvox-terminal--vim-clear-input))
     ((and compatible (not announcement) (not feedback)
           (emacsvox-terminal--vim-search-p keys from)
           (not (emacsvox-terminal--vim-search-ready-p (plist-get after :line) from to))))
     ((or feedback announcement submitted (and keys (or (not compatible) (not (equal before after)))))
      (emacsvox-terminal--vim-clear-input)))
    (list :outcome (cond (results 'results) (emacsvox-terminal--vim-keys 'waiting) (t 'quiet))
          :status announcement :results (nreverse results))))

(provide 'emacsvox-terminal-vim)
;;; emacsvox-terminal-vim.el ends here
