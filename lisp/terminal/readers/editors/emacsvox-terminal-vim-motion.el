;;; emacsvox-terminal-vim-motion.el --- Track Vim words, folds, search and movement  -*- lexical-binding: t; -*-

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

;; Interpret movement from the delivered command and the old and new
;; screens. Retain only confirmed file boundaries and word settings. The
;; coordinator decides whether a reply to an earlier query is still due.

;;; Code:

(require 'emacsvox-terminal-vim-command)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--vim-keywords nil
  "Observed iskeyword entries and their character table for this Vim buffer.")
(defvar-local emacsvox-terminal--vim-last-boundary nil
  "Last confirmed file boundary and the screen where Vim reached it.")

(defun emacsvox-terminal--vim-remember-boundary (&optional percent screen)
  "Save the boundary at PERCENT in SCREEN.  With no arguments, forget it."
  (setq emacsvox-terminal--vim-last-boundary (and percent (cons percent screen))))

(defun emacsvox-terminal--vim-clear-motion ()
  "Forget file boundaries and local word definitions on leaving Vim."
  (setq emacsvox-terminal--vim-keywords nil emacsvox-terminal--vim-last-boundary nil))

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

(defun emacsvox-terminal--vim-observe-keywords (command from to keys query)
  "Apply COMMAND between FROM and TO, accepting a pending QUERY.
Return `buffer' when KEYS may have switched files, or `updated'
when Vim has supplied new word settings."
  (let* ((text (plist-get to :text))
         (ex (and (not (or (plist-get from :mode) (plist-get to :mode)))
                  (or (and query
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
      (setq emacsvox-terminal--vim-keywords nil)
      'buffer)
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
                 (setq emacsvox-terminal--vim-keywords (cons entries (emacsvox-terminal--vim-keyword-table entries)))
                 'updated))))))))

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

(defun emacsvox-terminal--vim-wrapped-match (message after from to)
  "Read the wrapped match at AFTER or give its line before the text arrives.
MESSAGE reports the wrap. FROM and TO supply the search pattern and ruler."
  (cond
   ((emacsvox-terminal--vim-search-ready-p (plist-get after :line) from to)
    (list 'navigation (concat message ". " (emacsvox-terminal--editor-navigation-line after))))
   ((plist-get to :ruler)
    (list 'match-location (format "%s. Match on line %d" message
                                  (car (plist-get to :ruler)))))))

(provide 'emacsvox-terminal-vim-motion)
;;; emacsvox-terminal-vim-motion.el ends here
