;;; emacsvox-terminal-vim-command.el --- Recognise Vim commands and completions  -*- lexical-binding: t; -*-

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

;; Read supplied keys and command rows. Recognise counts, operators,
;; mode entry, submitted commands and completion results without changing
;; the pending input or the editor state.

;;; Code:

(require 'emacsvox-terminal-vim-display)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--vim-word-arrows-p (keys)
  "Whether KEYS contains only Control word arrows."
  (and keys (cl-every (lambda (key) (memq key '(C-left C-right))) keys)))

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

(defun emacsvox-terminal--vim-file-boundary (tail)
  "Return the buffer percentage requested by a plain gg or G in TAIL."
  (cond ((equal tail '(?g ?g)) 0) ((equal tail '(?G)) 100)))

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

(defun emacsvox-terminal--vim-replay-label (keys)
  "Name the replay requested by KEYS, including a repeat of the last macro."
  (let ((tail (emacsvox-terminal--vim-command-tail keys)))
    (while (and (characterp (car tail)) (<= ?0 (car tail) ?9)) (setq tail (cdr tail)))
    (when (and (eq (car tail) ?@) (length= tail 2) (characterp (cadr tail)))
      (cond ((eq (cadr tail) ?@) "Replay last macro")
            ((string-match-p (rx string-start (or alnum "\"") string-end) (string (cadr tail)))
             (format "Replay register %c" (cadr tail)))))))

(defun emacsvox-terminal--vim-unchanged-input-p (input)
  "Whether INPUT can finish without changing a cell."
  (let ((keys (emacsvox-terminal--vim-command-tail input)))
    (or (emacsvox-terminal--vim-file-boundary keys)
        (emacsvox-terminal--vim-yank-command keys)
        (member keys '((12) (?H) (?M) (?L) (9) (tab)))
        (and (eq (car keys) ?m) (length= keys 2)))))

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

(defun emacsvox-terminal--vim-submitted-command (from keys)
  "Return the Ex command submitted by KEYS from the displayed prompt FROM."
  (when (eq (car (last keys)) 'return)
    (let ((input (butlast keys)) (prompt (plist-get from :prompt)))
      (when (and (cl-every #'characterp input)
                 (or (eq prompt ?:) (and (not prompt) (eq (car input) ?:))))
        (string-trim (substring (concat (and prompt (plist-get from :command))
                                        (apply #'string input)) 1))))))

(defun emacsvox-terminal--vim-command-wait (command)
  "Identify the delayed reply a submitted Ex COMMAND can produce."
  (cond
   ((string-prefix-p "!" command) 'shell)
   ((string-match-p (rx string-start (or "set" "setl" "setlocal") (+ blank)
                        (or "iskeyword" "isk") (optional "?") string-end) command)
    'keywords)))

(defun emacsvox-terminal--vim-option-report (command to)
  "Return the option value in footer TO after a query in COMMAND."
  (and command (string-match-p (rx string-start (or "set" "setlocal" "setglobal")
                                   (+ blank) (+ (or alnum "_")) "?" string-end) command)
       (string-match-p (rx string-start (* blank) (+ (or alnum "_"))
                           (optional "=" (* nonl)) string-end) (plist-get to :text))
       (string-trim (plist-get to :text))))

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

(defun emacsvox-terminal--vim-announcement (keys diff previous from to message)
  "Identify command and mode changes for KEYS and DIFF.
PREVIOUS is the last footer. FROM and TO bracket the pending input.
MESSAGE is a candidate result, including a file or window name."
  (let ((prior-message (plist-get previous :message))
        (mode (plist-get to :mode)) (prior-mode (plist-get previous :mode))
        (prompt (plist-get to :prompt)))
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
      "Normal mode"))))

(defun emacsvox-terminal--vim-new-command-p (event keys screen)
  "Whether EVENT starts an Ex command after KEYS left SCREEN unchanged.
A search with just one match or a motion at a boundary can leave no repaint."
  (and (eq event ?:) keys screen
       (equal (emacsvox-terminal--vim-command-tail (append keys '(?:))) '(?:))
       (let ((state (emacsvox-terminal--vim-status screen)))
         (not (or (plist-get state :mode) (plist-get state :prompt))))))

(defun emacsvox-terminal--vim-entering-insert-p (key keys)
  "Whether KEY can start Insert at the end of KEYS even with mode labels hidden."
  (and (memq key '(?i ?I ?a ?A ?o ?O ?c ?C ?s ?S ?R))
       (eq key (car (emacsvox-terminal--vim-command-tail keys)))))

(provide 'emacsvox-terminal-vim-command)
;;; emacsvox-terminal-vim-command.el ends here
