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

;; Own pending keys, time limits and the order of feedback for Vim.
;; Let the command, motion, edit and window readers interpret evidence
;; from the same pair of redacted displays.

;;; Code:

(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-vim-command)
(require 'emacsvox-terminal-vim-motion)
(require 'emacsvox-terminal-vim-edit)
(require 'emacsvox-terminal-vim-window)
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
(defvar-local emacsvox-terminal--vim-keyword-query-until nil
  "Deadline for the displayed value of a submitted local iskeyword query.")

(defun emacsvox-terminal--vim-clear-input ()
  "Discard keys and their original screen."
  (setq emacsvox-terminal--vim-keys nil emacsvox-terminal--vim-origin nil
        emacsvox-terminal--vim-awaiting-match nil emacsvox-terminal--vim-quitting nil
        emacsvox-terminal--vim-quiet-announced nil emacsvox-terminal--vim-deadline 0.0))

(defun emacsvox-terminal--vim-clear-state ()
  "Forget all keyboard and selection evidence for this terminal."
  (emacsvox-terminal--vim-clear-input)
  (emacsvox-terminal--vim-forget-selection 'all)
  (emacsvox-terminal--vim-clear-tabs)
  (emacsvox-terminal--vim-clear-motion)
  (setq emacsvox-terminal--vim-normal-evidence nil
        emacsvox-terminal--vim-shell-command-until nil emacsvox-terminal--vim-keyword-query-until nil))

(defun emacsvox-terminal--vim-interpret (event count screen now)
  "Remember COUNT copies of EVENT delivered at SCREEN at time NOW."
  (setq emacsvox-terminal--vim-shell-command-until nil emacsvox-terminal--vim-keyword-query-until nil)
  (unless (memq event '(?g ?G)) (emacsvox-terminal--vim-remember-boundary))
  (when (or emacsvox-terminal--vim-awaiting-match emacsvox-terminal--vim-quitting
            emacsvox-terminal--vim-quiet-announced
            (> now emacsvox-terminal--vim-deadline)
            (emacsvox-terminal--vim-new-command-p event emacsvox-terminal--vim-keys screen)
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
      (when (and emacsvox-terminal--vim-normal-evidence (emacsvox-terminal--vim-entering-insert-p key emacsvox-terminal--vim-keys))
        (setq emacsvox-terminal--vim-normal-evidence nil))
      (when (memq key '(return ?Z ?Q))
        (let ((from (emacsvox-terminal--vim-status emacsvox-terminal--vim-origin)))
          (setq emacsvox-terminal--vim-quitting (emacsvox-terminal--vim-quit-command-p from emacsvox-terminal--vim-keys))
          (when-let* (((eq key 'return)) ((not (plist-get from :mode)))
                      (command (emacsvox-terminal--vim-submitted-command from emacsvox-terminal--vim-keys)))
            (pcase (emacsvox-terminal--vim-command-wait command)
              ('shell (setq emacsvox-terminal--vim-shell-command-until emacsvox-terminal--vim-deadline))
              ('keywords (setq emacsvox-terminal--vim-keyword-query-until emacsvox-terminal--vim-deadline))))))))))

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
        :unchanged (and emacsvox-terminal--vim-keys (emacsvox-terminal--vim-unchanged-input-p emacsvox-terminal--vim-keys))
        :resuming (emacsvox-terminal--vim-resuming-p now)
        :temporary (and emacsvox-terminal--vim-shell-command-until (<= now emacsvox-terminal--vim-shell-command-until))))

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
              (emacsvox-terminal--vim-remember-boundary result screen)
              (emacsvox-terminal--vim-clear-input)
              (list 'file-boundary 'editor result (emacsvox-terminal--vim-point screen))))
           ((eq result 'yank)
            (let* ((origin emacsvox-terminal--vim-origin)
                   (from (emacsvox-terminal--vim-status origin)) (to (emacsvox-terminal--vim-status screen))
                   (point (emacsvox-terminal--vim-point screen to)))
              (when-let* (((equal (plist-get origin :size) (plist-get screen :size)))
                          ((eq (plist-get origin :alternate-screen) (plist-get screen :alternate-screen)))
                          (point)
                          (feedback (emacsvox-terminal--vim-yank-feedback
                                     keys point point from to emacsvox-terminal--vim-normal-evidence)))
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

(defun emacsvox-terminal--vim-selected-rows (screen &optional status)
  "Return the selection on SCREEN with the recorded anchor and optional STATUS."
  (emacsvox-terminal--vim-selection-rows screen status emacsvox-terminal--vim-anchor))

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
      (when-let* ((result (emacsvox-terminal--vim-replay-result
                           (emacsvox-terminal--vim-replay-label keys) old new before after from to)))
        (list 'edit result)))
     ((and (not (or typing selection new-mode (plist-get from :prompt)))
           (emacsvox-terminal--vim-yank-feedback keys before after from to emacsvox-terminal--vim-normal-evidence)))
     ((and new-mode (not mode) (memq (car (last keys)) '(?y ?d ?x))
           (string-prefix-p "Visual" (or (plist-get from :mode) "")))
      (emacsvox-terminal--vim-visual-edit (car (last keys)) old after))
     ((and selection (not new-mode) (not (equal before after)))
      (emacsvox-terminal--vim-selection-move keys new before after from to mode))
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
         (opening-help (emacsvox-terminal--vim-opening-help-p command after screen to))
         (message (or (plist-get to :message)
                      (emacsvox-terminal--vim-option-report command to)
                      (and after keys (not (or prompt mode opening-help))
                           (emacsvox-terminal--vim-destination
                            keys command from to screen after emacsvox-terminal--vim-origin))))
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
         (announcement (emacsvox-terminal--vim-announcement keys diff previous from to message))
         (same-match (and emacsvox-terminal--vim-awaiting-match compatible
                          (not (or prompt mode (and message (not wrapped-search))))
                          (equal (plist-get from :ruler) (plist-get to :ruler))
                          (= (plist-get before :row) (plist-get after :row))
                          (= (plist-get before :column) (plist-get after :column))))
         (feedback (if emacsvox-terminal--vim-awaiting-match
                       (when (and same-match (not (string-empty-p (string-trim (plist-get after :line)))))
                         (list 'row (emacsvox-terminal--editor-navigation-line after)))
                     (or (and wrapped-search
                              (emacsvox-terminal--vim-wrapped-match message after from to))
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
    (pcase (emacsvox-terminal--vim-observe-keywords
            command from to keys
            (and emacsvox-terminal--vim-keyword-query-until (< now emacsvox-terminal--vim-keyword-query-until)))
      ('buffer (emacsvox-terminal--vim-forget-selection))
      ('updated (setq emacsvox-terminal--vim-keyword-query-until nil)))
    (cond ((or mode prompt (plist-get to :confirmation) (eq (car feedback) 'echo))
           (setq emacsvox-terminal--vim-normal-evidence nil))
          ((or feedback submitted (plist-get to :recording) (equal announcement "Normal mode")
               (equal announcement "Recording stopped"))
           (setq emacsvox-terminal--vim-normal-evidence t)))
    (emacsvox-terminal--vim-update-selection keys baseline previous to after)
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
          ('file-boundary (emacsvox-terminal--vim-remember-boundary value screen))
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
