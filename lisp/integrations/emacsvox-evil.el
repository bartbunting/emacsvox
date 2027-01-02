;;; emacsvox-evil.el --- Speech-enable EVIL  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop evil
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
;; EVIL ==  VIM In Emacs
;; This is work-in-progress and is not complete.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)
(require 'emacsvox-advice-completion)
(require 'emacsvox-advice-search)
(require 'emacsvox-advice-windows)
(autoload 'emacsvox--speak-navigation-character "emacsvox-advice")

;;;  Map Faces:

(voice-setup-add-map
 '(
   (evil-ex-commands voice-bolden)
   (evil-ex-info voice-monotone-extra)
   (evil-ex-lazy-highlight voice-animate)
   (evil-ex-search voice-bolden-and-animate)
   (evil-ex-substitute-matches voice-lighten)
   (evil-ex-substitute-replacement voice-smoothen)))

;;;  Interactive Commands:

(defvar emacsvox-evil--advice nil
  "Current Evil targets and their native advice functions.")
(setq emacsvox-evil--advice nil)

(defun emacsvox-evil--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          ;; An operator calls its motion interactively to compute a range.
          (when (and (ems-interactive-p ',target)
                     (not (eq (bound-and-true-p evil-state) 'operator)))
            (,feedback))))
      (push (list target :after advice-function) emacsvox-evil--advice))))

;;;  Switching Buffers:

(defun emacsvox-evil--mode-line-feedback ()
  "Speak the mode line after switching Evil buffers."
  (emacsvox-speak-mode-line))

(emacsvox-evil--register-after-group
 '(evil-next-buffer evil-prev-buffer)
 #'emacsvox-evil--mode-line-feedback)

;;;  Structured  Motion:

(declare-function emacsvox-speak--line-object "emacsvox-speak")
(defvar emacsvox-speak--passage-icon)
(defvar emacsvox-speak--word-navigation-p)

(defun emacsvox-evil--read-line (&optional icon hint)
  "Keep ICON and a trailing HINT together with the active reader's line.
Markdown and Agent Shell supply their own text, facts and objects.
Let the ordinary reader keep its line conditions and point cues."
  (let* ((emacsvox-aural-module (or emacsvox-aural-module 'evil))
         (buffer (current-buffer))
         (line (list 'evil 'line (line-beginning-position)))
         (submit (symbol-function 'emacsvox-aural-submit))
         (actions (symbol-function 'emacsvox-aural-submit-actions)))
    (cl-labels
        ((present (text options)
           (when (and icon (eq buffer (current-buffer))
                      (eq (or (plist-get options :occasion)
                              emacsvox-aural-submission-occasion) 'navigation))
             (setq options (plist-put options :compatibility-actions
                                      (cons (emacsvox-aural-compatibility-icon icon)
                                            (plist-get options :compatibility-actions)))
                   icon nil)
             (when hint
               (setq text (if text (concat text " " hint) hint))))
           (if text
               (apply submit
                      (if (and (eq buffer (current-buffer))
                               (eq (plist-get options :module) 'evil)
                               (eq (plist-get options :occasion) 'navigation))
                          (emacsvox-speak--line-object text line)
                        text)
                      options)
             (apply actions options))))
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options) (present text options)))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest options) (present nil options))))
        (emacsvox-speak-line)))))

(defun emacsvox-evil--selected-line-feedback ()
  "Speak the selected Evil line."
  (emacsvox-evil--read-line 'select-object))

(emacsvox-evil--register-after-group
 '(evil-beginning-of-line evil-end-of-line evil-ret
   evil-window-top evil-window-middle evil-window-bottom)
 #'emacsvox-evil--selected-line-feedback)

;; we want the next set to be a little less noisy and not play
;; auditory icons when they execute
(defun emacsvox-evil--line-feedback ()
  "Speak the current line."
  (emacsvox-evil--read-line))

(emacsvox-evil--register-after-group
 '(evil-next-line evil-previous-line
   evil-scroll-line-to-top evil-scroll-line-to-top-first-non-blank
   evil-scroll-line-to-center evil-scroll-line-to-center-first-non-blank
   evil-scroll-line-to-bottom evil-scroll-line-to-bottom-first-non-blank)
 #'emacsvox-evil--line-feedback)

;; read visual lines when moving in visual lines 
(defun emacsvox-evil--visual-line-feedback ()
  "Speak the current visual line."
  (let ((emacsvox-aural-module (or emacsvox-aural-module 'evil)))
    (emacsvox-speak-visual-line)))

(emacsvox-evil--register-after-group
 '(evil-next-visual-line evil-previous-visual-line)
 #'emacsvox-evil--visual-line-feedback)

(defun emacsvox-evil--large-movement-feedback ()
  "Speak after a large Evil movement."
  (let ((emacsvox-show-point t))
    (emacsvox-evil--read-line 'large-movement)))

(emacsvox-evil--register-after-group
 '(evil-goto-mark evil-goto-mark-line
   evil-goto-definition evil-goto-first-line evil-goto-line
   evil-forward-section-begin evil-forward-section-end
   evil-backward-paragraph evil-forward-paragraph
   evil-backward-section-begin evil-backward-section-end
   evil-previous-open-paren evil-previous-match evil-next-match
   evil-next-line-first-non-blank evil-next-line-1-first-non-blank
   evil-next-close-paren evil-last-non-blank
   evil-jump-backward evil-jump-forward evil-jump-to-tag
   evil-forward-sentence-begin evil-first-non-blank
   evil-backward-sentence-begin)
 #'emacsvox-evil--large-movement-feedback)

(defun emacsvox-evil--scroll (target original &rest args)
  "Follow the window or point moved by TARGET when ORIGINAL runs with ARGS."
  (if (or (not (ems-interactive-p target))
          (eq (bound-and-true-p evil-state) 'operator))
      (apply original args)
    (let ((window (selected-window)) (start (window-start))
          (offset (window-vscroll nil t)) (pos (point)))
      (prog1 (apply original args)
        (when (eq window (selected-window))
          (cond
           ((or (/= start (window-start)) (/= offset (window-vscroll nil t)))
            (let ((emacsvox-aural-module (or emacsvox-aural-module 'evil))
                  (emacsvox-speak--passage-icon 'large-movement))
              (emacsvox-speak-current-window)))
           ;; On the last screen Evil can move point without scrolling.
           ((/= pos (point)) (emacsvox-evil--large-movement-feedback))))))))

(dolist (target '(evil-scroll-down evil-scroll-up
                  evil-scroll-page-down evil-scroll-page-up
                  evil-scroll-line-down evil-scroll-line-up
                  evil-scroll-bottom-line-to-top evil-scroll-top-line-to-bottom))
  (push (list target :around (apply-partially #'emacsvox-evil--scroll target))
        emacsvox-evil--advice))

;;;  Word Motion

(defun emacsvox-evil--word-feedback ()
  "Speak the current word after Evil word motion."
  (let ((emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-aural-module (or emacsvox-aural-module 'evil))
        (emacsvox-speak--word-navigation-p t))
    (emacsvox-speak-word)))

(emacsvox-evil--register-after-group
 '(evil-backward-word-begin evil-backward-word-end
   evil-forward-word-begin evil-forward-word-end)
 #'emacsvox-evil--word-feedback)

;;;  Char Motion :

(defun emacsvox-evil--character-feedback ()
  "Review the character at the destination of Evil motion."
  (let ((emacsvox-aural-submission-module 'evil))
    (emacsvox--speak-navigation-character
     (memq this-command '(evil-forward-char evil-backward-char)))))

(emacsvox-evil--register-after-group
 '(evil-backward-char evil-forward-char)
 #'emacsvox-evil--character-feedback)

(defun emacsvox-evil--horizontal-scroll (target original &rest args)
  "Follow the character or view reached by TARGET."
  (if (ems-interactive-p target)
      (emacsvox--horizontal-scroll 'evil original args)
    (apply original args)))

(dolist (target '(evil-scroll-left evil-scroll-right
                  evil-scroll-column-left evil-scroll-column-right
                  evil-scroll-start-column evil-scroll-end-column))
  (push (list target :around (apply-partially #'emacsvox-evil--horizontal-scroll target))
        emacsvox-evil--advice))

;;;  Deletion:

(cl-loop
 for target in '(evil-delete-char evil-delete-backward-char evil-delete-line evil-delete)
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest args)
     ,(format "Report the text removed by `%s' after the edit succeeds." target)
     (let ((emacsvox-aural-submission-module 'evil))
       (emacsvox--deletion-around
        ',target original args (when (eq (nth 2 args) 'block) "\n")))))
 (push (list target :around advice-function) emacsvox-evil--advice))

;;;  Pasting:

(declare-function emacsvox--present-yank "emacsvox-advice" (rows &optional module))

(defun emacsvox-evil--insert-paste (original count register handler)
  "Keep explicit speech marks on the copies ORIGINAL pastes with COUNT.
Read REGISTER or the kill ring only when Evil does.  An expression
register or a clipboard import can have side effects.  Visual paste
delegates to the same commands after deleting its selection."
  (if (eq (bound-and-true-p evil-state) 'visual)
      (funcall original count register handler)
    (let* ((buffer (current-buffer))
           (reader (if register 'evil-get-register 'current-kill))
           (read-value (symbol-function reader))
           (paste (symbol-function 'insert-for-yank))
           source mask)
      ;; Evil removes all properties from its local copy before a
      ;; character paste.  Keep its editing and transform functions intact.
      (cl-letf (((symbol-function reader)
                 (lambda (&rest args)
                   (let ((value (apply read-value args)))
                     (when (and (not source) (eq buffer (current-buffer)) (stringp value))
                       (setq source value mask (emacsvox-aural--mask-passwords value)))
                     value)))
                ((symbol-function 'insert-for-yank)
                 (lambda (text)
                   (if (or (not source) (not (eq buffer (current-buffer)))
                           (not (equal source text))
                           (text-property-not-all 0 (length text) 'yank-handler nil text))
                       (funcall paste text)
                     (let ((start (point)))
                       (prog1 (funcall paste text)
                         (when (and (eq buffer (current-buffer)) (< start (point)))
                           (emacsvox--protect-insertion source mask start (point))
                           (emacsvox--restore-inserted-voices start (point) source))))))))
        (funcall original count register handler)))))

(defvar emacsvox-evil--block-row nil
  "While Evil pads a block, wait for the row it prepares for insertion.")

(defun emacsvox-evil--paste-around (original count &optional register handler)
  "Report what ORIGINAL pastes with COUNT, REGISTER and HANDLER.
Line and block handlers move point after pasting.  Follow the actual
insertions through any removal of a trailing newline.  Leave Evil's
markers, selection and cursor intact."
  (if (not (cl-some #'ems-interactive-p
                    '(evil-paste-before evil-paste-after
                      evil-paste-before-cursor-after evil-paste-after-cursor-after)))
      (emacsvox-evil--insert-paste original count register handler)
    (let* ((buffer (current-buffer))
           (insert-text (symbol-function 'insert-for-yank))
           rows
           (record
            (lambda (start end old)
              (when (and (eq buffer (current-buffer)) (zerop old) (< start end)
                         (or (null emacsvox-evil--block-row)
                             (and (stringp emacsvox-evil--block-row)
                                  (equal emacsvox-evil--block-row
                                         (buffer-substring-no-properties start end)))))
                (when emacsvox-evil--block-row
                  (setq emacsvox-evil--block-row 'waiting))
                (if (and rows (= start (nth 2 (car rows))))
                    (set-marker (nth 2 (car rows)) end)
                  (push (list nil (copy-marker start) (copy-marker end)) rows))))))
      ;; Only watch the insertion, excluding visual deletion and any
      ;; side effects from evaluating a register or reading the clipboard.
      (cl-letf (((symbol-function 'insert-for-yank)
                 (lambda (text)
                   (let ((emacsvox-evil--block-row
                          (and (> (length text) 0)
                               (eq (car-safe (get-text-property 0 'yank-handler text))
                                   'evil-yank-block-handler)
                               'waiting))
                         (after-change-functions (cons record after-change-functions)))
                     (funcall insert-text text)))))
        (prog1 (emacsvox-evil--insert-paste original count register handler)
          (when (eq buffer (current-buffer))
            (let ((pieces (cl-loop for (_ start end) in (nreverse rows)
                                   when (<= (point-min) start end (point-max))
                                   collect (list nil (marker-position start)
                                                 (marker-position end)))))
              (save-mark-and-excursion
                (set-marker (mark-marker) (or (cadar pieces) (point)))
                (when pieces (goto-char (nth 2 (car (last pieces)))))
                (emacsvox--present-yank pieces 'evil)))))))))

(dolist (target '(evil-paste-before evil-paste-after))
  (push (list target :around #'emacsvox-evil--paste-around) emacsvox-evil--advice))

(defun emacsvox-evil--filter-paste (original text)
  "Retain speech marks on the line or block row filtered by ORIGINAL.
Evil has already determined the exact TEXT to insert, including
repetitions and trimmed padding.  Its final cursor position does
not delimit this text."
  (let ((source (emacsvox--plain-yank-choice text))
        (size (length text)))
    (prog1 (funcall original text)
      (dolist (property '(emacsvox-aural--password-source personality))
        (let ((pos 0))
          (while (setq pos (text-property-not-all pos size property nil source))
            (let ((next (next-single-property-change pos property source size)))
              (put-text-property pos next property (get-text-property pos property source) text)
              (emacsvox--overlay-nonsticky pos next (list property) text)
              (setq pos next)))))
      ;; Evil has already added any padding to the left of a block.
      (when emacsvox-evil--block-row (setq emacsvox-evil--block-row text))
      (when (memq emacsvox--yank-handler '(evil-yank-line-handler evil-yank-block-handler))
        (setq emacsvox--yank-handler 'protected)))))

(push '(evil-remove-yank-excluded-properties :around emacsvox-evil--filter-paste)
      emacsvox-evil--advice)

;;;  Searching:
(defvar evil-ex-search-history)
(defvar evil-ex-search-pattern)
(defvar evil-ex-search-match-beg)
(defvar evil-ex-search-match-end)
(defvar evil-search-forward-history)
(defvar evil-search-backward-history)
(declare-function evil-ex-pattern-regex "evil-search" (pattern))

(defun emacsvox-evil--ex-query ()
  "Return the latest Ex search, including a pattern set outside the prompt."
  (or (car evil-ex-search-history)
      (and evil-ex-search-pattern (evil-ex-pattern-regex evil-ex-search-pattern))))

(defvar emacsvox-evil--search-word nil
  "Word with its speech marks, or `find' while Evil is locating it.")

(defun emacsvox-evil--find-word (original forward thing)
  "Keep speech marks from the THING that ORIGINAL finds looking FORWARD."
  (let ((result (funcall original forward thing)))
    (when (and result (eq emacsvox-evil--search-word 'find))
      (save-match-data
        (save-excursion
          (goto-char (cdr result))
          (when-let* ((bounds (bounds-of-thing-at-point thing))
                      (copy (emacsvox--protect-choice-text
                             (car result) (car bounds) (cdr bounds)))
                      ((not (eq copy (car result)))))
            (setq emacsvox-evil--search-word copy)))))
    result))

(push '(evil--find-thing :around emacsvox-evil--find-word) emacsvox-evil--advice)

(defun emacsvox-evil--pattern-copy (pattern word &optional repeat)
  "Carry speech marks from WORD to the pattern Evil made from it.
A REPEAT already contains the escapes.  Keep the search ring's own
case settings and the boundaries around a whole word."
  (let* ((quoted (if repeat word (regexp-quote word)))
         (pos (cond ((equal pattern quoted) 0)
                    (repeat nil)
                    ((equal pattern (concat "\\<" quoted "\\>")) 2)
                    ((equal pattern (concat "\\_<" quoted "\\_>")) 3))))
    (if (not pos) pattern
      (let ((copy (copy-sequence pattern)))
        (pcase-dolist (`(,from ,to ,props) (object-intervals word))
          (let ((next (if repeat to
                        (+ pos (length (regexp-quote (substring word from to)))))))
            (dolist (prop '(emacsvox-aural--password-source personality))
              (when-let* ((value (plist-get props prop)))
                (put-text-property pos next prop value copy)))
            (setq pos next)))
        copy))))

(defun emacsvox-evil--word-search (ex original &rest args)
  "Keep marks in the history ORIGINAL updates for an EX or Isearch word search.
Evil may save the word selected by ARGS even if the search fails."
  (let ((emacsvox-evil--search-word 'find)
        (forward (if ex (eq (nth 1 args) 'forward) (car args))))
    (unwind-protect
        (apply original args)
      (when (stringp emacsvox-evil--search-word)
        (dolist (history (list (if forward evil-search-forward-history evil-search-backward-history)
                               (and ex evil-ex-search-history)))
          (when history
            (setcar history (emacsvox-evil--pattern-copy
                             (car history) emacsvox-evil--search-word))))))))

(dolist (target '(evil-search-word evil-ex-start-word-search))
  (push (list target :around (apply-partially #'emacsvox-evil--word-search
                                               (eq target 'evil-ex-start-word-search)))
        emacsvox-evil--advice))

(defvar emacsvox-evil--search-pattern nil
  "Last pattern tried during a search motion, or `pending' before the first try.")

(defun emacsvox-evil--run-pattern (ex original &rest args)
  "Preserve the pattern in search history and failures when ORIGINAL runs.
An EX search uses the current pattern.  Isearch strips properties from
the first of ARGS before updating the ring, even on a repeat."
  (let* ((raw (if ex (emacsvox-evil--ex-query) (car args)))
         (pattern (if (stringp emacsvox-evil--search-word)
                      (emacsvox-evil--pattern-copy raw emacsvox-evil--search-word)
                    raw)))
    (when (and emacsvox-evil--search-pattern (stringp pattern) (not (string-empty-p pattern)))
      ;; With a count, Isearch can rebuild the pattern at each intermediate
      ;; match.  Preserve marks from earlier steps of this same motion.
      (when (equal emacsvox-evil--search-pattern pattern)
        (setq pattern (emacsvox-evil--pattern-copy
                       pattern emacsvox-evil--search-pattern t)))
      (setq emacsvox-evil--search-pattern pattern))
    (if (not (and (stringp pattern)
                  (or (emacsvox-aural--marked-string-p pattern)
                      (text-property-not-all 0 (length pattern) 'personality nil pattern))))
        (apply original args)
      (condition-case data
          (if ex (apply original args)
            (unwind-protect
                (apply original (substring-no-properties pattern) (cdr args))
              (let ((ring (if (nth 2 args) regexp-search-ring search-ring))
                    (source (emacsvox--plain-yank-choice pattern)))
                (when (equal isearch-string pattern)
                  (setq isearch-string (emacsvox-evil--pattern-copy isearch-string source t)))
                (when (equal (car ring) pattern)
                  (setcar ring (emacsvox-evil--pattern-copy (car ring) source t))))))
        ((user-error search-failed)
         (when-let* ((text (cadr data)) ((stringp text))
                     (start (string-search pattern text)))
           (setq data (cons (car data)
                            (cons (concat (substring text 0 start) pattern
                                          (substring text (+ start (length pattern))))
                                  (cddr data)))))
         (signal (car data) (cdr data)))))))

(dolist (target '(evil-search evil-ex-search))
  (push (list target :around (apply-partially #'emacsvox-evil--run-pattern
                                               (eq target 'evil-ex-search)))
        emacsvox-evil--advice))

(defun emacsvox-evil--keep-query-marks ()
  "Keep marks when an Ex search is accepted from history or pasted."
  (let ((text (minibuffer-contents)))
    (setq-local minibuffer-allow-text-properties
                (or (emacsvox-aural--marked-string-p text)
                    (text-property-not-all 0 (length text) 'personality nil text)))))

(defun emacsvox-evil--prepare-query ()
  "Keep plain search entries plain and protect marked ones."
  (unless minibuffer-allow-text-properties
    (add-hook 'post-command-hook #'emacsvox-evil--keep-query-marks nil t)))

(push '(evil-ex-search-start-session :after emacsvox-evil--prepare-query)
      emacsvox-evil--advice)

(defun emacsvox-evil--incremental-search (original forward &rest args)
  "Skip pending feedback if ORIGINAL will repeat a FORWARD search at the start.
Evil moves to the beginning of the match and repeats if that would
leave point where the search began."
  (let* ((start (point)) (buffer (current-buffer))
         (emacsvox-isearch--continuing-p
          (lambda ()
            (and forward (eq buffer (current-buffer)) (/= start (point))
                 (equal start isearch-other-end) (not (string-empty-p isearch-string))))))
    (apply original forward args)))

(push '(evil-search-incrementally :around emacsvox-evil--incremental-search)
      emacsvox-evil--advice)

(defun emacsvox-evil--search-mask (pattern)
  "Return the marked offsets in PATTERN, accounting for Evil's word boundaries."
  (when (emacsvox-search--masked-p pattern)
    (let* ((inner (cond
                   ((and (string-prefix-p "\\<" pattern) (string-suffix-p "\\>" pattern))
                    (substring pattern 2 -2))
                   ((and (string-prefix-p "\\_<" pattern) (string-suffix-p "\\_>" pattern))
                    (substring pattern 3 -3))
                   (t pattern)))
           (word (replace-regexp-in-string "\\\\\\(.\\)" "\\1" inner)))
      (or (and (equal inner (regexp-quote word))
               (not (string-search "\n" word))
               (emacsvox-search--query-mask word))
          t))))

(defvar emacsvox-speak--line-highlight)
(defvar emacsvox-speak--reading-transform-function)

(defun emacsvox-evil--search (target original &rest args)
  "Read the final match of TARGET once after ORIGINAL returns with ARGS.
An operator uses the motion to determine its range.  A repeat without a
search history can return normally without attempting a search."
  (if (or (not (ems-interactive-p target)) (eq (bound-and-true-p evil-state) 'operator))
      (apply original args)
    (let ((emacsvox-evil--search-pattern 'pending))
      (prog1 (apply original args)
        (save-match-data
          (let* ((ex (string-prefix-p "evil-ex-" (symbol-name target)))
                 (query (if (memq target '(evil-ex-search-forward evil-ex-search-backward))
                            (emacsvox-evil--ex-query)
                          emacsvox-evil--search-pattern))
                 (start (if ex evil-ex-search-match-beg (match-beginning 0)))
                 (end (if ex evil-ex-search-match-end (match-end 0))))
            (when (and (stringp query) start end)
              (let ((emacsvox-show-point t)
                    (emacsvox-speak--line-highlight (list start end 'voice-bolden))
                    (emacsvox-speak--reading-transform-function
                     (emacsvox-search--reading-filter (emacsvox-evil--search-mask query))))
                (emacsvox-evil--read-line 'search-hit)))))))))

(dolist (target '(evil-search-next evil-search-previous
                  evil-search-word-forward evil-search-word-backward
                  evil-search-unbounded-word-forward evil-search-unbounded-word-backward
                  evil-ex-search-forward evil-ex-search-backward
                  evil-ex-search-next evil-ex-search-previous
                  evil-ex-search-word-forward evil-ex-search-word-backward
                  evil-ex-search-unbounded-word-forward evil-ex-search-unbounded-word-backward))
  (push (list target :around (apply-partially #'emacsvox-evil--search target))
        emacsvox-evil--advice))

;;;  Completion:

(cl-loop
 for target in
 '(evil-complete-next evil-complete-previous
   evil-complete-next-line evil-complete-previous-line)
 for method = (if (memq target '(evil-complete-next-line evil-complete-previous-line))
                  'hippie-expand 'dabbrev-expand)
 for advice-function =
 (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest args)
     ,(format "Call `%s' and speak the completed text." target)
     (emacsvox--expanding-completion-around ',target original args 'evil ',method)))
 (push (list target :around advice-function) emacsvox-evil--advice))

;;;  Marks:

(defun emacsvox--advice-evil-set-marker-after (char &rest _)
  "Speak after setting Evil marker CHAR."
  (when (ems-interactive-p 'evil-set-marker)
    (let ((emacsvox-show-point t))
      (emacsvox-evil--read-line 'mark-object (format "Marker %c" char)))))

(push '(evil-set-marker :after emacsvox--advice-evil-set-marker-after)
      emacsvox-evil--advice)

;;;  Update keymaps:

(defun emacsvox-evil-fix-emacsvox-prefix (keymap)
  "Keep the Evil command displaced by `emacsvox-prefix' reachable in KEYMAP."
  
  (when (keymapp keymap)
    (let ((orig (lookup-key keymap emacsvox-prefix)))
      ;; A numeric lookup means a shorter key is not a prefix.  An already
      ;; installed Emacsvox map must not become its own recovery command.
      (when (and orig (not (numberp orig)) (not (eq orig 'emacsvox-keymap)))
        (define-key keymap emacsvox-prefix  'emacsvox-keymap)
        (emacsvox-keymap--bind-recovery keymap orig)))))

(cl-declaim (special
             evil-normal-state-map evil-insert-state-map
             evil-visual-state-map evil-replace-state-map
             evil-operator-state-map evil-motion-state-map
             evil-evilified-state-map))

(eval-after-load
    "evil-maps"
  `(progn
     (mapc
      #'emacsvox-evil-fix-emacsvox-prefix
      (list
       evil-normal-state-map evil-insert-state-map
       evil-visual-state-map evil-replace-state-map
       evil-operator-state-map evil-motion-state-map))
     (emacsvox-keymap-recover-eol)))

(eval-after-load
    "evil-evilified-state"
  `(progn
     (mapc
      #'emacsvox-evil-fix-emacsvox-prefix
      (list
       evil-evilified-state-map))
     (emacsvox-keymap-recover-eol)))

;;;  State Hooks:

(defvar evil-next-state)
(defvar evil-previous-state)
(defvar evil-state)

(defun emacsvox-evil--announce-state (state cue words)
  "Present CUE together with WORDS for a change to STATE."
  (emacsvox-aural-submit-notification
   (propertize words emacsvox-aural-object-property (list 'evil 'state state))
   :module 'evil :occasion 'state-change :facts '(:events (state-changed))
   :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
   :compatibility-actions (list (emacsvox-aural-compatibility-icon cue))))

(defun emacsvox-evil-state-change-hook ()
  "State change feedback."
  ;; Evil temporarily changes state while running commands such as Help.
  (when (and (not (bound-and-true-p evil-no-display))
             evil-previous-state evil-next-state
             (not (eq evil-previous-state evil-next-state)))
    (emacsvox-evil--announce-state
     evil-next-state 'select-object
     (format "Changing state from %s to %s"
             evil-previous-state evil-next-state))))

(cl-loop
 for hook in
 '(
   evil-normal-state-exit-hook evil-insert-state-exit-hook
   evil-visual-state-exit-hook evil-replace-state-exit-hook
   evil-operator-state-exit-hook evil-motion-state-exit-hook)
 do
 (add-hook hook #'emacsvox-evil-state-change-hook))

(defun emacsvox--advice-evil-exit-emacs-state-around (original &rest args)
  "Confirm leaving Emacs state only if ORIGINAL with ARGS actually leaves it."
  (let ((leaving (and (ems-interactive-p 'evil-exit-emacs-state)
                      (eq evil-state 'emacs)
                      (not (bound-and-true-p evil-no-display)))))
    (prog1 (apply original args)
      (when (and leaving evil-state (not (eq evil-state 'emacs)))
        (emacsvox-evil--announce-state evil-state 'open-object "Leaving Emacs state.")))))

(push '(evil-exit-emacs-state :around
        emacsvox--advice-evil-exit-emacs-state-around)
      emacsvox-evil--advice)

(defun emacsvox-evil--install-advice ()
  "Install native advice after the optional Evil package loads."
  (dolist (entry emacsvox-evil--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'evil
  (emacsvox-evil--install-advice))

;;;  Additional Commands:

(defvar evil-mode)
(declare-function evil-mode "evil-core" (&optional flag))

(defun emacsvox-evil-toggle-evil ()
  "Interactively toggle evil-mode."
  (interactive)
  
  (cl-assert (locate-library "evil") nil "I see no evil!")
  (require 'evil)
  (evil-mode (if evil-mode -1 1))
  (emacsvox-icon (if evil-mode 'on 'off))
  (message "Turned %s evil-mode"
           (if evil-mode "on" "off")))

(provide 'emacsvox-evil)

;;; emacsvox-evil.el ends here
