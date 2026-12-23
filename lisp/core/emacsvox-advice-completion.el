;;; emacsvox-advice-completion.el --- Core completion feedback   -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995, 1996, 1997 by T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speech, Advice, Spoken output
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

;; Completion, expansion and candidate speech for the core advice facade.
;; The facade retains advice installation, face maps and key bindings in their
;; established order.  Generated interactive wrappers delegate feedback here.

;;; Code:

(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'emacsvox-completion-field)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)

(declare-function emacsvox-speak--password-edit "emacsvox-speak-characters"
                  (position &optional insertion-end))

(defvar emacsvox--private-completion-source nil
  "Buffer whose completion provider may quote masked input in a message.")

(defvar emacsvox-advice-completion--provider nil
  "Buffer and completion function for this edit, then its result and choices.")

(defvar emacsvox-advice-completion--word-masks nil
  "Case variants with speech protection for the current expansion search.")

(defun emacsvox-advice-completion--protected-forms (word)
  "Keep marked letters on the case variants Dabbrev can use for WORD.
Changing case can strip properties or turn one letter into two.  Convert
the text up to each boundary to find the new position of the mark."
  (let ((runs (object-intervals (emacsvox-aural--mask-passwords word)))
        (plain (substring-no-properties word))
        forms)
    (dolist (convert '(downcase upcase capitalize))
      (let ((form (funcall convert plain)))
        (pcase-dolist (`(,from ,to ,props) runs)
          (when-let* ((kind (plist-get props 'emacsvox-aural--masked-password)))
            (put-text-property (length (funcall convert (substring plain 0 from)))
                               (length (funcall convert (substring plain 0 to)))
                               'emacsvox-aural--password-source kind form)))
        (push form forms)))
    forms))

(defun emacsvox-advice-completion--table ()
  "Return the active completion table without changing what a provider sees.
An in-buffer completion can supply its own table without setting
the minibuffer variable."
  (or minibuffer-completion-table
      (and (not (minibufferp))
           (eq (car emacsvox-advice-completion--provider) (current-buffer))
           (cadr emacsvox-advice-completion--provider))))

(defun emacsvox-advice-completion--observe-choices (original action items input predicate)
  "Keep the list ORIGINAL uses to complete INPUT with PREDICATE.
Only the try-completion ACTION can return a shared string.  Keep ITEMS
for this replacement so the provider never needs a second call."
  (if (not (and emacsvox-advice-completion--provider
                (eq (car emacsvox-advice-completion--provider) (current-buffer))
                (eq (cadr emacsvox-advice-completion--provider)
                    (emacsvox-advice-completion--table))
                (consp items) (not (functionp items))))
      (funcall original action items input predicate)
    (when (and emacsvox-advice-completion--word-masks
               (> (hash-table-count emacsvox-advice-completion--word-masks) 0))
      (setq items (mapcar (lambda (word)
                            (gethash word emacsvox-advice-completion--word-masks word))
                          items)))
    (let ((result (funcall original action items input predicate)))
      (when (and (null action) (stringp result))
        (setq emacsvox-advice-completion--provider
              (list (current-buffer) (emacsvox-advice-completion--table)
                    (copy-sequence result) items)))
      result)))

(defun emacsvox-advice-completion--pcomplete-display ()
  "Preview the PComplete list before Emacs waits for a key."
  (when (and (derived-mode-p 'completion-list-mode)
             (get-buffer-window (current-buffer)))
    (emacsvox-speak-completions-if-available)))

(defun emacsvox--advice-pcomplete-show-completions-around
    (original &rest arguments)
  "Report interactive PComplete listings while ORIGINAL displays them."
  (let ((temp-buffer-show-hook
         (if (memq ems--interactive-fn-name '(pcomplete pcomplete-list))
             (cons #'emacsvox-advice-completion--pcomplete-display temp-buffer-show-hook)
           temp-buffer-show-hook)))
    (ems-with-messages-silenced (apply original arguments))))

(defun emacsvox-advice-completion--concealed-source-p ()
  "Check whether live feedback could expose the current completion input."
  (apply #'emacsvox-aural--concealed-input-p (emacsvox-completion-field--source-bounds)))

(defun emacsvox-advice-completion--private-provider-p (start)
  "Check the input from START before a provider can quote it in an error.
The provider may fail before it supplies more precise completion bounds."
  (or (emacsvox-aural--protected-input-p)
      (emacsvox-aural--masked-completion-p start (point))))

(defun emacsvox--advice-pcomplete-around (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS and report an actual PComplete edit.
PComplete can return nil after inserting a partial match or a directory."
  (let* ((source (current-buffer))
         (protected (emacsvox-aural--concealed-input-p))
         (tick (buffer-chars-modified-tick))
         (start (save-excursion (skip-syntax-backward "^ >") (point)))
         (before (unless protected (buffer-substring-no-properties start (point))))
         (result (let ((emacsvox--private-completion-source
                        (and (emacsvox-advice-completion--private-provider-p start) source)))
                   (apply original arguments))))
    (when (and (ems-interactive-p 'pcomplete) (eq source (current-buffer))
               (/= tick (buffer-chars-modified-tick))
               (<= (point-min) start (1- (point)))
               (not (emacsvox-advice-completion--private-p protected t))
               (not (equal before (buffer-substring-no-properties start (point)))))
      (emacsvox-advice-completion--report-expansion
       (emacsvox-aural-source-substring start (point))
       'completion 'completion-input-updated 'complete))
    result))

(defmacro emacsvox-advice--define-completion-around-advice
    (targets helper)
  "Define native around advice using HELPER for each command in TARGETS."
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-around" target))))
            `(progn
               (defun ,function (original &rest arguments)
                 ,(format "Provide completion feedback for `%s'." target)
                 (,helper ',target original arguments))
               (advice-add
                ',target :around #',function '((name . emacsvox))))))
        targets)))

(defvar he-num)
(defvar he-string-beg)
(defvar he-string-end)
(defvar emacsvox-advice-completion--dabbrev-edit nil
  "Source buffer and snapshot of this command's Dabbrev substitution.")

(defun emacsvox-advice-completion--private-p (protected changed)
  "Check the original field PROTECTED and the result of a completion.
A CHANGED range supplies its own visibility.  A refusal quotes no input."
  (or (and changed (emacsvox-speak--password-edit (1- (point)) (point)))
      protected
      (emacsvox-aural--concealed-input-p)))

(defun emacsvox-advice-completion--folded-p (text)
  "Return non-nil when the whole result TEXT is still folded."
  (and (not (string-empty-p text))
       (not (text-property-any 0 (length text)
                               emacsvox-aural-source-invisible-property nil text))))

(defun emacsvox-advice-completion--report-expansion (text module event &optional icon)
  "Present expansion TEXT from MODULE with EVENT and compatibility ICON."
  (unless (emacsvox-advice-completion--folded-p text)
    (emacsvox-aural-submit
     text :module module :occasion 'state-change
     :facts (append (when (eq event 'completion-input-updated) '(:role candidate))
                    (list :events (list event)))
     :compatibility-actions
     (when icon (list (emacsvox-aural-compatibility-icon icon))))))

(declare-function emacsvox--extract-kill "emacsvox-advice-editing")
(declare-function emacsvox--insertion-invisible-p "emacsvox-advice-editing")
(declare-function emacsvox--text-for-insertion "emacsvox-advice-editing")
(declare-function emacsvox--restore-inserted-voices "emacsvox-advice-editing")
(declare-function emacsvox--overlay-nonsticky "emacsvox-advice-editing")

(defun emacsvox-advice-completion--typed-text (word start end)
  "Keep masks and explicit voices from START through END on typed WORD."
  (let ((copy (emacsvox--extract-kill (lambda (&rest _) word) start end)))
    (when (and (<= (point-min) start end (point-max))
               (= (length word) (- end start))
               (text-property-not-all start end 'personality nil))
      ;; Dabbrev can reuse this prefix and Hippie Expand can reinsert it.
      ;; Leave the surrounding mode and temporary highlights in charge of faces.
      (let ((source (emacsvox--text-for-insertion (buffer-substring start end))))
        (pcase-dolist (`(,from ,to ,props) (object-intervals source))
          (when-let* ((voice (plist-get props 'personality)))
            (when (eq copy word) (setq copy (copy-sequence word)))
            (put-text-property from to 'personality voice copy)
            (emacsvox--overlay-nonsticky from to '(personality) copy)))))
    copy))

(defun emacsvox-advice-completion--restore-voices (prefix start end)
  "Restore the voices on PREFIX if it starts the result at START through END."
  (when (<= (point-min) start (+ start (length prefix)) end (point-max))
    (emacsvox--restore-inserted-voices start (+ start (length prefix)) prefix)))

(defun emacsvox-advice-completion--abbreviation (word)
  "Keep masks and voices on the WORD Dabbrev quotes or restores.
Dabbrev has already found the start, including any skipped punctuation."
  (save-match-data
    (let ((copy (emacsvox-advice-completion--typed-text
                 word (- (point) (length word)) (point))))
      ;; The quoted word appears in a separate message.  The original
      ;; fold stays in the document, including during a failed search.
      (unless (eq word copy)
        (remove-list-of-text-properties
         0 (length copy)
         (list emacsvox-aural-source-invisible-property
               emacsvox-aural--source-visibility-captured-property) copy))
      copy)))

(declare-function emacsvox--protect-yanked-range "emacsvox-advice-editing")
(declare-function emacsvox--restore-inserted-masks "emacsvox-advice-editing")

(defun emacsvox-advice-completion--protect-prefix (prefix start end)
  "Restore private parts of PREFIX in the expansion at START through END.
Changing case can strip properties.  Keep the public suffix audible
when the original letters still line up with the replacement."
  (when (and (stringp prefix) (<= (point-min) start) (< start end) (<= end (point-max)))
    (let ((mask (emacsvox-aural--mask-passwords prefix)))
      (unless (eq mask prefix)
        (let ((text (buffer-substring-no-properties start end)))
          (if (string-prefix-p prefix text t)
              (emacsvox--restore-inserted-masks start mask)
            (if-let* ((form (cl-find-if (lambda (word) (string-prefix-p word text))
                                        (emacsvox-advice-completion--protected-forms prefix))))
                (emacsvox--restore-inserted-masks start (emacsvox-aural--mask-passwords form))
              (emacsvox--protect-yanked-range start end 'hidden))))))))

(defun emacsvox-advice-completion--keep-source (word copy)
  "Retain the speech protection of COPY on the expansion WORD."
  (let ((size (length word)) (hidden emacsvox-aural-source-invisible-property))
    (if (or (eq copy word)
            (not (text-property-not-all 0 size 'emacsvox-aural--password-source nil copy)))
        word
      ;; Keep only permanent protection for later review.
      (when (text-property-not-all 0 size hidden nil copy)
        (setq copy (copy-sequence copy))
        (remove-list-of-text-properties 0 size (list hidden) copy))
      ;; The completion provider can strip properties when it changes case.
      (when emacsvox-advice-completion--word-masks
        (dolist (form (emacsvox-advice-completion--protected-forms copy))
          (puthash form form emacsvox-advice-completion--word-masks)))
      copy)))

(defun emacsvox-advice-completion--found-at (word start)
  "Keep the marks on the matched WORD starting at START."
  (save-match-data
    (emacsvox-advice-completion--keep-source
     word (emacsvox--extract-kill (lambda (&rest _) word) start (+ start (length word))))))

(defun emacsvox-advice-completion--found-word (original pattern &optional reverse option)
  "Retain private spans on a word found by ORIGINAL.
With REVERSE, point precedes the match.  Otherwise it follows it.
Pass PATTERN and the search OPTION through unchanged."
  (when-let* ((word (funcall original pattern reverse option)))
    (emacsvox-advice-completion--found-at
     word (if reverse (point) (- (point) (length word))))))

(defun emacsvox-advice-completion--found-line (line)
  "Keep marks on the LINE Hippie Expand found after indentation or a prompt."
  (when line
    (emacsvox-advice-completion--found-at line (match-end 1))))

(defun emacsvox-advice-completion--found-list (original prefix &optional reverse)
  "Retain marks when ORIGINAL finds a list with PREFIX.
In a REVERSE search, point is at the start of the prefix.  In a forward
search, it follows the prefix, even when the rest of the list spans lines."
  (when-let* ((text (funcall original prefix reverse)))
    (emacsvox-advice-completion--found-at
     text (if reverse (point) (- (point) (length prefix))))))

(defvar dabbrev--last-buffer)
(defvar dabbrev--last-expansion-location)
(defvar dabbrev-eliminate-newlines)

(defun emacsvox-advice-completion--following-word (word)
  "Capture the source of WORD copied after a space in Dabbrev.
Dabbrev skips the normal search and records the end of the next word
before replacing the space, including any intervening punctuation."
  (let* ((source (if (buffer-live-p dabbrev--last-buffer)
                     dabbrev--last-buffer (current-buffer)))
         (end dabbrev--last-expansion-location)
         (copy
          (with-current-buffer source
            (save-restriction
              (widen)
              (when-let* (((number-or-marker-p end))
                          (beg (- end (length word)))
                          ((<= (point-min) beg end (point-max)))
                          ((equal word (buffer-substring-no-properties beg end))))
                (emacsvox--extract-kill (lambda (&rest _) word) beg end))))))
    ;; Align the private copy with the spaces Dabbrev inserts.
    (cond ((or (not copy) (eq word copy)) word)
          (dabbrev-eliminate-newlines (replace-regexp-in-string "[ \t\n]+" " " copy t t))
          (t copy))))

(defun emacsvox-advice-completion--dabbrev-replace (original old abbrev word &rest args)
  "Protect ABBREV and WORD when ORIGINAL replaces the OLD text using ARGS."
  (let ((start (- (point) (length (or old abbrev))))
        (tail (- (point-max) (point)))
        (following (when (equal abbrev " ")
                     (save-match-data (emacsvox-advice-completion--following-word word)))))
    (prog1 (apply original old abbrev word args)
      ;; After an expanding case conversion point can be inside the word.
      (let ((end (- (point-max) tail)))
        (emacsvox-advice-completion--protect-prefix abbrev start end)
        (emacsvox-advice-completion--protect-prefix (or following word) start end)
        (emacsvox-advice-completion--restore-voices abbrev start end)
        (when (eq (car emacsvox-advice-completion--dabbrev-edit) (current-buffer))
          (setq emacsvox-advice-completion--dabbrev-edit
                (list (current-buffer) (cons start end) (point)
                      (buffer-chars-modified-tick)
                      emacsvox-aural--submission-sequence)))))))

(defun emacsvox-advice-completion--dabbrev-bounds ()
  "Return the actual substitution range while the result is current."
  (pcase emacsvox-advice-completion--dabbrev-edit
    (`(,source ,bounds ,position ,tick ,sequence)
     (when (and (eq source (current-buffer)) (= position (point))
                (= tick (buffer-chars-modified-tick))
                (= sequence emacsvox-aural--submission-sequence)
                (<= (point-min) (car bounds) (1- (cdr bounds)))
                (<= (cdr bounds) (point-max)))
       bounds))))

(defvar he-expand-list)
(defvar he-search-loc2)

(defun emacsvox-advice-completion--kill-span (text start)
  "Keep speech protection from the matched kill at START on TEXT.
Hippie Expand deliberately strips formatting.  Copy only the marks
that protect the value.  The destination determines visibility."
  (let* ((source (substring (car he-expand-list) start (+ start (length text))))
         (mask (emacsvox-aural--mask-passwords source)))
    (unless (eq mask source)
      (pcase-dolist (`(,from ,to ,props) (object-intervals mask))
        (when-let* ((kind (plist-get props 'emacsvox-aural--masked-password)))
          (add-text-properties from to
                               (list 'emacsvox-aural--password-source kind
                                     'rear-nonsticky '(emacsvox-aural--password-source))
                               text))))
    text))

(defun emacsvox-advice-completion--kill-word (word)
  "Protect WORD at the position used by Hippie Expand in the current kill."
  (when word
    ;; The next search resumes one character after the start of the match.
    (emacsvox-advice-completion--kill-span word (1- he-search-loc2))))

(defun emacsvox-advice-completion--kill-tail (text)
  "Protect TEXT from the matched position through the end of the kill."
  (when text
    (emacsvox-advice-completion--kill-span
     text (- (length (car he-expand-list)) (length text)))))

(defvar he-search-string)

(defun emacsvox-advice-completion--hippie-init (beg end)
  "Keep the marks on the text Hippie Expand can restore from BEG to END."
  (save-match-data
    (setq he-search-string
          (emacsvox-advice-completion--typed-text he-search-string beg end))))

(defun emacsvox-advice-completion--hippie-replace (word &rest _)
  "Keep the protection on both the original text and its replacement WORD."
  (emacsvox-advice-completion--protect-prefix he-search-string he-string-beg he-string-end)
  (emacsvox-advice-completion--protect-prefix word he-string-beg he-string-end)
  (emacsvox-advice-completion--restore-voices he-search-string he-string-beg he-string-end))

(defun emacsvox--dabbrev-around (target original arguments)
  "Report the word TARGET inserts through ORIGINAL with ARGUMENTS.
Dabbrev can remember a different case or length from what it inserted."
  (if (not (eq target ems--interactive-fn-name))
      (apply original arguments)
    (let ((emacsvox-advice-completion--dabbrev-edit (list (current-buffer))))
      (prog1 (apply original arguments)
        ;; Completion at point can instead own the response.
        (when-let* (((ems-interactive-p target))
                    (bounds (emacsvox-advice-completion--dabbrev-bounds)))
          (emacsvox-advice-completion--expansion bounds))))))

(defun emacsvox--expanding-completion-around
    (target original arguments &optional module method)
  "Call ORIGINAL with ARGUMENTS and announce the actual expansion by TARGET.
MODULE identifies a caller delegating to expansion METHOD."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((source (current-buffer))
           (protected (emacsvox-aural--concealed-input-p))
           (start (save-excursion (skip-syntax-backward "^ >") (point)))
           (tick (buffer-chars-modified-tick))
           (emacsvox-advice-completion--dabbrev-edit
            (and (eq method 'dabbrev-expand) (list source)))
           (result (ems-with-messages-silenced (apply original arguments)))
           (changed (/= tick (buffer-chars-modified-tick))))
      (when (and (eq source (current-buffer))
                 (not (emacsvox-advice-completion--private-p protected changed)))
        (let* ((module (or module target))
               (hippie (eq (or method target) 'hippie-expand))
               (undo (and hippie (car arguments)
                          (not (and (integerp (car arguments)) (> (car arguments) 0)))))
               (bounds (and hippie (markerp (bound-and-true-p he-string-beg))
                            (markerp (bound-and-true-p he-string-end))
                            (eq source (marker-buffer he-string-beg))
                            (eq source (marker-buffer he-string-end))
                            (= (point) he-string-end)))
               (edit (emacsvox-advice-completion--dabbrev-bounds))
               (beg (or (and bounds he-string-beg) (car edit) start))
               (end (or (cdr edit) (point)))
               (text (when (and changed (<= (point-min) beg (1- end)) (<= end (point-max)))
                       (emacsvox-aural-source-substring beg end))))
          (cond
           ((and (cdr emacsvox-advice-completion--dabbrev-edit) (not edit)) nil)
           ((not text)
            (emacsvox-advice-completion--report-expansion
             (if undo "No expansion to undo" "No expansion found") module 'operation-failed))
           ((emacsvox-advice-completion--folded-p text) nil)
           (undo
            (emacsvox-advice-completion--report-expansion
             (concat "Expansion undone, " text) module 'operation-completed))
           ((and bounds (< he-num 0))
            (emacsvox-advice-completion--report-expansion
             (concat "No further expansions, restored " text) module 'operation-failed))
           (t
            (emacsvox-advice-completion--report-expansion
             text module 'completion-input-updated 'complete)))))
      result)))

(declare-function emacsvox-vertico--note-minibuffer-content-presented
                  "emacsvox-vertico" nil)

(defun emacsvox-advice-completion--in-region (target original arguments &optional symbol)
  "Announce the field completed by TARGET through ORIGINAL and ARGUMENTS.
SYMBOL preserves the symbol commands' programmatic feedback.  Observe
the range passed to Emacs without requesting completions a second time."
  (let* ((source (current-buffer))
         (protected (emacsvox-aural--concealed-input-p))
         (tick (buffer-chars-modified-tick))
         ;; A completion function can also perform its own edit directly.
         (start (save-excursion
                  (skip-syntax-backward (if symbol "^ >" "^->_"))
                  (point)))
         (complete completion-in-region-function)
         before end)
    (unwind-protect
        (let ((result
               (let ((emacsvox--private-completion-source
                      (and (emacsvox-advice-completion--private-provider-p start) source))
                     (completion-in-region-function
                      (lambda (beg finish table &optional predicate)
                        (when (and (eq source (current-buffer)) (not end))
                          (setq start (copy-marker beg)
                                end (copy-marker finish t)
                                before (buffer-substring-no-properties beg finish)))
                        (let ((completion-in-region-function complete)
                              (emacsvox--private-completion-source
                               (and (emacsvox-aural--masked-completion-p beg finish) source))
                              (emacsvox-advice-completion--provider
                               (and (functionp table) (list source table)))
                              (emacsvox-advice-completion--word-masks
                               (and (functionp table) (make-hash-table :test #'equal))))
                          (funcall complete beg finish table predicate)))))
                 (apply original arguments))))
          ;; Corfu can consume the interactive marker and own the announcement.
          (when (and (or (ems-interactive-p target) symbol)
                     result (eq source (current-buffer)))
            (let* ((finish (or end (point)))
                   (changed (and (/= tick (buffer-chars-modified-tick))
                                 (<= (point-min) start finish (point-max))
                                 (not (equal before
                                             (buffer-substring-no-properties start finish))))))
              (unless (if changed
                          (emacsvox-advice-completion--private-p protected t)
                        (or protected (emacsvox-advice-completion--concealed-source-p)))
                (cond
                 ((and changed (< start finish))
                  (tts-with-punctuations (if symbol 'all tts-punctuation-mode)
                    (emacsvox-advice-completion--report-expansion
                     (emacsvox-aural-source-substring start finish)
                     (if (eq target 'dabbrev-completion) 'dabbrev 'completion)
                     'completion-input-updated (unless symbol 'complete))))
                 ((and (window-live-p minibuffer-scroll-window)
                       (eq minibuffer-scroll-window (emacsvox-speak-completion--window)))
                  (emacsvox-speak-completions-if-available))))))
          result)
      (when end (set-marker start nil) (set-marker end nil)))))

(defun emacsvox--advice-completion-at-point-around
    (original &rest arguments)
  "Speak text completed by an interactive `completion-at-point' call."
  (if (memq ems--interactive-fn-name '(completion-at-point dabbrev-completion))
      (emacsvox-advice-completion--in-region ems--interactive-fn-name original arguments)
    (apply original arguments)))

(declare-function emacsvox--remember-minibuffer-choice "emacsvox-advice-input")
(defvar emacsvox--minibuffer-choice)
(defvar emacsvox--completion-choice nil
  "An explicit choice waiting for insertion, or the range Emacs inserted.")

(defun emacsvox-advice-completion--insert-choice (insert beg end item)
  "Observe INSERT replacing BEG to END with ITEM in the target buffer."
  (let* ((choices (when-let* ((list-buffer (get-buffer "*Completions*"))
                              ((eq (current-buffer)
                                   (buffer-local-value 'completion-reference-buffer list-buffer))))
                    list-buffer))
         (private (or (emacsvox-advice-completion--concealed-source-p)
                      (and choices (buffer-local-value 'emacsvox-aural--private-completions choices))))
         (order (and choices (buffer-local-value 'emacsvox-speak-completion--order choices)))
         (index (and order (gethash item order)))
         (facts (append '(:role candidate :states (selected) :events (accepted))
                        (when (integerp index) (list :completion-index index))))
         (start (copy-marker beg))
         (finish (copy-marker end t)))
    (unwind-protect
        (prog1 (funcall (or insert completion-list-insert-choice-function) beg end item)
          ;; A completion callback can move point away from the insertion.
          (when (eq (marker-buffer start) (current-buffer))
            ;; A temporary source overlay can disappear while the list is open.
            (when (and (stringp item)
                       (emacsvox-advice-completion--may-have-mask-p item (length item)))
              (emacsvox-advice-completion--protect-prefix item start finish))
            (when (minibufferp)
              ;; Emacs normally strips the candidate's text properties.
              ;; A prefix argument can leave this input open for review.
              (emacsvox-advice-completion--protect-buffer-input)
              (emacsvox--remember-minibuffer-choice 'completion facts 'close-object))
            (setq emacsvox--completion-choice
                  (list (current-buffer) (marker-position start) (marker-position finish)
                        private facts))))
      (set-marker start nil)
      (set-marker finish nil))))

(defun emacsvox--advice-choose-completion-string-around (original &rest arguments)
  "Observe the insertion in ORIGINAL without treating a preview as acceptance.
ARGUMENTS supply the chosen value, target buffer, bounds and inserter."
  (if (not (and (eq emacsvox--completion-choice 'pending) (= 4 (length arguments))))
      (apply original arguments)
    (pcase-let ((`(,choice ,buffer ,bounds ,insert) arguments))
      (funcall original choice buffer bounds
               (apply-partially #'emacsvox-advice-completion--insert-choice insert)))))

(defun emacsvox--completion-choice-around (target original arguments)
  "Report a choice by TARGET if ORIGINAL returns after inserting it.
Pass ARGUMENTS through unchanged.  A prefix can keep the prompt open."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((emacsvox--completion-choice 'pending))
      (prog1 (apply original arguments)
        (pcase emacsvox--completion-choice
          (`(,buffer ,start ,end ,private ,facts)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               ;; A nonlocal exit uses the minibuffer close cue instead.
               (when (minibufferp) (setq emacsvox--minibuffer-choice nil))
               (let* ((icon (if (eq target 'choose-completion) 'button 'complete))
                      (options (list :module 'completion :occasion 'state-change :facts facts
                                     :compatibility-actions
                                     (list (emacsvox-aural-compatibility-icon icon)))))
                 (if (and (not private) (not (emacsvox-aural--concealed-input-p))
                          (<= (point-min) start) (< start end) (<= end (point-max))
                          (not (emacsvox--insertion-invisible-p start end)))
                     (apply #'emacsvox-aural-submit
                            (emacsvox-aural-source-substring start end) options)
                   (apply #'emacsvox-aural-submit-actions options)))))))))))

(defvar emacsvox--minibuffer-completion-status)

(declare-function emacsvox--buffer-name-prompt-p "emacsvox-advice-input")
(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")
(declare-function emacsvox--protect-command-buffer-names "emacsvox-advice-input")

(declare-function emacsvox--completion-field-mask "emacsvox-advice-input")
(declare-function emacsvox--protect-default-input "emacsvox-advice-input")
(declare-function emacsvox--protect-default-choice "emacsvox-advice-input")
(declare-function emacsvox--protect-default-copies "emacsvox-advice-input")
(declare-function emacsvox--completion-table-item "emacsvox-advice-input")

(defun emacsvox-advice-completion--clear-prefix (start end &optional string)
  "Remove provisional choice masks between START and END in STRING or the buffer."
  (let ((property 'emacsvox-aural--password-source))
    (with-silent-modifications
      (dolist (kind (if (eq emacsvox--completion-choice 'cycling)
                        '(completion-prefix hidden-prefix completion-default)
                      '(completion-prefix hidden-prefix)))
        (let ((pos start))
          (while (setq pos (text-property-any pos end property kind string))
            (remove-list-of-text-properties
             pos (next-single-property-change pos property string end) (list property) string)))))))

(defun emacsvox-advice-completion--may-have-mask-p (text size)
  "Check the first SIZE characters of TEXT for possible speech masks."
  (and (or (text-properties-at 0 text) (next-property-change 0 text))
       (or (text-property-not-all 0 size 'secret nil text)
           (text-property-not-all 0 size 'emacsvox--overlay-secret nil text)
           (text-property-not-all 0 size 'emacsvox-aural--password-source nil text)
           (text-property-not-all 0 size 'emacsvox-aural--masked-password nil text)
           (text-property-not-all 0 size 'eww-form nil text))))

(defun emacsvox-advice-completion--protect-choice (word start &optional partial)
  "Keep private spans in WORD at START, provisionally for a PARTIAL choice."
  ;; A choice can be visible in the prompt even if the source was folded.
  (emacsvox--protect-default-copies word (list start) nil partial))

(defun emacsvox-advice-completion--observed (table text)
  "Return the choices actually supplied by TABLE when completing TEXT."
  (let ((provider emacsvox-advice-completion--provider))
    (and (eq (car provider) (current-buffer))
         (eq (cadr provider) table)
         (equal (nth 2 provider) text)
         (nth 3 provider))))

(defun emacsvox-advice-completion--restore-choice (text start)
  "Restore protected spans of TEXT in a matching completion at START."
  (when (and (stringp text) (not (string-empty-p text))
             (<= (minibuffer-prompt-end) start (+ start (length text)) (point-max))
             (equal text (buffer-substring-no-properties start (+ start (length text)))))
    (let* ((provider emacsvox-advice-completion--provider)
           (table (emacsvox-advice-completion--table))
           (observed (emacsvox-advice-completion--observed table text))
           (items (or observed table))
           (static (and (consp items) (not (functionp items))))
           (exact (and static (emacsvox--completion-table-item text items)))
           (partial (and static (not exact)))
           (size (length text))
           (source (or exact text)))
      (when (or exact (memq emacsvox--completion-choice '(pending cycling)))
        (emacsvox-advice-completion--clear-prefix start (+ start size)))
      (when (emacsvox-advice-completion--may-have-mask-p source size)
        (emacsvox-advice-completion--protect-choice source start partial))
      ;; A provider can add its own masks to the result after the lookup.
      (when (and exact observed
                 (not (equal-including-properties text (nth 2 provider)))
                 (emacsvox-advice-completion--may-have-mask-p text size))
        (emacsvox-advice-completion--protect-choice text start))
      ;; Emacs can take the properties of a shared prefix from either item.
      ;; Use the supplied list only.  Never call a provider a second time.
      (when partial
        (while (consp items)
          (let* ((item (pop items)) (key (if (consp item) (car item) item)))
            (when (and (stringp key) (<= size (length key))
                       (emacsvox-advice-completion--may-have-mask-p key size)
                       (string-prefix-p text key completion-ignore-case))
              (emacsvox-advice-completion--protect-choice (substring key 0 size) start t)
              (unless (text-property-any
                       start (+ start size) 'emacsvox-aural--password-source nil)
                (setq items nil)))))))))

(defun emacsvox-advice-completion--restore-typed-voices (input start end)
  "Restore voices on INPUT reused at START through END without lifting a mute.
The completion may already have supplied a mute on part of the prefix."
  (let ((limit (+ start (length input))) (pos start) (source input))
    (when (and (<= (point-min) start limit end (point-max))
               (text-property-not-all 0 (length input) 'personality nil input))
      (while (setq pos (text-property-not-all pos limit 'personality nil))
        (let ((next (next-single-property-change pos 'personality nil limit)))
          (when (emacsvox-aural-voice-inaudible-p
                 (emacsvox-aural-source-text-property pos 'personality))
            (when (eq source input) (setq source (copy-sequence input)))
            (remove-list-of-text-properties
             (- pos start) (- next start) '(personality) source))
          (setq pos next)))
      (emacsvox--restore-inserted-voices start limit source))))

(defun emacsvox-advice-completion--restore-input (input start end)
  "Restore masks and voices on INPUT after completion replaces START through END."
  (let ((size (length input)) (overlay 'emacsvox--overlay-secret))
    (when (text-property-not-all 0 size overlay nil input)
      ;; A case change can shrink a secret overlay.  Cover just the
      ;; missing letters and let surviving overlays keep their lifetime.
      (when (and (<= (point-min) start (+ start size) end (point-max))
                 (string-equal-ignore-case
                  input (buffer-substring-no-properties start (+ start size))))
        (let ((pos 0) from)
          (while (setq from (text-property-not-all pos size overlay nil input))
            (setq pos (next-single-property-change from overlay input size))
            (emacsvox--protect-yanked-range (+ start from) (+ start pos) t))))
      (remove-list-of-text-properties 0 size (list overlay) input))
    ;; A provisional mask belongs to the previous shared choice.
    (emacsvox-advice-completion--clear-prefix 0 size input)
    (emacsvox-advice-completion--protect-prefix input start end)
    (emacsvox-advice-completion--restore-typed-voices input start end)))

(defvar-local emacsvox-advice-completion--region-voices nil
  "Voice changes on the previous shared completion in this buffer.")

(defvar emacsvox-advice-completion--voice-state nil
  "Buffer and provisional voice changes for a series of replacements.")

(defun emacsvox-advice-completion--clear-voices (start end &optional input)
  "Recover typed voices between START and END in the buffer or its copy INPUT."
  (when (eq (car emacsvox-advice-completion--voice-state) (current-buffer))
    (let ((base (if input start 0)))
      (with-silent-modifications
        (pcase-dolist (`(,beg ,limit ,applied ,original)
                       (cdr emacsvox-advice-completion--voice-state))
          ;; Only undo our own voice if it still covers the same letters.
          (let ((from (- (max start beg) base)) (to (- (min end limit) base)))
            (when (and (< from to)
                       (not (text-property-not-all from to 'personality applied input)))
              (if original (put-text-property from to 'personality original input)
                (remove-list-of-text-properties from to '(personality) input)))))))))

(defun emacsvox-advice-completion--remember-voices (input start end)
  "Record which voices at START through END differ from the original INPUT.
Store positions and voice names only.  Markers follow edits in the popup."
  (when (eq (car emacsvox-advice-completion--voice-state) (current-buffer))
    (let ((pos start) (size (length input)) changes)
      (while (setq pos (text-property-not-all pos end 'personality nil))
        (let* ((voice (get-text-property pos 'personality))
               (i (- pos start))
               (old (and (< i size) (get-text-property i 'personality input)))
               (next (min (next-single-property-change pos 'personality nil end)
                          (if (< i size)
                              (+ start (next-single-property-change i 'personality input size))
                            end))))
          (unless (equal voice old)
            (push (list (copy-marker pos t) (copy-marker next) voice old) changes))
          (setq pos next)))
      (setcdr emacsvox-advice-completion--voice-state changes))))

(defun emacsvox-advice-completion--shared-voices (text items)
  "Return a copy of TEXT with shared voices from ITEMS, or nil for plain choices.
A mute on any matching word takes precedence.  Keep other voices
only where all the words agree.  Leave the original choices intact."
  (let ((size (length text)) seen voices)
    (while (consp items)
      (let* ((item (pop items)) (word (if (consp item) (car item) item)))
        (when (and (stringp word) (string-prefix-p text word completion-ignore-case))
          ;; Avoid copying plain results in large completion tables.
          (when (or voices (text-property-not-all 0 size 'personality nil word))
            (when (text-property-not-all 0 size 'emacsvox--overlay-personality nil word)
              (setq word (emacsvox--text-for-insertion (substring word 0 size))))
            (unless voices (setq voices (make-vector size nil)))
            (dotimes (i size)
              (let ((voice (get-text-property i 'personality word)) (old (aref voices i)))
                (cond
                 ((or (not seen) (emacsvox-aural-voice-inaudible-p voice))
                  (aset voices i voice))
                 ((and (not (equal old voice)) (not (emacsvox-aural-voice-inaudible-p old)))
                  (aset voices i nil))))))
          (setq seen t))))
    (when voices
      (let ((result (copy-sequence text)))
        (remove-list-of-text-properties 0 size '(personality emacsvox--overlay-personality) result)
        (dotimes (i size)
          (when-let* ((voice (aref voices i)))
            (put-text-property i (1+ i) 'personality voice result)))
        result))))

(defun emacsvox-advice-completion--voice-source (text)
  "Return the appropriate voice source for TEXT in this series of edits."
  (or (and (eq (car emacsvox-advice-completion--voice-state) (current-buffer))
           (let* ((table (emacsvox-advice-completion--table))
                  (items (or (emacsvox-advice-completion--observed table text) table)))
             (and (consp items) (not (functionp items))
                  (not (emacsvox--completion-table-item text items))
                  (emacsvox-advice-completion--shared-voices text items))))
      text))

(defun emacsvox-advice-completion--restore-result (beg end text input &optional region)
  "Apply masks and voices from TEXT and reused INPUT to the result at BEG to END.
For ordinary completion, keep only shared voices for this REGION."
  (let ((source (emacsvox-advice-completion--voice-source text)))
    (emacsvox-advice-completion--clear-voices beg end)
    (emacsvox-advice-completion--restore-voices source beg end)
    (when input
      ;; The prompt handles field and default masks separately.
      (if (minibufferp)
          (emacsvox-advice-completion--restore-typed-voices input beg end)
        (emacsvox-advice-completion--restore-input input beg end)))
    (when (or (not region) (not (eq source text)))
      (emacsvox-advice-completion--remember-voices input beg end))
    (when region
      (setq emacsvox-advice-completion--region-voices
            (and (not (eq source text)) emacsvox-advice-completion--voice-state))))
  (emacsvox-advice-completion--restore-choice text beg))

(defun emacsvox-advice-completion--protect-replacement (original beg end text)
  "Keep explicit masks and voices on the completion after insertion.
ORIGINAL replaces BEG through END with TEXT and strips its properties."
  (let* ((region (not emacsvox-advice-completion--voice-state))
         (emacsvox-advice-completion--voice-state
          (if region (or emacsvox-advice-completion--region-voices (list (current-buffer)))
            emacsvox-advice-completion--voice-state))
         (field (and (minibufferp) (fboundp 'emacsvox--completion-field-mask)
                     (emacsvox--completion-field-mask (point-max))))
         (input (and (< beg end)
                     (or field (not (minibufferp)) (text-property-not-all beg end 'personality nil))
                     (buffer-substring beg end))))
    (when input (emacsvox-advice-completion--clear-voices beg end input))
    (prog1 (funcall original beg end text)
      ;; Keep marks on matching input.  Adding a public suffix to a
      ;; marked word does not make the suffix private.
      (when field
        (if (and input (emacsvox-aural--marked-string-p input))
            (emacsvox-advice-completion--protect-prefix input beg (point))
          (emacsvox--protect-yanked-range beg (point) field)))
      (emacsvox-advice-completion--restore-result beg (point) text input region)
      (when (and (minibufferp) (bound-and-true-p emacsvox--protected-completion-default))
        (emacsvox--protect-default-input (not (eq emacsvox--completion-choice 'pending)))))))

(defun emacsvox-advice-completion--preview-choice (choice start end)
  "Keep marks on CHOICE from typed input between START and END.
A provisional mark on a shared expansion belongs to that expansion.
Each previewed choice supplies its own marks in those letters."
  (if (not (emacsvox-aural--masked-completion-p start end t))
      choice
    (let ((input (and (emacsvox-aural--completion-range-p start end)
                      (emacsvox-aural-source-substring start end))))
      (when input (emacsvox-advice-completion--clear-prefix 0 (length input) input))
      (emacsvox-advice-completion--marked-choice choice input))))

(defun emacsvox-advice-completion--marked-choice (choice input)
  "Copy the marks of protected INPUT onto the corresponding letters in CHOICE.
A completion provider can rearrange letters or supply a different
label.  In that case keep the full choice out of records."
  (let ((copy (copy-sequence choice)))
    (if (and input (string-prefix-p input copy t)
             (emacsvox-aural--marked-string-p input))
        (emacsvox--protect-default-copies input nil copy)
      (put-text-property 0 (length copy) 'emacsvox-aural--password-source 'completion copy))
    copy))

(defun emacsvox-advice-completion--marked-source-p (field titles)
  "Check FIELD for marks that must carry over to recorded choices.
Each buffer name in a TITLES prompt has its own masks."
  (if (minibufferp)
      (or (emacsvox-aural--masked-input-p (or minibuffer-completion-table titles))
          (and (fboundp 'emacsvox--completion-field-mask)
               (emacsvox--completion-field-mask (point-max))))
    (emacsvox-aural--masked-completion-p (car field) (cadr field) t)))

(defun emacsvox-advice-completion--protect-buffer-choices (arguments)
  "Keep marks on the visible choices in ARGUMENTS, including rows added later."
  (let* ((titles (and (minibufferp) (emacsvox--buffer-name-prompt-p)))
         (field (emacsvox-completion-field--source-bounds))
         (marked (and (emacsvox-advice-completion--marked-source-p field titles)
                      (not (apply #'emacsvox-aural--concealed-input-p field))))
         (input (and marked field
                     (emacsvox-aural-source-substring (car field) (cadr field)))))
    (if (not (or titles marked (bound-and-true-p emacsvox--protected-completion-default)))
        arguments
      (cons
       (mapcar
        (lambda (item)
          (let* ((name (if (consp item) (car item) item))
                 (source (if (and titles (stringp name)) (emacsvox--protect-buffer-name name) name))
                 (choice (emacsvox--protect-default-choice source)))
            (when (and marked (stringp choice))
              (setq choice (emacsvox-advice-completion--marked-choice choice input)))
            (cond ((eq choice name) item)
                  ((consp item) (cons choice (cdr item)))
                  (t choice))))
        (car arguments))
       (cdr arguments)))))

(defun emacsvox-advice-completion--protect-buffer-input (&optional partial)
  "Keep buffer title masks on a completed name or a history entry.
With PARTIAL, the newly completed text can be a prefix shared by
several names.  Keep protection from every matching title."
  (when (and (minibufferp) (emacsvox--buffer-name-prompt-p))
    (let* ((input (minibuffer-contents-no-properties))
           (match (get-buffer input))
           (buffers (if match (list match) (and partial (buffer-list))))
           (start (minibuffer-prompt-end))
           (property 'emacsvox-aural--password-source))
      ;; Emacs can keep the shared letters when it inserts a choice.
      ;; Replace only their provisional masks once the name is known.
      (when match
        (let ((pos start))
          (with-silent-modifications
            (while (setq pos (text-property-any pos (point-max) property 'buffer-prefix))
              (remove-list-of-text-properties
               pos (next-single-property-change pos property nil (point-max))
               (list property))))))
      (unless (string-empty-p input)
        (dolist (buffer buffers)
          (when-let* ((name (buffer-name buffer))
                      ((string-prefix-p input name completion-ignore-case))
                      (source (emacsvox--protect-buffer-name name))
                      ((not (eq name source)))
                      (prefix (substring source 0 (length input))))
            (pcase-dolist (`(,from ,to ,props) (object-intervals prefix))
              (when-let* ((kind (plist-get props property)))
                (emacsvox--protect-yanked-range
                 (+ start from) (+ start to)
                 (if (or match (eq kind 'hidden)) kind 'buffer-prefix))))))))))

(defun emacsvox--advice-minibuffer-force-complete-after (&rest _)
  "Keep a completed buffer name protected on subsequent review.
Icomplete and Fido also use this command to insert the current choice."
  (emacsvox-advice-completion--protect-buffer-input))

(defun emacsvox-advice-completion--minibuffer-result (before at-end result status)
  "Report a change from BEFORE, inline STATUS or a list of matches.
AT-END means completion started at the end of the input.  RESULT is
the original command's return value."
  (let* ((after (minibuffer-contents-no-properties))
         (changed (and result (not (string-empty-p after)) (not (equal before after)))))
    (cond
     ;; Read an actual insertion with its own masks.  A mask at the end
     ;; of the choice does not make the whole prompt a password field.
     ((emacsvox-aural--concealed-input-p) nil)
     (changed
      (emacsvox-advice-completion--protect-buffer-input t)
      ;; Preserve suffix feedback on simple extensions.  With a changed
      ;; prefix or text after point, the old cursor can split the result.
      (let ((start (minibuffer-prompt-end)))
        (when (and at-end (string-prefix-p before after))
          (cl-incf start (length before)))
        (let ((text (emacsvox-aural-source-substring start (point-max))))
          ;; A lone space has no spoken content.  Keep its visibility and
          ;; voice on the name so a fold or mute still applies.
          (when (equal text " ")
            (setq text (apply #'propertize (tts-char-to-speech ?\s)
                              (text-properties-at 0 text))))
          (tts-with-punctuations 'all
            (emacsvox-advice-completion--report-expansion
             text 'completion 'completion-input-updated)))))
     (status
      (emacsvox-aural-submit
       status :module 'completion :occasion 'state-change
       :facts (unless result '(:events (operation-failed)))))
     (t (emacsvox-speak-completions-if-available)))))

(declare-function emacsvox-icomplete--completed "emacsvox-icomplete" (before &optional index))

(defun emacsvox--minibuffer-completion-around
    (target original arguments)
  "Call ORIGINAL once and announce minibuffer completion by TARGET.
ARGUMENTS are passed to ORIGINAL unchanged."
  (if (ems-interactive-p target)
      (let* ((source (current-buffer))
             (at-end (eobp))
             (protected (emacsvox-advice-completion--concealed-source-p))
             (before (unless protected (minibuffer-contents-no-properties)))
             (status (list source))
             (emacsvox-advice-completion--provider
              (and (functionp minibuffer-completion-table)
                   (list source minibuffer-completion-table)))
             (result (let ((emacsvox--minibuffer-completion-status status))
                       (ems-with-messages-silenced (apply original arguments)))))
        ;; A repeated Tab scrolls or enters the existing list.  Switching
        ;; to it announces the selection in the destination buffer.
        (when (and (eq source (current-buffer)) (not protected))
          (unless (and (eq target 'minibuffer-complete)
                       (fboundp 'emacsvox-icomplete--completed)
                       (emacsvox-icomplete--completed before))
            (emacsvox-advice-completion--minibuffer-result before at-end result (cdr status))))
        result)
    (apply original arguments)))

(defun emacsvox--symbol-completion-around
    (target original arguments)
  "Call ORIGINAL once and announce symbol completion.
ARGUMENTS are passed to ORIGINAL unchanged."
  (if (eq ems--interactive-fn-name target)
      (emacsvox-advice-completion--in-region target original arguments t)
    (ems-with-messages-silenced
      (emacsvox-advice-completion--in-region target original arguments t))))

(defun emacsvox--advice-switch-to-completions-after (&rest _)
  "Speak the first completion after switching to the completions buffer."
  (emacsvox-speak-completion--present-candidate 'select-object))

(defun emacsvox--advice-tmm-goto-completions-after (&rest _)
  "Announce an interactive TMM completion."
  (when (ems-interactive-p 'tmm-goto-completions)
    (emacsvox-speak-completion--present-candidate 'help)))

(defun emacsvox--advice-tmm-menubar-before (&rest _)
  "Cue opening the text-mode menu bar interactively."
  (when (ems-interactive-p 'tmm-menubar)
    (emacsvox-icon 'open-object)))

(defun emacsvox--advice-tmm-shortcut-after (&rest _)
  "Cue a TMM shortcut."
  (emacsvox-icon 'button))

(defun emacsvox--advice-semantic-complete-symbol-around
    (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS and speak only the Semantic replacement."
  ;; Semantic deletes the original prefix before inserting its replacement.
  ;; A marker at point follows the deletion and stays before the new text.
  (let ((start (point-marker))
        (tts-stop-immediately t))
    (unwind-protect
        (progn
          (emacsvox-kill-buffer-carefully "*Completions*")
          (prog1 (apply original arguments)
            (when (and (eq (marker-buffer start) (current-buffer))
                       (not (emacsvox-speak--password-edit (1- (point)) (point))))
              (cond
               ((< start (point))
                (tts-with-punctuations 'all
                  (emacsvox-aural-submit
                   (emacsvox-aural-source-substring start (point))
                   :module 'semantic :occasion 'edit)))
               ((get-buffer-window "*Completions*")
                (emacsvox-speak-completions-if-available))))))
      (set-marker start nil))))

(defvar-local emacsvox-advice-completion--history-table nil
  "Choices supplied by a reader that manages its own completion list.")

(defun emacsvox-advice-completion--history ()
  "Speak the history or completion element just inserted."
  (unless (emacsvox-aural--password-input-start)
    (emacsvox-advice-completion--protect-buffer-input)
    (emacsvox--protect-default-input)
    (when-let* (((minibufferp))
                (table (or minibuffer-completion-table
                           emacsvox-advice-completion--history-table))
                (choice (emacsvox--completion-table-item
                         (minibuffer-contents-no-properties) table)))
      (emacsvox-advice-completion--restore-choice choice (minibuffer-prompt-end)))
    (emacsvox--protect-command-buffer-names)
    (emacsvox-icon 'select-object)
    (tts-with-punctuations
     'all
     (tts-speak (emacsvox-aural-source-substring (minibuffer-prompt-end) (point-max))))
    (when (fboundp 'emacsvox-vertico--note-minibuffer-content-presented)
      (emacsvox-vertico--note-minibuffer-content-presented))))

(defun emacsvox-advice-completion--minibuffer-candidate ()
  "Speak the newly selected minibuffer completion."
  (tts-with-punctuations 'all
    (emacsvox-speak-completion--present-candidate 'item)))

(defun emacsvox-advice-completion--expansion (bounds)
  "Read the substitution at BOUNDS if it still belongs to this edit."
  (unless (emacsvox-advice-completion--private-p nil t)
    ;; A process filter can expand text in another buffer while we yield.
    (let* ((window (selected-window))
           (displayed (window-buffer window)))
      (accept-process-output)
      (when (and (eq window (selected-window))
                 (eq displayed (window-buffer window))
                 (eq bounds (emacsvox-advice-completion--dabbrev-bounds))
                 (not (emacsvox-aural--concealed-input-p)))
        (tts-with-punctuations 'all
          (emacsvox-advice-completion--report-expansion
           (emacsvox-aural-source-substring (car bounds) (cdr bounds))
           'dabbrev 'completion-input-updated))))))

(defun emacsvox-advice-completion--candidate ()
  "Speak the newly selected completion."
  (tts-with-punctuations 'all
    (emacsvox-speak-completion--present-candidate 'select-object)))

(provide 'emacsvox-advice-completion)

;;; emacsvox-advice-completion.el ends here
