;;; emacsvox-advice.el --- Advice Emacs Core   -*- lexical-binding: t; -*-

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

;; Core advice installation and shared activation order.
;; Completion feedback lives in `emacsvox-advice-completion'.
;; Message and error feedback lives in `emacsvox-advice-messages'.
;; Prompt and minibuffer feedback lives in `emacsvox-advice-input'.

;;; Code:

;;  Required modules: 

(eval-when-compile (require 'cl-lib))

;; Cross-module declarations.
(defvar read-passwd--hide-password)
;; End cross-module declarations.
(eval-when-compile (require 'advice))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)

(declare-function custom-file "cus-edit" (&optional no-error))
(declare-function emacsvox-speak--destination "emacsvox-speak-status" (icon &optional all))

(require 'emacsvox-advice-input)
(require 'emacsvox-advice-editing)

(defvar emacsvox-speak--word-navigation-p)
(defvar emacsvox-speak--passage-icon)
(defvar emacsvox-aural-submission-facts nil
  "Dynamically bound semantic facts for the current speech submission.")
(defvar emacsvox-aural-submission-occasion nil
  "Dynamically bound occasion for the current speech submission.")

(defmacro emacsvox-advice--define-interactive-after-advice
    (targets docstring &rest body)
  "Define native interactive after advice for each command in TARGETS.
DOCSTRING and BODY define the feedback function for each command."
  (declare (indent 2) (debug (sexp stringp body)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-after" target))))
            `(progn
               (defun ,function (&rest _)
                 ,docstring
                 (when (ems-interactive-p ',target)
                   ,@body))
               (advice-add
                ',target :after #',function '((name . emacsvox))))))
        targets)))

(defmacro emacsvox-advice--define-interactive-before-advice
    (targets docstring &rest body)
  "Define native interactive before advice for each command in TARGETS.
DOCSTRING and BODY define the feedback function for each command."
  (declare (indent 2) (debug (sexp stringp body)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-before" target))))
            `(progn
               (defun ,function (&rest _)
                 ,docstring
                 (when (ems-interactive-p ',target)
                   ,@body))
               (advice-add
                ',target :before #',function '((name . emacsvox))))))
        targets)))

;;;   Advice Replace

(require 'emacsvox-advice-search)

(advice-add 'query-replace-read-from :around #'emacsvox-replace--read-template
            '((name . emacsvox)))
(advice-add 'query-replace-read-to :around #'emacsvox-replace--read-template
            '((name . emacsvox)))
(advice-add 'query-replace-compile-replacement :before
            #'emacsvox-replace--mark-template '((name . emacsvox)))
(advice-add 'read-string :around #'emacsvox-search--read-input
            '((name . emacsvox-replace)))
(advice-add 'read-from-minibuffer :around #'emacsvox-search--read-input
            '((name . emacsvox-search)))

(advice-add
 'perform-replace :around #'emacsvox--advice-perform-replace-around
 '((name . emacsvox)))

(advice-add 'replace-match-maybe-edit :around #'emacsvox-replace--copy-around
            '((name . emacsvox)))

(advice-add
 'replace-highlight :after #'emacsvox--advice-replace-highlight-after
 '((name . emacsvox)))

(advice-add 'read-key :filter-args #'emacsvox-replace--protect-key-prompt
            '((name . emacsvox-replace) (depth . -10)))

;;;  advice overlays

;;; Helpers:

(defvar ems--voiceify-overlays t
  "Voicify overlays")

(defun emacsvox--mirror-overlay-run (start end property marker value)
  "Mirror VALUE for PROPERTY between START and END.
Store the mirror and the source value in MARKER.  Keep later source
changes if the mirror has been replaced in the meantime."
  (let* ((source (get-text-property start property))
         (record (get-text-property start marker))
         (original (if (and record (equal (car record) source))
                       (cdr record)
                     source)))
    (cond
     ((and value (not (equal value original)))
      (add-hook 'after-change-functions #'emacsvox--refresh-copied-overlays nil t)
      (add-text-properties
       start end (list property value marker (cons value original)))
      (emacsvox--overlay-nonsticky start end (list property marker)))
     (record
      (put-text-property start end property original)
      (remove-list-of-text-properties start end (list marker))))))

(defun emacsvox--refresh-overlay-property (buffer start end property marker value-at)
  "Refresh PROPERTY in BUFFER from START to END using VALUE-AT and MARKER.
Check each overlay boundary so removing an overlay can reveal another."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (with-silent-modifications
        (while (< start end)
          (let ((next (min (next-overlay-change start)
                           (next-single-property-change start property nil end)
                           (next-single-property-change start marker nil end))))
            (emacsvox--mirror-overlay-run
             start next property marker (funcall value-at start))
            (setq start next)))))))

(defun ems--mirror-overlay-invisibility (buffer start end)
  "Refresh visibility in BUFFER from START to END outside Org.
Org manages its own link visibility."
  (unless (with-current-buffer buffer (derived-mode-p 'org-mode))
    (emacsvox--refresh-overlay-property
     buffer start end 'invisible 'emacsvox--overlay-invisible
     (lambda (position)
       (let ((effective (get-char-property-and-overlay position 'invisible)))
         (and (cdr effective) (car effective)))))))

(defvar-local emacsvox--secret-overlays nil
  "Secret overlays and their distinct speech masks in this buffer.")

(put 'emacsvox--secret-overlays 'permanent-local t)
(put 'emacsvox--mirror-secret-edits 'permanent-local-hook t)
(put 'emacsvox--watch-secret-edits 'permanent-local-hook t)

(defun emacsvox--watch-secret-edits ()
  "Keep the next insertion protected after a major mode change.
Emacs 30 and 31 can skip the first edit when the local hook survives
a mode change but the global value of `after-change-functions' is nil."
  (add-hook 'after-change-functions #'emacsvox--mirror-secret-edits nil t))

(defun emacsvox--unwatch-secret-edits ()
  "Stop watching edits when the last secret overlay goes away."
  (remove-hook 'after-change-functions #'emacsvox--mirror-secret-edits t)
  (remove-hook 'after-change-major-mode-hook #'emacsvox--watch-secret-edits t))

(defun emacsvox--refresh-overlay-secrets (start end &optional released)
  "Protect copies of text inserted under a secret overlay from START to END.
When the mask RELEASED disappears, another overlay may still protect the
same range.  Leave all other masks intact, including pasted copies."
  (let ((property 'emacsvox--overlay-secret))
    (with-silent-modifications
      (while (< start end)
        (let* ((next (min (next-overlay-change start)
                          (next-single-property-change start property nil end)))
               (mask (get-text-property start property)))
          (when (eq mask released)
            (let ((active (cl-loop for overlay in (overlays-at start)
                                   thereis (alist-get overlay emacsvox--secret-overlays))))
              (when (or mask active)
                (put-text-property start next property active)
                (when active (emacsvox--overlay-nonsticky start next (list property))))))
          (setq start next))))))

(defun emacsvox--mirror-secret-edits (start end old-length)
  "Refresh new text from START to END and forget vanished overlays.
A deletion of OLD-LENGTH characters can make overlays evaporate."
  (when (> old-length 0)
    (setq emacsvox--secret-overlays
          (cl-delete-if-not (lambda (pair) (eq (overlay-buffer (car pair)) (current-buffer)))
                            emacsvox--secret-overlays))
    (unless emacsvox--secret-overlays
      (emacsvox--unwatch-secret-edits)))
  (when emacsvox--secret-overlays
    (save-restriction
      (widen)
      (emacsvox--refresh-overlay-secrets start end))))

(defun emacsvox--update-overlay-secret (overlay buffer start end active)
  "Update protection on copies of BUFFER from START through END for OVERLAY.
Use an anonymous marker while ACTIVE.  The actual value of `secret'
can be a password character and must never be copied."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (if active
          (progn
            (unless (assq overlay emacsvox--secret-overlays)
              (push (cons overlay (make-symbol "secret")) emacsvox--secret-overlays)
              (add-hook 'after-change-major-mode-hook #'emacsvox--watch-secret-edits nil t)
              (emacsvox--watch-secret-edits))
            (emacsvox--refresh-overlay-secrets start end))
        (when-let* ((mask (alist-get overlay emacsvox--secret-overlays)))
          (setq emacsvox--secret-overlays (assq-delete-all overlay emacsvox--secret-overlays))
          (emacsvox--refresh-overlay-secrets start end mask)
          (unless emacsvox--secret-overlays
            (emacsvox--unwatch-secret-edits)))))))

(defun emacsvox--mirror-overlay-voice (buffer start end)
  "Mirror the highest priority voiced overlay in BUFFER from START to END."
  (emacsvox--refresh-overlay-property
   buffer start end 'personality 'emacsvox--overlay-personality
   (lambda (position)
     (cl-loop for overlay in (overlays-at position t)
              for face = (or (overlay-get overlay 'face)
                             (overlay-get overlay 'font-lock-face))
              thereis (and face (emacsvox--overlay-voice overlay face position))))))

(defun emacsvox--refresh-copied-overlay-runs (start end marker property refresh)
  "Recheck runs of MARKER copied into START through END.
Call REFRESH for PROPERTY where it still carries the mirrored value.
An explicit change to the source property takes precedence."
  (while (and (< start end)
              (setq start (text-property-not-all start end marker nil)))
    (let* ((record (get-text-property start marker))
           (next (min (next-single-property-change start marker nil end)
                      (next-single-property-change start property nil end))))
      (if (and (consp record) (equal (car record) (get-text-property start property)))
          (save-match-data
            (if (and (eq property 'invisible) (derived-mode-p 'org-mode))
                ;; Org manages visibility.  Undo the mirror alone.
                (emacsvox--refresh-overlay-property
                 (current-buffer) start next property marker #'ignore)
              (funcall refresh (current-buffer) start next)))
        (with-silent-modifications
          (remove-list-of-text-properties start next (list marker))))
      (setq start next))))

(defun emacsvox--refresh-copied-overlays (start end _old)
  "Keep temporary folds and highlights with their overlays after edits.
Duplicating or transposing text can leave the original overlays
behind.  Restore just the copies of their temporary properties
between START and END.  Secret masks travel with their text."
  (when (and ems--voiceify-overlays (< start end))
    (emacsvox--refresh-copied-overlay-runs
     start end 'emacsvox--overlay-invisible 'invisible #'ems--mirror-overlay-invisibility)
    (emacsvox--refresh-copied-overlay-runs
     start end 'emacsvox--overlay-personality 'personality #'emacsvox--mirror-overlay-voice)))

(defun emacsvox--advice-insert-copy-around (original &rest arguments)
  "Check text ORIGINAL inserts with ARGUMENTS in a fresh destination.
Only buffers that have mirrored overlays already have the change hook."
  (let ((buffer (current-buffer)) (start (point)))
    (prog1 (apply original arguments)
      (when (and (eq buffer (current-buffer)) (<= (point-min) start) (< start (point))
                 (not (memq #'emacsvox--refresh-copied-overlays after-change-functions)))
        (emacsvox--refresh-copied-overlays start (point) 0)))))

(advice-add 'insert-buffer-substring :around #'emacsvox--advice-insert-copy-around
            '((name . emacsvox-copy-overlays)))

(defun emacsvox--advice-remove-overlays-around (original &rest arguments)
  "Clear only properties mirrored from the overlays ORIGINAL removes.
ARGUMENTS name a selector, which need not be a speech or visibility
property.  Emacs may split a matching overlay into two surviving pieces."
  (if (not ems--voiceify-overlays)
      (apply original arguments)
    (let ((beg (or (nth 0 arguments) (point-min)))
          (end (or (nth 1 arguments) (point-max)))
          (name (nth 2 arguments)) (value (nth 3 arguments))
          ranges)
      (when (> beg end) (cl-rotatef beg end))
      (dolist (overlay (overlays-in beg end))
        (when (eq (overlay-get overlay name) value)
          (let ((hidden (overlay-get overlay 'invisible))
                (voice (emacsvox--overlay-voice
                        overlay (or (overlay-get overlay 'face)
                                    (overlay-get overlay 'font-lock-face)))))
            (when (or hidden voice)
              (push (list (max beg (overlay-start overlay))
                          (min end (overlay-end overlay)) hidden voice)
                    ranges)))))
      (prog1 (let ((ems--voiceify-overlays nil))
               (apply original arguments))
        (save-restriction
          ;; The native operation may have removed an overlay that
          ;; extended outside the narrowing.
          (widen)
          (pcase-dolist (`(,start ,limit ,hidden ,voice) ranges)
            (when (and hidden (< start limit))
              (ems--mirror-overlay-invisibility (current-buffer) start limit))
            (when voice (emacsvox--mirror-overlay-voice (current-buffer) start limit))))))))

(advice-add
 'remove-overlays :around #'emacsvox--advice-remove-overlays-around
 '((name . emacsvox)))

(defun emacsvox--overlay-voice (overlay face &optional position)
  "Return the voice to mirror for FACE on OVERLAY.
For a highlight with a fallback voice, keep the explicit voice at
POSITION.  Without a position, just check for a voiced overlay.
Selection and search highlights already reach the speech copy.
Mirroring them in the buffer would overwrite existing voices and
carry the temporary highlight into the kill ring."
  (unless (or (and (eq face 'region) (windowp (overlay-get overlay 'window)))
              (eq overlay (bound-and-true-p isearch-overlay))
              (eq overlay (bound-and-true-p replace-overlay))
              (memq face '(isearch isearch-fail lazy-highlight))
              (and (symbolp face)
                   (string-prefix-p "isearch-group-" (symbol-name face))))
    (let ((voice (tts-get-voice-for-face face))
          (fallback (overlay-get overlay 'emacsvox--fallback-voice)))
      (if (or (not fallback) (emacsvox-aural-voice-inaudible-p voice))
          voice
        (unless (and position
                     (let ((current (get-text-property position 'personality))
                           (mirror (get-text-property position 'emacsvox--overlay-personality)))
                       (if (and mirror (equal current (car mirror))) (cdr mirror) current)))
          fallback)))))

(defun emacsvox--advice-relocate-overlay-around (original overlay &rest arguments)
  "Transfer the mirrored properties of OVERLAY after a successful move or deletion.
Call ORIGINAL with ARGUMENTS unchanged.  Use the actual destination because
Emacs can reverse, clamp or resolve marker arguments, even outside a narrowing."
  (let ((source (overlay-buffer overlay))
        (start (overlay-start overlay))
        (end (overlay-end overlay))
        (voice (and ems--voiceify-overlays
                    (emacsvox--overlay-voice
                     overlay (or (overlay-get overlay 'face)
                                 (overlay-get overlay 'font-lock-face)))))
        (hidden (and ems--voiceify-overlays (overlay-get overlay 'invisible)))
        (secret (overlay-get overlay 'secret)))
    (prog1 (apply original overlay arguments)
      (when source
        (when voice (emacsvox--mirror-overlay-voice source start end))
        (when hidden (ems--mirror-overlay-invisibility source start end))
        (when secret (emacsvox--update-overlay-secret overlay source start end nil)))
      (when-let* ((target (overlay-buffer overlay))
                  (from (overlay-start overlay))
                  (to (overlay-end overlay)))
        (when voice (emacsvox--mirror-overlay-voice target from to))
        (when hidden (ems--mirror-overlay-invisibility target from to))
        (when secret (emacsvox--update-overlay-secret overlay target from to t))))))

(advice-add
 'delete-overlay :around #'emacsvox--advice-relocate-overlay-around
 '((name . emacsvox)))

(advice-add
 'move-overlay :around #'emacsvox--advice-relocate-overlay-around
 '((name . emacsvox)))

(defun emacsvox--advice-overlay-put-after (overlay property _value)
  "Update the source copy after PROPERTY changes on OVERLAY."
  (when (and (overlay-buffer overlay)
             (or (memq property '(secret category))
                 (and ems--voiceify-overlays
                      (memq property '(face font-lock-face invisible priority)))))
    (let ((buffer (overlay-buffer overlay))
          (start (overlay-start overlay))
          (end (overlay-end overlay)))
      (when (or (eq property 'secret)
                (and (eq property 'category)
                     (or (overlay-get overlay 'secret)
                         (assq overlay (buffer-local-value 'emacsvox--secret-overlays buffer)))))
        (emacsvox--update-overlay-secret
         overlay buffer start end (overlay-get overlay 'secret)))
      ;; A fold can change priority without supplying a face.  Reapplying
      ;; other overlays here would overwrite later voices and muted words.
      (when (and ems--voiceify-overlays
                 (or (memq property '(face font-lock-face category))
                     (and (eq property 'priority)
                          (or (overlay-get overlay 'face)
                              (overlay-get overlay 'font-lock-face)))))
        (emacsvox--mirror-overlay-voice buffer start end))
      (when (and ems--voiceify-overlays (memq property '(invisible category priority)))
        (ems--mirror-overlay-invisibility buffer start end)))))

(advice-add
 'overlay-put :after #'emacsvox--advice-overlay-put-after
 '((name . emacsvox)))

;;;  advice cursor movement commands to speak

(defun emacsvox--advice-next-line-around (original &optional arg try-vscroll)
  "Advance ordinary text before ORIGINAL's line feedback is presented.
Native partial-line scrolling can consume Down by scrolling the window
without moving point.  Bypass it for an interactive single-line move when
the rendered row fits in the window.  Taller rows keep native scrolling."
  (let ((auto-window-vscroll
         (and auto-window-vscroll
              (not (and (eq ems--interactive-fn-name 'next-line)
                        (= (or arg 1) 1)
                        try-vscroll
                        (display-graphic-p)
                        (eq (current-buffer) (window-buffer (selected-window)))
                        ;; A stale display cannot establish the row's height.
                        (window-line-height)
                        (<= (line-pixel-height) (window-body-height nil t)))))))
    ;; Read the interactive marker without consuming it: the existing after
    ;; advice still owns the single speech presentation.
    (funcall original arg try-vscroll)))

(advice-add 'next-line :around #'emacsvox--advice-next-line-around)

(defun emacsvox-advice--navigation-facts ()
  "Return current submission facts extended with focus-entry navigation."
  (let* ((facts (copy-tree emacsvox-aural-submission-facts))
         (events
          (append
           (copy-sequence (plist-get facts :events))
           '(focus-entered))))
    (plist-put facts :events (delete-dups events))))

(emacsvox-advice--define-interactive-after-advice
    (next-line previous-line)
    "Speak line. Speak  (visual) line if
`visual-line-mode' is  on, and
indicate  point  by an aural highlight.   Moving to
beginning or end of a physical line produces an  auditory icon."
  (let ((emacsvox-aural-submission-facts
         (emacsvox-advice--navigation-facts))
        (emacsvox-aural-submission-occasion 'navigation))
    (cond
     ((or line-move-visual visual-line-mode) (emacsvox-speak-visual-line))
     (t (emacsvox-speak-line)))))

(emacsvox-advice--define-interactive-after-advice
    (beginning-of-visual-line end-of-visual-line)
    "Speak visual line with show-point enabled."
  (let ((emacsvox-show-point t))
    (emacsvox-speak-visual-line)))

(emacsvox-advice--define-interactive-after-advice
    (next-logical-line previous-logical-line
     delete-indentation back-to-indentation
     lisp-indent-line goto-line goto-line-relative)
    "Speak line with show-point enabled."
  (let ((emacsvox-show-point t))
    (emacsvox-speak-line)))

(defun emacsvox--button-movement-around (target original arguments)
  "Call ORIGINAL with ARGUMENTS and speak the button reached by TARGET."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let ((result (ems-with-messages-silenced (apply original arguments))))
      (when-let* ((button (and result (button-at (point)))))
        (emacsvox-aural--submit-button-movement
         (button-start button) (button-end button) 'core
         '(:role button :events (focus-entered))))
      result)))

(defun emacsvox--advice-forward-button-around (original &rest arguments)
  "Speak the button reached by `forward-button'."
  (emacsvox--button-movement-around
   'forward-button original arguments))

(advice-add
 'forward-button :around #'emacsvox--advice-forward-button-around
 '((name . emacsvox)))

(defun emacsvox--advice-backward-button-around (original &rest arguments)
  "Speak the button reached by `backward-button'."
  (emacsvox--button-movement-around
   'backward-button original arguments))

(advice-add
 'backward-button :around #'emacsvox--advice-backward-button-around
 '((name . emacsvox)))

(defun emacsvox--advice-blink-matching-open-after (&rest _)
  "Speak the matching opening delimiter."
  (emacsvox-speak-matching-paren))

(advice-add
 'blink-matching-open :after
 #'emacsvox--advice-blink-matching-open-after
 '((name . emacsvox)))

(defun emacsvox--point-adjustment-pending-p ()
  "Return non-nil if the command loop can move point out of invisible text."
  (and (invisible-p (point))
       (eq (current-buffer) (window-buffer))
       (not (or disable-point-adjustment global-disable-point-adjustment))))

(defun emacsvox--after-point-adjustment (reader)
  "Call READER at the final position after Emacs skips invisible text.
The command loop adjusts point after even the post-command hooks.
Discard the pending review on new input, speech, edits or a focus change."
  (let ((buffer (current-buffer))
        (window (selected-window))
        (tick (buffer-chars-modified-tick))
        (sequence emacsvox-aural--submission-sequence)
        (module emacsvox-aural-submission-module)
        (command this-command)
        cancel timer)
    (setq cancel (lambda ()
                   (remove-hook 'pre-command-hook cancel)
                   (cancel-timer timer))
          timer
          (run-at-time
           0 nil
           (lambda ()
             (funcall cancel)
             (when (and (eq command last-command)
                        (eq window (selected-window))
                        (eq buffer (window-buffer window))
                        (= sequence emacsvox-aural--submission-sequence)
                        (not (input-pending-p)))
               (with-current-buffer buffer
                 (when (= tick (buffer-chars-modified-tick))
                   (let ((emacsvox-aural-submission-occasion 'navigation)
                         (emacsvox-aural-submission-module module))
                     (funcall reader))))))))
    (add-hook 'pre-command-hook cancel)))

(defun emacsvox--speak-navigation-character (adjustable)
  "Read the destination character, allowing for point motion when ADJUSTABLE."
  (let ((emacsvox-aural-submission-occasion 'navigation))
    (if (and adjustable (emacsvox--point-adjustment-pending-p))
        (emacsvox--after-point-adjustment (lambda () (emacsvox-speak-char t)))
      (emacsvox-speak-char t)
      ;; Landing after the last character already announced this edge.
      (when (and adjustable (eobp))
        (emacsvox--repeat-navigation-boundary-p 'end-of-buffer)))))

(emacsvox-advice--define-interactive-after-advice
    (left-char right-char backward-char forward-char)
    "Speak char under point.
When on a close delimiter, speak matching delimiter after a small delay. "
  (let ((emacsvox-aural-submission-occasion 'navigation))
    (and tts-stop-immediately (tts-stop))
    (emacsvox--speak-navigation-character
     (memq this-command '(left-char right-char backward-char forward-char)))
    (when
        (and
         (not (emacsvox-speak--character-placeholder (point)))
         (not (emacsvox-speak--muted-character-p (point)))
         (= ?\) (char-syntax (following-char)))
         (sit-for 0.25))
      (emacsvox-icon 'tick-tick)
      (save-excursion
        (forward-char 1)
        (emacsvox-speak-matching-paren)))))

(emacsvox-advice--define-interactive-after-advice
    (forward-word right-word)
    "Speak the word after moving forward."
  (skip-syntax-forward " ")
  (let ((emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-speak--word-navigation-p t))
    (emacsvox-speak-word)))

(emacsvox-advice--define-interactive-after-advice
    (backward-word left-word)
    "Speak the word after moving backward."
  (let ((emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-speak--word-navigation-p t))
    (emacsvox-speak-word)))

(emacsvox-advice--define-interactive-after-advice
    (beginning-of-buffer)
    "Speak the line."
  (let ((emacsvox-aural-submission-occasion 'navigation))
    (emacsvox-icon 'large-movement)
    (emacsvox-speak-line))
  (tts-notify (emacsvox-get-current-percentage-verbosely)))

(emacsvox-advice--define-interactive-after-advice
    (end-of-buffer)
    "Speak the destination without a competing bottom notice in Agent Shell."
  (let ((emacsvox-aural-submission-occasion 'navigation))
    (emacsvox-icon 'large-movement)
    (emacsvox-speak-line))
  (unless (and (derived-mode-p 'agent-shell-mode) (= (point) (point-max)))
    (tts-notify (emacsvox-get-current-percentage-verbosely))))

(advice-add 'indent-for-tab-command :around #'emacsvox--advice-indent-for-tab-command-around
            '((name . emacsvox)))
(advice-add 'indent-region :around #'emacsvox--advice-indent-region-around
            '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (tab-to-tab-stop reindent-then-newline-and-indent
     indent-sexp indent-pp-sexp indent-relative)
    "Speak the current column after indenting."
  (emacsvox-icon 'fill-object)
  (emacsvox-speak-current-column))

(emacsvox-advice--define-interactive-after-advice
    (backward-sentence forward-sentence)
    "Speak the sentence after moving."
  (let ((emacsvox-aural-submission-occasion 'navigation))
    (emacsvox-speak-sentence)))

(defvar emacsvox--inhibit-sexp-feedback nil
  "Non-nil when the enclosing command will read the destination itself.")

(defun emacsvox--sexp-movement-around (target original arguments)
  "Call ORIGINAL with ARGUMENTS and speak the movement made by TARGET."
  (if (or emacsvox--inhibit-sexp-feedback (not (ems-interactive-p target)))
      (apply original arguments)
    (let ((buffer (current-buffer)) (start (point))
          (beg (line-beginning-position)) (end (line-end-position))
          (emacsvox-show-point t))
      (prog1 (apply original arguments)
        (cond
         ((or (not (eq buffer (current-buffer))) (not (<= beg (point) end)))
          (emacsvox--present-code-line 'core 'large-movement))
         ((/= start (point))
          (let ((emacsvox-aural-submission-occasion 'navigation)
                (emacsvox-speak--passage-icon 'large-movement))
            (emacsvox-speak-region start (point)))))))))

(defmacro emacsvox-advice--define-sexp-movement-advice (targets)
  "Define native around advice for each movement command in TARGETS."
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-around" target))))
            `(progn
               (defun ,function (original &rest arguments)
                 ,(format "Speak movement produced by `%s'." target)
                 (emacsvox--sexp-movement-around
                  ',target original arguments))
               (advice-add
                ',target :around #',function '((name . emacsvox))))))
        targets)))

(emacsvox-advice--define-sexp-movement-advice
 (forward-sexp backward-sexp beginning-of-defun end-of-defun))

(emacsvox-advice--define-interactive-after-advice
    (forward-paragraph backward-paragraph)
    "Speak the paragraph after moving."
  (let ((emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-speak--passage-icon 'paragraph))
    (emacsvox-speak-paragraph)))

;; list navigation:

(emacsvox-advice--define-interactive-after-advice
    (forward-list backward-list up-list backward-up-list down-list)
    "Speak the line after list movement."
  (let ((emacsvox-show-point t)
        (emacsvox-aural-submission-occasion 'navigation))
    (emacsvox-icon 'large-movement)
    (emacsvox-speak-line)))

(defun emacsvox--advice-page-around (original &rest args)
  "Read the page reached by ORIGINAL with ARGS, or report the end."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command '(forward-page backward-page))
                  (ems-interactive-p command)))
        (apply original args)
      (let ((start (point)))
        (prog1 (apply original args)
          (unless (= start (point))
            (let ((emacsvox-aural-submission-occasion 'navigation)
                  (emacsvox-speak--passage-icon 'scroll))
              (if (eobp)
                  (emacsvox-aural--submit-passage
                   (emacsvox-get-current-percentage-verbosely) 'scroll)
                (emacsvox-speak-page)))))))))

(dolist (command '(forward-page backward-page))
  (advice-add command :around #'emacsvox--advice-page-around '((name . emacsvox))))

(require 'emacsvox-advice-windows)

(dolist (command '(scroll-left scroll-right))
  (advice-add command :around #'emacsvox--advice-scroll-horizontal-around
              '((name . emacsvox))))

(dolist (command '(scroll-other-window scroll-other-window-up scroll-other-window-down))
  (advice-add command :around #'emacsvox--advice-scroll-other-window-around
              '((name . emacsvox))))

(emacsvox-advice--define-interactive-after-advice
    (scroll-up scroll-down scroll-up-command scroll-down-command
     scroll-up-line scroll-down-line)
    "Speak the newly displayed screenful."
  (let ((emacsvox-aural-submission-module
         (or emacsvox-aural-submission-module emacsvox-aural-module 'core)))
    (emacsvox--speak-scrolled-window)
    ;; On a shared speaker the second stop would discard the page.
    (let ((tts-stop-immediately
           (and tts-stop-immediately
                (not (eq tts-speaker-process (tts-notify-process))))))
      (tts-notify
       (propertize
        (concat (emacsvox-speak--position-percentage) " ")
        'personality 'voice-smoothen)))))

;;;  Advise modify case commands to speak

(advice-add
 'upcase-word :around #'emacsvox--advice-upcase-word-around
 '((name . emacsvox)))

(advice-add
 'downcase-word :around #'emacsvox--advice-downcase-word-around
 '((name . emacsvox)))

(advice-add
 'capitalize-word :around #'emacsvox--advice-capitalize-word-around
 '((name . emacsvox)))

;;;  Advice insert-char:

(advice-add
 'insert-char :after #'emacsvox--advice-insert-char-after
 '((name . emacsvox)))

;;;  Advice deletion commands:

(defmacro emacsvox-advice--define-backward-delete-advice (targets)
  "Define native around advice for backward-deletion commands in TARGETS."
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-around" target))))
            `(progn
               (defun ,function (original &rest arguments)
                 ,(format "Speak the character deleted by `%s'." target)
                 (emacsvox--backward-delete-char-around
                  ',target original arguments))
               (advice-add
                ',target :around #',function '((name . emacsvox))))))
        targets)))

(emacsvox-advice--define-backward-delete-advice
 (backward-delete-char backward-delete-char-untabify delete-backward-char))

(advice-add
 'delete-forward-char :around #'emacsvox--advice-delete-forward-char-around
 '((name . emacsvox)))

(advice-add
 'delete-char :around #'emacsvox--advice-delete-char-around
 '((name . emacsvox)))

(advice-add
 'kill-word :around #'emacsvox--advice-kill-word-around
 '((name . emacsvox)))

(advice-add
 'backward-kill-word :around #'emacsvox--advice-backward-kill-word-around
 '((name . emacsvox)))

(advice-add
 'kill-sexp :around #'emacsvox--advice-kill-sexp-around
 '((name . emacsvox)))

(advice-add
 'kill-sentence :around #'emacsvox--advice-kill-sentence-around
 '((name . emacsvox)))

(advice-add
 'kill-line :around #'emacsvox--advice-kill-line-around
 '((name . emacsvox)))

(advice-add
 'kill-visual-line :around #'emacsvox--advice-kill-visual-line-around
 '((name . emacsvox)))

(advice-add
 'kill-whole-line :around #'emacsvox--advice-kill-whole-line-around
 '((name . emacsvox)))

(advice-add
 'delete-blank-lines :around #'emacsvox--advice-delete-blank-lines-around
 '((name . emacsvox)))

(dolist (command '(delete-horizontal-space delete-all-space))
  (advice-add command :around #'emacsvox--advice-delete-space-around
              '((name . emacsvox))))

;;;  advice tabify:

(advice-add
 'untabify :after #'emacsvox--advice-untabify-after
 '((name . emacsvox)))

;;;  Advice PComplete

(require 'emacsvox-advice-completion)

(advice-add
 'pcomplete-show-completions :around
 #'emacsvox--advice-pcomplete-show-completions-around
 '((name . emacsvox)))

(advice-add
 'pcomplete :around #'emacsvox--advice-pcomplete-around
 '((name . emacsvox)))

;;;  Advice hippie expand:

(emacsvox-advice--define-completion-around-advice
 (hippie-expand complete)
 emacsvox--expanding-completion-around)

;;;  advice minibuffer to speak

(voice-setup-add-map '((minibuffer-prompt voice-bolden)))

(advice-add
 'quoted-insert :after #'emacsvox--advice-quoted-insert-after
 '((name . emacsvox)))

(advice-add
 'read-event :before #'emacsvox--advice-read-event-before
 '((name . emacsvox)))

(advice-add
 'read-multiple-choice :around
 #'emacsvox--advice-read-multiple-choice-around
 '((name . emacsvox)))

(dolist (reader '(read-event read-key))
  (advice-add reader :around #'emacsvox--advice-choice-read-around
              '((name . emacsvox-choice-review) (depth . -90))))

(emacsvox-advice--define-interactive-after-advice
    (next-history-element previous-history-element
     next-line-or-history-element previous-line-or-history-element
     previous-matching-history-element next-matching-history-element)
    "Speak the history or completion element just inserted."
  (emacsvox-advice-completion--history))

(emacsvox-advice--define-interactive-after-advice
    (minibuffer-next-completion minibuffer-previous-completion
                                minibuffer-next-line-completion
                                minibuffer-previous-line-completion)
    "Speak the newly selected minibuffer completion."
  (emacsvox-advice-completion--minibuffer-candidate))

(static-if (fboundp 'minibuffer-next-column-completion)
    (emacsvox-advice--define-interactive-after-advice
        (minibuffer-next-column-completion minibuffer-previous-column-completion)
        "Speak the selected column from the minibuffer."
      (emacsvox-advice-completion--minibuffer-candidate)))

(require 'emacsvox-advice-messages)

(advice-add 'shell-command :around #'emacsvox--advice-shell-command-around
            '((name . emacsvox)))

(advice-add 'map-y-or-n-p :around #'emacsvox--advice-map-y-or-n-p-around
            '((name . emacsvox)))

(advice-add
 'momentary-string-display :around
 #'emacsvox--advice-momentary-string-display-around
 '((name . emacsvox)))

(advice-add
 'progress-reporter-do-update :around
 #'emacsvox--advice-progress-reporter-do-update-around
 '((name . emacsvox)))

(advice-add
 'progress-reporter-done :after
 #'emacsvox--advice-progress-reporter-done-after
 '((name . emacsvox)))

(advice-add
 'minibuffer-message :around
 #'emacsvox--advice-minibuffer-message-around
 '((name . emacsvox)))

(advice-add
 'set-minibuffer-message :around
 #'emacsvox--advice-set-minibuffer-message-around
 '((name . emacsvox)))

(advice-add
 'message :around #'emacsvox--advice-message-around
 '((name . emacsvox)))

(advice-add
 'what-line :around #'emacsvox--advice-what-line-around
 '((name . emacsvox)))

(advice-add
 'count-lines-page :around #'emacsvox--advice-count-lines-page-around
 '((name . emacsvox)))

(advice-add
 'display-message-or-buffer :around
 #'emacsvox--advice-display-message-or-buffer-around
 '((name . emacsvox)))

(with-eval-after-load "eldoc"
  (add-hook 'eldoc-display-functions #'emacsvox-speak-eldoc)
  (advice-add 'eldoc-display-in-echo-area :around #'emacsvox--eldoc-echo-around
              '((name . emacsvox)))
  (voice-setup-add-map
   '((eldoc-highlight-function-argument voice-bolden))
   'emacsvox-advice))

(advice-add
 'ange-ftp-process-handle-hash :around
 #'emacsvox--advice-ange-ftp-process-handle-hash-around
 '((name . emacsvox)))

(cl-declaim (special command-error-function))
(setq command-error-function 'emacsvox-error-handler)
;; Silence messages from async handlers:

(advice-add
 'timer-event-handler :around #'emacsvox--silence-messages-around
 '((name . emacsvox)))

;;;  Advice completion-at-point:

(advice-add
 'completion-at-point :around
 #'emacsvox--advice-completion-at-point-around
 '((name . emacsvox)))

(emacsvox-advice--define-completion-around-advice
 (choose-completion minibuffer-choose-completion minibuffer-choose-completion-or-exit)
 emacsvox--completion-choice-around)

(advice-add
 'choose-completion-string :around #'emacsvox--advice-choose-completion-string-around
 '((name . emacsvox)))

;;;  advice various input functions to speak:

;; read-password--hide-password

(advice-add
 'read-passwd--hide-password :after
 #'emacsvox--advice-read-passwd--hide-password-after
 '((name . emacsvox)))

(advice-add
 'read-passwd-toggle-visibility :after
 #'emacsvox--advice-read-passwd-toggle-visibility-after
 '((name . emacsvox)))

;; `read-key' passes the same prompt to `read-key-sequence-vector'.
(emacsvox-advice--define-read-prompt-advice
 (read-key-sequence read-key-sequence-vector read-char read-char-exclusive))

(advice-add
 'read-char-choice :around #'emacsvox--advice-read-char-choice-around
 '((name . emacsvox)))

;;;  advice completion functions to speak:

(advice-add 'dabbrev--abbrev-at-point :filter-return
            #'emacsvox-advice-completion--abbreviation)
(advice-add 'dabbrev--search :around #'emacsvox-advice-completion--found-word)
(advice-add 'he-dabbrev-search :around #'emacsvox-advice-completion--found-word)
(advice-add 'he-line-search :filter-return #'emacsvox-advice-completion--found-line)
(advice-add 'he-list-search :around #'emacsvox-advice-completion--found-list)
(advice-add 'he-dabbrev-kill-search :filter-return #'emacsvox-advice-completion--kill-word)
(advice-add 'he-whole-kill-search :filter-return #'emacsvox-advice-completion--kill-tail)
(advice-add 'dabbrev--substitute-expansion :around
            #'emacsvox-advice-completion--dabbrev-replace)
(advice-add 'he-init-string :after #'emacsvox-advice-completion--hippie-init)
(advice-add 'he-substitute-string :after #'emacsvox-advice-completion--hippie-replace)

(emacsvox-advice--define-completion-around-advice
 (dabbrev-expand dabbrev-completion) emacsvox--dabbrev-around)

(voice-setup-add-map
 '(
   (completions-annotations voice-annotate)
   (completions-common-part voice-monotone-extra)
   (completions-first-difference voice-bolden)))

(emacsvox-advice--define-completion-around-advice
 (minibuffer-complete-word minibuffer-complete
                           minibuffer-complete-history minibuffer-complete-defaults
                           crm-complete-word crm-complete
                           crm-complete-and-exit
                           crm-minibuffer-complete
                           crm-minibuffer-complete-and-exit)
 emacsvox--minibuffer-completion-around)

(emacsvox-advice--define-completion-around-advice
 (lisp-complete-symbol complete-symbol widget-complete)
 emacsvox--symbol-completion-around)

(define-key minibuffer-local-completion-map "\C-o" 'switch-to-completions)

(advice-add 'complete-with-action :around
            #'emacsvox-advice-completion--observe-choices)

(advice-add 'minibuffer-force-complete :after
            #'emacsvox--advice-minibuffer-force-complete-after '((name . emacsvox)))

;; Tab and explicit choice both replace the field before the prompt can close.
(advice-add 'completion--replace :around
            #'emacsvox-advice-completion--protect-replacement)

;; The order table must see the same string objects as the renderer.
(advice-add
 'display-completion-list :filter-args
 #'emacsvox-advice-completion--protect-buffer-choices
 '((name . emacsvox-buffer-labels) (depth . -10)))

(advice-add
 'display-completion-list :after #'emacsvox-speak-completion--remember-order
 '((name . emacsvox)))

(advice-add
 'switch-to-completions :after
 #'emacsvox--advice-switch-to-completions-after
 '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (next-line-completion previous-line-completion
                          next-completion previous-completion)
    "Speak the newly selected completion."
  (emacsvox-advice-completion--candidate))

(static-if (fboundp 'next-column-completion)
    (emacsvox-advice--define-interactive-after-advice
        (next-column-completion previous-column-completion)
        "Speak the selected column in the completion list."
      (emacsvox-advice-completion--candidate)))

;;;  tmm support

(advice-add
 'tmm-goto-completions :after
 #'emacsvox--advice-tmm-goto-completions-after
 '((name . emacsvox)))

(advice-add
 'tmm-menubar :before #'emacsvox--advice-tmm-menubar-before
 '((name . emacsvox)))

(advice-add
 'tmm-shortcut :after #'emacsvox--advice-tmm-shortcut-after
 '((name . emacsvox)))

;;;  Advice centering and filling commands:

(advice-add
 'center-line :around #'emacsvox--advice-center-line-around
 '((name . emacsvox)))

(advice-add
 'center-region :around #'emacsvox--advice-center-region-around
 '((name . emacsvox)))

(advice-add
 'center-paragraph :around #'emacsvox--advice-center-paragraph-around
 '((name . emacsvox)))

(advice-add
 'fill-paragraph :around #'emacsvox--advice-fill-paragraph-around
 '((name . emacsvox)))

(advice-add
 'lisp-fill-paragraph :around #'emacsvox--advice-lisp-fill-paragraph-around
 '((name . emacsvox)))

(advice-add
 'fill-region :around #'emacsvox--advice-fill-region-around
 '((name . emacsvox)))

;;;  vc:

(voice-setup-add-map
 '(
   (log-edit-header voice-bolden)
   (log-edit-summary voice-lighten)
   (log-edit-unknown-header voice-monotone-extra)))

;; helper function: find out vc version:

;; guess the vc version number from the variable used in minor mode alist
(defvar vc-mode)

(defun emacsvox-vc-get-version-id ()
  "Return VC version id."
  
  (let ((id vc-mode))
    (cond
     ((and vc-mode
           (stringp vc-mode))
      (substring id 5 nil))
     (t " "))))

(defun emacsvox--vc-action-around
    (target read-only-icon writable-icon original arguments)
  "Call ORIGINAL once and announce an interactive VC action.
TARGET identifies the advised command.  READ-ONLY-ICON and WRITABLE-ICON
select feedback from the buffer state before the action.  ARGUMENTS are passed
to ORIGINAL unchanged."
  (if (ems-interactive-p target)
      (let ((announcement
             (format "Checking %s version %s "
                     (if buffer-read-only "out previous " " in new ")
                     (emacsvox-vc-get-version-id))))
        (emacsvox-icon
         (if buffer-read-only read-only-icon writable-icon))
        (let ((result (apply original arguments)))
          (message announcement)
          result))
    (apply original arguments)))

(defun emacsvox--advice-vc-toggle-read-only-around
    (original &rest arguments)
  "Call ORIGINAL once and announce an interactive VC read-only toggle."
  (emacsvox--vc-action-around
   'vc-toggle-read-only 'open-object 'close-object original arguments))

(advice-add
 'vc-toggle-read-only :around
 #'emacsvox--advice-vc-toggle-read-only-around
 '((name . emacsvox)))

(defun emacsvox--advice-vc-refresh-state-around
    (original &rest arguments)
  "Call ORIGINAL with VC refresh messages silenced."
  (ems-with-messages-silenced (apply original arguments)))

(advice-add
 'vc-refresh-state :around
 #'emacsvox--advice-vc-refresh-state-around
 '((name . emacsvox)))

(defun emacsvox--advice-vc-next-action-around
    (original &rest arguments)
  "Call ORIGINAL once and announce an interactive next VC action."
  (emacsvox--vc-action-around
   'vc-next-action 'close-object 'open-object original arguments))

(advice-add
 'vc-next-action :around #'emacsvox--advice-vc-next-action-around
 '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (vc-revert-buffer)
    "Cue completion of an interactive VC buffer revert."
  (emacsvox-icon 'open-object))

(emacsvox-advice--define-interactive-after-advice
    (vc-finish-logentry)
    "Announce completion of an interactive VC log entry."
  (emacsvox-icon 'close-object)
  (message "Checked in version %s " (emacsvox-vc-get-version-id)))

(emacsvox-advice--define-interactive-after-advice
    (vc-dir-next-line vc-dir-previous-line
     vc-dir-next-directory vc-dir-previous-directory)
    "Speak the destination of an interactive VC directory movement."
  (emacsvox-speak-line)
  (emacsvox-icon 'select-object))

(emacsvox-advice--define-interactive-after-advice
    (vc-dir-mark-file vc-dir-mark)
    "Announce an interactive VC directory mark."
  (emacsvox-speak-line)
  (emacsvox-icon 'mark-object))

(emacsvox-advice--define-interactive-after-advice
    (vc-dir)
    "Announce an interactively opened VC directory."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-line))

(emacsvox-advice--define-interactive-after-advice
    (vc-dir-hide-up-to-date)
    "Announce an interactive VC directory filter change."
  (emacsvox-icon 'task-done)
  (emacsvox-speak-line))

(emacsvox-advice--define-interactive-after-advice
    (vc-dir-kill-line)
    "Announce deletion of an interactive VC directory entry."
  (emacsvox-icon 'delete-object)
  (emacsvox-speak-line))

;;;  composing mail

(defvar emacsvox--mail-composition nil
  "Non-nil inside a composition command that owns its opening feedback.
Message sets this to the draft buffer after announcing the field itself.")

(defun emacsvox--open-mail-draft (original arguments)
  "Announce the line reached in the draft opened by ORIGINAL with ARGUMENTS."
  (if emacsvox--mail-composition
      (apply original arguments)
    (let ((emacsvox--mail-composition t))
      (prog1 (apply original arguments)
        (unless (eq emacsvox--mail-composition (current-buffer))
          (save-excursion
            (emacsvox-aural-call-with-submission
             (lambda ()
               (emacsvox-speak--present-physical-line
                nil (list (emacsvox-aural-compatibility-icon 'open-object))))
             :module (or emacsvox-aural-module 'core) :occasion 'state-change
             :interruption-policy (if (and tts-stop-immediately (not tts-quiet)) 'lane 'none)
             :facts '(:role mail-view :mail-view-kind compose :mail-action-kind compose
                      :events (mail-view-opened)))))))))

(defun emacsvox--mail-compose-around (original &rest arguments)
  "Announce the Mail draft once, including when ORIGINAL calls `mail'.
Pass ARGUMENTS through to the composer."
  (emacsvox--open-mail-draft original arguments))

(dolist (command '(mail mail-other-window mail-other-frame))
  (advice-add
   command :around #'emacsvox--mail-compose-around '((name . emacsvox))))

(defun emacsvox--advice-compose-mail-around (original &rest arguments)
  "Read the field reached by interactive ORIGINAL with ARGUMENTS."
  (if (ems-interactive-p 'compose-mail)
      (emacsvox--open-mail-draft original arguments)
    (apply original arguments)))

(advice-add 'compose-mail :around #'emacsvox--advice-compose-mail-around
            '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (mail-text mail-subject mail-cc mail-bcc
     mail-to mail-reply-to mail-fcc)
    "Speak the current mail header field."
  (emacsvox-speak-line))

(emacsvox-advice--define-interactive-after-advice
    (mail-signature)
    "Announce insertion of a mail signature."
  (message "Signed your message"))

(emacsvox-advice--define-interactive-after-advice
    (mail-send-and-exit)
    "Cue sending mail and speak the resulting mode line."
  (emacsvox-icon 'close-object)
  (emacsvox-speak-mode-line))

;;;  misc functions that have to be hand fixed:

(emacsvox-advice--define-interactive-after-advice
    (zap-to-char)
    "Cue deletion and speak the remaining line."
  (emacsvox-icon 'delete-object)
  (emacsvox-speak-line 1))

(emacsvox-advice--define-interactive-after-advice
    (describe-mode)
    "Announce display of mode help."
  (message "Displayed mode help")
  (emacsvox-icon 'help))

(emacsvox-advice--define-interactive-after-advice
    (describe-repeat-maps)
    "Announce display of repeat-mode help."
  (message "Displayed  repeat-mode  help")
  (emacsvox-icon 'help))

(emacsvox-advice--define-interactive-after-advice
    (describe-bindings describe-prefix-bindings isearch-describe-bindings)
    "Announce display of key bindings."
  (message "Displayed key bindings in help window")
  (emacsvox-icon 'help))

(emacsvox-advice--define-interactive-after-advice
    (line-number-mode column-number-mode)
    "Cue a position indicator toggle and speak the resulting mode line."
  (emacsvox-icon 'button)
  (emacsvox-speak-mode-line))

(defun emacsvox--advice-not-modified-after (&optional argument)
  "Provide an auditory icon."
  (when (ems-interactive-p 'not-modified)
    (if argument (emacsvox-icon 'modified-object)
      (emacsvox-icon 'unmodified-object))))

(advice-add
 'not-modified :after #'emacsvox--advice-not-modified-after
 '((name . emacsvox)))

(advice-add
 'comment-dwim :after #'emacsvox--advice-comment-dwim-after
 '((name . emacsvox)))

(advice-add
 'comment-region :around #'emacsvox--advice-comment-region-around
 '((name . emacsvox)))

(advice-add
 'uncomment-region :around #'emacsvox--advice-uncomment-region-around
 '((name . emacsvox)))

(advice-add 'save-buffer :around #'emacsvox--advice-save-buffer-around
            '((name . emacsvox)))
(advice-add 'save-some-buffers :around #'emacsvox--advice-save-some-buffers-around
            '((name . emacsvox)))

(advice-add
 'delete-region :around #'emacsvox--advice-delete-region-around
 '((name . emacsvox)))

(dolist (cmd '(kill-region copy-region-as-kill
               copy-to-register append-to-register prepend-to-register))
  (advice-add cmd :around #'emacsvox--advice-protect-kill-around
              '((name . emacsvox-kill-protection))))

(advice-add 'read-from-kill-ring :around #'emacsvox--advice-read-from-kill-ring-around
            '((name . emacsvox)))
(advice-add 'insert-for-yank :around #'emacsvox--advice-insert-for-yank-around
            '((name . emacsvox)))

(advice-add
 'kill-region :around #'emacsvox--advice-kill-region-around
 '((name . emacsvox)))

(advice-add
 'completion-kill-region :around
 #'emacsvox--advice-completion-kill-region-around
 '((name . emacsvox)))

;; Keep the result after-advice outside this wrapper so its interactive
;; marker survives the original command's interactive visual feedback.
(advice-add
 'kill-ring-save :around #'emacsvox--advice-kill-ring-save-around
 '((name . emacsvox-copy-interruption) (depth . 10)))

(advice-add
 'kill-ring-save :after #'emacsvox--advice-kill-ring-save-after
 '((name . emacsvox)))

(advice-add
 'find-file :after #'emacsvox--advice-find-file-after
 '((name . emacsvox)))

(dolist (command '(kill-buffer kill-current-buffer))
  (advice-add command :around #'emacsvox--advice-kill-buffer-around
              '((name . emacsvox))))

;; Let list modes claim their own interactive quit first.
(advice-add 'quit-window :around #'emacsvox--advice-quit-window-around
            '((name . emacsvox) (depth . 10)))

(dolist (command '(delete-frame delete-other-frames))
  (advice-add command :around #'emacsvox--advice-delete-frame-around
              '((name . emacsvox))))

(dolist (command '(delete-windows-on quit-windows-on delete-completion-window))
  (advice-add command :around #'emacsvox--advice-delete-windows-on-around
              '((name . emacsvox))))

(dolist (command emacsvox--window-split-commands)
  (advice-add command :around #'emacsvox--advice-split-window-around
              '((name . emacsvox))))

(advice-add 'window-swap-states :around #'emacsvox--advice-swap-windows-around
            '((name . emacsvox)))

;; Advice on `other-window-backward' waits for its definition on Emacs 30.
(dolist (target emacsvox--window-selection-commands)
  (advice-add target :around #'emacsvox--advice-other-window-around
              '((name . emacsvox))))

(dolist (target emacsvox--buffer-selection-commands)
  (advice-add target :around #'emacsvox--advice-select-buffer-around
              '((name . emacsvox))))

(emacsvox-advice--define-interactive-after-advice
    (find-file-other-window)
    "Identify the window selected for the file."
  (emacsvox-speak--window-destination 'open-object))

(advice-add
 'pop-to-buffer :after #'emacsvox--advice-pop-to-buffer-after
 '((name . emacsvox)))

(advice-add
 'scratch-buffer :after #'emacsvox--advice-scratch-buffer-after
 '((name . emacsvox)))

(advice-add
 'display-buffer :around #'emacsvox--advice-display-buffer-around
 '((name . emacsvox)))

(advice-add
 'make-frame-command :around #'emacsvox--advice-make-frame-command-around
 '((name . emacsvox)))

(dolist (target '(move-to-window-line move-to-window-line-top-bottom))
  (advice-add target :around #'emacsvox--advice-move-to-window-line-around
              '((name . emacsvox))))

(advice-add
 'rename-buffer :after #'emacsvox--advice-rename-buffer-after
 '((name . emacsvox)))

(advice-add
 'rename-uniquely :after #'emacsvox--advice-rename-uniquely-after
 '((name . emacsvox)))

(defun emacsvox--advice-local-set-key-before (&rest _)
  "Prompt using speech."
  (interactive
   (list (read-key-sequence "Locally bind key:")
         (read-command "To command:"))))

(advice-add
 'local-set-key :before #'emacsvox--advice-local-set-key-before
 '((name . emacsvox)))

(defun emacsvox--advice-global-set-key-before (&rest _)
  "Provide spoken prompts."
  (interactive
   (list (read-key-sequence "Globally bind key:")
         (read-command "To command:"))))

(advice-add
 'global-set-key :before #'emacsvox--advice-global-set-key-before
 '((name . emacsvox)))

(defun emacsvox--advice-modify-syntax-entry-before (&rest _)
  "Provide spoken prompts."
  (interactive
   (list (read-char "Modify syntax for: ")
         (read-string "Syntax Entry: ") current-prefix-arg)))

(advice-add
 'modify-syntax-entry :before
 #'emacsvox--advice-modify-syntax-entry-before
 '((name . emacsvox)))

(require 'emacsvox-advice-help)

(advice-add
 'help-do-xref :around #'emacsvox--help-xref
 '((name . emacsvox)))

(advice-add
 'help-xref-go-back :after
 #'emacsvox--help-history-after
 '((name . emacsvox)))

(advice-add
 'help-xref-go-forward :after
 #'emacsvox--help-history-after
 '((name . emacsvox)))

(dolist (target '(help-view-source help-find-source))
  (advice-add target :filter-return (apply-partially #'emacsvox--help-source target)
              '((name . emacsvox))))

(emacsvox-advice--define-interactive-after-advice
    (help-customize)
    "Announce opening Customize from Help."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

;; Silence help for help

(advice-add
 'help-window-display-message :around
 #'emacsvox--advice-help-window-display-message-around
 '((name . emacsvox)))

(advice-add
 'describe-key :filter-return
 #'emacsvox--advice-describe-key-filter-return
 '((name . emacsvox)))

(advice-add
 'describe-keymap :filter-return
 #'emacsvox--advice-describe-keymap-filter-return
 '((name . emacsvox)))

(advice-add
 'what-cursor-position :around #'emacsvox--advice-what-cursor-position-around
 '((name . emacsvox)))

(advice-add
 'describe-char :around #'emacsvox--advice-describe-char-around
 '((name . emacsvox)))

(advice-add
 'describe-text-properties :around #'emacsvox--advice-describe-text-properties-around
 '((name . emacsvox)))

(advice-add 'describe-current-coding-system-briefly :around
            #'emacsvox--advice-describe-current-coding-system-briefly-around
            '((name . emacsvox)))

(advice-add 'help-fns--editable-variable :around #'emacsvox--protect-variable-help-value
            '((name . emacsvox)))
(add-hook 'help-fns-describe-variable-functions #'emacsvox--protect-variable-help-title)

(dolist (target '(describe-function describe-command describe-variable describe-symbol
                  describe-face describe-font describe-syntax describe-package
                  describe-char-after describe-character-set describe-chars-in-region
                  describe-coding-system describe-current-coding-system
                  describe-current-display-table describe-fontset
                  describe-help-keys describe-input-method describe-language-environment
                  describe-minor-mode describe-minor-mode-from-indicator
                  describe-minor-mode-from-symbol describe-personal-keybindings describe-theme))
  (advice-add target :around (apply-partially #'emacsvox--help-description target)
              '((name . emacsvox))))

(emacsvox-advice--define-interactive-after-advice
    (help-with-tutorial)
    "Speak the tutorial window."
  (tts-set-punctuations 'all)
  (emacsvox-icon 'open-object)
  (emacsvox-speak-predefined-window 1))

(emacsvox-advice--define-interactive-after-advice
    (exchange-point-and-mark)
    "Cue a large movement and speak the line with point highlighted."
  (emacsvox-icon 'large-movement)
  (let ((emacsvox-show-point t))
    (emacsvox-speak-line)))

(dolist (command '(newline newline-and-indent electric-newline-and-maybe-indent))
  (advice-add command :around #'emacsvox--advice-newline-around '((name . emacsvox))))

(defun emacsvox--protect-eval-output (value output &optional no-truncate _char-limit)
  "Keep a private VALUE protected when Emacs prints it to OUTPUT.
Match the exact printed result, respecting NO-TRUNCATE.  Evaluation
itself can edit the buffer, move point or switch to another buffer."
  (when (and (or (buffer-live-p output) (and (eq output t) message-log-max))
             (emacsvox-aural--private-printed-value-p value))
    (let* ((print-length (unless no-truncate eval-expression-print-length))
           (print-level (unless no-truncate eval-expression-print-level))
           (text (prin1-to-string value))
           (public (emacsvox--eval-public-abbreviation value nil text)))
      (with-current-buffer (if (eq output t) (messages-buffer) output)
        (save-restriction
          (widen)
          (let* ((end (if (eq output t) (point-max) (point)))
                 (start (- end (length text))))
            (when (and (not public) (>= start (point-min))
                       (equal text (buffer-substring-no-properties start end)))
              (emacsvox--protect-yanked-range
               start end (emacsvox-aural--printed-mask value) t))))))))

(advice-add 'elisp--eval-last-sexp-print-value :after #'emacsvox--protect-eval-output
            '((name . emacsvox)))

(defun emacsvox--protect-eval-expression (original expression &rest arguments)
  "Protect the result printed by ORIGINAL for EXPRESSION and ARGUMENTS."
  (let ((value (apply original expression arguments)))
    (emacsvox--protect-eval-output
     value (if (car arguments) (current-buffer) t) (cadr arguments))
    value))

(advice-add 'eval-expression :around #'emacsvox--protect-eval-expression
            '((name . emacsvox-eval-output) (depth . 10)))

(defun emacsvox--protect-last-sexp-display (start end value &rest _)
  "Keep VALUE protected from START to END when Return replaces the output."
  (when (emacsvox-aural--private-printed-value-p value)
    (let ((print-length eval-expression-print-length)
          (print-level eval-expression-print-level))
      (unless (emacsvox--eval-public-abbreviation
               value nil (buffer-substring-no-properties start end))
        (emacsvox--protect-yanked-range start end (emacsvox-aural--printed-mask value) t)))))

(advice-add 'last-sexp-setup-props :after #'emacsvox--protect-last-sexp-display
            '((name . emacsvox)))

(defun emacsvox--eval-filter-return (target result)
  "Speak an interactive evaluation RESULT and return it unchanged.
TARGET identifies the evaluation command."
  (when (ems-interactive-p target)
    (let ((tts-chunk-separator-syntax " .<>()$\"'")
          (text (emacsvox--eval-result-text result)))
      (unless (string-empty-p text)
        (tts-with-punctuations 'all
          (emacsvox-aural-submit
           text :module 'core :occasion 'inspection
           :interruption-policy (if tts-stop-immediately 'lane 'none))))))
  result)

(defun emacsvox--advice-eval-last-sexp-filter-return (result)
  "Speak an interactive `eval-last-sexp' RESULT and return it."
  (emacsvox--eval-filter-return 'eval-last-sexp result))

(advice-add
 'eval-last-sexp :filter-return
 #'emacsvox--advice-eval-last-sexp-filter-return
 '((name . emacsvox)))

(defun emacsvox--advice-eval-expression-filter-return (result)
  "Speak an interactive `eval-expression' RESULT and return it."
  (emacsvox--eval-filter-return 'eval-expression result))

(advice-add
 'eval-expression :filter-return
 #'emacsvox--advice-eval-expression-filter-return
 '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (shell)
    "Cue an interactive shell and speak its mode line."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

(emacsvox-advice--define-interactive-after-advice
    (find-tag pop-tag-mark tags-loop-continue)
    "Announce the destination of an interactive tag navigation command."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-line))

(defun emacsvox--advice-call-last-kbd-macro-around
    (original &rest arguments)
  "Call ORIGINAL once and announce an interactive keyboard macro."
  (if (ems-interactive-p 'call-last-kbd-macro)
      (let (result)
        (ems-with-messages-silenced
          (let ((tts-quiet t)
                (emacsvox-use-icons nil))
            (setq result (apply original arguments))))
        (message "Executed macro. ")
        (emacsvox-icon 'task-done)
        result)
    (apply original arguments)))

(advice-add
 'call-last-kbd-macro :around
 #'emacsvox--advice-call-last-kbd-macro-around
 '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (kbd-macro-query)
    "Announce that a keyboard macro will prompt at this point."
  (message "Will prompt at this point in macro"))

(emacsvox-advice--define-interactive-before-advice
    (start-kbd-macro)
    "Announce the start of keyboard macro definition."
  (emacsvox-icon 'open-object)
  (tts-speak "Started defining a keyboard macro "))

(emacsvox-advice--define-interactive-after-advice
    (end-kbd-macro)
    "Announce the end of keyboard macro definition."
  (emacsvox-icon 'close-object)
  (tts-speak "Finished defining keyboard macro "))

;; you DONT WANT TO SUSPEND EMACS WITHOUT CONFIRMATION

(defun emacsvox--advice-suspend-emacs-around (original &rest arguments)
  "Ask for confirmation."
  (let ((confirmation (yes-or-no-p "Do you want to suspend emacs ")))
    (cond
     (confirmation
      (message "Suspending Emacs ")
      (apply original arguments))
     (t (message "Not suspending emacs")))))

(advice-add
 'suspend-emacs :around #'emacsvox--advice-suspend-emacs-around
 '((name . emacsvox)))

(advice-add
 'downcase-region :around #'emacsvox--advice-downcase-region-around
 '((name . emacsvox)))

(advice-add
 'upcase-region :around #'emacsvox--advice-upcase-region-around
 '((name . emacsvox)))

(advice-add
 'capitalize-region :around #'emacsvox--advice-capitalize-region-around
 '((name . emacsvox)))

(defun emacsvox--restriction-description (command)
  "Describe the text accessible after COMMAND."
  (let ((narrowed (buffer-narrowed-p)))
    (cond
     ((eq command 'narrow-to-defun)
      (concat (if narrowed "Narrowed to " "Whole buffer, ")
              (pcase (emacsvox-speak--function-name)
                ('hidden "a function with a hidden name")
                ('nil "a function")
                (name (concat "function " name)))))
     ((not narrowed)
      (if buffer-read-only "Whole buffer accessible, read-only" "Whole buffer accessible"))
     (t
      (let ((lines (count-lines (point-min) (point-max))))
        (concat (if (eq command 'widen) "Still narrowed to " "Narrowed to ")
                (pcase lines
                  (0 "an empty region")
                  (1 "1 line")
                  (_ (format "%d lines" lines)))))))))

(defun emacsvox--restriction-around (command original arguments)
  "Report the actual restriction after ORIGINAL runs with ARGUMENTS.
Only a change in bounds warrants a change cue.  A labelled restriction
can prevent COMMAND from exposing the whole buffer."
  (if (not (ems-interactive-p command)) (apply original arguments)
    (let ((start (point-min)) (end (point-max)))
      (prog1 (apply original arguments)
        (let* ((changed (or (/= start (point-min)) (/= end (point-max))))
               (icon (when changed
                       (cond ((not (buffer-narrowed-p)) 'open-object)
                             ((not (eq command 'widen)) 'mark-object)))))
          (emacsvox--speak-region-result
           (emacsvox--restriction-description command)
           (if changed 'state-change 'inspection) nil icon))))))

(defun emacsvox--advice-narrow-to-region-around (original &rest arguments)
  "Report the result of `narrow-to-region' after ORIGINAL runs with ARGUMENTS."
  (emacsvox--restriction-around 'narrow-to-region original arguments))

(advice-add 'narrow-to-region :around #'emacsvox--advice-narrow-to-region-around
            '((name . emacsvox)))

(defun emacsvox--advice-narrow-to-page-around (original &rest arguments)
  "Report the result of `narrow-to-page' after ORIGINAL runs with ARGUMENTS."
  (emacsvox--restriction-around 'narrow-to-page original arguments))

(advice-add 'narrow-to-page :around #'emacsvox--advice-narrow-to-page-around
            '((name . emacsvox)))

(defun emacsvox--advice-narrow-to-defun-around (original &rest arguments)
  "Report the result of `narrow-to-defun' after ORIGINAL runs with ARGUMENTS."
  (emacsvox--restriction-around 'narrow-to-defun original arguments))

(advice-add 'narrow-to-defun :around #'emacsvox--advice-narrow-to-defun-around
            '((name . emacsvox)))

(defun emacsvox--advice-widen-around (original &rest arguments)
  "Report the result of `widen' after ORIGINAL runs with ARGUMENTS."
  (emacsvox--restriction-around 'widen original arguments))

(advice-add 'widen :around #'emacsvox--advice-widen-around
            '((name . emacsvox)))

(advice-add
 'delete-other-windows :around #'emacsvox--advice-delete-other-windows-around
 '((name . emacsvox)))

(advice-add
 'delete-window :around #'emacsvox--advice-delete-window-around
 '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (shrink-window shrink-window-if-larger-than-buffer balance-windows)
    "Announce the current window dimensions."
  (message "Current window has %s lines and %s columns"
           (window-height) (window-width)))

(dolist (command '(transpose-chars transpose-lines transpose-words transpose-sexps))
  (advice-add command :around #'emacsvox--advice-transpose-around
              '((name . emacsvox))))

(advice-add
 'open-line :after #'emacsvox--advice-open-line-after
 '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (abort-recursive-edit)
    "Announce an aborted recursive edit."
  (message "Aborting recursive edit"))

(emacsvox-advice--define-interactive-after-advice
    (undo undo-redo undo-only)
    "Speak the result and modified state of an interactive undo command."
  (let ((emacsvox-show-point t))
    (emacsvox-speak-line))
  (if (buffer-modified-p)
      (emacsvox-icon 'modified-object)
    (emacsvox-icon 'unmodified-object)))

(emacsvox-advice--define-interactive-after-advice
    (view-emacs-news)
    "Cue and speak the mode line after displaying Emacs news."
  (emacsvox-speak--destination 'open-object))

(advice-add
 'help-form-show :around #'emacsvox--help-form
 '((name . emacsvox)))

(defcustom emacsvox-speak-tooltips nil
  "Enable to get tooltips spoken."
  :type 'boolean
  :group 'emacsvox)

(defun emacsvox--tooltip-show-after (help &optional popup)
  "Speak nonblank HELP once.  Play the final Help cue unless POPUP is set."
  (when (and emacsvox-speak-tooltips (stringp help))
    (let ((text (emacsvox-aural--feedback-copy help t)))
      (unless (string-blank-p text)
        (emacsvox-aural-submit
         text :module 'core :occasion 'inspection
         :delivery-policy (if tts-stop-immediately 'replaceable 'ordered)
         :interruption-policy (if tts-stop-immediately 'lane 'none)
         :compatibility-actions
         (unless popup (list (emacsvox-aural-compatibility-icon 'help 'after))))))))

(declare-function tooltip-help-tips "tooltip" (event))
(defvar tooltip-functions)

(defun emacsvox--advice-tooltip-show-help-around
    (original help &rest arguments)
  "Call `tooltip-show-help' quietly and speak a new popup tip."
  (let ((result (ems-with-messages-silenced (apply original help arguments))))
    ;; A new popup schedules a timer.  On a text display the echo area
    ;; handles the tip directly in Emacs 30 or via the timer in Emacs 31.
    (when (and (timerp result)
               (or (display-graphic-p)
                   (not (memq #'tooltip-help-tips (bound-and-true-p tooltip-functions)))))
      (emacsvox--tooltip-show-after help t))
    result))

(advice-add
 'tooltip-show-help :around
 #'emacsvox--advice-tooltip-show-help-around
 '((name . emacsvox)))

(defun emacsvox--advice-tooltip-show-help-non-mode-around
    (original help &rest arguments)
  "Silence the echo message.  The after advice presents HELP and its cue."
  (ems-with-messages-silenced (apply original help arguments)))

(advice-add
 'tooltip-show-help-non-mode :around
 #'emacsvox--advice-tooltip-show-help-non-mode-around
 '((name . emacsvox-tooltip-around)))

(defun emacsvox--advice-tooltip-show-help-non-mode-after
    (help &rest _)
  "Speak HELP after `tooltip-show-help-non-mode'."
  (emacsvox--tooltip-show-after help))

(advice-add
 'tooltip-show-help-non-mode :after
 #'emacsvox--advice-tooltip-show-help-non-mode-after
 '((name . emacsvox-tooltip-after)))

(defun emacsvox--advice-tooltip-sho-after (help &rest _)
  "Speak HELP after the legacy `tooltip-sho' entry point."
  (emacsvox--tooltip-show-after help))

(advice-add
 'tooltip-sho :after #'emacsvox--advice-tooltip-sho-after
 '((name . emacsvox)))

;;;  Emacs server
(add-hook 'server-done-hook
          #'(lambda nil
              (emacsvox-icon 'close-object)))

(add-hook 'server-switch-hook 'emacsvox-speak-announce-server-buffer)

(emacsvox-advice--define-interactive-after-advice
    (server-start)
    "Cue completion of an interactive Emacs server start."
  (emacsvox-icon 'task-done))

(emacsvox-advice--define-interactive-after-advice
    (server-edit)
    "Speak the mode line after interactively finishing a server edit."
  (emacsvox-speak-mode-line))

;;;  view echo area

(advice-add 'view-echo-area-messages :filter-return #'emacsvox--view-messages)

;;;  selective display

(defun emacsvox--advice-set-selective-display-after (argument)
  "Announce selective display set to ARGUMENT interactively."
  (when (ems-interactive-p 'set-selective-display)
    (message "Set selective display to %s" argument)
    (emacsvox-icon 'button)))

(advice-add
 'set-selective-display :after
 #'emacsvox--advice-set-selective-display-after
 '((name . emacsvox)))

;;;  avoid chatter when byte compiling etc

(defun emacsvox--advice-byte-compile-file-around
    (original &rest arguments)
  "Call ORIGINAL and report the outcome of interactive byte compilation."
  (if (not (ems-interactive-p 'byte-compile-file))
      (apply original arguments)
    (emacsvox-aural-submit
     "Byte compiling" :module 'core :occasion 'state-change
     :facts '(:role code-operation :code-operation-kind byte-compile-file
              :events (operation-started)))
    (let ((result (ems-with-messages-silenced (apply original arguments))))
      (pcase-let ((`(,text ,event ,cue)
                   (pcase result
                     ('no-byte-compile '("Byte compilation skipped" activity-ended nil))
                     ('nil '("Byte compilation failed" operation-failed warn-user))
                     (_ (list (if (cadr arguments)
                                  "Byte compiled and loaded"
                                "Byte compiled")
                              'operation-completed 'task-done)))))
        (emacsvox-aural-submit
         text :module 'core :occasion 'state-change
         :facts (list :role 'code-operation :code-operation-kind 'byte-compile-file
                      :events (list event))
         :compatibility-actions (when cue (list (emacsvox-aural-compatibility-icon cue)))))
      result)))

(advice-add
 'byte-compile-file :around #'emacsvox--advice-byte-compile-file-around
 '((name . emacsvox)))

;;;  Stop talking if activity

(emacsvox-advice--define-interactive-before-advice
    (recenter-top-bottom recenter)
    "Speak the current line before interactive recentering."
  (emacsvox-speak-line))

(emacsvox-advice--define-interactive-after-advice
    (beginning-of-line move-beginning-of-line)
    "Speak after moving interactively to the beginning of a line."
  (emacsvox-speak-line)
  (emacsvox-icon 'left))

(emacsvox-advice--define-interactive-after-advice
    (end-of-line move-end-of-line)
    "Speak the column after moving interactively to the end of a line."
  (emacsvox-speak-current-column)
  (emacsvox-icon 'right))

;;;  yanking and popping

(defun emacsvox--yank-text (start end)
  "Describe the paste from START to END without reading outside it."
  (let ((size (- end start)))
    (cond
     ((emacsvox--password-yank-p start end) "dot")
     ;; Explicit region reading can switch to a windowful for a large
     ;; region.  A paste must leave the window layout and point alone.
     ((>= size ems--large-text-size)
      (if (emacsvox--selection-private-p start end)
          "Pasted text includes hidden content"
        (format "Pasted %d characters" size)))
     ((emacsvox--insertion-invisible-p start end) "Pasted hidden text")
     (t
      (let ((text (emacsvox-speak-region-content start end)))
        (cond
         ((not (string-blank-p text)) text)
         ((emacsvox--selection-private-p start end) "Pasted text includes hidden content")
         ((string-match-p "\\` +\\'" text)
          (format "Pasted %d space%s" size (if (= size 1) "" "s")))
         ((string-match-p "\\`\t+\\'" text)
          (format "Pasted %d tab%s" size (if (= size 1) "" "s")))
         ((equal text "\n") "Pasted a line break")
         (t (format "Pasted %d whitespace characters" size))))))))

(defun emacsvox--rectangle-yank-text (rows)
  "Describe only the pieces in ROWS, in the order Emacs inserted them.
Apply the paste limit to the combined size, excluding padding."
  (let ((size (cl-loop for (_ start end) in rows sum (- end start))))
    (if (>= size ems--large-text-size)
        (if (cl-some (lambda (row) (apply #'emacsvox--selection-private-p (cdr row))) rows)
            "Pasted text includes hidden content"
          (format "Pasted %d characters" size))
      (let ((parts
             (cl-loop for (_ start end) in rows
                      unless (emacsvox--insertion-invisible-p start end)
                      collect (emacsvox--yank-text start end))))
        (if parts (string-join parts "\n") "Pasted hidden text")))))

(defun emacsvox--present-yank (rows &optional module)
  "Read the paste between point and mark or its separate ROWS.
Use MODULE when the command identifies the source of the paste."
  (let* ((emacsvox-aural-module (or module emacsvox-aural-module))
         (other (or (mark t) (point)))
         (start (min other (point))) (end (max other (point))))
    (cond
     ;; A zero-width rectangle can move point to another line.
     ((or (= start end) (and (cdr rows) (cl-loop for (_ a b) in rows always (= a b))))
      (emacsvox--speak-region-result "Nothing pasted"))
     ;; The password reader supplies its own edit echo.
     ((emacsvox-aural--password-input-start) (emacsvox-icon 'yank-object))
     (t
      (emacsvox-aural-submit
       (if (cdr rows) (emacsvox--rectangle-yank-text rows)
         (emacsvox--yank-text start end))
       :module (or module emacsvox-aural-submission-module emacsvox-aural-module 'core)
       :occasion 'edit
       :facts '(:events (object-changed))
       :compatibility-actions (list (emacsvox-aural-compatibility-icon 'yank-object))
       :delivery-policy 'replaceable :replacement-key 'speaker
       :interruption-policy 'lane)))))

(defconst emacsvox--yank-commands
  '(yank yank-pop yank-from-kill-ring yank-in-context insert-register))

(defun emacsvox--advice-yank-around (original &rest arguments)
  "Collect the rows of an interactive paste and report the result once."
  (if-let* ((command (cl-find-if #'ems-interactive-p emacsvox--yank-commands)))
      (let ((emacsvox--yank-rows (list (current-buffer))))
        (prog1 (apply original arguments)
          (emacsvox--present-yank (nreverse (cdr emacsvox--yank-rows))
                                  (and (eq command 'insert-register) 'register))))
    (apply original arguments)))

(dolist (command emacsvox--yank-commands)
  (advice-add command :around #'emacsvox--advice-yank-around '((name . emacsvox))))

;;;  advice non-incremental searchers

(add-hook 'minibuffer-setup-hook #'emacsvox-search--prepare-query)

(advice-add 'funcall-interactively :around #'emacsvox-search--interactive-around
            '((name . emacsvox-search)))

;;;  customize isearch:

;; Fix key bindings:

(defvar isearch-mode-map)
(defvar minibuffer-local-isearch-map)
(defvar emacsvox-prefix)

(define-key minibuffer-local-isearch-map
            emacsvox-prefix 'emacsvox-keymap)
(define-key isearch-mode-map emacsvox-prefix 'emacsvox-keymap)
(define-key isearch-mode-map "\M-y" 'isearch-yank-pop)
;; face navigators
(define-key isearch-mode-map (kbd "M-C-b") 'emacsvox-speak-face-backward )
(define-key isearch-mode-map (kbd "M-C-f") 'emacsvox-speak-face-forward )
;; ISearch setup/teardown

(add-hook 'isearch-mode-hook 'emacsvox-isearch-setup)
(add-hook 'isearch-mode-end-hook 'emacsvox-isearch-teardown)
;; `isearch-mode-end-hook-quit' is a boolean bound while the end hook runs,
;; not a separate hook.  The end hook above handles both exit and quit.

(advice-add 'isearch-yank-internal :around #'emacsvox--advice-isearch-yank-internal-around
            '((name . emacsvox)))
(advice-add 'isearch-yank-string :around #'emacsvox--advice-isearch-yank-string-around
            '((name . emacsvox)))
(advice-add 'isearch-yank-from-kill-ring :around
            #'emacsvox--advice-isearch-yank-from-kill-ring-around '((name . emacsvox)))
(advice-add 'read-from-kill-ring :filter-return #'emacsvox-isearch--selected-kill
            '((name . emacsvox-isearch)))
(advice-add 'isearch-update-from-string-properties :before
            #'emacsvox-isearch--protect-resumed-query '((name . emacsvox)))
(advice-add 'isearch-process-search-string :filter-args
            #'emacsvox--advice-isearch-process-search-string-args '((name . emacsvox)))
(advice-add 'isearch-message :around #'emacsvox--advice-isearch-message-around
            '((name . emacsvox)))

(dolist (command '(isearch-repeat-forward isearch-repeat-backward
                   isearch-beginning-of-buffer isearch-end-of-buffer
                   isearch-search-and-update))
  (advice-add command :around #'emacsvox--advice-isearch-result-around
              '((name . emacsvox))))

(advice-add
 'isearch-search :after #'emacsvox--advice-isearch-search-after
 '((name . emacsvox)))

;; On a successful search `isearch-abort' signals quit.  It returns
;; normally only when it has restored an earlier search state.
(dolist (command '(isearch-delete-char isearch-abort))
  (advice-add command :after #'emacsvox--advice-isearch-delete-char-after
              '((name . emacsvox))))

(dolist (command '(isearch-yank-word isearch-yank-kill isearch-yank-line
                   isearch-ring-advance isearch-ring-retreat
                   isearch-ring-advance-edit isearch-ring-retreat-edit))
  (advice-add command :around #'emacsvox-isearch--query-around '((name . emacsvox))))

;; Note the advice on the next two toggle commands
;; checks the variable being toggled.
;; When our advice is called, emacs has not yet reflected
;; the newly toggled state.

(advice-add
 'isearch-toggle-case-fold :after
 #'emacsvox--advice-isearch-toggle-case-fold-after
 '((name . emacsvox)))

(advice-add
 'isearch-toggle-regexp :after
 #'emacsvox--advice-isearch-toggle-regexp-after
 '((name . emacsvox)))

(advice-add 'isearch-occur :filter-args #'emacsvox-isearch--protect-occur-regexp
            '((name . emacsvox-privacy)))

;;;  marking objects produces auditory icons

;; Prevent push-mark from displaying its mark set message
;; when called from functions that know better.

(defun emacsvox--advice-push-mark-around
    (original &rest arguments)
  "Call ORIGINAL with the mark-set message silenced."
  (ems-with-messages-silenced (apply original arguments)))

(advice-add
 'push-mark :around #'emacsvox--advice-push-mark-around
 '((name . emacsvox)))

(defun emacsvox--present-local-mark (jump)
  "Present the line after a mark JUMP or a change in activation."
  (let* ((cleared (and (not jump) (not mark-active)))
         (emacsvox-show-point t)
         (emacsvox-aural-submission-module (or emacsvox-aural-module 'core))
         (emacsvox-aural-submission-occasion (if jump 'navigation 'state-change))
         ;; Activation also rereads the current line.  Replace stale readings.
         (emacsvox-aural-submission-delivery-policy 'replaceable)
         (emacsvox-aural-submission-interruption-policy 'lane)
         (emacsvox-aural-submission-facts
          (cond (jump (emacsvox-advice--navigation-facts))
                (cleared '(:events (selection-cleared)))
                ((use-region-p) '(:events (state-changed) :states (selected)))
                (t '(:events (state-changed))))))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon
                (if cleared 'deselect-object 'mark-object))))))

(defun emacsvox--present-global-mark ()
  "Read the destination and identify its buffer on the notification channel."
  (let ((emacsvox-aural-submission-module (or emacsvox-aural-module 'core)))
    (let ((emacsvox-show-point t)
          (emacsvox-aural-submission-facts (emacsvox-advice--navigation-facts)))
      (emacsvox-speak-line))
    (emacsvox-aural-submit-notification
     (emacsvox-aural--spoken-buffer-name)
     :occasion 'navigation :module emacsvox-aural-submission-module
     :facts (emacsvox-aural--buffer-entry-facts (current-buffer))
     :replacement-key 'global-mark)))

(emacsvox-advice--define-interactive-after-advice
    (set-mark-command push-mark-command)
    "Distinguish activation from a repeated mark jump."
  ;; Emacs sets this-command to the operation it delegated to.
  (if (eq this-command 'pop-global-mark)
      (emacsvox--present-global-mark)
    (emacsvox--present-local-mark (eq this-command 'pop-to-mark-command))))

(emacsvox-advice--define-interactive-after-advice
    (pop-to-mark-command)
    "Announce the destination of a local mark jump."
  (emacsvox--present-local-mark t))

(defun emacsvox--advice-pop-global-mark-after ()
  "Speak the destination and buffer after popping the global mark."
  (when (ems-interactive-p 'pop-global-mark)
    (emacsvox--present-global-mark)))

(advice-add
 'pop-global-mark :after #'emacsvox--advice-pop-global-mark-after
 '((name . emacsvox)))

(defun emacsvox--selection-result (text selected)
  "Present TEXT once, with selection feedback only for a nonempty SELECTED range."
  (let ((emacsvox-aural-submission-facts (when selected '(:states (selected)))))
    (setq emacsvox-last-message (emacsvox-aural--feedback-copy text))
    (emacsvox--speak-region-result text 'state-change nil (and selected 'mark-object))))

(defun emacsvox--selection-private-p (start end)
  "Check START through END before reporting a character count."
  (let ((pos start))
    (while (and (< pos end)
                (not (or (emacsvox-aural--concealed-at-p pos)
                         (invisible-p pos))))
      (setq pos (next-char-property-change pos end)))
    (or (< pos end)
        (and selective-display (emacsvox-aural--selective-ranges start end) t))))

(defun emacsvox--marked-lines-after (target object)
  "Announce the extent of OBJECT marked by TARGET."
  (when (ems-interactive-p target)
    (let* ((other (or (mark t) (point)))
           (start (min (point) other)) (end (max (point) other))
           (lines (count-lines start end))
           (short (memq target '(mark-sexp mark-end-of-sentence))))
      (emacsvox--selection-result
       (cond
        ((= start end) "No text marked")
        ((and short (= lines 1))
         (if (emacsvox--selection-private-p start end)
             "Marked text includes hidden content"
           (format "Marked %s containing %d character%s"
                   object (- end start) (if (= 1 (- end start)) "" "s"))))
        ((and (eq target 'mark-whole-buffer) (buffer-narrowed-p))
         (format "Marked %d line%s in the narrowed buffer" lines (if (= 1 lines) "" "s")))
        (t (format "Marked %s %s %d line%s"
                   object (if short "spanning" "containing") lines (if (= 1 lines) "" "s"))))
       (< start end)))))

(defun emacsvox--advice-mark-defun-after (&rest _)
  "Announce the definition marked interactively."
  (emacsvox--marked-lines-after 'mark-defun "definition"))

(advice-add
 'mark-defun :after #'emacsvox--advice-mark-defun-after
 '((name . emacsvox)))

(defun emacsvox--advice-mark-whole-buffer-after (&rest _)
  "Announce the buffer marked interactively."
  (emacsvox--marked-lines-after 'mark-whole-buffer "buffer"))

(advice-add
 'mark-whole-buffer :after
 #'emacsvox--advice-mark-whole-buffer-after
 '((name . emacsvox)))

(defun emacsvox--advice-mark-paragraph-after (&rest _)
  "Announce the paragraph marked interactively."
  (emacsvox--marked-lines-after 'mark-paragraph "paragraph"))

(advice-add
 'mark-paragraph :after #'emacsvox--advice-mark-paragraph-after
 '((name . emacsvox)))

(defun emacsvox--advice-mark-page-after (&rest _)
  "Announce the page marked interactively."
  (emacsvox--marked-lines-after 'mark-page "page"))

(advice-add
 'mark-page :after #'emacsvox--advice-mark-page-after
 '((name . emacsvox)))

(defun emacsvox--advice-mark-word-after (&rest _)
  "Announce the word marked interactively."
  (when (ems-interactive-p 'mark-word)
    (let* ((other (mark 'force))
           (source (and other (emacsvox-aural-source-substring (point) other))))
      (if (or (not source) (string-blank-p source))
          (message "No word marked")
        (emacsvox-icon 'mark-object)
        (let ((text (emacsvox-aural--feedback-copy source t)))
          (if (string-blank-p text)
              (message "Marked hidden text")
            (message "Word %s marked" text)))))))

(advice-add
 'mark-word :after #'emacsvox--advice-mark-word-after
 '((name . emacsvox)))

(defun emacsvox--advice-mark-sexp-after (&rest _)
  "Announce the S-expression marked interactively."
  (emacsvox--marked-lines-after 'mark-sexp "S expression"))

(advice-add
 'mark-sexp :after #'emacsvox--advice-mark-sexp-after
 '((name . emacsvox)))

(defun emacsvox--advice-mark-end-of-sentence-after (&rest _)
  "Announce the sentence marked interactively."
  (emacsvox--marked-lines-after 'mark-end-of-sentence "sentence"))

(advice-add
 'mark-end-of-sentence :after
 #'emacsvox--advice-mark-end-of-sentence-after
 '((name . emacsvox)))

;;;  emacs registers

(emacsvox-advice--define-interactive-after-advice
    (point-to-register)
    "Cue storing point or the current frame configuration in a register."
  (emacsvox-icon 'mark-object)
  (if current-prefix-arg
      (message "Stored current frame configuration")
    (emacsvox-speak-line)))

(defun emacsvox--advice-copy-to-register-around (original register start end &rest options)
  "Report the selection ORIGINAL stores in REGISTER with OPTIONS.
Count START to END before a cut can remove the selected lines."
  (if (not (ems-interactive-p 'copy-to-register))
      (apply original register start end options)
    (let* ((lines (count-lines start end))
           (count (if (> lines 1) lines (abs (- end start))))
           (size (buffer-size)))
      (prog1 (apply original register start end options)
        ;; A mode can extract the region without deleting it.
        (when (get-register register)
          (let ((cut (and (car options) (< (buffer-size) size))))
            (emacsvox-aural-submit-notification
             (format "%s %d %s%s to register %s"
                     (if cut "Cut" "Copied") count
                     (if (> lines 1) "line" "character") (if (= count 1) "" "s")
                     (ems-canonicalize-key-description (single-key-description register)))
             :module 'register :occasion (if cut 'edit 'state-change)
             :facts (if cut '(:events (object-changed) :edit-operation deletion)
                      '(:events (operation-completed))))))))))

(advice-add
 'copy-to-register :around #'emacsvox--advice-copy-to-register-around
 '((name . emacsvox)))

(defun emacsvox--register-printed-rows (value verbose result)
  "Return the parts of VALUE printed by Emacs, starting with the last.
For a short text preview, RESULT is the excerpt returned by `princ'.
Use its position in VALUE because Emacs can remove all text properties
before printing.  A VERBOSE description includes every row."
  (cond
   ((not (stringp value)) (if verbose (reverse value) (list (car value))))
   (verbose (list value))
   ((stringp result)
    (when-let* ((start (string-search result value)))
      (list (substring value start (+ start (length result))))))))

(defun emacsvox--restore-register-rows (rows start)
  "Restore speech marks on printed ROWS between START and point.
Match from the end, so identical text in Emacs’s introduction stays
untouched.  A rectangle can contain the same row several times."
  (save-excursion
    (save-match-data
      (let ((case-fold-search nil) (search-spaces-regexp nil))
        (dolist (row rows)
          (when (and (stringp row) (not (string-empty-p row))
                     (search-backward row start t))
            (emacsvox--restore-inserted-masks (point) (emacsvox-aural--mask-passwords row))
            (emacsvox--restore-inserted-voices (point) (+ (point) (length row)) row)))))))

(defun emacsvox--advice-register-val-describe-around (original value verbose)
  "Keep masks and deliberate voices when ORIGINAL prints VALUE in a buffer.
Both the VERBOSE view and the previews print plain text.  Restore only
the speech properties of matching text, leaving folds with the source."
  (if (not (and (buffer-live-p standard-output)
                (or (stringp value) (and (consp value) (stringp (car value))))))
      (funcall original value verbose)
    (let* ((output standard-output)
           (start (with-current-buffer output (point)))
           (result (funcall original value verbose)))
      (when (buffer-live-p output)
        (with-current-buffer output
          (emacsvox--restore-register-rows
           (emacsvox--register-printed-rows value verbose result) start)))
      result)))

(with-eval-after-load 'register
  (advice-add 'register-val-describe :around
              #'emacsvox--advice-register-val-describe-around '((name . emacsvox))))

(defun emacsvox--read-register-output ()
  "Read the printed register description with its opening sound."
  (when-let* ((output (get-buffer "*Output*")))
    (with-current-buffer output
      (if (or tts-quiet (= (point-min) (point-max)))
          (emacsvox-icon 'open-object)
        (emacsvox-aural-submit
         (emacsvox-aural-source-substring (point-min) (point-max))
         :module 'register :occasion 'inspection :facts '(:events (operation-completed))
         :interruption-policy (if tts-stop-immediately 'lane 'none)
         :compatibility-actions
         (list (emacsvox-aural-compatibility-icon 'open-object 'after)))))))

(defun emacsvox--advice-view-register-around (original register)
  "Read the description ORIGINAL displays, or identify an empty REGISTER."
  (cond
   ((not (ems-interactive-p 'view-register)) (funcall original register))
   ((not (get-register register))
    ;; Keep Emacs's message and leave any previous output buffer alone.
    (prog1 (let ((emacsvox-speak-messages nil)) (funcall original register))
      (emacsvox-aural-submit-notification
       (format "Register %s is empty"
               (ems-canonicalize-key-description (single-key-description register)))
       :module 'register :occasion 'inspection :facts '(:events (operation-failed)))))
   (t (prog1 (funcall original register) (emacsvox--read-register-output)))))

(advice-add 'view-register :around #'emacsvox--advice-view-register-around
            '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (jump-to-register)
    "Speak the line reached by jumping to a register."
  (let ((emacsvox-show-point t))
    (emacsvox-speak-line)))

(emacsvox-advice--define-interactive-after-advice
    (insert-parentheses)
    "Speak the inserted parentheses and cue the opened object."
  (emacsvox-speak-line)
  (emacsvox-icon 'open-object))

(defun emacsvox--advice-window-configuration-to-register-after
    (register &rest _)
  "Announce an interactive window configuration copy to REGISTER."
  (when (ems-interactive-p 'window-configuration-to-register)
    (message "Copied window configuration to register %c" register)))

(advice-add
 'window-configuration-to-register :after
 #'emacsvox--advice-window-configuration-to-register-after
 '((name . emacsvox)))

(defun emacsvox--advice-frameset-to-register-after (register)
  "Announce an interactive frameset copy to REGISTER."
  (when (ems-interactive-p 'frameset-to-register)
    (message "Copied frame  configuration to register %c" register)))

(advice-add
 'frameset-to-register :after
 #'emacsvox--advice-frameset-to-register-after
 '((name . emacsvox)))

(defun emacsvox--advice-frame-configuration-to-register-after
    (register &rest _)
  "Announce an interactive frame configuration copy to REGISTER."
  (when (ems-interactive-p 'frame-configuration-to-register)
    (message "Copied frame  configuration to register %c" register)))

(advice-add
 'frame-configuration-to-register :after
 #'emacsvox--advice-frame-configuration-to-register-after
 '((name . emacsvox)))

;;;  set up clause boundaries for specific modes:

(add-hook 'help-mode-hook #'emacsvox-speak-adjust-clause-boundaries)
(add-hook 'help-mode-hook #'emacsvox-pronounce-toggle-dictionaries)
(add-hook 'text-mode-hook #'emacsvox-speak-adjust-clause-boundaries)

;;;  setup minibuffer hooks:

(add-hook 'minibuffer-setup-hook 'emacsvox-minibuffer-setup-hook 'at-end)

(add-hook 'minibuffer-exit-hook #'emacsvox-minibuffer-exit-hook)
(cl-declaim (special minibuffer-mode-map))
(define-key minibuffer-mode-map (kbd "C-c a") 'emacsvox-filter-after)
(define-key minibuffer-mode-map (kbd "C-c b") 'emacsvox-filter-before)
(define-key minibuffer-local-completion-map (kbd "C-c a") 'emacsvox-filter-after)
(define-key minibuffer-local-completion-map (kbd "C-c b")
            'emacsvox-filter-before)
(define-key minibuffer-local-ns-map (kbd "C-c a") 'emacsvox-filter-after)
(define-key minibuffer-local-ns-map (kbd "C-c b") 'emacsvox-filter-before)
;;;  Advice occur

(advice-add 'occur-1 :around #'emacsvox-occur--collect-around
            '((name . emacsvox)))
(advice-add 'match-substitute-replacement :around #'emacsvox-occur--protect-collection
            '((name . emacsvox-occur)))
(advice-add 'occur-engine-line :around #'emacsvox-occur--protect-line
            '((name . emacsvox)))
(dolist (command '(occur-mode-goto-occurrence occur-mode-goto-occurrence-other-window
                   occur-next-error))
  (advice-add command :around #'emacsvox-occur--visit-around '((name . emacsvox))))

(dolist (command '(occur-prev occur-next))
  (advice-add command :around #'emacsvox-occur--move-around '((name . emacsvox))))

(advice-add 'occur-mode-display-occurrence :around #'emacsvox-occur--display-around
            '((name . emacsvox)))

;;;  abbrev mode advice

(emacsvox-advice--define-interactive-after-advice
    (abbrev-edit-save-buffer)
    "Cue saving the edited abbrev definitions."
  (emacsvox-icon 'save-object)
  (tts-speak "Saved Abbrevs"))

(emacsvox-advice--define-interactive-after-advice
    (edit-abbrevs-redefine)
    "Cue redefining abbrevs from the edit buffer."
  (emacsvox-icon 'task-done)
  (tts-speak "Redefined abbrevs"))

(emacsvox-advice--define-interactive-after-advice
    (list-abbrevs)
    "Announce display of the abbrev list."
  (emacsvox-icon 'open-object)
  (message "Displayed abbrevs in other window."))

(emacsvox-advice--define-interactive-after-advice
    (edit-abbrevs)
    "Cue opening the abbrev editor and speak its mode line."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

(advice-add
 'expand-abbrev :around #'emacsvox--advice-expand-abbrev-around
 '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (abbrev-mode)
    "Announce the new abbrev mode state."
  (emacsvox-icon 'button)
  (message "Turned %s abbrev mode" (if abbrev-mode "on" "off")))

;;;  advice where-is and friends

(advice-add
 'describe-key-briefly :around
 #'emacsvox--advice-describe-key-briefly-around
 '((name . emacsvox)))

(advice-add
 'where-is :around #'emacsvox--advice-where-is-around
 '((name . emacsvox)))

;;;  apropos and friends
(advice-add 'apropos-print :before #'emacsvox--apropos-values
            '((name . emacsvox)))
(advice-add 'apropos-format-plist :around #'emacsvox--apropos-plist
            '((name . emacsvox)))
(advice-add 'apropos-print-doc :before #'emacsvox--apropos-excerpt
            '((name . emacsvox)))

(dolist (target '(apropos apropos-char apropos-library apropos-unicode
                  apropos-user-option apropos-value apropos-variable
                  apropos-command apropos-documentation apropos-function
                  apropos-local-variable apropos-local-value apropos-follow))
  (advice-add target :around (apply-partially #'emacsvox--apropos-search target)
              '((name . emacsvox))))

(dolist (target '(apropos-next-symbol apropos-previous-symbol))
  (advice-add target :around (apply-partially #'emacsvox--apropos-move target)
              '((name . emacsvox))))

;;;  toggling debug state

(defun emacsvox--debug-toggle-after (target state setting)
  "Announce an interactive debug toggle.
TARGET identifies the command, STATE is its new value, and SETTING names it."
  (when (ems-interactive-p target)
    (emacsvox-icon (if state 'on 'off))
    (message "Turned %s debug on %s" state setting)))

(defun emacsvox--advice-toggle-debug-on-error-after (&rest _)
  "Announce the new `debug-on-error' state."
  (emacsvox--debug-toggle-after
   'toggle-debug-on-error debug-on-error "error"))

(advice-add
 'toggle-debug-on-error :after
 #'emacsvox--advice-toggle-debug-on-error-after
 '((name . emacsvox)))

(defun emacsvox--advice-toggle-debug-on-quit-after (&rest _)
  "Announce the new `debug-on-quit' state."
  (emacsvox--debug-toggle-after
   'toggle-debug-on-quit debug-on-quit "quit"))

(advice-add
 'toggle-debug-on-quit :after
 #'emacsvox--advice-toggle-debug-on-quit-after
 '((name . emacsvox)))

;;;  alert if entering override mode

(emacsvox-advice--define-interactive-after-advice
    (overwrite-mode)
    "Announce the new overwrite mode state."
  (emacsvox-icon 'warn-user)
  (message "Turned %s overwrite mode" (or overwrite-mode "off")))

;;;  Options mode and custom

(emacsvox-advice--define-interactive-after-advice
    (customize)
    "Provide status update."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

(defun emacsvox--advice-customize-save-variable-around
    (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS while silencing Custom chatter."
  ;; Custom otherwise returns success for temporary changes in -q sessions.
  ;; Check before suppressing its warning or changing saved-value properties.
  (require 'cus-edit)
  (unless user-init-file
    (when (bound-and-true-p emacsvox-windows--clean)
      (user-error "Settings were not saved. Restart without -Clean to save changes"))
    (user-error
     (concat "Settings were not saved. This session skipped normal initialization, "
             "possibly because of the -q option in your startup. "
             "Restart with your usual Emacs configuration, then save again")))
  (custom-file)
  (ems-with-messages-silenced
    (let ((tts-quiet t))
      (apply original arguments))))

(advice-add
 'customize-save-variable :around
 #'emacsvox--advice-customize-save-variable-around
 '((name . emacsvox)))

;;;  transient mark mode

(emacsvox-advice--define-interactive-after-advice
    (transient-mark-mode)
    "Announce the new transient mark mode state."
  (emacsvox-icon (if transient-mark-mode 'on 'off))
  (message "Turned %s transient mark."
           (if transient-mark-mode "on" "off")))

;;;  provide auditory icon when window config changes

;;;  mail aliases

(emacsvox-advice--define-interactive-after-advice
    (expand-mail-aliases)
    "Speak the expanded mail alias at point."
  (let ((end (point))
        (start (re-search-backward " " nil t)))
    (message (buffer-substring start end))
    (emacsvox-icon 'select-object)))

;;;  elint

(defun emacsvox--elint-around (target original arguments)
  "Call ORIGINAL and announce interactive Elint completion.
TARGET identifies the Elint command, and ARGUMENTS are passed unchanged."
  (if (ems-interactive-p target)
      (ems-with-messages-silenced
        (let ((result (apply original arguments)))
          (emacsvox-icon 'task-done)
          (message "Displayed lint results in other window. ")
          result))
    (apply original arguments)))

(defun emacsvox--advice-elint-current-buffer-around
    (original &rest arguments)
  "Call ORIGINAL and announce interactive current-buffer linting."
  (emacsvox--elint-around
   'elint-current-buffer original arguments))

(advice-add
 'elint-current-buffer :around
 #'emacsvox--advice-elint-current-buffer-around
 '((name . emacsvox)))

(defun emacsvox--advice-elint-file-around
    (original &rest arguments)
  "Call ORIGINAL and announce interactive file linting."
  (emacsvox--elint-around 'elint-file original arguments))

(advice-add
 'elint-file :around #'emacsvox--advice-elint-file-around
 '((name . emacsvox)))

(defun emacsvox--advice-elint-defun-around
    (original &rest arguments)
  "Call ORIGINAL and announce interactive defun linting."
  (emacsvox--elint-around 'elint-defun original arguments))

(advice-add
 'elint-defun :around #'emacsvox--advice-elint-defun-around
 '((name . emacsvox)))

;;; Button activation

(defvar emacsvox--button-activation-context nil
  "During interactive `push-button', pending or the original button context.")

(defun emacsvox--advice-button-activate-before (&rest _)
  "Remember where the first action runs, before it can switch buffers."
  (when (eq emacsvox--button-activation-context 'pending)
    (setq emacsvox--button-activation-context
          (emacsvox-aural-capture-context 'core 'state-change))))

(advice-add 'button-activate :before #'emacsvox--advice-button-activate-before
            '((name . emacsvox)))

(defun emacsvox--advice-push-button-around (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS and report the interactive button outcome."
  (if (or emacsvox--button-activation-context
          (not (eq ems--interactive-fn-name 'push-button)))
      (apply original arguments)
    ;; Mouse events can recurse.  A display string action can return nil
    ;; on success, just as a cancelled tap can without running an action.
    (let ((emacsvox--button-activation-context 'pending))
      (prog1 (apply original arguments)
        ;; A specialised action such as a checkbox edit can own the result.
        (when (ems-interactive-p 'push-button)
          (if (eq emacsvox--button-activation-context 'pending)
              (unless (eq (car-safe (car arguments)) 'touchscreen-down)
                (emacsvox-aural-submit
                 "No button here" :module 'core :occasion 'inspection
                 :facts '(:role button :events (operation-failed))))
            (emacsvox-aural-submit-actions
             :context emacsvox--button-activation-context
             :facts '(:role button :events (operation-completed))
             :compatibility-actions (list (emacsvox-aural-compatibility-icon 'button)))))))))

(advice-add 'push-button :around #'emacsvox--advice-push-button-around
            '((name . emacsvox)))

;;;  silence whitespace cleanup:

(defun emacsvox--whitespace-cleanup-around (original arguments)
  "Call ORIGINAL with cleanup messages silenced, passing ARGUMENTS."
  (ems-with-messages-silenced (apply original arguments)))

(defun emacsvox--advice-whitespace-cleanup-around
    (original &rest arguments)
  "Call ORIGINAL with whitespace cleanup messages silenced."
  (emacsvox--whitespace-cleanup-around original arguments))

(advice-add
 'whitespace-cleanup :around
 #'emacsvox--advice-whitespace-cleanup-around
 '((name . emacsvox)))

(defun emacsvox--advice-whitespace-cleanup-internal-around
    (original &rest arguments)
  "Call ORIGINAL with internal whitespace cleanup messages silenced."
  (emacsvox--whitespace-cleanup-around original arguments))

(advice-add
 'whitespace-cleanup-internal :around
 #'emacsvox--advice-whitespace-cleanup-internal-around
 '((name . emacsvox)))

;;;  advice Finder:

(emacsvox-advice--define-interactive-after-advice
    (finder-commentary)
    "Speak Finder commentary and cue the opened buffer."
  (emacsvox-speak-buffer)
  (emacsvox-icon 'open-object))

(defun emacsvox--advice-finder-mode-after (&rest _)
  "Register the Emacsvox keyword and announce the Finder buffer."
  (when
      (and (boundp 'finder-known-keywords)
           (not (eq 'emacsvox (caar finder-known-keywords))))
    (push (cons 'emacsvox "Audio Desktop") finder-known-keywords))
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

(advice-add
 'finder-mode :after #'emacsvox--advice-finder-mode-after
 '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (finder-exit)
    "Cue leaving Finder and speak the selected window's mode line."
  (emacsvox-icon 'close-object)
  (with-current-buffer (window-buffer (selected-window))
    (emacsvox-speak-mode-line)))

;;;  display world time

(emacsvox-advice--define-interactive-after-advice
    (world-clock)
    "Cue and speak the displayed world clock."
  (emacsvox-icon 'open-object)
  (save-current-buffer
    (set-buffer "*wclock*")
    (emacsvox-speak-buffer)))

;;;  browse-url

(defun emacsvox--browse-url-around (target original arguments)
  "Call ORIGINAL and prepare speech for interactive browsing.
TARGET identifies the browse command, and ARGUMENTS are passed unchanged."
  (when (ems-interactive-p target)
    (emacsvox-icon 'open-object)
    (emacsvox-eww-autospeak))
  (apply original arguments))

(defun emacsvox--advice-browse-url-of-buffer-around
    (original &rest arguments)
  "Call ORIGINAL after preparing speech for interactive buffer browsing."
  (emacsvox--browse-url-around
   'browse-url-of-buffer original arguments))

(advice-add
 'browse-url-of-buffer :around
 #'emacsvox--advice-browse-url-of-buffer-around
 '((name . emacsvox)))

(defun emacsvox--advice-browse-url-of-region-around
    (original &rest arguments)
  "Call ORIGINAL after preparing speech for interactive region browsing."
  (emacsvox--browse-url-around
   'browse-url-of-region original arguments))

(advice-add
 'browse-url-of-region :around
 #'emacsvox--advice-browse-url-of-region-around
 '((name . emacsvox)))

;;;  Cue input method changes

(emacsvox-advice--define-interactive-after-advice
    (toggle-input-method)
    "Announce the new input method state."
  (emacsvox-icon (if current-input-method 'on 'off))
  (tts-speak
   (format "Current input method is %s"
           (or current-input-method "none"))))

;;;  silence midnight cleanup:

(advice-add
 'clean-buffer-list :around #'emacsvox--silence-messages-around
 '((name . emacsvox)))

;;;  Splash Screen:

(emacsvox-advice--define-interactive-after-advice
    (about-emacs display-about-screen)
    "Speak the displayed splash or About buffer."
  (emacsvox-icon 'open-object)
  (with-current-buffer (window-buffer (selected-window))
    (emacsvox-speak-buffer)))

(emacsvox-advice--define-interactive-after-advice
    (exit-splash-screen)
    "Cue closing the splash screen and speak the resulting mode line."
  (emacsvox-icon 'close-object)
  (emacsvox-speak-mode-line))

;;;  copyright commands:

(emacsvox-advice--define-interactive-after-advice
    (copyright copyright-update)
    "Cue completion and speak the updated copyright line."
  (emacsvox-icon 'task-done)
  (emacsvox-speak-line))

(emacsvox-advice--define-interactive-after-advice
    (copyright-update-directory)
    "Cue completion of an interactive directory copyright update."
  (emacsvox-icon 'task-done))

;;;  Asking Questions:

(advice-add
 'yes-or-no-p :around #'emacsvox--advice-yes-or-no-p-around
 '((name . emacsvox)))

(advice-add
 'y-or-n-p :around #'emacsvox--advice-y-or-n-p-around
 '((name . emacsvox)))

(advice-add
 'ask-user-about-lock :around
 #'emacsvox--advice-ask-user-about-lock-around
 '((name . emacsvox)))

(advice-add
 'ask-user-about-lock-help :after
 #'emacsvox--advice-ask-user-about-lock-help-after
 '((name . emacsvox)))

;;;  Advice process-menu

(defun emacsvox--advice-process-menu-delete-process-after (&rest _)
  "speak."
  (when (ems-interactive-p 'process-menu-delete-process)
    (emacsvox-icon 'delete-object) (emacsvox-speak-line)))

(advice-add
 'process-menu-delete-process :after
 #'emacsvox--advice-process-menu-delete-process-after
 '((name . emacsvox)))

(defun emacsvox--advice-list-processes-after (&rest _)
  "speak."
  (when (ems-interactive-p 'list-processes)
    (emacsvox-icon 'open-object)
    (message "Displayed process list in other window.")))

(advice-add
 'list-processes :after #'emacsvox--advice-list-processes-after
 '((name . emacsvox)))

(defun emacsvox--advice-timer-list-after (&rest _)
  "Speak the mode line after displaying the interactive timer list."
  (when (ems-interactive-p 'timer-list)
    (emacsvox-icon 'open-object)
    (emacsvox-speak-mode-line)))

(advice-add
 'timer-list :after #'emacsvox--advice-timer-list-after
 '((name . emacsvox)))

;;; list-timers:

(defun emacsvox--advice-list-timers-after (&rest _)
  "Speak the current line after listing timers interactively."
  (when (ems-interactive-p 'list-timers)
    (emacsvox-icon 'open-object)
    (emacsvox-speak-line)))

(advice-add
 'list-timers :after #'emacsvox--advice-list-timers-after
 '((name . emacsvox)))

;;; find-library:

(defun emacsvox--advice-find-library-after (&rest _)
  "Speak the mode line after finding a library interactively."
  (when (ems-interactive-p 'find-library)
    (emacsvox-icon 'open-object)
    (emacsvox-speak-mode-line)))

(advice-add
 'find-library :after #'emacsvox--advice-find-library-after
 '((name . emacsvox)))

;;; log-edit-done

(emacsvox-advice--define-interactive-after-advice
    (log-edit-done)
    "Speak the resulting mode line and cue the closed log edit."
  (emacsvox-speak-mode-line)
  (emacsvox-icon 'close-object))

;;;  advice find-func etc.

(emacsvox-advice--define-interactive-after-advice
    (find-function find-function-at-point find-variable
                   find-variable-at-point find-function-on-key)
    "Speak the source line after navigating to a definition."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-line))

;;; Advice Semantic:

(advice-add
 'semantic-complete-symbol :around
 #'emacsvox--advice-semantic-complete-symbol-around
 '((name . emacsvox)))

(provide 'emacsvox-cedet)

;;;  advice Imenu

(defun emacsvox--advice-imenu-after (&rest _)
  "Speak the destination after navigating with Imenu interactively."
  (when (ems-interactive-p 'imenu)
    (emacsvox-icon 'large-movement)
    (emacsvox-speak-line)))

(advice-add
 'imenu :after #'emacsvox--advice-imenu-after
 '((name . emacsvox)))

;;; Advice property search

(defun emacsvox--property-search-filter-return (result target)
  "Speak property search RESULT for interactive TARGET and return RESULT."
  (when (ems-interactive-p target)
    (if result
        (progn
          (emacsvox-speak-region
           (prop-match-beginning result) (prop-match-end result))
          (emacsvox-icon 'select-object))
      (emacsvox-icon 'warn-user)
      (emacsvox-speak-line)))
  result)

(defun emacsvox--advice-text-property-search-backward-filter-return
    (result)
  "Speak the result of an interactive backward text-property search."
  (emacsvox--property-search-filter-return
   result 'text-property-search-backward))

(advice-add
 'text-property-search-backward :filter-return
 #'emacsvox--advice-text-property-search-backward-filter-return
 '((name . emacsvox)))

(defun emacsvox--advice-text-property-search-forward-filter-return
    (result)
  "Speak the result of an interactive forward text-property search."
  (emacsvox--property-search-filter-return
   result 'text-property-search-forward))

(advice-add
 'text-property-search-forward :filter-return
 #'emacsvox--advice-text-property-search-forward-filter-return
 '((name . emacsvox)))

;;; ielm: header-line

(defvar ielm-working-buffer)

(defun emacsvox--advice-ielm-after (&rest _)
  "Set and speak the header line after starting IELM interactively."
  (when (ems-interactive-p 'ielm)
    (setq header-line-format
          '((:eval
             (concat
              (propertize "Interactive Elisp" 'personality
                          voice-annotate)
              (format "On %s" (buffer-name ielm-working-buffer))))))
    (emacsvox-icon 'open-object)
    (emacsvox-speak-header-line)))

(advice-add
 'ielm :after #'emacsvox--advice-ielm-after
 '((name . emacsvox)))

;;; Help Navigation:

(dolist (target '(help-goto-next-page help-goto-previous-page))
  (advice-add target :around #'emacsvox--help-page-move '((name . emacsvox))))

;;; C-x x commands

(advice-add
 'revert-buffer-quick :around #'emacsvox--advice-revert-buffer-quick-around
 '((name . emacsvox)))

;;; Battery:

(defun emacsvox--advice-battery-around (original &rest arguments)
  "Call ORIGINAL once and speak an interactive battery report."
  (if (ems-interactive-p 'battery)
      (let (result)
        (ems-with-messages-silenced
          (setq result (apply original arguments))
          (tts-with-punctuations 'some
            (tts-speak result)))
        result)
    (apply original arguments)))

(advice-add
 'battery :around #'emacsvox--advice-battery-around
 '((name . emacsvox)))

;;; emacs lisp mode:

(add-hook
 'emacs-lisp-mode-hook
 #'(lambda ()
     (setq
      mode-name
      '("ELisp"
        (lexical-binding
         (:propertize
          ":l"
          'personality voice-smoothen
          help-echo "Using lexical-binding mode")
         (:propertize
          ":d"
          'personality voice-smoothen
          help-echo "Using old dynamic scoping mode "
          face warning mouse-face mode-line-highlight
          local-map
          (keymap
           (mode-line keymap
                      (mouse-1 . elisp-enable-lexical-binding)))))))))

;;; Spinner:

(defun emacsvox--advice-spinner-start-after (&rest _)
  "Cue the start of spinner activity."
  (emacsvox-icon 'repeat-start))

(advice-add
 'spinner-start :after #'emacsvox--advice-spinner-start-after
 '((name . emacsvox)))

(defun emacsvox--advice-spinner-stop-after (&rest _)
  "Cue the end of spinner activity."
  (emacsvox-icon 'repeat-stop))

(advice-add
 'spinner-stop :after #'emacsvox--advice-spinner-stop-after
 '((name . emacsvox)))

;;; Rectangle Motion

(emacsvox-advice--define-interactive-after-advice
    (rectangle-next-line rectangle-previous-line)
    "Speak the line after moving vertically in a rectangle."
  (emacsvox-speak-line))

(defvar rectangle-mark-mode nil
  "Non-nil when rectangle mark mode is active.")

(defun emacsvox--advice-rectangle-mark-mode-after (&rest _)
  "Announce the state of rectangle mark mode after an interactive toggle."
  (when (ems-interactive-p 'rectangle-mark-mode)
    (tts-notify
     (format "Turned %s rectangle mark mode"
             (if rectangle-mark-mode "on" "off")))
    (emacsvox-icon (if rectangle-mark-mode 'on 'off))))

(advice-add
 'rectangle-mark-mode :after
 #'emacsvox--advice-rectangle-mark-mode-after
 '((name . emacsvox)))

(emacsvox-advice--define-interactive-after-advice
    (rectangle-backward-char rectangle-forward-char
                             rectangle-right-char rectangle-left-char)
    "Speak the character after moving horizontally in a rectangle."
  (let ((emacsvox-aural-submission-occasion 'navigation))
    (emacsvox-speak-char t)))

;;; Speaking Spaces:

(emacsvox-advice--define-interactive-after-advice
    (cycle-spacing just-one-space)
    "Speak the line and resulting whitespace after normalizing spaces."
  (emacsvox-speak-line)
  ;; At a fold boundary the edited spaces can still be visible.
  (when (or (not (emacsvox-aural--protected-input-p))
            (emacsvox-speak--spacing-description))
    (emacsvox-speak-spaces)))

;;; psession:

(defun emacsvox--advice-psession--dump-object-to-file-save-alist-around
    (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS while silencing messages."
  (ems-with-messages-silenced
    (apply original arguments)))

(defun emacsvox--enable-psession-advice ()
  "Install Emacsvox advice for psession persistence."
  (advice-add
   'psession--dump-object-to-file-save-alist :around
   #'emacsvox--advice-psession--dump-object-to-file-save-alist-around
   '((name . emacsvox))))

(with-eval-after-load
    "psession"
  (emacsvox--enable-psession-advice))

(provide 'emacsvox-advice)

;;; emacsvox-advice.el ends here
