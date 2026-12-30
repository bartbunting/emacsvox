;;; emacsvox-racket.el --- Speech-enable RACKET  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop racket IDE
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
;; racket-mode implements an IDE for racket, a dialect of scheme.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-input-protection)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (racket-check-syntax-def-face voice-bolden)
   (racket-check-syntax-use-face  voice-annotate)
   (racket-here-string-face voice-lighten)
   (racket-keyword-argument-face voice-animate-extra)
   (racket-paren-face voice-smoothen)
   (racket-selfeval-face voice-bolden-and-animate)))

;;;  Interactive Commands:

(defvar emacsvox-racket--advice nil
  "Current Racket mode targets and their native advice functions.")
(setq emacsvox-racket--advice nil)

(defvar racket--orp/active)
(defvar racket--orp/matches)
(defvar racket--orp/match-index)
(defvar emacsvox--minibuffer-choice)
(declare-function racket--orp/eoinput "ext:racket-collection" ())
(declare-function emacsvox--remember-minibuffer-choice "emacsvox-advice-input")

(defun emacsvox-racket--protect-matches (&rest _)
  "Preserve the input's recording marks on the displayed module paths."
  (when (and racket--orp/active racket--orp/matches (minibufferp))
    (let* ((end (racket--orp/eoinput))
           (mask (if (emacsvox-aural--concealed-input-p (minibuffer-prompt-end) end)
                     'concealed-text
                   (emacsvox--completion-field-mask end))))
      (when mask (emacsvox--protect-yanked-range (1+ end) (point-max) mask)))))

(push '(racket--orp/draw-matches :after emacsvox-racket--protect-matches)
      emacsvox-racket--advice)

(defun emacsvox-racket--match ()
  "Keep point in the input while reading the selected path below it."
  (when (and racket--orp/matches
             (not (emacsvox-aural--concealed-input-p
                   (minibuffer-prompt-end) (racket--orp/eoinput))))
    (save-excursion
      (goto-char (racket--orp/eoinput))
      (when (looking-at-p "\n-> ")
        (forward-char 4)
        (emacsvox-aural-submit
         (emacsvox-aural-source-substring (point) (pos-eol))
         :module 'racket :occasion 'navigation
         :facts (list :role 'candidate :states '(selected) :events '(focus-entered)
                      :completion-index racket--orp/match-index)
         :compatibility-actions (list (emacsvox-aural-compatibility-icon 'select-object))
         :interruption-policy (if tts-stop-immediately 'lane 'none))))))

(defun emacsvox-racket--select (target original &rest args)
  "Follow TARGET when ORIGINAL with ARGS selects a file or expands a directory."
  (if (not (and racket--orp/active (ems-interactive-p target)))
      (apply original args)
    ;; Choosing a file leaves the minibuffer nonlocally.  A directory
    ;; returns here with a new list.  Cancel uses the ordinary exit cue.
    (let ((accept (and (eq target 'racket--orp/enter) racket--orp/matches
                       (minibufferp) (fboundp 'emacsvox--remember-minibuffer-choice))))
      (when accept
        (emacsvox--remember-minibuffer-choice
         'racket (list :role 'candidate :events '(accepted)
                       :completion-index racket--orp/match-index) 'select-object))
      (prog1 (apply original args)
        (when accept (setq emacsvox--minibuffer-choice nil))
        (emacsvox-racket--match)))))

(dolist (target '(racket--orp/enter racket--orp/next racket--orp/prev))
  (push (list target :around (apply-partially #'emacsvox-racket--select target))
        emacsvox-racket--advice))

(defvar emacsvox-racket--request nil
  "Command and result reader for the current interactive request.")
(defvar-local emacsvox-racket--latest nil
  "Identity of the most recent request in this result buffer.")

(defun emacsvox-racket--async (original session command &optional callback)
  "Follow a Racket COMMAND through ORIGINAL's successful SESSION callback.
Racket runs CALLBACK in the original buffer.  Always let it update the
display, but read only the latest response while that buffer has focus."
  (let ((kind (car-safe command)))
    (when (memq kind '(get-profile describe))
      (setq emacsvox-racket--latest nil))
    (if (not (and callback emacsvox-racket--request
                  (eq kind (car emacsvox-racket--request))))
        (funcall original session command callback)
      (let ((reader (cdr emacsvox-racket--request)) (id (list kind)))
        (setq emacsvox-racket--request nil emacsvox-racket--latest id)
        (funcall original session command
                 (lambda (&rest reply)
                   (prog1 (apply callback reply)
                     (funcall reader (and (eq id emacsvox-racket--latest)
                                          (eq (current-buffer) (window-buffer)))))))))))

(push '(racket--cmd/async :around emacsvox-racket--async) emacsvox-racket--advice)

(defun emacsvox-racket--profile-row (selected)
  "Read the refreshed profile row when its buffer remains SELECTED."
  (when (and selected (derived-mode-p 'racket-profile-mode) (tabulated-list-get-entry))
    (emacsvox--present-code-line 'racket 'open-object 'before)))

(defun emacsvox-racket--refresh (original &rest args)
  "Wait for the profile requested by ORIGINAL with ARGS before reading it."
  (let ((emacsvox-racket--request
         (when (ems-interactive-p 'racket-profile-refresh)
           (cons 'get-profile #'emacsvox-racket--profile-row))))
    (apply original args)))

(defun emacsvox-racket--show-zero (&rest _)
  "Read the current profile row after filtering."
  (emacsvox-racket--profile-row (ems-interactive-p 'racket-profile-show-zero)))

(push '(racket-profile-refresh :around emacsvox-racket--refresh) emacsvox-racket--advice)
(push '(racket-profile-show-zero :after emacsvox-racket--show-zero) emacsvox-racket--advice)
(push (list 'racket-profile-visit :around
            (apply-partially #'emacsvox--code-movement-around
                             'racket 'racket-profile-visit 'open-object 'before))
      emacsvox-racket--advice)

(dolist (target '(racket-visit-module racket-visit-definition
                  racket-xp-next-definition racket-xp-previous-definition
                  racket-xp-next-use racket-xp-previous-use racket-backward-up-list
                  racket-xp-tail-up racket-xp-tail-down
                  racket-xp-tail-next-sibling racket-xp-tail-previous-sibling))
  (push (list target :around
              (apply-partially #'emacsvox--code-movement-around
                               'racket target 'large-movement 'after))
        emacsvox-racket--advice))

(defun emacsvox-racket--indent (original &rest args)
  "Read the result when ORIGINAL changes indentation or moves point with ARGS."
  (if (not (ems-interactive-p 'racket-indent-line))
      (apply original args)
    (let ((indent (current-indentation)) (start (point)))
      (prog1 (apply original args)
        (when (or (/= indent (current-indentation)) (/= start (point)))
          (emacsvox-speak-line))))))

(push '(racket-indent-line :around emacsvox-racket--indent) emacsvox-racket--advice)

;; The bracket commands already call self-insert with the chosen delimiter.
(declare-function emacsvox-post-self-insert-hook "emacsvox-speak-characters")

(defun emacsvox-racket--lambda (&rest _)
  "Use typing echo for the lambda inserted directly by Racket."
  (when (and (ems-interactive-p 'racket-insert-lambda) (char-before))
    (let ((last-command-event (char-before)))
      (emacsvox-post-self-insert-hook))))

(push '(racket-insert-lambda :after emacsvox-racket--lambda) emacsvox-racket--advice)

(declare-function racket--bounds-of-thing-at-point "ext:racket-util" (thing))
(declare-function emacsvox--protect-symbol-copies "emacsvox-advice-completion")
(declare-function emacsvox-speak--buffer "emacsvox-speak")

(defun emacsvox-racket--visible-help (text)
  "Omit zero-width anchors from Racket Help TEXT, leaving visible carets alone."
  (let ((visible (emacsvox-aural--replace-property-runs
                  text 'display (lambda (display _) (and (equal display "") "")))))
    (if (string-empty-p visible) " " visible)))

(defun emacsvox-racket--help-mode (&rest _)
  "Follow the empty display strings Racket uses for documentation anchors."
  (unless emacsvox-aural-source-transform-function
    (setq-local emacsvox-aural-source-transform-function #'emacsvox-racket--visible-help)))

(push '(racket-describe-mode :after emacsvox-racket--help-mode) emacsvox-racket--advice)

(defun emacsvox-racket--protect-name (name)
  "Protect occurrences of NAME in documentation, including final punctuation."
  (with-syntax-table (copy-syntax-table)
    (modify-syntax-entry (aref name 0) "_")
    (modify-syntax-entry (aref name (1- (length name))) "_")
    (emacsvox--protect-symbol-copies name (point-min) (point-max))))

(defun emacsvox-racket--protect-header (name)
  "Keep the marks on NAME in the waiting message and the final path and anchor."
  (let ((protect
         (lambda (field)
           (if (and (stringp field) (string-search name field))
               (with-temp-buffer
                 (insert field)
                 (emacsvox-racket--protect-name name)
                 (buffer-string))
             field))))
    (cond
     ((stringp header-line-format)
      (setq header-line-format (funcall protect header-line-format)))
     ((consp header-line-format)
      (setq header-line-format
            (mapcar (lambda (field)
                      (if (eq (car-safe field) :propertize)
                          (mapcar protect field)
                        field))
                    header-line-format))))))

(defvar racket--describe-here)
(defvar racket--describe-stack-back)
(defvar racket--describe-stack-forward)
(defvar-local emacsvox-racket--topics nil
  "Marked names for pages still in this Help buffer's history.")

(defun emacsvox-racket--restore-page (&rest _)
  "Reapply speech marks when Racket renders a previously visited page."
  (let ((path (car-safe racket--describe-here)))
    (setq emacsvox-racket--topics
          (cl-loop for entry in emacsvox-racket--topics
                   for page = (car entry)
                   when (or (equal page path) (assoc page racket--describe-stack-back)
                            (assoc page racket--describe-stack-forward))
                   collect entry))
    (pcase-dolist (`(,page . ,name) emacsvox-racket--topics)
      (when (equal page path)
        (emacsvox-racket--protect-name name)
        (emacsvox-racket--protect-header name)))))

(push '(racket--describe-insert-dom :after emacsvox-racket--restore-page)
      emacsvox-racket--advice)

(defun emacsvox-racket--page (original &rest args)
  "Read a new Help destination after ORIGINAL visits it with ARGS.
The loader can catch a failed lookup and leave the old page visible."
  (let ((path (car-safe racket--describe-here)) (start (point))
        (move (and (memq ems--interactive-fn-name
                         '(racket-describe-back racket-describe-forward
                           racket-describe-nav-prev racket-describe-nav-next
                           racket-describe-nav-top racket-describe-nav-up))
                   (ems-interactive-p ems--interactive-fn-name))))
    (setq emacsvox-racket--latest nil)
    (prog1 (apply original args)
      (when (and move racket--describe-here
                 (or (not (equal path (car racket--describe-here))) (/= start (point))))
        (emacsvox--present-code-line 'racket 'large-movement 'after)))))

(push '(racket--describe-fetch-and-show :around emacsvox-racket--page)
      emacsvox-racket--advice)

(defun emacsvox-racket--help (name selected)
  "Keep the marks on NAME and read the SELECTED page from its anchor."
  (when (derived-mode-p 'racket-describe-mode)
    (when name
      (when-let* ((path (car-safe racket--describe-here)))
        (cl-pushnew (cons path name) emacsvox-racket--topics :test #'equal-including-properties))
      (emacsvox-racket--protect-name name)
      (emacsvox-racket--protect-header name))
    (when (and selected (> (buffer-size) 0))
      (save-excursion
        (goto-char (window-point))
        (beginning-of-line)
        (let ((emacsvox-aural-module 'racket))
          (emacsvox-speak--buffer 1 'help))))))

(defun emacsvox-racket--describe (target original &rest args)
  "Follow the lookup started by TARGET using ORIGINAL and ARGS.
Racket can display a local page immediately or request it from the server."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((bounds (unless (eq target 'racket-describe-search)
                     (racket--bounds-of-thing-at-point 'symbol)))
           (symbol (when bounds
                     (emacsvox--protect-choice-text
                      (buffer-substring-no-properties (car bounds) (cdr bounds))
                      (car bounds) (cdr bounds))))
           (name (and symbol (> (length symbol) 0)
                      (or (emacsvox-aural--marked-string-p symbol)
                          (text-property-not-all 0 (length symbol) 'personality nil symbol))
                      symbol))
           (emacsvox-racket--request
            (cons 'describe (lambda (selected) (emacsvox-racket--help name selected))))
           (result (apply original args)))
      (when (buffer-live-p result)
        (with-current-buffer result
          (cond
           (emacsvox-racket--request
            (setq emacsvox-racket--latest nil)
            (emacsvox-racket--help name (eq result (window-buffer))))
           (name (emacsvox-racket--protect-header name)))))
      result)))

(dolist (target '(racket-xp-describe racket-repl-describe racket-describe-search))
  (push (list target :around (apply-partially #'emacsvox-racket--describe target))
        emacsvox-racket--advice))

(defun emacsvox-racket--describe-redirect (original &rest args)
  "Let the obsolete command use standard Help through ORIGINAL with ARGS."
  (when (ems-interactive-p 'racket-describe)
    (setq ems--interactive-fn-name 'describe-function))
  (apply original args))

(push '(racket-describe :around emacsvox-racket--describe-redirect)
      emacsvox-racket--advice)

(defun emacsvox-racket--install-advice ()
  "Install advice for Racket mode features loaded so far."
  (dolist (entry emacsvox-racket--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(racket-mode racket-collection racket-profile
                   racket-xp racket-repl racket-describe))
  (eval `(with-eval-after-load ',feature
           (emacsvox-racket--install-advice))))

(provide 'emacsvox-racket)

;;; emacsvox-racket.el ends here
