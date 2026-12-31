;;; emacsvox-yasnippet.el --- YASNIPPET  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop yasnippet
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
;; YASNIPPET ==  Template based editing using snippets.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-completion)
(require 'emacsvox-advice-editing)

;;;  Map personalities:

(voice-setup-add-map '((yas-field-highlight-face voice-animate)))

;;;  Advice interactive commands:

(defvar yas-before-expand-snippet-hook)
(defvar yas-selected-text)
(defvar yas-text)
(defvar yas-wrap-around-region)
(declare-function yas-current-field "yasnippet" ())

(defvar emacsvox-yasnippet--selection nil
  "Speech copy of the selection while a snippet expands.")

(defun emacsvox-yasnippet--capture (original &rest args)
  "Keep speech marks before ORIGINAL deletes a selection.
Let snippets and their Lisp expressions see the usual plain string."
  (let ((emacsvox-yasnippet--selection
         (if yas-selected-text emacsvox-yasnippet--selection
           (when (region-active-p)
             (let* ((beg (or (nth 1 args) (region-beginning)))
                    (end (or (nth 2 args) (region-end)))
                    (input (emacsvox--protect-typed-text
                            (buffer-substring-no-properties beg end) beg end)))
               (and (object-intervals input) (emacsvox--plain-yank-choice input)))))))
    (apply original args)))

(defun emacsvox-yasnippet--wrap (&rest _)
  "Protect a wrapped selection before Yasnippet restores its expressions.
Point now follows the inserted selection, even when the exit marker
is in the middle of the snippet."
  (let ((text emacsvox-yasnippet--selection))
    (when (and yas-wrap-around-region text (equal text yas-selected-text)
               (<= (point-min) (- (point) (length text))))
      (emacsvox--protect-source-copy text (- (point) (length text)) (point)))))

(defun emacsvox-yasnippet--printed (text)
  "Quote the characters of TEXT as a Lisp string without the surrounding quotes."
  (substring (prin1-to-string text) 1 -1))

(defun emacsvox-yasnippet--escaped (text)
  "Escape dollar signs and backslashes in TEXT as in a snippet definition."
  (replace-regexp-in-string (rx (any "$\\")) (lambda (s) (concat "\\" s)) text t t))

(defun emacsvox-yasnippet--marked-result (text value)
  "Keep marks on copies of TEXT in an expression's VALUE.
Case conversion and quoting can change how many letters precede a
mark.  Compute the offsets from each matching form of the selection."
  (let ((plain (substring-no-properties text)) result seen)
    (dolist (convert (if (equal plain value) '(identity)
                       '(identity upcase downcase capitalize
                         emacsvox-yasnippet--printed emacsvox-yasnippet--escaped)))
      (let* ((form (funcall convert plain))
             (pos (and (not (member form seen)) (not (string-empty-p form))
                       (string-search form value))))
        (push form seen)
        (when pos
          (unless result (setq result (copy-sequence value)))
          (let (runs)
            (pcase-dolist (`(,from ,to ,props) (object-intervals text))
              (when props
                (push (if (= (length plain) (length form)) (list from to props)
                        (list (length (funcall convert (substring plain 0 from)))
                              (length (funcall convert (substring plain 0 to)))
                              props))
                      runs)))
            (while pos
              (pcase-dolist (`(,from ,to ,props) runs)
                (add-text-properties (+ pos from) (+ pos to) props result))
              (setq pos (string-search form value (+ pos (length form)))))))))
    (or result value)))

(defun emacsvox-yasnippet--expression (original form)
  "Protect selected text and linked fields in the result of FORM.
Call ORIGINAL once.  Keep plain values available for Lisp printing."
  (let ((text emacsvox-yasnippet--selection)
        (field (and (boundp 'yas-text) yas-text))
        (value (funcall original form)))
    (when (stringp value)
      (save-match-data
        (when (and text (equal text yas-selected-text)
                   (memq 'yas-selected-text (flatten-tree form)))
          (setq value (emacsvox-yasnippet--marked-result text value)))
        (when (and (stringp field) (object-intervals field)
                   (memq 'yas-text (flatten-tree form)))
          (let ((copy (emacsvox--plain-yank-choice field)))
            (when (object-intervals copy)
              (setq value (emacsvox-yasnippet--marked-result copy value)))))))
    value))

(defvar emacsvox-yasnippet--active nil
  "Non-nil while the outer snippet command owns feedback.")

(defun emacsvox-yasnippet--present (expanded field)
  "Read the destination after an expansion or a move.
EXPANDED indicates an edit.  FIELD means point reached a new field."
  (let ((emacsvox-aural-submission-module 'yasnippet)
        (emacsvox-aural-submission-occasion
         (cond ((not expanded) 'navigation) (field 'state-change) (t 'edit)))
        (emacsvox-aural-submission-facts
         (append (when field '(:role field))
                 (cond
                  ((and expanded field) '(:events (object-changed focus-entered)))
                  (expanded '(:events (object-changed)))
                  (t '(:events (focus-entered)))))))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon 'select-object))
     (list 'yasnippet 'position (point)))))

(declare-function emacsvox-speak--copy-content "emacsvox-speak" (text &optional source))

(defun emacsvox-yasnippet--cleared (text)
  "Read the deleted field TEXT once, even when mirrors change too."
  (emacsvox-aural-submit
   (emacsvox-speak--copy-content text text)
   :module 'yasnippet :occasion 'edit
   :facts '(:events (object-changed) :edit-operation deletion)
   :compatibility-actions (list (emacsvox-aural-compatibility-icon 'delete-object))))

(defun emacsvox-yasnippet--around (target original args)
  "Call ORIGINAL with ARGS and present the result of TARGET once."
  (cond
   (emacsvox-yasnippet--active (apply original args))
   ((eq target 'yas-clear-field)
    (emacsvox--deletion-around target original args nil #'emacsvox-yasnippet--cleared t))
   ((not (ems-interactive-p target)) (apply original args))
   (t
    (let* ((emacsvox-yasnippet--active t)
           (source (current-buffer))
           (start (point))
           (tick (buffer-chars-modified-tick))
           (before (yas-current-field))
           expanded
           ;; A fallback can edit text and return success without expanding.
           (yas-before-expand-snippet-hook
            (cons (lambda () (setq expanded t)) yas-before-expand-snippet-hook)))
      (prog1 (apply original args)
        (when (eq source (current-buffer))
          ;; On exit the old field overlay can survive until the next hook.
          (let* ((current (yas-current-field))
                 (field (and current (not (eq before current))))
                 (changed (/= tick (buffer-chars-modified-tick)))
                 (moved (or field (/= start (point))))
                 (emacsvox-show-point (or emacsvox-show-point
                                          (not (eq target 'yas-insert-snippet)))))
            (when (if expanded (or changed moved)
                    (and (memq target '(yas-next-field yas-prev-field
                                        yas-next-field-or-maybe-expand
                                        yas-skip-and-clear-field
                                        yas-exit-snippet yas-exit-all-snippets))
                         (or moved (and before changed))))
              (emacsvox-yasnippet--present changed field)))))))))

(defconst emacsvox-yasnippet--advice-targets
  '(yas-prev-field yas-next-field yas-next-field-or-maybe-expand
    yas-skip-and-clear-field yas-clear-field yas-exit-snippet yas-exit-all-snippets
    yas-expand yas-expand-from-trigger-key yas-expand-from-keymap yas-insert-snippet)
  "Snippet commands with destination feedback.")

(dolist (target emacsvox-yasnippet--advice-targets)
  (let ((function (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,function (original &rest args)
        ,(format "Report the destination of `%s'." target)
        (emacsvox-yasnippet--around ',target original args)))))

(defun emacsvox-yasnippet--install-advice ()
  "Install advice after the optional Yasnippet package loads."
  (dolist (target '(yas-expand-snippet yas-new-snippet))
    (when (fboundp target)
      (advice-add target :around #'emacsvox-yasnippet--capture '((name . emacsvox)))))
  (when (fboundp 'yas--restore-backquotes)
    (advice-add 'yas--restore-backquotes :before #'emacsvox-yasnippet--wrap '((name . emacsvox))))
  (when (fboundp 'yas--eval-for-string)
    (advice-add 'yas--eval-for-string :around #'emacsvox-yasnippet--expression '((name . emacsvox))))
  (dolist (target emacsvox-yasnippet--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (when (and (fboundp target) (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox)))))))

(with-eval-after-load 'yasnippet
  (emacsvox-yasnippet--install-advice))

(provide 'emacsvox-yasnippet)

;;; emacsvox-yasnippet.el ends here
