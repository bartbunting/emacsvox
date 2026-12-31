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

(defvar emacsvox-yasnippet--trial-name)

(defun emacsvox-yasnippet--definition (definition)
  "Keep the editor's speech marks in a parsed snippet DEFINITION.
Yasnippet reads plain text both for a trial and for the loaded table.
Leave command forms and on-disk compilation alone."
  (when (derived-mode-p 'snippet-mode)
    (let* ((body (nth 1 definition))
           (start (when (stringp body) (- (point-max) (length body)))))
      (when (and start (<= (point-min) start)
                 (equal body (buffer-substring-no-properties start (point-max))))
        (setf (nth 1 definition) (emacsvox--protect-typed-text body start (point-max))))
      (save-match-data
        (save-excursion
          (goto-char (point-min))
          (when (re-search-forward "^# --\\s-*\n" nil t)
            (let ((end (point)))
              (goto-char (point-min))
              (while (re-search-forward "^# *\\(name\\|key\\) *: *\\(.*?\\)[[:space:]]*$" end t)
                (let* ((index (if (equal "name" (match-string 1)) 2 0))
                       (value (nth index definition)))
                  (when (equal value (match-string-no-properties 2))
                    (setf (nth index definition)
                          (emacsvox--protect-typed-text
                           value (match-beginning 2) (match-end 2))))))))))))
  (when (boundp 'emacsvox-yasnippet--trial-name)
    (setq emacsvox-yasnippet--trial-name (nth 2 definition)))
  definition)

(defvar yas--tables)
(defvar yas--editing-template)
(declare-function yas--template-name "yasnippet" (template))
(declare-function yas--table-hash "yasnippet" (table))

(defvar-local emacsvox-yasnippet--title nil
  "Protected title for a test or editing buffer created from a snippet name.")

(defun emacsvox-yasnippet--prepare-title (name)
  "Keep marks from the snippet title on the spoken and recorded NAME."
  (if (not (equal name emacsvox-yasnippet--title))
      (setq emacsvox-yasnippet--title nil)
    (let* ((source (car emacsvox-aural--protected-source-name))
           (title (if (equal source name)
                      (emacsvox-yasnippet--marked-result emacsvox-yasnippet--title source)
                    emacsvox-yasnippet--title)))
      (setq emacsvox-aural--protected-source-name
            (cons title (substring-no-properties (emacsvox-aural--feedback-copy title)))))))

(defun emacsvox-yasnippet--remember-title (title)
  "Record TITLE if Emacs stripped its properties when creating this buffer."
  (when (and (equal (buffer-name) title) (object-intervals title))
    (setq emacsvox-yasnippet--title title)
    (add-function :after (local 'emacsvox-aural--prepare-source-name-function)
                  #'emacsvox-yasnippet--prepare-title)))

(defun emacsvox-yasnippet--trial (original &rest args)
  "Keep the template name when ORIGINAL creates a trial buffer with ARGS."
  (let (emacsvox-yasnippet--trial-name)
    (prog1 (apply original args)
      (when emacsvox-yasnippet--trial-name
        (emacsvox-yasnippet--remember-title
         (format "*testing snippet: %s*" emacsvox-yasnippet--trial-name))))))

(defun emacsvox-yasnippet--visit (template)
  "Keep the name of TEMPLATE when Yasnippet opens a generated editor."
  (when (and (eq template (bound-and-true-p yas--editing-template))
             (not buffer-file-name) (fboundp 'yas--template-name))
    (emacsvox-yasnippet--remember-title (format "*%s*" (yas--template-name template)))))

(defun emacsvox-yasnippet--name-row (key entries)
  "Keep each name's marks on the printed list of ENTRIES for KEY."
  ;; Yasnippet builds the list in reverse table order, then %s drops
  ;; string properties.  Match the entire row before copying the marks.
  (let (names)
    (maphash (lambda (name _) (push (format "%s" name) names)) entries)
    (let ((row (format "   key %s maps snippets: (%s)\n" key (string-join names " "))))
      (when (and (search-forward row nil t) (object-intervals row))
        (emacsvox--protect-source-copy row (- (point) (length row)) (point))))))

(defun emacsvox-yasnippet--names ()
  "Restore speech marks on the table of triggers and their snippet names."
  (when (and (get-buffer "*YASnippet Tables by NAMEHASH*") (fboundp 'yas--table-hash))
    (with-current-buffer "*YASnippet Tables by NAMEHASH*"
      (save-match-data
        (save-excursion
          (goto-char (point-min))
          (let ((case-fold-search nil))
            (maphash (lambda (_ table)
                       (maphash #'emacsvox-yasnippet--name-row (yas--table-hash table)))
                     yas--tables)))))))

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

(declare-function emacsvox--present-displayed-window "emacsvox-advice-windows")
(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(defconst emacsvox-yasnippet--window-commands
  '(yas-new-snippet yas-visit-snippet-file yas-tryout-snippet
    yas-load-snippet-buffer-and-close yas-describe-tables yas-describe-table-by-namehash)
  "Commands that open or close a snippet view.")

(defun emacsvox-yasnippet--window (target original args)
  "Present the destination of TARGET after calling ORIGINAL with ARGS."
  (let* ((window (selected-window)) (source (window-buffer window))
         (result (apply original args))
         (emacsvox-aural-submission-module 'yasnippet))
    (cond
     ((memq target '(yas-describe-tables yas-describe-table-by-namehash))
      (when (window-live-p result)
        (emacsvox--present-displayed-window result 'yasnippet)))
     ((eq target 'yas-load-snippet-buffer-and-close)
      (unless (and (window-live-p window) (eq source (window-buffer window)))
        (emacsvox-speak--destination 'close-object)))
     ((and (eq (window-buffer) (current-buffer)) (not (eq source (current-buffer))))
      (if (and (memq target '(yas-new-snippet yas-tryout-snippet))
               (or (yas-current-field) (and (eq target 'yas-tryout-snippet)
                                            (> (buffer-size) 0))))
          (emacsvox-yasnippet--present t (yas-current-field))
        (emacsvox-speak--destination 'open-object))))
    result))

(defun emacsvox-yasnippet--around (target original args)
  "Call ORIGINAL with ARGS and present the result of TARGET once."
  (cond
   (emacsvox-yasnippet--active (apply original args))
   ((eq target 'yas-clear-field)
    (emacsvox--deletion-around target original args nil #'emacsvox-yasnippet--cleared t))
   ((not (ems-interactive-p target)) (apply original args))
   ((memq target emacsvox-yasnippet--window-commands)
    (emacsvox-yasnippet--window target original args))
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
  (append emacsvox-yasnippet--window-commands
          '(yas-prev-field yas-next-field yas-next-field-or-maybe-expand
            yas-skip-and-clear-field yas-clear-field yas-exit-snippet yas-exit-all-snippets
            yas-expand yas-expand-from-trigger-key yas-expand-from-keymap yas-insert-snippet))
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
      (advice-add target :around #'emacsvox-yasnippet--capture '((name . emacsvox-capture)))))
  (when (fboundp 'yas--parse-template)
    (advice-add 'yas--parse-template :filter-return #'emacsvox-yasnippet--definition
                '((name . emacsvox))))
  (when (fboundp 'yas-tryout-snippet)
    (advice-add 'yas-tryout-snippet :around #'emacsvox-yasnippet--trial '((name . emacsvox-trial))))
  (when (fboundp 'yas--visit-snippet-file-1)
    (advice-add 'yas--visit-snippet-file-1 :after #'emacsvox-yasnippet--visit '((name . emacsvox))))
  (when (fboundp 'yas-describe-table-by-namehash)
    (advice-add 'yas-describe-table-by-namehash :after #'emacsvox-yasnippet--names
                '((name . emacsvox-names))))
  (when (fboundp 'yas--restore-backquotes)
    (advice-add 'yas--restore-backquotes :before #'emacsvox-yasnippet--wrap '((name . emacsvox))))
  (when (fboundp 'yas--eval-for-string)
    (advice-add 'yas--eval-for-string :around #'emacsvox-yasnippet--expression '((name . emacsvox))))
  (dolist (target emacsvox-yasnippet--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (when (and (fboundp target) (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox) (depth . -10)))))))

(with-eval-after-load 'yasnippet
  (emacsvox-yasnippet--install-advice))

(provide 'emacsvox-yasnippet)

;;; emacsvox-yasnippet.el ends here
