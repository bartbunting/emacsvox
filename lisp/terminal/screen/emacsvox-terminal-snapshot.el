;;; emacsvox-terminal-snapshot.el --- Read terminal snapshot cells  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

;; Read redacted rows, attributes and metadata in a captured display.
;; These operations have no dependency on a live terminal or a reader.

;;; Code:

(require 'seq)
(require 'subr-x)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--maximum-metadata-characters 256
  "Maximum characters retained from one terminal metadata value.")

(defun emacsvox-terminal--redraw-deadline (old new now timeout &optional previous)
  "Allow TIMEOUT from NOW for a partial redraw of OLD in NEW.
Return the original PREVIOUS deadline on subsequent paints.  Reaching
that deadline or changing the process or grid ends recovery.  Each
reader still checks the identity of its own window and content."
  (and (equal (plist-get old :generation) (plist-get new :generation))
       (eq (plist-get old :alternate-screen) (plist-get new :alternate-screen))
       (if previous (and (< now previous) previous) (+ now timeout))))

(defun emacsvox-terminal--screen-kind (view)
  "Return `main', `alternate' or `unknown' from the evidence in VIEW.
Only a known grid and an explicit nil flag establish the main screen."
  (if (and (memq (plist-get (plist-get view :capabilities) :alternate-screen)
                 '(reported tracked))
           (plist-member view :alternate-screen))
      (pcase (plist-get view :alternate-screen)
        ('t 'alternate)
        ('nil 'main)
        (_ 'unknown))
    'unknown))

(defun emacsvox-terminal--visible-cursor-p (view)
  "Whether VIEW reports a visible cursor.
Adapters without visibility information use nil or `:unknown'.  Such
a cursor confirms neither a visible input field nor a hidden menu."
  (not (memq (plist-get view :cursor-type) '(nil :unknown :invisible))))

(defun emacsvox-terminal--review-destination (index count)
  "Return (POSITION . LIMIT) for zero-based INDEX among COUNT items.
LIMIT is :first or :last when movement would pass that end.  Return
nil for an empty view.  A live pointer, frozen screen and command
history each decide how to present a limit."
  (when (> count 0)
    (cond ((< index 0) (cons 0 :first))
          ((>= index count) (cons (1- count) :last))
          (t (cons index nil)))))

(defun emacsvox-terminal--split-screen-rows (text)
  "Split terminal TEXT into rows while preserving empty rows."
  (let ((start 0)
        rows)
    (while (string-match "\n" text start)
      (push (substring text start (match-beginning 0)) rows)
      (setq start (match-end 0)))
    (push (substring text start) rows)
    (nreverse rows)))

(defun emacsvox-terminal--sanitize-metadata-value (value)
  "Return a bounded, control-free copy of terminal metadata VALUE."
  (when (stringp value)
    (let* ((length (length value))
           (limit emacsvox-terminal--maximum-metadata-characters)
           (truncated-p (> length limit))
           (text
            (substring-no-properties value 0 (min length limit))))
      (setq text
            (string-trim
             (replace-regexp-in-string
              "[[:cntrl:]]+" " " text nil 'literal)))
      (if truncated-p (concat text "…") text))))

(defun emacsvox-terminal--snapshot-range-concealed-p (snapshot start end)
  "Return non-nil when SNAPSHOT range START through END is concealed."
  (cl-some
   (lambda (run)
     (and (< start (cadr run))
          (< (car run) end)
          (memq 'concealed (plist-get (caddr run) :traits))))
   (plist-get snapshot :styles)))

(defun emacsvox-terminal--sanitize-output-row (row)
  "Return ROW with untrusted C0 controls and DEL replaced by spaces."
  (apply
   #'string
   (mapcar
    (lambda (character)
      (if (or (< character 32) (= character 127)) ?\s character))
    (string-to-list (substring-no-properties row)))))

(defun emacsvox-terminal--column-index (row column)
  "Return the character boundary at display COLUMN in ROW.
Keep combining marks with their base.  Refuse cuts through a wide cell."
  (if (not (string-match-p "[^[:ascii:]]" row))
      (min column (length row))
    (let ((i 0) (width 0))
      (while (and (< i (length row))
                  (or (< width column) (= (char-width (aref row i)) 0)))
        (cl-incf width (char-width (aref row i)))
        (cl-incf i))
      (and (<= width column) i))))

(defun emacsvox-terminal--column-slice (line from to)
  "Read display columns FROM up to TO of LINE without splitting a wide cell."
  (when-let* ((start (emacsvox-terminal--column-index line from))
              (end (emacsvox-terminal--column-index line to))
              ((< start end)))
    (substring line start end)))

(defun emacsvox-terminal--highlight-signature (style)
  "Return a conservative selection-like signature for rendered STYLE."
  (let* ((traits (plist-get style :traits))
         (attributes
          (plist-get (plist-get style :face) :attributes))
         (foreground (alist-get :foreground attributes))
         (background (alist-get :background attributes)))
    (unless (memq 'concealed traits)
      (cond
       ((memq 'inverse-like traits)
        (list :inverse-like t
              :foreground foreground :background background))
       ((and (memq 'background-color traits) background)
        (list :background background))))))

(defun emacsvox-terminal--range-highlight (runs start end)
  "Return the common highlight across START up to END in ordered RUNS.
Pass the remaining runs when scanning successive rows. A gap, a
concealed cell or a change of highlight breaks the range."
  (while (and runs (<= (cadar runs) start)) (setq runs (cdr runs)))
  (when-let* (((< start end))
              (signature (emacsvox-terminal--highlight-signature (caddar runs))))
    (while (and (< start end) runs
                (<= (caar runs) start) (< start (cadar runs))
                (equal signature (emacsvox-terminal--highlight-signature (caddar runs))))
      (setq start (cadar runs) runs (cdr runs)))
    (and (>= start end) signature)))

(defun emacsvox-terminal--inverse-range-p (screen start end)
  "Whether adjacent inverse runs cover START through END exclusive in SCREEN.
Restoring part of a caption can split the highlighting into several runs."
  (seq-some (lambda (run)
              (when (and (<= (car run) start) (< start (cadr run))
                         (memq 'inverse-like (plist-get (caddr run) :traits)))
                (setq start (cadr run))
                (>= start end)))
            (plist-get screen :styles)))

(defun emacsvox-terminal--list-slice (items start end)
  "Return the elements of ITEMS from START through END, excluding END."
  (let ((tail (nthcdr start items))
        (remaining (- end start))
        result)
    (while (> remaining 0)
      (push (car tail) result)
      (setq tail (cdr tail)
            remaining (1- remaining)))
    (nreverse result)))

(defun emacsvox-terminal--row-start-offsets (text)
  "Return a vector containing each logical row start offset in TEXT."
  (let ((position 0)
        (starts (list 0)))
    (while (string-match "\n" text position)
      (setq position (match-end 0))
      (push position starts))
    (vconcat (nreverse starts))))

(defun emacsvox-terminal--snapshot-row-start (snapshot row)
  "Return the text offset at which ROW begins in SNAPSHOT, or nil."
  (when-let* ((text (plist-get snapshot :text))
              ((integerp row)))
    (let ((starts (emacsvox-terminal--row-start-offsets text)))
      (when (< -1 row (length starts)) (aref starts row)))))

(provide 'emacsvox-terminal-snapshot)
;;; emacsvox-terminal-snapshot.el ends here
