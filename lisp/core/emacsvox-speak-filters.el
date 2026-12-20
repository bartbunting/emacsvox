;;; emacsvox-speak-filters.el --- Reading column filters -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Spoken Output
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

;; Own column selection, inversion and saved per-file or per-mode filters.
;; The core speech library loads these definitions at the original filter
;; setup point.  Saved settings are loaded and the exit hook is installed only
;; when requested by the existing filter commands.

;;; Code:

(require 'cl-lib)
(require 'tts-speak)

(defvar emacsvox-user-directory)
(declare-function emacsvox--persist-variable "emacsvox-speak" (var file))

;;;  filtering columns

(defvar-local emacsvox-speak-line-column-filter nil
  "Character ranges omitted during whole-line reading.
Each pair (START END) counts from zero and excludes END.
A tab counts as one character.  Invert the filter to read only
the specified ranges.")

(defvar emacsvox-speak-filter-table (make-hash-table)
  "Hash table holding persistent filters.")

(defvar-local emacsvox-speak-line-invert-filter nil
  "Non-nil means the sense of `filter' is inverted when filtering
columns in a line --see
command emacsvox-speak-line-set-column-filter.")

(ems-generate-switcher 'emacsvox-toggle-speak-line-invert-filter
                       'emacsvox-speak-line-invert-filter
                       "Toggle state of   how column filter is interpreted.
Interactive PREFIX arg means toggle  the global default value, and then set the
current local  value to the result.")

(defun emacsvox-speak-line-apply-column-filter (line &optional invert)
  "Apply column filter."

  ;; Keep source offsets for point and reading transforms.  Explicitly
  ;; omitted columns stay silent even when Voice Lock ignores personality.
  (let ((limit (length line)) (cursor 0)
        (hidden (list 'personality 'inaudible
                      emacsvox-aural-source-invisible-property t)))
    (dolist (range (sort (copy-sequence emacsvox-speak-line-column-filter)
                         :key #'car :lessp #'<))
      (pcase-let ((`(,start ,end) range))
        (when (<= 0 start end limit)
          (if invert
              (progn
                (when (< cursor start)
                  (add-text-properties cursor start hidden line))
                (setq cursor (max cursor end)))
            (add-text-properties start end hidden line)))))
    (when (and invert (< cursor limit))
      (add-text-properties cursor limit hidden line))
    ;; The captured copy already contains stars in place of secrets.
    ;; Expanding a mask to words discards filters, so omit the label
    ;; when all its columns were skipped.  A partial mask keeps one label.
    (let ((mask 'emacsvox-aural--masked-password)
          (end 0) start)
      (while (setq start (text-property-not-all end limit mask nil line))
        (setq end (next-single-property-change start mask line limit))
        (unless (text-property-not-all
                 start end emacsvox-aural-source-invisible-property t line)
          (remove-text-properties start end (list mask nil) line))))
    line))

(defun emacsvox-speak-persist-filter-entry (k v)
  (insert
   (format
    "(puthash
(intern \"%s\")
'%s
emacsvox-speak-filter-table)\n" k v)))

(defvar emacsvox-speak-filter-persistent-store
  (expand-file-name ".filters" emacsvox-user-directory)
  "File where emacsvox filters are persisted.")

(defvar emacsvox-speak-filters-loaded-p nil
  "Records if we    have loaded filters in this session.")

(defun emacsvox-speak--valid-column-filter-p (ranges)
  "Return non-nil if RANGES is a proper list of nonempty character ranges."
  (and (proper-list-p ranges)
       (cl-every (lambda (range)
                   (and (eql 2 (proper-list-p range))
                        (natnump (car range)) (integerp (cadr range))
                        (< (car range) (cadr range))))
                 ranges)))

(defun emacsvox-speak-lookup-persistent-filter (key)
  "Offer the saved ranges for KEY or the characters before point."
  (let ((saved (gethash (if (symbolp key) key (intern key))
                        emacsvox-speak-filter-table))
        (inhibit-field-text-motion t))
    (if (and saved (emacsvox-speak--valid-column-filter-p saved))
        saved
      (let ((count (- (point) (pos-bol))))
        (when (> count 0) (list (list 0 count)))))))

(defun emacsvox-speak-set-persistent-filter (key value)
  "Persist filter setting for future use."

  (setf (gethash (intern key) emacsvox-speak-filter-table)
        value))

(defun emacsvox-speak-persist-filter-settings ()
  "Persist emacsvox filter settings for future sessions."
  (interactive)
  (emacsvox--persist-variable
   'emacsvox-speak-filter-table
   emacsvox-speak-filter-persistent-store))

(defun emacsvox-speak-load-filter-settings ()
  "Load emacsvox filter settings."
  (interactive)
  (unless emacsvox-speak-filters-loaded-p
    ;; `ems--fastload' is defined in `emacsvox-preamble' which requires
    ;; us, so we can't require it at top-level.
    (require 'emacsvox-preamble)
    (declare-function ems--fastload "emacsvox-preamble" (file))
    ;; A fresh profile has no remembered ranges yet.  Keep in-memory edits
    ;; and register the ordinary save-on-exit path without creating a file.
    (when (file-exists-p emacsvox-speak-filter-persistent-store)
      (ems--fastload emacsvox-speak-filter-persistent-store))
    (setq emacsvox-speak-filters-loaded-p t)
    (add-hook 'kill-emacs-hook 'emacsvox-speak-persist-filter-settings)))

(defun emacsvox-speak-line-set-column-filter (filter)
  "Use FILTER to skip character ranges when reading whole lines.
Enter pairs of zero-based start and end positions.  The end is
excluded.  For example, ((0 10) (19 25)) skips characters 1
through 10 and 20 through 25.  A tab counts as one character.
Ignore ranges extending past the end of a short line.

With `emacsvox-speak-line-invert-filter' enabled, read only the
selected ranges.  Remember the ranges for this file or major mode
for the next prompt.  Enter nil to clear them."
  (interactive
   (list
    (progn
      (emacsvox-speak-load-filter-settings)
      (read-minibuffer
       (format
        "Specify columns to %s: "
        (if emacsvox-speak-line-invert-filter " speak" "filter out"))
       (format
        "%s"
        (emacsvox-speak-lookup-persistent-filter
         (or (buffer-file-name) (symbol-name major-mode))))))))
  (cond
   ((emacsvox-speak--valid-column-filter-p filter)
    (setq emacsvox-speak-line-column-filter filter)
    (when (or (buffer-file-name) major-mode)
      (emacsvox-speak-set-persistent-filter
       (or (buffer-file-name) (symbol-name major-mode))
       filter)))
   (t
    (setq emacsvox-speak-line-column-filter nil))))

(provide 'emacsvox-speak-filters)

;;; emacsvox-speak-filters.el ends here
