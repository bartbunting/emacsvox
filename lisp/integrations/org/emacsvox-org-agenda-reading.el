;;; emacsvox-org-agenda-reading.el --- Org agenda rows and source titles  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, org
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

;; Interpret the text and display properties of an agenda row.  Read
;; titles and outline paths from the source so their voices and masks
;; survive truncation in the agenda.  The Org entry point installs hooks.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-provider-org)
(require 'emacsvox-aural-provider-workflows)
(require 'org)

(defun emacsvox-org--agenda-mark (position)
  "Return the bulk mark displayed at POSITION, if any."
  (when position
    (pcase-let ((`(,text . ,overlay) (get-char-property-and-overlay position 'before-string)))
      (when (and overlay (eq (overlay-get overlay 'type) 'org-marked-entry-overlay))
        text))))

(defun emacsvox-org--agenda-marked-line (text start mark)
  "Name the MARK on agenda TEXT at START, keeping the mark's voice."
  (let* ((face (and (> (length mark) 0) (get-text-property 0 'face mark)))
         (line (concat (propertize "Marked " 'face face) text))
         (offset 0))
    (while (< offset (length line))
      (let ((end (next-single-property-change
                  offset emacsvox-aural-facts-property line (length line))))
        (put-text-property
         offset end emacsvox-aural-facts-property
         (emacsvox-aural-merge-facts
          (get-text-property offset emacsvox-aural-facts-property line)
          '(:role org-agenda-entry :states (marked)))
         line)
        (setq offset end)))
    (put-text-property 0 (length line) emacsvox-aural-object-property
                       (list 'org-agenda-entry start) line)
    line))

(defun emacsvox-org--agenda-reading-text (text start _end unit)
  "Read marks and grid times in TEXT at START only for a whole line UNIT."
  (if (not (eq unit 'line)) text
    ;; Keep heading levels and folds on the source outline when Org
    ;; copies a fontified heading into the agenda.
    (let ((pos 0) (line text))
      (while (< pos (length text))
        (let ((end (next-single-property-change pos emacsvox-aural-facts-property text
                                                 (length text))))
          (when (eq (plist-get (get-text-property pos emacsvox-aural-facts-property text)
                               :role) 'heading)
            (when (eq line text) (setq line (copy-sequence text)))
            (put-text-property pos end emacsvox-aural-facts-property '(:role org-agenda-entry) line))
          (setq pos end)))
      (setq text line))
    (setq text (emacsvox-org--agenda-time-text text))
    (if-let* ((mark (emacsvox-org--agenda-mark start)))
        (emacsvox-org--agenda-marked-line text start mark)
      text)))

(defun emacsvox-org--agenda-event-time (text)
  "Omit grid filler from the generated time before the heading in TEXT."
  (if-let* ((raw (get-text-property 0 'time text))
            ((stringp raw))
            (time (string-trim raw))
            ((string-match "[-.─-╿]\\{2,\\}\\'" time))
            (offset (match-beginning 0))
            (start (string-search time text))
            (end (+ start (length time)))
            (heading (text-property-any 0 (length text) 'org-heading t text))
            ((<= end heading)))
      (concat (substring text 0 (+ start offset)) (substring text end))
    text))

(defun emacsvox-org--agenda-time-text (text)
  "Read generated times in TEXT, keeping event text as written."
  (save-match-data
    (let ((position 0) grid now event)
      (while (< position (length text))
        (let ((face (get-text-property position 'face text)))
          (when (or (eq face 'org-time-grid)
                    (and (listp face) (memq 'org-time-grid face)))
            (setq grid t))
          (when (or (eq face 'org-agenda-current-time)
                    (and (listp face) (memq 'org-agenda-current-time face)))
            (setq now t))
          (when (or (get-text-property position 'org-marker text)
                    (get-text-property position 'org-hd-marker text))
            (setq event t)))
        (setq position (1+ position)))
      (if (and (or grid now) (not event)
               (string-match
                (rx string-start (* blank)
                    (group digit (? digit)) ":" (group digit digit)
                    (? (group (or "am" "pm")))
                    (or blank (in "-.─-╿") string-end))
                text)
               (< (string-to-number (match-string 1 text)) 24)
               (< (string-to-number (match-string 2 text)) 60))
          (let* ((hour (string-to-number (match-string 1 text)))
                 (minute (string-to-number (match-string 2 text)))
                 (properties (text-properties-at (match-beginning 1) text))
                 (spoken (format "%s%d%s %s"
                                 (if now "Now, " "")
                                 (let ((h (% hour 12))) (if (= h 0) 12 h))
                                 (if (= minute 0) "" (format ":%02d" minute))
                                 (or (match-string-no-properties 3 text)
                                     (if (< hour 12) "am" "pm")))))
            (add-text-properties 0 (length spoken) properties spoken)
            spoken)
        (if event (emacsvox-org--agenda-event-time text) text)))))

(defun emacsvox-org--agenda-source-text (start end)
  "Copy START through END for a field explicitly reported in the agenda.
The source can be folded.  Keep independent hiding and password masks."
  (let ((text (emacsvox-aural-source-substring start end))
        (pos start))
    ;; A heading's level and visibility belong to the source file.
    (remove-list-of-text-properties
     0 (length text) (list emacsvox-aural-facts-property emacsvox-aural-module-property) text)
    (while (< pos end)
      (let ((next (next-char-property-change pos end)))
        (when (and (invisible-p pos) (emacsvox--org-copy-fold-p pos))
          (remove-list-of-text-properties
           (- pos start) (- next start)
           (list 'invisible emacsvox-aural-source-invisible-property) text))
        (setq pos next)))
    text))

(defun emacsvox-org--agenda-source-title (&optional heading)
  "Read the title at HEADING or the current agenda row's source marker.
Omit the task state, priority and tags."
  (when-let* ((entry (or heading (org-get-at-bol 'org-hd-marker)))
              ((marker-buffer entry)))
    (org-with-point-at entry
      (beginning-of-line)
      (let ((case-fold-search nil))
        (when (and (looking-at org-complex-heading-regexp) (match-beginning 4))
          (emacsvox-org--agenda-source-text (match-beginning 4) (match-end 4)))))))

(defun emacsvox-org--agenda-task-title ()
  "Use the agenda row's voice beneath explicit voices in the task title."
  (when-let* ((title (emacsvox-org--agenda-source-title)))
    (let* ((case-fold-search nil)
           (start (save-excursion
                    (goto-char (or (text-property-any (line-beginning-position)
                                                       (line-end-position) 'org-heading t)
                                   (line-beginning-position)))
                    (when (search-forward title (line-end-position) t)
                      (match-beginning 0))))
           (pos 0))
      (while (< pos (length title))
        (let* ((source (emacsvox-aural--string-face-snapshot title pos))
               (emphasis (cl-remove-if (lambda (record)
                                         (memq (plist-get record :face) org-level-faces))
                                       source))
               (row (when start (emacsvox-aural-capture-source-faces (+ start pos))))
               (next (next-property-change pos title (length title))))
          (when start
            (setq next (- (next-char-property-change (+ start pos) (+ start next)) start)))
          ;; Keep each source word's emphasis, hiding and personality.
          ;; Only the heading's base face changes in the agenda.
          (remove-list-of-text-properties pos next '(face font-lock-face) title)
          (put-text-property
           pos next emacsvox-aural-source-faces-property
           (emacsvox-aural--normalize-source-face-records (append emphasis row)) title)
          (setq pos next)))
      title)))

(defun emacsvox-org--agenda-path-title ()
  "Read the TITLE keywords Org used for the outline, with source properties."
  (let ((case-fold-search t) titles)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*#\\+title:[ \t]*\\(.*\\)$" nil t)
        (push (string-trim (emacsvox-org--agenda-source-text (match-beginning 1) (match-end 1)))
              titles)))
    (when-let* ((title (string-trim (string-join (nreverse titles) " ")))
                ((not (string-empty-p title))))
      title)))

(defun emacsvox-org--agenda-path (mode)
  "Return the complete path for the row at point, respecting outline MODE.
Org's echo-area version drops source properties and truncates at the frame edge."
  (when-let* ((marker (org-get-at-bol 'org-marker))
              ((marker-buffer marker)))
    (org-with-point-at marker
      (let* ((file (buffer-file-name (buffer-base-buffer)))
             (name (and file (or (and (eq mode 'title) (emacsvox-org--agenda-path-title))
                                 (file-name-nondirectory file))))
             (case-fold-search nil)
             parents)
        (while (org-up-heading-safe)
          (when (and (looking-at org-complex-heading-regexp) (match-beginning 4))
            (let ((heading (emacsvox-org--agenda-source-text (match-beginning 4) (match-end 4))))
              ;; Follow Org's outline display for links and statistics cookies.
              (push (string-trim
                     (org-link-display-format
                      (replace-regexp-in-string
                       "\\[[0-9]+%\\]\\|\\[[0-9]+/[0-9]+\\]" "" heading)))
                    parents))))
        (emacsvox-aural--feedback-copy
         (org-format-outline-path parents most-positive-fixnum name ", ") t)))))

(provide 'emacsvox-org-agenda-reading)
;;; emacsvox-org-agenda-reading.el ends here
