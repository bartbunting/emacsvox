;;; emacsvox-reftex.el --- speech enable reftex -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman<tv.raman.tv@gmail.com>
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, reftex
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

;; This module speech-enables refteex --
;; reftex is a minor mode that makes navigation of TeX
;; documents  possible via a table of contents buffer.

;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)

(defvar reftex-index-follow-mode)
(defvar reftex-section-regexp)
(defvar reftex-toc-follow-mode)
(defvar reftex-toc-include-context)
(defvar reftex-toc-include-file-boundaries)
(defvar reftex-toc-include-labels)
(declare-function reftex-context-substring "reftex-parse")
(declare-function reftex-nicify-text "reftex")

(defun emacsvox-reftex--title (marker)
  "Recover explicit speech marks from the heading at MARKER."
  (when-let* (((markerp marker))
              (source (marker-buffer marker)))
    (with-current-buffer source
      (save-restriction
        (widen)
        (save-excursion
          (goto-char marker)
          (beginning-of-line)
          (when (and reftex-section-regexp (looking-at reftex-section-regexp)
                     (<= (point) marker (match-end 0)))
            (goto-char (match-end 0))
            (when (eq (char-before) ?\\) (backward-char))
            (let* ((start (point))
                   (env (save-excursion (goto-char marker) (looking-at-p "\\\\begin{")))
                   (text (reftex-context-substring env))
                   (copy (emacsvox--plain-yank-choice
                          (emacsvox-aural-source-substring start (+ start (length text))))))
              ;; Speech masks replace characters.  Give RefTeX its own
              ;; text for spacing, label removal and the length limit.
              (when (= (length text) (length copy))
                (pcase-dolist (`(,from ,to ,props) (object-intervals copy))
                  (when props (add-text-properties from to props text)))
                (reftex-nicify-text text)))))))))

(defun emacsvox-reftex--toc-titles (&rest _)
  "Restore speech marks on the matching printed part of each linked title."
  (when (derived-mode-p 'reftex-toc-mode)
    (save-match-data
      (with-silent-modifications
        (let ((pos (point-min)) entry)
          (while (setq pos (text-property-not-all pos (point-max) :data nil))
            (setq entry (get-text-property pos :data))
            (let ((limit (next-single-property-change pos :data nil (point-max))))
              (when-let* (((eq 'toc (car-safe entry)))
                          (title (emacsvox-reftex--title (nth 4 entry)))
                          (end (1- limit))
                          (start (- end (length title)))
                          ((and (>= start pos) (eq ?\n (char-after end))
                                (equal title (buffer-substring-no-properties start end)))))
                (pcase-dolist (`(,from ,to ,props) (object-intervals title))
                  (when props
                    (add-text-properties (+ start from) (+ start to) props))))
              (setq pos limit))))))))

(advice-add 'reftex-insert-docstruct :after #'emacsvox-reftex--toc-titles)

(defvar reftex-index-level-re)
(defvar reftex-index-include-context)
(declare-function reftex-nearest-match "reftex" (regexp &optional max-length))

(defun emacsvox-reftex--index-copy (start end)
  "Copy START through END only when the index can use a speech mark."
  (let ((pos start))
    ;; Most index entries have only ordinary document highlighting.
    (while (and (< pos end)
                (not (or (emacsvox-aural--marked-at-p pos)
                         (get-char-property pos 'field)
                         (get-text-property pos 'personality)
                         (get-text-property pos 'emacsvox--overlay-personality))))
      (setq pos (next-char-property-change pos end)))
    (when (< pos end)
      (emacsvox--plain-yank-choice (emacsvox-aural-source-substring start end)))))

(defun emacsvox-reftex--index-context (entry source)
  "Recover ENTRY's literal context with speech marks from its live SOURCE."
  (with-current-buffer source
    (save-restriction
      (widen)
      (save-excursion
        (let* ((context (nth 2 entry))
               (regexp (regexp-quote context))
               (case-fold-search nil))
          ;; As in `reftex-index-show-entry', the stored position is at
          ;; the macro.  The literal can also include the preceding word.
          (goto-char (or (nth 4 entry) (point-min)))
          (when (or (save-excursion
                      (skip-chars-backward "^ \t\r\n")
                      (looking-at regexp))
                    (reftex-nearest-match regexp (length context)))
            (emacsvox-reftex--index-copy (match-beginning 0) (match-end 0))))))))

(defun emacsvox-reftex--index-part (part limit)
  "Keep explicit voices and marks on the next copy of PART before LIMIT."
  (when (and (not (string-empty-p part)) (search-forward part limit t))
    (let ((start (- (point) (length part))))
      (pcase-dolist (`(,from ,to ,props) (object-intervals part))
        (when props
          (add-text-properties (+ start from) (+ start to) props))))))

(defun emacsvox-reftex--index-row (entry context end)
  "Restore speech marks on ENTRY up to END using its marked CONTEXT."
  (let* ((case-fold-search nil)
         (arg (nth 5 entry))
         (key (nth 6 entry))
         (split (nth 9 entry))
         (raw (substring arg 0 split)))
    ;; RefTeX can add a prefix to the key, space out subentries and
    ;; display the attribute separately.  Reproduce just these changes.
    (when-let* (((string-suffix-p raw key))
                (from (string-match (concat "[[{]" (regexp-quote arg)) context))
                (copy (substring context (1+ from) (+ 1 from (length arg))))
                (full (concat (substring key 0 (- (length key) (length raw)))
                              (substring copy 0 split)))
                (label (string-join (split-string full reftex-index-level-re) " ! "))
                ((equal label (nth 7 entry))))
      (emacsvox-reftex--index-part label end)
      (when split (emacsvox-reftex--index-part (substring copy split) end)))
    (when reftex-index-include-context
      (emacsvox-reftex--index-part context end))))

(defun emacsvox-reftex--index-titles (_docstruct _tag &optional update-one _remark)
  "Annotate the displayed index, or just the replacement row for UPDATE-ONE."
  (when (derived-mode-p 'reftex-index-mode)
    (save-excursion
      (save-match-data
        (with-silent-modifications
          (let ((end (point)) pos)
            (goto-char (if (and update-one (> end (point-min)))
                           (previous-single-property-change end :data nil (point-min))
                         (point-min)))
            (while (setq pos (text-property-not-all (point) end :data nil))
              (goto-char pos)
              (let* ((entry (get-text-property (point) :data))
                     (limit (next-single-property-change (point) :data nil end)))
                (when-let* (((eq (car-safe entry) 'index))
                            (file (nth 3 entry))
                            (source (if (stringp file) (get-file-buffer file) file))
                            ((buffer-live-p source))
                            (context (emacsvox-reftex--index-context entry source)))
                  (emacsvox-reftex--index-row entry context limit))
                (goto-char limit)))))))))

(advice-add 'reftex-insert-index :after #'emacsvox-reftex--index-titles)

;;;  advice interactive commands

(defun emacsvox--advice-reftex-select-previous-heading-after (&rest _)
  "Speech enable  by speaking toc entry."
  (when (ems-interactive-p 'reftex-select-previous-heading)
    (emacsvox-speak-line) (emacsvox-icon 'section)))

(advice-add 'reftex-select-previous-heading :after
            #'emacsvox--advice-reftex-select-previous-heading-after)

(defun emacsvox--advice-reftex-select-next-heading-after (&rest _)
  "Speech enable  by speaking toc entry."
  (when (ems-interactive-p 'reftex-select-next-heading)
    (emacsvox-speak-line) (emacsvox-icon 'section)))

(advice-add 'reftex-select-next-heading :after
            #'emacsvox--advice-reftex-select-next-heading-after)

(defun emacsvox--advice-reftex-toc-quit-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reftex-toc-quit)
    (emacsvox-icon 'close-object) (emacsvox-speak-mode-line)))

(advice-add 'reftex-toc-quit :after #'emacsvox--advice-reftex-toc-quit-after)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(defvar reftex-highlight-overlays)
(defvar emacsvox-reftex--preview nil
  "Window selected by RefTeX during an explicit contents or index preview.")

(defun emacsvox-reftex--entry-line (icon)
  "Read the current line once with ICON."
  (let ((emacsvox-aural-submission-module 'reftex)
        (emacsvox-aural-submission-occasion 'navigation))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-reftex--entry-step (original &rest args)
  "Read the entry reached by ORIGINAL with ARGS, or name the boundary."
  (let ((next (or (ems-interactive-p 'reftex-toc-next)
                  (ems-interactive-p 'reftex-index-next))))
    (if (not (or next (ems-interactive-p 'reftex-toc-previous)
                 (ems-interactive-p 'reftex-index-previous)))
        (apply original args)
      (let ((start (get-text-property (point) :data)))
        (prog1 (apply original args)
          ;; At the end RefTeX can move one character within the same row.
          (let ((entry (get-text-property (point) :data)))
            (cond
             ((and entry (not (eq start entry))) (emacsvox-reftex--entry-line 'item))
             ;; Previous can return from the middle of an entry to its start.
             ((and (not next) entry (text-property-not-all (point-min) (point) :data nil))
              (emacsvox-speak--present-physical-line))
             (t (emacsvox-aural-submit
                 (if next "Last entry" "First entry")
                 :module 'reftex :occasion 'navigation)))))))))

(dolist (command '(reftex-toc-next reftex-toc-previous
                   reftex-index-next reftex-index-previous))
  (advice-add command :around #'emacsvox-reftex--entry-step))

(defun emacsvox-reftex--entry-visit (original &rest args)
  "Read the source window reached by ORIGINAL with ARGS, keeping focus."
  (let ((preview (or (ems-interactive-p 'reftex-toc-view-line)
                     (ems-interactive-p 'reftex-index-view-entry))))
    (if (not (or preview (ems-interactive-p 'reftex-toc-goto-line)
                 (ems-interactive-p 'reftex-toc-goto-line-and-hide)
                 (ems-interactive-p 'reftex-index-goto-entry)
                 (ems-interactive-p 'reftex-index-goto-entry-and-hide)))
        (apply original args)
      (let* ((entry (get-text-property (point) :data))
             (emacsvox-reftex--preview (and preview t)))
        (prog1 (apply original args)
          ;; A preview returns to the list.  File boundaries are the
          ;; only entries RefTeX visits without highlighting a source line.
          (when-let* ((window
                       (cond
                        ((not preview) (selected-window))
                        ((windowp emacsvox-reftex--preview) emacsvox-reftex--preview)
                        ((memq (car-safe entry) '(bof eof))
                         (when-let* ((source (find-buffer-visiting (nth 1 entry))))
                           (get-buffer-window source t)))))
                      ((window-live-p window)))
            (with-selected-window window
              (emacsvox-reftex--entry-line 'large-movement))))))))

(dolist (command '(reftex-toc-view-line reftex-toc-goto-line
                   reftex-toc-goto-line-and-hide
                   reftex-index-view-entry reftex-index-goto-entry
                   reftex-index-goto-entry-and-hide))
  (advice-add command :around #'emacsvox-reftex--entry-visit))

(defun emacsvox--advice-reftex-select-previous-after (&rest _)
  "Speech enable  by speaking toc entry."
  (when (ems-interactive-p 'reftex-select-previous)
    (emacsvox-speak-line) (emacsvox-icon 'item)))

(advice-add 'reftex-select-previous :after
            #'emacsvox--advice-reftex-select-previous-after)

(defun emacsvox--advice-reftex-select-next-after (&rest _)
  "Speech enable  by speaking toc entry."
  (when (ems-interactive-p 'reftex-select-next)
    (emacsvox-speak-line) (emacsvox-icon 'select-object)))

(advice-add 'reftex-select-next :after #'emacsvox--advice-reftex-select-next-after)

(defun emacsvox--advice-reftex-select-accept-after (&rest _)
  "Speak line where we inserted the reference."
  (when (ems-interactive-p 'reftex-select-accept)
    (emacsvox-icon 'select-object) (emacsvox-speak-line)))

(advice-add 'reftex-select-accept :after
            #'emacsvox--advice-reftex-select-accept-after)

(defun emacsvox--advice-reftex-toc-toggle-follow-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reftex-toc-toggle-follow)
    (emacsvox-icon (if reftex-toc-follow-mode 'on 'off))
    (message "Turned %s follow mode. "
             (if reftex-toc-follow-mode 'on 'off))))

(advice-add 'reftex-toc-toggle-follow :after
            #'emacsvox--advice-reftex-toc-toggle-follow-after)

(defun emacsvox--advice-reftex-toc-toggle-labels-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reftex-toc-toggle-labels)
    (emacsvox-icon (if reftex-toc-include-labels 'on 'off))
    (message "Turned %s labels. "
             (if reftex-toc-include-labels 'on 'off))))

(advice-add 'reftex-toc-toggle-labels :after
            #'emacsvox--advice-reftex-toc-toggle-labels-after)

(defun emacsvox--advice-reftex-toc-toggle-file-boundary-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reftex-toc-toggle-file-boundary)
    (emacsvox-icon (if reftex-toc-include-file-boundaries 'on 'off))
    (message "Turned %s file boundary markers. "
             (if reftex-toc-include-file-boundaries 'on 'off))))

(advice-add 'reftex-toc-toggle-file-boundary :after
            #'emacsvox--advice-reftex-toc-toggle-file-boundary-after)

(defun emacsvox--advice-reftex-toc-toggle-context-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reftex-toc-toggle-context)
    (emacsvox-icon (if reftex-toc-include-context 'on 'off))
    (message "Turned %s context markers. "
             (if reftex-toc-include-context 'on 'off))))

(advice-add 'reftex-toc-toggle-context :after
            #'emacsvox--advice-reftex-toc-toggle-context-after)

(defun emacsvox--advice-reftex-index-toggle-follow-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reftex-index-toggle-follow)
    (emacsvox-icon (if reftex-index-follow-mode 'on 'off))
    (message "Turned %s follow mode. "
             (if reftex-index-follow-mode 'on 'off))))

(advice-add 'reftex-index-toggle-follow :after
            #'emacsvox--advice-reftex-index-toggle-follow-after)

(defun emacsvox--advice-reftex-index-toggle-context-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reftex-index-toggle-context)
    (emacsvox-icon (if reftex-index-include-context 'on 'off))
    (message "Turned %s context markers. "
             (if reftex-index-include-context 'on 'off))))

(advice-add 'reftex-index-toggle-context :after
            #'emacsvox--advice-reftex-index-toggle-context-after)

(defun emacsvox--advice-reftex-display-index-after (&rest _)
  "Speech enable index mode."
  (when (ems-interactive-p 'reftex-display-index)
    (emacsvox-speak-mode-line) (emacsvox-icon 'open-object)))

(advice-add 'reftex-display-index :after
            #'emacsvox--advice-reftex-display-index-after)

(defun emacsvox--advice-reftex-index-quit-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reftex-index-quit)
    (emacsvox-icon 'close-object) (emacsvox-speak-mode-line)))

(advice-add 'reftex-index-quit :after #'emacsvox--advice-reftex-index-quit-after)

(defun emacsvox--advice-reftex-index-quit-and-kill-after (&rest _)
  "speak."
  (when (ems-interactive-p 'reftex-index-quit-and-kill)
    (emacsvox-icon 'close-object) (emacsvox-speak-mode-line)))

(advice-add 'reftex-index-quit-and-kill :after
            #'emacsvox--advice-reftex-index-quit-and-kill-after)

;;;  highlighting 

(defun emacsvox-reftex--highlight (index _begin _end &optional _buffer)
  "Give RefTeX overlay INDEX a temporary voice for ordinary text.
RefTeX highlights the target in its source window before returning
to the list.  Remember it for an explicit preview."
  (when (and (zerop index) emacsvox-reftex--preview)
    (setq emacsvox-reftex--preview (selected-window)))
  (overlay-put (aref reftex-highlight-overlays index)
               'emacsvox--fallback-voice 'voice-bolden))

(advice-add 'reftex-highlight :before #'emacsvox-reftex--highlight)

;;;   indexing 

(provide 'emacsvox-reftex)

;;; emacsvox-reftex.el ends here
