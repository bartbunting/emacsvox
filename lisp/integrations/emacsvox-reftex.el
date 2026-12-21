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
(require 'emacsvox-advice-editing)

(defvar reftex-section-regexp)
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
  "Window selected by RefTeX during an explicit contents preview.")

(defun emacsvox-reftex--toc-line (icon)
  "Read the current line once with ICON."
  (let ((emacsvox-aural-submission-module 'reftex)
        (emacsvox-aural-submission-occasion 'navigation))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-reftex--toc-step (original &rest args)
  "Read the entry reached by ORIGINAL with ARGS, or name the boundary."
  (let ((next (ems-interactive-p 'reftex-toc-next)))
    (if (not (or next (ems-interactive-p 'reftex-toc-previous)))
        (apply original args)
      (let ((start (get-text-property (point) :data)))
        (prog1 (apply original args)
          ;; At the end RefTeX can move one character within the same row.
          (let ((entry (get-text-property (point) :data)))
            (cond
             ((and entry (not (eq start entry))) (emacsvox-reftex--toc-line 'item))
             ;; Previous can return from the middle of an entry to its start.
             ((and (not next) entry (text-property-not-all (point-min) (point) :data nil))
              (emacsvox-speak--present-physical-line))
             (t (emacsvox-aural-submit
                 (if next "Last entry" "First entry")
                 :module 'reftex :occasion 'navigation)))))))))

(dolist (command '(reftex-toc-next reftex-toc-previous))
  (advice-add command :around #'emacsvox-reftex--toc-step))

(defun emacsvox-reftex--toc-visit (original &rest args)
  "Read the source window reached by ORIGINAL with ARGS, keeping focus."
  (let ((preview (ems-interactive-p 'reftex-toc-view-line)))
    (if (not (or preview (ems-interactive-p 'reftex-toc-goto-line)
                 (ems-interactive-p 'reftex-toc-goto-line-and-hide)))
        (apply original args)
      (let* ((entry (get-text-property (point) :data))
             (emacsvox-reftex--preview (and preview t)))
        (prog1 (apply original args)
          ;; A preview returns to the contents.  File boundaries are the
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
              (emacsvox-reftex--toc-line 'large-movement))))))))

(dolist (command '(reftex-toc-view-line reftex-toc-goto-line
                   reftex-toc-goto-line-and-hide))
  (advice-add command :around #'emacsvox-reftex--toc-visit))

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

(defun emacsvox--advice-reftex-index-next-after (&rest _)
  "Speech enable  by speaking  entry."
  (when (ems-interactive-p 'reftex-index-next)
    (emacsvox-speak-line) (emacsvox-icon 'item)))

(advice-add 'reftex-index-next :after #'emacsvox--advice-reftex-index-next-after)

(defun emacsvox--advice-reftex-index-previous-after (&rest _)
  "Speech enable  by speaking  entry."
  (when (ems-interactive-p 'reftex-index-previous)
    (emacsvox-speak-line) (emacsvox-icon 'item)))

(advice-add 'reftex-index-previous :after
            #'emacsvox--advice-reftex-index-previous-after)

(defun emacsvox--advice-reftex-index-goto-entry-after (&rest _)
  "Speech enable  by speaking index entry."
  (when (ems-interactive-p 'reftex-index-goto-entry)
    (emacsvox-icon 'large-movement) (recenter 0)
    (cond (outline-minor-mode (emacsvox-outline-speak-this-heading))
          (t (emacsvox-speak-predefined-window 1)))))

(advice-add 'reftex-index-goto-entry :after
            #'emacsvox--advice-reftex-index-goto-entry-after)

(defun emacsvox--advice-reftex-index-goto-entry-and-hide-after (&rest _)
  "Speech enable  by speaking toc entry."
  (when (ems-interactive-p 'reftex-index-goto-entry-and-hide)
    (emacsvox-icon 'large-movement)
    (if outline-minor-mode (emacsvox-outline-speak-this-heading)
      (emacsvox-speak-line))))

(advice-add 'reftex-index-goto-entry-and-hide :after
            #'emacsvox--advice-reftex-index-goto-entry-and-hide-after)

(defun emacsvox--advice-reftex-index-view-entry-after (&rest _)
  "Speech enable  by speaking index entry."
  (when (ems-interactive-p 'reftex-index-view-entry)
    (emacsvox-icon 'large-movement) (other-window 1) (recenter 0)
    (other-window 1) (emacsvox-speak-predefined-window 2)))

(advice-add 'reftex-index-view-entry :after
            #'emacsvox--advice-reftex-index-view-entry-after)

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
to the contents window.  Remember it for an explicit preview."
  (when (and (zerop index) emacsvox-reftex--preview)
    (setq emacsvox-reftex--preview (selected-window)))
  (overlay-put (aref reftex-highlight-overlays index)
               'emacsvox--fallback-voice 'voice-bolden))

(advice-add 'reftex-highlight :before #'emacsvox-reftex--highlight)

;;;   indexing 

(provide 'emacsvox-reftex)

;;; emacsvox-reftex.el ends here
