;;; emacsvox-dictionary.el --- dictionaries  -*- lexical-binding: t; -*- 

;; Copyright (C) 1995 -- 2024, T. V. Raman<tv.raman.tv@gmail.com>
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop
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
;; Speech-enables emacs client for accessing dictionary
;; server at dict.org:2628
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'dictionary)
(require 'emacsvox-aural-submission)
(require 'emacsvox-advice-editing)

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

;;;  Advice interactive commands to speak.

(defun emacsvox--advice-dictionary-after (&rest _)
  "Read the Dictionary window after it opens."
  (when (and (ems-interactive-p 'dictionary) (derived-mode-p 'dictionary-mode))
    (let ((emacsvox-aural-submission-module 'dictionary))
      (emacsvox-speak--destination 'open-object 'all))))

(advice-add 'dictionary :after #'emacsvox--advice-dictionary-after)

(defun emacsvox--advice-dictionary-close-around (original &rest args)
  "Read the destination after ORIGINAL restores the window layout using ARGS."
  ;; Dictionary calls itself from its kill hook before restoring the windows.
  (if (not (and (ems-interactive-p 'dictionary-close)
                (derived-mode-p 'dictionary-mode)))
      (apply original args)
    (let ((source (current-buffer)))
      (prog1 (apply original args)
        (when (and (not (buffer-live-p source)) (not (eq source (window-buffer))))
          (let ((emacsvox-aural-submission-module 'dictionary))
            (emacsvox-speak--destination 'close-object 'all)))))))

(advice-add 'dictionary-close :around
            #'emacsvox--advice-dictionary-close-around)

(defun emacsvox-dictionary--chooser (object)
  "Read the heading of the chooser for OBJECT before a choice is made."
  (when (derived-mode-p 'dictionary-mode)
    (let ((emacsvox-aural-submission-module 'dictionary)
          (emacsvox-aural-submission-facts '(:role heading :events (focus-entered))))
      (save-excursion
        (when (and (markerp dictionary-marker)
                   (eq (marker-buffer dictionary-marker) (current-buffer)))
          (goto-char dictionary-marker))
        (emacsvox-speak--present-physical-line
         nil (list (emacsvox-aural-compatibility-icon 'select-object)) object)))))

(defun emacsvox--advice-dictionary-select-dictionary-after (&rest _)
  "Identify the dictionary chooser."
  (when (ems-interactive-p 'dictionary-select-dictionary)
    (emacsvox-dictionary--chooser 'dictionary-databases)))

(advice-add 'dictionary-select-dictionary :after
            #'emacsvox--advice-dictionary-select-dictionary-after)

(defun emacsvox--advice-dictionary-select-strategy-after (&rest _)
  "Identify the matching strategy chooser."
  (when (ems-interactive-p 'dictionary-select-strategy)
    (emacsvox-dictionary--chooser 'dictionary-strategies)))

(advice-add 'dictionary-select-strategy :after
            #'emacsvox--advice-dictionary-select-strategy-after)

(defun emacsvox-dictionary--choose (original choice &rest args)
  "Name CHOICE after ORIGINAL accepts it.  ARGS can request Details."
  (if (or (car args) (not (ems-interactive-p 'push-button)))
      (apply original choice args)
    (let* ((button (button-at (point)))
           (dictionary (consp choice))
           (label (cond
                   ((and button (equal choice (button-get button 'data)))
                    (emacsvox-aural--feedback-copy
                     (emacsvox-aural-source-substring
                      (button-start button) (button-end button)) t))
                   (dictionary (cdr choice))
                   (t choice)))
           (name (if (string-match "\\`[*!]: +" label)
                     (substring label (match-end 0)) label))
           (text (concat (if dictionary "Selected dictionary " "Selected strategy ") name)))
      (remove-text-properties 0 (length text) '(auditory-icon nil) text)
      ;; Restoring history replaces the chooser before the confirmation.
      (prog1 (let ((emacsvox-speak-messages nil)) (apply original choice args))
        (emacsvox-aural-submit
         (propertize text emacsvox-aural-object-property
                     (if dictionary 'dictionary-databases 'dictionary-strategies))
         :module 'dictionary :occasion 'state-change
         :facts '(:role button :events (operation-completed))
         :compatibility-actions (list (emacsvox-aural-compatibility-icon 'button)))))))

(advice-add 'dictionary-set-dictionary :around #'emacsvox-dictionary--choose)
(advice-add 'dictionary-set-strategy :around #'emacsvox-dictionary--choose)

(defvar emacsvox-dictionary--reply nil
  "Bind to t to collect the first result count for a Dictionary page.")

(defun emacsvox-dictionary--collect (reply)
  "Record the kind and count of the results in REPLY."
  (when (eq emacsvox-dictionary--reply t)
    (setq emacsvox-dictionary--reply (dictionary-reply-list reply))))

(advice-add 'dictionary-display-search-result :before #'emacsvox-dictionary--collect)
(advice-add 'dictionary-display-only-match-result :before #'emacsvox-dictionary--collect)
(advice-add 'dictionary-display-match-result :before #'emacsvox-dictionary--collect)

(defun emacsvox-dictionary--summary (word count kind &optional back)
  "Report COUNT results of KIND for WORD, or return to them with BACK."
  (let* ((suggested (eq kind 'suggestion))
         (cue (cond (back 'large-movement) ((not suggested) 'search-hit)))
         (label (pcase kind ('suggestion "suggestion") ('match "matching word")
                       (_ "definition"))))
    (emacsvox-aural-submit
     (concat (if suggested "Word not found. " (concat word ", "))
             count " " label (unless (equal count "1") "s"))
     :module 'dictionary :occasion 'inspection :facts '(:events (operation-completed))
     :compatibility-actions (when cue (list (emacsvox-aural-compatibility-icon cue))))))

(defun emacsvox-dictionary--word-bounds (nearby)
  "Find the word or symbol used by `current-word', optionally NEARBY."
  (save-excursion
    (when (and nearby (not (current-word t)))
      (skip-syntax-backward "^w_" (line-beginning-position))
      (when (bolp) (skip-syntax-forward "^w_" (line-end-position))))
    (skip-syntax-backward "w_")
    (let ((start (point)))
      (skip-syntax-forward "w_")
      (cons start (point)))))

(defun emacsvox-dictionary--query (word &optional lookup)
  "Keep explicit masks and voices on WORD from point or the region.
LOOKUP always uses the word at point even when a region is active."
  (save-match-data
    (let ((bounds (cond
                   ((and (not lookup) (use-region-p))
                    (cons (region-beginning) (region-end)))
                   ((or lookup (not (get-char-property (point) 'data)))
                    (emacsvox-dictionary--word-bounds lookup)))))
      (if (and bounds (equal word (buffer-substring-no-properties (car bounds) (cdr bounds))))
          (let ((copy (emacsvox--plain-yank-choice
                       (buffer-substring (car bounds) (cdr bounds)))))
            (emacsvox--protect-default-copies word (list (car bounds)) copy)
            copy)
        word))))

(advice-add 'dictionary-search-default :filter-return #'emacsvox-dictionary--query)

(defun emacsvox-dictionary--page (original &rest args)
  "Read the result once ORIGINAL has displayed the page requested by ARGS."
  (let ((lookup (ems-interactive-p 'dictionary-lookup-definition)))
    (if (not (or lookup (ems-interactive-p 'dictionary-search)
                 (ems-interactive-p 'dictionary-match-words)
                 (ems-interactive-p 'push-button)))
        (apply original args)
      (when lookup
        (setq args (cons (cons (emacsvox-dictionary--query (caar args) t)
                               (cdar args)) (cdr args))))
      (let ((emacsvox-dictionary--reply t))
        (prog1 (apply original args)
          (emacsvox-dictionary--read-page))))))

(defun emacsvox-dictionary--read-page (&optional back)
  "Read the summary or the restored line when going BACK in history."
  (when (derived-mode-p 'dictionary-mode)
    (if (and (consp emacsvox-dictionary--reply)
             (or (not back) (= (point) dictionary-marker)))
        (emacsvox-dictionary--summary
         (cadr dictionary-current-data) (cadr emacsvox-dictionary--reply)
         (cond ((equal "150" (car emacsvox-dictionary--reply)) 'definition)
               ((eq (car dictionary-current-data) 'dictionary-new-matching-internal) 'match)
               (t 'suggestion))
         back)
      (when back
        (let ((emacsvox-aural-submission-module 'dictionary))
          (emacsvox-speak--present-physical-line
           nil (list (emacsvox-aural-compatibility-icon 'large-movement))))))))

(defun emacsvox-dictionary--back (original &rest args)
  "Follow ORIGINAL with ARGS and report the position it actually restores."
  (if (not (or (ems-interactive-p 'dictionary-previous)
               (ems-interactive-p 'push-button)))
      (apply original args)
    (let ((emacsvox-dictionary--reply t))
      (prog1 (apply original args)
        (emacsvox-dictionary--read-page t)))))

(defun emacsvox--advice-dictionary-search-after (word &rest _)
  "Confirm the single definition delivered for WORD to a custom display."
  (when (and dictionary-display-definition-function
             (ems-interactive-p 'dictionary-search))
    (emacsvox-dictionary--summary word "1" 'definition)))

(advice-add 'dictionary-new-search :around #'emacsvox-dictionary--page)
(advice-add 'dictionary-new-matching :around #'emacsvox-dictionary--page)
(advice-add 'dictionary-restore-state :around #'emacsvox-dictionary--back)
(advice-add 'dictionary-search :after #'emacsvox--advice-dictionary-search-after)

(provide 'emacsvox-dictionary)

;;; emacsvox-dictionary.el ends here
