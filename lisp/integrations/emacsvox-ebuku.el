;;; emacsvox-ebuku.el --- Speech-enable EBUKU  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2022, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop ebuku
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
;; EBUKU ==  Emacs Buku front-end to manage bookmarks.

;;; Code:

;;   Required modules

(eval-when-compile  (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-source)
(require 'ebuku nil t)
(defvar ebuku-results-limit)
;;;  Map Faces:

(voice-setup-add-map
 '(
   (ebuku-comment-face voice-monotone)
   (ebuku-heading-face voice-bolden)
   (ebuku-help-face voice-lighten)
   (ebuku-tags-face voice-bolden)
   (ebuku-title-face voice-animate)
   (ebuku-url-face voice-smoothen)
   (ebuku-url-highlight-face voice-brighten)))

;;;  Interactive Commands:

(defun emacsvox--advice-ebuku--search-helper-filter-args (args)
  "Skip the extra prompt while retaining any exclusion supplied in ARGS."
  (if (nth 3 args) args
    (list (nth 0 args) (nth 1 args) (nth 2 args) "")))

(defconst emacsvox-ebuku--search-targets
  '(ebuku-search-on-any ebuku-search-on-all
    ebuku-search ebuku-search-on-reg ebuku-search-on-tag
    ebuku-search-on-recent ebuku-show-all ebuku-refresh)
  "Ebuku search commands that receive speech feedback.")

(defun emacsvox-ebuku--result-count ()
  "Count the bookmarks Ebuku has actually listed.
The heading sometimes omits the count or reports only the limit."
  (let ((pos (point-min)) (count 0))
    (while (< pos (point-max))
      (when (get-text-property pos 'buku-index) (cl-incf count))
      (setq pos (next-single-property-change pos 'buku-index nil (point-max))))
    count))

(defun emacsvox-ebuku--component-bounds (component)
  "Return the displayed bounds of the selected title or URL COMPONENT."
  (when (and (memq component '(title url)) (get-text-property (point) 'buku-index))
    (save-excursion
      ;; Both the title and URL carry the index.  Include the first
      ;; character when looking back from the start of the bookmark.
      (goto-char (previous-single-property-change
                  (1+ (point)) 'buku-index nil (point-min)))
      (when (eq component 'url) (forward-line))
      (let* ((end (line-end-position))
             (start (next-single-property-change (point) 'data nil end)))
        (when (< start end) (cons start end))))))

(defun emacsvox-ebuku--title ()
  "Return the displayed title of the bookmark at point with its voices."
  (when-let* ((bounds (emacsvox-ebuku--component-bounds 'title))
              (text (emacsvox-aural-source-substring (car bounds) (cdr bounds))))
    ;; Ebuku stores the whole title on every character.
    (remove-list-of-text-properties 0 (length text) '(data) text)
    (emacsvox-aural--describe-passwords text t)))

(defun emacsvox-ebuku--at-bookmark (original &rest args)
  "Call ORIGINAL on ARGS from just inside the first bookmark.
Ebuku scans backward for a property change.  At the first character
there is no earlier change to find."
  (let ((index (get-text-property (point) 'buku-index)))
    (if (and index (not (previous-single-property-change (point) 'buku-index))
             (equal index (get-text-property (1+ (point)) 'buku-index)))
        (save-excursion (forward-char) (apply original args))
      (apply original args))))

(declare-function emacsvox--present-copy "emacsvox-advice-editing")
(declare-function emacsvox--observe-copy "emacsvox-advice-editing")
(declare-function emacsvox--plain-copy-source "emacsvox-advice-editing")

(defun emacsvox--advice-ebuku--copy-component-around (original component)
  "Keep speech masks when ORIGINAL copies COMPONENT from plain bookmark data."
  (let* ((requested (seq-some #'ems-interactive-p
                              '(ebuku-copy-title ebuku-copy-url ebuku-copy-index)))
         (bounds (emacsvox-ebuku--component-bounds component))
         (source (and bounds (emacsvox--plain-copy-source (car bounds) (cdr bounds))))
         (notify (symbol-function 'message))
         confirmation
         ;; Ebuku confirms the unfiltered value even if Emacs refused it.
         ;; Let other messages, including filter warnings, pass through.
         (outcome
          (cl-letf (((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (if (equal format-string "Copied: %s")
                           (setq confirmation (apply #'format-message format-string args))
                         (apply notify format-string args)))))
            (emacsvox--observe-copy
             (if requested #'emacsvox-ebuku--at-bookmark original)
             (if requested (list original component) (list component))
             source 'declined))))
    (when (and confirmation (stringp (cdr outcome)))
      (let ((emacsvox-speak-messages (and (not requested) emacsvox-speak-messages)))
        (message "Copied: %s" (cdr outcome))))
    (when (and requested (cdr outcome))
      (emacsvox--present-copy 'ebuku (cdr outcome)))
    (car outcome)))

(defun emacsvox-ebuku--present (&optional count)
  "Read the selected bookmark and include COUNT after a search."
  (let* ((index (get-text-property (point) 'buku-index))
         (title (and index (emacsvox-ebuku--title)))
         (text (if (eq count 0) "No bookmarks"
                 (string-join (delq nil (list (and count (number-to-string count)) title))
                              ". "))))
    (unless (string-empty-p text)
      (emacsvox-aural-submit
       (if index (propertize text emacsvox-aural-object-property (list 'ebuku 'index index))
         text)
       :module 'ebuku :occasion (if count 'state-change 'navigation)
       :facts (if count '(:events (operation-completed)) '(:events (focus-entered)))
       :compatibility-actions
       (list (emacsvox-aural-compatibility-icon (if count 'task-done 'select-object)))))))

(defun emacsvox--advice-ebuku--search-helper-around (original &rest args)
  "Pass ARGS to ORIGINAL and report only a search that actually ran."
  (prog1 (apply original (emacsvox--advice-ebuku--search-helper-filter-args args))
    (when (seq-some #'ems-interactive-p emacsvox-ebuku--search-targets)
      (emacsvox-ebuku--present (emacsvox-ebuku--result-count)))))

(defun emacsvox--advice-ebuku-toggle-results-limit-after (&rest _)
  "Report the new Ebuku results limit."
  (when (ems-interactive-p 'ebuku-toggle-results-limit)
    (message "Results limit: %s" ebuku-results-limit)
    (emacsvox-icon 'button)))

(defun emacsvox-ebuku--move (target original args)
  "Report the bookmark or boundary reached by interactive TARGET with ARGS."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((start (point)))
      (prog1 (apply original args)
        (if (and (/= (point) start)
                 (eq (get-text-property (point) 'face) 'ebuku-url-face))
            (emacsvox-ebuku--present)
          (emacsvox-aural-submit
           (cond
            ((not (text-property-not-all (point-min) (point-max) 'buku-index nil))
             "No bookmarks")
            ((eq target 'ebuku-next-bookmark) "Last bookmark")
            (t "First bookmark"))
           :module 'ebuku :occasion 'navigation :facts '(:events (operation-failed))
           :interruption-policy 'lane))))))

(defun emacsvox--advice-ebuku-next-bookmark-around (original &rest args)
  "Read the bookmark reached by ORIGINAL with ARGS."
  (emacsvox-ebuku--move 'ebuku-next-bookmark original args))

(defun emacsvox--advice-ebuku-previous-bookmark-around (original &rest args)
  "Read the bookmark reached by ORIGINAL with ARGS."
  (emacsvox-ebuku--move 'ebuku-previous-bookmark original args))

(defun emacsvox--advice-ebuku-open-url-around (original &rest args)
  "Open the bookmark under point with ORIGINAL and ARGS."
  (if (not (ems-interactive-p 'ebuku-open-url)) (apply original args)
    (prog1 (apply #'emacsvox-ebuku--at-bookmark original args)
      (emacsvox-icon 'button))))

(defun emacsvox--advice-ebuku-after (&rest _)
  "Speak after opening Ebuku."
  (when (ems-interactive-p 'ebuku)
    (emacsvox-speak-mode-line) (emacsvox-icon 'open-object)))

(defconst emacsvox-ebuku--advice
  '((ebuku--search-helper :around emacsvox--advice-ebuku--search-helper-around)
    (ebuku--copy-component :around emacsvox--advice-ebuku--copy-component-around)
    (ebuku-next-bookmark :around emacsvox--advice-ebuku-next-bookmark-around)
    (ebuku-previous-bookmark :around emacsvox--advice-ebuku-previous-bookmark-around)
    (ebuku-toggle-results-limit :after emacsvox--advice-ebuku-toggle-results-limit-after)
    (ebuku-open-url :around emacsvox--advice-ebuku-open-url-around)
    (ebuku :after emacsvox--advice-ebuku-after))
  "Current Ebuku native advice specifications.")

(defun emacsvox-ebuku--install-advice ()
  "Install native advice after the optional Ebuku package loads."
  (dolist (entry emacsvox-ebuku--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

;;; Additional Keybindings:

(cl-declaim (special ebuku-mode-map))

(defun emacsvox-ebuku--install-keys ()
  "Install Emacsvox bindings in `ebuku-mode-map'."
  (cl-loop
   for b in
   '(
     ("/" ebuku-search-on-any)
     ("l" ebuku-search-on-all)
     ("r" ebuku-search-on-reg)
     ("t" ebuku-search-on-tag))
   do
   (emacsvox-keymap-update ebuku-mode-map b)))

(with-eval-after-load 'ebuku
  (emacsvox-ebuku--install-advice)
  (emacsvox-ebuku--install-keys))

(provide 'emacsvox-ebuku)

;;; emacsvox-ebuku.el ends here
