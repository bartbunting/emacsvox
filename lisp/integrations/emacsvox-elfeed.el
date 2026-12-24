;;; emacsvox-elfeed.el --- Speech-enable ELFEED -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop elfeed, Feed Reader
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
;; ELFEED ==  Feed Reader for Emacs.
;; Install from elpa
;; M-x package-install  elfeed

;;   Required modules:
;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-we)
(require 'elfeed "elfeed" 'no-error)

(defvar elfeed-search-mode-map)
(declare-function elfeed-search-selected "ext:elfeed-search" (&optional ignore-region))
(declare-function elfeed-meta "ext:elfeed-db" (thing key &optional default))
(declare-function elfeed-entry-title "ext:elfeed-db" (entry) t)
(declare-function elfeed-entry-link "ext:elfeed-db" (entry) t)
(declare-function elfeed-entry-tags "ext:elfeed-db" (entry) t)
(declare-function elfeed-tag "ext:elfeed-db" (entry-or-entry-list &rest tags))
(declare-function elfeed-untag "ext:elfeed-db" (entry-or-entry-list &rest tags))

;;;  Map Faces to voices

(voice-setup-add-map
 '(
   (elfeed-search-date-face  voice-smoothen)
   (elfeed-search-title-face voice-lighten)
   (elfeed-search-unread-title-face voice-bolden)
   (elfeed-search-feed-face voice-animate)
   (elfeed-search-tag-face voice-lighten)))

;;;  Advice interactive commands:

(defvar emacsvox-elfeed--advice nil
  "Current Elfeed targets and their native advice functions.")
(setq emacsvox-elfeed--advice nil)

(defun emacsvox-elfeed--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function)
            emacsvox-elfeed--advice))))

(defun emacsvox-elfeed--task-feedback ()
  "Confirm an Elfeed operation and speak the current line."
  (emacsvox-icon 'task-done)
  (emacsvox-speak-line))

(emacsvox-elfeed--register-after-group
 '(elfeed-apply-hooks-now elfeed-search-browse-url elfeed-show-visit
   elfeed-update-feed elfeed-update elfeed-show-refresh
   elfeed-search-update--force elfeed-search-update
   elfeed-search-untag-all-unread
   elfeed-search-untag-all elfeed-search-tag-all-unread
   elfeed-search-tag-all elfeed-load-opml elfeed-export-opml
   elfeed-db-compact elfeed-add-feed)
 #'emacsvox-elfeed--task-feedback)

(defun emacsvox-elfeed--selection-feedback ()
  "Speak an Elfeed tag selection."
  (emacsvox-icon 'select-object)
  (emacsvox-speak-line))

(emacsvox-elfeed--register-after-group
 '(elfeed-show-tag elfeed-show-untag)
 #'emacsvox-elfeed--selection-feedback)

(defun emacsvox-elfeed--open-entry-feedback ()
  "Speak an Elfeed entry after opening it."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-line))

(emacsvox-elfeed--register-after-group
 '(elfeed-show-entry)
 #'emacsvox-elfeed--open-entry-feedback)

(defun emacsvox-elfeed--task-icon-feedback ()
  "Confirm an Elfeed enclosure operation."
  (emacsvox-icon 'task-done))

(emacsvox-elfeed--register-after-group
 '(elfeed-show-add-enclosure-to-playlist elfeed-show-play-enclosure)
 #'emacsvox-elfeed--task-icon-feedback)

(defun emacsvox-elfeed--open-feedback ()
  "Play an icon after opening Elfeed."
  (emacsvox-icon 'open-object))

(emacsvox-elfeed--register-after-group
 '(elfeed)
 #'emacsvox-elfeed--open-feedback)

(defun emacsvox-elfeed--close-feedback ()
  "Speak after closing an Elfeed view."
  (emacsvox-icon 'close-object)
  (emacsvox-speak-mode-line))

(emacsvox-elfeed--register-after-group
 '(elfeed-kill-buffer elfeed-search-quit-window)
 #'emacsvox-elfeed--close-feedback)

(defun emacsvox-elfeed--yank-feedback ()
  "Play an icon after copying an Elfeed URL."
  (emacsvox-icon 'yank-object))

(emacsvox-elfeed--register-after-group
 '(elfeed-search-yank)
 #'emacsvox-elfeed--yank-feedback)

;;;  Helpers:

(defun emacsvox-elfeed-entry-at-point ()
  "Return entry at point."
  (elfeed-search-selected t))

(defun emacsvox-elfeed--title-column (title)
  "Return the part of TITLE printed on this row, with its overlays."
  (let ((pos (pos-bol)) (end (pos-eol)))
    ;; The standard printer can shorten the title to fit its column.
    (while (and (< pos end)
                (not (equal (get-text-property pos 'follow-link) [elfeed-entry])))
      (setq pos (next-single-property-change pos 'follow-link nil end)))
    (if (< pos end)
        (let ((stop (min (+ pos (length title))
                         (next-single-property-change pos 'follow-link nil end))))
          (when (string-prefix-p (buffer-substring-no-properties pos stop) title)
            (emacsvox-aural-source-substring pos stop)))
      ;; A custom printer may insert the title without a link.
      (when-let* ((offset (string-search title (buffer-substring-no-properties (pos-bol) end)))
                  (start (+ (pos-bol) offset)))
        (emacsvox-aural-source-substring start (+ start (length title)))))))

(defun emacsvox-elfeed--title-text (title)
  "Return the full TITLE with the voices and marks of its displayed column."
  (let ((text (copy-sequence title))
        (row (emacsvox-elfeed--title-column title)))
    (when row
      ;; A custom printer can strip marks.  Add the row's properties to
      ;; the original and leave the entry object out of the speech copy.
      (remove-list-of-text-properties 0 (length row) '(elfeed-entry) row)
      (let ((start 0))
        (while (< start (length row))
          (let ((next (next-property-change start row (length row))))
            (add-text-properties start next (text-properties-at start row) text)
            (setq start next)))))
    (let ((start 0))
      (while (< start (length text))
        (let ((next (next-single-property-change start 'personality text (length text))))
          (unless (get-text-property start 'personality text)
            (put-text-property start next 'personality 'voice-brighten text))
          (setq start next))))
    text))

(defun emacsvox-elfeed-speak-entry-at-point ()
  "Speak entry at point."
  (interactive)
  (let* ((e (emacsvox-elfeed-entry-at-point))
         (name (and e (or (elfeed-meta e :title) (elfeed-entry-title e))))
         (title (cond ((null e) nil)
                      ((or (null name) (string-empty-p name)) (elfeed-entry-link e))
                      (t name)))
         (tags (and e (elfeed-entry-tags e))))
    (unless e (message "No entry here"))
    (when title
      (tts-speak (emacsvox-elfeed--title-text title))
      (when (memq 'read tags)
        (emacsvox-icon 'modified-object))
      (when (memq 'seen  tags)
        (emacsvox-icon 'mark-object))
      (emacsvox-icon 'item)
      (elfeed-tag e 'seen))))

;;;  Define additional interactive commands:

(defun emacsvox-elfeed-next-entry ()
  "Move to next entry and speak it."
  (interactive)
  (forward-line 1)
  (emacsvox-elfeed-speak-entry-at-point))

(defun emacsvox-elfeed-previous-entry ()
  "Move to previous entry and speak it."
  (interactive)
  (forward-line -1)
  (emacsvox-elfeed-speak-entry-at-point))

(defun emacsvox-elfeed-filter-entry-at-point ()
  "Display current article after filtering."
  (interactive)
  (if-let* ((entry (emacsvox-elfeed-entry-at-point)))
      (progn
        (when (string= "" emacsvox-we-recent-xpath-filter)
          (setq emacsvox-we-recent-xpath-filter "//p"))
        (elfeed-untag entry 'unread)
        (emacsvox-we-xslt-filter
         emacsvox-we-recent-xpath-filter (elfeed-entry-link entry) 'speak))
    (message "No link under point.")))

(defun emacsvox-elfeed-eww-entry-at-point ()
  "Display current article in EWW."
  (interactive)
  (if-let* ((entry (emacsvox-elfeed-entry-at-point)))
      (progn
        (elfeed-untag entry 'unread)
        (eww (elfeed-entry-link entry)))
    (message "No link under point.")))

;;;  Silence warnings/errors

(defconst emacsvox-elfeed--silenced-targets
  '(elfeed-update-feed elfeed-handle-parse-error elfeed-handle-http-error
    elfeed-unjam elfeed-update)
  "Elfeed operations whose incidental errors are silenced.")

(cl-loop
 for target in emacsvox-elfeed--silenced-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest args)
     ,(format "Call `%s' while silencing incidental errors." target)
     (ems-with-errors-silenced
      (apply original args))))
 (push (list target :around advice-function) emacsvox-elfeed--advice))

;;;  Set things up

(defun emacsvox--advice-elfeed-search-mode-after (&rest _)
  "Set up Emacsvox commands."
  
  (setq goal-column 11)
  (define-key elfeed-search-mode-map "n" 'emacsvox-elfeed-next-entry)
  (define-key elfeed-search-mode-map "p"
              'emacsvox-elfeed-previous-entry)
  (define-key elfeed-search-mode-map "."
              'emacsvox-elfeed-filter-entry-at-point)
  (define-key elfeed-search-mode-map [right]
              'emacsvox-elfeed-filter-entry-at-point)
  (define-key elfeed-search-mode-map "e"
              'emacsvox-elfeed-eww-entry-at-point)
  (define-key elfeed-search-mode-map " "
              'emacsvox-elfeed-speak-entry-at-point))

(push '(elfeed-search-mode :after
        emacsvox--advice-elfeed-search-mode-after)
      emacsvox-elfeed--advice)

(defconst emacsvox-elfeed--removed-targets
  '(elfeed-ssearch-show-entry)
  "Misspelled Elfeed targets removed during migration.")

(defun emacsvox-elfeed--install-advice ()
  "Install native advice for currently loaded Elfeed features."
  (dolist (entry emacsvox-elfeed--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function
                    (list (cons 'name function)))))))

(dolist (feature '(elfeed elfeed-db elfeed-search elfeed-show))
  (eval
   `(with-eval-after-load ',feature
      (emacsvox-elfeed--install-advice))))

(provide 'emacsvox-elfeed)

;;; emacsvox-elfeed.el ends here
