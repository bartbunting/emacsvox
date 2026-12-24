;;; emacsvox-org-export-feedback.el --- Org export, preview and publishing feedback  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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

;; Read the choices in Org's export dispatcher and report the file
;; or buffer it creates.  Remove the temporary EWW callback when the
;; preview appears or opening the file fails.

;;; Code:

(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)
(require 'emacsvox-org-presentation)

(defvar emacsvox-eww-post-hook)

;;; Export choices and results

(defun emacsvox--advice-org-export--dispatch-action-before
    (_prompt _allowed-keys entries _options first-key _expertp)
  "Present the export choices selected by FIRST-KEY from ENTRIES."
  (let ((choices
         (if first-key
             (cl-caddr (assoc first-key entries))
           entries)))
    (emacsvox-org--submit-text
     (mapconcat
      (lambda (entry)
        (format "%c: %s" (cl-first entry) (cl-second entry)))
      choices "\n")
     (emacsvox-org--feedback-facts
      'org-export 'focus-entered 'export-menu-opened)
     'inspection)))

(defun emacsvox--advice-org-md-export-as-markdown-after (&rest _)
  "Cue and speak after an interactive Org Markdown export."
  (when (ems-interactive-p 'org-md-export-as-markdown)
    (emacsvox-org--submit-text
     (emacsvox-org--buffer-summary)
     (emacsvox-org--feedback-facts
      'org-export 'object-changed 'export-completed)
     'notification 'task-done)))

(defun emacsvox--advice-org-export-to-file-after (_backend file &rest _)
  "Cue and report the Org export output FILE."
  (emacsvox-org--submit-message-feedback
   (emacsvox-org--feedback-facts
    'org-export 'object-changed 'export-completed)
   'notification 'save-object
   (format "Wrote %s" (abbreviate-file-name file))))

(defun emacsvox-org--publish-finished (_source output)
  "Report that Org produced published file OUTPUT."
  (emacsvox-org--submit-message-feedback
   (emacsvox-org--feedback-facts
    'org-export 'object-changed 'publish-completed)
   'notification 'save-object
   (format "Published %s" (abbreviate-file-name output))))

;;; HTML previews

(defun emacsvox-org--present-eww-preview ()
  "Present the current Org HTML preview and remove this one-shot callback."
  (remove-hook
   'emacsvox-eww-post-hook
   #'emacsvox-org--present-eww-preview)
  (emacsvox-org--submit-text
   (emacsvox-aural-source-substring (point-min) (point-max))
   (emacsvox-org--feedback-facts
    'org-export 'focus-entered 'preview-changed)
   'navigation))

(defun emacsvox-org-eww-file (file _link)
  "Preview exported HTML FILE in EWW with one native presentation."
  (add-hook
   'emacsvox-eww-post-hook
   #'emacsvox-org--present-eww-preview)
  (condition-case error-data
      (funcall-interactively #'eww-open-file file)
    (error
     (remove-hook
      'emacsvox-eww-post-hook
      #'emacsvox-org--present-eww-preview)
     (signal (car error-data) (cdr error-data)))))

(provide 'emacsvox-org-export-feedback)

;;; emacsvox-org-export-feedback.el ends here
