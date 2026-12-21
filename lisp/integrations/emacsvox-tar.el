;;; emacsvox-tar.el --- Speech enable Tar Mode -*- lexical-binding: t; -*-

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speak, Spoken Output, tar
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
;; Auditory interface to tar mode
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'tar-mode)
(require 'emacsvox-arc)

;;;  Helpers

(defun emacsvox-tar--entry-facts (entry)
  "Identify the type and deletion flag of the current Tar ENTRY."
  (append
   (list :role 'filesystem-entry
         :entry-kind (pcase (tar-header-link-type entry)
                       ((or 'nil 0) 'file)
                       ((or 5 20) 'directory)
                       (2 'symbolic-link)
                       (_ 'other)))
   (when (eq (char-after (line-beginning-position)) ?D)
     '(:states (deletion-flagged)))))

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-tar-speak-line ()
  "Speak the current listing line with the member's identity."
  (if-let* ((entry (tar-current-descriptor t)))
      (let ((emacsvox-aural-submission-module 'tar)
            (emacsvox-aural-submission-occasion 'navigation)
            (emacsvox-aural-submission-facts
             (append (emacsvox-tar--entry-facts entry) '(:events (focus-entered)))))
        (emacsvox-speak--present-physical-line
         nil nil (list 'tar 'position (line-beginning-position))))
    (message "No file on this line")))

;;;  Advice

(defun emacsvox--advice-tar-next-line-after (&rest _)
  "Speak."
  (when (ems-interactive-p 'tar-next-line)
    (emacsvox-tar-speak-line)))

(advice-add 'tar-next-line :after
            #'emacsvox--advice-tar-next-line-after)

(defun emacsvox--advice-tar-previous-line-after (&rest _)
  "Speak."
  (when (ems-interactive-p 'tar-previous-line)
    (emacsvox-tar-speak-line)))

(advice-add 'tar-previous-line :after
            #'emacsvox--advice-tar-previous-line-after)

(defun emacsvox-tar--mark-row (destination)
  "Return the member name and facts, using the full line at DESTINATION."
  (when-let* ((entry (tar-current-descriptor t)))
    (let* ((name (tar-header-name entry))
           (end (- (line-end-position)
                   (if (memq (tar-header-link-type entry) '(1 2))
                       (+ 5 (length (tar-header-link-name entry))) 0)))
           (start (- end (length name))))
      (cons
       (cond (destination
              (emacsvox-aural-source-substring (line-beginning-position) (line-end-position)))
             ((and (>= start (line-beginning-position))
                   (equal name (buffer-substring-no-properties start end)))
              (emacsvox-aural-source-substring start end))
             (t name))
       (emacsvox-tar--entry-facts entry)))))

(defun emacsvox-tar--mark-around (original &rest args)
  "Report actual changes made by ORIGINAL with ARGS."
  (if (or (ems-interactive-p 'tar-flag-deleted)
          (ems-interactive-p 'tar-unflag)
          (ems-interactive-p 'tar-unflag-backwards))
      (emacsvox-arc--mark 'tar #'emacsvox-tar--mark-row original args)
    (apply original args)))

(advice-add 'tar-flag-deleted :around #'emacsvox-tar--mark-around)

(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(defun emacsvox--advice-tar-extract-after (&rest _)
  "Read the selected Tar member after stopping the previous speech."
  (when (or (ems-interactive-p 'tar-extract)
            (ems-interactive-p 'tar-extract-other-window)
            (ems-interactive-p 'tar-view))
    (let ((emacsvox-aural-submission-module 'tar))
      (emacsvox-speak--destination 'open-object 'all))))

(advice-add 'tar-extract :after #'emacsvox--advice-tar-extract-after)

;;;  additional interactive commands

(defsubst ems--tar-mode-to-string (mode)
  "Convert mode to speakable string."
  ;; The first character describes the file type.
  (substring (file-modes-number-to-symbolic mode) 1))

(defun emacsvox-tar--inspect (field)
  "Report FIELD for the current member on each request."
  (unless (eq major-mode 'tar-mode)
    (error "This command should be called only in tar mode"))
  (let* ((entry (tar-current-descriptor))
         (text
          (pcase field
            ('permissions (concat "Permissions " (ems--tar-mode-to-string (tar-header-mode entry))))
            ('size (format "File size %s" (tar-header-size entry)))
            ('modification-time
             (concat "Modified on "
                     (format-time-string emacsvox-speak-time-format (tar-header-date entry)))))))
    (let ((emacsvox-speak-messages nil))
      (message "%s" text))
    (emacsvox-aural-submit
     (propertize text emacsvox-aural-object-property
                 (list 'tar 'position (line-beginning-position)))
     :module 'tar :occasion 'inspection
     :facts (append (emacsvox-tar--entry-facts entry)
                    (list :events '(entry-inspected) :entry-inspection-kind field)))
    text))

(defun emacsvox-tar-speak-file-permissions ()
  "Speak permissions of file current entry "
  (interactive)
  (emacsvox-tar--inspect 'permissions))

(defun emacsvox-tar-speak-file-size ()
  "Speak size of file current entry "
  (interactive)
  (emacsvox-tar--inspect 'size))

(defun emacsvox-tar-speak-file-date ()
  "Speak date of file current entry "
  (interactive)
  (emacsvox-tar--inspect 'modification-time))

(defun emacsvox-tar-setup-keys ()
  "Setup emacsvox keys for tar mode"
  
  (define-key tar-mode-map "z" 'emacsvox-tar-speak-file-size)
  (define-key tar-mode-map "/" 'emacsvox-tar-speak-file-permissions)
  (define-key tar-mode-map "c" 'emacsvox-tar-speak-file-date)
  )

(emacsvox-tar-setup-keys)

(provide 'emacsvox-tar)

;;; emacsvox-tar.el ends here
