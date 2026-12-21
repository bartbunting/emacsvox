;;; emacsvox-arc.el --- Speech enable archive-mode -*- lexical-binding: t; -*-

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speak, Spoken Output, archive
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
;; Auditory interface to archive mode
;; This lets Emacs manipulate package files such as .zip and .jar files.
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-source)
(require 'arc-mode)

;;;  Helpers

(defun emacsvox-arc--name (entry)
  "Keep speech properties on the displayed name of ENTRY.
The descriptor itself lacks the listing's voices and masks.  Match
the name from the end so optional fields and wide characters work."
  (let* ((name (archive--file-desc-int-file-name entry))
         (end (line-end-position))
         (start (- end (length name))))
    (if (and (>= start (line-beginning-position))
             (equal name (buffer-substring-no-properties start end)))
        (emacsvox-aural--describe-passwords
         (emacsvox-aural-source-substring start end) t)
      name)))

(defun emacsvox-arc--entry-facts (entry)
  "Identify the kind and mark of the current archive ENTRY."
  (let ((mode (or (archive--file-desc-mode entry) 0)))
    (append
     (list :role 'filesystem-entry
           :entry-kind (pcase (logand mode #o170000)
                         ((or 0 #o100000) 'file)
                         (#o120000 'symbolic-link)
                         (_ 'other)))
     (pcase (char-after (line-beginning-position))
       (?* '(:states (marked)))
       (?D '(:states (deletion-flagged)))))))

(defun emacsvox-arc--present (entry text &optional field)
  "Present TEXT for ENTRY, identifying a requested FIELD on inspection."
  (emacsvox-aural-submit
   (propertize text emacsvox-aural-object-property
               (list 'arc 'position (line-beginning-position)))
   :module 'arc :occasion (if field 'inspection 'navigation)
   :facts (append (emacsvox-arc--entry-facts entry)
                  (list :events (if field '(entry-inspected) '(focus-entered)))
                  (when (and field (not (eq field 'name)))
                    (list :entry-inspection-kind field)))))

(defun emacsvox-archive-speak-line ()
  "Speak the member at point or the listing line outside a member."
  (if-let* ((entry (archive-get-descr t)))
      (emacsvox-arc--present entry (emacsvox-arc--name entry))
    (emacsvox-speak-line)))

;;;  fix interactive commands that need fixing 

;;;  Advice

(defun emacsvox-arc--mark-row (_destination)
  "Return the current member name and facts, or nil off a member."
  (when-let* ((entry (archive-get-descr t)))
    (cons (emacsvox-arc--name entry) (emacsvox-arc--entry-facts entry))))

(defun emacsvox-arc--mark-feedback (module row changes moved)
  "Describe CHANGES in MODULE and the destination if point MOVED.
ROW returns the spoken member and facts at point.  Its argument is
non-nil for the destination, where Tar reads the whole listing line."
  (let* ((count (length changes))
         (start (caar changes))
         (target (and (= count 1)
                      (save-excursion (goto-char start) (funcall row nil))))
         (next (and moved (not (equal start (line-beginning-position)))
                    (funcall row t)))
         (mark (and start (char-after start)))
         (event (pcase mark (?D 'entry-deletion-flagged) (?* 'entry-marked)
                       (?\s 'entry-unmarked)))
         (cue (and event (if (eq event 'entry-unmarked) 'deselect-object 'mark-object)))
         (action
          (when event
            (propertize
             (concat (pcase event ('entry-deletion-flagged "Flagged for deletion ")
                            ('entry-marked "Marked ") (_ "Unmarked "))
                     (if target (car target)
                       (format "%d file%s" count (if (= count 1) "" "s")))
                     (when next ". "))
             emacsvox-aural-object-property
             (if target (list module 'position start) 'archive-marks)
             emacsvox-aural-occasion-property 'state-change
             emacsvox-aural-facts-property
             (append (or (cdr target) '(:role filesystem-listing)) (list :events (list event))))))
         (destination
          (when next
            (propertize (car next)
                        emacsvox-aural-object-property (list module 'position (line-beginning-position))
                        emacsvox-aural-occasion-property 'navigation
                        emacsvox-aural-facts-property (append (cdr next) '(:events (focus-entered)))))))
    (when (or action destination)
      (emacsvox-aural-submit
       (concat action destination)
       :module module :occasion (if action 'state-change 'navigation)
       :compatibility-actions (when cue (list (emacsvox-aural-compatibility-icon cue)))))))

(defun emacsvox-arc--mark (module row original args)
  "Run ORIGINAL with ARGS in MODULE and use ROW to read the changed marks."
  (let ((start (line-beginning-position)))
    (pcase-let ((`(,result . ,changes) (emacsvox-aural--track-entry-marks original args)))
      (emacsvox-arc--mark-feedback module row changes (/= start (line-beginning-position)))
      result)))

(defun emacsvox-arc--mark-around (original &rest args)
  "Watch marks changed by ORIGINAL with ARGS, including reversed counts."
  (if (or (ems-interactive-p 'archive-mark)
          (ems-interactive-p 'archive-flag-deleted)
          (ems-interactive-p 'archive-unflag)
          (ems-interactive-p 'archive-unflag-backwards)
          (ems-interactive-p 'archive-unmark-all-files))
      (emacsvox-arc--mark 'arc #'emacsvox-arc--mark-row original args)
    (apply original args)))

;; The four single-row commands all pass through archive-flag-deleted.
(advice-add 'archive-flag-deleted :around #'emacsvox-arc--mark-around)
(advice-add 'archive-unmark-all-files :around #'emacsvox-arc--mark-around)

(defun emacsvox--advice-archive-next-line-after (&rest _)
  "Speak"
  (when (ems-interactive-p 'archive-next-line)
    (emacsvox-archive-speak-line)))

(advice-add 'archive-next-line :after
            #'emacsvox--advice-archive-next-line-after)

(defun emacsvox--advice-archive-previous-line-after (&rest _)
  "Speak"
  (when (ems-interactive-p 'archive-previous-line)
    (emacsvox-archive-speak-line)))

(advice-add 'archive-previous-line :after
            #'emacsvox--advice-archive-previous-line-after)

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(defvar emacsvox-last-message)

(defvar emacsvox-arc--extraction nil
  "Current interactive archive operation, either `copy' or `visit'.")

(defun emacsvox-arc--copy (original &rest args)
  "Guard the extraction of each member copied by ORIGINAL with ARGS."
  (let ((emacsvox-arc--extraction (and (ems-interactive-p 'archive-copy-file) 'copy)))
    (apply original args)))

(defun emacsvox-arc--check-extraction (original extractor archive name)
  "Check EXTRACTOR's result for NAME in ARCHIVE after calling ORIGINAL.
On Emacs 30 and 31 the copy loop writes even after a nil result.
The external extractors below can also return a process exit status
or a signal description.  Other extractors have their own contracts."
  (let* ((result (funcall original extractor archive name))
         (copy (eq emacsvox-arc--extraction 'copy))
         (failed
          (and (or copy (and (eq emacsvox-arc--extraction 'visit)
                             (eq extractor 'archive-zip-extract)))
               (memq extractor '(archive-zip-extract archive-7z-extract
                                 archive-lzh-extract archive-lzh-exe-extract
                                 archive-rar-extract archive-rar-exe-extract
                                 archive-squashfs-extract archive-zoo-extract))
               (or (and (integerp result) (/= result 0)) (stringp result)))))
    (cond
     ((and copy (or failed (null result)))
      (user-error "Extraction failed. File not copied"))
     (failed
      ;; A nil result lets Archive discard just the buffer it created.
      (message "Extraction failed (status %s)" result)
      nil)
     (t result))))

(advice-add 'archive-copy-file :around #'emacsvox-arc--copy)
(advice-add 'archive--extract-file :around #'emacsvox-arc--check-extraction)

(defun emacsvox--advice-archive-extract-around (original &rest arguments)
  "Read the member selected by ORIGINAL with ARGUMENTS.
The opening commands call `archive-extract'.  It can catch
an extraction error, print it and return without leaving the list."
  (if (not (or (ems-interactive-p 'archive-extract)
               (ems-interactive-p 'archive-extract-other-window)
               (ems-interactive-p 'archive-display-other-window)
               (ems-interactive-p 'archive-view)))
      (apply original arguments)
    (let ((source (current-buffer))
          (emacsvox-arc--extraction 'visit)
          latest)
      ;; A new attempt can fail with exactly the same message.
      (prog1 (let (emacsvox-last-message)
               (prog1 (apply original arguments)
                 (setq latest emacsvox-last-message)))
        (when latest (setq emacsvox-last-message latest))
        (unless (eq (window-buffer) source)
          (let ((emacsvox-aural-submission-module 'arc))
            (emacsvox-speak--destination 'open-object 'all)))))))

(advice-add 'archive-extract :around #'emacsvox--advice-archive-extract-around)

;;;  interactive commands

(defvar emacsvox-arc-header-list-format nil
  "Field names in the header line")

(defun emacsvox-arc-get-header-line-format ()
  "Return  header line format vector, after
first initializing it if necessary."
  
  (unless emacsvox-arc-header-list-format
    (let ((line nil)
          (fields nil))
      (save-excursion
        (goto-char (point-min))
        (setq line (ems--this-line)))
      (setq fields (split-string line))
      (cl-loop for f in fields 
               and i from 0
               do
               (setq emacsvox-arc-header-list-format
                     (cons
                      (list f i)
                      emacsvox-arc-header-list-format)))))
  emacsvox-arc-header-list-format)
(defun emacsvox-arc-get-field-index (field)
  (let ((marked-p
         (save-excursion
           (beginning-of-line)
           (= ?\  (following-char))))
        (pos (cadr (assoc field (emacsvox-arc-get-header-line-format)))))
    (if marked-p (1- pos) pos)))

(defun emacsvox-arc--inspect (field)
  "Report FIELD from the archive member at point, even in a compact listing."
  (unless (eq major-mode 'archive-mode)
    (user-error "This command should be called only in archive mode"))
  (if-let* ((entry (archive-get-descr t)))
      (let* ((value
              (pcase field
                ('name (emacsvox-arc--name entry))
                ('size (archive--file-desc-size entry))
                ('modification-time (archive--file-desc-time entry))
                ('permissions
                 (when-let* ((mode (archive--file-desc-mode entry)))
                   (file-modes-number-to-symbolic mode)))))
             (text
              (format (pcase field
                        ('name "File: %s")
                        ('size "Size: %s")
                        ('modification-time "Modified on %s")
                        ('permissions "Permissions %s"))
                      (if (or (null value) (equal value ""))
                          "unavailable"
                        value))))
        (let ((emacsvox-speak-messages nil))
          (message "%s" text))
        (emacsvox-arc--present entry text field))
    (message "No file on this line")))

(defun emacsvox-arc-speak-file-name ()
  "Speak the name of the file on current line"
  (interactive)
  (emacsvox-arc--inspect 'name))

(defun emacsvox-arc-speak-file-size ()
  "Speak the size of the file on current line"
  (interactive)
  (emacsvox-arc--inspect 'size))

(defun emacsvox-arc-speak-file-modification-time ()
  "Speak modification time of the file on current line"
  (interactive)
  (emacsvox-arc--inspect 'modification-time))

(defun emacsvox-arc-speak-file-permissions ()
  "Speak permissions of file current entry "
  (interactive)
  (emacsvox-arc--inspect 'permissions))

(defun emacsvox-arc-setup-keys ()
  "Setup emacsvox keys for arc mode"
  
  (define-key archive-mode-map "." 'emacsvox-arc-speak-file-name)
  (define-key archive-mode-map "c" 'emacsvox-arc-speak-file-modification-time)
  (define-key archive-mode-map "z" 'emacsvox-arc-speak-file-size)
  (define-key archive-mode-map "/"
              'emacsvox-arc-speak-file-permissions)
  )

(emacsvox-arc-setup-keys)

(provide 'emacsvox-arc)

;;; emacsvox-arc.el ends here
