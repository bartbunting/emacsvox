;;; emacsvox-xref.el --- Speech-enable XREF  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop xref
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
;; XREF ==  Cross-references in source code.
;; This is part of Emacs 25.
;; This module speech-enables xref

;;   Required modules:
;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'xref)

(declare-function emacsvox-advice-completion--restore-typed-voices
                  "emacsvox-advice-completion")
(declare-function emacsvox-compile--take-next-error "emacsvox-compile")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function emacsvox-speak--present-source-line "emacsvox-speak")

(defun emacsvox-xref--goto-source (location entry)
  "Locate LOCATION in the current buffer, using ENTRY for a file location.
ENTRY holds the buffer, last line number and start of that line.  File
matches usually arrive in order, so resume from the last line."
  (if entry
      (let ((line (xref-file-location-line location)))
        (goto-char (nth 2 entry))
        (when (and (integerp line) (> line 0)
                   (zerop (forward-line (- line (cadr entry)))))
          (setcdr entry (list line (point)))))
    (let ((pos (xref-buffer-location-position location)))
      (when (and (integer-or-marker-p pos)
                 (or (not (markerp pos)) (eq (marker-buffer pos) (current-buffer)))
                 (<= (point-min) pos (point-max)))
        (goto-char pos)))))

(defun emacsvox-xref--open-files ()
  "Index open files and the last source line checked in each."
  (let ((files (make-hash-table :test #'equal)))
    (dolist (buffer (buffer-list))
      (when-let* ((file (buffer-file-name buffer)))
        (puthash file (list buffer 1 1) files)))
    files))

(defun emacsvox-xref--source-line (location files &optional reader)
  "Return the marked source line for LOCATION in an open buffer.
LOCATION can name a buffer directly or a file in FILES.  Never ask a
backend to visit a location just to read a results list.  When given,
call READER with the line bounds in that buffer to prepare the result."
  (let* ((file (and (xref-file-location-p location)
                    (gethash (xref-file-location-file location) files)))
         (source (if file (car file)
                   (and (xref-buffer-location-p location)
                        (xref-buffer-location-buffer location)))))
    (when (buffer-live-p source)
      (with-current-buffer source
        (save-excursion
          (save-restriction
            (widen)
            (when (emacsvox-xref--goto-source location file)
              (let ((beg (line-beginning-position)) (end (line-end-position)))
                (when (or (text-property-not-all beg end 'personality nil)
                          (text-property-not-all beg end 'emacsvox-aural--password-source nil)
                          (text-property-not-all beg end 'secret nil)
                          (cl-some (lambda (ov) (overlay-get ov 'secret)) (overlays-in beg end)))
                  (funcall (or reader #'emacsvox-aural-source-substring) beg end))))))))))

(defun emacsvox-xref--protect-copy (text beg end)
  "Restore marks from TEXT if it matches BEG through END and report success."
  (when (and (= (length text) (- end beg))
             (equal text (buffer-substring-no-properties beg end)))
    (emacsvox--restore-inserted-masks beg (emacsvox-aural--mask-passwords text))
    ;; As with a completion, keep an explicit mute on either copy.
    (emacsvox-advice-completion--restore-typed-voices text beg end)
    t))

(defun emacsvox-xref--protect-results ()
  "Keep explicit source marks on matching Xref rows, leaving folds local."
  (let ((files (emacsvox-xref--open-files)) (inhibit-field-text-motion t))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((item (get-text-property (point) 'xref-item))
                    (text (emacsvox-xref--source-line (xref-item-location item) files))
                    (end (line-end-position))
                    ;; Multiple matches on one line share a single prefix.
                    (first (next-single-property-change (point) 'xref-item nil end))
                    (beg (- first (length (xref-item-summary item))))
                    ((<= (point) beg first)))
          ;; Some backends split one line across matches.  Others repeat
          ;; the full line for each match, possibly beside a stale copy.
          (unless (or (emacsvox-xref--protect-copy text beg end) (= first end))
            (while (< beg end)
              (emacsvox-xref--protect-copy text beg first)
              (setq beg first
                    first (next-single-property-change beg 'xref-item nil end)))))
        (forward-line 1)))))

(add-hook 'xref-after-update-hook #'emacsvox-xref--protect-results)
;;;   Advice Interactive Commands:

(defun emacsvox-xref--read-destination (icon)
  "Read the line selected by Xref and play ICON.
Opening a list can leave the caller's buffer current even after
selecting the window that shows the results."
  (with-current-buffer (window-buffer)
    (emacsvox-aural-call-with-submission
     #'emacsvox-speak--present-physical-line
     :arguments (list nil (list (emacsvox-aural-compatibility-icon icon 'after)))
     :module 'xref :occasion 'navigation :facts '(:events (focus-entered)))))

(cl-loop
 for target in
 '(xref-pop-marker-stack pop-tag-mark xref-go-back xref-go-forward
   xref-quit-and-pop-marker-stack)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak after an interactive Xref movement command."
       (when (ems-interactive-p ',target)
         (emacsvox-xref--read-destination 'large-movement)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defvar emacsvox-xref--visit-status nil
  "Status of a location display during the current interactive Xref command.")

(defun emacsvox-xref--at-location-p (location window)
  "Check that WINDOW shows LOCATION, including the requested line and column.
Xref can approximate a stale position by moving to the end of the file
or counting a column past the end of a shortened line."
  (and (window-live-p window)
       (with-current-buffer (window-buffer window)
         (let ((pos (window-point window)))
           (cond
            ((xref-buffer-location-p location)
             (let ((target (xref-buffer-location-position location)))
               (and (eq (current-buffer) (get-buffer (xref-buffer-location-buffer location)))
                    (integer-or-marker-p target)
                    (or (not (markerp target)) (eq (marker-buffer target) (current-buffer)))
                    (= pos target))))
            ((xref-file-location-p location)
             (save-restriction
               (widen)
               (save-excursion
                 (goto-char pos)
                 (let ((inhibit-field-text-motion t)
                       (column (xref-file-location-column location)))
                   (and (equal (line-number-at-pos) (xref-file-location-line location))
                        (or (null column) (equal (- pos (line-beginning-position)) column)))))))
            ;; Backends can supply their own opaque location types.
            (t t))))))

(defun emacsvox-xref--check-location (original location &rest arguments)
  "Track the window that ORIGINAL displays for LOCATION with ARGUMENTS.
A failed display returns the error message in place of a window."
  (let ((result (apply original location arguments)))
    (when (or emacsvox-xref--visit-status ems--interactive-fn-name)
      (let ((shown (emacsvox-xref--at-location-p location result)))
        (when emacsvox-xref--visit-status
          (setq emacsvox-xref--visit-status (if shown 'shown 'failed)))
        ;; Next Error ignores the return value too.
        (when (and (not shown) (fboundp 'emacsvox-compile--take-next-error))
          (emacsvox-compile--take-next-error))))
    result))

(advice-add 'xref--show-location :around #'emacsvox-xref--check-location
            '((name . emacsvox)))

(defun emacsvox-xref--check-direct-visit (item &rest _)
  "Check a sole definition or other direct visit to ITEM without a list."
  (when (and emacsvox-xref--visit-status
             (not (emacsvox-xref--at-location-p (xref-item-location item) (selected-window))))
    (setq emacsvox-xref--visit-status 'failed)))

(advice-add 'xref-pop-to-location :after #'emacsvox-xref--check-direct-visit
            '((name . emacsvox)))

(defun emacsvox-xref--visit (command original &rest arguments)
  "Read the destination of COMMAND running ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((start (point))
           (emacsvox-xref--visit-status 'pending)
           (result (apply original arguments)))
      (unless (eq emacsvox-xref--visit-status 'failed)
        (pcase command
          ('xref-show-location-at-point
           (when (window-live-p result)
             (with-selected-window result
               (emacsvox-speak--present-source-line 'xref t))))
          ((or 'xref-find-definitions-other-frame 'xref-find-definitions-other-window)
           (emacsvox-xref--read-destination 'select-object))
          ((or 'xref-next-line 'xref-prev-line 'xref-next-line-no-show
               'xref-prev-line-no-show 'xref-next-group 'xref-prev-group)
           (when (and (/= start (point)) (xref--item-at-point))
             (emacsvox-xref--read-destination 'large-movement)))
          ('xref-find-references (emacsvox-xref--read-destination 'task-done))
          (_ (emacsvox-xref--read-destination 'large-movement))))
      result)))

(dolist (command '(xref-next-line xref-prev-line xref-show-location-at-point
                   xref-next-line-no-show xref-prev-line-no-show xref-next-group xref-prev-group
                   xref-goto-xref xref-quit-and-goto-xref xref-find-definitions xref-find-apropos
                   xref-find-references xref-find-definitions-other-frame
                   xref-find-definitions-other-window))
  (advice-add command :around (apply-partially #'emacsvox-xref--visit command)
              '((name . emacsvox))))

(provide 'emacsvox-xref)

;;; emacsvox-xref.el ends here
