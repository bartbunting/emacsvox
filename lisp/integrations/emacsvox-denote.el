;;; emacsvox-denote.el --- Speech-enable DENOTE  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Robert Melton
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop denote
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
;; DENOTE == Protesilaos Stavrou's note-taking package.
;; Speech-enable denote for creating, linking, and managing notes
;; using a strict file-naming scheme with org/markdown/text.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-speak--destination-text "emacsvox-speak-status")
(declare-function denote-retrieve-filename-keywords "ext:denote" (file))
(require 'denote nil 'noerror)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (denote-faces-link voice-bolden)
   (denote-faces-subdirectory voice-smoothen)
   (denote-faces-date voice-animate)
   (denote-faces-keywords voice-lighten)
   (denote-faces-signature voice-monotone)
   (denote-faces-title voice-brighten)
   (denote-faces-delimiter voice-smoothen)
   (denote-faces-extension voice-monotone)))

;;;  Interactive Commands:

(defun emacsvox-denote--present (cue text)
  "Give CUE and TEXT together after a Denote command."
  (emacsvox-aural-submit
   text :module 'denote :occasion 'state-change
   :compatibility-actions (list (emacsvox-aural-compatibility-icon cue))
   :delivery-policy 'replaceable :replacement-key 'speaker
   :interruption-policy 'lane))

(defun emacsvox--advice-denote-after (&rest _)
  "Name the created note."
  (when (ems-interactive-p 'denote)
    (emacsvox-denote--present
     'open-object (concat "Created note " (emacsvox-aural--spoken-buffer-name)))))

(defun emacsvox--advice-denote-open-or-create-after (&rest _)
  "Read the new or existing note with its header."
  (when (ems-interactive-p 'denote-open-or-create)
    (emacsvox-denote--present
     'open-object (concat "Note " (emacsvox-speak--destination-text)))))

(defvar emacsvox-denote--rename-observer nil
  "Function receiving the old and new filenames during a Denote rename.")

(defun emacsvox--advice-denote-rename-file-and-buffer-after (old new)
  "Record the accepted rename from OLD to NEW for the enclosing command."
  (when emacsvox-denote--rename-observer
    (funcall emacsvox-denote--rename-observer old new)))

(defun emacsvox--advice-denote-rename-around (rename &rest args)
  "Announce the result of the outermost rename command after it completes."
  ;; The keyword editor calls `denote-rename-file' interactively.  Both can
  ;; return the proposed filename even when the user declines the rename.
  (if emacsvox-denote--rename-observer
      (apply rename args)
    (let* ((keywords (ems-interactive-p 'denote-rename-file-keywords))
           (label
            (cond (keywords "Keywords updated")
                  ((ems-interactive-p 'denote-rename-file-using-front-matter)
                   "Renamed from front matter")
                  ((ems-interactive-p 'denote-rename-file) "Renamed")))
           (component (if keywords #'denote-retrieve-filename-keywords #'expand-file-name))
           changed
           (emacsvox-denote--rename-observer
            (lambda (old new)
              (setq changed (not (equal (funcall component old) (funcall component new)))))))
      (prog1 (apply rename args)
        (when (and label changed)
          (emacsvox-denote--present 'task-done label))))))

(defun emacsvox--advice-denote-link-after (&rest _)
  "Confirm the interactive insertion of a link."
  (when (ems-interactive-p 'denote-link)
    (emacsvox-denote--present 'complete "Linked")))

(defun emacsvox--advice-denote-link-or-create-after (&rest _)
  "Confirm the interactive link to a new or existing note."
  (when (ems-interactive-p 'denote-link-or-create)
    (emacsvox-denote--present 'complete "Linked")))

(defun emacsvox--advice-denote-backlinks-around (original &rest args)
  "Confirm the window ORIGINAL displays for backlinks with ARGS."
  (let* ((announce (ems-interactive-p 'denote-backlinks))
         (result (apply original args)))
    (when (and announce (window-live-p result))
      (emacsvox-denote--present 'open-object "Backlinks"))
    result))

(defun emacsvox--advice-denote-dired-around (original &rest args)
  "Confirm a Denote listing when ORIGINAL with ARGS opens Dired."
  (let* ((announce (ems-interactive-p 'denote-dired))
         (result (apply original args)))
    ;; With no matches Denote returns its message, even from Dired.
    (when (and announce (not (stringp result)) (derived-mode-p 'dired-mode))
      (emacsvox-speak--destination 'open-object 'all))
    result))

(defconst emacsvox-denote--advice
  '((denote :after emacsvox--advice-denote-after)
    (denote-open-or-create :after
     emacsvox--advice-denote-open-or-create-after)
    (denote-rename-file :around emacsvox--advice-denote-rename-around)
    (denote-rename-file-keywords :around emacsvox--advice-denote-rename-around)
    (denote-rename-file-and-buffer :after
     emacsvox--advice-denote-rename-file-and-buffer-after)
    (denote-rename-file-using-front-matter :around
     emacsvox--advice-denote-rename-around)
    (denote-link :after emacsvox--advice-denote-link-after)
    (denote-link-or-create :after
     emacsvox--advice-denote-link-or-create-after)
    (denote-backlinks :around emacsvox--advice-denote-backlinks-around)
    (denote-dired :around emacsvox--advice-denote-dired-around))
  "Current Denote targets and their native advice functions.")

(defun emacsvox-denote--install-advice ()
  "Install native advice for loaded Denote commands."
  (dolist (entry emacsvox-denote--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox-denote)))))))

(with-eval-after-load 'denote
  (emacsvox-denote--install-advice))

(emacsvox-denote--install-advice)

(provide 'emacsvox-denote)

;;; emacsvox-denote.el ends here
