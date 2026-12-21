;;; emacsvox-annotate.el --- Annotations  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop annotate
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
;; ANNOTATE == annotate.el from melpa
;; Speech-enable creation and navigation of annotations.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'annotate "annotate" 'noerror)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function annotate-annotation-at "annotate")
(declare-function annotate-annotation-get-chain-position "annotate")
(declare-function annotate-chain-last "annotate")
(declare-function annotate-tail-overlay-hide-text-p "annotate")
(declare-function annotate-annotation-get-annotation-text "annotate")

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (annotate-annotation voice-animate)
   (annotate-annotation-secondary voice-monotone)
   (annotate-highlight voice-smoothen)
   (annotate-highlight-secondary voice-lighten)
   (annotate-prefix voice-bolden)))

;;;  Interactive Commands:

(defun emacsvox--advice-annotate-annotate-around (original &rest args)
  "Confirm a new annotation only when ORIGINAL with ARGS creates one.
The command can also edit, remove or leave an existing note alone."
  (if (not (ems-interactive-p 'annotate-annotate))
      (apply original args)
    (let* ((region (use-region-p))
           ;; On an empty line Annotate can choose the following line.
           (start (if region (region-beginning) (pos-bol)))
           (end (if region (region-end) (pos-eol 2)))
           (before (overlays-in start end)))
      (prog1 (apply original args)
        (when (cl-some (lambda (ov) (and (overlay-get ov 'annotation)
                                         (not (memq ov before))))
                       (overlays-in start end))
          (tts-notify "Added annotation"))))))

(defun emacsvox-annotate--visible-note (note)
  "Return the displayed text of NOTE when its chain is complete.
Other overlays can carry an `annotation' property too."
  (when-let* (((annotate-annotation-get-chain-position note))
              (tail (annotate-chain-last note))
              ((not (annotate-tail-overlay-hide-text-p tail))))
    (annotate-annotation-get-annotation-text note)))

(defun emacsvox-annotate--move (target original args)
  "Read the line and annotation reached by TARGET in a single utterance.
Preserve ORIGINAL's own boundary message and return value with ARGS."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((before (point)))
      (prog1 (apply original args)
        (when-let* (((/= before (point)))
                    (note (annotate-annotation-at)))
          (emacsvox-aural-call-with-submission
           #'emacsvox-speak--present-physical-line
           :module 'annotate :occasion 'navigation
           :delivery-policy 'replaceable :interruption-policy 'lane
           :arguments
           (list nil (list (emacsvox-aural-compatibility-icon 'large-movement))
                 nil (emacsvox-annotate--visible-note note))))))))

(defun emacsvox--advice-annotate-goto-next-annotation-around (original &rest args)
  "Read a new annotation after a forward step."
  (emacsvox-annotate--move 'annotate-goto-next-annotation original args))

(defun emacsvox--advice-annotate-goto-previous-annotation-around (original &rest args)
  "Read a new annotation after a backward step."
  (emacsvox-annotate--move 'annotate-goto-previous-annotation original args))

(defconst emacsvox-annotate--advice-targets
  '(annotate-annotate
    annotate-goto-next-annotation
    annotate-goto-previous-annotation)
  "Current Annotate targets that receive native advice.")

(defun emacsvox-annotate--install-advice ()
  "Install advice after the optional Annotate package loads."
  (dolist (target emacsvox-annotate--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox)))))))

(with-eval-after-load 'annotate
  (emacsvox-annotate--install-advice))

(provide 'emacsvox-annotate)

;;; emacsvox-annotate.el ends here
