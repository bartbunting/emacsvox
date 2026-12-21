;;; emacsvox-hideshow.el --- speech-enable hideshow -*- lexical-binding: t; -*-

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

;; speech-enable hideshow.el
;;; Code:

;;; Dependencies and declarations:

(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'hideshow)

;;;  speech enable interactive commands 

(defvar emacsvox--message-presenter)
(defvar emacsvox--quiet-progress-text nil)
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status")

(defun emacsvox-hideshow--ranges ()
  "Return the ranges folded by Hideshow within the accessible buffer.
Merge nested folds so that replacing an overlay or folding text within
a closed block does not count as a change."
  (let (ranges merged)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (and (overlay-get ov 'hs) (invisible-p (overlay-get ov 'invisible)))
        (push (cons (max (point-min) (overlay-start ov))
                    (min (point-max) (overlay-end ov)))
              ranges)))
    (dolist (range (sort ranges :key #'car :lessp #'<))
      (when (< (car range) (cdr range))
        (if (and merged (<= (car range) (cdar merged)))
            (setcdr (car merged) (max (cdar merged) (cdr range)))
          (push range merged))))
    merged))

(defun emacsvox-hideshow--apply (target original args)
  "Run ORIGINAL with ARGS, leaving TARGET's progress messages on screen."
  (let* ((outer emacsvox--message-presenter)
         (emacsvox--message-presenter
          (lambda (arguments result)
            (or (and (stringp result)
                     (string-match-p
                      "\\`\\(?:Showing all\\|Hiding\\(?: all\\)?\\) blocks *\\.\\.\\."
                      result))
                (and outer (funcall outer arguments result)))))
         (emacsvox--quiet-progress-text
          (if (eq target 'hs-hide-all)
              "Hiding all blocks..."
            emacsvox--quiet-progress-text)))
    (apply original args)))

(defun emacsvox-hideshow--change (target text original args)
  "Announce TEXT for an interactive change by TARGET after ORIGINAL takes ARGS."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((before (emacsvox-hideshow--ranges)))
      (prog1 (emacsvox-hideshow--apply target original args)
        (let ((after (emacsvox-hideshow--ranges)))
          (unless (equal before after)
            (let ((show (if (eq target 'hs-toggle-hiding)
                            (< (cl-loop for (beg . end) in after sum (- end beg))
                               (cl-loop for (beg . end) in before sum (- end beg)))
                          (memq target '(hs-show-block hs-show-all)))))
              (emacsvox-speak--echo-result
               'hideshow (or text (if show "Exposed block" "Hid block"))
               nil 'state-change (if show 'open-object 'close-object)))))))))

(defun emacsvox--advice-hs-hide-all-around (original &rest args)
  "Report a change in visibility when running `hs-hide-all'."
  (emacsvox-hideshow--change
   'hs-hide-all "Hid all blocks." original args))

(advice-add 'hs-hide-all :around
            #'emacsvox--advice-hs-hide-all-around)

(defun emacsvox--advice-hs-show-all-around (original &rest args)
  "Report a change in visibility when running `hs-show-all'."
  (emacsvox-hideshow--change
   'hs-show-all "Exposed all blocks." original args))

(advice-add 'hs-show-all :around
            #'emacsvox--advice-hs-show-all-around)

(defun emacsvox--advice-hs-hide-block-around (original &rest args)
  "Report a change in visibility when running `hs-hide-block'."
  (emacsvox-hideshow--change
   'hs-hide-block "Hid current block." original args))

(advice-add 'hs-hide-block :around
            #'emacsvox--advice-hs-hide-block-around)

(defun emacsvox--advice-hs-show-block-around (original &rest args)
  "Report a change in visibility when running `hs-show-block'."
  (emacsvox-hideshow--change
   'hs-show-block "Exposed current block." original args))

(advice-add 'hs-show-block :around
            #'emacsvox--advice-hs-show-block-around)

(defun emacsvox--advice-hs-hide-level-around (original &rest args)
  "Report a change in visibility when running `hs-hide-level'."
  (emacsvox-hideshow--change
   'hs-hide-level "Hid all blocks below specified level." original args))

(advice-add 'hs-hide-level :around
            #'emacsvox--advice-hs-hide-level-around)

(defun emacsvox--advice-hs-toggle-hiding-around (original &rest args)
  "Report a change in visibility when running `hs-toggle-hiding'."
  (emacsvox-hideshow--change
   'hs-toggle-hiding nil original args))

(advice-add 'hs-toggle-hiding :around
            #'emacsvox--advice-hs-toggle-hiding-around)

(defun emacsvox--advice-hs-hide-initial-comment-block-around (original &rest args)
  "Report a change in visibility when running `hs-hide-initial-comment-block'."
  (emacsvox-hideshow--change
   'hs-hide-initial-comment-block "Hid initial comment block." original args))

(advice-add 'hs-hide-initial-comment-block :around
            #'emacsvox--advice-hs-hide-initial-comment-block-around)

(provide 'emacsvox-hideshow)

;;; emacsvox-hideshow.el ends here
