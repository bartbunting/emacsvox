;;; emacsvox-input-protection.el --- Preserve privacy across input copies  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, input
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

;; Editing, messages and completion can all copy text into a new view.
;; Keep the protection on the copy even when its source overlay disappears.
;; Loading these helpers does not register advice or start a speaker.

;;; Code:

(require 'cl-lib)
(require 'emacsvox-aural-source)

(defun emacsvox--overlay-nonsticky (start end properties &optional object)
  "Keep mirrored PROPERTIES on START through END out of following text.
Protect every character since the overlay may shrink before insertion.
Preserve other stickiness choices in OBJECT."
  (while (< start end)
    (let ((next (next-single-property-change start 'rear-nonsticky object end))
          (nonsticky (get-text-property start 'rear-nonsticky object)))
      (unless (eq nonsticky t)
        (let ((missing (cl-set-difference properties nonsticky)))
          (when missing
            (put-text-property start next 'rear-nonsticky
                               (append missing nonsticky) object))))
      (setq start next))))

(defun emacsvox--protect-yanked-range (start end kind &optional incoming)
  "Retain missing speech protection KIND from START through END.
For INCOMING private text, the destination's temporary overlay cannot
substitute for the source mask.  Only a mark on the text survives undo."
  (with-silent-modifications
    (while (< start end)
      (let ((next (next-char-property-change start end)))
        (unless (if incoming
                    (or (get-text-property start 'emacsvox-aural--password-source)
                        (get-text-property start 'secret))
                  (or (emacsvox-aural--password-at-p start)
                      (get-char-property start 'secret)))
          (put-text-property start next 'emacsvox-aural--password-source kind)
          (emacsvox--overlay-nonsticky start next '(emacsvox-aural--password-source)))
        (setq start next)))))

(defun emacsvox--restore-inserted-masks (start mask)
  "Apply protected ranges in MASK to matching text inserted at START."
  (let ((offset 0) (limit (length mask)) from)
    (while (setq from (text-property-not-all
                       offset limit 'emacsvox-aural--masked-password nil mask))
      (setq offset (next-single-property-change
                    from 'emacsvox-aural--masked-password mask limit))
      (emacsvox--protect-yanked-range
       (+ start from) (+ start offset)
       (let ((kind (get-text-property from 'emacsvox-aural--masked-password mask)))
         (if (eq kind 'concealed) t kind))
       t))))

(defun emacsvox--mask-source-folds (text)
  "Mark protected and folded runs when describing TEXT in its original view."
  (let* ((mask (emacsvox-aural--mask-passwords text))
         (size (length mask)))
    (when (or (text-property-not-all 0 size 'invisible nil mask)
              (text-property-not-all 0 size emacsvox-aural-source-invisible-property nil mask))
      ;; Masking can return TEXT itself.  Keep the source safe for explicit review.
      (setq mask (copy-sequence mask))
      (let ((start 0))
        (while (< start size)
          (let ((end (next-property-change start mask size)))
            (when (emacsvox-aural--string-invisible-p mask start)
              (put-text-property start end 'emacsvox-aural--masked-password 'hidden mask))
            (setq start end)))))
    mask))

(provide 'emacsvox-input-protection)

;;; emacsvox-input-protection.el ends here
