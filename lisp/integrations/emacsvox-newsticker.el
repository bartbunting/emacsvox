;;; emacsvox-newsticker.el --- newsticker  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, newsticker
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

;; Newsticker provides a continuously updating newsticker using
;; RSS
;; Provides functionality similar to amphetadesk --but in pure elisp

;;  required modules

;;; Code:
(require 'emacsvox-preamble)
(require 'newsticker)

;;;  define personalities 
(voice-setup-add-map
 '(
   (newsticker-new-item-face voice-brighten)
   (newsticker-old-item-face voice-monotone-extra)
   (newsticker-feed-face voice-animate)
   ))

;;;  advice functions

(defmacro emacsvox-newsticker--define-silent-advice (targets)
  "Define once-only message-silencing advice for TARGETS."
  (declare (indent 1) (debug (sexp)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-around" target))))
            `(progn
               (defun ,function (orig-fun &rest args)
                 "Run one Newsticker operation without automatic speech."
                 (let ((emacsvox-speak-messages nil))
                   (apply orig-fun args)))
               (advice-add ',target :around #',function))))
        targets)))

(emacsvox-newsticker--define-silent-advice
    (newsticker--cache-remove
     newsticker--get-news-by-url-callback
     newsticker-get-news
     newsticker--cache-save))

;;;  advice interactive commands

(defun emacsvox-newsticker-summarize-item ()
  "Summarize current item."
  (emacsvox-speak-line))

(defun emacsvox-newsticker--check-buffer (&rest _)
  "Keep a refresh from erasing unrelated text or disabling its undo."
  (when-let* ((buffer (get-buffer "*newsticker*")))
    (with-current-buffer buffer
      (when (or buffer-file-name (buffer-base-buffer)
                (not (derived-mode-p 'newsticker-mode)))
        (user-error "Newsticker buffer in use")))))

(advice-add 'newsticker-buffer-update :before #'emacsvox-newsticker--check-buffer)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-newsticker--navigate (target original args)
  "Speak once after TARGET runs ORIGINAL with ARGS, including wrapped steps."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((start (point)))
      (prog1 (apply original args)
        (cond
         ((or (/= (point) start)
              (not (memq target '(newsticker-previous-feed newsticker-next-feed))))
          (emacsvox-aural-call-with-submission
           #'emacsvox-speak--present-physical-line
           :module 'newsticker :occasion 'navigation
           :delivery-policy 'replaceable :interruption-policy 'lane
           :arguments (list nil (list (emacsvox-aural-compatibility-icon 'large-movement)))))
         (t
          (emacsvox-aural-submit
           (cond ((not (save-restriction
                         (widen)
                         (text-property-any (point-min) (point-max) 'nt-type 'feed)))
                  "No feeds")
                 ((eq target 'newsticker-next-feed) "Last feed")
                 (t "First feed"))
           :module 'newsticker :occasion 'navigation :facts '(:events (operation-failed)))))))))

(defmacro emacsvox-newsticker--define-navigation-advice (targets)
  "Define native advice for Newsticker navigation TARGETS."
  (declare (indent 1) (debug (sexp)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function (intern (format "emacsvox--advice-%s-around" target))))
            `(progn
               (defun ,function (original &rest args)
                 "Speak the result of navigating with ORIGINAL and ARGS."
                 (emacsvox-newsticker--navigate ',target original args))
               (advice-add ',target :around #',function))))
        targets)))

(emacsvox-newsticker--define-navigation-advice
    (newsticker-next-item
     newsticker-previous-item
     newsticker-next-new-item
     newsticker-previous-new-item
     newsticker-previous-feed
     newsticker-next-feed))

(provide 'emacsvox-newsticker)

;;; emacsvox-newsticker.el ends here
