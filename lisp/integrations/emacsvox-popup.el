;;; emacsvox-popup.el --- Speech-enable POPUP  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop popup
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
;; POPUP ==  popup.el from MELPA

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'popup "popup" 'no-error)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (popup-face voice-bolden)
   (popup-isearch-match voice-animate)
   (popup-menu-face voice-monotone-extra)
   (popup-menu-mouse-face voice-monotone-extra)
   (popup-menu-selection-face voice-lighten)
   (popup-menu-summary-face voice-smoothen)
   (popup-summary-face voice-smoothen)
   (popup-tip-face voice-lighten)))

;;;  Interactive Commands:

(declare-function popup-selected-item "ext:popup" (popup))
(declare-function popup-x-to-string "ext:popup" (x))

(defun emacsvox-popup-speak-item (popup)
  "Speak the current item in POPUP."
  (if-let* ((item (popup-selected-item popup)))
      (message "%s" (popup-x-to-string item))
    (message nil)))

(defun emacsvox--advice-popup-menu-event-loop-around
    (orig-fun menu &rest args)
  "Speak MENU around ORIG-FUN while preserving its return value."
  (emacsvox-icon 'open-object)
  (emacsvox-popup-speak-item menu)
  (unwind-protect
      (apply orig-fun menu args)
    (emacsvox-icon 'close-object)))

(defun emacsvox--advice-popup-menu-read-key-sequence-before
    (_keymap &optional prompt _timeout)
  "Speak our prompt."
  (when (sit-for 2) (tts-speak (or prompt "Menu:"))))

(defun emacsvox-popup--register-movement-group (targets icon)
  "Define native after advice for TARGETS using ICON."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (popup &rest _)
          ,(format "Speak the Popup item selected by `%s'." target)
          (emacsvox-icon ',icon)
          (emacsvox-popup-speak-item popup))))))

(defconst emacsvox-popup--selection-targets
  '(popup-next popup-previous)
  "Popup commands that select an adjacent item.")

(defconst emacsvox-popup--page-targets
  '(popup-page-next popup-page-previous)
  "Popup commands that select another page.")

(emacsvox-popup--register-movement-group
 emacsvox-popup--selection-targets 'select-object)
(emacsvox-popup--register-movement-group
 emacsvox-popup--page-targets 'scroll)

(declare-function popup-cursor "ext:popup" (popup))
(declare-function popup-list "ext:popup" (popup))
(defvar emacsvox-popup--help-request nil
  "Function to run after Popup opens Help, before its first key.")

(defun emacsvox-popup--help-ready (displayed)
  "Read explicit menu Help when DISPLAYED, before Popup waits for input."
  (when (and displayed emacsvox-popup--help-request)
    (funcall emacsvox-popup--help-request))
  displayed)

(defun emacsvox-popup--show-help (original menu &rest args)
  "Read the documentation ORIGINAL shows for MENU with ARGS.
The provider can compute a different answer on each call.  Observe
the buffer Popup displays and leave its window rules in place."
  (let* ((item (cadr args))
         (index (if item (cl-position item (popup-list menu)) (popup-cursor menu)))
         (reader (symbol-function 'emacsvox--read-key-prompt))
         doc shown
         (display-buffer-alist
          (cons (list (lambda (name _action) (setq doc (get-buffer name)) nil))
                display-buffer-alist))
         (emacsvox-popup--help-request
          (lambda ()
            (when (and (buffer-live-p doc) (get-buffer-window doc t))
              (setq shown t)
              ;; The temporary Help buffer has no local voice settings.
              ;; Read its text with the menu's voices.
              (emacsvox-aural-submit
               (with-current-buffer doc
                 (emacsvox-aural-source-substring (point-min) (point-max)))
               :module 'popup :occasion 'inspection
               :facts (when index (list :completion-index index))
               :compatibility-actions (list (emacsvox-aural-compatibility-icon 'help)))))))
    ;; Help reads unprompted keys in a loop.  A generic key prompt
    ;; would immediately interrupt the document.
    (cl-letf (((symbol-function 'emacsvox--read-key-prompt)
               (lambda (prompt)
                 (unless (and shown (null prompt)) (funcall reader prompt)))))
      (prog1 (apply original menu args)
        (unless shown
          (emacsvox-icon 'help)
          (tts-speak "helpless"))))))

(defconst emacsvox-popup--advice
  (append
   '((popup-menu-event-loop :around
      emacsvox--advice-popup-menu-event-loop-around)
     (popup-menu-read-key-sequence :before
      emacsvox--advice-popup-menu-read-key-sequence-before)
     (popup-menu-show-help :around emacsvox-popup--show-help)
     (popup-item-show-help-1 :filter-return emacsvox-popup--help-ready))
   (mapcar
    (lambda (target)
      (list target :after
            (intern (format "emacsvox--advice-%s-after" target))))
    (append emacsvox-popup--selection-targets
            emacsvox-popup--page-targets)))
  "Current Popup targets and their native advice functions.")

(defun emacsvox-popup--install-advice ()
  "Install native advice after Popup loads."
  (dolist (entry emacsvox-popup--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'popup
  (emacsvox-popup--install-advice))

;;;  Augment popup keymap:

(eval-after-load
    "popup"
  `(define-key popup-menu-keymap   emacsvox-prefix 'emacsvox-keymap))

(provide 'emacsvox-popup)

;;; emacsvox-popup.el ends here
