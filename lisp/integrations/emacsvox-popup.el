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
(require 'emacsvox-advice-search)
(require 'popup "popup" 'no-error)
(defvar popup-menu-keymap)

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

(declare-function popup-cursor "ext:popup" (popup))
(declare-function popup-list "ext:popup" (popup))
(declare-function popup-pattern "ext:popup" (popup))
(declare-function popup-parent "ext:popup" (popup))
(defvar emacsvox-last-message)
(defvar emacsvox-read-char-prompt-cache)

(defvar emacsvox-popup--moving-silently nil
  "Non-nil during initial positioning and the steps of a page turn.")
(defvar emacsvox-popup--keymap nil
  "Keymap whose prompt has already been announced with the menu.")
(defvar emacsvox-popup--menu nil
  "Menu that owns the current filtering session.")
(defvar emacsvox-popup--options nil
  "Options passed to the current Popup event loop.")
(defvar emacsvox-popup--filter-command nil
  "Binding of the key that changed the filter in the current menu.")

(defun emacsvox-popup--present (popup icon &optional prompt matches)
  "Read PROMPT and the selected item in POPUP together with ICON.
During a search, include the number of MATCHES for the current pattern."
  (let* ((item (popup-selected-item popup))
         (pattern (popup-pattern popup))
         (empty (and pattern (null (popup-list popup))))
         (label (and item
                     (emacsvox-search--mark-result
                      (popup-x-to-string item) (emacsvox-search--query-mask pattern))))
         (count (when matches
                  (if (= matches 1) "1 match" (format "%d matches" matches))))
         (text (if empty "No match"
                 (string-join (delq nil (list prompt label count)) " "))))
    (when empty (setq icon nil))
    (if (string-empty-p text)
        (when icon (emacsvox-icon icon))
      (emacsvox-aural-submit
       text :module 'popup :occasion 'navigation
       ;; The menu reads several keys inside one command.  Deliver the
       ;; choice before it waits and before the final close sound.
       :delivery-policy 'ordered
       :interruption-policy (if tts-stop-immediately 'lane 'none)
       :facts (cond (item (list :role 'candidate :states '(selected)
                                :completion-index (popup-cursor popup)))
                    (empty '(:role candidate :completion-index -1
                             :events (operation-failed))))
       :compatibility-actions (when icon (list (emacsvox-aural-compatibility-icon icon)))))))

(defun emacsvox-popup-speak-item (popup)
  "Speak the current item in POPUP."
  (emacsvox-popup--present popup nil))

(defun emacsvox-popup--prepare (original &rest args)
  "Let ORIGINAL position the initial selection from ARGS without reading each step."
  (let ((emacsvox-popup--moving-silently t))
    (apply original args)))

(defun emacsvox--advice-popup-menu-event-loop-around
    (orig-fun menu &rest args)
  "Read MENU on entry to ORIG-FUN and leave its result intact."
  (let ((emacsvox-popup--moving-silently nil)
        (emacsvox-popup--keymap (car args))
        (emacsvox-popup--menu menu)
        (emacsvox-popup--options (cddr args))
        emacsvox-popup--filter-command)
    (emacsvox-popup--present menu 'open-object (plist-get emacsvox-popup--options :prompt))
    (unwind-protect
        (apply orig-fun menu args)
      (emacsvox-icon 'close-object))))

(defun emacsvox-popup--read-key (original keymap &rest args)
  "Leave the visible prompt to ORIGINAL with KEYMAP and ARGS.
Popup restores the echo area after reading an unprompted key.
Neither that restoration nor the generic key prompt is a new choice."
  (let ((search (and keymap
                     (eq keymap (plist-get emacsvox-popup--options :isearch-keymap)))))
    (if (not (or search (and keymap (eq keymap emacsvox-popup--keymap))))
        (apply original keymap args)
      (let* ((emacsvox-speak-messages nil)
             emacsvox-last-message emacsvox-read-char-prompt-cache
             (key (apply original keymap args)))
        (setq emacsvox-popup--filter-command (and search key (lookup-key keymap key)))
        key))))

(defun emacsvox-popup--filtered (popup _filter pattern &rest _)
  "Read the choice in POPUP after it redraws for PATTERN."
  (when (eq popup emacsvox-popup--menu)
    (pcase emacsvox-popup--filter-command
      ;; Left exits a submenu but leaves a top-level menu open.
      ('popup-isearch-close
       (unless (popup-parent popup) (emacsvox-popup--present popup 'select-object)))
      ('popup-isearch-cancel
       ;; In a menu opened in search mode, cancelling quits the menu.
       (unless (plist-get emacsvox-popup--options :isearch)
         (emacsvox-popup--present popup 'select-object)))
      (_ (emacsvox-popup--present popup nil (unless (equal pattern "") pattern)
                                  (length (popup-list popup)))))))

(defun emacsvox-popup--step (popup &rest _)
  "Read the highlighted choice after a single step in POPUP."
  (unless emacsvox-popup--moving-silently
    (emacsvox-popup--present popup 'select-object)))

(defun emacsvox-popup--page (original popup &rest args)
  "Read the final choice after ORIGINAL turns a page in POPUP with ARGS."
  (prog1 (let ((emacsvox-popup--moving-silently t))
           (apply original popup args))
    (emacsvox-popup--present popup 'scroll)))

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
  '((popup-menu* :around emacsvox-popup--prepare)
    (popup-menu-event-loop :around emacsvox--advice-popup-menu-event-loop-around)
    (popup-menu-read-key-sequence :around emacsvox-popup--read-key)
    (popup-isearch-update :after emacsvox-popup--filtered)
    (popup-next :after emacsvox-popup--step)
    (popup-previous :after emacsvox-popup--step)
    (popup-page-next :around emacsvox-popup--page)
    (popup-page-previous :around emacsvox-popup--page)
    (popup-menu-show-help :around emacsvox-popup--show-help)
    (popup-item-show-help-1 :filter-return emacsvox-popup--help-ready))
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
