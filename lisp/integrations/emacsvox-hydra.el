;;; emacsvox-hydra.el --- Speech-Enable hydra  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop hydra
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
;; Speech-enable package hydra.  Convenience hydras live in
;; `emacsvox-muggles.el'.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'hydra "hydra" 'no-error)

(defvar hydra-head-format)
(defvar hydra-hint-display-type)
(defvar hydra-is-helpful)
(defvar lv-wnd)
(defvar lv-use-padding)
(declare-function lv--pad-to-center "ext:lv" (str width))
(declare-function emacsvox--protect-source-copy "emacsvox-advice-completion" (text beg end))
(declare-function emacsvox-speak--buffer "emacsvox-speak" (arg &optional icon))

;;;  Map Hydra Colors To Voices:

(voice-setup-add-map
 '(
   (hydra-face-red voice-bolden)
   (hydra-face-blue voice-lighten)
   (hydra-face-amaranth voice-animate)
   (hydra-face-pink voice-bolden-medium)
   (hydra-face-teal voice-lighten-medium)))

;;;  Toggle Talkative:
(defun emacsvox-hydra-toggle-talkative ()
  "Toggle hydra-is-helpful"
  (interactive)
  
  (setq hydra-is-helpful (not hydra-is-helpful))
  (emacsvox-icon (if hydra-is-helpful 'on 'off)))

;;;  Emacsvox Helpers:
(defun emacsvox-hydra-body-pre (&optional name)
  "Provide auditory icon"
  (when name (tts-speak name))
  (emacsvox-icon 'open-object))
(defun emacsvox-hydra-pre ()
  "Provide auditory icon"
  (emacsvox-icon 'progress))
(defun emacsvox-hydra-post ()
  "Provide auditory icon. "
  (tts-stop 'all)
  (when emacsvox-use-icons
    (emacsvox-icon 'close-object)))

;;;  Setup Help And Hint 

;; We use plain messages:

(when (featurep 'emacsvox)
  (setq
   hydra-head-format "%s "
   hydra-hint-display-type nil
   hydra-hint-display-type #'message))
(defun emacsvox-hydra-self-help (name)
  "Speak hint for specified Hydra."
  (message (eval (symbol-value (intern (format "%s/hint" name))))))

(autoload 'ems-canonicalize-key-description "emacsvox-advice-help")
(declare-function hydra-fontify-head "hydra")

(defun emacsvox-hydra--action (head descriptions)
  "Name the action of HEAD using DESCRIPTIONS or the menu's own label.
For a named command with no label, read its name as words."
  (let ((key (car head)) (command (nth 1 head)) (label (nth 2 head)))
    (or (cdr (assoc key descriptions))
        (and (equal key "?") "help")
        (and (eq command 'emacsvox-hydra-toggle-talkative) "toggle hints")
        (and (stringp label) (not (string-blank-p label)) label)
        (when (and command (symbolp command))
          (let* ((case-fold-search nil)
                 (words (replace-regexp-in-string
                         (rx string-start (or "emacsvox-view-" "emacsvox-" "View-" "sp-" "hs-"))
                         "" (symbol-name command))))
            (mapconcat (lambda (word)
                         (pcase word
                           ("char" "character") ("sexp" "expression")
                           ("defun" "definition") ("regexp" "regular expression")
                           (_ word)))
                       (split-string words "-") " "))))))

(defun emacsvox-hydra--binding-help (name &optional descriptions)
  "Read the keys and actions of menu NAME on each explicit request.
Use the menu's own bindings and key faces even when the visual
hint is abbreviated or message speech is off.  DESCRIPTIONS maps
keys to spoken labels for actions such as anonymous functions."
  (let* ((heads (symbol-value (intern (concat name "/heads"))))
         (params (symbol-value (intern (concat name "/params"))))
         (text (mapconcat
                (lambda (head)
                  (let ((key (copy-sequence (ems-canonicalize-key-description (car head))))
                        (label (hydra-fontify-head head params)))
                    (when (> (length label) 0)
                      (set-text-properties 0 (length key) (text-properties-at 0 label) key))
                    (concat key " " (emacsvox-hydra--action head descriptions))))
                heads ". ")))
    (let ((emacsvox-speak-messages nil))
      (emacsvox-hydra-self-help name))
    (emacsvox-aural-submit
     (propertize text emacsvox-aural-object-property (list 'hydra-help name))
     :module 'hydra :occasion 'inspection
     :facts '(:role field :field-kind key-binding)
     :interruption-policy (if tts-stop-immediately 'lane 'none))))

;;; Automatic navigation hints

(defvar emacsvox-hydra--hint nil
  "How to speak the shortcut hint being displayed.")

(defun emacsvox-hydra--show-hint (original hint caller)
  "Display HINT with ORIGINAL after the action taken in CALLER.
Keep the action audible on a shared speaker.  An explicit Help
request already reads the entire menu."
  (if (not (memq caller '(emacsvox-muggles-view emacsvox-muggles-navigate
                          emacsvox-muggles-brightness emacsvox-muggles-hideshow
                          emacsvox-muggles-toggle-option emacsvox-muggles-undo-only/undo-redo)))
      (funcall original hint caller)
    (let* ((map (symbol-value (intern (format "%s/keymap" caller))))
           (review (eq real-this-command (lookup-key map "?")))
           (emacsvox-hydra--hint (if review 'silent 'ordered))
           (emacsvox-speak-messages (and (not review) emacsvox-speak-messages))
           (tts-stop-immediately
            (and tts-stop-immediately (not (eq tts-speaker-process (tts-notify-process))))))
      (funcall original hint caller))))

(with-eval-after-load 'hydra
  (advice-add 'hydra-show-hint :around #'emacsvox-hydra--show-hint '((name . emacsvox))))

;;; lv-message:

(defvar emacsvox-speak--passage-icon)

(voice-setup-add-map '((lv-separator inaudible)))

(defun emacsvox--advice-lv-message-around (original format-string &rest args)
  "Read the hint displayed by ORIGINAL for FORMAT-STRING and ARGS.
LV compares characters alone.  Restore protection on unchanged text
without replacing it and collapsing overlays."
  (let* ((buffer (and (window-live-p lv-wnd) (window-buffer lv-wnd)))
         (tick (and buffer (buffer-chars-modified-tick buffer))))
    (prog1 (apply original format-string args)
      (when (window-live-p lv-wnd)
        (with-current-buffer (window-buffer lv-wnd)
          (when (and (eq buffer (current-buffer)) (eq tick (buffer-chars-modified-tick)))
            (let ((text (apply #'format format-string args)))
              (emacsvox--protect-source-copy
               (if lv-use-padding (lv--pad-to-center text (window-width lv-wnd)) text)
               (point-min) (point-max))))
          (set-window-parameter lv-wnd 'emacsvox-hydra-hint emacsvox-hydra--hint)
          (pcase emacsvox-hydra--hint
            ('silent nil)
            ('ordered
             (let ((tts-stop-immediately nil) (emacsvox-speak--passage-icon 'help)
                   (emacsvox-aural-submission-delivery-policy 'ordered))
               (emacsvox-speak-region (point-min) (point-max))))
            (_ (emacsvox-speak--buffer nil 'help))))))))

(defun emacsvox--advice-lv-delete-window-around (original)
  "Stop the hint and cue a window that ORIGINAL actually closed."
  (let* ((window (and (window-live-p lv-wnd) lv-wnd))
         (hint (and window (window-parameter window 'emacsvox-hydra-hint))))
    (prog1 (funcall original)
      (when (and window (not (window-live-p window)))
        ;; Hydra recreates this window on each key.  The menu itself
        ;; owns the close cue when the visit ends.
        (tts-stop 'all)
        (unless hint (emacsvox-icon 'delete-object))))))

(defconst emacsvox-hydra--advice
  '((lv-message :around emacsvox--advice-lv-message-around)
    (lv-delete-window :around emacsvox--advice-lv-delete-window-around))
  "LV targets and their native advice functions.")

(defun emacsvox-hydra--install-advice ()
  "Install advice after Hydra's optional LV dependency loads."
  (dolist (entry emacsvox-hydra--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'lv
  (emacsvox-hydra--install-advice))

(provide 'emacsvox-hydra)

;;; emacsvox-hydra.el ends here
