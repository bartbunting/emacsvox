;;; emacsvox-which-key.el --- Speech-enable Which-Key -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, Which-Key, keybindings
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
;; Which-Key displays available keybindings in a popup after pressing
;; a prefix key. This module speech-enables Which-Key to provide auditory
;; feedback for available bindings, supporting navigation through pages
;; and speaking the current binding options.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'which-key nil 'noerror)

;;;  Silence byte-compiler about special variables:

(defvar which-key--buffer)
(defvar which-key--pages-obj)
(defvar which-key-init-buffer-hook)

;;;  Forward declarations:

(autoload 'ems-canonicalize-key-description "emacsvox-advice-help")
(declare-function which-key--pages-widths "which-key")
(declare-function which-key--popup-showing-p "which-key")
(declare-function which-key--current-key-string "which-key")

;;;  Map faces to voices:

(voice-setup-add-map
 '((which-key-key-face voice-bolden)
   (which-key-separator-face voice-smoothen)
   (which-key-note-face voice-annotate)
   (which-key-command-description-face voice-monotone)
   (which-key-local-map-description-face voice-brighten)
   (which-key-highlighted-command-face voice-animate)
   (which-key-group-description-face voice-bolden-medium)
   (which-key-special-key-face voice-lighten)
   (which-key-docstring-face voice-annotate)))

;;;  Bookkeeping variables:

(defvar emacsvox-which-key--page-cache nil
  "Cache of last which-key page content for speaking.")

(defvar emacsvox-which-key--auto-speak t
  "When non-nil, automatically speak which-key popups.")

;;;  Helper functions:

(defun emacsvox--advice-which-key--propertize-key-around (original key)
  "Keep the full name when ORIGINAL abbreviates a special KEY to one letter."
  (let* ((label (funcall original key))
         (index (and (stringp label) (< (length label) (length key))
                     (text-property-any 0 (length label) 'face 'which-key-special-key-face
                                        label))))
    (when (and index (equal key (emacsvox-aural--feedback-copy key)))
      (put-text-property
       index (1+ index) 'emacsvox-which-key--special
       (substring-no-properties key index (+ 1 index (- (length key) (length label))))
       label))
    label))

(advice-add 'which-key--propertize-key :around
            #'emacsvox--advice-which-key--propertize-key-around '((name . emacsvox)))

(defun emacsvox-which-key--key-name (key next)
  "Speak KEY as in Help.  NEXT is an abbreviated key after a modifier."
  (let ((case-fold-search nil))
    (cond
     ((and next (string-suffix-p "-" key))
      ;; The special key has its own voice.  Keep only the modifiers here.
      (string-remove-suffix (ems-canonicalize-key-description next)
                            (ems-canonicalize-key-description (concat key next))))
     (t
      ;; Which-Key removes angle brackets and can use arrows for Left and Right.
      (when (string-match (rx (or string-start "-" " ")
                              (group (or "backtab" "deletechar" "←" "→")) string-end)
                          key)
        (let ((name (pcase (match-string 1 key)
                      ("←" "<left>") ("→" "<right>")
                      (other (concat "<" other ">")))))
          (setq key (replace-match name t t key 1))))
      (ems-canonicalize-key-description key)))))

(defun emacsvox-which-key--spoken-page (page)
  "Expand only the key labels on PAGE, preserving their voices."
  (let* ((text (emacsvox-aural--replay-copy page))
         (limit (length text)) (start 0) parts)
    (while (< start limit)
      (let* ((end (next-property-change start text limit))
             (part (substring text start end))
             (special (get-text-property start 'emacsvox-which-key--special text)))
        (when (or special (eq 'which-key-key-face (get-text-property start 'face text)))
          (let ((next (and (< end limit)
                           (get-text-property end 'emacsvox-which-key--special text))))
            (setq part (apply #'propertize
                              (emacsvox-which-key--key-name (or special part) next)
                              (text-properties-at start text)))))
        (push part parts)
        (setq start end)))
    (apply #'concat (nreverse parts))))

(defun emacsvox-which-key--popup-text ()
  "Copy the visible bindings while the popup's visibility rules apply."
  (when (and which-key--pages-obj (buffer-live-p which-key--buffer)
             (not (eq which-key-popup-type 'minibuffer))
             (or (eq which-key-popup-type 'custom) (which-key--popup-showing-p)))
    (with-current-buffer which-key--buffer
      (emacsvox-which-key--spoken-page (buffer-string)))))

(defun emacsvox-which-key--displayed (text)
  "Remember displayed TEXT and speak it with the invoking buffer's voices."
  (when (and text (not (string-empty-p text)))
    (setq emacsvox-which-key--page-cache text)
    (when emacsvox-which-key--auto-speak
      (emacsvox-icon 'help)
      (tts-speak text))))

(defun emacsvox-which-key--page-info ()
  "Return current page info as string."
  (when (bound-and-true-p which-key--pages-obj)
    (let* ((pages which-key--pages-obj)
           (current (car (which-key--pages-page-nums pages)))
           (total (which-key--pages-num-pages pages)))
      (when (and current total (> total 1))
        (format "page %d of %d" current total)))))

;;;  Interactive command to speak cached content:

(defun emacsvox-which-key-speak ()
  "Speak the current or last which-key popup content."
  (interactive)
  (let ((current (emacsvox-which-key--popup-text)))
    (when current
      (setq emacsvox-which-key--page-cache current)
      (when-let* ((info (emacsvox-which-key--page-info)))
        (tts-speak info)))
    (if emacsvox-which-key--page-cache
        (tts-speak emacsvox-which-key--page-cache)
      (message "No which-key content available"))))

;;;  Advice interactive commands:

(defun emacsvox--advice-which-key--echo-around (original text)
  "Read echo-area bindings from TEXT, leaving other messages to ORIGINAL."
  (if (not (eq which-key-popup-type 'minibuffer))
      (funcall original text)
    ;; The minibuffer renderer never writes to the popup buffer.
    (prog1 (let ((emacsvox-speak-messages nil)) (funcall original text))
      (unless inhibit-message
        (emacsvox-which-key--displayed (emacsvox-which-key--spoken-page text))))))

(advice-add 'which-key--echo :around #'emacsvox--advice-which-key--echo-around
            '((name . emacsvox)))

(defun emacsvox--advice-which-key--show-page-after (&rest _)
  "Remember the bindings shown in the popup, even with automatic speech off."
  (emacsvox-which-key--displayed (emacsvox-which-key--popup-text)))

(advice-add
 'which-key--show-page :after
 #'emacsvox--advice-which-key--show-page-after
 '((name . emacsvox)))

(defun emacsvox--advice-which-key--hide-popup-after (&rest _)
  "Announce popup hidden."
  (when (ems-interactive-p 'which-key--hide-popup)
    (tts-stop 'all)
    (emacsvox-icon 'close-object)))

(advice-add
 'which-key--hide-popup :after
 #'emacsvox--advice-which-key--hide-popup-after
 '((name . emacsvox)))

(defun emacsvox--advice-which-key-abort-after (&rest _)
  "Speak abort feedback."
  (when (ems-interactive-p 'which-key-abort)
    (tts-stop 'all)
    (emacsvox-icon 'close-object)))

(advice-add
 'which-key-abort :after
 #'emacsvox--advice-which-key-abort-after
 '((name . emacsvox)))

(defun emacsvox--advice-which-key-undo-key-after (&rest _)
  "Speak undo feedback."
  (when (ems-interactive-p 'which-key-undo-key)
    (emacsvox-icon 'item)
    (tts-speak "undo")))

(advice-add
 'which-key-undo-key :after
 #'emacsvox--advice-which-key-undo-key-after
 '((name . emacsvox)))

(defun emacsvox--advice-which-key-show-standard-help-before (&rest _)
  "Announce showing help."
  (when (ems-interactive-p 'which-key-show-standard-help)
    (emacsvox-icon 'help)))

(advice-add
 'which-key-show-standard-help :before
 #'emacsvox--advice-which-key-show-standard-help-before
 '((name . emacsvox)))

;;; Batch advice for paging commands:

(cl-loop
 for target in
 '(which-key-show-next-page-cycle
   which-key-show-previous-page-cycle
   which-key-show-next-page-no-cycle
   which-key-show-previous-page-no-cycle)
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak page info after interactive Which-Key paging."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'scroll)
         (let ((page-info (emacsvox-which-key--page-info)))
           (when page-info (tts-speak page-info)))))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;;; Batch advice for show commands:

(cl-loop
 for target in
 '(which-key-show-top-level
   which-key-show-major-mode
   which-key-show-full-major-mode
   which-key-show-minor-mode-keymap
   which-key-show-keymap)
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Announce an interactive Which-Key display."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'open-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;;;  Toggle auto-speak:

(defun emacsvox-which-key-toggle-auto-speak ()
  "Toggle automatic speaking of which-key popups."
  (interactive)
  (setq emacsvox-which-key--auto-speak (not emacsvox-which-key--auto-speak))
  (emacsvox-icon (if emacsvox-which-key--auto-speak 'on 'off))
  (message "Which-key auto-speak %s"
           (if emacsvox-which-key--auto-speak "enabled" "disabled")))

;;;  Setup:

(defun emacsvox-which-key-setup ()
  "Setup Emacsvox support for Which-Key."
  (when (boundp 'which-key-init-buffer-hook)
    (add-hook 'which-key-init-buffer-hook
              #'(lambda () (emacsvox-icon 'open-object)))))

(eval-after-load "which-key" #'emacsvox-which-key-setup)

(provide 'emacsvox-which-key)

;;; emacsvox-which-key.el ends here
