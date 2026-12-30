;;; emacsvox-speedbar.el --- speedbar - -*- lexical-binding: t; -*-

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Speedbar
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

;; This module advises speedbar.el for use with Emacs.  The
;; latest speedbar can be obtained from
;; ftp://ftp.ultranet.com/pub/zappo/ This module ensures
;; that speedbar works smoothly outside a windowing system
;; in addition to speech enabling all interactive
;; commands. Emacsvox also adds an Emacsvox environment
;; specific entry point to speedbar
;; --emacsvox-speedbar-goto-speedbar-- and binds this

;;; Code:

;;; Forward variable declarations:

(defvar speedbar-hide-button-brackets-flag)
(defvar speedbar-mode-map)
(defvar emacsvox-aural-submission-module)
(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

;;   Required modules:

(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'speedbar "speedbar" 'no-error)

;;;  Helper:

(defun emacsvox-speedbar--row-text ()
  "Return the displayed row with its expansion indicator and depth."
  (save-match-data
    (save-excursion
      (beginning-of-line)
      (if (looking-at "\\([0-9]+\\):[ \t]*")
          (let ((depth (string-to-number (match-string 1))))
            (goto-char (match-end 0))
            (concat (when (> depth 0) (format "Level %d. " depth))
                    (emacsvox-aural-source-substring (point) (pos-eol))))
        (ems--this-line)))))

(defun emacsvox-speedbar-speak-line ()
  "Speak the Speedbar row and its depth, preserving the expansion indicator."
  (tts-speak (emacsvox-speedbar--row-text)))

(defun emacsvox-speedbar--read-row (icon)
  "Read the current row with ICON, skipping the empty line at the end."
  (unless (= (pos-bol) (point-max))
    (let ((emacsvox-aural-module 'speedbar))
      (emacsvox-aural--submit-passage (emacsvox-speedbar--row-text) icon))))

;;;  Advice interactive commands:

(defun emacsvox--advice-dframe-close-frame-around (orig-fun &rest args)
  "Cue the buffer selected after closing a Speedbar frame."
  (let ((bar (and (derived-mode-p 'speedbar-mode) (current-buffer))))
    (prog1 (apply orig-fun args)
      (when (and bar (ems-interactive-p 'dframe-close-frame)
                 (not (eq bar (window-buffer))))
        (let ((emacsvox-aural-submission-module 'speedbar))
          (emacsvox-speak--destination 'close-object 'all))))))

(advice-add 'dframe-close-frame :around
            #'emacsvox--advice-dframe-close-frame-around)

(defun emacsvox-speedbar--move (target original arg icon)
  "Run ORIGINAL with ARG and cue TARGET with ICON only on reaching another row."
  (if (not (ems-interactive-p target))
      (funcall original arg)
    (let ((emacsvox-speak-messages nil)
          (start (pos-bol)))
      (prog1 (funcall original arg)
        (emacsvox-speedbar--read-row
         (unless (= start (pos-bol)) icon))))))

(defun emacsvox--advice-speedbar-next-around (orig-fun arg)
  "Provide spoken feedback after moving forward by ARG."
  (emacsvox-speedbar--move 'speedbar-next orig-fun arg 'select-object))

(advice-add 'speedbar-next :around
            #'emacsvox--advice-speedbar-next-around)

(defun emacsvox--advice-speedbar-prev-around (orig-fun arg)
  "Provide spoken feedback after moving backward by ARG."
  (emacsvox-speedbar--move 'speedbar-prev orig-fun arg 'select-object))

(advice-add 'speedbar-prev :around
            #'emacsvox--advice-speedbar-prev-around)

(defun emacsvox-speedbar--activate (original &rest arguments)
  "Follow Return at the button chosen by Speedbar.
Capture the protected label before ORIGINAL redraws the list with ARGUMENTS."
  (cond
   ((not (eq ems--interactive-fn-name 'speedbar-edit-line))
    (apply original arguments))
   ;; Speedbar looks one character past point for the start of a button.
   ((eobp) (message "No target on this line") nil)
   ((not (get-text-property (point) 'speedbar-function))
    (apply original arguments))
   (t
    (let ((bar (current-buffer))
          (directory default-directory)
          (label (emacsvox-aural-source-substring
                  (previous-single-property-change (1+ (point)) 'speedbar-function nil (pos-bol))
                  (next-single-property-change (point) 'speedbar-function nil (pos-eol)))))
      (prog1 (apply original arguments)
        ;; File and tag handlers consume the interactive command themselves.
        (when (ems-interactive-p 'speedbar-edit-line)
          (let ((emacsvox-aural-submission-module 'speedbar))
            (cond
             ((not (eq bar (current-buffer)))
              (emacsvox-speak--destination 'large-movement 'all))
             ((not (equal directory default-directory))
              (emacsvox-aural--submit-passage label 'large-movement))))))))))

(advice-add 'speedbar-do-function-pointer :around #'emacsvox-speedbar--activate)

(defun emacsvox--advice-speedbar-tag-find-after (&rest _)
  "Speak the line selected by a tag operation."
  (unless (derived-mode-p 'speedbar-mode)
    (let ((emacsvox-aural-submission-module 'speedbar))
      (emacsvox-speak--present-physical-line
       nil (when (or (ems-interactive-p 'speedbar-edit-line)
                     (ems-interactive-p 'emacsvox-speedbar-click))
             (list (emacsvox-aural-compatibility-icon 'large-movement)))))))

(advice-add 'speedbar-tag-find :after
            #'emacsvox--advice-speedbar-tag-find-after)

(defun emacsvox--advice-speedbar-find-file-after (&rest _)
  "Name the file selected by Speedbar and any distinct header."
  ;; Return delegates to this handler.  It needs only one selection cue.
  (ems-interactive-p 'speedbar-edit-line)
  (unless (derived-mode-p 'speedbar-mode)
    (let ((emacsvox-aural-submission-module 'speedbar))
      (emacsvox-speak--destination 'select-object 'all))))

(advice-add 'speedbar-find-file :after
            #'emacsvox--advice-speedbar-find-file-after)

(defun emacsvox-speedbar--indicator ()
  "Return the expansion character on this row, if present."
  (save-match-data
    (save-excursion
      (beginning-of-line)
      (when (looking-at "[0-9]+:[ \t]*.\\([-+]\\). ")
        (char-after (match-beginning 1))))))

(defun emacsvox-speedbar--read-expansion (before)
  "Read this row, cueing a change from its BEFORE indicator."
  (let ((after (emacsvox-speedbar--indicator)))
    (emacsvox-speedbar--read-row
     (cond ((and (eq before ?+) (eq after ?-)) 'open-object)
           ((and (eq before ?-) (eq after ?+)) 'close-object)))))

(defun emacsvox-speedbar--change-expansion (target original &rest args)
  "Call ORIGINAL with ARGS and report an interactive TARGET's result."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((before (emacsvox-speedbar--indicator)))
      (prog1 (apply original args)
        (emacsvox-speedbar--read-expansion before)))))

(defun emacsvox--advice-speedbar-expand-line-around (original &rest args)
  "Read the row after an expansion request."
  (apply #'emacsvox-speedbar--change-expansion 'speedbar-expand-line original args))

(advice-add 'speedbar-expand-line :around
            #'emacsvox--advice-speedbar-expand-line-around)

(defun emacsvox--advice-speedbar-contract-line-around (original &rest args)
  "Read the row after a contraction request."
  (apply #'emacsvox-speedbar--change-expansion 'speedbar-contract-line original args))

(advice-add 'speedbar-contract-line :around
            #'emacsvox--advice-speedbar-contract-line-around)

(dolist (command '(speedbar-toggle-line-expansion speedbar-flush-expand-line
                   speedbar-expand-line-descendants speedbar-contract-line-descendants))
  (advice-add command :around (apply-partially #'emacsvox-speedbar--change-expansion command)
              '((name . emacsvox))))

(defun emacsvox--advice-speedbar-up-directory-around (orig-fun)
  "Cue and speak the directory selected by an interactive move."
  (let ((before default-directory))
    (prog1 (funcall orig-fun)
      (when (ems-interactive-p 'speedbar-up-directory)
        (emacsvox-speedbar--read-row
         (unless (equal before default-directory) 'large-movement))))))

(advice-add 'speedbar-up-directory :around
            #'emacsvox--advice-speedbar-up-directory-around)

(defun emacsvox--advice-speedbar-restricted-next-around (original arg)
  "Speak after restricted forward movement."
  (emacsvox-speedbar--move 'speedbar-restricted-next original arg 'large-movement))

(advice-add 'speedbar-restricted-next :around
            #'emacsvox--advice-speedbar-restricted-next-around)

(defun emacsvox--advice-speedbar-restricted-prev-around (original arg)
  "Speak after restricted backward movement."
  (emacsvox-speedbar--move 'speedbar-restricted-prev original arg 'large-movement))

(advice-add 'speedbar-restricted-prev :around
            #'emacsvox--advice-speedbar-restricted-prev-around)

;;;  additional navigation

(defvar emacsvox-speedbar-disable-updates t
  "Non nil means speedbar does not automatically update.
An automatically updating speedbar consumes resources.")

(defun emacsvox-speedbar-goto-speedbar ()
  "Switch to the speedbar"
  (interactive)
  
  (unless (get-buffer " SPEEDBAR")
    (speedbar-frame-mode))
  (pop-to-buffer (get-buffer " SPEEDBAR"))
  (set-window-dedicated-p (selected-window) nil)
  (setq voice-lock-mode t)
  (when emacsvox-speedbar-disable-updates 
    (speedbar-stealthy-updates)
    (speedbar-disable-update))
  (let ((emacsvox-aural-module 'speedbar))
    (emacsvox-aural--submit-passage
     (concat "Speedbar: " (emacsvox-speedbar--row-text)) 'select-object)))

(defun emacsvox-speedbar-click ()
  "Does the equivalent of the mouse click from the keyboard"
  (interactive)
  (save-excursion
    (let ((target (text-property-not-all (pos-bol) (pos-eol) 'speedbar-function nil))
          (indicator (emacsvox-speedbar--indicator))
          (bar (current-buffer)))
      (if (not target)
          (message "No target on this line")
        (goto-char target)
        (speedbar-do-function-pointer)
        ;; A file or tag handler already positioned point and spoke the target.
        (when (eq bar (current-buffer))
          (if indicator
              (emacsvox-speedbar--read-expansion indicator)
            (emacsvox-speedbar--read-row 'large-movement)))))))

;;;   hooks
(cl-eval-when (load)
  )
(defun emacsvox-speedbar-enter-hook ()
  "Actions taken when we enter the Speedbar"
  (tts-apply-punctuation-mode-policy)
  (setq speedbar-hide-button-brackets-flag t)
  (define-key speedbar-mode-map "f"
              'emacsvox-speedbar-click)
                                        ;(define-key speedbar-mode-map "\M-n"
                                        ;'emacsvox-speedbar-forward)
                                        ;(define-key speedbar-mode-map "\M-p"
                                        ;'emacsvox-speedbar-backward)
  )

(add-hook 'speedbar-mode-hook
          'emacsvox-speedbar-enter-hook)

;;;   voice locking 
;; Map speedbar faces to voices
;;
(defvar emacsvox-speedbar-button-personality  'voice-bolden
  "personality used for speedbar buttons")

(defvar emacsvox-speedbar-selected-personality  'voice-animate
  "Personality used to indicate speedbar selection")

(defvar emacsvox-speedbar-directory-personality 'voice-bolden-medium
  "Speedbar personality for directory buttons"
  )

(defvar emacsvox-speedbar-file-personality  'paul
  "Personality used for file buttons")

(defvar emacsvox-speedbar-highlight-personality 'voice-animate
  "Personality used for for speedbar highlight.")

(defvar emacsvox-speedbar-tag-personality 'voice-monotone-extra
  "Personality used for speedbar tags")

(defvar emacsvox-speedbar-default-personality 'paul
  "Default personality used in speedbar buffers")

(defun emacsvox--advice-speedbar-make-button-after
    (start end face &rest _)
  "Use FACE's button voice between START and END on unvoiced text."
  (let ((voice
         (pcase face
           ('speedbar-button-face emacsvox-speedbar-button-personality)
           ('speedbar-selected-face emacsvox-speedbar-selected-personality)
           ('speedbar-directory-face emacsvox-speedbar-directory-personality)
           ('speedbar-file-face emacsvox-speedbar-file-personality)
           ('speedbar-highlight-face emacsvox-speedbar-highlight-personality)
           ('speedbar-tag-face emacsvox-speedbar-tag-personality)
           (_ emacsvox-speedbar-default-personality))))
    (when voice
      (while (setq start (text-property-any start end 'personality nil))
        (let ((next (next-single-property-change start 'personality nil end)))
          (put-text-property start next 'personality voice)
          (setq start next))))))

(advice-add 'speedbar-make-button :after
            #'emacsvox--advice-speedbar-make-button-after)

;;;  keys 
(cl-declaim (special emacsvox-keymap))

(provide 'emacsvox-speedbar)

;;; emacsvox-speedbar.el ends here
