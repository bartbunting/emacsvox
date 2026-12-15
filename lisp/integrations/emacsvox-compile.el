;;; emacsvox-compile.el --- Speech enable compile -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox compile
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

;; This module makes compiling code from inside Emacs speech friendly.
;;; Code:

;;  Required modules: 
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

(declare-function compilation-buffer-p "compile")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defmacro emacsvox-compile--define-interactive-after-advice
    (targets docstring &rest body)
  "Define native interactive after advice for compile TARGETS.
DOCSTRING and BODY define the feedback function for each command."
  (declare (indent 2) (debug (sexp stringp body)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-after" target))))
            `(progn
               (defun ,function (&rest _)
                 ,docstring
                 (when (ems-interactive-p ',target)
                   ,@body))
               (advice-add
                ',target :after #',function '((name . emacsvox))))))
        targets)))

;;;  Personalities  
(voice-setup-add-map
 '(
   (compilation-line-number voice-smoothen)
   (compilation-column-number voice-smoothen)
   (compilation-info voice-lighten)
   (compilation-error voice-animate-extra)
   (compilation-warning voice-animate)
   (compilation-mode-line-exit voice-animate)
   (compilation-mode-line-fail voice-brighten)
   (compilation-mode-line-run voice-annotate)))

;;;   functions

(defun emacsvox-compilation-speak-error ()
  "Speech feedback about the compilation error. "
  (interactive)
  (let ((tts-stop-immediately nil)
        (emacsvox-aural-submission-module 'compile)
        (emacsvox-aural-submission-occasion 'inspection)
        (emacsvox-show-point t))
    (emacsvox-speak--present-physical-line)))

;;;   advice  interactive commands

(defun emacsvox-compile--present-line (preview module)
  "Present the current line and cue for a jump or PREVIEW in MODULE."
  (unless preview (tts-stop 'all))
  (let ((emacsvox-aural-submission-module module)
        (emacsvox-aural-submission-occasion 'navigation)
        (emacsvox-aural-submission-facts '(:events (focus-entered)))
        (emacsvox-show-point (or (not preview) emacsvox-show-point)))
    (emacsvox-speak--present-physical-line
     nil (list (if preview
                   (emacsvox-aural-compatibility-icon 'select-object 'after)
                 (emacsvox-aural-compatibility-icon 'large-movement))))))

(defun emacsvox--advice-next-error-after (&rest _)
  "Read the destination before a preview restores the original window."
  (let* ((command ems--interactive-fn-name)
         (preview (memq command '(next-error-no-select previous-error-no-select
                                  next-error-this-buffer-no-select
                                  previous-error-this-buffer-no-select
                                  compilation-display-error))))
    (when (and (or preview (memq command '(next-error previous-error first-error
                                           goto-next-locus next-match)))
               (ems-interactive-p command))
      ;; `next-error' restores the calling buffer even when it selects a
      ;; window displaying a different buffer.
      (with-current-buffer (window-buffer)
        (emacsvox-compile--present-line
         preview (if (and (fboundp 'compilation-buffer-p)
                          (buffer-live-p next-error-last-buffer)
                          (compilation-buffer-p next-error-last-buffer))
                     'compile
                   (or emacsvox-aural-module 'core)))))))

(advice-add 'next-error :after #'emacsvox--advice-next-error-after
            '((name . emacsvox)))

(emacsvox-compile--define-interactive-after-advice
    (compilation-next-file compilation-previous-file compilation-next-error-function
     compile-goto-error compile-mouse-goto-error)
    "Speak the line containing the compilation error."
  (emacsvox-compile--present-line nil 'compile))

(emacsvox-compile--define-interactive-after-advice
    (compilation-next-error compilation-previous-error)
    "Speak the selected compilation error."
  (emacsvox-compile--present-line t 'compile))

;;;  advise process filter and sentinels

(defun emacsvox--advice-compile-after (&rest _)
  "Confirm an interactively launched compilation."
  (when (ems-interactive-p 'compile)
    (message "Launched compilation")
    (emacsvox-icon 'task-done)))

(advice-add
 'compile :after #'emacsvox--advice-compile-after
 '((name . emacsvox)))

(defun emacsvox--advice-compilation-sentinel-after (process status)
  "Cue completion and report PROCESS and STATUS."
  (emacsvox-icon 'task-done)
  (message "process %s %s" (process-name process) status))

(advice-add
 'compilation-sentinel :after
 #'emacsvox--advice-compilation-sentinel-after
 '((name . emacsvox)))

(provide 'emacsvox-compile)

;;; emacsvox-compile.el ends here
