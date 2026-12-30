;;; emacsvox-pydoc.el --- Speech-enable PYDOC  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop pydoc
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
;; PYDOC ==  Python Documentation Viewer

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-provider-workflows)

(declare-function emacsvox--protect-symbol-copies "emacsvox-advice-completion")
(defvar pydoc-after-finish-hook)

;;;  Map Faces->Voices

(defconst emacsvox-pydoc--face-voice-map
  '((pydoc-example-leader-face voice-annotate))
  "Voice personalities for the current Pydoc interface faces.")

(voice-setup-add-map emacsvox-pydoc--face-voice-map)

(defun emacsvox-pydoc-enable-aural-context ()
  "Identify the current Pydoc buffer to Aural Presentation."
  (setq-local emacsvox-aural-module 'python))

(add-hook 'pydoc-mode-hook #'emacsvox-pydoc-enable-aural-context)

(defun emacsvox-pydoc--present-buffer ()
  "Present the current Pydoc buffer as one native transaction."
  (let ((content
         (emacsvox-aural-source-substring (point-min) (point-max)))
        (facts
         '(:role code-construct
           :events (focus-entered)
           :syntax-role documentation)))
    (if (> (length content) 0)
        (emacsvox-aural-submit
         content
         :facts facts
         :module 'python
         :occasion 'navigation
         :compatibility-actions
         (list (emacsvox-aural-compatibility-icon 'help)))
      (emacsvox-aural-submit-actions
       :facts facts
       :module 'python
       :occasion 'navigation
       :compatibility-actions
       (list (emacsvox-aural-compatibility-icon 'help))))))

;;;  Advice Interactive Commands:

(defconst emacsvox-pydoc--lookups
  '(pydoc pydoc-at-point pydoc-at-point-no-jedi pydoc-at-point-jedi
    pydoc-treesit-at-point)
  "Pydoc commands that can open a documentation window.")

(defun emacsvox--advice-pydoc-around (original &rest arguments)
  "Present the Pydoc window populated by ORIGINAL with ARGUMENTS.
Only a completed lookup owns a document.  The selected window may
still display the source, and an earlier document may still be open."
  (let ((target ems--interactive-fn-name))
    (if (not (and (memq target emacsvox-pydoc--lookups)
                  (ems-interactive-p target)))
        (apply original arguments)
      (let* ((name (if (eq target 'pydoc) (car arguments)
                     (when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
                       (emacsvox--protect-choice-text
                        (buffer-substring-no-properties (car bounds) (cdr bounds))
                        (car bounds) (cdr bounds)))))
             document
             (pydoc-after-finish-hook
              (cons (lambda ()
                      (when (derived-mode-p 'pydoc-mode)
                        (setq document (current-buffer))))
                    pydoc-after-finish-hook)))
        (prog1 (apply original arguments)
          (when-let* (((buffer-live-p document))
                      (window (get-buffer-window document)))
            (with-selected-window window
              (emacsvox--protect-symbol-copies name (point-min) (point-max))
              (emacsvox-pydoc--present-buffer))))))))

(defun emacsvox-pydoc--install-advice ()
  "Install advice after the optional Pydoc package loads."
  (dolist (target emacsvox-pydoc--lookups)
    (when (and (fboundp target)
               (not (advice-member-p #'emacsvox--advice-pydoc-around target)))
      (advice-add target :around #'emacsvox--advice-pydoc-around
                  '((name . emacsvox))))))

(with-eval-after-load 'pydoc
  (emacsvox-pydoc--install-advice))

(provide 'emacsvox-pydoc)

;;; emacsvox-pydoc.el ends here
