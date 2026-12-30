;;; emacsvox-combobulate.el --- Speech-enable   -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop combobulate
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
;;; COMBOBULATE: Navigate, Manipulate code with  tree-sitter's
;; concrete-tree;
;; https://github.com/mickeynp/combobulate.git (push)

;;; Code:

;;   Required modules:

(eval-when-compile  (require 'cl-lib))
(require 'emacsvox-preamble)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (combobulate-active-indicator-face voice-animate)
   (combobulate-dimmed-indicator-face voice-bolden)
   (combobulate-refactor-highlight-face voice-annotate)
   (combobulate-tree-branch-face voice-lighten)
   (combobulate-tree-highlighted-node-face voice-brighten)
   (combobulate-tree-pulse-node-face voice-smoothen)))

;;;  Interactive Commands:

'(
  combobulate-clone-node-dwim
  combobulate-drag-down
  combobulate-drag-up
  combobulate-edit-cluster-dwim
  combobulate-envelop
  combobulate-envelop-node
  combobulate-envelop-python-ts-mode-decorate
  combobulate-envelop-python-ts-mode-nest-for
  combobulate-envelop-python-ts-mode-nest-if
  combobulate-envelop-python-ts-mode-nest-while
  combobulate-envelop-python-ts-mode-wrap-parentheses
  combobulate-kill-node-dwim
  combobulate-mark-defun
  combobulate-mark-node-dwim
  combobulate-maybe-auto-close-tag
  combobulate-maybe-close-tag-or-self-insert
  combobulate-maybe-insert-attribute
  combobulate-python-indent-for-tab-command
  combobulate-splice-down
  combobulate-splice-up
  combobulate-transpose-sexps
  combobulate-vanish-node
  )

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-combobulate--present-line (&optional selection)
  "Read the line with point highlighted, including the SELECTION cue after a move."
  (let ((emacsvox-show-point t))
    (emacsvox-speak--present-physical-line
     nil (when selection (list (emacsvox-aural-compatibility-icon 'select-object))))))

(defun emacsvox-combobulate-speak-line ()
  "Speak"
  (emacsvox-combobulate--present-line))

(defconst emacsvox-combobulate--advice-targets
  '(combobulate-navigate-beginning-of-defun
    combobulate-navigate-down
    combobulate-navigate-end-of-defun
    combobulate-navigate-logical-next
    combobulate-navigate-logical-previous
    combobulate-navigate-next
    combobulate-navigate-previous
    combobulate-navigate-up)
  "Current Combobulate navigation commands.")

(defun emacsvox-combobulate--navigate (command original &rest arguments)
  "Read the destination if COMMAND moves point in ORIGINAL with ARGUMENTS."
  (let ((start (and (ems-interactive-p command) (point))))
    (prog1 (apply original arguments)
      (when (and start (/= start (point)))
        (let ((emacsvox-aural-submission-module 'combobulate)
              (emacsvox-aural-submission-occasion 'navigation))
          (emacsvox-combobulate--present-line t))))))

(defun emacsvox-combobulate--install-advice ()
  "Install advice after the optional Combobulate package loads."
  (dolist (target emacsvox-combobulate--advice-targets)
    (when (and (fboundp target) (not (advice-member-p 'emacsvox target)))
      (advice-add target :around (apply-partially #'emacsvox-combobulate--navigate target)
                  '((name . emacsvox))))))

(with-eval-after-load 'combobulate
  (emacsvox-combobulate--install-advice))

(provide 'emacsvox-combobulate)
;;;  end of file

                                        ; 
                                        ; 
                                        ;

;;; emacsvox-combobulate.el ends here
