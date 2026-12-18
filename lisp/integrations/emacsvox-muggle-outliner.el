;;; emacsvox-muggle-outliner.el --- Outline navigation Muggle -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop muggles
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
;; Independently loadable Outline navigation, without installing entry keys.
;; Deliberate entry enables Outline minor mode.  Exit preserves it and folds.
;;; Code:
(require 'hydra)
(require 'emacsvox-hydra)
(require 'outline)
(require 'emacsvox-outline)

(defvar emacsvox-muggle-outliner--hint-state nil
  "Automatic hint setting saved on entry to Outline navigation.")

(defun emacsvox-muggle-outliner--begin ()
  "Enable Outline and keep automatic hints from interrupting its commands."
  (outline-minor-mode 1)
  (emacsvox-hydra-body-pre "Outline Navigation")
  (setq emacsvox-muggle-outliner--hint-state (list hydra-is-helpful)
        hydra-is-helpful nil))

(defun emacsvox-muggle-outliner--restore ()
  "Restore the saved setting unless hints were turned on in the menu."
  (when emacsvox-muggle-outliner--hint-state
    (unless hydra-is-helpful
      (setq hydra-is-helpful (car emacsvox-muggle-outliner--hint-state)))
    (setq emacsvox-muggle-outliner--hint-state nil)))

(defun emacsvox-muggle-outliner--finish ()
  "Restore hints and give normal menu exit feedback."
  (emacsvox-muggle-outliner--restore)
  (emacsvox-hydra-post))

;; Cloned from Hydra Wiki.
(defhydra emacsvox-muggles-outliner
          (:body-pre (emacsvox-muggle-outliner--begin)
           :pre emacsvox-hydra-pre :post emacsvox-muggle-outliner--finish
           :color pink :hint none)
          "
^Hide^             ^Show^           ^Move
^^^^^^------------------------------------------------------
_q_: sublevels     _a_: all         _u_: up
_t_: body          _e_: entry       _n_: next visible
_o_: other         _i_: children    _p_: previous visible
_c_: entry         _k_: branches    _f_: forward same level
_l_: leaves        _s_: subtree     _b_: backward same level
_d_: subtree

"
          ("?" (emacsvox-hydra--binding-help "emacsvox-muggles-outliner") "help")
          ;; Hide
          ("q" outline-hide-sublevels "hide sublevels")
          ("t" outline-hide-body "hide body text")
          ("o" outline-hide-other "hide other branches")
          ("c" outline-hide-entry "hide entry")
          ("l" outline-hide-leaves "hide leaves")
          ("d" outline-hide-subtree "hide subtree")
          ;; Show
          ("a" outline-show-all "show all")
          ("e" outline-show-entry "show entry")
          ("i" outline-show-children "show children")
          ("k" outline-show-branches "show branches")
          ("s" outline-show-subtree "show subtree")
          ;; Move
          ("u" outline-up-heading "parent heading")
          ("n" outline-next-visible-heading "next visible heading")
          ("p" outline-previous-visible-heading "previous visible heading")
          ("f" outline-forward-same-level "next at same level")
          ("b" outline-backward-same-level "previous at same level")
          ("z" nil "leave"))
(defun emacsvox-muggle-outliner--enter (original &rest arguments)
  "Run ORIGINAL and restore hints if menu entry fails."
  (condition-case err
      (apply original arguments)
    ((error quit)
     (emacsvox-muggle-outliner--restore)
     (signal (car err) (cdr err)))))

(advice-add 'emacsvox-muggles-outliner/body :around #'emacsvox-muggle-outliner--enter)

(provide 'emacsvox-muggle-outliner)
;;; emacsvox-muggle-outliner.el ends here
