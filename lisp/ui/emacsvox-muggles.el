;;; emacsvox-muggles.el --- Convenience Hydras -*- lexical-binding: t; -*-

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

;; MUGGLES ==  Emacsvox spells for power-users.

;; This module implements no new functionality --- contrast with
;; emacsvox-wizards.  Instead, it uses package hydra to provide
;; convenience key-bindings that access existing Emacsvox
;; functionality.
;; You need to install package Hydra first:
;; @samp{M-x package-install  hydra}.

;; Note that on newer versions of Emacs, loading this module will
;; attempt to automatically install package hydra if it is not found.
;; @subsection Using Hydras
;; See the high-level documentation for the Hydra package by executing
;; @kbd {C-h C-j } hydra @kbd{RET}.
;; The documentation in this section uses the same terminology as
;; shown in the hydra package documentation.

;; @subsection Implemented Muggles

;; @itemize
;; @item Brightness: @kbd{print} Control display brightness using light.
;; @item Navigate: @kbd{s-n} Navigate with ease.
;; @item  org-mode tables: @kbd{C-c t} Table UI for org-mode tables.
;; @item hideshow: C-, h Provide HideShow bindings.
;; @item toggle-option:  @kbd{C-c o} Single binding for toggling options.
;; @item Repeatable-Yank: @kbd{C-y} Smart yank
;; @item undo-only/undo-redo: @kbd{C-/ } Undo-only on @kbd{/} and
;; undo-redo on @kbd{\}
;; @item emacsvox-maths @kbd{s-SPC} Speak and browse math.
;; @end itemize

;; Emacsvox automatically speaks Hydra hints when displayed.
;; To silence all Hydra hints, set hydra-is-helpful to nil.  To
;; temporarily silence speaking of Hydra hints, Muggles can bind
;; command @code{emacsvox-hydra-toggle-talkative}.  As an
;; example, Muggle @samp{ViewMode} binds @code{s} to this command.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib)
                   (setq byte-compile-warnings '(not docstrings)))
(require 'emacsvox-preamble)
(require 'hydra "hydra" 'no-error)
(require 'emacsvox-hydra)
(require 'org)
(require 'hideshow)
(require 'ido)
(require 'emacsvox-maths nil 'no-error)
(require 'emacsvox-outline)
(require 'emacsvox-dired)
(require 'smartparens "smartparens" 'no-error)
(require 'browse-kill-ring "browse-kill-ring" 'no-error)
(require 'xbacklight)
(require 'view)
(require 'emacsvox-m-player)

;; Don't burp if absent during compilation.
(declare-function org-table-previous-row "emacsvox-org" nil)
(declare-function emacsvox-org-table-speak-current-element
                  "emacsvox-org-tables" nil)
(declare-function emacsvox-org-table-speak-coordinates "emacsvox-org-tables" nil)
(declare-function emacsvox-org-table-speak-both-headers-and-element
                  "emacsvox-org-tables" nil)
(declare-function
 emacsvox-org-table-speak-row-header-and-element "emacsvox-org-tables" nil)
(declare-function emacsvox-org-table-speak-column-header-and-element
                  "emacsvox-org-tables" nil)

;;;  Brightness:

(global-set-key
 (kbd "<print>")
 (defhydra
  emacsvox-muggles-brightness
  (:body-pre
   (progn
     (when hydra-is-helpful (emacsvox-hydra-toggle-talkative))
     (emacsvox-hydra-body-pre "brightness"))
   :hint nil
   :pre emacsvox-hydra-pre
   :post emacsvox-hydra-post)
  "Brightness "
  ("?" (emacsvox-hydra--binding-help "emacsvox-muggles-brightness") "Help")
  ("s" light-set "set")
  ("g" light-get "Get")
  ("t" emacsvox-hydra-toggle-talkative)
  ("<print>" light-black "black" :color blue)
  ("s-." light-black "black" :color blue)
  ("." light-black "black" :color blue)
  ("0" light-black "black" :color blue)
  ("1" light-white  "white" :color blue)
  ("d" light-decrement "dimmer")
  ("i" light-increment "brighter")
  ("SPC" light-increment "brighter")))

(global-set-key (kbd "s-.") 'emacsvox-muggles-brightness/body)

;;;  Org-Mode Table Navigation:
(require 'emacsvox-muggles-core)
(require 'emacsvox-muggle-org-table)
(emacsvox-muggles--legacy-enable 'org-table)

;;;  HideShow:

(global-set-key
 (kbd "C-, h")
 (defhydra  emacsvox-muggles-hideshow
            (
             :body-pre
             (progn
               (emacsvox-hydra-body-pre  "Hide Show")
               (hs-minor-mode 1))
             :pre emacsvox-hydra-pre :post emacsvox-hydra-post :color blue)
            "Hideshow"
            ("?" (emacsvox-hydra--binding-help "emacsvox-muggles-hideshow"))
            ("h" hs-hide-block)
            ("s" hs-show-block)
            ("H" hs-hide-all)
            ("S" hs-show-all)
            ("a"  hs-show-all)
            ("l" hs-hide-level)
            ("i" hs-hide-initial-comment-block)))

;;;  Option Toggle

;; Based on the option menu in hydra-examples.el.

(declare-function lispy-mode "ext:lispy" (&optional arg))
(declare-function smartparens-mode "ext:smartparens" (&optional arg))
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status"
                  (module text facts occasion &optional icon))

(defun emacsvox-muggles-lispy-or-sp ()
  "Toggle Lispy and Smartparens in this buffer and report both modes.
If just one is on, switch to the other.  If both are on or both
are off, toggle both together."
  (interactive)
  (unless (and (require 'lispy nil t) (fboundp 'lispy-mode))
    (user-error "The Lispy package is unavailable"))
  (unless (and (require 'smartparens nil t) (fboundp 'smartparens-mode))
    (user-error "The Smartparens package is unavailable"))
  (lispy-mode 'toggle)
  (smartparens-mode 'toggle)
  (emacsvox-speak--echo-result
   'muggles
   (cond
    ((bound-and-true-p lispy-mode)
     (if (bound-and-true-p smartparens-mode)
         "Now using Lispy and Smartparens"
       "Now using Lispy"))
    ((bound-and-true-p smartparens-mode) "Now using Smartparens")
    (t "Lispy and Smartparens are off"))
   nil 'state-change 'button))

(defun emacsvox-muggles--option-help ()
  "Read each option with its key and the values in the current hint."
  (emacsvox-hydra--binding-help
   "emacsvox-muggles-toggle-option"
   (list (cons "a" (format "abbrev mode %s" abbrev-mode))
         (cons "d" (format "debug on error %s" debug-on-error))
         (cons "g" (format "debug on quit %s" debug-on-quit))
         (cons "h" (format "Hydra hints %s" hydra-is-helpful))
         '("p" . "toggle Lispy and Smartparens"))))

(global-set-key
 (kbd "C-c o")
 (defhydra
  emacsvox-muggles-toggle-option
  (
   :color blue
   :body-pre (emacsvox-hydra-body-pre "Toggle Option ")
   :pre
   (progn
     (emacsvox-hydra-pre)
     (unless hydra-is-helpful (emacsvox-hydra-toggle-talkative)))
   :post emacsvox-hydra-post)
  "
_a_ abbrev-mode: %`abbrev-mode
_d_ debug-on-error:    %`debug-on-error
_g_ debug-on-quit:    %`debug-on-quit
_h_ hydra-is-helpful    %`hydra-is-helpful
_p_ emacsvox-muggles-lispy-or-sp:
"
  ("?" (emacsvox-muggles--option-help))
  ("a" (call-interactively #'abbrev-mode))
  ("d" (call-interactively #'toggle-debug-on-error))
  ("g"  (call-interactively #'toggle-debug-on-quit))
  ("h" (setq hydra-is-helpful (not hydra-is-helpful)))
  ("p" emacsvox-muggles-lispy-or-sp)
  ("q" nil "quit")))

;;;  Navigate:
(require 'emacsvox-muggle-navigate)
(emacsvox-muggles--legacy-enable 'navigate)

;;;  Repeatable Yank
(require 'emacsvox-muggle-yank)
(emacsvox-muggles--legacy-enable 'yank)
;; The standalone Ido entry remains part of the legacy collection.
(global-set-key (kbd "M-C-y") #'emacsvox-muggles-ido-yank)

;;;  Repeatable Undo

;; Repeatable undo-only and undo-redo
(global-set-key
 (kbd "s-/")
 (defhydra
  emacsvox-muggles-undo-only/undo-redo
  (:body-pre (emacsvox-hydra-body-pre "Undo Smartly")
             :pre
             (progn
               (when hydra-is-helpful (emacsvox-hydra-toggle-talkative))
               (emacsvox-hydra-pre))
             :post emacsvox-hydra-post)
  "Undo"
  ("?" (emacsvox-hydra--binding-help "emacsvox-muggles-undo-only/undo-redo"))
  ("/" undo-only nil)
  ("\\" undo-redo nil)))

;;;   Speak And Browse Math

(global-set-key
 (kbd "s-m")
 (defhydra emacsvox-muggles-maths-navigator
           (:body-pre
            (progn
              (when hydra-is-helpful (emacsvox-hydra-toggle-talkative))
              (emacsvox-hydra-body-pre "Spoken Math"))
            :pre emacsvox-hydra-pre
            :post emacsvox-hydra-post)
           "Spoken Math"
           ("o" emacsvox-maths-switch-to-output :color blue)
           ("RET" emacsvox-maths-enter-guess)
           ("SPC" emacsvox-maths-enter "enter")
           ("a" emacsvox-maths-speak-alt "Alt Text")
           ("d" emacsvox-maths-depth "Depth")
           ("r" emacsvox-maths-root "Root")
           ("<up>" emacsvox-maths-up "Up")
           ("<down>" emacsvox-maths-down"down")
           ("<left>" emacsvox-maths-left "left")
           ("<right>" emacsvox-maths-right "right")))

(provide 'emacsvox-muggles)
;;;  end of file

;; byte-compile-warnings: (docstring  noruntime)

;;; emacsvox-muggles.el ends here
