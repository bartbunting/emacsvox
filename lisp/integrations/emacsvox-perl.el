;;; emacsvox-perl.el --- Speech enable Perl Mode  -*- lexical-binding: t; -*- 

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs perl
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
;; Provide additional advice to perl-mode 
;;; Code:

;;;  requires
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'perl-mode)

;;;   Advice electric insertion to talk:
(defun emacsvox--advice-perl-electric-terminator-after (&rest _)
  "Speak the character inserted by the legacy Perl electric command."
  (when (ems-interactive-p 'perl-electric-terminator)
    (emacsvox-speak-this-char last-input-event)))

(unless (and (boundp 'post-self-insert-hook)
             post-self-insert-hook
             (memq 'emacsvox-post-self-insert-hook post-self-insert-hook))
  (advice-add 'perl-electric-terminator :after
              #'emacsvox--advice-perl-electric-terminator-after))

;;;   Program structure:

(declare-function emacsvox--marked-lines-after "emacsvox-advice")

(defun emacsvox--advice-mark-perl-function-after (&rest _)
  "Report the selected lines for either spelling of the Perl mark command."
  (emacsvox--marked-lines-after 'perl-mark-function "procedure")
  (emacsvox--marked-lines-after 'mark-perl-function "procedure"))

(dolist (target '(perl-mark-function mark-perl-function))
  (advice-add target :after #'emacsvox--advice-mark-perl-function-after
              '((name . emacsvox))))

(dolist (target '(perl-beginning-of-function perl-end-of-function))
  (advice-add target :around
              (apply-partially #'emacsvox--code-movement-around
                               'perl target 'large-movement 'before)
              '((name . emacsvox))))

(provide  'emacsvox-perl)

;;; emacsvox-perl.el ends here
