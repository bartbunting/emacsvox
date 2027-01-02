;;; emacsvox-gud.el --- Speech enable debugger -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs debuggers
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
;; Provide additional advice to ease debugger interaction with gud
;;; Code:

;;;  requires
(require 'emacsvox-preamble)
(require 'gud)

;;;   Advise key helpers:

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-gud--displayed-line (original file line &rest arguments)
  "Read the stop when ORIGINAL displays LINE of FILE with ARGUMENTS.
GUD can keep the previous arrow for a missing file or move it to the
end of a shortened file when the requested line no longer exists."
  (let ((result (apply original file line arguments)))
    (when (and (markerp result) (marker-buffer result))
      (with-current-buffer (marker-buffer result)
        (save-excursion
          (goto-char result)
          (when (and (= (point) result) (= (line-number-at-pos nil t) line)
                     (not (and (eobp) (bolp))))
            (emacsvox-aural-call-with-submission
             #'emacsvox-speak--present-physical-line
             :arguments (list nil (list (emacsvox-aural-compatibility-icon 'large-movement)))
             :module 'gud :occasion 'navigation :facts '(:events (focus-entered)))))))
    result))

(advice-add 'gud-display-line :around #'emacsvox-gud--displayed-line)

(defconst emacsvox-gud--command-targets
  '(gud-break
    gud-tbreak
    gud-remove
    gud-step
    gud-stepi
    gud-next
    gud-nexti
    gud-cont
    gud-finish
    gud-jump)
  "Debugger commands that receive quiet execution feedback.")

(cl-loop
 for target in emacsvox-gud--command-targets
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,function (orig-fun &rest args)
     "Run a generated GUD command quietly, then cue its dispatch."
     (ems-with-messages-silenced
      (let ((result (apply orig-fun args)))
        (emacsvox-icon 'select-object)
        result)))))

(defun emacsvox-gud--install-command-advice ()
  "Attach advice to the GUD commands defined by the active debugger."
  (dolist (target emacsvox-gud--command-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :around function)))))

(dolist
    (hook
     '(gud-gdb-mode-hook
       sdb-mode-hook
       dbx-mode-hook
       xdb-mode-hook
       perldb-mode-hook
       pdb-mode-hook
       guiler-mode-hook
       jdb-mode-hook
       lldb-mode-hook))
  (add-hook hook #'emacsvox-gud--install-command-advice))

;; Handle a debugger that was started before this integration loaded.
(emacsvox-gud--install-command-advice)

;;;  Advise interactive commands:

(provide  'emacsvox-gud)

;;; emacsvox-gud.el ends here
