;;; emacsvox-related.el --- Speech-enable RELATED -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop related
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
;; RELATED ==  Switch among related buffers (melpa).
;; Speech-enable interactive commands.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(defvar emacsvox-aural-submission-module)

;;;  Advice Interactive Commands:

(defconst emacsvox-related--advice-targets
  '(related-switch-forward related-switch-backward related-switch-buffer)
  "Current Related commands that receive native advice.")

(defun emacsvox-related--switch (command original &rest arguments)
  "Read the buffer selected by COMMAND running ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((from (window-buffer))
           (target (apply original arguments)))
      ;; An unknown name returns nil.  A list of one wraps to itself.
      (when (and (eq target (window-buffer))
                 (or (eq command 'related-switch-buffer) (not (eq target from))))
        (let ((emacsvox-aural-submission-module 'related))
          (emacsvox-speak--destination 'select-object 'all)))
      target)))

(defun emacsvox-related--install-advice ()
  "Install native advice after Related loads."
  (dolist (target emacsvox-related--advice-targets)
    (when (and (fboundp target)
               (not (advice-member-p 'emacsvox target)))
      (advice-add target :around (apply-partially #'emacsvox-related--switch target)
                  '((name . emacsvox))))))

(with-eval-after-load 'related
  (emacsvox-related--install-advice))

(provide 'emacsvox-related)

;;; emacsvox-related.el ends here
