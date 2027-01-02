;;; emacsvox-dumb-jump.el --- DUMB-JUMP  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop dumb-jump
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
;; DUMB-JUMP ==  Jump to imputed cross-references  in source code.
;; This module speech-enables dumb-jump

;;; Code:

;;   Required modules:

(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)

;;;  Interactive Commands:

(defconst emacsvox-dumb-jump--commands
  '(dumb-jump-back
    dumb-jump-go
    dumb-jump-go-current-window
    dumb-jump-go-other-window
    dumb-jump-go-prefer-external
    dumb-jump-go-prefer-external-other-window
    dumb-jump-go-prompt)
  "Current Dumb Jump commands that receive speech feedback.")

(defun emacsvox-dumb-jump--destination ()
  "Read the destination of an interactive jump or return."
  (let ((command ems--interactive-fn-name))
    (when (and (memq command emacsvox-dumb-jump--commands)
               (ems-interactive-p command))
      (let ((emacsvox-show-point t))
        (emacsvox-speak-line))
      (emacsvox-icon 'large-movement))))

(defun emacsvox-dumb-jump--protect-result (arguments)
  "Keep marks on an open file's matching line in formatter ARGUMENTS.
Check the complete text before Dumb Jump trims it for previews and choices."
  (let* ((result (cadr arguments))
         (path (plist-get result :path))
         (line (plist-get result :line))
         (text (plist-get result :context)))
    (if-let* (((stringp path)) ((stringp text)) ((integerp line)) ((> line 0))
              (file (if (and (file-name-absolute-p path) (not (file-remote-p path)))
                        (concat (file-remote-p default-directory) path)
                      (expand-file-name path)))
              (source (get-file-buffer file))
              (copy (with-current-buffer source
                      (save-excursion
                        (save-restriction
                          (widen)
                          (goto-char (point-min))
                          (when (zerop (forward-line (1- line)))
                            (emacsvox--protect-choice-text text (point) (pos-eol)))))))
              ((not (eq copy text))))
        (list (car arguments) (plist-put (copy-sequence result) :context copy))
      arguments)))

;; The same commands can also preview a result or refuse a visit.
(with-eval-after-load 'dumb-jump
  (when (fboundp 'dumb-jump--format-result)
    (advice-add 'dumb-jump--format-result :filter-args #'emacsvox-dumb-jump--protect-result))
  (add-hook 'dumb-jump-after-jump-hook #'emacsvox-dumb-jump--destination))

(provide 'emacsvox-dumb-jump)

;;; emacsvox-dumb-jump.el ends here
