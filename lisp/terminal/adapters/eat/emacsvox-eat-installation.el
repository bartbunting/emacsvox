;;; emacsvox-eat-installation.el --- Check managed EAT packages  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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

;; The optional patch tool leaves a record beside the versioned ELPA
;; directory.  A new version may already fix some or all of the bugs.
;; Check the loaded package once and leave any changes to the tool.

;;; Code:

(defvar emacsvox-speak-messages)
(declare-function emacsvox-aural-submit-notification "emacsvox-aural-submission")

(defvar emacsvox-eat--installation-checked nil
  "Non-nil once this session has checked the loaded EAT package.")

(defun emacsvox-eat--installation-hash (file)
  "Return a digest of the bytes in the local package FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun emacsvox-eat--installation-current-p (directory record)
  "Return non-nil if the EAT files in DIRECTORY still match RECORD."
  (condition-case nil
      (let ((data (with-temp-buffer
                    (insert-file-contents-literally record nil 0 1024)
                    (json-parse-buffer :object-type 'alist))))
        (and (equal (alist-get 'schema data) 1)
             (equal (alist-get 'source data)
                    (emacsvox-eat--installation-hash
                     (expand-file-name "eat.el" directory)))
             (equal (alist-get 'compiled data)
                    (emacsvox-eat--installation-hash
                     (expand-file-name "eat.elc" directory)))))
    (error nil)))

(defun emacsvox-eat--check-installation ()
  "Warn once if a previously patched EAT installation needs checking."
  (unless emacsvox-eat--installation-checked
    (setq emacsvox-eat--installation-checked t)
    (when-let* ((library (symbol-file 'eat-term-process-output 'defun))
                ((not (file-remote-p library)))
                (directory (file-name-directory library))
                ((string-match-p (rx "/eat-" digit (* (not (any "/"))) "/" string-end)
                                 directory))
                (record (expand-file-name "../.emacsvox-eat.json" directory))
                ((file-regular-p record))
                ((not (emacsvox-eat--installation-current-p directory record))))
      ;; Package loading can silence ordinary messages. Use one notification
      ;; even when messages are enabled and keep the text in *Messages*.
      (let ((emacsvox-speak-messages nil)
            (text (concat "EAT no longer matches its patch record. "
                          "Run make eat-patches-check in the Emacsvox checkout.")))
        (message "%s" text)
        (unless noninteractive
          ;; A missing speech endpoint must not prevent EAT from loading.
          (condition-case nil
              (emacsvox-aural-submit-notification text :module 'eat)
            (error nil)))))))

(provide 'emacsvox-eat-installation)
;;; emacsvox-eat-installation.el ends here
