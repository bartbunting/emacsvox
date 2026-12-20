;;; emacsvox-ffap.el --- Speech-enable FFAP  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop ffap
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
;;; FFAP ==  Find file at point and friends

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(eval-when-compile (require 'ffap))

;;;  Map Faces:

(voice-setup-add-map 
 '((ffap voice-bolden)))

;;;  Interactive Commands:

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(defvar emacsvox-speak--header-leading-icon)

(defun emacsvox-ffap--visit-window (command result)
  "Return the window reached by COMMAND if RESULT identifies a visit."
  (cond
   ;; In interactive Emacs these calls delegate to commands which
   ;; already report their own results.
   ((and (not noninteractive)
         (or (eq command 'ffap-next-url)
             (and (eq command 'ffap)
                  (if ffap-require-prefix (not current-prefix-arg)
                    current-prefix-arg)
                  (memq ffap-file-finder '(find-file find-file-other-window)))))
    nil)
   ((eq command 'ffap-list-directory) (get-buffer-window "*Directory*" t))
   ;; A failed search returns a message, an external URL can return a
   ;; process, and a wildcard can return a list of visited buffers.
   ((or (eq result (window-buffer))
        (and (consp result) (bufferp (car result)) (memq (window-buffer) result))
        (and (eq command 'ffap-at-mouse)
             (stringp result) (not (ffap-url-p result)))
        (and (memq command '(ffap-alternate-file ffap-alternate-file-other-window))
             (eq result t) buffer-file-name))
    (selected-window))))

(defun emacsvox-ffap--report (command result)
  "Read the destination of interactive COMMAND and pass on RESULT."
  (when-let* (((ems-interactive-p command))
              (window (emacsvox-ffap--visit-window command result)))
    (with-selected-window window
      (let ((emacsvox-aural-submission-module 'ffap))
        (if header-line-format
            (let ((emacsvox-speak--header-leading-icon 'open-object))
              (emacsvox-speak-mode-line))
          (emacsvox-speak--destination 'open-object 'all)))))
  result)

(defun emacsvox--advice-ffap-read-only-around (original filename)
  "Report a read-only visit to FILENAME by ORIGINAL.
FFAP can return the source buffer after an external URL handoff."
  (let* ((source (window-buffer))
         (result (funcall original filename)))
    (unless (and (eq source (window-buffer))
                 (stringp filename) (ffap-url-p filename))
      (emacsvox-ffap--report 'ffap-read-only result))
    result))

(advice-add 'ffap-read-only :around #'emacsvox--advice-ffap-read-only-around
            '((name . emacsvox)))

(cl-loop
 for target in
 '(
   ffap ffap-alternate-file ffap-alternate-file-other-window ffap-at-mouse
   ffap-dired-other-frame ffap-dired-other-window
   ffap-list-directory ffap-literally
   ffap-next ffap-next-url
   ffap-other-frame ffap-other-tab ffap-other-window
   ffap-read-only-other-frame
   ffap-read-only-other-tab ffap-read-only-other-window)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (result)
       "Report one destination for an interactive FFAP visit."
       (emacsvox-ffap--report ',target result))
     ;; FFAP tests `called-interactively-p' to interpret its prefix.
     (advice-add ',target :filter-return #',function '((name . emacsvox))))))

(provide 'emacsvox-ffap)
;;;  end of file

                                        ; 
                                        ; 
                                        ;

;;; emacsvox-ffap.el ends here
