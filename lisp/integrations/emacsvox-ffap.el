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

(declare-function ffap-url-p "ffap" (string))

(defun emacsvox-ffap--visit-window (command source result filename)
  "Identify a visit by COMMAND from SOURCE using RESULT and FILENAME."
  (cond
   ((eq command 'ffap-list-directory) (get-buffer-window "*Directory*" t))
   ;; File and URL handlers need not return the buffer they selected.
   ((not (eq source (window-buffer))) (selected-window))
   ;; FFAP can return the source buffer after an external URL handoff.
   ((and (eq command 'ffap-read-only) (stringp filename) (ffap-url-p filename)) nil)
   ((or (eq result (window-buffer))
        (and (consp result) (bufferp (car result)) (memq (window-buffer) result))
        (and (eq command 'ffap-at-mouse)
             (stringp result) (not (ffap-url-p result))))
    (selected-window))))

(defun emacsvox-ffap--visit (command original arguments)
  "Call ORIGINAL with ARGUMENTS and read the destination of COMMAND once."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((source (window-buffer))
           ;; These paths delegate to commands with their own feedback.
           (delegated
            (and (not noninteractive)
                 (or (eq command 'ffap-next-url)
                     (and (eq command 'ffap)
                          (if ffap-require-prefix (not current-prefix-arg)
                            current-prefix-arg)
                          (memq ffap-file-finder '(find-file find-file-other-window))))))
           ;; FFAP tests `called-interactively-p' for prefixes and mouse clicks.
           (result (apply #'funcall-interactively original arguments)))
      (when-let* (((not delegated))
                  (window (emacsvox-ffap--visit-window
                           command source result (car arguments))))
        (with-selected-window window
          (let ((emacsvox-aural-submission-module 'ffap))
            (if header-line-format
                (let ((emacsvox-speak--header-leading-icon 'open-object))
                  (emacsvox-speak-mode-line))
              (emacsvox-speak--destination 'open-object 'all)))))
      result)))

(cl-loop
 for target in
 '(
   ffap ffap-alternate-file ffap-alternate-file-other-window ffap-at-mouse
   ffap-dired-other-frame ffap-dired-other-window
   ffap-list-directory ffap-literally
   ffap-next ffap-next-url
   ffap-other-frame ffap-other-tab ffap-other-window
   ffap-read-only ffap-read-only-other-frame
   ffap-read-only-other-tab ffap-read-only-other-window)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Report one destination for an interactive FFAP visit."
       (emacsvox-ffap--visit ',target original arguments))
     (advice-add ',target :around #',function '((name . emacsvox))))))

(provide 'emacsvox-ffap)
;;;  end of file

                                        ; 
                                        ; 
                                        ;

;;; emacsvox-ffap.el ends here
