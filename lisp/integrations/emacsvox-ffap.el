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

(declare-function emacsvox-speak--file-visit "emacsvox-speak-status"
                  (module visit misses destination))

(declare-function ffap-url-p "ffap" (string))

(defun emacsvox-ffap--visit-window (command source result fetched-url)
  "Find the visit by COMMAND from SOURCE given RESULT and FETCHED-URL."
  (cond
   ((eq command 'ffap-list-directory) (get-buffer-window "*Directory*" t))
   ;; File and URL handlers need not return the buffer they selected.
   ((not (eq source (window-buffer))) (selected-window))
   ;; Both FFAP and the browser can return the source buffer on a handoff.
   (fetched-url nil)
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
            (or (eq original 'find-file-at-point)
                (and (not noninteractive)
                     (or (eq command 'ffap-next-url)
                         (and (memq command '(ffap find-file-at-point))
                              (if ffap-require-prefix (not current-prefix-arg)
                                current-prefix-arg)
                              (memq ffap-file-finder '(find-file find-file-other-window)))))))
           ;; FFAP tests `called-interactively-p' for prefixes and mouse clicks.
           (visit (lambda () (apply #'funcall-interactively original arguments))))
      (if delegated (funcall visit)
        ;; Searches and mouse commands can obtain the URL inside VISIT.
        (let* ((fetch ffap-url-fetcher)
               fetched-url
               (ffap-url-fetcher
                (lambda (url)
                  (setq fetched-url t)
                  (let ((ffap-url-fetcher fetch)) (funcall fetch url)))))
          (emacsvox-speak--file-visit
           'ffap visit
           (when (memq command '(ffap-next ffap-next-url))
             '("No more files or URLs found" "No files or URLs found"))
           (lambda (result)
             (emacsvox-ffap--visit-window command source result fetched-url))))))))

(cl-loop
 for target in
 '(
   find-file-at-point ffap ffap-alternate-file ffap-alternate-file-other-window ffap-at-mouse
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
