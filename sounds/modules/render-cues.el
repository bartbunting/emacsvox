;;; render-cues.el --- Render the bundled feedback recordings -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Run Emacs -Q --batch -l sounds/modules/render-cues.el to regenerate the
;; recordings.  Reuse the recipes in sox-gen.el without starting a player.

;;; Code:

(require 'cl-lib)

(unless noninteractive (error "Render the recordings in batch Emacs"))

(let* ((directory (file-name-directory load-file-name))
       (root (expand-file-name "../.." directory))
       (process-environment (cons "OMP_NUM_THREADS=1" process-environment)))
  (setenv "TTS_PROGRAM" (expand-file-name "servers/log-null" root))
  (load (expand-file-name "lisp/emacsvox-preamble.el" root) nil t t)
  (load (expand-file-name "lisp/aural/sox-gen.el" root) nil t t)
  (cl-flet
      ((render (name function &rest args)
         (let* ((file (expand-file-name (concat name ".ogg") directory))
                (command (cl-letf (((symbol-function 'sox-gen-cmd) #'identity))
                           (apply function args)))
                (effects (split-string command)))
           (unless (equal (seq-take effects 2) '("-q" "-n"))
             (error "Expected a synthesized cue for %s" name))
           (make-directory (file-name-directory file) t)
           (with-temp-buffer
             ;; Repeatable mode fixes the pluck seed and Ogg stream serial.
             (unless (zerop (apply #'call-process "sox" nil t nil
                                   "-R" "-q" "-n" "-r" "44100" "-C" "8"
                                   file (cddr effects)))
               (error "Cannot render %s: %s" name (buffer-string)))))))
    (render "windows/window-left" #'sox-multiwindow)
    (render "windows/window-right" #'sox-multiwindow t)
    (render "windows/window-left-half" #'sox-multiwindow nil 2 "pluck")
    (render "windows/window-right-half" #'sox-multiwindow t 2 "pluck")
    (render "windows/window-top" #'sox-multiwindow nil 2)
    (render "windows/window-bottom" #'sox-multiwindow nil 1.3)
    (render "windows/window-top-left" #'sox-multiwindow nil 2.5)
    (render "windows/window-top-right" #'sox-multiwindow t 2.5)
    (render "windows/window-bottom-left" #'sox-multiwindow nil 0.9)
    (render "windows/window-bottom-right" #'sox-multiwindow t 0.9)
    (render "core/visual-line-local" #'sox-chime 2 2)
    (render "core/reminder-chime" #'sox-tones)
    (render "core/table-blank" #'sox-sin 0.1 400)
    (render "eww/eww-page" #'sox-sin 0.5 "%-2:%-1" "fade h .1 .5 .4 gain -8")))

;;; render-cues.el ends here
