;;; emacsvox-view.el --- Speech enable View mode - -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1996 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs, view-mode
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
;; Provide additional advice to view-mode
;;; Code:

;;;  requires
(require 'emacsvox-preamble)
(require 'view)

;;;   Setup view mode to work with emacsvox

;; restore emacsvox keybindings:
(cl-declaim (special emacsvox-prefix))

(defvar-local emacsvox-view--enabled-outline nil
  "Non-nil while View owns the current Outline activation.")

(defun emacsvox-view--release-outline ()
  "Keep an independent change to Outline mode when leaving View."
  (setq emacsvox-view--enabled-outline nil)
  (remove-hook 'outline-minor-mode-hook #'emacsvox-view--release-outline t))

(defun emacsvox-view--setup ()
  "Load reading settings on entry and restore Outline on exit."
  (cond
   (view-mode
    (emacsvox-speak-load-directory-settings)
    (unless (bound-and-true-p outline-minor-mode)
      (outline-minor-mode 1)
      (setq emacsvox-view--enabled-outline t)
      (add-hook 'outline-minor-mode-hook #'emacsvox-view--release-outline nil t)))
   (emacsvox-view--enabled-outline
    (emacsvox-view--release-outline)
    (outline-minor-mode -1))))

(add-hook 'view-mode-hook #'emacsvox-view--setup 'at-end)

;;;  additional interactive commands

;;;###autoload
(defun emacsvox-view-line-to-top ()
  "Move the current line to the top of the window and speak it."
  (interactive)
  (recenter 0)
  (emacsvox-speak-line)
  (emacsvox-icon 'select-object))

;;;  Advise additional interactive commands:

(defvar emacsvox--message-presenter)
(defvar ems--message-filter)
(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status")
(declare-function emacsvox--help-page-state "emacsvox-advice-help")
(declare-function emacsvox--help-page-window "emacsvox-advice-help")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-view--toggle (original &rest args)
  "Speak one result for an interactive View toggle by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'view-mode))
      (apply original args)
    (let ((before view-mode) (outer emacsvox--message-presenter))
      (prog1
          (let ((emacsvox--message-presenter
                 (lambda (arguments text)
                   (or (and outer (funcall outer arguments text))
                       (member text '("View mode enabled in current buffer"
                                      "View mode disabled in current buffer"))))))
            (apply original args))
        (unless (eq before view-mode)
          (emacsvox-speak--echo-result
           'view
           (if view-mode
               (substitute-command-keys "Entered view mode. Press \\[View-exit] to exit")
             "Exited view mode")
           nil 'state-change (if view-mode 'open-object 'close-object)))))))

(advice-add 'view-mode :around #'emacsvox-view--toggle '((name . emacsvox)))

(defun emacsvox-view--visit (target icon original &rest args)
  "Cue TARGET with ICON only when ORIGINAL changes the view.
Keep ARGS and the original result, including a refusal to quit."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((window (selected-window)) (buffer (window-buffer)) (mode view-mode))
      (prog1 (apply original args)
        (unless (and (eq window (selected-window)) (eq buffer (window-buffer))
                     (eq mode view-mode))
          (emacsvox-speak--destination icon))))))

(dolist (group
         '((close-object View-exit View-leave View-exit-and-edit View-kill-and-leave
                         View-quit-all View-quit)
           (open-object view-buffer view-buffer-other-frame view-buffer-other-window
                        view-emacs-FAQ view-emacs-debugging view-emacs-problems
                        view-emacs-todo view-external-packages view-file view-file-other-frame
                        view-file-other-window view-hello-file)))
  (dolist (target (cdr group))
    (advice-add target :around (apply-partially #'emacsvox-view--visit target (car group))
                '((name . emacsvox)))))

(defun emacsvox-view--lossage (original &rest args)
  "Identify the Help window displayed by ORIGINAL with ARGS.
Leave keyboard focus in the original window when Help does."
  (if (not (ems-interactive-p 'view-lossage))
      (apply original args)
    (let* ((name (help-buffer)) (before (emacsvox--help-page-state name)))
      (prog1 (apply original args)
        (when-let* ((window (emacsvox--help-page-window name before)))
          (with-selected-window window (emacsvox-speak--destination 'open-object)))))))

(advice-add 'view-lossage :around #'emacsvox-view--lossage '((name . emacsvox)))

(defun emacsvox-view--line (target original &rest args)
  "Read the line reached by TARGET with the actual line number for a jump.
A search miss can return normally.  Check the mark as well as point
because a search from the start can match the current line.  Keep
ORIGINAL's return value and ARGS."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((position (point)) (ring mark-ring) (mark (mark t))
          (number (eq target 'View-goto-line))
          (search (not (memq target '(View-goto-line View-back-to-mark)))))
      (prog1 (apply original args)
        (when (or (/= position (point))
                  (and search (or (not (eq ring mark-ring)) (not (equal mark (mark t))))))
          (let ((emacsvox-show-point (or (not number) emacsvox-show-point))
                (icon (if search 'search-hit 'large-movement))
                (lead (when number
                        (propertize (format "line %d" (line-number-at-pos))
                                    'personality 'voice-annotate))))
            (emacsvox-aural-call-with-submission
             #'emacsvox-speak--present-physical-line
             :arguments (list nil (list (emacsvox-aural-compatibility-icon icon)) nil nil lead)
             :module 'view :occasion 'navigation :facts '(:events (focus-entered)))))))))

(dolist (target '(View-search-regexp-forward View-search-regexp-backward
                  View-search-last-regexp-backward View-search-last-regexp-forward
                  View-back-to-mark View-goto-line))
  (advice-add target :around (apply-partially #'emacsvox-view--line target)
              '((name . emacsvox))))

(defun emacsvox-view--scroll (target original &rest args)
  "Read the page actually shown by TARGET, preserving the window layout.
ORIGINAL may exit View at the end of the buffer.  Keep ARGS and the
return value and never read the restored buffer as another page."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((buffer (current-buffer)) (window (selected-window)) (mode view-mode)
           (start (window-start)) (offset (window-vscroll nil t))
           (position (point)) (revision (buffer-chars-modified-tick))
           (outer emacsvox--message-presenter) notice
           (emacsvox--message-presenter
            (lambda (arguments text)
              (or (and outer (funcall outer arguments text))
                  (when (and (member (car arguments)
                                     '("End of buffer" "End of buffer.  Type %s to quit viewing."))
                             (/= start (window-start))
                             emacsvox-speak-messages (not inhibit-message)
                             (stringp text)
                             (not (and (bound-and-true-p ems--message-filter)
                                       (string-match-p ems--message-filter text))))
                    (setq notice text))))))
      (prog1 (apply original args)
        (cond
         ((or (not (eq window (selected-window))) (not (eq buffer (window-buffer)))
              (and mode (not view-mode)))
          (emacsvox-speak--destination 'close-object))
         ((or (/= start (window-start)) (/= offset (window-vscroll nil t))
              (/= revision (buffer-chars-modified-tick))
              (and (memq target '(View-goto-percent View-scroll-to-buffer-end))
                   (/= position (point))))
          (emacsvox-aural--submit-passage
           (concat (emacsvox-get-window-contents) (and notice (concat "\n" notice)))
           (if (eq target 'View-scroll-to-buffer-end) 'large-movement 'scroll))))))))

(dolist (target '(View-scroll-half-page-backward View-scroll-half-page-forward
                  View-scroll-line-backward View-scroll-line-forward
                  View-scroll-page-backward View-scroll-page-forward
                  View-scroll-page-backward-set-page-size View-scroll-page-forward-set-page-size
                  View-revert-buffer-scroll-page-forward View-scroll-to-buffer-end View-goto-percent))
  (advice-add target :around (apply-partially #'emacsvox-view--scroll target)
              '((name . emacsvox))))

;;;  bind convenience keys

(defun emacsvox-view-setup-keys()
  "Setup emacsvox convenience keys"
  
  (cl-loop
   for  b in
   '(
     ("," emacsvox-speak-current-window)
     ("C-j" emacsvox-hide-speak-block-sans-prefix)
     ("M-d" emacsvox-pronounce-dispatch)
     ("M-n" outline-next-visible-heading)
     ("M-p" outline-previous-visible-heading)
     ("[" backward-page)
     ("]" forward-page)
     ("b" backward-word)
     ("c" emacsvox-speak-char)
     ("d" scroll-down)
     ("f" forward-word)
     ("h" left-char)
     ("j" next-line)
     ("k" previous-line)
     ("l" right-char)
     ("w" emacsvox-speak-word)
     )
   do
   (emacsvox-keymap-update view-mode-map b))
  ;; Preserve the shared major mode map.  View's native Space command
  ;; also handles the last page and the optional automatic exit.
  (unless (lookup-key view-mode-map emacsvox-prefix)
    (define-key view-mode-map emacsvox-prefix 'emacsvox-keymap))
  (cl-loop
   for i from 0 to 9
   do
   (define-key view-mode-map (format "%s" i) 'tts-set-predefined-rate)))

(emacsvox-view-setup-keys)

(provide  'emacsvox-view)

;;; emacsvox-view.el ends here
