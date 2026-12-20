;;; emacsvox-sdcv.el --- Speech-enable SDCV  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop sdcv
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
;; SDCV ==  Stardict  Dictionary Interface
;; This module sets up Emacsvox for use with sdcv.
;; You need to have  command-line sdcv installed.
;; You can install additional stardict dictionaries, see
;;  https://wiki.archlinux.org/index.php/sdcv
;; This module sets up Emacs module sdcv to use all the installed
;; dictionaries found on the system.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'let-alist)
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-advice-input)

;;;  Interactive Commands:

(defvar emacsvox-sdcv--advice nil
  "Current SDCV targets and their native advice functions.")
(setq emacsvox-sdcv--advice
      '((sdcv-region-or-word :filter-return emacsvox-sdcv--query)
        (sdcv-filter :filter-return emacsvox-sdcv--result)
        (sdcv-search-detail :around emacsvox-sdcv--search)))

(defvar sdcv-buffer-name)
(defvar sdcv-current-translate-object)

(defun emacsvox-sdcv--query (word)
  "Keep explicit masks and voices on the selected WORD for this lookup."
  (save-match-data
    (let ((bounds (if mark-active (cons (region-beginning) (region-end))
                    (bounds-of-thing-at-point 'word))))
      (if (and bounds (equal word (buffer-substring-no-properties (car bounds) (cdr bounds))))
          (let ((copy (emacsvox--plain-yank-choice
                       (buffer-substring (car bounds) (cdr bounds)))))
            (emacsvox--protect-default-copies word (list (car bounds)) copy)
            copy)
        word))))

(defun emacsvox-sdcv--result (text)
  "Carry the lookup's speech properties to whole copies in result TEXT."
  (let ((word sdcv-current-translate-object))
    (when (and (stringp word) (object-intervals word) (not (string-empty-p word)))
      (save-match-data
        (let ((value (emacsvox--plain-yank-choice word))
              (case-fold-search t)
              (pattern (concat (when (string-match-p "\\`\\w" word) "\\<")
                               (regexp-quote (substring-no-properties word))
                               (when (string-match-p "\\w\\'" word) "\\>")))
              (start 0))
          (setq text (copy-sequence text))
          (while (string-match pattern text start)
            (pcase-dolist (`(,from ,to ,props) (object-intervals value))
              (add-text-properties (+ (match-beginning 0) from)
                                   (+ (match-beginning 0) to) props text))
            (setq start (match-end 0)))))))
  text)

(defun emacsvox-sdcv--search (original &optional word)
  "Keep ORIGINAL's full lookup tied to WORD if a popup follows it."
  (let* ((before (get-buffer-process sdcv-buffer-name))
         (result (funcall original word))
         (query (or word sdcv-current-translate-object)))
    (when-let* ((process (get-buffer-process sdcv-buffer-name))
                ((not (eq process before)))
                (finish (process-sentinel process)))
      (set-process-sentinel
       process
       (lambda (proc event)
         (let ((sdcv-current-translate-object query))
           (funcall finish proc event)))))
    result))

(defun emacsvox-sdcv--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function) emacsvox-sdcv--advice))))

(defun emacsvox-sdcv--task-feedback ()
  "Announce completion of an SDCV search."
  (emacsvox-icon 'task-done))

(emacsvox-sdcv--register-after-group
 '(sdcv-search-input sdcv-search-input+ sdcv-search-pointer
   sdcv-search-pointer+)
 #'emacsvox-sdcv--task-feedback)

(defun emacsvox-sdcv--dictionary-feedback ()
  "Speak the selected SDCV dictionary."
  (emacsvox-speak-line)
  (emacsvox-icon 'large-movement))

(emacsvox-sdcv--register-after-group
 '(sdcv-previous-dictionary sdcv-next-dictionary)
 #'emacsvox-sdcv--dictionary-feedback)

(defun emacsvox-sdcv--line-feedback ()
  "Play the selection icon after SDCV line movement."
  (emacsvox-icon 'select-object))

(emacsvox-sdcv--register-after-group
 '(sdcv-next-line sdcv-prev-line)
 #'emacsvox-sdcv--line-feedback)

(defun emacsvox-sdcv--install-advice ()
  "Install native advice after SDCV loads."
  (dolist (entry emacsvox-sdcv--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'sdcv
  (emacsvox-sdcv--install-advice))

(defun emacsvox-sdcv-update-dictionary-list ()
  "Update sdcv dictionary lists if necessary by examining
/usr/share/sdcv/dict"
  
  (let ((installed
         (json-parse-string
          (shell-command-to-string "sdcv -jnl ")
          :object-type 'alist)))
    (setq sdcv-dictionary-simple-list
          (cl-loop
           for d across installed collect 
           (let-alist d  .name)))))

(defun emacsvox-sdcv-setup ()
  "Setup Emacsvox for SDCV."
  
  (emacsvox-sdcv-update-dictionary-list)
  (cl-loop
   for binding in
   '(
     ("n" sdcv-next-dictionary)
     ("p" sdcv-previous-dictionary))
   do
   (emacsvox-keymap-update sdcv-mode-map binding)))

(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(defun emacsvox--advice-sdcv-quit-around (original &rest arguments)
  "Read the destination when ORIGINAL with ARGUMENTS leaves SDCV."
  (if (not (ems-interactive-p 'sdcv-quit))
      (apply original arguments)
    (let ((source (window-buffer)))
      (prog1 (apply original arguments)
        (unless (eq source (window-buffer))
          (let ((emacsvox-aural-submission-module 'sdcv))
            (emacsvox-speak--destination 'close-object 'all)))))))

(advice-add 'sdcv-quit :around #'emacsvox--advice-sdcv-quit-around)

(when (bound-and-true-p sdcv-mode-map)
  (emacsvox-sdcv-setup))

(provide 'emacsvox-sdcv)

;;; emacsvox-sdcv.el ends here
