;;; emacsvox-rg.el --- Speech-enable RG  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop rg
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
;; RG ==  Emacs front-end to ripgrep (rg).

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-source)
(require 'rg "rg" 'no-error)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(defvar rg-cur-search)
(defvar rg-hit-count)
(defvar rg-group-result)
(declare-function rg-search-full-command "rg-result")
(declare-function rg-search-p "rg-result")

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (rg-context-face voice-bolden)
   (rg-error-face voice-animate)
   (rg-file-tag-face voice-smoothen)
   (rg-filename-face voice-annotate)
   (rg-info-face voice-monotone-extra)
   (rg-line-number-face voice-lighten)
   (rg-literal-face voice-monotone)
   (rg-match-face voice-lighten)
   (rg-match-position-face voice-lighten)
   (rg-regexp-face voice-monotone)
   (rg-toggle-off-face voice-smoothen)
   (rg-toggle-on-face voice-brighten)
   (rg-warning-face voice-animate)
   ))

;;;  Interactive Commands:

;; The compilation sentinel owns the result, including searches rerun
;; from the results buffer.  The initiating command only starts a process.
(defun emacsvox-rg--empty-search-p ()
  "Return non-nil for a generated search without hits.
A command edited at the confirmation prompt can use other exit codes."
  (and (bound-and-true-p rg-cur-search)
       (fboundp 'rg-search-p) (rg-search-p rg-cur-search)
       (fboundp 'rg-search-full-command)
       (eq (bound-and-true-p rg-hit-count) 0)
       (not (rg-search-full-command rg-cur-search))))

(defun emacsvox-rg--group-name ()
  "Read the filename above the first match, using its displayed text."
  (when (bound-and-true-p rg-group-result)
    (save-excursion
      (when (and (zerop (forward-line -1)) (get-text-property (point) 'rg-file-message))
        ;; Both output formats give the File tag a separate property.
        (let ((end (pos-eol)))
          (goto-char (next-single-property-change (point) 'rg-file-message nil end))
          (when (eq (char-after) ?\s) (forward-char))
          (when (< (point) end) (emacsvox-aural-source-substring (point) end)))))))

(defun emacsvox-rg--file-around (original n)
  "Read the file and match reached by ORIGINAL with count N."
  (let ((step (cond ((ems-interactive-p 'rg-next-file) n)
                    ((ems-interactive-p 'rg-prev-file) (- n))))
        (start (pos-bol)))
    (prog1 (funcall original n)
      (when step
        (cond
         ((/= start (pos-bol))
          (let ((emacsvox-aural-submission-module 'rg)
                (emacsvox-aural-submission-facts '(:events (focus-entered))))
            (emacsvox-speak--present-physical-line
             nil (list (emacsvox-aural-compatibility-icon 'select-object))
             (list 'rg-match (pos-bol)) nil (emacsvox-rg--group-name))))
         ((not (zerop step))
          (emacsvox-aural-submit
           (cond ((eq (bound-and-true-p rg-hit-count) 0) "No matches")
                 ((> step 0) "No next file")
                 (t "No previous file"))
           :module 'rg :occasion 'navigation :facts '(:events (operation-failed)))))))))

(defun emacsvox-rg--save-around (original &rest args)
  "Confirm the results buffer that ORIGINAL renames with ARGS."
  (if (not (and (or (ems-interactive-p 'rg-save-search)
                    (ems-interactive-p 'rg-save-search-as-name))
                (fboundp 'rg-get-rename-target)))
      (apply original args)
    ;; The search can be saved from another window.  Capture rg's choice
    ;; without evaluating a custom buffer name function a second time.
    (let ((choose (symbol-function 'rg-get-rename-target)) buffer name)
      (prog1
          (cl-letf (((symbol-function 'rg-get-rename-target)
                     (lambda ()
                       (setq buffer (funcall choose)
                             name (and buffer (buffer-name buffer)))
                       buffer)))
            (apply original args))
        (when (and (buffer-live-p buffer) (not (equal name (buffer-name buffer))))
          (with-current-buffer buffer
            (emacsvox-aural-submit
             (propertize (emacsvox-aural--feedback-buffer-name)
                         emacsvox-aural-object-property 'rg-results)
             :module 'rg :occasion 'state-change :facts '(:events (object-changed))
             :compatibility-actions (list (emacsvox-aural-compatibility-icon 'select-object))
             :delivery-policy 'replaceable :replacement-key 'speaker
             :interruption-policy 'lane)))))))

(defconst emacsvox-rg--advice
  '((rg-next-file :around emacsvox-rg--file-around)
    (rg-prev-file :around emacsvox-rg--file-around)
    (rg-save-search-as-name :around emacsvox-rg--save-around)
    (rg-save-search :around emacsvox-rg--save-around))
  "Current rg targets and their native advice functions.")

(defun emacsvox-rg--install-advice ()
  "Install native advice after rg loads."
  (dolist (entry emacsvox-rg--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'rg
  (emacsvox-rg--install-advice))

(provide 'emacsvox-rg)

;;; emacsvox-rg.el ends here
