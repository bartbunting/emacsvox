;;; emacsvox-yasnippet.el --- YASNIPPET  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop yasnippet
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
;; YASNIPPET ==  Template based editing using snippets.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)

;;;  Map personalities:

(voice-setup-add-map '((yas-field-highlight-face voice-animate)))

;;;  Advice interactive commands:

(defvar yas-before-expand-snippet-hook)
(declare-function yas-current-field "yasnippet" ())

(defvar emacsvox-yasnippet--active nil
  "Non-nil while the outer snippet command owns feedback.")

(defun emacsvox-yasnippet--present (expanded field)
  "Read the destination after an expansion or a move.
EXPANDED indicates an edit.  FIELD means point reached a new field."
  (let ((emacsvox-aural-submission-module 'yasnippet)
        (emacsvox-aural-submission-occasion
         (cond ((not expanded) 'navigation) (field 'state-change) (t 'edit)))
        (emacsvox-aural-submission-facts
         (append (when field '(:role field))
                 (cond
                  ((and expanded field) '(:events (object-changed focus-entered)))
                  (expanded '(:events (object-changed)))
                  (t '(:events (focus-entered)))))))
    (emacsvox-speak--present-physical-line
     nil (list (emacsvox-aural-compatibility-icon 'select-object))
     (list 'yasnippet 'position (point)))))

(defun emacsvox-yasnippet--around (target original args)
  "Call ORIGINAL with ARGS and present the result of TARGET once."
  (if (or emacsvox-yasnippet--active
          (and (eq target 'yas-insert-snippet) (not (ems-interactive-p target))))
      (apply original args)
    (let* ((emacsvox-yasnippet--active t)
           (source (current-buffer))
           (before (yas-current-field))
           expanded
           ;; A fallback can edit text and return success without expanding.
           (yas-before-expand-snippet-hook
            (cons (lambda () (setq expanded t)) yas-before-expand-snippet-hook)))
      (prog1 (apply original args)
        (when (and (eq source (current-buffer))
                   (or expanded
                       (and before (memq target '(yas-prev-field yas-next-field
                                                  yas-next-field-or-maybe-expand)))))
          ;; The old overlay can remain until the post-command hook on exit.
          (let ((field (yas-current-field))
                (emacsvox-show-point (or emacsvox-show-point
                                         (not (eq target 'yas-insert-snippet)))))
            (emacsvox-yasnippet--present expanded (and field (not (eq before field))))))))))

(defconst emacsvox-yasnippet--advice-targets
  '(yas-prev-field yas-expand yas-next-field yas-next-field-or-maybe-expand
    yas-insert-snippet)
  "Snippet commands with destination feedback.")

(dolist (target emacsvox-yasnippet--advice-targets)
  (let ((function (intern (format "emacsvox--advice-%s-around" target))))
    (eval
     `(defun ,function (original &rest args)
        ,(format "Report the destination of `%s'." target)
        (emacsvox-yasnippet--around ',target original args)))))

(defun emacsvox-yasnippet--install-advice ()
  "Install advice after the optional Yasnippet package loads."
  (dolist (target emacsvox-yasnippet--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (when (and (fboundp target) (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox)))))))

(with-eval-after-load 'yasnippet
  (emacsvox-yasnippet--install-advice))

(provide 'emacsvox-yasnippet)

;;; emacsvox-yasnippet.el ends here
