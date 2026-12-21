;;; emacsvox-nov.el --- Speech-enable NOV  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop nov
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
;; NOV == Yet Another EPub Reader 
;; Package nov.el is an alternative to Emacsvox's built-in EPub
;; reader.
;; This module speech-enables nov.el
;; In addition, opening an epub using nov results in
;; directory-specific settings being loaded from file
;; @var{emacsvox-speak-directory-settings} ---
;;  That file can set book-specific settings such as speech-rate and
;; punctuation-mode among others.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(declare-function emacsvox-speak--buffer "emacsvox-speak" (arg &optional icon))
(defvar nov-documents-index)
(defvar nov-history)

;;;  Interactive Commands:

(defvar emacsvox-nov--advice nil
  "Current Nov targets and their native advice functions.")
(setq emacsvox-nov--advice nil)

(defun emacsvox-nov--open-feedback (&optional from-point)
  "Read the new document from the link target when FROM-POINT is non-nil."
  (emacsvox-speak--buffer (and from-point 1) 'open-object))

(defun emacsvox-nov--scroll-feedback ()
  "Read the visible page with its scroll cue."
  (emacsvox-aural--submit-passage (emacsvox-get-window-contents) 'scroll))

(defun emacsvox-nov--navigate (command original arguments)
  "Read the destination after ORIGINAL handles COMMAND with ARGUMENTS."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let ((book (current-buffer))
          (index nov-documents-index)
          (history nov-history)
          (start (window-start)))
      (prog1 (apply original arguments)
        (cond
         ((memq command '(nov-display-metadata nov-goto-toc))
          (emacsvox-nov--open-feedback))
         ((not (eq book (current-buffer))) nil)
         ((eq command 'nov-browse-url)
          ;; Internal links record a visit even within the same chapter.
          ;; An external browser owns its feedback.
          (unless (eq history nov-history)
            (emacsvox-nov--open-feedback t)))
         ((memq command '(nov-scroll-up nov-scroll-down))
          ;; Nov can leave point at the end of a chapter before Emacs
          ;; has displayed its last page.
          (when (and (/= index nov-documents-index)
                     (not (pos-visible-in-window-p)))
            (let ((executing-kbd-macro nil)) (redisplay t)))
          (when (or (/= index nov-documents-index) (/= start (window-start)))
            (emacsvox-nov--scroll-feedback)))
         ((/= index nov-documents-index)
          (emacsvox-nov--open-feedback)))))))

(dolist (command '(nov-browse-url nov-display-metadata nov-goto-toc
                   nov-next-document nov-previous-document
                   nov-scroll-up nov-scroll-down))
  (let ((function (intern (format "emacsvox--advice-%s-around" command))))
    (eval
     `(defun ,function (original &rest arguments)
        ,(format "Read the destination of `%s'." command)
        (emacsvox-nov--navigate ',command original arguments)))
    (push (list command :around function) emacsvox-nov--advice)))

(defvar emacsvox--message-presenter)
(declare-function emacsvox--observe-choice-copy "emacsvox-advice-editing")
(declare-function emacsvox--present-copy "emacsvox-advice-editing")

(defun emacsvox--advice-nov-copy-url-around (original &rest arguments)
  "Read the URL saved by ORIGINAL with ARGUMENTS, including a filtered copy."
  (if (not (ems-interactive-p 'nov-copy-url))
      (apply original arguments)
    (require 'emacsvox-advice-editing)
    (let* ((outer emacsvox--message-presenter)
           (emacsvox--message-presenter
            (lambda (args result)
              ;; Nov echoes the link even when the copy was declined.
              (or (and (equal (car args) "%s")
                       (stringp (cadr args))
                       (equal (cadr args) (get-text-property (point) 'shr-url)))
                  (and outer (funcall outer args result)))))
           (copy (emacsvox--observe-choice-copy original arguments t)))
      (when (cdr copy) (emacsvox--present-copy 'nov (cdr copy)))
      (car copy))))

(push '(nov-copy-url :around emacsvox--advice-nov-copy-url-around)
      emacsvox-nov--advice)

(defun emacsvox-nov--install-advice ()
  "Install native advice after Nov loads."
  (dolist (entry emacsvox-nov--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'nov
  (emacsvox-nov--install-advice))

;;; Mode Hook:

(defun emacsvox-nov-mode-hook ()
  "Load directory-specific speech settings."
  
  (emacsvox-speak-load-directory-settings default-directory))

(add-hook 'nov-mode-hook #'emacsvox-nov-mode-hook)

(provide 'emacsvox-nov)

;;; emacsvox-nov.el ends here
