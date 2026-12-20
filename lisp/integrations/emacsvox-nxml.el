;;; emacsvox-nxml.el --- Speech enable nxml mode  -*- lexical-binding: t; -*-

;; Copyright (c) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, nxml streaming media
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
;; nxml-mode is a new XML mode for emacs by James Clark.
;;  Package nxml is available from the Emacs package archive.
;;; Code:

;;; Dependencies and declarations:

(require 'emacsvox-preamble)
(require 'nxml-mode)
(require 'emacsvox-aural-submission)

;;;  voice locking 
(voice-setup-add-map
 '(
   (nxml-attribute-colon voice-monotone-extra)
   (nxml-attribute-local-name voice-animate)
   (nxml-attribute-prefix voice-monotone-medium)
   (nxml-attribute-value-delimiter voice-smoothen)
   (nxml-attribute-value voice-lighten)
   (nxml-cdata-section-CDATA voice-animate-extra)
   (nxml-cdata-section-content  voice-monotone-extra)
   (nxml-cdata-section-delimiter voice-monotone-medium)
   (nxml-char-ref-delimiter voice-smoothen)
   (nxml-char-ref-number voice-animate-medium)
   (nxml-comment-content voice-monotone-extra)
   (nxml-comment-delimiter  voice-smoothen-medium)
   (nxml-delimited-data voice-animate-medium)
   (nxml-delimiter voice-bolden-medium)
   (nxml-element-colon voice-monotone-extra)
   (nxml-element-local-name voice-bolden)
   (nxml-element-prefix voice-monotone-medium)
   (nxml-entity-ref-delimiter voice-smoothen)
   (nxml-entity-ref-name  voice-lighten-medium)
   (nxml-hash  voice-monotone-extra)
   (nxml-markup-declaration-delimiter  voice-smoothen)
   (nxml-name  voice-animate-extra)
   (nxml-namespace-attribute-colon  voice-monotone-extra)
   (nxml-namespace-attribute-prefix  voice-animate)
   (nxml-namespace-attribute-value-delimiter  voice-smoothen)
   (nxml-namespace-attribute-value  voice-lighten)
   (nxml-namespace-attribute-xmlns  voice-smoothen-extra)
   (nxml-processing-instruction-content  voice-animate)
   (nxml-processing-instruction-delimiter  voice-lighten-extra)
   (nxml-processing-instruction-target  voice-animate-extra)
   (nxml-prolog-keyword  voice-animate-extra)
   (nxml-prolog-literal-content  voice-monotone-medium)
   (nxml-prolog-literal-delimiter  voice-monotone-extra)
   (nxml-ref  voice-animate-medium)
   (nxml-tag-delimiter  voice-smoothen)
   (nxml-tag-slash  voice-smoothen-medium)
   (rng-error  voice-bolden-and-animate)

   ;; the following are for emacs 23

   (nxml-attribute-colon voice-monotone-extra)
   (nxml-attribute-local-name voice-animate)
   (nxml-attribute-prefix voice-monotone-medium)
   (nxml-attribute-value-delimiter voice-smoothen)
   (nxml-attribute-value voice-lighten)
   (nxml-cdata-section-CDATA voice-animate-extra)
   (nxml-cdata-section-content  voice-monotone-extra)
   (nxml-cdata-section-delimiter voice-monotone-medium)
   (nxml-char-ref-delimiter voice-smoothen)
   (nxml-char-ref-number voice-animate-medium)
   (nxml-comment-content voice-monotone-extra)
   (nxml-comment-delimiter  voice-smoothen-medium)
   (nxml-delimited-data voice-animate-medium)
   (nxml-delimiter voice-bolden-medium)
   (nxml-element-colon voice-monotone-extra)
   (nxml-element-local-name voice-bolden)
   (nxml-element-prefix voice-monotone-medium)
   (nxml-entity-ref-delimiter voice-smoothen)
   (nxml-entity-ref-name voice-lighten-medium)
   (nxml-hash voice-monotone-extra)
   (nxml-markup-declaration-delimiter voice-smoothen)
   (nxml-name voice-animate-extra)
   (nxml-namespace-attribute-colon voice-monotone-extra)
   (nxml-namespace-attribute-prefix voice-animate)
   (nxml-namespace-attribute-value-delimiter voice-smoothen)
   (nxml-namespace-attribute-value voice-lighten)
   (nxml-namespace-attribute-xmlns voice-smoothen-extra)
   (nxml-processing-instruction-content voice-animate)
   (nxml-processing-instruction-delimiter voice-lighten-extra)
   (nxml-processing-instruction-target voice-animate-extra)
   (nxml-prolog-keyword voice-animate-extra)
   (nxml-prolog-literal-content voice-monotone-medium)
   (nxml-prolog-literal-delimiter voice-monotone-extra)
   (nxml-ref voice-animate-medium)
   (nxml-tag-delimiter voice-smoothen)
   (nxml-tag-slash voice-smoothen-medium)
   (rng-error voice-bolden-and-animate)))

;;;  pronunciations 
(cl-declaim (special
             emacsvox-pronounce-xml-ns))

;; nxml mode inherits from xml mode
(emacsvox-pronounce-augment
 'xml-mode
 emacsvox-pronounce-xml-ns)
(emacsvox-pronounce-add-super 'xml-mode 'nxml-mode)

;;;  Advice interactive commands

(defun emacsvox--advice-nxml-electric-slash-around (original &rest args)
  "Read what ORIGINAL inserts for ARGS, following any reindentation."
  (if (not (ems-interactive-p 'nxml-electric-slash))
      (apply original args)
    ;; Reindentation can leave the old column beyond the end of the buffer.
    (let ((start (point-marker)))
      (unwind-protect
          (prog1 (apply original args)
            (when (< start (point))
              (emacsvox-aural-submit
               (emacsvox-aural-source-substring (marker-position start) (point))
               :module 'nxml :occasion 'edit :facts '(:events (object-changed))
               :compatibility-actions
               (when (eq (char-before) ?>)
                 (list (emacsvox-aural-compatibility-icon 'close-object 'after))))))
        (set-marker start nil)))))

(advice-add 'nxml-electric-slash :around
            #'emacsvox--advice-nxml-electric-slash-around)

(defun emacsvox--advice-nxml-complete-around (orig-fun &rest args)
  "Speak."
  (if (ems-interactive-p 'nxml-complete)
      (let ((start (point))
            result)
        (setq result (apply orig-fun args))
        (emacsvox-speak-region start (point))
        result)
    (apply orig-fun args)))

(advice-add 'nxml-complete :around
            #'emacsvox--advice-nxml-complete-around)

(defun emacsvox--advice-nxml-insert-xml-declaration-after (&rest _)
  "Speak."
  (when (ems-interactive-p 'nxml-insert-xml-declaration)
    (emacsvox-speak-line)))

(advice-add 'nxml-insert-xml-declaration :after
            #'emacsvox--advice-nxml-insert-xml-declaration-after)

(defmacro emacsvox-nxml--define-after-advice
    (targets docstring &rest body)
  "Define native after advice for TARGETS using DOCSTRING and BODY."
  (declare (indent 2) (debug (sexp stringp body)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-after" target))))
            `(progn
               (defun ,function (&rest _)
                 ,docstring
                 (when (ems-interactive-p ',target)
                   ,@body))
               (advice-add ',target :after #',function))))
        targets)))

(emacsvox-nxml--define-after-advice
    (nxml-backward-up-element
     nxml-forward-balanced-item
     nxml-up-element
     nxml-forward-paragraph
     nxml-backward-paragraph
     nxml-forward-element
     nxml-backward-element)
    "Speak the destination."
  (emacsvox-icon 'large-movement)
  (emacsvox-speak-line))

(emacsvox-nxml--define-after-advice
    (nxml-balanced-close-start-tag-block
     nxml-finish-element
     nxml-balanced-close-start-tag-inline)
    "Speak the closed element."
  (emacsvox-icon 'close-object)
  (tts-speak
   (format "Closed %s" (xmltok-start-tag-qname))))

;;;  speech enable outliner 

(emacsvox-nxml--define-after-advice
    (nxml-hide-all-text-content
     nxml-hide-direct-text-content
     nxml-hide-other
     nxml-hide-subheadings
     nxml-hide-text-content)
    "Announce hidden outline content."
  (emacsvox-icon 'close-object)
  (emacsvox-speak-line))

(emacsvox-nxml--define-after-advice
    (nxml-show
     nxml-show-all
     nxml-show-direct-subheadings
     nxml-show-direct-text-content
     nxml-show-subheadings)
    "Announce exposed outline content."
  (emacsvox-icon 'open-object)
  (emacsvox-speak-line))

;;;  Outline summarizer:

(defun emacsvox-nxml-summarize-outline ()
  "Intelligent spoken display of current outline entry."
  (interactive)
  
  (cond
   ((get-text-property (point) 'nxml-outline-state)
    (let (o-open o-close)
      (save-excursion
        (setq o-open (car (overlays-at (point))))
        (forward-line 1)
        (beginning-of-line)
        (forward-char -2)
        (setq o-close (car (overlays-at (point))))
        (tts-speak (concat
                    (overlay-get  o-open 'display)
                    (overlay-get o-close 'display)))))
    (emacsvox-icon 'ellipses))
   (t (message "Not on a hidden outline"))))

(provide 'emacsvox-nxml)

;;; emacsvox-nxml.el ends here
