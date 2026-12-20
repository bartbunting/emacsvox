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
(require 'emacsvox-advice-editing)
(require 'emacsvox-advice-input)
(require 'emacsvox-advice-completion)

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

(defun emacsvox-nxml--opening-name (position)
  "Get the name closed at POSITION with its explicit speech marks."
  (save-match-data
    (when (and (condition-case nil (nxml-scan-element-backward position t)
                 (nxml-scan-error nil))
               (eq xmltok-type 'start-tag))
      (let* ((start (1+ xmltok-start))
             (name (emacsvox--plain-yank-choice (buffer-substring start xmltok-name-end))))
        (emacsvox--protect-default-copies name (list start) name)
        name))))

(defun emacsvox-nxml--restore-name (start name)
  "Keep explicit masks and voices on the generated copy of NAME at START."
  (let ((end (+ start (length name))))
    (when (and (< end (point-max)) (eq (char-after end) ?>)
               (equal name (buffer-substring-no-properties start end)))
      (emacsvox--restore-inserted-masks start (emacsvox-aural--mask-passwords name))
      (emacsvox--restore-inserted-voices start end name))))

(defvar rng-open-elements)

(defun emacsvox-nxml--finish-name (exit start name choice status)
  "Keep NAME's marks when EXIT confirms CHOICE at START with STATUS.
An exact completion can insert only the final angle bracket."
  (prog1 (funcall exit choice status)
    (let* ((from (+ start 2)) (end (+ from (length name))))
      (when (and (eq status 'finished) (member choice (list name (concat "/" name)))
                 (<= (point-min) start end (point) (1+ end) (point-max))
                 (equal (concat "</" name ">")
                        (buffer-substring-no-properties start (1+ end))))
        (let ((input (buffer-substring from end)))
          (emacsvox-nxml--restore-name from name)
          (emacsvox-advice-completion--restore-typed-voices input from end))))))

(defun emacsvox-nxml--complete-name (original start)
  "Keep an end tag offered by ORIGINAL at START tied to its opening name.
The schema offers the name alone after </ and with a slash after <.
Supply the marked name for this call without changing the parser's stack."
  (let* ((top (car rng-open-elements))
         (name (and (consp top)
                    (or (= (point) (1+ start)) (eq (char-after (1+ start)) ?/))
                    (emacsvox-nxml--opening-name start))))
    (if (not (and name (object-intervals name)
                  (equal name (if (car top) (concat (car top) ":" (cdr top)) (cdr top)))))
        (funcall original start)
      (let* ((colon (length (car top)))
             (parts (if (car top)
                        (cons (substring name 0 colon) (substring name (1+ colon)))
                      (cons nil name)))
             (rng-open-elements (cons parts (cdr rng-open-elements)))
             (result (funcall original start))
             (exit (and result (plist-get (nthcdr 3 result) :exit-function))))
        (when exit
          (plist-put (nthcdr 3 result) :exit-function
                     (apply-partially #'emacsvox-nxml--finish-name exit start name)))
        result))))

(advice-add 'rng-complete-tag :around #'emacsvox-nxml--complete-name)
(advice-add 'rng-complete-end-tag :around #'emacsvox-nxml--complete-name)

(defun emacsvox-nxml--end-tag (start &optional split)
  "Restore the name in the generated end tag at START and any SPLIT copy."
  (when-let* ((name (emacsvox-nxml--opening-name start)))
    (emacsvox-nxml--restore-name (+ start 2) name)
    (when split (emacsvox-nxml--restore-name (1+ split) name))))

(defun emacsvox-nxml--finish (split)
  "Find the tag just inserted, before any new start tag at SPLIT."
  (save-excursion
    (when split (goto-char split) (skip-chars-backward " \t\n"))
    (save-match-data
      (when (and (eq (char-before) ?>) (search-backward "</" (pos-bol) t))
        (emacsvox-nxml--end-tag (point) split))))
  split)

(advice-add 'nxml-finish-element-1 :filter-return #'emacsvox-nxml--finish)

(defun emacsvox-nxml--balance (_layout)
  "Keep the speech marks on an inline or block end tag after point."
  (save-excursion
    (skip-chars-forward " \t\n")
    (when (looking-at-p "</")
      (emacsvox-nxml--end-tag (point)))))

(advice-add 'nxml-balanced-close-start-tag :after #'emacsvox-nxml--balance)

(defun emacsvox--advice-nxml-electric-slash-around (original &rest args)
  "Read what ORIGINAL inserts for ARGS, following any reindentation."
  (if (not (ems-interactive-p 'nxml-electric-slash))
      (apply original args)
    ;; Reindentation can leave the old column beyond the end of the buffer.
    (let ((start (point-marker)))
      (unwind-protect
          (prog1 (apply original args)
            (when (< start (point))
              (when (and (eq (char-before start) ?<) (eq (char-before) ?>)
                         (> (- (point) start) 2))
                (emacsvox-nxml--end-tag (1- start)))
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

(defun emacsvox-nxml--closed (backward)
  "Announce the end tag inserted after point or, for BACKWARD, before point."
  (save-excursion
    (save-match-data
      (if backward
          (search-backward "</" (pos-bol) t)
        (skip-chars-forward " \t\n"))
      (when (looking-at "</\\([^>]+\\)>")
        (emacsvox-aural-submit
         (concat "Closed " (emacsvox-aural-source-substring (match-beginning 1) (match-end 1)))
         :module 'nxml :occasion 'edit :facts '(:events (object-changed))
         :compatibility-actions (list (emacsvox-aural-compatibility-icon 'close-object)))))))

(emacsvox-nxml--define-after-advice
    (nxml-balanced-close-start-tag-block nxml-balanced-close-start-tag-inline)
    "Speak the closed element."
  (emacsvox-nxml--closed nil))

(emacsvox-nxml--define-after-advice
    (nxml-finish-element)
    "Speak the closed element."
  (emacsvox-nxml--closed t))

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
