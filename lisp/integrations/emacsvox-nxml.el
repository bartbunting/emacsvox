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
(require 'emacsvox-input-protection)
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

(defun emacsvox-nxml--overlay (pos category)
  "Find the nXML overlay of CATEGORY at POS."
  (cl-find-if (lambda (o) (eq (overlay-get o 'category) category))
              (overlays-at pos)))

(defun emacsvox-nxml--outline-heading ()
  "Read the displayed element and title on either part of a folded heading.
nXML shows the element name on the opening bracket.  A hidden span
connects it to the title, which can start on another source line."
  (save-match-data
    (save-excursion
      (beginning-of-line)
      (skip-chars-forward " \t" (pos-eol))
      (when-let* (((get-char-property (point) 'nxml-outline-display))
                  (tag (if (get-text-property (point) 'nxml-outline-state)
                           (point)
                         (when-let* ((end (previous-single-property-change
                                           (point) 'nxml-outline-state)))
                           (1- end))))
                  ((and (<= (point-min) tag) (not (invisible-p tag))
                        (get-text-property tag 'nxml-outline-state)))
                  (display (get-char-property tag 'display))
                  ((and (stringp display)
                        (string-match "^ *<[-+]\\([^>]+\\)>$" display)))
                  (name (match-string-no-properties 1 display))
                  (from (1+ tag))
                  (to (+ from (length name)))
                  ((and (<= to (point-max))
                        (equal name (buffer-substring-no-properties from to))))
                  (element (emacsvox-aural-source-substring from to)))
        ;; The letters are visible in the replacement on the bracket.
        ;; Keep their other properties and the title's own visibility.
        (remove-list-of-text-properties
         0 (length element) (list 'invisible emacsvox-aural-source-invisible-property)
         element)
        (if-let* ((gap (emacsvox-nxml--overlay from 'nxml-outline-display-hide))
                  (start (overlay-end gap))
                  ((<= to start (point-max)))
                  (heading (emacsvox-nxml--overlay start 'nxml-outline-display-heading)))
            (when (or (>= tag (pos-bol)) (<= (pos-bol) start (pos-eol)))
              (concat element " " (emacsvox-aural-source-substring
                                   start (min (overlay-end heading) (point-max)))))
          ;; An empty title has no heading overlay.
          (and (>= tag (pos-bol)) element))))))

(defun emacsvox-nxml--present-heading (heading icon)
  "Present HEADING with its fold or review ICON."
  (emacsvox-aural-submit
   heading :module 'nxml :occasion 'navigation
   :facts '(:role heading :visibility folded :states (folded))
   :compatibility-actions (when icon (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-nxml--line (original &rest args)
  "Read a full folded heading or delegate the requested range to ORIGINAL."
  (if-let* (((and (derived-mode-p 'nxml-mode) (not (car args))
                  (not (bound-and-true-p emacsvox-speak-line-column-filter))))
            (heading (emacsvox-nxml--outline-heading)))
      (emacsvox-nxml--present-heading heading 'ellipses)
    (apply original args)))

(advice-add 'emacsvox-speak-line :around #'emacsvox-nxml--line)

(defun emacsvox-nxml--outline-states ()
  "Record folded positions and states, independent of recreated overlays."
  (let ((pos (point-min)) result)
    (while (setq pos (text-property-not-all pos (point-max) 'nxml-outline-state nil))
      (push (cons pos (get-text-property pos 'nxml-outline-state)) result)
      (setq pos (1+ pos)))
    result))

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defconst emacsvox-nxml--outline-commands
  '((nxml-hide-all-text-content . close-object)
    (nxml-hide-direct-text-content . close-object)
    (nxml-hide-other . close-object)
    (nxml-hide-subheadings . close-object)
    (nxml-hide-text-content . close-object)
    (nxml-show . open-object)
    (nxml-show-all . open-object)
    (nxml-show-direct-subheadings . open-object)
    (nxml-show-direct-text-content . open-object)
    (nxml-show-subheadings . open-object)))

(defun emacsvox-nxml--outline (original &rest args)
  "Read the heading after ORIGINAL with ARGS and cue a real change."
  (if-let* ((command (assq ems--interactive-fn-name emacsvox-nxml--outline-commands))
            ((ems-interactive-p (car command))))
      (let ((before (emacsvox-nxml--outline-states)))
        (prog1 (apply original args)
          (let ((icon (unless (equal before (emacsvox-nxml--outline-states))
                        (cdr command))))
            (if-let* ((heading (emacsvox-nxml--outline-heading)))
                (emacsvox-nxml--present-heading heading icon)
              (emacsvox-speak--present-physical-line
               nil (when icon (list (emacsvox-aural-compatibility-icon icon))))))))
    (apply original args)))

(dolist (entry emacsvox-nxml--outline-commands)
  (advice-add (car entry) :around #'emacsvox-nxml--outline))

;;;  Outline summarizer:

(defun emacsvox-nxml-summarize-outline ()
  "Intelligent spoken display of current outline entry."
  (interactive)
  (if-let* ((heading (emacsvox-nxml--outline-heading)))
      (emacsvox-nxml--present-heading heading 'ellipses)
    (message "Not on a hidden outline")))

(provide 'emacsvox-nxml)

;;; emacsvox-nxml.el ends here
