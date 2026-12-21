;;; emacsvox-outline.el --- Speech enable Outline -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs Outlines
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

;; Provide additional advice to outline-mode

;;; Code:

;;; Forward variable declarations:

(defvar outline-mode-prefix-map)
(defvar outline-navigation-repeat-map)

;;;  requires

(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'outline)

;;; Emacsvox source setup:

(defun emacsvox-outline--enable-for-source ()
  "Enable Outline minor mode in Emacsvox Emacs Lisp source buffers."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name))
             (file-in-directory-p buffer-file-name emacsvox-directory))
    (outline-minor-mode 1)))

(add-hook 'emacs-lisp-mode-hook #'emacsvox-outline--enable-for-source)

;;;   Navigating through an outline:

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function emacsvox-speak--line-object "emacsvox-speak")

(defun emacsvox-outline--heading-facts (event &optional view)
  "Describe a heading and EVENT using the mode's own level and optional VIEW."
  (save-excursion
    (save-match-data
      (beginning-of-line)
      (when (outline-on-heading-p)
        (let ((level (funcall outline-level))
              (folded (if view (eq view 'hide-all)
                        (and (outline-invisible-p (line-end-position))
                             (eq (outline--cycle-state) 'hide-all)))))
          (append '(:role heading)
                  (when event (list :events (list event)))
                  (when (and (integerp level) (> level 0)) (list :level level))
                  (if folded '(:states (folded) :visibility folded)
                    '(:visibility expanded))))))))

(defun emacsvox-outline--report-boundary (origin step)
  "Report a failed heading STEP from the line at ORIGIN and return non-nil.
A large count can still reach a heading at the edge of the buffer."
  (when (and step (not (zerop step))
             (or (= origin (line-beginning-position))
                 (not (save-match-data (outline-on-heading-p t)))))
    (emacsvox-aural-submit
     (if (> step 0) "No next heading" "No previous heading")
     :module (or emacsvox-aural-module 'outline)
     :occasion 'navigation :facts '(:events (operation-failed)))
    t))

(defun emacsvox-outline--present-heading (module occasion facts icon &optional view)
  "Read the heading with ICON and VIEW for MODULE, OCCASION and FACTS."
  (let ((actions (when icon (list (emacsvox-aural-compatibility-icon icon)))))
    (if tts-quiet
        (when actions
          (emacsvox-aural-submit-actions
           :module module :occasion occasion :facts facts
           :compatibility-actions actions))
      (emacsvox-aural-call-with-submission
       #'emacsvox-speak--present-physical-line
       :module module :occasion occasion :facts facts
       :delivery-policy 'replaceable :interruption-policy 'lane
       :arguments
       (list nil actions (list 'outline-heading (line-beginning-position)) view)))))

(defun emacsvox-outline--read-destination (origin)
  "Read the result of Outline movement from the line at ORIGIN."
  (let* ((start (line-beginning-position))
         (module (or emacsvox-aural-module 'outline))
         (facts (and (/= origin start)
                     (cond
                      ((eq module 'outline) (emacsvox-outline--heading-facts 'focus-entered))
                      ((and (eq module 'org) (derived-mode-p 'org-mode)
                            (fboundp 'emacsvox-org-heading-facts))
                       (emacsvox-org-heading-facts 'focus-entered))))))
    (cond
     (facts (emacsvox-outline--present-heading module 'navigation facts 'section))
     ;; Markdown already includes the section cue in its heading plan.
     ((and (derived-mode-p 'markdown-mode)
           (fboundp 'emacsvox-markdown--heading-data)
           (save-match-data (emacsvox-markdown--heading-data)))
      (emacsvox-speak-line))
     (t
      (emacsvox-icon 'section)
      (emacsvox-speak-line)))))

(cl-loop
 for target in
 '(outline-next-heading outline-previous-heading outline-next-preface
   outline-next-visible-heading outline-previous-visible-heading
   outline-back-to-heading outline-up-heading
   outline-backward-same-level outline-forward-same-level)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest args)
       "Read the heading reached by interactive Outline navigation."
       (if (not (ems-interactive-p ',target)) (apply original args)
         (let ((origin (line-beginning-position))
               (step ,(pcase target
                        ('outline-next-visible-heading '(car args))
                        ('outline-previous-visible-heading '(- (car args)))
                        ('outline-next-heading 1)
                        ('outline-previous-heading -1))))
           (prog1 (apply original args)
             (unless (emacsvox-outline--report-boundary origin step)
               (if (eq step 0) (emacsvox-speak-line)
                 (emacsvox-outline--read-destination origin)))))))
     ;; Org implements the next heading itself and can skip the original.
     (advice-add
      ',target :around #',function
      '((name . emacsvox)
        (depth . ,(if (eq target 'outline-next-visible-heading) -10 0)))))))

;;; outline-flag-region:

;; Handle outline hide/show directly here --- rather than relying on
;;overlay advice alone.

(defvar ems--voiceify-overlays)
(declare-function ems--mirror-overlay-invisibility "emacsvox-advice")

(defun emacsvox--advice-outline-flag-region-around
    (original from to flag)
  "Apply FLAG with ORIGINAL, then mirror the resulting folds from FROM to TO."
  (let ((ems--voiceify-overlays nil)
        (beginning from)
        (inhibit-read-only t))
    (let ((result (funcall original from to flag)))
      ;; Outline accepts zero as a sentinel, but text properties do not.
      (when (zerop beginning)
        (setq beginning (point-min)))
      ;; Reopening a fold must preserve independent hidden spans.
      (when (fboundp 'ems--mirror-overlay-invisibility)
        (ems--mirror-overlay-invisibility
         (current-buffer)
         (max (point-min) (min beginning to))
         (min (point-max) (max beginning to))))
      result)))

(advice-add
 'outline-flag-region :around
 #'emacsvox--advice-outline-flag-region-around
 '((name . emacsvox)))

;;; Misc Commands:

(defun emacsvox--advice-outline-insert-heading-after (&rest _)
  "Read an interactively inserted Outline heading."
  (when (ems-interactive-p 'outline-insert-heading)
    (emacsvox-icon 'open-object)
    (emacsvox-speak-line)))

(advice-add
 'outline-insert-heading :after #'emacsvox--advice-outline-insert-heading-after
 '((name . emacsvox)))

(defun emacsvox-outline--submit-view (text facts &optional icon)
  "Report the resulting view using TEXT, FACTS and an optional ICON."
  (emacsvox-aural-submit
   text :module (or emacsvox-aural-module 'outline)
   :delivery-policy 'replaceable :interruption-policy 'lane
   :occasion 'state-change :facts facts
   :compatibility-actions (when icon (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-outline--no-heading ()
  "Explain why Outline could not change the view."
  (emacsvox-outline--submit-view "No heading here" '(:events (operation-failed))))

(defun emacsvox-outline--has-heading-p ()
  "Check for a heading anywhere in the accessible part of the buffer."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (or (outline-on-heading-p t) (outline-next-heading)))))

(defun emacsvox-outline--buffer-view (&optional level)
  "Return the whole view's name and visibility after cycling to LEVEL."
  (cond
   (level (cons (format "Showing headings through level %d" level) 'folded))
   ((eq outline--cycle-buffer-state 'top-level) '("Top level headings" . folded))
   ((eq outline--cycle-buffer-state 'all-heading) '("All headings" . expanded))
   (t '("All text" . expanded))))

(defun emacsvox--advice-outline-cycle-buffer-around (original &rest args)
  "Describe the whole view selected by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'outline-cycle-buffer)) (apply original args)
    (prog1 (let ((emacsvox-speak-messages nil)) (apply original args))
      (if (not (emacsvox-outline--has-heading-p)) (emacsvox-outline--no-heading)
        (pcase-let ((`(,view . ,visibility) (emacsvox-outline--buffer-view (car args))))
          (emacsvox-outline--submit-view
           view '(:events (visibility-changed))
           (if (eq visibility 'folded) 'close-object 'open-object)))))))

;; A more specific integration such as Notmuch Tree can own the command.
(advice-add
 'outline-cycle-buffer :around #'emacsvox--advice-outline-cycle-buffer-around
 '((name . emacsvox) (depth . 10)))

(defun emacsvox-outline--local-view ()
  "Return the actual view of the heading at point.
Org can fold the entire subtree without using Outline's overlays."
  (if (and (derived-mode-p 'org-mode)
           (fboundp 'emacsvox-org-heading-folded-p)
           (emacsvox-org-heading-folded-p))
      'hide-all
    (outline--cycle-state)))

(defun emacsvox-outline--cycle-heading (position)
  "Find the visible heading for POSITION and record its view."
  (save-excursion
    (save-match-data
      (when (integer-or-marker-p position) (goto-char position))
      (condition-case nil
          (progn
            (outline-back-to-heading)
            (cons (point) (emacsvox-outline--local-view)))
        (outline-before-first-heading nil)))))

(defun emacsvox-outline--view-description (view changed)
  "Name the local VIEW, distinguishing an empty heading when nothing CHANGED."
  (pcase view
    ('hide-all "Folded")
    ('headings-only "Child headings")
    ('show-all (if changed "All text" "No content"))))

(defun emacsvox-outline--present-cycle (heading)
  "Read HEADING and the view reached there in a single submission."
  (if (not heading) (emacsvox-outline--no-heading)
    (save-excursion
      (save-match-data
        (goto-char (car heading))
        (let* ((view (emacsvox-outline--local-view))
               (changed (not (eq view (cdr heading))))
               (event (and changed 'visibility-changed))
               (module (or emacsvox-aural-module 'outline))
               (facts (if (and (eq module 'org) (derived-mode-p 'org-mode)
                               (fboundp 'emacsvox-org-heading-facts))
                          (emacsvox-org-heading-facts event event)
                        (emacsvox-outline--heading-facts event view)))
               (icon (and changed (if (eq view 'hide-all) 'close-object 'open-object)))
               (description (emacsvox-outline--view-description view changed)))
          (if-let* ((title (and (eq module 'markdown)
                                (fboundp 'emacsvox-markdown--get-heading-info)
                                (emacsvox-markdown--get-heading-info))))
              (emacsvox-outline--submit-view
               (emacsvox-speak--line-object
                (concat title " " description) (list 'markdown-heading (point)))
               facts)
            (emacsvox-outline--present-heading
             module 'state-change facts icon description)))))))

(defun emacsvox--advice-outline-cycle-around (original &rest args)
  "Read the heading changed by ORIGINAL with ARGS, preserving point."
  (if (not (ems-interactive-p 'outline-cycle)) (apply original args)
    (let* ((event (car args))
           (pos (and (mouse-event-p event) (event-start event)))
           (window (and pos (posn-window pos)))
           (buffer (if (window-live-p window) (window-buffer window) (current-buffer)))
           (heading (with-current-buffer buffer
                      (emacsvox-outline--cycle-heading (and pos (posn-point pos))))))
      (prog1 (let ((emacsvox-speak-messages nil)) (apply original args))
        (with-current-buffer buffer (emacsvox-outline--present-cycle heading))))))

(advice-add
 'outline-cycle :around #'emacsvox--advice-outline-cycle-around
 '((name . emacsvox) (depth . 10)))

;;;   Hiding and showing subtrees

(declare-function emacsvox-speak--echo-result "emacsvox-speak-status")

(defun emacsvox-outline--announce-visibility (text icon)
  "Keep ICON with the Outline status TEXT when messages are spoken."
  (emacsvox-speak--echo-result
   (or emacsvox-aural-module 'outline) text nil 'state-change icon))

(cl-loop
 for (target icon announcement) in
 '((outline-show-only-headings
    close-object "Showing all headings with body text hidden")
   (outline-hide-entry
    close-object "Hid the body directly following this heading")
   (outline-show-entry
    open-object "Exposed body directly following current heading")
   (outline-hide-body
    close-object "Body text hidden under all headings")
   (outline-show-all
    open-object "Exposed all text in the buffer")
   (outline-hide-subtree
    close-object "Hid everything at deeper levels from current heading")
   (outline-hide-leaves
    close-object "Body text hidden in this subtree")
   (outline-show-subtree
    open-object
    "Exposed everything after current heading at deeper levels")
   (outline-hide-other
    close-object
    "Showing this entry, parent headings and top-level headings")
   (outline-show-branches
    open-object
    "Showing all subheadings in this subtree")
   (outline-show-children
    open-object "Exposed subheadings below current level"))
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and announce an interactive Outline visibility change."
       (when (ems-interactive-p ',target)
         (emacsvox-outline--announce-visibility ,announcement ',icon)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-outline-hide-sublevels-after (levels &rest _)
  "Cue and announce hiding all but the top LEVELS."
  (when (ems-interactive-p 'outline-hide-sublevels)
    (emacsvox-outline--announce-visibility
     (format "Showing headings through level %d" levels) 'close-object)))

(advice-add
 'outline-hide-sublevels :after
 #'emacsvox--advice-outline-hide-sublevels-after
 '((name . emacsvox)))

;;;   Interactive speaking of sections

(defvar emacsvox-outline-dont-query-before-speaking t
  "Option to control prompts when speaking  outline sections.")

(defvar emacsvox-speak--passage-icon)

(defun emacsvox-outline--speak-section (subtree cue)
  "Read from point to the next visible heading, or through SUBTREE.
Include CUE with the passage once the reading is confirmed."
  (let ((start (point))
        (end (save-excursion
               (if subtree (outline-end-of-subtree) (outline-next-visible-heading 1))
               (point))))
    (when (or emacsvox-outline-dont-query-before-speaking
              (y-or-n-p (format "Speak %s lines from section %s? "
                                (count-lines start end) (ems--this-line))))
      (let ((emacsvox-speak--passage-icon cue))
        (emacsvox-speak-region start end)))))

(defun emacsvox-outline-speak-heading (what direction)
  "Move with WHAT in DIRECTION and speak the section at the destination."
  (let ((origin (line-beginning-position)))
    (funcall what direction)
    (unless (and (eq what 'outline-next-visible-heading)
                 (emacsvox-outline--report-boundary origin direction))
      (emacsvox-outline--speak-section
       (memq what '(outline-forward-same-level outline-backward-same-level)) 'section))))

(defun emacsvox-outline-speak-next-heading ()
  "Analogous to outline-next-visible-heading,
except that the outline section is  spoken"
  (interactive)
  (emacsvox-outline-speak-heading 'outline-next-visible-heading 1))

(defun emacsvox-outline-speak-previous-heading ()
  "Analogous to outline-previous-visible-heading,
except that the outline section is  spoken"
  (interactive)
  (emacsvox-outline-speak-heading 'outline-next-visible-heading -1))

(defun emacsvox-outline-speak-forward-heading ()
  "Analogous to outline-forward-same-level,
except that the outline section is  spoken"
  (interactive)
  (emacsvox-outline-speak-heading 'outline-forward-same-level 1))

(defun emacsvox-outline-speak-backward-heading ()
  "Analogous to outline-backward-same-level
except that the outline section is  spoken"
  (interactive)
  (emacsvox-outline-speak-heading 'outline-backward-same-level 1))

(defun emacsvox-outline-speak-this-heading ()
  "Speak current outline section starting from point"
  (interactive)
  (emacsvox-outline--speak-section nil 'select-object))

;;;  bind these in outline mode

(defun emacsvox-outline-setup-keys ()
  "Bind keys in outline minor mode map"
  (cl-loop
   for map in
   (if (and (bound-and-true-p outline-navigation-repeat-map)
            (keymapp outline-navigation-repeat-map))
       (list outline-mode-prefix-map outline-navigation-repeat-map)
     (list outline-mode-prefix-map ))
   do
   (define-key map "j" 'outline-next-visible-heading)
   (define-key map "k" 'outline-previous-visible-heading)
   (define-key map "p" 'emacsvox-outline-speak-previous-heading)
   (define-key map "n" 'emacsvox-outline-speak-next-heading)
   (define-key map "b" 'emacsvox-outline-speak-backward-heading)
   (define-key map "f" 'emacsvox-outline-speak-forward-heading)
   (define-key map " " 'emacsvox-outline-speak-this-heading))
  
  (mapc
   #'(lambda (cmd)
       (put cmd 'repeat-map 'outline-navigation-repeat-map))
   '(emacsvox-outline-speak-next-heading
     emacsvox-outline-speak-previous-heading
     emacsvox-outline-speak-backward-heading
     emacsvox-outline-speak-forward-heading
     emacsvox-outline-speak-this-heading)))

(add-hook 'outline-mode-hook 'emacsvox-outline-setup-keys)
(add-hook 'outline-minor-mode-hook 'emacsvox-outline-setup-keys)

;;;  Personalities (
(voice-setup-add-map
 '(
   (outline-1 voice-bolden)
   (outline-2 voice-brighten)
   (outline-3 voice-lighten)
   (outline-4 voice-smoothen)
   (outline-5 voice-monotone)
   (outline-6 voice-lighten-medium)
   ))

;;;  silence errors to help org-mode:

;;;  foldout specific advice

(defun emacsvox--advice-foldout-zoom-subtree-after (&rest _)
  "Cue and describe an interactively zoomed Foldout subtree."
  (when (ems-interactive-p 'foldout-zoom-subtree)
    (emacsvox-icon 'open-object)
    (message
     "Zoomed into outline %s containing %s lines"
     (ems--this-line) (count-lines (point-min) (point-max)))))

(defun emacsvox--advice-foldout-exit-fold-after (&rest _)
  "Cue and speak after interactively exiting a Foldout fold."
  (when (ems-interactive-p 'foldout-exit-fold)
    (emacsvox-icon 'close-object)
    (emacsvox-speak-line)))

(with-eval-after-load "foldout"
  (advice-add
   'foldout-zoom-subtree :after
   #'emacsvox--advice-foldout-zoom-subtree-after
   '((name . emacsvox)))
  (advice-add
   'foldout-exit-fold :after
   #'emacsvox--advice-foldout-exit-fold-after
   '((name . emacsvox))))

(provide  'emacsvox-outline)

;;; emacsvox-outline.el ends here
