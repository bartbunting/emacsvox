;;; emacsvox-org.el --- Speech-enable org  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, org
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

;; Activate speech for Org documents and agendas.  Keep the command
;; lists, key bindings, hooks and advice priorities here.  The libraries
;; beside this file read the buffer and report the results of commands.

;;; Code:

(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'emacsvox-table-reader)
(require 'emacsvox-aural-provider-org)
(require 'org)
(require 'org-table "org-table" 'no-error)
(require 'emacsvox-org-agenda-reading)
(require 'emacsvox-org-presentation)
(require 'emacsvox-org-agenda-navigation)
(require 'emacsvox-org-agenda-editing)
(require 'emacsvox-org-tables)
(require 'emacsvox-org-outline)
(require 'emacsvox-org-checkboxes)
(require 'emacsvox-org-editing)
(require 'emacsvox-org-context)
(require 'emacsvox-org-tasks)
(require 'emacsvox-org-capture)
(require 'emacsvox-org-babel)
(require 'emacsvox-org-links)
(require 'emacsvox-org-export-feedback)

(defvar org-multi-keymap)
(defvar emacsvox--navigation-boundary-messages)

;;; Command registration

(defmacro emacsvox-org--advise (where handler &rest commands)
  "Register HANDLER as named WHERE advice for each of COMMANDS.
Each entry is a command or (COMMAND ARG...).  Pass the command to
HANDLER, followed for :around advice by the original function and
its argument list, then the literal ARG values from the entry."
  (declare (indent 2))
  (let ((around (eq where :around)))
    (unless (memq where '(:around :after))
      (error "Unknown Org advice position %S" where))
    `(progn
       ,@(cl-loop
          for entry in commands
          for (target . options) = (if (consp entry) entry (list entry))
          for name = (intern (format "emacsvox--advice-%s-%s"
                                     target (if around "around" "after")))
          collect
          `(progn
             (defun ,name ,(if around '(original &rest arguments) '(&rest _))
               ,(format "Run `%s' for this Org command." handler)
               (,handler ',target ,@(when around '(original arguments))
                         ,@(mapcar (lambda (option) `(quote ,option)) options)))
             (advice-add ',target ,where #',name '((name . emacsvox))))))))

;;; Org buffers

(add-hook 'org-mode-hook #'emacsvox-org-enable-aural-annotations)

(defconst emacsvox-org--face-voice-map
  '((org-agenda-calendar-daterange voice-animate)
    (org-agenda-calendar-event voice-animate-extra)
    (org-agenda-calendar-sexp voice-animate)
    (org-agenda-clocking voice-animate-extra)
    (org-agenda-column-dateline voice-monotone-extra)
    (org-agenda-current-time voice-bolden)
    (org-agenda-date voice-bolden)
    (org-agenda-date-today voice-bolden-and-animate)
    (org-agenda-date-weekend voice-brighten)
    (org-agenda-date-weekend-today voice-brighten-extra)
    (org-agenda-diary voice-animate)
    (org-agenda-dimmed-todo-face voice-smoothen-medium)
    (org-agenda-done voice-monotone-extra)
    (org-agenda-filter-category voice-lighten-extra)
    (org-agenda-filter-effort voice-lighten-extra)
    (org-agenda-filter-regexp voice-lighten)
    (org-agenda-filter-tags voice-lighten)
    (org-agenda-restriction-lock voice-monotone-extra)
    (org-agenda-structure voice-bolden)
    (org-agenda-structure-filter voice-bolden-and-animate)
    (org-agenda-structure-secondary voice-brighten)
    (org-archived voice-monotone-extra)
    (org-beamer-tag voice-bolden)
    (org-block voice-monotone-extra)
    (org-block-begin-line voice-smoothen-medium)
    (org-block-end-line voice-smoothen-medium)
    (org-checkbox voice-animate)
    (org-checkbox-statistics-done voice-monotone-extra)
    (org-checkbox-statistics-todo voice-bolden-and-animate)
    (org-cite voice-bolden)
    (org-cite-key voice-bolden)
    (org-clock-overlay voice-animate)
    (org-code voice-monotone-extra)
    (org-column voice-lighten)
    (org-column-title voice-lighten-extra)
    (org-date voice-animate)
    (org-date-selected voice-bolden)
    (org-default voice-smoothen)
    (org-dispatcher-highlight voice-bolden-extra)
    (org-document-info voice-monotone)
    (org-document-info-keyword voice-bolden-extra)
    (org-document-title voice-bolden)
    (org-done voice-monotone-extra)
    (org-drawer voice-smoothen-medium)
    (org-ellipsis voice-smoothen-extra)
    (org-footnote voice-smoothen)
    (org-formula voice-animate-extra)
    (org-habit-alert-face voice-monotone-extra)
    (org-habit-alert-future-face voice-monotone-extra)
    (org-habit-clear-face voice-monotone-extra)
    (org-habit-clear-future-face voice-monotone-extra)
    (org-habit-overdue-face voice-monotone-extra)
    (org-habit-overdue-future-face voice-monotone-extra)
    (org-habit-ready-face voice-monotone-extra)
    (org-habit-ready-future-face voice-monotone-extra)
    (org-headline-done voice-monotone-medium)
    (org-headline-todo voice-bolden-and-animate)
    (org-hide voice-smoothen-extra)
    (org-imminent-deadline voice-bolden-and-animate)
    (org-indent voice-smoothen)
    (org-inline-src-block voice-monotone-extra)
    (org-inlinetask voice-smoothen-extra)
    (org-latex-and-related voice-smoothen)
    (org-level-1 heading-1)
    (org-level-2 heading-2)
    (org-level-3 heading-3)
    (org-level-4 heading-4)
    (org-level-5 heading-5)
    (org-level-6 heading-6)
    (org-level-7 heading-7)
    (org-level-8 heading-8)
    (org-link link)
    (org-list-dt voice-bolden)
    (org-macro voice-smoothen)
    (org-meta-line voice-smoothen-medium)
    (org-mode-line-clock voice-animate)
    (org-mode-line-clock-overrun voice-bolden-and-animate)
    (org-priority voice-bolden-extra)
    (org-property-value voice-animate)
    (org-quote voice-smoothen)
    (org-scheduled voice-animate)
    (org-scheduled-previously voice-lighten-medium)
    (org-scheduled-today voice-bolden-extra)
    (org-sexp-date voice-monotone-extra)
    (org-special-keyword voice-lighten-extra)
    (org-table voice-bolden)
    (org-table-header voice-bolden)
    (org-table-row voice-bolden)
    (org-tag voice-smoothen)
    (org-tag-group voice-smoothen)
    (org-target voice-bolden)
    (org-time-grid voice-bolden)
    (org-todo voice-bolden-and-animate)
    (org-upcoming-deadline voice-animate)
    (org-upcoming-distant-deadline voice-lighten)
    (org-verbatim voice-monotone-extra)
    (org-verse voice-smoothen)
    (org-warning voice-bolden-and-animate))
  "Voice personalities for current Org interface faces.")

(voice-setup-add-map emacsvox-org--face-voice-map)

;;; Keys and mode setup

(defun emacsvox-org-update-keys ()
  "Update keys in org mode."

  (cl-loop
   for k in
   '(("C-e" emacsvox-keymap)
     ("C-j" org-insert-heading)
     ("M-<down>" org-metadown)
     ("M-<left>" org-metaleft)
     ("M-<right>" org-metaright)
     ("M-<up>" org-metaup)
     ("M-RET" org-meta-return)
     ("M-S-<down>" org-shiftmetadown)
     ("M-S-<left>" org-shiftmetaleft)
     ("M-S-<right>" org-shiftmetaright)
     ("M-S-<up>" org-shiftmetaup)
     ("M-S-RET" org-insert-todo-heading)
     ("S-RET" org-table-previous-row)
     ("S-<return>" org-table-previous-row)
     ("S-<down>" org-shiftdown)
     ("S-<left>" org-shiftleft)
     ("S-<right>" org-shiftright)
     ("S-<up>" org-shiftup)
     ("S-TAB" org-shifttab))
   do
   (emacsvox-keymap-update org-mode-map k)))

(defun emacsvox-org-mode-setup ()
  "Placed on org-mode-hook to do Emacsvox setup."

  (emacsvox-org-update-keys)
  (cl-loop
   for b in
   '(("M-n" org-next-item)
     ("M-p" org-previous-item)
     ("C-o a" tvr-org-alphabetize)
     ("C-o e" tvr-org-enumerate)
     ("C-o i" tvr-org-itemize))
   do
   (emacsvox-keymap-update org-mode-map b))
  (define-prefix-command 'org-multi-keymap)
  (define-key org-mode-map (kbd "C-'") 'org-multi-keymap)
  (define-key org-multi-keymap "n" #'org-next-link)
  (define-key org-multi-keymap "'" #'org-open-at-point)
  (define-key org-multi-keymap ";" #'emacsvox-org-amarks-play)
  (define-key org-multi-keymap "p" #'org-previous-link)
  (define-key org-mode-map (kbd "C-,") 'emacsvox-alt-keymap)
  (define-key org-mode-map (kbd "C-c m") 'org-md-export-as-markdown)
  (define-key global-map (kbd "C-c i") 'org-insert-link)
  (define-key global-map (kbd "C-c l") 'org-store-link)
  (define-key global-map (kbd "C-c b") 'org-switchb)
  (define-key global-map (kbd "C-c c") 'org-capture)
  (when (fboundp 'org-end-of-line)
    (define-key org-mode-map emacsvox-prefix 'emacsvox-keymap)
    (emacsvox-setup-programming-mode)
    (when tts-caps (tts-toggle-caps))
    (emacsvox-speak-load-directory-settings)))

(add-hook 'org-mode-hook #'emacsvox-org-mode-setup)

;;; Structure and navigation

(emacsvox-org--advise :after emacsvox-org--item-moved
  org-next-item org-previous-item)

(emacsvox-org--advise :around emacsvox-org--move-heading
  org-next-visible-heading org-previous-visible-heading
  org-forward-heading-same-level org-backward-heading-same-level)

(emacsvox-org--advise :after emacsvox-org--outline-moved
  org-backward-element org-forward-element
  org-next-block org-previous-block
  org-up-element org-down-element org-up-heading
  org-goto org-goto-ret
  org-goto-left org-goto-right org-goto-quit)

(emacsvox-org--advise :around emacsvox-org--move-link org-next-link org-previous-link)
(emacsvox-org--advise :around emacsvox-org--return-to-mark org-mark-ring-goto)
(emacsvox-org--advise :around emacsvox-org--save-mark org-mark-ring-push)
(emacsvox-org--advise :after emacsvox-org--link-display org-toggle-link-display)

(emacsvox-org--advise :after emacsvox-org--mark-element org-mark-element)
(emacsvox-org--advise :around emacsvox-org--mark-subtree org-mark-subtree)

(emacsvox-org--advise :around emacsvox-org--move-or-edit
  org-metaleft org-metaright org-metaup org-metadown org-meta-return
  org-shiftmetaleft org-shiftmetaright org-shiftmetaup org-shiftmetadown)

(emacsvox-org--advise :around emacsvox-org--move-paragraph
  org-backward-paragraph org-forward-paragraph)

(advice-add
 'org-cycle-list-bullet :after
 #'emacsvox--advice-org-cycle-list-bullet-after
 '((name . emacsvox)))

(emacsvox-org--advise :after emacsvox-org--heading-edited
  org-delete-indentation
  org-insert-heading org-insert-todo-heading
  org-insert-structure-template
  org-promote-subtree org-demote-subtree
  org-do-promote org-do-demote
  org-move-subtree-up org-move-subtree-down
  org-convert-to-odd-levels org-convert-to-oddeven-levels)

(emacsvox-org--advise :around emacsvox-org--copy-subtree org-copy-subtree org-cut-subtree)
(emacsvox-org--advise :around emacsvox-org--copy-visible org-copy-visible)
(emacsvox-org--advise :around emacsvox-org--paste-subtree org-paste-subtree)

(emacsvox-org--advise :around emacsvox-org--restrict
  org-narrow-to-subtree org-toggle-narrow-to-subtree
  org-narrow-to-block org-narrow-to-element)

(emacsvox-org--advise :around emacsvox-org--outline-view
  org-overview org-cycle-overview org-content org-cycle-content org-fold-hide-sublevels)

(emacsvox-org--advise :around emacsvox-org--show-all org-fold-show-all)

(emacsvox-org--advise :around emacsvox-org--hide-wrappers
  (org-fold-hide-block-all block "Blocks folded")
  (org-fold-hide-drawer-all drawer "Drawers folded"))

(emacsvox-org--advise :around emacsvox-org--fold-area
  (org-fold-hide-entry "Body hidden" close-object)
  (org-fold-show-entry "Body shown" open-object)
  (org-fold-hide-subtree "Folded" close-object)
  (org-fold-show-subtree "Opened" open-object)
  (org-fold-show-children "Children" open-object)
  (org-fold-show-branches "Branches" open-object))

(advice-add
 'org-tree-to-indirect-buffer :before #'emacsvox-org--check-indirect-level
 '((name . emacsvox-org-indirect-level)))

(emacsvox-org--advise :after emacsvox-org--indirect-opened
  org-tree-to-indirect-buffer org-agenda-tree-to-indirect-buffer)

(emacsvox-org--advise :around emacsvox-org--search-outline
  org-occur org-sparse-tree org-match-sparse-tree org-tags-sparse-tree
  org-show-todo-tree org-check-deadlines org-check-before-date
  org-check-after-date org-check-dates-range)

(advice-add
 'org-fold-show-context :before #'emacsvox-org--count-sparse-match
 '((name . emacsvox-org-count-sparse-match)))

(advice-add 'next-error :around #'emacsvox-org--search-navigation
            '((name . emacsvox-org-search-navigation)))
(advice-add 'org-occur-next-match :around #'emacsvox-org--visit-match
            '((name . emacsvox)))

;;; Tables

;; Org's sentence keys delegate to either a core command or a field command.
(dolist (field-command '(org-table-beginning-of-field org-table-end-of-field))
  (let ((target field-command))
    (advice-add
     target :around
     (lambda (move &rest args) (emacsvox-org--move-in-field target move args))
     '((name . emacsvox)))))

(advice-add
 'orgtbl-mode :after #'emacsvox--advice-orgtbl-mode-after
 '((name . emacsvox)))

(emacsvox-org--advise :after emacsvox-org--table-moved
  org-table-next-field org-table-previous-field org-table-next-row)

(unless (fboundp 'org-table-previous-row)
  (defun org-table-previous-row ()
    "Go to the previous data row in the same column of the current table.
Before doing so, re-align the table if necessary."
    (interactive)
    (emacsvox-org--previous-table-row)))

(advice-add 'org-table-previous-row :around
            #'emacsvox--advice-org-table-previous-row-around
            '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--copy-table-region
  org-table-copy-region org-table-cut-region)

(advice-add 'org-table-align :around #'emacsvox--advice-org-table-align-around
            '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--edit-table
  (org-table-delete-column table-changed delete-object)
  (org-table-move-column table-changed button)
  (org-table-move-column-left table-changed button)
  (org-table-move-column-right table-changed button)
  (org-table-insert-column table-changed open-object)
  (org-table-kill-row table-changed delete-object)
  (org-table-insert-row table-changed open-object)
  (org-table-move-row table-changed button)
  (org-table-move-row-up table-changed button)
  (org-table-move-row-down table-changed button)
  (org-table-paste-rectangle table-changed yank-object)
  (org-table-wrap-region table-changed fill-object)
  (org-table-insert-hline table-changed open-object)
  (org-table-copy-down table-changed yank-object)
  (org-table-blank-field table-changed delete-object)
  (org-table-eval-formula table-formula-evaluated button)
  (org-table-recalculate table-recalculated button)
  (org-table-sort-lines table-sorted button)
  (org-table-rotate-recalc-marks table-changed button)
  (org-table-create-or-convert-from-region table-created open-object)
  (org-table-create-with-table.el table-created open-object))

(emacsvox-org--advise :around emacsvox-org--inspect-table
  (org-table-sum "Table sum calculated")
  (org-table-field-info "Table field information")
  (org-table-toggle-coordinate-overlays
   "Table coordinate display changed")
  (org-table-toggle-formula-debugger
   "Table formula debugger changed")
  (orgtbl-ascii-plot "ASCII table plot created"))

(advice-add
 'org-table-edit-formulas :around
 #'emacsvox--advice-org-table-edit-formulas-around
 '((name . emacsvox)))

(advice-add
 'org-table-edit-field :around
 #'emacsvox--advice-org-table-edit-field-around
 '((name . emacsvox)))

(advice-add 'org-table-finish-edit-field :around
            #'emacsvox--advice-org-table-finish-edit-field-around
            '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--field-follow
  org-table-follow-field-mode)

(advice-add 'org-table-follow-fields-with-editor :around
            #'emacsvox--advice-org-table-follow-fields-with-editor-around
            '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--close-formula-editor
  org-table-fedit-finish org-table-fedit-abort)

(advice-add 'org-table-fedit-convert-buffer :around
            #'emacsvox--advice-org-table-fedit-convert-buffer-around
            '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--edit-formula-reference
  org-table-fedit-ref-up org-table-fedit-ref-down
  org-table-fedit-ref-left org-table-fedit-ref-right
  org-table-fedit-line-up org-table-fedit-line-down)

(emacsvox-org--advise :around emacsvox-org--inspect-formula
  (org-table-fedit-toggle-ref-type "Formula reference type changed")
  (org-table-fedit-toggle-coordinates "Table coordinate display changed")
  (org-table-show-reference "Table reference highlighted"))

;;; Context-sensitive commands

(emacsvox-org--advise :around emacsvox-org--cycle
  org-cycle org-shifttab org-cycle-force-archived
  org-cycle-global org-global-cycle org-force-cycle-archived
  org-fold-hide-block-toggle org-fold-hide-drawer-toggle)

(emacsvox-org--advise :around emacsvox-org--show-outline
  org-fold-reveal org-ctrl-c-tab)

(emacsvox-org--advise :after emacsvox-org--option-toggled
  org-toggle-archive-tag org-toggle-comment)

(emacsvox-org--advise :around emacsvox-org--change-document
  (org-set-tags-command tags-changed button)
  (org-set-effort effort-changed button)
  (org-inc-effort effort-changed button)
  (org-set-property property-changed button)
  (org-set-property-and-value property-changed button)
  (org-toggle-ordered-property property-changed button)
  (org-update-statistics-cookies statistics-updated button)
  (org-toggle-fixed-width display-changed button)
  (org-toggle-pretty-entities display-changed button)
  (org-toggle-timestamp-overlays display-changed button)
  (org-insert-heading-respect-content heading-edited open-object)
  (org-insert-todo-heading-respect-content heading-edited open-object)
  (org-ctrl-c-ret heading-edited open-object)
  (org-ctrl-c-star context-action button)
  (org-ctrl-c-minus context-action button)
  (org-list-make-subtree subtree-changed button)
  (org-clone-subtree-with-time-shift subtree-changed yank-object)
  (org-transpose-element subtree-changed button)
  (org-sort subtree-changed button)
  (org-date-from-calendar timestamp-changed select-object)
  (org-shiftleft context-action button)
  (org-shiftright context-action button)
  (org-shiftup context-action button)
  (org-shiftdown context-action button)
  (org-shiftcontrolleft context-action button)
  (org-shiftcontrolright context-action button)
  (org-shiftcontrolup context-action button)
  (org-shiftcontroldown context-action button)
  (org-toggle-tags-groups tags-changed button)
  (org-dblock-update context-action button)
  (org-dynamic-block-insert-dblock context-action open-object)
  (org-insert-drawer property-changed open-object)
  (org-emphasize context-action button)
  (org-comment-dwim option-toggled button)
  (org-kill-note-or-show-branches context-action button)
  (org-return-and-maybe-indent line-inserted select-object)
  (org-open-line line-inserted select-object)
  (org-add-note note-changed button)
  (org-paste-special special-edit yank-object)
  (org-increase-number-at-point special-edit button)
  (org-decrease-number-at-point special-edit button)
  (org-footnote-action special-edit button)
  (org-latex-preview preview-changed button))

(advice-add
 'org-ctrl-c-ctrl-c :around
 #'emacsvox--advice-org-ctrl-c-ctrl-c-around
 '((name . emacsvox)))

;;; Editing and line movement

(advice-add
 'org-delete-char :around #'emacsvox--advice-org-delete-char-around
 '((name . emacsvox)))

;; Current Org uses `completion-at-point', which Emacsvox advises centrally.
;; Avoid creating an advised placeholder when the legacy command is absent.
(when (fboundp 'org-complete)
  (advice-add
   'org-complete :around #'emacsvox--advice-org-complete-around
   '((name . emacsvox))))

(advice-add
 'org-return :after #'emacsvox--advice-org-return-after
 '((name . emacsvox)))

(advice-add
 'end-of-line :after #'emacsvox--advice-end-of-line-after
 '((name . emacsvox)))

(advice-add
 'org-beginning-of-line :after
 #'emacsvox--advice-org-beginning-of-line-after
 '((name . emacsvox)))

(advice-add
 'org-end-of-line :after #'emacsvox--advice-org-end-of-line-after
 '((name . emacsvox)))

(advice-add
 'org-fill-paragraph :after
 #'emacsvox--advice-org-fill-paragraph-after
 '((name . emacsvox)))

(emacsvox-org--advise :after emacsvox-org--item-boundary
  org-beginning-of-item org-beginning-of-item-list
  org-end-of-item org-end-of-item-list)

;;; Checkboxes and radio lists

(advice-add
 'org-toggle-checkbox :around
 #'emacsvox--advice-org-toggle-checkbox-around
 '((name . emacsvox)))

(advice-add
 'org-toggle-radio-button :around
 #'emacsvox--advice-org-toggle-radio-button-around
 '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--reset-checkboxes org-reset-checkbox-state-subtree)

;;; Tasks and priorities

(advice-add
 'org-todo :around #'emacsvox--advice-org-todo-around
 '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--priority
  org-priority org-priority-up org-priority-down
  org-agenda-priority org-agenda-priority-up
  org-agenda-priority-down org-priority-show org-show-priority)

;;; Dates, clocks and timers

(advice-add 'org--deadline-or-schedule :around #'emacsvox-org--observe-planning
            '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--agenda-plan
  org-schedule org-deadline org-agenda-schedule org-agenda-deadline)

(advice-add 'org-timestamp-change :around #'emacsvox-org--preserve-timestamp
            '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--adjust-timestamp
  org-timestamp org-timestamp-inactive org-time-stamp org-time-stamp-inactive
  org-timestamp-down-day org-timestamp-up-day
  org-timestamp-down org-timestamp-up org-toggle-timestamp-type)

(advice-add
 'org-eval-in-calendar :after
 #'emacsvox--advice-org-eval-in-calendar-after
 '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--change-with-message
  (org-clock-in org-clock clock-started on "Clock started")
  (org-clock-in-last org-clock clock-started on "Clock started")
  (org-clock-out org-clock clock-stopped off "Clock stopped")
  (org-clock-cancel org-clock clock-cancelled close-object "Clock cancelled")
  (org-clock-display org-clock clock-display-opened open-object
                     "Clock display changed")
  (org-resolve-clocks org-clock clock-resolved button "Clock conflict resolved")
  (org-clock-modify-effort-estimate org-clock effort-changed button
                                    "Clock effort estimate changed"))

(advice-add
 'org-clock-goto :around #'emacsvox--advice-org-clock-goto-around
 '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--change-with-message
  (org-timer-start org-timer timer-started on "Timer started")
  (org-timer-pause-or-continue org-timer timer-paused button
                               "Timer pause state changed")
  (org-timer-stop org-timer timer-stopped off "Timer stopped")
  (org-timer-set-timer org-timer timer-set on "Countdown timer set")
  (org-timer org-timer timer-set button "Timer value inserted")
  (org-timer-item org-timer timer-item-created item "Timer item inserted"))

;;; Agenda setup

(advice-add 'org-agenda-do-in-region :around
            #'emacsvox--advice-org-agenda-do-in-region-around '((name . emacsvox)))
(advice-add 'org-agenda-next-item :around
            #'emacsvox-org--guard-agenda-step '((name . emacsvox-org-region)))

(defun emacsvox-org--agenda-set-boundaries ()
  "Use the same labels for line motion errors and successful boundary steps."
  (setq-local emacsvox--navigation-boundary-messages
              (mapcar (lambda (command)
                        (list command emacsvox-org--agenda-beginning emacsvox-org--agenda-end))
                      '(org-agenda-next-line org-agenda-previous-line))))

(defun emacsvox-org--agenda-mode-setup ()
  "Use agenda-aware presentation for line reading and navigation."
  (emacsvox-org--agenda-set-boundaries)
  (setq-local emacsvox-aural-module 'org)
  (setq-local emacsvox-speak--reading-transform-function
              #'emacsvox-org--agenda-reading-text))

(add-hook 'org-agenda-mode-hook #'emacsvox-org--agenda-mode-setup)
(add-hook 'org-agenda-finalize-hook #'emacsvox-org--protect-generated-agenda)
(advice-add 'emacsvox-aural-source-substring :before #'emacsvox-org--protect-agenda)
(advice-add 'emacsvox-speak--character-placeholder :before
            #'emacsvox-org--protect-agenda-character)

;; An agenda can predate speech activation.  Preserve its reading setup.
(when (featurep 'org-agenda)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'org-agenda-mode)
        (emacsvox-org--agenda-set-boundaries)))))

;;; Agenda navigation

(emacsvox-org--advise :around emacsvox-org--agenda-block
  org-agenda-forward-block org-agenda-backward-block)

(emacsvox-org--advise :around emacsvox-org--agenda-navigate
  org-agenda-next-line org-agenda-previous-line
  org-agenda-next-item org-agenda-previous-item)

(emacsvox-org--advise :around emacsvox-org--agenda-preview
  org-agenda-show-and-scroll-up org-agenda-show-scroll-down
  org-agenda-show org-agenda-show-mouse)

(emacsvox-org--advise :after emacsvox-org--agenda-moved
  org-agenda-next-date-line org-agenda-previous-date-line
  org-agenda-end-of-line org-agenda-recenter
  org-agenda-goto-mouse
  org-agenda-goto-today)

(emacsvox-org--advise :around emacsvox-org--agenda-closed
  org-agenda-quit org-agenda-exit org-agenda-Quit)

(emacsvox-org--advise :after emacsvox-org--agenda-opened
  org-agenda org-agenda-goto org-agenda-switch-to
  org-agenda-open-link org-agenda-clock-goto
  org-agenda-goto-calendar
  org-agenda-holidays org-agenda-phases-of-moon
  org-agenda-sunrise-sunset)

(advice-add
 'org-cycle-agenda-files :around
 #'emacsvox--advice-org-cycle-agenda-files-around
 '((name . emacsvox)))

;;; Agenda changes

(emacsvox-org--advise :around emacsvox-org--change-agenda-marks
  org-agenda-bulk-mark org-agenda-bulk-mark-all
  org-agenda-bulk-mark-regexp org-agenda-bulk-unmark
  org-agenda-bulk-unmark-all org-agenda-bulk-toggle
  org-agenda-bulk-toggle-all)

(emacsvox-org--advise :around emacsvox-org--agenda-todo-command
  org-agenda-todo org-agenda-todo-nextset org-agenda-todo-previousset)

(advice-add 'org-toggle-tag :around #'emacsvox--advice-org-toggle-tag-around '((name . emacsvox)))

(advice-add 'org-agenda-set-tags :around
            #'emacsvox--advice-org-agenda-set-tags-around '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--agenda-edit-command
  (org-agenda-do-date-earlier emacsvox-org--agenda-adjust-time)
  (org-agenda-do-date-later emacsvox-org--agenda-adjust-time)
  (org-agenda-date-earlier emacsvox-org--agenda-adjust-time)
  (org-agenda-date-later emacsvox-org--agenda-adjust-time)
  (org-agenda-date-earlier-hours emacsvox-org--agenda-adjust-time)
  (org-agenda-date-later-hours emacsvox-org--agenda-adjust-time)
  (org-agenda-date-earlier-minutes emacsvox-org--agenda-adjust-time)
  (org-agenda-date-later-minutes emacsvox-org--agenda-adjust-time)
  (org-agenda-date-prompt emacsvox-org--agenda-adjust-time)
  (org-agenda-kill emacsvox-org--agenda-delete)
  (org-agenda-toggle-archive-tag emacsvox-org--agenda-archive-tag)
  (org-agenda-set-effort emacsvox-org--agenda-property)
  (org-agenda-set-property emacsvox-org--agenda-property))

;; Report changes to the current entry.

(emacsvox-org--advise :around emacsvox-org--agenda-change
  (org-agenda-drag-line-forward agenda-entry-reordered button)
  (org-agenda-drag-line-backward agenda-entry-reordered button)
  (org-agenda-clock-in agenda-clock-changed button)
  (org-agenda-clock-out agenda-clock-changed button)
  (org-agenda-clock-cancel agenda-clock-changed button)
  (org-agenda-bulk-action agenda-bulk-action button)
  (org-agenda-ctrl-c-ctrl-c agenda-context-action button)
  (org-agenda-add-note note-changed button)
  (org-agenda-diary-entry note-changed button)
  (org-agenda-columns column-view-changed open-object)
  (org-agenda-undo agenda-undo button))

;; These commands report a message and may leave the entry or the agenda.

(emacsvox-org--advise :around emacsvox-org--agenda-change
  (org-agenda-archive agenda-entry-archived save-object
                      "Agenda entry archived")
  (org-agenda-archive-default-with-confirmation
   agenda-entry-archived save-object "Agenda entry archived")
  (org-agenda-archive-default agenda-entry-archived save-object
                              "Agenda entry archived")
  (org-agenda-archive-to-archive-sibling
   agenda-entry-archived save-object "Agenda entry archived")
  (org-agenda-filter agenda-filter-changed button
                     "Agenda filter changed")
  (org-agenda-filter-by-category agenda-filter-changed button
                                 "Agenda category filter changed")
  (org-agenda-filter-by-effort agenda-filter-changed button
                               "Agenda effort filter changed")
  (org-agenda-filter-by-regexp agenda-filter-changed button
                               "Agenda regular expression filter changed")
  (org-agenda-filter-by-tag agenda-filter-changed button
                            "Agenda tag filter changed")
  (org-agenda-filter-by-top-headline agenda-filter-changed button
                                     "Agenda headline filter changed")
  (org-agenda-filter-remove-all agenda-filter-changed button
                                "Agenda filters removed")
  (org-agenda-limit-interactively agenda-filter-changed button
                                  "Agenda limit changed")
  (org-agenda-manipulate-query-add agenda-filter-changed button
                                   "Agenda query changed")
  (org-agenda-manipulate-query-add-re agenda-filter-changed button
                                      "Agenda query changed")
  (org-agenda-manipulate-query-subtract agenda-filter-changed button
                                        "Agenda query changed")
  (org-agenda-manipulate-query-subtract-re agenda-filter-changed button
                                           "Agenda query changed")
  (org-agenda-earlier agenda-view-changed large-movement
                      "Earlier agenda view")
  (org-agenda-later agenda-view-changed large-movement
                    "Later agenda view")
  (org-agenda-goto-date agenda-view-changed large-movement
                        "Agenda date changed")
  (org-agenda-day-view agenda-view-changed large-movement
                       "Agenda day view")
  (org-agenda-week-view agenda-view-changed large-movement
                        "Agenda week view")
  (org-agenda-year-view agenda-view-changed large-movement
                        "Agenda year view")
  (org-agenda-view-mode-dispatch agenda-view-changed large-movement
                                 "Agenda view changed")
  (org-agenda-toggle-deadlines agenda-display-changed button
                               "Agenda deadline display changed")
  (org-agenda-toggle-diary agenda-display-changed button
                           "Agenda diary display changed")
  (org-agenda-toggle-time-grid agenda-display-changed button
                               "Agenda time grid display changed")
  (org-agenda-dim-blocked-tasks agenda-display-changed button
                                "Agenda blocked task display changed")
  (org-agenda-entry-text-mode agenda-display-changed button
                              "Agenda entry text display changed")
  (org-agenda-follow-mode agenda-display-changed button
                          "Agenda follow mode changed")
  (org-agenda-log-mode agenda-display-changed button
                       "Agenda log mode changed")
  (org-agenda-clockreport-mode agenda-display-changed button
                               "Agenda clock report changed")
  (org-agenda-append-agenda agenda-view-changed large-movement
                            "Agenda view appended")
  (org-agenda-redo agenda-refreshed select-object
                   "Agenda refreshed")
  (org-agenda-redo-all agenda-refreshed select-object
                       "All agenda views refreshed")
  (org-agenda-set-restriction-lock-from-agenda
   agenda-restriction-changed button "Agenda restriction set")
  (org-agenda-remove-restriction-lock
   agenda-restriction-changed button "Agenda restriction removed")
  (org-agenda-convert-date agenda-inspected button
                           "Agenda date converted")
  (org-agenda-show-tags agenda-inspected button
                        "Agenda tags displayed")
  (org-agenda-show-the-flagging-note agenda-inspected button
                                     "Agenda flagging note displayed")
  (org-agenda-write agenda-saved save-object "Agenda written")
  (org-save-all-org-buffers agenda-saved save-object
                            "Org buffers saved")
  (org-mobile-pull sync-completed task-done "Org Mobile pull complete")
  (org-mobile-push sync-completed task-done "Org Mobile push complete"))

;;; Link movement and actions

(dolist (command '(left-char right-char backward-char forward-char))
  (let ((target command))
    (advice-add
     target :around
     (lambda (move &optional count)
       (emacsvox-org--link-character target move count))
     ;; Resolve the destination before the standard character feedback runs.
     '((name . emacsvox-org-link-motion) (depth . 10)))))

(dolist (command '(left-word right-word backward-word forward-word))
  (let ((target command))
    (advice-add
     target :around
     (lambda (move &optional count)
       (emacsvox-org--link-word target move count))
     '((name . emacsvox-org-link-word-motion) (depth . 10)))))

;; The character reader interrupts even when it speaks an isolated letter.
;; Send the sound on the main stream after the reader has issued its interrupt.
(dolist (command '(left-char right-char backward-char forward-char
                   left-word right-word backward-word forward-word))
  (let ((target command))
    (advice-add
     target :around
     (lambda (move &optional count)
       (emacsvox-org--link-entry target move count))
     '((name . emacsvox-org-link-entry) (depth . -10)))))

(advice-add
 'org-open-at-point :around
 #'emacsvox--advice-org-open-at-point-around
 '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--insert-link
  org-insert-link org-insert-last-stored-link
  org-insert-all-links org-cite-insert)

(advice-add
 'org-store-link :around #'emacsvox--advice-org-store-link-around
 '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--preview-link
  org-link-preview org-link-preview-refresh)

;;; Link types

(declare-function emacsvox-eww-open-mark "emacsvox-eww" (name &optional delete))

(org-link-set-parameters
 "amark"
 :follow #'org-amark-follow-link
 :store #'org-amark-store-link
 :display 'org-link)

(org-link-set-parameters
 "ebook"
 ;; Org passes the link prefix as a second argument.  Only the
 ;; explicit EWW mark command should interpret a prefix as deletion.
 :follow (lambda (name &optional _arg) (emacsvox-eww-open-mark name))
 :store #'org-ebook-store-link
 :display 'org-link)

(org-link-set-parameters
 "e-media"        ; stored from m-player or mtp
 :follow #'emacsvox-org-e-media-follow-url)

;;; Capture, refiling and archiving

(advice-add
 'org-capture-goto-last-stored :around
 #'emacsvox--advice-org-capture-goto-last-stored-around
 '((name . emacsvox)))

(advice-add
 'org-capture-goto-target :after
 #'emacsvox--advice-org-capture-goto-target-after
 '((name . emacsvox)))

(advice-add
 'org-capture-finalize :around
 #'emacsvox--advice-org-capture-finalize-around
 '((name . emacsvox)))

(advice-add
 'org-capture-refile :around
 #'emacsvox--advice-org-capture-refile-around
 '((name . emacsvox)))

(advice-add
 'org-capture-kill :after
 #'emacsvox--advice-org-capture-kill-after
 '((name . emacsvox)))

(advice-add 'org-refile-goto-last-stored :around
            #'emacsvox--advice-org-refile-goto-last-stored-around
            '((name . emacsvox)))

(emacsvox-org--advise :around emacsvox-org--refile-command
  org-refile org-refile-copy org-refile-reverse org-agenda-refile)

(emacsvox-org--advise :around emacsvox-org--archive
  org-archive-subtree org-archive-subtree-default
  org-archive-to-archive-sibling)

;; Keep the hotlist command autoload here so it also activates capture feedback.

(defcustom emacsvox-org-hotlist (expand-file-name "~/.org/hotlist.org")
  "Emacsvox org hotlist location."
  :type 'file
  :group 'emacsvox-org)

;;;###autoload
(defun emacsvox-org-capture-link (&optional open)
  "Capture hyperlink to current context.
To use this command, first do `customize-variable'
`org-capture-template' and assign letter `h' to a template that
creates the hyperlink on capture.  Optional interactive prefix
arg just opens the file"
  (interactive "P")
  (require 'org)
  (require 'ol-eww)
  (cond
   (open (funcall-interactively #'find-file emacsvox-org-hotlist))
   (t
    (org-store-link nil)
    (org-capture nil "h"))))

;;; Export, preview and publishing

(advice-add
 'org-export--dispatch-action :before
 #'emacsvox--advice-org-export--dispatch-action-before
 '((name . emacsvox)))

(advice-add
 'org-md-export-as-markdown :after
 #'emacsvox--advice-org-md-export-as-markdown-after
 '((name . emacsvox)))

(add-hook
 'org-publish-after-publishing-hook
 #'emacsvox-org--publish-finished)

(advice-add
 'org-export-to-file :after #'emacsvox--advice-org-export-to-file-after
 '((name . emacsvox)))

;;; Source editing and Babel

(emacsvox-org--advise :after emacsvox-org--source-closed
  org-edit-src-exit org-edit-src-abort)

(emacsvox-org--advise :after emacsvox-org--source-opened
  org-edit-src-code org-edit-special org-switchb)

(emacsvox-org--advise :around emacsvox-org--babel-execute
  (org-babel-execute-src-block nil)
  (org-babel-execute-maybe nil)
  (org-babel-execute-buffer t)
  (org-babel-execute-subtree t))

(emacsvox-org--advise :around emacsvox-org--babel-navigate
  (org-babel-next-src-block org-source-block
                            source-block-navigation select-object)
  (org-babel-previous-src-block org-source-block
                                source-block-navigation select-object)
  (org-babel-goto-named-src-block org-source-block
                                  source-block-navigation large-movement)
  (org-babel-goto-src-block-head org-source-block
                                 source-block-navigation select-object)
  (org-babel-goto-named-result org-babel-result
                               source-result-navigation large-movement)
  (org-babel-open-src-block-result org-babel-result
                                   source-result-navigation open-object))

(emacsvox-org--advise :around emacsvox-org--babel-session
  org-babel-load-in-session org-babel-switch-to-session
  org-babel-switch-to-session-with-code
  org-babel-do-key-sequence-in-edit-buffer)

(emacsvox-org--advise :around emacsvox-org--babel-tangle
  org-babel-tangle org-babel-tangle-file)

(emacsvox-org--advise :around emacsvox-org--babel-edit
  (org-babel-remove-result-one-or-many
   source-results-removed delete-object)
  (org-babel-demarcate-block source-block-changed button)
  (org-babel-insert-header-arg source-block-changed button)
  (org-babel-mark-block source-block-marked mark-object))

(emacsvox-org--advise :around emacsvox-org--babel-inspect
  (org-babel-view-src-block-info "Source block information")
  (org-babel-expand-src-block "Source block expanded")
  (org-babel-check-src-block "Source block checked")
  (org-babel-sha1-hash "Source block hash calculated"))

;;; Commands with echo area results

(emacsvox-org--advise :around emacsvox-org--change-with-message
  (org-agenda-file-to-front org-content agenda-file-changed button
                            "Agenda file moved to the front")
  (org-agenda-set-restriction-lock org-content
                                   agenda-restriction-changed button
                                   "Agenda restriction set")
  (org-columns org-content column-view-changed open-object
               "Org column view changed")
  (org-evaluate-time-range org-content time-range-evaluated button
                           "Org time range evaluated")
  (org-remove-file org-content agenda-file-changed delete-object
                   "File removed from the agenda")
  (org-babel-lob-ingest org-source-block source-block-changed save-object
                        "Babel library ingested"))

;; Enable entry keys in any Org buffers that are already open.
(emacsvox-table-reader--register
 'org-mode #'emacsvox-org--table-snapshot #'emacsvox-org--table-submit)

(provide 'emacsvox-org)

;;; emacsvox-org.el ends here
