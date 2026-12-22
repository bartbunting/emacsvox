;;; emacsvox-terminal-catalogue.el --- Terminal reader and profile catalogue  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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

;; Keep the registration data available to settings search without loading
;; an adapter or interpreting any terminal content. The registry resolves
;; callbacks when the terminal needs them.

;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'subr-x)

(defconst emacsvox-terminal--readers
  '((repl :library emacsvox-terminal-repl :selective t
          :launch emacsvox-terminal--repl-open :track emacsvox-terminal--repl-observe
          :interpret emacsvox-terminal--repl-key :resolve emacsvox-terminal--repl-resolve
          :after-echo emacsvox-terminal--repl-after-echo :recover-field emacsvox-terminal--repl-recover
          :reply-keys (?\C-c)
          :explanations ((continuation . "Interpreter needs another line")))
    (pager :library emacsvox-terminal-pager :selective t
           :launch emacsvox-terminal--pager-open :track emacsvox-terminal--pager-observe
           :interpret emacsvox-terminal--pager-key :resolve emacsvox-terminal--pager-resolve
           :receive emacsvox-terminal--pager-result
           :describe emacsvox-terminal--pager-describe :recover emacsvox-terminal--pager-recover
           :expiry-reasons (page-incomplete scroll-unconfirmed)
           :explanations ((pager-page . "Page selected for speech")
                          (pager-line . "New line selected for speech")
                          (page-incomplete . "Page incomplete at the deadline")
                          (scroll-unconfirmed . "One-line scroll unconfirmed at the deadline")))
    (finder :library emacsvox-terminal-finder :label "Finder" :reason finder-choice
            :observe emacsvox-terminal--finder-display :key emacsvox-terminal--finder-key
            :result emacsvox-terminal--finder-result :describe emacsvox-terminal--finder-describe
            :resume-offset emacsvox-terminal--finder-resume-offset
            :accepted-rows emacsvox-terminal--finder-accepted-rows
            :explanations ((finder-choice . "Current match selected for speech")))
    (mixer :library emacsvox-terminal-mixer :label "Mixer" :reason mixer-control
           :observe emacsvox-terminal--mixer-display :key emacsvox-terminal--mixer-operation
           :result emacsvox-terminal--mixer-result :describe emacsvox-terminal--mixer-describe
           :resume-offset emacsvox-terminal--border-resume-offset
           :explanations ((mixer-control . "Control selected for speech")))
    (htop :library emacsvox-terminal-process-viewer :label "htop" :reason process-selection :prompt-only t
          :observe emacsvox-terminal--htop-display :key emacsvox-terminal--htop-key
          :result emacsvox-terminal--htop-result :describe emacsvox-terminal--process-describe
          :explanations ((process-selection . "Selected process confirmed")))
    (top :library emacsvox-terminal-process-viewer :label "top" :reason process-table :prompt-only t
         :observe emacsvox-terminal--top-display :key emacsvox-terminal--top-key
         :result emacsvox-terminal--top-result :describe emacsvox-terminal--process-describe
         :explanations ((process-table . "Process table confirmed")))
    (mc :library emacsvox-terminal-midnight-commander :label "Midnight Commander" :reason file-selection
        :prompt-only t :field-feedback t
        :observe emacsvox-terminal--mc-display :key emacsvox-terminal--mc-key
        :result emacsvox-terminal--mc-result :describe emacsvox-terminal--mc-describe
        :explanations ((file-selection . "Midnight Commander selection confirmed")
                       (file-viewer-page . "File viewer page selected for speech")
                       (file-viewer-line . "New file viewer line selected for speech")))
    (dialogue :library emacsvox-terminal-dialogue :label "Dialogue" :reason dialogue-control
              :observe emacsvox-terminal--dialogue-display :key emacsvox-terminal--dialogue-operation
              :result emacsvox-terminal--dialogue-result :describe emacsvox-terminal--dialogue-describe
              :resume-offset emacsvox-terminal--border-resume-offset
              :prompt-position emacsvox-terminal--dialogue-prompt-position
              :covered-rows emacsvox-terminal--dialogue-limits
              :view-operations (accept cancel) :field-feedback t
              :explanations ((dialogue-control . "Dialogue control selected for speech")))
    (patch :library emacsvox-terminal-git-patch :label "Git staging" :reason staging-question :prompt-only t
           :observe emacsvox-terminal--patch-observe :key emacsvox-terminal--patch-key :covered-rows emacsvox-terminal--patch-limits
           :result emacsvox-terminal--patch-result :describe emacsvox-terminal--patch-describe
           :view-operations (open accept cancel)
           :explanations ((staging-question . "Staging question selected for speech")))
    (nano :library emacsvox-terminal-nano :display-library emacsvox-terminal-nano-display
          :profile t :name "Nano" :label "Editor" :menu-key "4"
          :menu-help "hear movement, edits, search and save prompts until you leave the pane or Nano"
          :detect emacsvox-terminal--nano-display-p :visible emacsvox-terminal--nano-display-p
          :entry emacsvox-terminal--nano-entry-prompt :opening emacsvox-terminal--nano-opening
          :return emacsvox-terminal--nano-shell-return-p :evidence emacsvox-terminal--nano-evidence
          :motions (1 2 5 14 16 home end prior next) :input-keys (C-left C-right)
          :interpret emacsvox-terminal--nano-interpret :resolve emacsvox-terminal--nano-resolve
          :present emacsvox-terminal--present-editor-results
          :cancel emacsvox-terminal--nano-clear-input :reset emacsvox-terminal--nano-clear-input
          :describe emacsvox-terminal--nano-describe :cursor emacsvox-terminal--nano-cursor-line
          :blank emacsvox-terminal--editor-blank-row)
    (vim :library emacsvox-terminal-vim :display-library emacsvox-terminal-vim-display
         :profile t :name "Vim" :label "Editor" :menu-key "2"
         :menu-help "hear modes, movements, edits and command results until you leave the pane or Vim"
         :detect emacsvox-terminal--vim-display-p :visible emacsvox-terminal--vim-visible-p
         :entry emacsvox-terminal--vim-entry-prompt :return emacsvox-terminal--vim-shell-return-p
         :evidence emacsvox-terminal--vim-evidence :motions (?h ?j ?k ?l ?w ?b ?e)
         :input-keys (escape C-left C-right)
         :interpret emacsvox-terminal--vim-interpret :resolve emacsvox-terminal--vim-resolve
         :quiet-plan emacsvox-terminal--vim-quiet-plan :quiet-result emacsvox-terminal--vim-quiet-result
         :present emacsvox-terminal--present-editor-results
         :cancel emacsvox-terminal--vim-clear-input :reset emacsvox-terminal--vim-clear-state
         :describe emacsvox-terminal--vim-describe :cursor emacsvox-terminal--vim-cursor-line :blank emacsvox-terminal--editor-blank-row
         :selection emacsvox-terminal--vim-selected-rows :selection-row emacsvox-terminal--vim-selection-row-text))
  "Ordered private readers.  The first matching reader claims the evidence.
:library supplies the reader.  A profile can defer its interpreter
by putting recognition and visible text in a separate :display-library.
For controls, :observe returns a context with :kind, :key an operation
and :result a confirmed selection or an explicit :outcome as below.
A missing selection keeps waiting.
An optional :selection-id in a complete context identifies the same
selection across refreshes while moving or leaving a control.
A visible field with :replace-field can replace its entire value on
input. The same :selection-id and a matching input echo are required.
An optional :exit-row marks a control footer that a shell prompt can
replace on cancellation. With :exit-command the nearest visible shell
command can also identify the program that just closed. Only the
prompt can be recovered this way.
Selective readers propose plans with :launch or :interpret.  Their
:track returns display changes and :resolve returns nil to yield, or
an :outcome of waiting, quiet or results.  Only results carry ordered
triples of type, reason and value.  Quiet suppresses fallback speech.
An unclaimed submission can open another reader via :receive.  Its
:interpret can return the symbol return to resume the confirmed caller.
Profile :menu-key and :menu-help describe the manual choice. Keys stay
independent of recognition order. Profiles receive time through
`emacsvox-terminal--profile-call'. Their :evidence includes :deadline
while awaiting a redraw. An optional :quiet-plan can
request one :quiet-result check for an action without a visible change.
An :entry question takes precedence over the :opening description.
:input-keys selects which extra physical keys the terminal may forward.
All readers can supply :describe for review without a live terminal.")

(defun emacsvox-terminal--reader-explanation (reason)
  "Return a reader's fixed explanation of REASON after the view has changed."
  (seq-some (lambda (reader) (alist-get reason (plist-get (cdr reader) :explanations)))
            emacsvox-terminal--readers))

(defun emacsvox-terminal--profile-choices ()
  "Return (VALUE KEY NAME EFFECT) for each selectable terminal profile.
Keep the shell and automatic choices available independently of the
registered editors. Reading this list never loads the named libraries."
  (let* ((by-key (lambda (a b) (string< (cadr a) (cadr b))))
         (editors (sort (cl-loop for (kind . options) in emacsvox-terminal--readers
                                 when (plist-get options :profile)
                                 collect (list kind (plist-get options :menu-key)
                                               (plist-get options :name)
                                               (plist-get options :menu-help)))
                        by-key))
         (names (cons "the shell" (mapcar #'caddr editors)))
         (targets (if (cdr names)
                      (concat (string-join (butlast names) ", ") " or " (car (last names)))
                    (car names))))
    (sort (append
           (list '(terminal "1" "Terminal"
                            "use shell and application feedback until you leave the pane or application")
                 (list 'automatic "3" "Automatic"
                       (concat "follow " targets " in the active pane")))
           editors)
          by-key)))

(provide 'emacsvox-terminal-catalogue)
;;; emacsvox-terminal-catalogue.el ends here
