;;; emacsvox-terminal-registry.el --- Register terminal readers and editor profiles  -*- lexical-binding: t; -*-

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

;; Reader entries name the callbacks that recognise a view and follow
;; its controls.  Load an editor detector independently of its interpreter.
;; The boundary tests check each callback and its owning library.

;;; Code:

(require 'emacsvox-terminal-session)

(eval-when-compile (require 'cl-lib))

(autoload 'emacsvox-eat--editor-call "emacsvox-terminal-editor")
(autoload 'emacsvox-eat--present-editor-results "emacsvox-terminal-editor")
(autoload 'emacsvox-eat--editor-blank-row "emacsvox-terminal-editor")

(defconst emacsvox-eat--readers
  '((repl :library emacsvox-terminal-repl :selective t
          :launch emacsvox-eat--repl-open :track emacsvox-eat--repl-observe
          :interpret emacsvox-eat--repl-key :resolve emacsvox-eat--repl-resolve
          :after-echo emacsvox-eat--repl-after-echo :recover-field emacsvox-eat--repl-recover
          :reply-keys (?\C-c)
          :explanations ((continuation . "Interpreter needs another line")))
    (pager :library emacsvox-terminal-pager :selective t
           :launch emacsvox-eat--pager-open :track emacsvox-eat--pager-observe
           :interpret emacsvox-eat--pager-key :resolve emacsvox-eat--pager-resolve
           :receive emacsvox-eat--pager-result
           :describe emacsvox-eat--pager-describe :recover emacsvox-eat--pager-recover
           :expiry-reasons (page-incomplete scroll-unconfirmed)
           :explanations ((pager-page . "Page selected for speech")
                          (pager-line . "New line selected for speech")
                          (page-incomplete . "Page incomplete at the deadline")
                          (scroll-unconfirmed . "One-line scroll unconfirmed at the deadline")))
    (finder :library emacsvox-terminal-finder :label "Finder" :reason finder-choice
            :observe emacsvox-eat--finder-display :key emacsvox-eat--finder-key
            :result emacsvox-eat--finder-result :describe emacsvox-eat--finder-describe
            :resume-offset emacsvox-eat--finder-resume-offset
            :accepted-rows emacsvox-eat--finder-accepted-rows
            :explanations ((finder-choice . "Current match selected for speech")))
    (mixer :library emacsvox-terminal-mixer :label "Mixer" :reason mixer-control
           :observe emacsvox-eat--mixer-display :key emacsvox-eat--mixer-operation
           :result emacsvox-eat--mixer-result :describe emacsvox-eat--mixer-describe
           :resume-offset emacsvox-eat--border-resume-offset
           :explanations ((mixer-control . "Control selected for speech")))
    (htop :library emacsvox-terminal-process-viewer :label "htop" :reason process-selection :prompt-only t
          :observe emacsvox-eat--htop-display :key emacsvox-eat--htop-key
          :result emacsvox-eat--htop-result :describe emacsvox-eat--process-describe
          :explanations ((process-selection . "Selected process confirmed")))
    (top :library emacsvox-terminal-process-viewer :label "top" :reason process-table :prompt-only t
         :observe emacsvox-eat--top-display :key emacsvox-eat--top-key
         :result emacsvox-eat--top-result :describe emacsvox-eat--process-describe
         :explanations ((process-table . "Process table confirmed")))
    (mc :library emacsvox-terminal-midnight-commander :label "Midnight Commander" :reason file-selection
        :prompt-only t :field-feedback t
        :observe emacsvox-eat--mc-display :key emacsvox-eat--mc-key
        :result emacsvox-eat--mc-result :describe emacsvox-eat--mc-describe
        :explanations ((file-selection . "Midnight Commander selection confirmed")
                       (file-viewer-page . "File viewer page selected for speech")
                       (file-viewer-line . "New file viewer line selected for speech")))
    (dialogue :library emacsvox-terminal-dialogue :label "Dialogue" :reason dialogue-control
              :observe emacsvox-eat--dialogue-display :key emacsvox-eat--dialogue-operation
              :result emacsvox-eat--dialogue-result :describe emacsvox-eat--dialogue-describe
              :resume-offset emacsvox-eat--border-resume-offset
              :prompt-position emacsvox-eat--dialogue-prompt-position
              :covered-rows emacsvox-eat--dialogue-limits
              :view-operations (accept cancel) :field-feedback t
              :explanations ((dialogue-control . "Dialogue control selected for speech")))
    (patch :library emacsvox-terminal-git-patch :label "Git staging" :reason staging-question :prompt-only t
           :observe emacsvox-eat--patch-observe :key emacsvox-eat--patch-key :covered-rows emacsvox-eat--patch-limits
           :result emacsvox-eat--patch-result :describe emacsvox-eat--patch-describe
           :view-operations (open accept cancel)
           :explanations ((staging-question . "Staging question selected for speech")))
    (nano :library emacsvox-terminal-nano :display-library emacsvox-terminal-nano-display
          :profile t :name "Nano" :label "Editor"
          :detect emacsvox-eat--nano-display-p :visible emacsvox-eat--nano-display-p
          :entry emacsvox-eat--nano-entry-prompt :opening emacsvox-eat--nano-opening
          :return emacsvox-eat--nano-shell-return-p :evidence emacsvox-eat--nano-evidence
          :motions (1 2 5 14 16 home end prior next) :input-keys (C-left C-right)
          :interpret emacsvox-eat--nano-interpret :resolve emacsvox-eat--nano-resolve
          :present emacsvox-eat--present-editor-results
          :cancel emacsvox-eat--nano-clear-input :reset emacsvox-eat--nano-clear-input
          :describe emacsvox-eat--nano-describe :cursor emacsvox-eat--nano-cursor-line
          :blank emacsvox-eat--editor-blank-row)
    (vim :library emacsvox-terminal-vim :display-library emacsvox-terminal-vim-display
         :profile t :name "Vim" :label "Editor"
         :detect emacsvox-eat--vim-display-p :visible emacsvox-eat--vim-visible-p
         :entry emacsvox-eat--vim-entry-prompt :return emacsvox-eat--vim-shell-return-p
         :evidence emacsvox-eat--vim-evidence :motions (?h ?j ?k ?l ?w ?b ?e)
         :input-keys (escape C-left C-right)
         :interpret emacsvox-eat--vim-interpret :resolve emacsvox-eat--vim-resolve
         :quiet-plan emacsvox-eat--vim-quiet-plan :quiet-result emacsvox-eat--vim-quiet-result
         :present emacsvox-eat--present-editor-results
         :cancel emacsvox-eat--vim-clear-input :reset emacsvox-eat--vim-clear-state
         :describe emacsvox-eat--vim-describe :cursor emacsvox-eat--vim-cursor-line :blank emacsvox-eat--editor-blank-row
         :selection emacsvox-eat--vim-selected-rows :selection-row emacsvox-eat--vim-selection-row-text))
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
Profiles receive time through `emacsvox-eat--profile-call'. Their :evidence
includes :deadline while awaiting a redraw. An optional :quiet-plan can
request one :quiet-result check for an action without a visible change.
An :entry question takes precedence over the :opening description.
:input-keys selects which extra physical keys the terminal may forward.
All readers can supply :describe for review without a live terminal.")

(defun emacsvox-eat--defer-methods (options library keys)
  "Autoload the callbacks for KEYS in OPTIONS from LIBRARY."
  (dolist (key keys)
    (when-let* ((method (plist-get options key)))
      (autoload method (symbol-name library)))))

(defun emacsvox-eat--load-reader (options)
  "Load the reader in OPTIONS, deferring editor callbacks until used."
  (let ((library (plist-get options :library)))
    (if (plist-get options :profile)
        (progn
          (emacsvox-eat--defer-methods
           options (or (plist-get options :display-library) library)
           '(:detect :visible :entry :opening :describe :cursor :selection-row))
          (emacsvox-eat--defer-methods
           options library
           '(:return :evidence :interpret :resolve :cancel :reset
             :selection :quiet-plan :quiet-result)))
      (require library))))

(dolist (reader emacsvox-eat--readers)
  (emacsvox-eat--load-reader (cdr reader)))

(defun emacsvox-eat--profile-reader (&optional profile)
  "Return operations for PROFILE, defaulting to the active input profile."
  (let ((kind (or profile emacsvox-eat-application-profile)))
    (unless (eq kind 'terminal)
      (let ((options (cdr (assq kind emacsvox-eat--readers))))
        (and (plist-get options :profile) options)))))

(defun emacsvox-eat--profile-call (operation &rest args)
  "Call the active profile's OPERATION with ARGS if it supplies one."
  (when-let* ((reader (emacsvox-eat--profile-reader))
              (method (plist-get reader operation)))
    (if (memq operation '(:interpret :resolve :cancel :reset))
        (emacsvox-eat--editor-call reader operation args)
      (apply method args))))

(defun emacsvox-eat--detect-profile (screen)
  "Find the first registered profile proved by SCREEN."
  (cl-loop for (kind . options) in emacsvox-eat--readers
           for detect = (plist-get options :detect)
           when (and detect (funcall detect screen)) return kind))

(defun emacsvox-eat--reader-property (context property)
  "Look up PROPERTY for the reader that owns CONTEXT."
  (plist-get (cdr (assq (plist-get context :kind) emacsvox-eat--readers)) property))

(defun emacsvox-eat--reader-first (property &rest arguments)
  "Return the first reader claim for PROPERTY with ARGUMENTS."
  (catch 'claimed
    (dolist (reader emacsvox-eat--readers)
      (when-let* (((not (plist-get (cdr reader) :profile)))
                  (method (plist-get (cdr reader) property))
                  (result (apply method arguments)))
        (throw 'claimed result)))))

(defun emacsvox-eat--activity-label (activity)
  "Return the reader's short name for ACTIVITY."
  (or (plist-get activity :label) (emacsvox-eat--reader-property activity :label)))

(defun emacsvox-eat--reader-explanation (reason)
  "Return a reader's fixed explanation of REASON after the view has changed."
  (seq-some (lambda (reader) (alist-get reason (plist-get (cdr reader) :explanations)))
            emacsvox-eat--readers))

(defun emacsvox-eat--expired-reason-p (reason)
  "Whether REASON explains an action that expired, even after a fallback."
  (or (eq reason 'activity-unconfirmed)
      (seq-some (lambda (reader) (memq reason (plist-get (cdr reader) :expiry-reasons)))
                emacsvox-eat--readers)))

(provide 'emacsvox-terminal-registry)
;;; emacsvox-terminal-registry.el ends here
