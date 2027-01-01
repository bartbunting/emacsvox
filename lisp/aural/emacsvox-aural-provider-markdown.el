;;; emacsvox-aural-provider-markdown.el --- Data-only Markdown aural provider -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, multimedia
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

;; Register Markdown structure and its compatibility presentation without
;; loading markdown-mode.  Live fact capture remains in emacsvox-markdown.el.

;;; Code:

(require 'emacsvox-aural-schemes)
(require 'emacsvox-aural-provider-workflows)

(defconst emacsvox-markdown-aural-semantics
  '((markdown-content
     :kind role
     :summary "Ordinary prose content in a Markdown document"
     :owner markdown
     :occasions
     (navigation continuous state-change edit inspection notification)
     :phases (before content after))
    (markdown-list-item
     :kind role
     :summary "One ordered or unordered Markdown list item"
     :owner markdown
     :occasions
     (navigation continuous state-change edit inspection notification)
     :phases (before content after))
    (markdown-task
     :kind role
     :summary "A Markdown task-list item"
     :owner markdown
     :occasions
     (navigation continuous state-change edit inspection notification)
     :phases (before content after))
    (markdown-link
     :kind role
     :summary "A Markdown link, image, or reference"
     :owner markdown
     :occasions
     (navigation continuous state-change edit inspection notification)
     :phases (before content after))
    (markdown-code-block
     :kind role
     :summary "A fenced or indented Markdown code block"
     :owner markdown
     :occasions
     (navigation continuous state-change edit inspection notification)
     :phases (before content after))
    (markdown-table-row
     :kind role
     :summary "One logical row of a Markdown table"
     :owner markdown
     :occasions
     (navigation continuous state-change edit inspection notification)
     :phases (before content after))
    (markdown-table-cell
     :kind role
     :summary "The selected cell in a Markdown table"
     :owner markdown
     :occasions (navigation edit state-change inspection)
     :phases (before content after))
    (markdown-table-row-number
     :kind attribute
     :summary "The logical row, counting from one and skipping separators"
     :owner markdown
     :roles (markdown-table-cell markdown-table-row)
     :value-type integer)
    (markdown-table-column-number
     :kind attribute
     :summary "The logical column of the selected cell, counting from one"
     :owner markdown
     :roles (markdown-table-cell markdown-table-row)
     :value-type integer)
    (markdown-table-action
     :kind attribute
     :summary "The completed Markdown table edit, including automatic row insertion"
     :owner markdown
     :value-type symbol
     :allowed-values (insert-row delete-row move-row insert-column delete-column
                      move-column align transpose))
    (markdown-table-presentation
     :kind attribute
     :summary "Which part of the Markdown table the command describes"
     :owner markdown
     :roles (markdown-table-cell markdown-table-row)
     :value-type symbol
     :allowed-values (cell row column context dimensions))
    (markdown-footnote
     :kind role
     :summary "A Markdown footnote definition or reference"
     :owner markdown
     :occasions
     (navigation continuous state-change edit inspection notification)
     :phases (before content after))
    (markdown-separator
     :kind role
     :summary "A thematic or structural separator in Markdown"
     :owner markdown
     :occasions
     (navigation continuous state-change edit inspection notification)
     :phases (before content after))
    (markdown-code-part
     :kind attribute
     :summary "The opening fence, code body or closing fence of a Markdown block"
     :owner markdown
     :roles (markdown-code-block)
     :value-type symbol
     :allowed-values (opening body closing))
    (markdown-language
     :kind attribute
     :summary "The declared language of a Markdown fenced code block"
     :owner markdown
     :roles (markdown-code-block)
     :value-type string)
    (markdown-list-kind
     :kind attribute
     :summary "Whether a Markdown list item is ordered or unordered"
     :owner markdown
     :roles (markdown-list-item markdown-task)
     :value-type symbol
     :allowed-values (ordered unordered))
    (markdown-task-state
     :kind attribute
     :summary "Whether a Markdown task is checked or unchecked"
     :owner markdown
     :roles (markdown-task)
     :value-type symbol
     :allowed-values (checked unchecked))
    (markdown-navigation-kind
     :kind attribute
     :summary "Whether Markdown navigation was by line or structure"
     :owner markdown
     :roles
     (heading markdown-content markdown-list-item markdown-task markdown-link
              markdown-code-block markdown-table-row markdown-table-cell markdown-footnote
              markdown-separator)
     :value-type symbol
     :allowed-values (line structural))
    (markdown-reading-mode-state
     :kind attribute
     :summary "Whether markup-stripping speech is enabled in a Markdown buffer"
     :owner markdown
     :roles (markdown-content markdown-code-block)
     :value-type symbol
     :allowed-values (enabled disabled))
    (checked
     :kind state
     :summary "A checkable item is complete"
     :owner markdown
     :roles (markdown-task)
     :occasions (navigation continuous state-change edit inspection)
     :phases (before content after))
    (unchecked
     :kind state
     :summary "A checkable item is incomplete"
     :owner markdown
     :roles (markdown-task)
     :occasions (navigation continuous state-change edit inspection)
     :phases (before content after))
    (markdown-heading-navigated
     :kind event
     :summary "Structural navigation arrived at a Markdown heading"
     :owner markdown
     :occasions (navigation)
     :phases (before content after))
    (markdown-link-navigated
     :kind event
     :summary "Navigation arrived at a Markdown link"
     :owner markdown
     :occasions (navigation)
     :phases (before content after))
    (markdown-structure-navigated
     :kind event
     :summary "A Markdown structural navigation command moved point"
     :owner markdown
     :occasions (navigation)
     :phases (before content after))
    (markdown-operation-completed
     :kind event
     :summary "A Markdown validation or export operation completed"
     :owner markdown
     :occasions (notification state-change)
     :phases (before content after))
    (markdown-completion-completed
     :kind event
     :summary "A Markdown completion command updated document content"
     :owner markdown
     :occasions (edit)
     :phases (before content after))
    (markdown-code-edit-opened
     :kind event
     :summary "A dedicated editor for a Markdown code block was opened"
     :owner markdown
     :occasions (state-change)
     :phases (before content after)))
  "Semantic definitions owned by the Markdown integration.")

(defconst emacsvox-markdown-aural-compatibility-fragment
  `(:schema-version 1
    :id markdown-compatibility
    :summary "Compatibility cues for semantic Markdown presentation"
    :rules
    (,@(emacsvox-aural--heading-voice-rules 'markdown 6)
     (:id markdown-line-separator-compatibility
      :match
      (:role markdown-separator :module markdown :occasion navigation
       :markdown-navigation-kind line)
      :render
      (:before
       ((:id markdown-line-separator-cue :kind cue :cue item))))
     (:id markdown-line-code-block-compatibility
      :match
      (:role markdown-code-block :module markdown :occasion navigation
       :markdown-navigation-kind line :markdown-code-part opening)
      :render
      (:before
       ((:id markdown-line-code-block-cue :kind cue :cue open-object))))
     (:id markdown-line-code-end
      :match
      (:role markdown-code-block :module markdown :occasion navigation
       :markdown-navigation-kind line :markdown-code-part closing)
      :render
      (:before
       ((:id markdown-line-code-end-cue :kind cue :cue close-object))))
     (:id markdown-line-code-start-label
      :match
      (:role markdown-code-block :module markdown :occasion navigation
       :markdown-navigation-kind line :markdown-code-part opening
       :markdown-reading-mode-state enabled)
      :render
      (:before
       ((:id markdown-line-code-start-speech :kind speech :text "Code block"))))
     (:id markdown-line-code-end-label
      :match
      (:role markdown-code-block :module markdown :occasion navigation
       :markdown-navigation-kind line :markdown-code-part closing
       :markdown-reading-mode-state enabled)
      :render
      (:before
       ((:id markdown-line-code-end-speech :kind speech :text "End of code block"))))
     (:id markdown-line-heading-compatibility
      :match
      (:role heading :module markdown :occasion navigation
       :markdown-navigation-kind line)
      :render
      (:before
       ((:id markdown-line-heading-cue :kind cue :cue section))))
     (:id markdown-line-task-compatibility
      :match
      (:role markdown-task :module markdown :occasion navigation
       :markdown-navigation-kind line)
      :render
      (:before
       ((:id markdown-line-task-cue :kind cue :cue mark-object))))
     (:id markdown-heading-navigation-compatibility
      :match
      (:role heading :module markdown :event markdown-heading-navigated
       :occasion navigation)
      :render
      (:before
       ((:id markdown-heading-navigation-cue
         :kind cue :cue large-movement))))
     (:id markdown-link-navigation-compatibility
      :match
      (:role markdown-link :module markdown :event markdown-link-navigated
       :occasion navigation)
      :render
      (:before
       ((:id markdown-link-navigation-cue :kind cue :cue button))
       :content (:voice link)))
     (:id markdown-structure-navigation-compatibility
      :match
      (:module markdown :event markdown-structure-navigated
       :occasion navigation)
      :render
      (:before
       ((:id markdown-structure-navigation-cue
         :kind cue :cue large-movement))))
     (:id markdown-task-navigation-compatibility
      :match
      (:role markdown-task :module markdown :event markdown-structure-navigated
       :occasion navigation)
      :render
      (:before
       (:remove (markdown-structure-navigation-cue)
        :append ((:id markdown-task-navigation-cue :kind cue :cue mark-object)))))
     (:id markdown-visibility-compatibility
      :match
      (:role heading :module markdown :event visibility-changed
       :occasion state-change :visibility folded)
      :render
      (:before
       ((:id markdown-visibility-cue :kind cue :cue close-object))))
     (:id markdown-heading-opened
      :match
      (:role heading :module markdown :event visibility-changed
       :occasion state-change :visibility expanded)
      :render
      (:before
       ((:id markdown-visibility-cue :kind cue :cue open-object))))
     (:id markdown-edit-compatibility
      :match (:module markdown :event object-changed :occasion edit)
      :render
      (:before
       ((:id markdown-edit-cue :kind cue :cue large-movement))))
     (:id markdown-cut-compatibility
      :match (:module markdown :event object-changed :occasion edit :kill-ring-result cut)
      :render (:before (:remove (markdown-edit-cue))))
     (:id markdown-declined-cut-compatibility
      :match (:module markdown :event object-changed :occasion edit :kill-ring-result cut-declined)
      :render (:before (:remove (markdown-edit-cue))))
     ,@(cl-loop
        for (action cue label) in
        '((insert-row open-object "Row inserted")
          (delete-row delete-object "Row deleted")
          (insert-column open-object "Column inserted")
          (delete-column delete-object "Column deleted")
          (move-row button)
          (move-column button)
          (align button "Table aligned")
          (transpose button "Table transposed"))
        for name = (format "markdown-table-%s" action)
        collect
        `(:id ,(intern name)
          :match (:module markdown :occasion edit :event object-changed
                  :markdown-table-action ,action)
          :render
          (:before
           (:remove (markdown-edit-cue)
            :append
            ((:id ,(intern (concat name "-cue")) :kind cue :cue ,cue)
             ,@(when label
                 `((:id ,(intern (concat name "-label")) :kind speech :text ,label))))))))
     (:id markdown-operation-compatibility
      :match
      (:module markdown :event markdown-operation-completed
       :occasion notification)
      :render
      (:before
       ((:id markdown-operation-cue :kind cue :cue task-done))))
     (:id markdown-completion-compatibility
      :match
      (:module markdown :event markdown-completion-completed
       :occasion edit)
      :render
      (:before
       ((:id markdown-completion-cue :kind cue :cue complete))))
     (:id markdown-code-edit-opened-compatibility
      :match
      (:module markdown :event markdown-code-edit-opened
       :occasion state-change)
      :render
      (:before
       ((:id markdown-code-edit-opened-cue
         :kind cue :cue open-object))))))
  "Default Markdown presentation that preserves established feedback.")

(defconst emacsvox-markdown-aural-feature-fragments
  '((:schema-version 1
     :id markdown-heading-level-labels
     :summary "Speak Markdown heading levels before heading contents"
     :rules
     ((:id markdown-heading-level-label
       :match
       (:role heading :module markdown :requires (level)
        :occasion navigation)
       :render
       (:before
        (:prepend
         ((:id markdown-heading-level-label-action
           :kind speech :text-template "Heading {level}")))))))
    (:schema-version 1
     :id markdown-task-state-labels
     :summary "Speak checked and unchecked state after Markdown tasks"
     :rules
     ((:id markdown-task-checked-label
       :match
       (:role markdown-task :module markdown :state checked)
       :render
       (:after
        (:append
         ((:id markdown-task-checked-label-action
           :kind speech :text "checked")))))
      (:id markdown-task-unchecked-label
       :match
       (:role markdown-task :module markdown :state unchecked)
       :render
       (:after
        (:append
         ((:id markdown-task-unchecked-label-action
           :kind speech :text "unchecked"))))))))
  "Optional built-in Markdown presentation layers.")

(defun emacsvox-markdown-register-aural-presentation ()
  "Register Markdown semantics, compatibility rules, and feature fragments."
  (dolist (definition emacsvox-markdown-aural-semantics)
    (let ((id (car definition))
          (metadata (cdr definition)))
      (unless (emacsvox-aural-semantic id)
        (apply #'emacsvox-aural-register-semantic id metadata))))
  (emacsvox-aural-validate-registry)
  (unless
      (gethash
       'markdown-compatibility emacsvox-aural-module-fragment-registry)
    (emacsvox-aural-register-module-fragment
     'markdown emacsvox-markdown-aural-compatibility-fragment
     :source "emacsvox-aural-provider-markdown"))
  (dolist (data emacsvox-markdown-aural-feature-fragments)
    (unless (emacsvox-aural-feature-fragment-entry (plist-get data :id))
      (emacsvox-aural-register-feature-fragment
       data :built-in t :source "emacsvox-aural-provider-markdown"
       :collection 'markdown))))

(emacsvox-markdown-register-aural-presentation)

(provide 'emacsvox-aural-provider-markdown)

;;; emacsvox-aural-provider-markdown.el ends here
