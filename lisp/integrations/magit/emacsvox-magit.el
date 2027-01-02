;;; emacsvox-magit.el --- Speech-enable MAGIT -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop magit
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
;; MAGIT ==  Git interface in Emacs
;; git clone git://github.com/magit/magit.git

;;   Required modules:
;;; Code:

(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-provider-workflows)

;;; Forward declarations:

(declare-function magit-current-section "magit-section" ())
(declare-function magit-section-internal-region-p "magit-section" (&optional section))
(declare-function magit-section-hidden "magit-section" (section))
(declare-function magit-region-values "magit-section" (&optional condition multiple))
(declare-function magit-diff-scope "magit-diff" (&optional section strict))
(declare-function magit-diff--file-section "magit-diff" ())
(declare-function magit-diff--hunk-section "magit-diff" ())
(declare-function magit-diff-on-removed-line-p "magit-diff" ())
(declare-function emacsvox-speak--remember-visited-path "emacsvox-speak-status" (source))
(declare-function emacsvox-speak--protect-path "emacsvox-speak-status" (path &optional basename))
(declare-function emacsvox-speak--remember-name "emacsvox-speak-status" (source))
(declare-function emacsvox-speak--copy-path-masks "emacsvox-speak-status" (target source offset))

(defvar emacsvox--message-presenter)
(defvar emacsvox-speak-messages)
(defvar git-commit-mode)
(defvar magit-blame-mode)
(defvar magit-buffer-file-name)
(defvar magit-buffer-diff-range)
(defvar magit-buffer-locked-p)
(defvar magit-buffer-revision)
(defvar magit-buffer-revision-oid)
(defvar magit-blob-mode)
(defvar magit-diff-fontify-hunk)
(defvar magit-diff-refine-hunk)
(defvar magit-display-buffer-noselect)
(defvar magit-log-margin-show-shortstat)
(defvar magit-mouse-set-point-hook)
(defvar magit-refs-show-commit-count)
(defvar magit--right-margin-config)
(defvar transient-current-command)
(defvar with-editor-post-cancel-hook)
(defvar with-editor-post-finish-hook)

;;;  Map voices to faces:

(defconst emacsvox-magit--face-voice-map
  '((git-commit-comment-action voice-annotate)
    (git-commit-comment-branch-local voice-brighten)
    (git-commit-comment-branch-remote voice-smoothen)
    (git-commit-comment-button voice-lighten)
    (git-commit-comment-detached voice-monotone-extra)
    (git-commit-comment-file voice-lighten)
    (git-commit-comment-heading voice-bolden)
    (git-commit-keyword voice-animate)
    (git-commit-nonempty-second-line voice-bolden-and-animate)
    (git-commit-overlong-summary voice-bolden-and-animate)
    (git-commit-summary voice-bolden)
    (git-commit-trailer-token voice-annotate)
    (git-commit-trailer-value voice-lighten)
    (git-rebase-action voice-animate)
    (git-rebase-comment-hash inaudible)
    (git-rebase-comment-heading voice-bolden)
    (git-rebase-description voice-lighten)
    (git-rebase-hash inaudible)
    (git-rebase-killed-action voice-smoothen)
    (git-rebase-label voice-annotate)
    (magit-bisect-bad voice-animate)
   (magit-bisect-good voice-lighten)
   (magit-bisect-skip voice-monotone-extra)
   (magit-blame-date voice-bolden-and-animate)
   (magit-blame-dimmed voice-smoothen)
   (magit-blame-hash voice-monotone-extra)
   (magit-blame-heading voice-bolden)
   (magit-blame-highlight voice-brighten)
   (magit-blame-margin voice-smoothen)
   (magit-blame-name voice-animate)
   (magit-blame-summary voice-lighten)
   (magit-branch-current voice-lighten)
   (magit-branch-local voice-brighten)
   (magit-branch-remote voice-smoothen)
   (magit-branch-remote-head voice-bolden)
   (magit-branch-upstream voice-animate)
   (magit-branch-warning voice-bolden-and-animate)
   (magit-cherry-equivalent voice-lighten)
   (magit-cherry-unmatched voice-bolden)
   (magit-diff-added voice-animate-extra)
   (magit-diff-added-highlight voice-animate-extra)
   (magit-diff-added-indicator voice-animate-extra)
   (magit-diff-base voice-annotate)
   (magit-diff-base-heading voice-annotate)
   (magit-diff-base-highlight voice-animate)
   (magit-diff-base-indicator voice-annotate)
   (magit-diff-conflict-heading voice-bolden-extra)
   (magit-diff-conflict-heading-highlight voice-bolden-and-animate)
   (magit-diff-context voice-monotone-extra)
   (magit-diff-context-highlight voice-brighten)
   (magit-diff-file-heading voice-brighten)
   (magit-diff-file-heading-highlight voice-bolden-extra)
   (magit-diff-file-heading-selection voice-lighten)
   (magit-diff-hunk-heading voice-bolden)
   (magit-diff-hunk-heading-highlight voice-brighten)
   (magit-diff-hunk-heading-selection voice-lighten)
   (magit-diff-hunk-region voice-smoothen)
   (magit-diff-lines-boundary voice-monotone-extra)
   (magit-diff-lines-heading voice-lighten)
   (magit-diff-our voice-smoothen)
   (magit-diff-our-heading voice-smoothen)
   (magit-diff-our-highlight voice-lighten)
   (magit-diff-our-indicator voice-smoothen)
   (magit-diff-removed voice-monotone-extra)
   (magit-diff-removed-highlight voice-smoothen)
   (magit-diff-removed-indicator voice-monotone-extra)
   (magit-diff-revision-summary voice-monotone-extra)
   (magit-diff-revision-summary-highlight voice-animate-extra)
   (magit-diff-their voice-animate)
   (magit-diff-their-heading voice-animate)
   (magit-diff-their-highlight voice-bolden-and-animate)
   (magit-diff-their-indicator voice-animate)
   (magit-diff-whitespace-warning voice-monotone-medium)
   (magit-diffstat-added voice-animate)
   (magit-diffstat-removed voice-monotone-extra)
   (magit-dimmed voice-smoothen)
   (magit-filename voice-bolden)
   (magit-hash inaudible)
   (magit-head voice-bolden-medium)
   (magit-header-line voice-bolden)
   (magit-header-line-key voice-bolden-extra)
   (magit-header-line-log-select voice-animate)
   (magit-keyword voice-animate)
   (magit-keyword-squash voice-monotone-extra)
   (magit-log-author voice-monotone-extra)
   (magit-log-date voice-monotone-medium)
   (magit-log-graph voice-monotone)
   (magit-mode-line-process voice-animate)
   (magit-mode-line-process-error voice-bolden-and-animate)
   (magit-process-ng voice-bolden-and-animate)
   (magit-process-ok voice-lighten)
   (magit-reflog-amend voice-animate)
   (magit-reflog-checkout voice-smoothen)
   (magit-reflog-cherry-pick voice-lighten)
   (magit-reflog-commit voice-monotone-extra)
   (magit-reflog-merge voice-annotate)
   (magit-reflog-other voice-monotone-extra)
   (magit-reflog-rebase voice-lighten)
   (magit-reflog-remote voice-annotate)
   (magit-reflog-reset voice-lighten)
   (magit-refname voice-bolden)
   (magit-refname-pullreq voice-animate)
   (magit-refname-stash voice-monotone-extra)
   (magit-refname-wip voice-lighten)
   (magit-section-child-count voice-annotate)
   (magit-section-heading voice-bolden)
   (magit-section-heading-selection voice-bolden-medium)
   (magit-section-highlight voice-bolden)
   (magit-section-secondary-heading voice-bolden-medium)
   (magit-sequence-done voice-monotone-extra)
   (magit-sequence-drop voice-lighten)
   (magit-sequence-exec voice-annotate)
   (magit-sequence-head voice-bolden)
   (magit-sequence-onto voice-lighten)
   (magit-sequence-part voice-monotone-extra)
   (magit-sequence-pick voice-animate)
   (magit-sequence-stop voice-smoothen)
   (magit-signature-bad voice-animate)
   (magit-signature-error voice-bolden-and-animate)
   (magit-signature-expired voice-monotone-extra)
   (magit-signature-expired-key voice-monotone-medium)
   (magit-signature-good voice-smoothen)
   (magit-signature-revoked voice-bolden)
   (magit-signature-untrusted voice-brighten)
   (magit-tag voice-smoothen))
  "Voice personalities for the current Magit and Git editing faces.")

(defconst emacsvox-magit--unvoiced-faces
  '(magit-left-margin)
  "Magit faces intentionally left without a voice.
The left-margin face is purely graphical and contains no spoken content.")

(voice-setup-add-map emacsvox-magit--face-voice-map)

;;;  Pronunciations in Magit:
(emacsvox-pronounce-add-dictionary-entry
 'magit-mode
 emacsvox-pronounce-sha-checksum-pattern
 (cons 're-search-forward
       'emacsvox-pronounce-sha-checksum))
(emacsvox-pronounce-add-super 'magit-mode 'magit-commit-mode)
(emacsvox-pronounce-add-super 'magit-mode 'magit-revision-mode)
(emacsvox-pronounce-add-super 'magit-mode 'magit-log-mode)

(add-hook
 'magit-mode-hook
 'emacsvox-pronounce-refresh-pronunciations)

;;; Semantic aural presentation:

(defconst emacsvox-magit--no-local-aural-module
  (make-symbol "no-local-aural-module")
  "Sentinel recording that a minor Magit view inherited its aural module.")

(defvar-local emacsvox-magit--saved-aural-module
    emacsvox-magit--no-local-aural-module
  "Aural module that preceded a Magit minor view in the current buffer.")

(defvar-local emacsvox-magit--aural-context-owners nil
  "Active Magit minor views currently owning the buffer's aural context.")

(defvar emacsvox-magit--operation-detail nil
  "Dynamically bound detail for an operation dispatched through Magit.")

(defun emacsvox-magit-enable-aural-context ()
  "Identify the current Magit buffer to Aural Presentation."
  (setq-local emacsvox-aural-module 'magit)
  (add-hook
   'magit-section-movement-hook
   #'emacsvox-magit--section-moved nil t)
  (add-hook
   'magit-mouse-set-point-hook
   #'emacsvox-magit--section-moved nil t))

(add-hook 'magit-mode-hook #'emacsvox-magit-enable-aural-context)
(add-hook 'magit-repolist-mode-hook #'emacsvox-magit-enable-aural-context)
(add-hook 'git-rebase-mode-hook #'emacsvox-magit-enable-aural-context)

(defun emacsvox-magit--update-minor-mode-context (owner enabled)
  "Add or remove OWNER according to ENABLED and preserve prior context."
  (if enabled
      (progn
        (unless emacsvox-magit--aural-context-owners
          (setq
           emacsvox-magit--saved-aural-module
           (if (local-variable-p 'emacsvox-aural-module)
               emacsvox-aural-module
             emacsvox-magit--no-local-aural-module)))
        (cl-pushnew owner emacsvox-magit--aural-context-owners)
        (setq-local emacsvox-aural-module 'magit))
    (when (memq owner emacsvox-magit--aural-context-owners)
      (setq emacsvox-magit--aural-context-owners
            (delq owner emacsvox-magit--aural-context-owners))
      (unless emacsvox-magit--aural-context-owners
        (if
            (eq
             emacsvox-magit--saved-aural-module
             emacsvox-magit--no-local-aural-module)
            (kill-local-variable 'emacsvox-aural-module)
          (setq-local
           emacsvox-aural-module
           emacsvox-magit--saved-aural-module))
        (setq
         emacsvox-magit--saved-aural-module
         emacsvox-magit--no-local-aural-module)))))

(defun emacsvox-magit--update-blame-context ()
  "Update semantic ownership for the current Magit Blame minor view."
  (emacsvox-magit--update-minor-mode-context
   'blame (bound-and-true-p magit-blame-mode)))

(defun emacsvox-magit--update-blob-context ()
  "Update semantic ownership for the current Magit Blob minor view."
  (emacsvox-magit--update-minor-mode-context
   'blob (bound-and-true-p magit-blob-mode)))

(defun emacsvox-magit--update-commit-context ()
  "Update semantic ownership for the current Git Commit editor."
  (emacsvox-magit--update-minor-mode-context
   'commit (bound-and-true-p git-commit-mode)))

(add-hook 'magit-blame-mode-hook #'emacsvox-magit--update-blame-context)
(add-hook 'magit-blob-mode-hook #'emacsvox-magit--update-blob-context)
(add-hook 'git-commit-mode-hook #'emacsvox-magit--update-commit-context)

(defun emacsvox-magit-current-view-kind ()
  "Return the semantic kind of the current Magit-related view."
  (cond
   ((bound-and-true-p magit-blame-mode) 'blame)
   ((bound-and-true-p magit-blob-mode) 'blob)
   ((bound-and-true-p git-commit-mode) 'commit)
   ((derived-mode-p 'git-rebase-mode) 'rebase)
   ((derived-mode-p 'magit-repolist-mode) 'repositories)
   ((derived-mode-p 'magit-process-mode) 'process)
   ((derived-mode-p 'magit-status-mode) 'status)
   ((derived-mode-p 'magit-revision-mode) 'commit)
   ((derived-mode-p 'magit-refs-mode) 'refs)
   ((derived-mode-p 'magit-cherry-mode) 'log)
   ((derived-mode-p 'magit-log-mode 'magit-reflog-mode) 'log)
   ((derived-mode-p 'magit-diff-mode) 'diff)
   (t 'other)))

(defvar emacsvox-magit--presentation-lane 'main
  "Lane owned by the current Magit presentation.")

(defun emacsvox-magit--submit-actions (facts occasion &rest icons)
  "Submit FACTS and compatibility ICONS as one action-only transaction."
  (emacsvox-aural-submit-actions
   :facts facts
   :module 'magit
   :occasion occasion
   :lane emacsvox-magit--presentation-lane
   :compatibility-actions
   (mapcar #'emacsvox-aural-compatibility-icon icons)))

(defun emacsvox-magit--submit-text
    (content facts occasion &optional icon icon-phase)
  "Submit CONTENT under FACTS and OCCASION with optional compatibility ICON.
ICON-PHASE defaults to `before'."
  (if (and (stringp content) (> (length content) 0))
      (emacsvox-aural-submit
       content
       :facts facts
       :module 'magit
       :occasion occasion
       :lane emacsvox-magit--presentation-lane
       :compatibility-actions
       (when icon
         (list
          (emacsvox-aural-compatibility-icon icon icon-phase))))
    (when icon
      (emacsvox-magit--submit-actions facts occasion icon))))

(defun emacsvox-magit--buffer-summary ()
  "Return a concise voice-preserving summary of the selected buffer."
  (concat
   (emacsvox-aural--spoken-buffer-name nil 'voice-lighten-medium)
   ", "
   (propertize
    (downcase
     (or
      (and (stringp mode-name) mode-name)
      (and (listp mode-name) (cl-find-if #'stringp mode-name))
      (replace-regexp-in-string
       "-mode\\'" "" (symbol-name major-mode))))
    'personality 'voice-animate)))

(defun emacsvox-magit--fringe-display-p (display)
  "Return non-nil when DISPLAY renders a fringe bitmap."
  (and (consp display)
       (memq (car display) '(left-fringe right-fringe))))

(defun emacsvox-magit--margin-display-p (display)
  "Return non-nil when DISPLAY renders content in a margin."
  (and
   (consp display)
   (consp (car display))
   (eq (caar display) 'margin)))

(defun emacsvox-magit--margin-display-content (display)
  "Return textual margin content represented by DISPLAY, if any."
  (when
      (and
       (emacsvox-magit--margin-display-p display)
       (stringp (cadr display)))
    (let ((content (string-trim (cadr display))))
      (unless (string-empty-p content) content))))

(defun emacsvox-magit--display-content-has-fringe-p (content)
  "Return non-nil when CONTENT contains a fringe display range."
  (let ((position 0)
        found)
    (while (and (< position (length content)) (not found))
      (setq found
            (emacsvox-magit--fringe-display-p
             (get-text-property position 'display content)))
      (setq position
            (or
             (next-single-property-change position 'display content)
             (length content))))
    found))

(defun emacsvox-magit--display-content-has-margin-p (content)
  "Return non-nil when CONTENT contains a margin display range."
  (let ((position 0)
        found)
    (while (and (< position (length content)) (not found))
      (setq found
            (emacsvox-magit--margin-display-p
             (get-text-property position 'display content)))
      (setq position
            (or
             (next-single-property-change position 'display content)
             (length content))))
    found))

(defun emacsvox-magit--line-visual-carriers ()
  "Return fringe and margin display strings found across the current line."
  (let* ((start (line-beginning-position))
         (end (line-end-position))
         fringe
         margin)
    (dolist (overlay (overlays-in start end))
      (dolist (property '(before-string display after-string))
        (let ((value (overlay-get overlay property)))
          (when (stringp value)
            (when
                (and
                 (not fringe)
                 (emacsvox-magit--display-content-has-fringe-p value))
              (setq fringe value))
            (when
                (and
                 (not margin)
                 (emacsvox-magit--display-content-has-margin-p value))
              (setq margin value))))))
    (list fringe margin)))

(defun emacsvox-magit--speech-display-content (content)
  "Return speakable CONTENT with visual Magit carriers interpreted."
  (let ((position 0)
        pieces)
    (while (< position (length content))
      (let* ((next
             (or
              (next-single-property-change
               position 'display content)
              (length content)))
             (display (get-text-property position 'display content))
             (margin-content
              (emacsvox-magit--margin-display-content display)))
        (cond
         ((emacsvox-magit--margin-display-p display)
          (when margin-content
            (push (concat ", " margin-content) pieces)))
         ((emacsvox-magit--fringe-display-p display))
         (t
          (push (substring content position next) pieces)))
        (setq position next)))
    (apply #'concat (nreverse pieces))))

(defun emacsvox-magit--line-content (&optional visibility)
  "Return the current line with speech-relevant text properties intact.
Include textual display, before-string, and after-string content at point, but
interpret margin content and omit graphical backing text.  When VISIBILITY is
`folded' or `expanded', name that state if a fringe indicator is present."
  (pcase-let* ((point-display-content (ems--display-props-get))
               (`(,line-fringe ,line-margin)
                (emacsvox-magit--line-visual-carriers))
               (display-content
                (concat
                 point-display-content
                 (unless
                     (emacsvox-magit--display-content-has-fringe-p
                      point-display-content)
                   line-fringe)
                 (unless
                     (emacsvox-magit--display-content-has-margin-p
                      point-display-content)
                   line-margin)))
               (fringe-p
                (emacsvox-magit--display-content-has-fringe-p
                 display-content)))
    (concat
     (buffer-substring (line-beginning-position) (line-end-position))
     (emacsvox-magit--speech-display-content display-content)
     (when (and fringe-p (memq visibility '(folded expanded)))
       (propertize
        (format ", %s"
                (if (eq visibility 'folded) "collapsed" "expanded"))
        'personality 'voice-annotate)))))

(defun emacsvox-magit-view-facts (kind event)
  "Return semantic facts for a Magit view of KIND undergoing EVENT."
  (append
   (list :role 'vcs-view :vcs-view-kind kind)
   (when event (list :events (list event)))))

(defun emacsvox-magit-blame-facts (&optional event)
  "Return semantic facts for the current blame chunk and optional EVENT."
  (append
   '(:role vcs-blame-chunk)
   (when event (list :events (list event)))))

(defun emacsvox-magit-process-facts (failed &optional operation)
  "Return semantic facts for a Magit process according to FAILED.
Include optional OPERATION identity."
  (append
   (list
    :role 'vcs-process
    :events (list (if failed 'operation-failed 'operation-completed)))
   (when operation (list :vcs-operation operation))))

(defun emacsvox-magit-repository-facts (operation &optional event)
  "Return semantic facts for repository OPERATION and optional EVENT."
  (append
   (list :role 'vcs-repository :vcs-operation operation)
   (when event (list :events (list event)))))

(defun emacsvox-magit--section-value (section property)
  "Return SECTION's PROPERTY without requiring Magit at startup."
  (cond
   ((and (listp section)
         (plist-member section (intern (format ":%s" property))))
    (plist-get section (intern (format ":%s" property))))
   ((and section (fboundp 'slot-boundp)
         (ignore-errors (slot-boundp section property)))
    (ignore-errors (slot-value section property)))))

(defun emacsvox-magit-section-facts
    (&optional target section event visibility)
  "Return semantic facts for Magit TARGET and SECTION.

EVENT and VISIBILITY override values inferred from the command and section."
  (let* ((section
          (or
           section
           (and
            (fboundp 'magit-current-section)
            (ignore-errors (magit-current-section)))))
         (kind (or (emacsvox-magit--section-value section 'type) 'section))
         (hidden (emacsvox-magit--section-value section 'hidden))
         (stage-p
          (memq
           target
           '(magit-stage magit-file-stage magit-stage-modified)))
         (unstage-p
          (memq
           target
           '(magit-unstage magit-unstage-all magit-file-unstage)))
         (event
          (or event
              (cond
               (stage-p 'entry-staged)
               (unstage-p 'entry-unstaged)
               (t 'focus-entered))))
         (visibility
          (or visibility
              (and section (if hidden 'folded 'expanded))))
         states)
    (when stage-p (push 'staged states))
    (when unstage-p (push 'unstaged states))
    (append
     (list :role 'vcs-section :section-kind
           (if (symbolp kind) kind 'section))
     (when event (list :events (list event)))
     (when states (list :states states))
     (when visibility (list :visibility visibility)))))

(defun emacsvox-magit-present-line
    (icon occasion &optional target section event visibility icon-after)
  "Present the current Magit line semantically.

ICON, OCCASION, TARGET, SECTION, EVENT, and VISIBILITY describe the existing
  feedback.  When ICON-AFTER is non-nil, retain speech-before-icon ordering."
  (let* ((facts
          (emacsvox-magit-section-facts
           target section event visibility))
         (content
          (if (eq occasion 'navigation)
              (emacsvox-magit--destination-line nil (plist-get facts :visibility))
            (emacsvox-magit--line-content)))
         (condition (emacsvox-speak--line-condition content)))
    (if (and (eq occasion 'navigation)
             (memq condition '(empty whitespace-only)))
        (emacsvox-magit--submit-actions
         (plist-put facts :line-condition condition) occasion)
      (emacsvox-magit--submit-text
       content facts occasion icon (and icon-after 'after)))))

;;;  Advice navigation commands:

(defconst emacsvox-magit--section-movement-targets
  '(magit-section-forward
    magit-section-backward
    magit-section-up
    magit-section-forward-sibling
    magit-section-backward-sibling
    magit-mouse-set-point)
  "Commands presented centrally by `magit-section-movement-hook'.")

(defconst emacsvox-magit--section-jump-targets
  '(magit-jump-to-unpulled-from-upstream
    magit-jump-to-unpulled-from-pushremote
    magit-jump-to-unpushed-to-upstream
    magit-jump-to-unpushed-to-pushremote
    magit-jump-to-revision-headers
    magit-jump-to-revision-message
    magit-jump-to-revision-notes
    magit-jump-to-unstaged
    magit-jump-to-staged
    magit-jump-to-stashes
    magit-jump-to-untracked
    magit-jump-to-tracked
    magit-jump-to-ignored
    magit-jump-to-skip-worktree
    magit-jump-to-assume-unchanged)
  "Current Magit section jumpers that bypass the movement hook.")

(defun emacsvox-magit--navigation-position ()
  "Identify the selected row and any shift selection at its start."
  (list (selected-window) (current-buffer) (point) (and mark-active (mark t))))

(defvar emacsvox-magit--navigation-origin nil
  "Position before a section command runs its movement hook.")

(defun emacsvox-magit--section-moved (section)
  "Present SECTION after an interactive central section movement."
  (let ((target ems--interactive-fn-name))
    (when (and (memq target emacsvox-magit--section-movement-targets)
               (ems-interactive-p target)
               (not (equal emacsvox-magit--navigation-origin
                           (emacsvox-magit--navigation-position))))
      (emacsvox-magit-present-line 'select-object 'navigation target section))))

(defconst emacsvox-magit--navigation-targets
  (append
   '(magit-next-line
    magit-previous-line
    magit-go-backward
    magit-go-forward
    magit-back-to-indentation
    magit-log-move-to-parent
    magit-log-move-to-revision
    magit-jump-to-revision-diffstat
    magit-jump-to-revision-diff
    magit-jump-to-diffstat-or-diff)
   emacsvox-magit--section-jump-targets)
  "Current Magit navigation commands.")

(defun emacsvox-magit--call-navigation (original target arguments)
  "Read the destination of TARGET after calling ORIGINAL with ARGUMENTS.
Leave a failed section jump's diagnostic audible."
  (if (not (eq target ems--interactive-fn-name))
      (apply original arguments)
    (let* ((emacsvox-magit--navigation-origin (emacsvox-magit--navigation-position))
           (expand (and (car arguments) (memq target emacsvox-magit--section-jump-targets)
                        (magit-current-section)))
           (hidden (emacsvox-magit--section-value expand 'hidden)))
      (prog1 (apply original arguments)
        ;; Central movement commands report through the section hook.
        (when (and (not (memq target emacsvox-magit--section-movement-targets))
                   (ems-interactive-p target))
          (cond
           ((not (equal emacsvox-magit--navigation-origin
                        (emacsvox-magit--navigation-position)))
            (emacsvox-magit-present-line 'select-object 'navigation target))
           ((and hidden (not (emacsvox-magit--section-value expand 'hidden)))
            (emacsvox-magit--present-visibility target expand))))))))

(cl-loop
 for target in (append emacsvox-magit--navigation-targets
                       emacsvox-magit--section-movement-targets)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do (eval `(defun ,function (original &rest arguments)
             "Present movement in a Magit view."
             (emacsvox-magit--call-navigation original ',target arguments))))

;;;  Section Toggle:

(defun emacsvox-magit--present-visibility (target &optional section closing)
  "Present visibility after TARGET, including CLOSING children of an open SECTION."
  (let* ((section (or section (magit-current-section)))
         (hidden (emacsvox-magit--section-value section 'hidden))
         (children (emacsvox-magit--section-value section 'children))
         (bodies
          (cl-labels ((leaves (node)
                        (if-let* ((children
                                   (emacsvox-magit--section-value node 'children)))
                            (mapcan #'leaves children)
                          (when (magit-section-content-p node)
                            (list node)))))
            (mapcan #'leaves children)))
         (hidden-bodies
          (cl-count-if #'magit-section-hidden bodies))
         (label (cond (hidden "Collapsed")
                      ((and bodies (= hidden-bodies (length bodies)))
                       "Headings shown")
                      ((> hidden-bodies 0) "Partly expanded")
                      (t "Expanded"))))
    (emacsvox-magit--submit-text
     (concat (propertize (concat label ". ") 'personality 'voice-annotate)
             (emacsvox-magit--line-content))
     (append
      (emacsvox-magit-section-facts
       target section 'visibility-changed (if hidden 'folded 'expanded))
      (list :vcs-operation target))
     'state-change (if (or hidden closing) 'close-object 'open-object))))

(defconst emacsvox-magit--visibility-targets
  '(magit-section-hide
    magit-section-show
    magit-section-hide-children
    magit-section-toggle-children
    magit-section-toggle
    magit-section-cycle
    magit-section-cycle-global
    magit-section-cycle-diffs
    magit-section-show-children
    magit-section-show-headings
    magit-section-show-level-1
    magit-section-show-level-2
    magit-section-show-level-3
    magit-section-show-level-4
    magit-section-show-level-1-all
    magit-section-show-level-2-all
    magit-section-show-level-3-all
    magit-section-show-level-4-all)
  "Magit commands that change section visibility.")

(declare-function magit-map-sections "ext:magit-section" (function &optional section))
(declare-function magit-section-content-p "ext:magit-section" (section))

(defun emacsvox-magit--hidden-bodies (section target)
  "Return the folded bodies affected by TARGET under SECTION.
Magit can change a heading's hidden flag even when it has no body."
  (let (folded)
    (cl-labels ((record (node)
                  (when (and (magit-section-content-p node)
                             (magit-section-hidden node))
                    (push node folded))))
      (if (memq target '(magit-section-hide magit-section-show magit-section-toggle))
          (record section)
        (magit-map-sections #'record section)))
    folded))

(defun emacsvox-magit--present-fold (target section &optional closing)
  "Present TARGET's effect on SECTION, including CLOSING child sections."
  (cond
   ((eq target 'magit-section-hide)
    (emacsvox-magit--submit-actions
     (emacsvox-magit-section-facts target section 'visibility-changed 'folded)
     'state-change 'close-object))
   ((eq target 'magit-section-cycle-diffs)
    (emacsvox-magit--submit-text
     (emacsvox-magit--line-content)
     (emacsvox-magit-view-facts 'diff 'visibility-changed)
     'state-change 'large-movement))
   ((or (eq target 'magit-section-cycle-global)
        (and (eq target 'magit-section-cycle)
             (eq section (bound-and-true-p magit-root-section))))
    (emacsvox-magit--submit-text
     "Cycled global section visibility"
     (emacsvox-magit-section-facts target nil 'visibility-changed)
     'state-change))
   ((memq target '(magit-section-toggle magit-section-cycle))
    (let ((hidden (emacsvox-magit--section-value section 'hidden)))
      (emacsvox-magit-present-line
       (if hidden 'close-object 'open-object)
       'state-change target section 'visibility-changed (if hidden 'folded 'expanded))))
   (t (emacsvox-magit--present-visibility target section closing))))

(defun emacsvox-magit--call-visibility (original target arguments)
  "Call ORIGINAL with ARGUMENTS and describe what TARGET changed."
  (cond
   ((not (ems-interactive-p target)) (apply original arguments))
   ;; Magit delegates Control-Tab when the global binding is tab-next.
   ;; Let the ordinary tab command describe the destination in that case.
   ((and (eq target 'magit-section-cycle)
         (equal (this-command-keys) [C-tab])
         (eq (global-key-binding [C-tab]) 'tab-next))
    (let ((ems--interactive-fn-name 'tab-bar-switch-to-next-tab))
      (apply original arguments)))
   (t
    ;; Level commands can change siblings and move to a parent.  They
    ;; take no section argument.  Local commands act on a single tree.
    (let* ((section (car arguments))
           (tree (or section (bound-and-true-p magit-root-section)))
           (buffer (current-buffer))
           (start (point))
           (before (and tree (emacsvox-magit--hidden-bodies tree target))))
      (prog1 (apply original arguments)
        (when (and tree (eq buffer (current-buffer)))
          (let ((after (emacsvox-magit--hidden-bodies tree target)))
            (cond
             ((not (equal before after))
              (emacsvox-magit--present-fold
               target section
               (and (memq target '(magit-section-hide-children magit-section-toggle-children
                                   magit-section-show-children magit-section-show-headings))
                    (> (length after) (length before)))))
             ((/= start (point))
              (emacsvox-magit-present-line 'select-object 'navigation target))))))))))

(cl-loop
 for target in emacsvox-magit--visibility-targets
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do (eval `(defun ,function (original &rest arguments)
             "Present an interactive change to Magit section visibility."
             (emacsvox-magit--call-visibility original ',target arguments))))

(defun emacsvox--advice-magit-show-commit-after (&rest _)
  "Present a commit view opened by an interactive Magit command."
  (when (ems-interactive-p 'magit-show-commit)
    (emacsvox-magit--submit-text
     (emacsvox-magit--destination-line t)
     (emacsvox-magit-view-facts 'commit 'vcs-view-opened)
     'navigation 'open-object)))

(defun emacsvox--advice-magit-mouse-toggle-section-around
    (original event &rest arguments)
  "Present a section whose visibility changed through EVENT."
  (if
      (not
       (eq ems--interactive-fn-name 'magit-mouse-toggle-section))
      (apply original event arguments)
    (let* ((position
            (ignore-errors (posn-point (event-start event))))
           (section
            (and
             position
             (fboundp 'magit-section-at)
             (ignore-errors (magit-section-at position))))
           (hidden-before
            (emacsvox-magit--section-value section 'hidden))
           (result (apply original event arguments))
           (hidden-after
            (emacsvox-magit--section-value section 'hidden)))
      (when
          (and
           section
           (not (eq hidden-before hidden-after))
           (ems-interactive-p 'magit-mouse-toggle-section))
        (emacsvox-magit-present-line
         (if hidden-after 'close-object 'open-object)
         'state-change
         'magit-mouse-toggle-section
         section
         'visibility-changed
         (if hidden-after 'folded 'expanded)))
      result)))

;;; blob mode:

(defun emacsvox--advice-magit-kill-this-buffer-after (&rest _)
  "Present the buffer selected after killing a Magit buffer."
  (when (ems-interactive-p 'magit-kill-this-buffer)
    (emacsvox-magit--submit-text
     (emacsvox-magit--buffer-summary)
     (emacsvox-magit-view-facts 'other 'vcs-view-closed)
     'state-change 'close-object)))

(defun emacsvox--advice-magit-blob-visit-file-after (&rest _)
  "Present the source file visited from a blob."
  (when (ems-interactive-p 'magit-blob-visit-file)
    (emacsvox-magit--submit-text
     (emacsvox-magit--buffer-summary)
     (emacsvox-magit-view-facts 'blob 'vcs-view-opened)
     'navigation 'open-object)))

(cl-loop
 for target in '(magit-blob-previous magit-blob-next)
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Speak."
     (when (ems-interactive-p ',target)
       (emacsvox-magit--submit-text
        (emacsvox-magit--blob-summary)
        (append
         (emacsvox-magit-view-facts 'blob 'focus-entered)
         '(:vcs-operation ,target))
        'navigation 'large-movement)))))

(defun emacsvox-magit--blob-summary ()
  "Return the selected blob revision, file, and current source line."
  (concat
   (propertize
    (format
     "%s, %s. "
     (or
      (and (boundp 'magit-buffer-revision) magit-buffer-revision)
      "worktree")
     (or
      (emacsvox-magit--blob-path)
      (emacsvox-aural--spoken-buffer-name)))
    'personality 'voice-annotate)
   (emacsvox-magit--line-content)))

;;;  Additional commands to advice:

(defun emacsvox--advice-magit-refresh-after (&rest _)
  "speak."
  (when (ems-interactive-p 'magit-refresh)
    (emacsvox-magit-present-line
     'task-done 'notification 'magit-refresh nil
     'refresh-completed)))

(defun emacsvox--advice-magit-status-after (&rest _)
  "Present a newly selected status view."
  (when (ems-interactive-p 'magit-status)
    (emacsvox-magit--submit-text
     (emacsvox-magit--line-content)
     (emacsvox-magit-view-facts 'status 'vcs-view-opened)
     'navigation 'open-object)))

(defconst emacsvox-magit--quit-targets
  '(magit-mode-quit-window
    magit-mode-bury-buffer
    magit-log-bury-buffer
    magit-bury-or-kill-buffer)
  "Magit commands that close or bury their buffers.")

(cl-loop
 for target in emacsvox-magit--quit-targets
 for advice-function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "speak."
     (when (ems-interactive-p ',target)
       (with-current-buffer (window-buffer (selected-window))
         (emacsvox-magit--submit-text
          (emacsvox-magit--buffer-summary)
          (emacsvox-magit-view-facts 'other 'vcs-view-closed)
          'state-change 'close-object))))))

(defun emacsvox--advice-magit-refresh-all-after (&rest _)
  "speak."
  (when (ems-interactive-p 'magit-refresh-all)
    (emacsvox-magit-present-line
     'task-done 'notification 'magit-refresh-all nil
     'refresh-completed)))

;;;  Advise process-sentinel:

(defvar emacsvox-magit--git-results nil
  "Dynamic vector of completed Git calls and failures for one command.
Failures are pairs of repository directory and exit status.  Only processes
started by this command can contribute asynchronous results.")

(defvar emacsvox-magit--git-processes nil
  "Processes started by the command collecting Git results.")

(defun emacsvox-magit--record-git-result (argument &optional directory)
  "Record the exit status of ARGUMENT, a process or integer, in DIRECTORY."
  (let* ((process (and (processp argument) argument))
         (results (if process
                      (process-get process 'emacsvox-magit-collected)
                    emacsvox-magit--git-results))
         (status (if process (process-exit-status process) argument)))
    (when (and results
               (or (not process)
                   (not (process-get process 'emacsvox-magit-result-recorded))))
      (when process (process-put process 'emacsvox-magit-result-recorded t))
      (cl-incf (aref results 0))
      (when (or (not (zerop status))
                (and process (eq (process-status process) 'signal)))
        (push (cons (or (if process (process-get process 'default-dir)
                         directory)
                       default-directory)
                    status)
              (aref results 1))))))

(defun emacsvox-magit--collect-finished-processes ()
  "Record exited processes whose sentinels have not yet run.
Magit's remote input path can finish waiting as soon as a process exits."
  (dolist (process emacsvox-magit--git-processes)
    (when (memq (process-status process) '(exit signal))
      (emacsvox-magit--record-git-result process))))

(defun emacsvox--advice-magit-process-finish-around
    (original argument &rest arguments)
  "Observe Git's exit status before ORIGINAL handles ARGUMENT and ARGUMENTS."
  (emacsvox-magit--record-git-result argument (nth 2 arguments))
  (apply original argument arguments))

(defun emacsvox--advice-magit-process-finish-after (argument &rest _)
  "Present completion or failure when ARGUMENT is an asynchronous process."
  (when (and (processp argument)
             (not (process-get argument 'emacsvox-magit-collected)))
    (let* ((emacsvox-magit--presentation-lane 'notification)
           (failed
            (or
             (eq (process-status argument) 'signal)
             (not (zerop (process-exit-status argument)))))
           (icon (if failed 'warn-user 'task-done))
           (operation
            (process-get argument 'emacsvox-magit-operation))
           (label
            (process-get argument 'emacsvox-magit-operation-label)))
      (if label
          (emacsvox-magit--submit-text
           (format
            "%s %s"
            (if failed "Failed" "Completed")
            label)
           (emacsvox-magit-process-facts failed operation)
           'notification icon)
        (emacsvox-magit--submit-actions
         (emacsvox-magit-process-facts failed)
         'notification icon)))))

;;;  Magit Blame:

(defun emacsvox-magit--blame-content ()
  "Return the voice-preserving summary of the current blame chunk."
  (emacsvox-magit--line-content))

(defun emacsvox-magit-blame-speak (&optional movement-icon)
  "Summarize the current blame chunk.
Present optional MOVEMENT-ICON alongside the chunk."
  (let ((content (emacsvox-magit--blame-content))
        (facts (emacsvox-magit-blame-facts 'focus-entered)))
    (if (> (length content) 0)
        (emacsvox-aural-submit
         content
         :facts facts
         :module 'magit
         :occasion 'navigation
         :compatibility-actions
         (append
          (list (emacsvox-aural-compatibility-icon 'left))
          (when movement-icon
            (list
             (emacsvox-aural-compatibility-icon
              movement-icon)))))
      (apply
       #'emacsvox-magit--submit-actions
       facts 'navigation
       (append '(left) (when movement-icon (list movement-icon)))))))

(defconst emacsvox-magit--blame-navigation-targets
  '(magit-blame-previous-chunk
    magit-blame-previous-chunk-same-commit
    magit-blame-next-chunk
    magit-blame-next-chunk-same-commit)
  "Magit blame navigation commands.")

(cl-loop
 for target in emacsvox-magit--blame-navigation-targets
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Speak the destination only when ORIGINAL moves to a Blame chunk."
     (if (not (ems-interactive-p ',target))
         (apply original arguments)
       (let ((start (point)))
         ;; There is no commit to inspect on the empty line after the file.
         (when (and (eobp) (memq ',target '(magit-blame-next-chunk-same-commit
                                            magit-blame-previous-chunk-same-commit)))
           (user-error "No more chunks"))
         (prog1 (apply original arguments)
           ;; A property boundary can be the end of the last chunk.
           (unless (and (/= start (point)) (get-char-property (point) 'magit-blame-chunk))
             (goto-char start)
             (user-error "No more chunks"))
           (emacsvox-magit-blame-speak 'large-movement)))))))

(defun emacsvox--advice-magit-blame-quit-after (&rest _)
  "Present the buffer selected after leaving blame."
  (when (ems-interactive-p 'magit-blame-quit)
    (emacsvox-magit--submit-text
     (emacsvox-magit--buffer-summary)
     (emacsvox-magit-view-facts 'blame 'vcs-view-closed)
     'state-change 'close-object)))

(defun emacsvox--advice-magit-blame-after (&rest _)
  "Present entry when Magit starts Blame directly."
  (when (and (bound-and-true-p magit-blame-mode)
             (not (get 'magit-blame 'transient--prefix)))
    (emacsvox-magit--present-blame-entry
     'magit-blame "Entering Magit Blame")))

(defun emacsvox-magit--present-blame-entry (target text)
  "Present entry into a blame view through TARGET using TEXT."
  (when (ems-interactive-p target)
    (emacsvox-magit--submit-text
     text
     (append
      (emacsvox-magit-view-facts 'blame 'vcs-view-opened)
      (list :vcs-operation target))
     'state-change 'open-object)))

(defconst emacsvox-magit--blame-entry-targets
  '((magit-blame-addition "Blaming line additions")
    (magit-blame-echo "Entering Magit Blame")
    (magit-blame-removal "Blaming line removals")
    (magit-blame-reverse "Blaming line history in reverse"))
  "Additional blame commands and their spoken entry labels.")

(cl-loop
 for (target label) in emacsvox-magit--blame-entry-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Present entry into a specialized Magit Blame view."
     (emacsvox-magit--present-blame-entry ',target ,label))))

(defun emacsvox--advice-magit-blame-cycle-style-after (&rest _)
  "Present the blame chunk after changing its display style."
  (when (ems-interactive-p 'magit-blame-cycle-style)
    (emacsvox-magit--submit-text
     (emacsvox-magit--blame-content)
     '(:role vcs-blame-chunk
       :vcs-operation magit-blame-cycle-style
       :events (operation-completed))
     'inspection 'task-done)))

(defvar magit-post-display-buffer-hook)
(defvar emacsvox-magit--rebase-view-targets)

(defun emacsvox-magit--present-diff-scroll (buffer window position start)
  "Read the newly visible line if BUFFER moved in WINDOW from POSITION or START."
  (when (and (window-live-p window) (eq (window-buffer window) buffer))
    (with-selected-window window
      (when (or (/= start (window-start)) (/= position (point)))
        (save-excursion
          ;; Scrolling back can leave point on the previous page.
          (when (/= start (window-start)) (goto-char (window-start)))
          (let* ((content (emacsvox-magit--line-content))
                 (facts (emacsvox-magit-view-facts 'diff 'vcs-diff-scrolled))
                 (condition (emacsvox-speak--line-condition content)))
            (if (memq condition '(empty whitespace-only))
                (emacsvox-magit--submit-actions
                 (plist-put facts :line-condition condition) 'navigation)
              (emacsvox-magit--submit-text content facts 'navigation 'scroll))))))))

(defun emacsvox-magit--call-diff-show-or-scroll
    (original target scroll-function arguments)
  "Report a display or actual scroll by ORIGINAL for TARGET with ARGUMENTS.
SCROLL-FUNCTION is nil for a command that only displays a revision."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let* (displayed scrolled
           (magit-post-display-buffer-hook
            (cons (lambda ()
                    (when (derived-mode-p 'magit-revision-mode 'magit-stash-mode)
                      (setq displayed (current-buffer))))
                  magit-post-display-buffer-hook))
           (result
            (if (not scroll-function)
                (apply original arguments)
              (let ((scroll (symbol-function scroll-function)))
                (cl-letf (((symbol-function scroll-function)
                           (lambda (&rest args)
                             (setq scrolled (list (current-buffer) (selected-window)
                                                  (point) (window-start)))
                             (apply scroll args))))
                  (apply original arguments))))))
      (when (ems-interactive-p target)
        (cond
         ((and (buffer-live-p displayed) (get-buffer-window displayed t))
          (let ((rebase (assq target emacsvox-magit--rebase-view-targets)))
            (with-current-buffer displayed
              (cond
               ((derived-mode-p 'magit-stash-mode)
                (emacsvox-magit--submit-text
                 "Displayed stash in other window"
                 (emacsvox-magit-view-facts 'diff 'vcs-view-opened)
                 'state-change 'open-object))
               (rebase
                (emacsvox-magit--submit-text
                 "Displayed commit from interactive rebase"
                 (append (emacsvox-magit-view-facts 'commit 'vcs-commit-displayed)
                         '(:vcs-operation show-commit))
                 'navigation 'open-object))
               (t
                (emacsvox-magit--submit-text
                 "Displayed commit in other window"
                 (emacsvox-magit-view-facts 'commit 'vcs-commit-displayed)
                 'state-change 'open-object))))))
         (scrolled (apply #'emacsvox-magit--present-diff-scroll scrolled))))
      result)))

(defun emacsvox--advice-magit-diff-show-or-scroll-up-around
    (original &rest arguments)
  "Present upward scrolling or a newly displayed commit accurately."
  (emacsvox-magit--call-diff-show-or-scroll
   original 'magit-diff-show-or-scroll-up 'scroll-up arguments))

(defun emacsvox--advice-magit-diff-show-or-scroll-down-around
    (original &rest arguments)
  "Present downward scrolling or a newly displayed commit accurately."
  (emacsvox-magit--call-diff-show-or-scroll
   original 'magit-diff-show-or-scroll-down 'scroll-down arguments))

(defconst emacsvox-magit--reference-navigation-targets
  '(magit-next-reference magit-previous-reference)
  "Commands that navigate between visible Git references.")

(defun emacsvox-magit--call-reference-navigation
    (original target arguments)
  "Call reference-navigation ORIGINAL for TARGET with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((origin (point))
          (result
           (ems-with-messages-silenced
             (apply original arguments))))
      (when (ems-interactive-p target)
        (if (/= origin (point))
            (emacsvox-magit--submit-text
             (emacsvox-magit--line-content)
             (append
              (emacsvox-magit-view-facts
               (emacsvox-magit-current-view-kind)
               'focus-entered)
              (list :vcs-operation target))
             'navigation 'select-object)
          (emacsvox-magit--submit-text
           "No more references"
           (append
            (emacsvox-magit-view-facts
             (emacsvox-magit-current-view-kind)
             'operation-failed)
            (list :vcs-operation target))
           'navigation 'warn-user)))
      result)))

(cl-loop
 for target in emacsvox-magit--reference-navigation-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present movement to another visible Git reference."
     (emacsvox-magit--call-reference-navigation
     original ',target arguments))))

(defconst emacsvox-magit--blob-targets
  '(magit-blob-previous magit-blob-next)
  "Magit blob navigation commands.")

(defconst emacsvox-magit--copy-targets
  '(magit-copy-section-value
    magit-copy-buffer-revision
    magit-blame-copy-hash)
  "Magit commands that copy repository data to the kill ring.")

(defconst emacsvox-magit--destination-targets
  '(magit-dired-jump
    magit-diff-visit-file
    magit-diff-visit-file-other-window
    magit-diff-visit-file-other-frame
    magit-diff-visit-worktree-file
    magit-diff-visit-worktree-file-other-window
    magit-diff-visit-worktree-file-other-frame
    magit-blame-visit-file
    magit-blame-visit-other-file
    magit-add-change-log-entry
    magit-add-change-log-entry-other-window)
  "Magit commands that select a non-Magit destination buffer.")

(defun emacsvox-magit--visited-row (worktree)
  "Read the diff row used for a visit to a blob or the WORKTREE."
  (when-let* ((hunk (magit-diff--hunk-section))
              (start (emacsvox-magit--section-value hunk 'content))
              (end (emacsvox-magit--section-value hunk 'end))
              ((<= (point-min) start end (point-max)))
              ((not (emacsvox-magit--section-value hunk 'combined))))
    (let ((old (and (not worktree) (magit-diff-on-removed-line-p))))
      (save-excursion
        ;; A heading leads to the first change.  On the new side,
        ;; deleted lines don't count toward the destination line.
        (when (< (point) start)
          (goto-char start)
          (re-search-forward "^[-+]" end 'move))
        (beginning-of-line)
        (unless old
          (while (and (< (point) end) (eq (char-after) ?-)) (forward-line)))
        (when (and (< (point) end) (memq (char-after) '(?+ ?- ?\s)))
          (forward-char)
          (emacsvox--protect-choice-text
           (buffer-substring-no-properties (point) (pos-eol)) (point) (pos-eol)))))))

(defun emacsvox-magit--selected-destination-content (&optional origin)
  "Read the destination, carrying marks from a matching row at ORIGIN."
  (with-current-buffer (window-buffer (selected-window))
    (let ((line (emacsvox-magit--line-content))
          (worktree buffer-file-name))
      (when-let* (((buffer-live-p origin))
                  (row (with-current-buffer origin
                         (save-match-data (emacsvox-magit--visited-row worktree))))
                  ((= (length row) (- (pos-eol) (pos-bol))))
                  ((string-prefix-p row line)))
        (setq line (emacsvox-speak--copy-path-masks line row 0))
        (pcase-dolist (`(,start ,end ,props) (object-intervals row))
          (when (emacsvox-aural-voice-inaudible-p (plist-get props 'personality))
            (put-text-property start end 'personality 'inaudible line))))
      (concat (emacsvox-magit--buffer-summary) ". " line))))

(defun emacsvox-magit--call-destination-command
    (original target arguments)
  "Call destination command ORIGINAL for TARGET with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((origin (and (derived-mode-p 'magit-mode)
                       (fboundp 'magit-diff--hunk-section)
                       (string-prefix-p "magit-diff-visit-" (symbol-name target))
                       (current-buffer)))
          (result (apply original arguments)))
      ;; A Magit view selected through `magit-display-buffer' consumes the
      ;; marker and presents its more precise kind at that central boundary.
      (when (ems-interactive-p target)
        (emacsvox-magit--submit-text
         (emacsvox-magit--selected-destination-content origin)
         (append
          (emacsvox-magit-view-facts 'other 'vcs-view-opened)
          (list :vcs-operation target))
         'navigation 'open-object))
      result)))

(cl-loop
 for target in emacsvox-magit--destination-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present the buffer selected by a Magit destination command."
     (emacsvox-magit--call-destination-command
      original ',target arguments))))

(defconst emacsvox-magit--browse-targets
  '(magit-visit-thing magit-browse-thing)
  "Magit commands that can open a URL from the current view.")

(defun emacsvox-magit--spoken-url ()
  "Read the link at point with its speech marks and any inferred scheme."
  (when-let* ((url (thing-at-point 'url t)))
    (pcase (bounds-of-thing-at-point 'url)
      (`(,start . ,end)
       ;; Emacs can add a scheme to the displayed address.  Only that
       ;; prefix needs to come from the copy without text properties.
       (concat (when (string-suffix-p (buffer-substring-no-properties start end) url)
                 (substring url 0 (- (length url) (- end start))))
               (emacsvox-aural-source-substring start end)))
      (_ url))))

(defun emacsvox-magit--call-browse-command
    (original target arguments)
  "Call browse command ORIGINAL for TARGET with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let* ((url (emacsvox-magit--spoken-url))
           (result (apply original arguments)))
      (when (and url (ems-interactive-p target))
        (emacsvox-magit--submit-text
         (format "Opened link in browser. %s" url)
         (append
          (emacsvox-magit-view-facts
           (emacsvox-magit-current-view-kind)
           'operation-completed)
          (list :vcs-operation target))
         'state-change 'open-object))
      result)))

(cl-loop
 for target in emacsvox-magit--browse-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present a URL opened from a Magit view."
     (emacsvox-magit--call-browse-command
      original ',target arguments))))

(defun emacsvox-magit--copied-content (text)
  "Return concise feedback for the copied TEXT."
  (cond
   ((string-match-p "\n" text)
    (let ((lines (+ (cl-count ?\n text) (if (string-suffix-p "\n" text) 0 1))))
      (format "Copied %d %s" lines (if (= lines 1) "line" "lines"))))
   ((> (length text) 200)
    (format "Copied %d characters" (length text)))
   (t
    (concat (propertize "Copied. " 'personality 'voice-annotate) text))))

(defun emacsvox-magit--hunk-copy-source (prefix)
  "Keep protection on lines Magit selects with PREFIX inside a hunk.
Project only speech properties through the same two diff filters.
Magit still supplies the actual text and runs the normal copy command."
  (when (and prefix (region-active-p)
             (eq (emacsvox-magit--section-value (magit-current-section) 'type) 'hunk)
             (magit-section-internal-region-p))
    (let ((source (emacsvox--plain-copy-source (region-beginning) (region-end))))
      (when (or (text-properties-at 0 source)
                (next-property-change 0 source))
        (replace-regexp-in-string
         "^[ +-]" ""
         (replace-regexp-in-string
          (if (< (prefix-numeric-value prefix) 0) "^\\+.*\n?" "^-.*\n?") "" source))))))

(defun emacsvox-magit--section-value-bounds (section)
  "Find SECTION's value in its own heading, if it is printed there."
  (when-let* ((value (emacsvox-magit--section-value section 'value))
              ((stringp value)) ((not (string-empty-p value)))
              (start (emacsvox-magit--section-value section 'start))
              ((<= (point-min) start (point-max))))
    (save-match-data
      (save-excursion
        (goto-char start)
        (let ((case-fold-search nil))
          ;; A file heading can also show the status and a previous name.
          ;; The commit or branch name precedes the summary in a log.
          (when (if (eq (emacsvox-magit--section-value section 'type) 'file)
                    (progn (goto-char (pos-eol)) (search-backward value start t))
                  (search-forward value (pos-eol) t))
            (cons (match-beginning 0) (match-end 0))))))))

(defun emacsvox-magit--heading-value (section)
  "Read SECTION's value with any marks on the displayed label."
  (let ((value (emacsvox-magit--section-value section 'value))
        (bounds (emacsvox-magit--section-value-bounds section)))
    (if bounds (emacsvox--protect-choice-text value (car bounds) (cdr bounds)) value)))

(defun emacsvox-magit--blob-path ()
  "Read the path part of the revision buffer name with its marks."
  (when-let* ((path (bound-and-true-p magit-buffer-file-name)))
    (let* ((title (emacsvox-aural--source-name nil t))
           (start (string-search path title)))
      (if start (substring title start (+ start (length path))) path))))

(defun emacsvox-magit--visit-label (file)
  "Return the label used to visit FILE from the diff or a previous version."
  (cond
   ((and (derived-mode-p 'magit-mode) (fboundp 'magit-diff--file-section))
    (when-let* ((section (magit-diff--file-section)))
      (if (equal file (emacsvox-magit--section-value section 'value))
          (emacsvox-magit--heading-value section)
        ;; A deletion in a rename can lead to the old path instead.
        (when-let* (((equal file (emacsvox-magit--section-value section 'source)))
                    (start (emacsvox-magit--section-value section 'start))
                    ((<= (point-min) start (point-max))))
          (save-excursion
            (goto-char start)
            (let ((case-fold-search nil))
              (when (search-forward file (pos-eol) t)
                (emacsvox--plain-copy-source (match-beginning 0) (point)))))))))
   (buffer-file-name (emacsvox-speak--protect-path buffer-file-name))
   (t (emacsvox-magit--blob-path))))

(defun emacsvox-magit--visit-file (original rev file &rest args)
  "Keep marks on FILE when ORIGINAL visits REV with ARGS."
  (let* ((label (and (stringp file)
                     (or (memq ems--interactive-fn-name emacsvox-magit--destination-targets)
                         (memq ems--interactive-fn-name emacsvox-magit--blob-targets)
                         (eq ems--interactive-fn-name 'magit-blob-visit-file))
                     (save-match-data (emacsvox-magit--visit-label file))))
         (buffer (apply original rev file args)))
    (when (and (buffer-live-p buffer) (emacsvox-aural--marked-string-p label))
      (with-current-buffer buffer
        (when-let* ((path (or buffer-file-name (bound-and-true-p magit-buffer-file-name)))
                    ((or (equal path label) (string-suffix-p (concat "/" label) path)))
                    (offset (- (length path) (length label))))
          (if buffer-file-name
              (emacsvox-speak--remember-visited-path (concat (substring path 0 offset) label))
            (let* ((title (emacsvox-aural--source-name nil t))
                   (start (string-search path title)))
              (when start
                (emacsvox-speak--remember-name
                 (emacsvox-speak--copy-path-masks title label (+ start offset)))))))))
    buffer))

(declare-function magit-section-ident "ext:magit-section" (section))
(declare-function magit-get-section "ext:magit-section" (ident &optional root))

(defun emacsvox-magit--marked-rows ()
  "Return the starts of marked rows in a Magit buffer.
Skip unmarked text in one step even when the diff has many faces."
  (save-excursion
    (let ((end (point-max)) (rows (make-hash-table :test #'eql)))
      (cl-labels ((remember (start limit)
                    (goto-char start)
                    (while (< (point) limit)
                      (puthash (pos-bol) t rows)
                      (forward-line 1))))
        (dolist (property '(secret emacsvox--overlay-secret
                            emacsvox-aural--password-source personality))
          (let ((pos (point-min)) from)
            (while (setq from (text-property-not-all pos end property nil))
              (setq pos (next-single-property-change from property nil end))
              (when (or (not (eq property 'personality))
                        (emacsvox-aural-voice-inaudible-p (get-text-property from property)))
                (remember from pos)))))
        (dolist (overlay (overlays-in (point-min) end))
          (when (overlay-get overlay 'secret)
            (remember (max (point-min) (overlay-start overlay))
                      (min end (overlay-end overlay))))))
      (hash-table-keys rows))))

(defun emacsvox-magit--row-mask (start)
  "Identify the section and range of marked text on the row at START."
  (save-excursion
    (goto-char start)
    (when-let* ((section (get-text-property start 'magit-section))
                (heading (emacsvox-magit--section-value section 'start))
                ((<= (point-min) heading start)))
      (let* ((id (magit-section-ident section))
             (file (and (= start heading) (eq (caar id) 'file)
                        (emacsvox-magit--section-value-bounds section)))
             (from (or (car file) start)) (to (or (cdr file) (pos-eol))))
        (list id (unless file (count-lines heading start))
              (emacsvox--protect-typed-text (buffer-substring-no-properties from to)
                                            from to))))))

(defun emacsvox-magit--restore-marks (start text)
  "Restore the protected ranges of matching TEXT at START in the same view."
  (pcase-dolist (`(,from ,to ,props) (object-intervals text))
    (when-let* ((mask (plist-get props 'emacsvox-aural--password-source)))
      ;; A refresh recreates the original field, including its concealment.
      (emacsvox--protect-yanked-range
       (+ start from) (+ start to) (if (eq mask 'concealed) 'concealed-text mask) t))
    (when (emacsvox-aural-voice-inaudible-p (plist-get props 'personality))
      (with-silent-modifications
        (put-text-property (+ start from) (+ start to) 'personality 'inaudible)))))

(defun emacsvox-magit--restore-commit-edges (start end text now)
  "Keep marks on unchanged parts of TEXT now displayed as NOW from START to END.
A branch can move while the commit and its subject stay the same."
  (let ((prefix (1- (abs (compare-strings text nil nil now nil nil))))
        (suffix (1- (abs (compare-strings (reverse text) nil nil (reverse now) nil nil)))))
    (when (> prefix 0)
      (emacsvox-magit--restore-marks start (substring text 0 prefix)))
    (when (> suffix 0)
      (emacsvox-magit--restore-marks (- end suffix) (substring text (- suffix))))))

(defun emacsvox-magit--restore-row (id line text)
  "Restore marks on TEXT at LINE in section ID after a refresh.
A nil LINE means the file name, whose status prefix can change."
  (let ((section (magit-get-section id)))
    ;; A file or hunk can have moved from the worktree to the index or back.
    (when (and (not section) (assq 'file id))
      (let ((group (cl-find-if (lambda (part) (memq (car part) '(unstaged staged untracked)))
                               id)))
        (when group
          (setq section
                (cl-loop for next in (if (eq (car group) 'staged)
                                         '(unstaged untracked) '(staged))
                         thereis (magit-get-section (cl-subst (list next) group id)))))))
    (when-let* ((start (emacsvox-magit--section-value section 'start))
                ((<= (point-min) start (point-max))))
      (save-excursion
        (goto-char start)
        (when-let* ((range (if line
                              (and (zerop (forward-line line))
                                   (eq (get-text-property (point) 'magit-section) section)
                                   (cons (point) (pos-eol)))
                            (emacsvox-magit--section-value-bounds section)))
                    (now (buffer-substring-no-properties (car range) (cdr range))))
          (cond
           ((equal text now)
            (emacsvox-magit--restore-marks (car range) text))
           ((and (eq (caar id) 'commit) (eq line 0))
            (emacsvox-magit--restore-commit-edges (car range) (cdr range) text now))))))))

(defvar-local emacsvox-magit--untracked-names nil
  "Marked file names waiting for Magit to draw a collapsed untracked list.")

(defun emacsvox-magit--untracked-pending-p ()
  "Check whether the untracked list still needs to draw its rows."
  (emacsvox-magit--section-value (magit-get-section '((untracked) (status))) 'washer))

(defun emacsvox-magit--refresh-rows (original &rest arguments)
  "Keep marked rows when ORIGINAL rebuilds a Magit view with ARGUMENTS."
  (if (not (and (derived-mode-p 'magit-status-mode 'magit-log-mode
                                'magit-diff-mode 'magit-refs-mode)
                (bound-and-true-p magit-root-section)))
      (apply original arguments)
    (let* ((rows (delq nil (mapcar #'emacsvox-magit--row-mask (emacsvox-magit--marked-rows))))
           (revision (bound-and-true-p magit-buffer-revision-oid))
           (names (and emacsvox-magit--untracked-names (emacsvox-magit--untracked-pending-p)
                       emacsvox-magit--untracked-names))
           (source (current-buffer))
           (untracked (symbol-function 'magit-list-untracked-files))
           deferred)
      (when (derived-mode-p 'magit-status-mode)
        (dolist (row rows)
          (when (and (null (cadr row)) (emacsvox-aural--marked-string-p (nth 2 row)))
            (push (nth 2 row) names))))
      ;; Magit reads the file list on refresh but can defer inserting its
      ;; rows until expansion.  Keep only names still present in that list.
      (prog1
          (if (not names)
              (apply original arguments)
            (cl-letf (((symbol-function 'magit-list-untracked-files)
                       (lambda (&rest args)
                         (let ((files (apply untracked args)))
                           (if (not (eq source (current-buffer))) files
                             (mapcar (lambda (file)
                                       (if-let* ((name (car (member file names))))
                                           (progn (push name deferred) name)
                                         file))
                                     files))))))
              (apply original arguments)))
        (setq emacsvox-magit--untracked-names
              (and deferred (emacsvox-magit--untracked-pending-p) deferred))
        (when (equal revision (bound-and-true-p magit-buffer-revision-oid))
          (dolist (row rows)
            (apply #'emacsvox-magit--restore-row row)))))))

(defun emacsvox-magit--section-copy-source (prefix)
  "Return the protected source of a section copy with PREFIX."
  (if (use-region-p)
      (emacsvox-magit--hunk-copy-source prefix)
    (when-let* ((section (and (bound-and-true-p magit-root-section)
                              (magit-current-section)))
                ;; The revision at a branch tip has different text from the name.
                ((or prefix (not (memq (emacsvox-magit--section-value section 'type)
                                       '(branch tag)))))
                (value (emacsvox-magit--heading-value section))
                ((emacsvox-aural--marked-string-p value)))
      value)))

(defvar magit-revision-stack)

(defun emacsvox-magit--call-copy-command (original target arguments)
  "Call copy command ORIGINAL for TARGET with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    ;; Magit displays the value before Emacs decides whether to accept it.
    (pcase-let* ((source (and (eq target 'magit-copy-section-value)
                              (emacsvox-magit--section-copy-source (car arguments))))
                 (stack (bound-and-true-p magit-revision-stack))
                 (`(,result . ,copied)
                  (let ((emacsvox-speak-messages nil))
                    (emacsvox--observe-copy original arguments source))))
      ;; Magit saves commits separately for later insertion in a draft.
      (when-let* ((entry (and source (car (bound-and-true-p magit-revision-stack))))
                  ((not (eq stack magit-revision-stack)))
                  (revision (car entry))
                  ((string-prefix-p source revision)))
        (setcar entry (emacsvox--filter-kill 0 (length source) (lambda () revision) source)))
      (emacsvox-magit--submit-text
       (if copied (emacsvox-magit--copied-content copied) "Nothing to copy here")
       (append
        (emacsvox-magit-view-facts
         (emacsvox-magit-current-view-kind)
         (if copied 'operation-completed 'operation-failed))
        (list :vcs-operation target))
       'state-change (if copied 'mark-object 'warn-user))
      result)))

(cl-loop
 for target in emacsvox-magit--copy-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present repository data copied to the kill ring."
     (emacsvox-magit--call-copy-command
      original ',target arguments))))

(defun emacsvox-magit--description (text section ident)
  "Keep heading marks on Magit's description TEXT for SECTION.
With IDENT the printed identity can repeat a label or include a parent."
  (while section
    (when-let* ((value (emacsvox-magit--section-value section 'value))
                ((stringp value))
                (copy (emacsvox--plain-yank-choice (emacsvox-magit--heading-value section)))
                ((or (emacsvox-aural--marked-string-p copy)
                     (text-property-not-all 0 (length copy) 'personality nil copy))))
      (let ((quoted (concat "\"" copy "\"")))
        (dolist (printed (delete-dups (list (format "%S" (substring-no-properties value))
                                            (format "%S" value))))
          ;; Escaped characters or printed properties shift the offsets.
          (let ((replacement (if (equal printed quoted) quoted (copy-sequence printed))))
            (unless (eq replacement quoted)
              (when (emacsvox-aural--marked-string-p copy)
                (put-text-property 0 (length replacement) 'emacsvox-aural--password-source
                                   (emacsvox-aural--printed-mask copy) replacement))
              (when (seq-some (lambda (entry)
                                (emacsvox-aural-voice-inaudible-p
                                 (plist-get (nth 2 entry) 'personality)))
                              (object-intervals copy))
                (put-text-property 0 (length replacement) 'personality 'inaudible replacement)))
            (setq text (string-replace printed replacement text))))))
    (setq section (and ident (emacsvox-magit--section-value section 'parent))))
  text)

(defun emacsvox-magit--present-description (command section text)
  "Present TEXT for the SECTION actually described by COMMAND."
  (emacsvox-magit--submit-text
   text (append (emacsvox-magit-section-facts command section 'operation-completed)
                (list :vcs-operation command))
   'notification 'help))

(defun emacsvox-magit--describe-briefly (original &rest arguments)
  "Present the identity or lineage printed by ORIGINAL with ARGUMENTS once."
  (if (not (ems-interactive-p 'magit-describe-section-briefly))
      (apply original arguments)
    (let ((section (or (car arguments) (magit-current-section)))
          (show (symbol-function 'message)) description)
      (cl-letf (((symbol-function 'message)
                 (lambda (control &rest values)
                   (if (and (equal control "%s") (stringp (car values))
                            (string-prefix-p "#<" (car values)))
                       (let ((emacsvox-speak-messages nil))
                         (setq description (emacsvox-magit--description
                                            (car values) section (cadr arguments)))
                         (funcall show control description))
                     (apply show control values)))))
        (prog1 (apply original arguments)
          (when description
            (emacsvox-magit--present-description
             'magit-describe-section-briefly section description)))))))

(defun emacsvox-magit--describe-section (original &rest arguments)
  "Present the section ORIGINAL describes in Help with ARGUMENTS.
Magit can describe the parent that inserted a whole group of rows."
  (if (not (ems-interactive-p 'magit-describe-section))
      (apply original arguments)
    (let* ((source (current-buffer))
           (brief (symbol-function 'magit-describe-section-briefly))
           section description
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (or (and (equal (car args) "%s, inserter unknown")
                       (eq (cadr args) description))
                  (and outer (funcall outer args result))))))
      (cl-letf (((symbol-function 'magit-describe-section-briefly)
                 (lambda (&rest values)
                   (let ((text (apply brief values)))
                     (if (or description (not (car values))) text
                       (with-current-buffer source
                         (setq section (car values)
                               description (emacsvox-magit--description text section nil))))))))
        (prog1 (apply original arguments)
          (when description
            (emacsvox-magit--present-description
             'magit-describe-section section description)))))))

(defun emacsvox-magit--call-process-kill (original arguments)
  "Call `magit-process-kill' through ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name 'magit-process-kill))
      (apply original arguments)
    (let* ((process
            (and
             (fboundp 'magit-section-value-if)
             (ignore-errors (magit-section-value-if 'process))))
           (running
            (and process (eq (process-status process) 'run)))
           (force
            (and
             running
             (eq (process-get process 'sigint) t)))
           (result (apply original arguments)))
      (when (ems-interactive-p 'magit-process-kill)
        (let* ((failed (not running))
               (operation (if force 'kill 'interrupt))
               (text
                (cond
                 ((not process) "No process at point")
                 ((not running) "Process no longer running")
                 (force "Killed process")
                 (t "Interrupted process"))))
          (emacsvox-magit--submit-text
           text
           (emacsvox-magit-process-facts failed operation)
           'notification
           (if failed 'warn-user 'close-object))))
      result)))

(defun emacsvox--advice-magit-process-kill-around
    (original &rest arguments)
  "Present the result of interrupting or killing a Magit process."
  (emacsvox-magit--call-process-kill original arguments))

(defconst emacsvox-magit--view-setting-targets
  '(magit-diff-less-context
    magit-diff-more-context
    magit-diff-default-context
    magit-log-toggle-commit-limit
    magit-log-double-commit-limit
    magit-log-half-commit-limit
    magit-refs-set-show-commit-count
    magit-diff-toggle-refine-hunk
    magit-diff-toggle-fontify-hunk
    magit-diff-toggle-file-filter
    magit-diff-switch-range-type
    magit-diff-flip-revs
    magit-toggle-buffer-lock
    magit-toggle-margin
    magit-cycle-margin-style
    magit-toggle-margin-details
    magit-toggle-log-margin-style
    magit-blob-mode
    magit-smerge-keep-current
    magit-smerge-keep-upper
    magit-smerge-keep-base
    magit-smerge-keep-lower
    magit-smerge-keep-all)
  "Commands that change the presentation or extent of a Magit view.")

(defun emacsvox-magit--setting-value-label (value)
  "Return a concise spoken label for setting VALUE."
  (cond
   ((stringp value) "absolute date and time")
   ((symbolp value)
    (replace-regexp-in-string "-" " " (symbol-name value)))
   (t (format "%s" value))))

(defun emacsvox-magit--view-setting-description (target)
  "Return the current view-setting description for TARGET."
  (pcase target
    ((or
      'magit-diff-less-context
      'magit-diff-more-context
      'magit-diff-default-context)
     (format
      "Diff context is %d lines"
      (if (fboundp 'magit-diff-get-context)
          (magit-diff-get-context)
        0)))
    ((or
      'magit-log-toggle-commit-limit
      'magit-log-double-commit-limit
      'magit-log-half-commit-limit)
     (let ((limit
            (and
             (fboundp 'magit-log-get-commit-limit)
             (magit-log-get-commit-limit))))
       (if limit
           (format "Showing up to %d commits" limit)
         "Showing all commits")))
    ('magit-refs-set-show-commit-count
     (format
      "Commit counts shown for %s"
      (pcase magit-refs-show-commit-count
        ('all "all references")
        ('t "branches")
        (_ "no references"))))
    ('magit-diff-toggle-refine-hunk
     (format
      "Hunk refinement %s"
      (pcase magit-diff-refine-hunk
        ('all "enabled immediately")
        ('t "enabled on selection")
        (_ "disabled"))))
    ('magit-diff-toggle-fontify-hunk
     (format
      "Hunk fontification %s"
      (pcase magit-diff-fontify-hunk
        ('all "enabled immediately")
        ('t "enabled on selection")
        (_ "disabled"))))
    ('magit-diff-toggle-file-filter "Toggled diff file filter")
    ('magit-diff-switch-range-type
     (format "Diff range is %s" (or magit-buffer-diff-range "unchanged")))
    ('magit-diff-flip-revs
     (format "Flipped diff range to %s"
             (or magit-buffer-diff-range "unchanged")))
    ('magit-toggle-buffer-lock
     (if magit-buffer-locked-p "Buffer locked" "Buffer unlocked"))
    ('magit-toggle-margin
     (if
         (and
          (fboundp 'magit--right-margin-active)
          (magit--right-margin-active))
         "Right margin shown"
       "Right margin hidden"))
    ('magit-cycle-margin-style
     (format
      "Right margin style is %s"
      (emacsvox-magit--setting-value-label
       (cadr magit--right-margin-config))))
    ('magit-toggle-margin-details
     (if
         (nth 3 magit--right-margin-config)
         "Right margin details shown"
       "Right margin details hidden"))
    ('magit-toggle-log-margin-style
     (if
         magit-log-margin-show-shortstat
         "Log margin shows short statistics"
       "Log margin shows author and date"))
    ('magit-blob-mode
     (if magit-blob-mode
         "Blob navigation mode enabled"
       "Blob navigation mode disabled"))
    ((or
      'magit-smerge-keep-current
      'magit-smerge-keep-upper
      'magit-smerge-keep-base
      'magit-smerge-keep-lower
      'magit-smerge-keep-all)
     (format
      "Kept %s conflict version"
      (pcase target
        ('magit-smerge-keep-current "current")
        ('magit-smerge-keep-upper "upper")
        ('magit-smerge-keep-base "base")
        ('magit-smerge-keep-lower "lower")
        (_ "all"))))
    (_
     (format
      "Changed %s"
      (emacsvox-magit--operation-label target)))))

(defun emacsvox-magit--present-view-setting (target)
  "Present the view setting changed by TARGET."
  (emacsvox-magit--submit-text
   (concat
    (propertize
     (concat (emacsvox-magit--view-setting-description target) ". ")
     'personality 'voice-annotate)
    (emacsvox-magit--line-content))
   (append
    (emacsvox-magit-view-facts
     (emacsvox-magit-current-view-kind)
     'operation-completed)
    (list :vcs-operation target))
   'state-change 'task-done))

(cl-loop
 for target in emacsvox-magit--view-setting-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     "Present a changed Magit view setting."
     (when (ems-interactive-p ',target)
       (emacsvox-magit--present-view-setting ',target)))))

(defun emacsvox-magit--call-transient-refresh
    (original target arguments)
  "Call refresh prefix ORIGINAL for TARGET with ARGUMENTS.
Only present the invocation that applies the transient's selected values."
  (let ((refreshing (eq transient-current-command target))
        (result (apply original arguments)))
    (when
        (and refreshing (ems-interactive-p target))
      (emacsvox-magit--submit-text
       (concat
        (propertize
         (format
          "Refreshed %s view. "
          (emacsvox-magit--view-kind-label
           (emacsvox-magit-current-view-kind)))
         'personality 'voice-annotate)
        (emacsvox-magit--line-content))
       (append
        (emacsvox-magit-view-facts
         (emacsvox-magit-current-view-kind)
         'refresh-completed)
        (list :vcs-operation target))
       'notification 'task-done))
    result))

(defun emacsvox--advice-magit-diff-refresh-around
    (original &rest arguments)
  "Present a diff refresh, but not initial transient entry."
  (emacsvox-magit--call-transient-refresh
   original 'magit-diff-refresh arguments))

(defun emacsvox--advice-magit-log-refresh-around
    (original &rest arguments)
  "Present a log refresh, but not initial transient entry."
  (emacsvox-magit--call-transient-refresh
   original 'magit-log-refresh arguments))

(defun emacsvox--advice-magit-patch-save-around
    (original file &rest arguments)
  "Present a patch exported to FILE."
  (if (not (eq ems--interactive-fn-name 'magit-patch-save))
      (apply original file arguments)
    (let ((result (apply original file arguments)))
      (when (ems-interactive-p 'magit-patch-save)
        (emacsvox-magit--submit-text
         (format "Saved patch to %s" (abbreviate-file-name file))
         (append
          (emacsvox-magit-view-facts 'diff 'operation-completed)
          '(:vcs-operation magit-patch-save))
         'state-change 'save-object))
      result)))

(defun emacsvox--advice-magit-do-async-shell-command-around
    (original file &rest arguments)
  "Present an asynchronous shell command started for FILE."
  (if
      (not
       (eq ems--interactive-fn-name 'magit-do-async-shell-command))
      (apply original file arguments)
    (let ((result (apply original file arguments)))
      (when (ems-interactive-p 'magit-do-async-shell-command)
        (emacsvox-magit--submit-text
         (format
          "Started shell command for %s"
          (file-name-nondirectory file))
         (append
          (emacsvox-magit-view-facts
           (emacsvox-magit-current-view-kind) nil)
          '(:vcs-operation magit-do-async-shell-command))
         'notification 'progress))
      result)))

(defun emacsvox--advice-magit-commit-add-log-after (&rest _)
  "Present insertion of a changelog stub into the commit message."
  (when (ems-interactive-p 'magit-commit-add-log)
    (emacsvox-magit--submit-text
     "Added changelog entry to commit message"
     (emacsvox-magit-commit-facts
      'add-log 'operation-completed)
     'state-change 'open-object)))

(defconst emacsvox-magit--simple-advice-targets
  (append
   '(magit-show-commit
     magit-kill-this-buffer
     magit-blob-visit-file)
   emacsvox-magit--blob-targets
   '(magit-refresh magit-status)
   emacsvox-magit--quit-targets
   '(magit-refresh-all
     magit-process-finish)
   '(magit-commit-add-log)
   emacsvox-magit--view-setting-targets
   '(magit-blame-quit
     magit-blame
     magit-blame-cycle-style)
   (mapcar #'car emacsvox-magit--blame-entry-targets))
  "Current Magit targets that receive native after advice.")

(defvar emacsvox-magit--setting-up-buffer nil
  "Non-nil while `magit-setup-buffer-internal' is preparing a view.")

(defconst emacsvox-magit--dedicated-view-targets
  '(magit-status
    magit-show-commit
    magit-list-repositories
    magit-repolist-status
    magit-blob-visit-file
    magit-blame
    magit-blame-addition
    magit-blame-echo
    magit-blame-removal
    magit-blame-reverse
    magit-diff-show-or-scroll-up
    magit-diff-show-or-scroll-down
    magit-diff-while-committing
    git-rebase-show-commit
    git-rebase-show-or-scroll-up
    git-rebase-show-or-scroll-down)
  "Commands whose more specific advice presents their opened view.")

(defconst emacsvox-magit--dedicated-operation-targets
  '(magit-stage
    magit-stage-files
    magit-stage-modified
    magit-file-stage
    magit-unstage
    magit-unstage-files
    magit-unstage-all
    magit-file-unstage
    magit-repolist-fetch
    magit-repolist-find-file-other-frame)
  "Operations whose specific feedback supersedes process-boundary feedback.")

(defconst emacsvox-magit--staging-targets
  '(magit-stage magit-stage-files magit-stage-modified magit-file-stage
    magit-unstage magit-unstage-files magit-unstage-all magit-file-unstage)
  "Staging commands whose feedback depends on observed Git results.")

(defconst emacsvox-magit--checked-operation-targets
  '(magit-branch-checkout magit-branch-or-checkout magit-branch-rename
    magit-remote-rename magit-remote-remove
    magit-stash-both magit-stash-index magit-stash-worktree
    magit-stash-keep-index)
  "Commands requiring one result across several synchronous Git calls.")

(defun emacsvox-magit--staging-subject (target arguments section)
  "Describe what TARGET will change using ARGUMENTS and SECTION."
  (let* ((scope (and (memq target '(magit-stage magit-unstage))
                    (magit-diff-scope)))
         (files
          (cond
           ((memq target '(magit-stage-files magit-unstage-files))
            (car arguments))
           ((eq scope 'files) (magit-region-values nil t))
           ((eq scope 'file)
            (list (emacsvox-magit--heading-value section)))
           ((memq target '(magit-file-stage magit-file-unstage))
            (list (or (and (boundp 'magit-buffer-file-name)
                           magit-buffer-file-name)
                      buffer-file-name))))))
    (cond ((and (length= files 1) (stringp (car files))) (car files))
          ((length> files 1) (format "%d files" (length files)))
          ((memq scope '(region hunk hunks))
           "selected changes")
          (t "changes"))))

(defun emacsvox-magit--present-staging-result
    (target section subject results &optional error-p)
  "Present TARGET's RESULTS or the refreshed Magit destination.
SECTION and SUBJECT identify the original selection for outcome messages."
  (let* ((unstage (memq target '(magit-unstage magit-unstage-files
                                magit-unstage-all magit-file-unstage)))
         (verb (if unstage "unstage" "stage"))
         (failed (or error-p (aref results 1)))
         (changed (and (not failed) (> (aref results 0) 0)))
         (facts
          (emacsvox-magit-section-facts
           nil section
           (if changed (if unstage 'entry-unstaged 'entry-staged)
             'operation-failed))))
    (when changed
      (setq facts (plist-put facts :states
                             (list (if unstage 'unstaged 'staged)))))
    (if (and changed (derived-mode-p 'magit-mode))
        ;; Describe the destination without assigning the previous selection's
        ;; staged or unstaged state to the section now at point.
        (emacsvox-magit-present-line 'select-object 'navigation)
      (emacsvox-magit--submit-text
       (cond (failed (format "Failed to %s %s" verb subject))
             (changed (format "%s %s" (if unstage "Unstaged" "Staged") subject))
             (t (format "No changes %s" (if unstage "unstaged" "staged"))))
       (append facts (list :vcs-operation target))
       'state-change (if changed 'select-object 'warn-user)))))

(defun emacsvox-magit--call-checked-operation (original target arguments)
  "Run ORIGINAL for TARGET with ARGUMENTS, then present the observed outcome."
  (cond
   ;; These commands also have an asynchronous branch-creation path.
   ;; Its existing process adapter owns that lifecycle.
   ((and (memq target '(magit-branch-checkout magit-branch-or-checkout))
         (cadr arguments))
    (apply original arguments))
   (emacsvox-magit--git-results
    (let ((ems--interactive-fn-name nil)) (apply original arguments)))
   ((not (ems-interactive-p target)) (apply original arguments))
   (t
    (let* ((emacsvox-magit--git-results (vector 0 nil))
           (emacsvox-magit--git-processes nil)
           (staging (memq target emacsvox-magit--staging-targets))
           (section (and staging (magit-current-section)))
           (subject (and staging
                         (emacsvox-magit--staging-subject target arguments section)))
           ;; Refresh can destroy or relocate the original section.
           (snapshot (and section
                          (list :type (emacsvox-magit--section-value section 'type)
                                :hidden (emacsvox-magit--section-value section 'hidden)))))
      (unless staging (emacsvox-magit--present-operation target 'started))
      (condition-case error-data
          (let ((result (apply original arguments)))
            (emacsvox-magit--collect-finished-processes)
            (if staging
                (emacsvox-magit--present-staging-result
                 target snapshot subject emacsvox-magit--git-results)
              (emacsvox-magit--present-operation
               target (cond ((aref emacsvox-magit--git-results 1) 'failed)
                            ((zerop (aref emacsvox-magit--git-results 0)) 'unchanged)
                            (t 'completed))))
            result)
        (error
         (if staging
             (emacsvox-magit--present-staging-result
              target snapshot subject emacsvox-magit--git-results t)
           (emacsvox-magit--present-operation target 'failed))
         (signal (car error-data) (cdr error-data))))))))

(cl-loop
 for target in (append emacsvox-magit--staging-targets
                       emacsvox-magit--checked-operation-targets)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do (eval `(defun ,function (original &rest arguments)
             "Present the completed interactive Git command."
             (emacsvox-magit--call-checked-operation
              original ',target arguments))))

(defun emacsvox-magit--operation-label (operation)
  "Return a concise spoken label for OPERATION."
  (let* ((name (if operation (symbol-name operation) "Magit command"))
         (name
          (replace-regexp-in-string
           "\\`\\(?:magit\\|git\\)-" "" name)))
    (setq name (replace-regexp-in-string "-" " " name))
    (if emacsvox-magit--operation-detail
        (format "%s, %s" name emacsvox-magit--operation-detail)
      name)))

(defun emacsvox-magit--operation-facts (operation &optional event)
  "Return current-view facts for OPERATION and optional EVENT."
  (append
   (list
    :role 'vcs-view
    :vcs-view-kind (emacsvox-magit-current-view-kind))
   (when operation (list :vcs-operation operation))
   (when event (list :events (list event)))))

(defun emacsvox-magit--present-operation
    (operation state &optional asynchronous)
  "Present OPERATION in lifecycle STATE.
When ASYNCHRONOUS is non-nil, use process facts for terminal states."
  (let* ((label (emacsvox-magit--operation-label operation))
         (event
          (pcase state
            ('completed 'operation-completed)
            ('failed 'operation-failed)))
         (facts
          (if (and asynchronous event)
              (emacsvox-magit-process-facts
               (eq state 'failed) operation)
            (emacsvox-magit--operation-facts operation event)))
         (text
          (format
           "%s %s"
           (pcase state
             ('started "Started")
             ('completed "Completed")
             ('unchanged "No change for")
             ('failed "Failed"))
           label))
         (icon
          (pcase state
            ('started 'progress)
            ('completed 'task-done)
            ('unchanged 'select-object)
            ('failed 'warn-user))))
    (emacsvox-magit--submit-text
     text facts 'notification icon)))

(defun emacsvox-magit--call-synchronous-operation (original arguments)
  "Call a synchronous Git operation through ORIGINAL with ARGUMENTS."
  (let ((operation ems--interactive-fn-name))
    (if
        (or
         (null operation)
         (memq operation emacsvox-magit--dedicated-view-targets)
         (memq operation emacsvox-magit--dedicated-operation-targets)
         (not (ems-interactive-p operation)))
        (apply original arguments)
      ;; Anonymous bindings have no command name to publish.
      (unless (symbolp operation) (setq operation nil))
      (emacsvox-magit--present-operation operation 'started)
      (condition-case error-data
          (let* ((result (apply original arguments))
                 (failed (and (integerp result) (not (zerop result)))))
            (emacsvox-magit--present-operation
             operation (if failed 'failed 'completed))
            result)
        (error
         (emacsvox-magit--present-operation operation 'failed)
         (signal (car error-data) (cdr error-data)))))))

(defun emacsvox--advice-magit-run-git-around
    (original &rest arguments)
  "Present a synchronous `magit-run-git' operation."
  (emacsvox-magit--call-synchronous-operation original arguments))

(defun emacsvox--advice-magit-git-around
    (original &rest arguments)
  "Present a synchronous `magit-git' operation."
  (emacsvox-magit--call-synchronous-operation original arguments))

(defun emacsvox--advice-magit-run-git-with-input-around
    (original &rest arguments)
  "Present a synchronous `magit-run-git-with-input' operation."
  (if (file-remote-p default-directory)
      ;; Magit implements the remote path asynchronously and waits for it.
      ;; Leave the interactive marker for `magit-start-process' so that its
      ;; actual process status owns the lifecycle feedback.
      (apply original arguments)
    (emacsvox-magit--call-synchronous-operation original arguments)))

(defun emacsvox--advice-magit-msg-around (original format-string &rest args)
  "Keep the command line on screen when Emacsvox announces the start.
Pass FORMAT-STRING and ARGS to ORIGINAL without consuming the command
marker needed by the process adapter."
  (let ((operation ems--interactive-fn-name))
    (if (and (equal format-string "Running %s %s")
             (or emacsvox-magit--git-results
                 (and operation
                      (not (memq operation emacsvox-magit--dedicated-view-targets))
                      (not (memq operation emacsvox-magit--dedicated-operation-targets)))))
        (let ((emacsvox-speak-messages nil)) (apply original format-string args))
      (apply original format-string args))))

(defun emacsvox--advice-magit-process-sentinel-around (original process event)
  "Leave completion speech to the Git command that owns PROCESS.
Preserve other messages, including errors from ORIGINAL handling EVENT."
  (if (not (or (process-get process 'emacsvox-magit-collected)
               (process-get process 'emacsvox-magit-operation-label)))
      (funcall original process event)
    (let* ((done (concat (capitalize (process-name process)) " finished"))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (or (equal args (list done))
                  (and outer (funcall outer args result))))))
      (funcall original process event))))

(defun emacsvox--advice-magit-start-process-around
    (original program &optional input &rest arguments)
  "Present an asynchronous process started by an interactive Magit command."
  (if emacsvox-magit--git-results
      (let ((process (apply original program input arguments)))
        (process-put process 'emacsvox-magit-collected emacsvox-magit--git-results)
        (push process emacsvox-magit--git-processes)
        process)
    (let ((operation ems--interactive-fn-name))
      (if
          (or
           (null operation)
           (memq operation emacsvox-magit--dedicated-view-targets)
           (memq operation emacsvox-magit--dedicated-operation-targets)
           (not (ems-interactive-p operation)))
          (apply original program input arguments)
        ;; Keep the label for the sentinel, never the binding's environment.
        (unless (symbolp operation) (setq operation nil))
        (condition-case error-data
            (let* ((process (apply original program input arguments))
                   (label (emacsvox-magit--operation-label operation)))
              (process-put process 'emacsvox-magit-operation operation)
              (process-put process 'emacsvox-magit-operation-label label)
              (emacsvox-magit--present-operation operation 'started t)
              process)
          (error
           (emacsvox-magit--present-operation operation 'failed t)
           (signal (car error-data) (cdr error-data))))))))

(defun emacsvox-magit--view-kind-label (kind)
  "Return a concise spoken label for Magit view KIND."
  (capitalize
   (replace-regexp-in-string "-" " " (symbol-name kind))))

(defun emacsvox-magit--present-opened-buffer (buffer target)
  "Present BUFFER opened by interactive TARGET."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((kind (emacsvox-magit-current-view-kind)))
        (emacsvox-magit--submit-text
         (concat
          (propertize
           (format
            "%s view. "
            (emacsvox-magit--view-kind-label kind))
           'personality 'voice-annotate)
          (let ((line (emacsvox-magit--line-content)))
            (if (> (length line) 0)
                line
              (emacsvox-magit--buffer-summary))))
         (append
          (emacsvox-magit-view-facts kind 'vcs-view-opened)
          (when (symbolp target) (list :vcs-operation target)))
         'navigation 'open-object)))))

(defvar emacsvox-magit--opening-row nil
  "Commit ID and source row while Magit opens a revision.")

(defvar-local emacsvox-magit--subject-marks nil
  "Speech ranges for the revisions in this buffer's history.")

;; Magit runs the mode again on every history move, even in the same buffer.
(put 'emacsvox-magit--subject-marks 'permanent-local t)

(defun emacsvox-magit--commit-row ()
  "Read the commit row supplying a log or status visit."
  (when-let* (((derived-mode-p 'magit-log-mode 'magit-status-mode))
              (section (magit-current-section))
              ((eq (emacsvox-magit--section-value section 'type) 'commit))
              (id (emacsvox-magit--section-value section 'value))
              ((stringp id)))
    (cons id (emacsvox--protect-choice-text
              (buffer-substring-no-properties (pos-bol) (pos-eol)) (pos-bol) (pos-eol)))))

(defun emacsvox-magit--subject-start ()
  "Return the position of the subject in the current revision."
  (when-let* (((derived-mode-p 'magit-revision-mode))
              ((bound-and-true-p magit-root-section))
              (section (magit-get-section '((commit-message) (commitbuf))))
              (start (emacsvox-magit--section-value section 'start))
              ((<= (point-min) start (point-max))))
    start))

(defun emacsvox-magit--restore-subject ()
  "Apply marks from the matching commit to its subject and later revisits."
  (when-let* ((id (bound-and-true-p magit-buffer-revision-oid))
              (start (emacsvox-magit--subject-start)))
    (save-excursion
      (goto-char start)
      (let* ((size (- (pos-eol) start))
             (row (cdr emacsvox-magit--opening-row))
             (key (cons id size))
             (ranges (cdr (assoc key emacsvox-magit--subject-marks))))
        (when (and row (> size 0) (string-prefix-p (car emacsvox-magit--opening-row) id)
                   (string-suffix-p (buffer-substring-no-properties start (pos-eol)) row))
          (pcase-dolist (`(,from ,to ,props) (object-intervals (substring row (- size))))
            (let ((mask (plist-get props 'emacsvox-aural--password-source))
                  (mute (emacsvox-aural-voice-inaudible-p (plist-get props 'personality))))
              (when (or mask mute)
                (cl-pushnew (list from to mask mute) ranges :test #'equal)))))
        (when ranges
          ;; Save only the ranges.  Use the full ID because a branch can
          ;; change commits.  Limit the list as Magit does for history.
          (setf (alist-get key emacsvox-magit--subject-marks nil nil #'equal) ranges)
          (when-let* ((tail (nthcdr 30 emacsvox-magit--subject-marks))) (setcdr tail nil))
          (pcase-dolist (`(,from ,to ,mask ,mute) ranges)
            (when mask (emacsvox--protect-yanked-range (+ start from) (+ start to) mask t))
            (when mute
              (with-silent-modifications
                (put-text-property (+ start from) (+ start to) 'personality 'inaudible)))))))))

(defun emacsvox-magit--refresh-revision (original &rest args)
  "Keep marks when ORIGINAL draws the revision with ARGS."
  (prog1 (apply original args)
    (emacsvox-magit--restore-subject)))

(defun emacsvox-magit--destination-line (&optional visit visibility)
  "Identify a revision on a VISIT or its header, retaining VISIBILITY."
  (let ((line (emacsvox-magit--line-content visibility)))
    (if-let* (((derived-mode-p 'magit-revision-mode))
              ((or visit
                   (let ((section (magit-current-section)))
                     (and (eq (emacsvox-magit--section-value section 'type) 'headers)
                          (= (pos-bol) (emacsvox-magit--section-value section 'start))))))
              (start (emacsvox-magit--subject-start))
              ((/= start (pos-bol))))
        ;; Many headers consist entirely of a hash, muted by default.
        (save-excursion
          (goto-char start)
          (concat (emacsvox-aural-source-substring start (pos-eol)) ". " line))
      line)))

(defun emacsvox-magit--restore-history (original &rest args)
  "Let ORIGINAL restore the view with ARGS before speaking its final row.
Help restores point only after Magit has finished setting up the view."
  (let ((ems--interactive-fn-name nil))
    (apply original args)))

(defun emacsvox-magit--history-row (original buffer)
  "Describe the restored Magit BUFFER or leave other history to ORIGINAL."
  (let ((target ems--interactive-fn-name))
    (if-let* (((memq target '(magit-go-backward magit-go-forward push-button)))
              (window (get-buffer-window buffer 'visible))
              ((with-current-buffer buffer (derived-mode-p 'magit-mode))))
        (with-selected-window window
          (ems-interactive-p target)
          (emacsvox-magit--submit-text
           (emacsvox-magit--destination-line t)
           (emacsvox-magit-view-facts (emacsvox-magit-current-view-kind) 'focus-entered)
           'navigation 'select-object))
      (funcall original buffer))))

(defun emacsvox--advice-magit-setup-buffer-internal-around
    (original &rest arguments)
  "Present a fully refreshed Magit view created through the setup boundary."
  (let* ((target ems--interactive-fn-name)
         (emacsvox-magit--setting-up-buffer t)
         (emacsvox-magit--opening-row
          (and (eq (car arguments) 'magit-revision-mode) (emacsvox-magit--commit-row)))
         (buffer (apply original arguments)))
    (when
        (and
         target
         (not (memq target emacsvox-magit--dedicated-view-targets))
         (ems-interactive-p target))
      (emacsvox-magit--present-opened-buffer buffer target))
    buffer))

(defun emacsvox--advice-magit-display-buffer-around
    (original buffer &rest arguments)
  "Present BUFFER when it is displayed outside the setup boundary."
  (let ((target ems--interactive-fn-name)
        (result (apply original buffer arguments)))
    (when
        (and
         target
         (not emacsvox-magit--setting-up-buffer)
         (not magit-display-buffer-noselect)
         (not (memq target emacsvox-magit--dedicated-view-targets))
         (ems-interactive-p target))
      (emacsvox-magit--present-opened-buffer buffer target))
    result))

(defun emacsvox-magit--add-advice (target where function &optional props)
  "Advise TARGET at WHERE with FUNCTION and PROPS, keeping Transient help."
  ;; Transient puts its description on the symbol, outside the function.
  ;; Advice normally reconstructs help from the function alone.
  (let ((doc (and (or (get target 'transient--prefix)
                      (get target 'transient--suffix))
                  (get target 'function-documentation))))
    (advice-add target where function props)
    ;; Keep plain text and lazy references to compiled documentation.
    (when (or (stringp doc)
              (and (stringp (car-safe doc)) (integerp (cdr doc))))
      (put target 'function-documentation doc))))

(defun emacsvox-magit--install-advice ()
  "Install advice for the Magit functions that are currently loaded."
  (dolist (target (append emacsvox-magit--staging-targets
                          emacsvox-magit--checked-operation-targets))
    (when (fboundp target)
      ;; Remove the former unconditional staging feedback on a live reload.
      (when (memq target emacsvox-magit--staging-targets)
        (advice-remove target (intern (format "emacsvox--advice-%s-after" target))))
      (let ((function (intern (format "emacsvox--advice-%s-around" target))))
        (unless (advice-member-p function target)
          (emacsvox-magit--add-advice target :around function '((name . emacsvox)))))))
  (dolist (target emacsvox-magit--simple-advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (emacsvox-magit--add-advice target :after function '((name . emacsvox))))))
  (when
      (fboundp 'magit-diff-show-or-scroll-up)
    (dolist
        (entry
         '((magit-diff-show-or-scroll-up
            emacsvox--advice-magit-diff-show-or-scroll-up-around)
           (magit-diff-show-or-scroll-down
            emacsvox--advice-magit-diff-show-or-scroll-down-around)))
      (pcase-let ((`(,target ,function) entry))
        (unless (advice-member-p function target)
          (emacsvox-magit--add-advice
           target :around function '((name . emacsvox)))))))
  (dolist (target (append emacsvox-magit--navigation-targets
                          emacsvox-magit--visibility-targets
                          emacsvox-magit--blame-navigation-targets
                          emacsvox-magit--section-movement-targets
                          emacsvox-magit--reference-navigation-targets))
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (emacsvox-magit--add-advice target :around function '((name . emacsvox))))))
  (dolist (target emacsvox-magit--copy-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (emacsvox-magit--add-advice target :around function '((name . emacsvox))))))
  (dolist (target emacsvox-magit--destination-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (emacsvox-magit--add-advice target :around function '((name . emacsvox))))))
  (dolist (target emacsvox-magit--browse-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (emacsvox-magit--add-advice target :around function '((name . emacsvox))))))
  (dolist
      (entry
       '((magit-refresh-buffer emacsvox-magit--refresh-rows)
         (magit-find-file-noselect emacsvox-magit--visit-file)
         (magit-revision-refresh-buffer emacsvox-magit--refresh-revision)
         (magit-xref-restore emacsvox-magit--restore-history)
         (emacsvox--help-history-after emacsvox-magit--history-row)
         (magit-describe-section-briefly emacsvox-magit--describe-briefly)
         (magit-describe-section emacsvox-magit--describe-section)
         (magit-setup-buffer-internal
          emacsvox--advice-magit-setup-buffer-internal-around)
         (magit-display-buffer
          emacsvox--advice-magit-display-buffer-around)
         (magit-run-git
          emacsvox--advice-magit-run-git-around)
         (magit-process-finish
          emacsvox--advice-magit-process-finish-around)
         (magit-git
          emacsvox--advice-magit-git-around)
         (magit-run-git-with-input
          emacsvox--advice-magit-run-git-with-input-around)
         (magit-msg
          emacsvox--advice-magit-msg-around)
         (magit-process-sentinel
          emacsvox--advice-magit-process-sentinel-around)
         (magit-start-process
          emacsvox--advice-magit-start-process-around)
         (magit-process-kill
          emacsvox--advice-magit-process-kill-around)
         (magit-diff-refresh
          emacsvox--advice-magit-diff-refresh-around)
         (magit-log-refresh
          emacsvox--advice-magit-log-refresh-around)
         (magit-mouse-toggle-section
          emacsvox--advice-magit-mouse-toggle-section-around)
         (magit-patch-save
          emacsvox--advice-magit-patch-save-around)
         (magit-do-async-shell-command
          emacsvox--advice-magit-do-async-shell-command-around)))
    (pcase-let ((`(,target ,function) entry))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (emacsvox-magit--add-advice target :around function)))))

(dolist
    (feature
     '(magit
       magit-apply
       magit-blame
       magit-branch
       magit-commit
       magit-diff
       magit-dired
       magit-extras
       magit-files
       magit-log
       magit-margin
       magit-process
       magit-patch
       magit-refs
       magit-repos
       magit-remote
       magit-section
       magit-stash
       magit-status))
  (eval-after-load feature #'emacsvox-magit--install-advice))

;;; Selection highlights must not overwrite source personalities:

(defconst emacsvox-magit--focus-faces
  '(magit-section-highlight magit-section-heading-selection
    magit-diff-file-heading-highlight magit-diff-file-heading-selection)
  "Positional highlights already represented by Magit navigation facts.")

(defun emacsvox-magit--focus-overlay-p (overlay)
  "Return non-nil for a purely positional Magit highlight OVERLAY."
  (when-let* ((buffer (overlay-buffer overlay)))
    (with-current-buffer buffer
      (and (derived-mode-p 'magit-section-mode)
           (cl-intersection
            emacsvox-magit--focus-faces
            (append
             (emacsvox-aural-face-names (overlay-get overlay 'face))
             (emacsvox-aural-face-names (overlay-get overlay 'font-lock-face))))))))

(defun emacsvox-magit--preserve-highlighted-source (original overlay face &optional position)
  "Use ORIGINAL to resolve FACE at POSITION unless OVERLAY marks Magit focus.
Keep deliberate personalities, including custom hash voices, during
highlight creation, movement and removal."
  (unless (emacsvox-magit--focus-overlay-p overlay)
    (funcall original overlay face position)))

(defun emacsvox-magit--source-faces (original &optional position buffer)
  "Capture source faces through ORIGINAL at POSITION in BUFFER.
Ignore positional Magit overlays so explicit line and region reading agree
with Magit navigation about the source text's voices."
  (let ((records (funcall original position buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (if (derived-mode-p 'magit-section-mode)
          (cl-remove-if
           (lambda (record)
             (and (eq (plist-get record :source) 'overlay)
                  (memq (plist-get record :face) emacsvox-magit--focus-faces)))
           records)
        records))))

(unless (advice-member-p #'emacsvox-magit--source-faces
                         'emacsvox-aural-capture-source-faces)
  (advice-add 'emacsvox-aural-capture-source-faces :around
              #'emacsvox-magit--source-faces))

(with-eval-after-load 'emacsvox-advice
  (unless (advice-member-p #'emacsvox-magit--preserve-highlighted-source
                           'emacsvox--overlay-voice)
    (advice-add 'emacsvox--overlay-voice :around
                #'emacsvox-magit--preserve-highlighted-source)))

;;; Repository list:

(require 'emacsvox-magit-repositories)

(defun emacsvox-magit--install-repolist-advice ()
  "Install current repository-list advice."
  (dolist (entry emacsvox-magit--repolist-around-advice)
    (pcase-let ((`(,target ,function) entry))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox))))))
  (dolist (entry emacsvox-magit--repolist-after-advice)
    (pcase-let ((`(,target ,function) entry))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox)))))))

(with-eval-after-load 'magit-repos
  (emacsvox-magit--install-repolist-advice))

;;; Log selection:

(defun emacsvox-magit--log-selection-revision ()
  "Return the commit selected in a Magit log-selection buffer."
  (and
   (fboundp 'magit-commit-at-point)
   (ignore-errors (magit-commit-at-point))))

(defun emacsvox--advice-magit-log-select-pick-around
    (original &rest arguments)
  "Present a selected log commit unless its callback owns feedback."
  (if (not (eq ems--interactive-fn-name 'magit-log-select-pick))
      (apply original arguments)
    (let* ((revision (emacsvox-magit--log-selection-revision))
           (emacsvox-magit--operation-detail
            (and revision (format "commit %s" revision)))
           (result (apply original arguments)))
      (when (ems-interactive-p 'magit-log-select-pick)
        (emacsvox-magit--submit-text
         (format "Selected commit %s" (or revision "at point"))
         '(:role vcs-view
           :vcs-view-kind log
           :vcs-operation magit-log-select-pick
           :events (operation-completed))
         'state-change 'select-object))
      result)))

(defun emacsvox--advice-magit-log-select-quit-around
    (original &rest arguments)
  "Present return from a canceled Magit log selection."
  (if (not (eq ems--interactive-fn-name 'magit-log-select-quit))
      (apply original arguments)
    (let ((result (apply original arguments)))
      (when (ems-interactive-p 'magit-log-select-quit)
        (emacsvox-magit--submit-text
         (emacsvox-magit--selected-destination-content)
         '(:role vcs-view
           :vcs-view-kind log
           :vcs-operation magit-log-select-quit
           :events (vcs-view-closed))
         'state-change 'close-object))
      result)))

(defconst emacsvox-magit--log-select-advice
  '((magit-log-select-pick
     emacsvox--advice-magit-log-select-pick-around)
    (magit-log-select-quit
     emacsvox--advice-magit-log-select-quit-around))
  "Around advice for completing or canceling log selection.")

(defun emacsvox-magit--install-log-select-advice ()
  "Install Magit log-selection advice."
  (dolist (entry emacsvox-magit--log-select-advice)
    (pcase-let ((`(,target ,function) entry))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox)))))))

(with-eval-after-load 'magit-log
  (emacsvox-magit--install-log-select-advice))

;;; Commit message editor:

(defvar git-commit-post-finish-hook)

(require 'emacsvox-magit-commit)

(cl-loop
 for (target operation icon) in emacsvox-magit--commit-history-targets
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present an interactive commit-message history operation."
     (emacsvox-magit--call-commit-history
      original ',target ',operation ',icon arguments))))

(cl-loop
 for (target operation label) in emacsvox-magit--commit-trailer-targets
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present an interactive commit-trailer insertion."
     (emacsvox-magit--call-commit-trailer
      original ',target ',operation ,label arguments))))

(cl-loop
 for (target operation label) in emacsvox-magit--commit-insertion-targets
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present an interactive commit-message insertion."
     (emacsvox-magit--call-commit-insertion
      original ',target ',operation ,label arguments))))

(defun emacsvox-magit-enable-commit-feedback ()
  "Install buffer-local Git commit lifecycle feedback."
  (add-hook
   'git-commit-post-finish-hook
   #'emacsvox-magit--commit-finish-feedback nil t)
  (add-hook
   'with-editor-post-cancel-hook
   #'emacsvox-magit--commit-cancel-feedback nil t)
  (emacsvox-magit--commit-start-feedback))

(defun emacsvox-magit--install-commit-advice ()
  "Install current Git commit-message advice."
  (dolist (entry emacsvox-magit--commit-around-advice)
    (pcase-let ((`(,target ,function) entry))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox))))))
  (dolist (entry emacsvox-magit--commit-after-advice)
    (pcase-let ((`(,target ,function) entry))
      (when
          (and
           (fboundp target)
           (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox)))))))

(with-eval-after-load 'git-commit
  (emacsvox-magit--install-commit-advice)
  (add-hook
   'git-commit-setup-hook
   #'emacsvox-magit-enable-commit-feedback))

;;; Keys:
(cl-declaim (special magit-file-mode-map))
(when (and (bound-and-true-p magit-file-mode-map)
           (keymapp magit-file-mode-map))
  (define-key magit-file-mode-map (kbd "C-c g") 'magit-file-dispatch))
(cl-declaim (special ctl-x-map))
(define-key ctl-x-map  "g" 'magit-status)

;;; Rebase:

(require 'emacsvox-magit-rebase)

(cl-loop
 for (target operation icon) in emacsvox-magit--rebase-action-targets
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present the result of an interactive rebase edit."
     (emacsvox-magit--call-rebase-action
      original ',target ',operation ',icon arguments))))

(cl-loop
 for (target scroll) in emacsvox-magit--rebase-view-targets
 for advice-function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(defun ,advice-function (original &rest arguments)
     "Present a revision display or scroll from an interactive rebase."
     (emacsvox-magit--call-diff-show-or-scroll
      original ',target ',scroll arguments))))

(defun emacsvox-magit-enable-rebase-feedback ()
  "Install buffer-local completion feedback for a rebase editor."
  (add-hook
   'with-editor-post-finish-hook
   #'emacsvox-magit--rebase-finish-feedback nil t)
  (add-hook
   'with-editor-post-cancel-hook
   #'emacsvox-magit--rebase-cancel-feedback nil t))

(defun emacsvox-magit--install-rebase-advice ()
  "Install advice after Git Rebase loads."
  (dolist (target (append '(git-rebase-backward-line)
                          (mapcar #'car emacsvox-magit--rebase-action-targets)
                          (mapcar #'car emacsvox-magit--rebase-view-targets)))
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (when (and (fboundp target) (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox))))))
  (unless
      (advice-member-p
       #'emacsvox--advice-git-rebase-forward-line-around
       'forward-line)
    (advice-add
     'forward-line :around
     #'emacsvox--advice-git-rebase-forward-line-around
     '((name . emacsvox)))))

(with-eval-after-load 'git-rebase
  (emacsvox-magit--install-rebase-advice)
  (add-hook
   'git-rebase-mode-hook
   #'emacsvox-magit-enable-rebase-feedback))

(provide 'emacsvox-magit)

;;; emacsvox-magit.el ends here
