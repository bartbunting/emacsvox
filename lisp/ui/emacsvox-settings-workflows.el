;;; emacsvox-settings-workflows.el --- Linked editing workflows -*- lexical-binding: t; -*-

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
;; Link focused menus to existing editors, retaining their persistence semantics.
;;; Code:
(require 'emacsvox-aural-menu)
(require 'emacsvox-input-protection)
(autoload 'emacsvox-reading-settings "emacsvox-reading-settings" nil t)
(autoload 'emacsvox-caps-lock-mode "emacsvox-caps-lock" nil t)
(autoload 'emacsvox-caps-lock-settings "emacsvox-caps-lock-settings" nil t)
(defvar emacsvox-caps-lock-mode nil)
(require 'emacsvox-aural-history)
(require 'emacsvox-pronounce)
(require 'emacsvox-speak-filters)
(defvar omnivox-average-pitch-contrast)
(defvar emacsvox-aural-preview-label-verbosity)
(defvar emacsvox-aural-training-mode)
(declare-function emacsvox-aural-training-mode "emacsvox-aural-explanation" (&optional arg))
(declare-function emacsvox-aural-describe-spatial-capabilities "emacsvox-aural-explanation" ())
(declare-function emacsvox-aural-list-semantics "emacsvox-aural-semantics" ())
(declare-function emacsvox-settings--custom-quit "emacsvox-settings" ())
(declare-function emacsvox-aural-set-history-limit "emacsvox-aural-recent-feedback" (limit))
(declare-function emacsvox-aural-toggle-interface-history-recording "emacsvox-aural-recent-feedback" ())
(declare-function emacsvox-aural-feedback-outline-mode "emacsvox-aural-feedback-details" (&optional arg))
(declare-function emacsvox-aural-change-feedback--remap-at-point "emacsvox-aural-change-feedback" ())
(declare-function emacsvox-aural-change-feedback--tune-at-point "emacsvox-aural-change-feedback" ())
(declare-function emacsvox-aural-remap-earcon-at-point "emacsvox-aural-tools" (&optional record))
(declare-function emacsvox-edit-aural-rules "emacsvox-aural-editor" (scope &optional fragment source-buffer))
(declare-function emacsvox-aural-home-drafts "emacsvox-aural-home" ())
(declare-function emacsvox-speech-status "emacsvox-speech-status" ())

(defun emacsvox-settings-workflows--open (feature command suffix &optional at-item)
  "Open COMMAND from FEATURE, returning to SUFFIX; optionally use captured AT-ITEM."
  (require feature)
  (let (opened)
    (emacsvox-aural-menu--open-browser
     (lambda ()
       (if at-item (emacsvox-aural-menu--call-at-item command)
         (call-interactively command))
       (setq opened (window-buffer (selected-window)))) suffix)
    (with-current-buffer opened
      (when (derived-mode-p 'emacsvox-aural-feedback-details-mode)
        (emacsvox-aural-feedback-outline-mode 1))
      (when (derived-mode-p 'emacsvox-aural-feedback-details-mode 'help-mode)
        (setq-local emacsvox-aural-ui--help-return-function
                    (if (derived-mode-p 'help-mode)
                        (let ((return emacsvox-aural-ui--return-function)
                              (buffer opened))
                          (lambda ()
                            (with-current-buffer buffer
                              (setq emacsvox-aural-ui--return-function nil)
                              (emacsvox-aural-ui-help-return-mode -1))
                            (funcall return)))
                      emacsvox-aural-ui--return-function))))))
(defun emacsvox-settings-workflows--change ()
  "Open a retained feedback draft for the captured source item."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-change-feedback
   #'emacsvox-aural-change-feedback 'emacsvox-settings-workflows--change t))
(defun emacsvox-settings-workflows--voice ()
  "Choose a voice mapping for the captured item in a preview draft."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-change-feedback
   #'emacsvox-aural-change-feedback--remap-at-point 'emacsvox-settings-workflows--voice t))
(defun emacsvox-settings-workflows--cue ()
  "Prepare a cue override for the captured item, choosing its scope explicitly."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-tools
   #'emacsvox-aural-remap-earcon-at-point 'emacsvox-settings-workflows--cue t))
(defun emacsvox-settings-workflows--explain ()
  "Explain the effective feedback for the captured item."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-explanation
   #'emacsvox-explain-aural-presentation 'emacsvox-settings-workflows--explain t))
(defun emacsvox-settings-workflows--recent ()
  "Review retained feedback and edit the selected frozen record."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-recent-feedback
   #'emacsvox-aural-list-recent-feedback 'emacsvox-settings-workflows--recent))

(defun emacsvox-settings-workflows--tune ()
  "Tune the named voice used at the captured source item.
Changes affect every use of that named voice.  Preview, save, and application
remain explicit in the editor; q retains unfinished work and returns here."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-change-feedback
   #'emacsvox-aural-change-feedback--tune-at-point 'emacsvox-settings-workflows--tune t))

(defun emacsvox-settings-workflows--say (text &optional icon)
  "Announce TEXT interruptibly with optional ICON."
  (emacsvox-transient--submit-text
   text (emacsvox-transient--menu-facts 'settings 'command-menu-value-changed)
   'state-change (or icon 'select-object)))

(defun emacsvox-settings-workflows--history-say (text)
  "Announce history setting TEXT without retaining the announcement."
  (let ((emacsvox-aural--history-recording-inhibited t))
    (emacsvox-settings-workflows--say text)))

(defun emacsvox-settings-workflows--history-limit (&optional delta)
  "Set the global history limit; Shift arrows change it by one.
Lowering the limit immediately removes the oldest excess records.  Zero clears
and disables history; increasing it cannot restore removed records.  Enter
accepts an exact nonnegative integer. Save is
separate and saves the limit, never the retained spoken text."
  (interactive)
  (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
  (require 'emacsvox-aural-recent-feedback)
  (let ((value (if delta
                   (max 0 (+ emacsvox-aural-presentation-history-limit delta))
                 (emacsvox-aural-menu--read-number
                  "History limit (lowering removes old entries; 0 clears): "
                  emacsvox-aural-presentation-history-limit))))
    (cl-letf (((symbol-function 'emacsvox-aural-tools--speak-history-setting) #'ignore))
      (emacsvox-aural-set-history-limit value))
    (emacsvox-settings-workflows--history-say
     (if (zerop value) "History disabled; retained records cleared"
       (format "History limit: %d" value)))))

(defun emacsvox-settings-workflows--history-interface ()
  "Toggle recording of Aural interface presentations globally.
Enable temporarily to diagnose interface feedback.  Navigation, previews and
status can then displace source feedback.  Save defaults separately."
  (interactive)
  (require 'emacsvox-aural-recent-feedback)
  (cl-letf (((symbol-function 'emacsvox-aural-tools--speak-history-setting)
             #'emacsvox-settings-workflows--history-say))
    (emacsvox-aural-toggle-interface-history-recording)))

(defun emacsvox-settings-workflows--history-save ()
  "Save the history limit and interface-recording policy through Customize.
This does not save retained feedback or restore discarded records."
  (interactive)
  (dolist (option '(emacsvox-aural-presentation-history-limit
                    emacsvox-aural-history-record-interface-presentations))
    (customize-save-variable option (symbol-value option)))
  (emacsvox-settings-workflows--history-say "History defaults saved"))

(defun emacsvox-settings-workflows--adjust (delta)
  "Adjust the selected numeric workflow control by DELTA steps."
  (let* ((object (with-selected-window (emacsvox-transient--navigation-window)
                   (when-let* ((button (button-at (point))))
                     (button-get button 'button-data))))
         (command (and object (oref object command))))
    (if (memq command '(emacsvox-settings-workflows--history-limit
                        emacsvox-settings-workflows--character-scale
                        emacsvox-settings-workflows--pitch-contrast))
        (funcall command delta)
      (emacsvox-settings-workflows--say
       "Not adjustable. Enter activates; left and right change sections."
       'warn-user))))
(defun emacsvox-settings-workflows--decrease ()
  "Lower the selected numeric setting by one step."
  (interactive) (emacsvox-settings-workflows--adjust -1))
(defun emacsvox-settings-workflows--increase ()
  "Raise the selected numeric setting by one step."
  (interactive) (emacsvox-settings-workflows--adjust 1))
(defun emacsvox-settings-workflows--bindings (map)
  "Add numeric workflow adjustments to transient MAP."
  (when (and transient-enable-menu-navigation transient--prefix
             (memq (oref transient--prefix command) '(emacsvox-settings-history
                       emacsvox-settings-reading-controls
                       emacsvox-settings-voice-presentation)))
    (keymap-set map "S-<left>" #'emacsvox-settings-workflows--decrease)
    (keymap-set map "S-<right>" #'emacsvox-settings-workflows--increase))
  map)
(advice-add 'transient--make-transient-map :filter-return
            #'emacsvox-settings-workflows--bindings)
(dolist (command '(emacsvox-settings-workflows--decrease
                   emacsvox-settings-workflows--increase))
  (define-key transient-predicate-map (vector command) #'transient--do-stay))

;;;###autoload
(transient-define-prefix emacsvox-settings-history ()
  "Manage retained feedback globally; lowering the limit deletes old records.
Changes apply immediately.  Save defaults separately through Customize."
  :refresh-suffixes t
  ["History policy (global)"
   ("l" (lambda () (format "Retained records: %d (0 clears)"
                           emacsvox-aural-presentation-history-limit))
    emacsvox-settings-workflows--history-limit :transient t)
   ("i" (lambda () (format "Record Aural interfaces: %s"
                           (if emacsvox-aural-history-record-interface-presentations "on" "off")))
    emacsvox-settings-workflows--history-interface :transient t)]
  ["Save and finish"
   ("w" "Save history defaults" emacsvox-settings-workflows--history-save :transient t)
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (require 'emacsvox-aural-history)
  (transient-setup 'emacsvox-settings-history nil nil :scope (emacsvox-aural-menu--context)))

;;;###autoload
(transient-define-prefix emacsvox-settings-feedback ()
  "Explain and edit current or recent feedback, preserving source context."
  ["Item where you opened settings"
   ("x" "Explain effective feedback" emacsvox-settings-workflows--explain :transient transient--do-suspend)
   ("c" "Change voice, cue, or tone (preview draft)" emacsvox-settings-workflows--change :transient transient--do-suspend)
   ("t" "Tune this item's named voice (shared)" emacsvox-settings-workflows--tune :transient transient--do-suspend)
   ("v" "Choose a voice for this item" emacsvox-settings-workflows--voice :transient transient--do-suspend)
   ("e" "Remap a cue with explicit scope" emacsvox-settings-workflows--cue :transient transient--do-suspend)]
  ["Recent feedback"
   ("h" "Review, replay, and edit retained feedback" emacsvox-settings-workflows--recent :transient transient--do-suspend)
   ("H" "History limits and recording" emacsvox-settings-history :transient transient--do-stack)]
  ["Finish"
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-feedback nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-workflows--rules (scope suffix)
  "Edit rules in SCOPE for the captured source, returning to SUFFIX."
  (emacsvox-settings-workflows--open
   'emacsvox-aural-editor
   (lambda () (interactive) (emacsvox-edit-aural-rules scope nil (current-buffer)))
   suffix))
(defun emacsvox-settings-workflows--personal ()
  "Edit personal rules with an explicit persistent save." (interactive)
  (emacsvox-settings-workflows--rules 'personal 'emacsvox-settings-workflows--personal))
(defun emacsvox-settings-workflows--session ()
  "Edit session rules without writing startup defaults." (interactive)
  (emacsvox-settings-workflows--rules 'session 'emacsvox-settings-workflows--session))
(defun emacsvox-settings-workflows--buffer ()
  "Edit rules for the captured buffer." (interactive)
  (emacsvox-settings-workflows--rules 'buffer 'emacsvox-settings-workflows--buffer))
(defun emacsvox-settings-workflows--features ()
  "Manage built-in and personal Presentation Options." (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-feature-fragments
   #'emacsvox-aural-list-feature-fragments 'emacsvox-settings-workflows--features))
(defun emacsvox-settings-workflows--face-label ()
  "Describe global visual-face presentation."
  (format "Visual-face presentation: %s"
          (if emacsvox-aural-face-presentation-enabled "on" "off")))
(defun emacsvox-settings-workflows--face ()
  "Turn voice changes from text faces on or off globally." (interactive)
  (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
  (emacsvox-aural-toggle-face-presentation)
  (emacsvox-transient--submit-text
   (emacsvox-settings-workflows--face-label)
   (emacsvox-transient--menu-facts 'presentation 'command-menu-value-changed)
   'state-change 'select-object))
(defun emacsvox-settings-workflows--save-face ()
  "Save only visual-face presentation as a startup default." (interactive)
  (customize-save-variable 'emacsvox-aural-face-presentation-enabled
                           emacsvox-aural-face-presentation-enabled)
  (emacsvox-transient--submit-text
   "Visual-face presentation default saved"
   (emacsvox-transient--menu-facts 'presentation 'command-menu-value-changed)
   'state-change 'save-object))

(defun emacsvox-settings-workflows--overrides ()
  "Review personal, session, and captured-buffer rules together.
Opening the overview changes no rules.  Edit, preview, disable, or remove a
selected rule explicitly; q returns to this menu."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-overrides
   #'emacsvox-aural-list-overrides 'emacsvox-settings-workflows--overrides))

(defun emacsvox-settings-workflows--semantics ()
  "Browse the registered roles, states, and events used by presentation rules.
This is a reference view; inspecting vocabulary changes no settings."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-semantics
   #'emacsvox-aural-list-semantics 'emacsvox-settings-workflows--semantics))

(defun emacsvox-settings-workflows--training-label ()
  "Describe session-wide training explanations."
  (format "Training explanations (session): %s"
          (if (bound-and-true-p emacsvox-aural-training-mode) "on" "off")))

(defun emacsvox-settings-workflows--training ()
  "Toggle automatic presentation explanations for this Emacs session.
Training adds explanations to supported feedback.  It affects all buffers,
uses the existing training lifecycle, and does not save a startup default."
  (interactive)
  (require 'emacsvox-aural-explanation)
  (emacsvox-aural-training-mode (if emacsvox-aural-training-mode -1 1))
  (emacsvox-transient--submit-text
   (emacsvox-settings-workflows--training-label)
   (emacsvox-transient--menu-facts 'training 'command-menu-value-changed)
   'state-change 'select-object))

(defun emacsvox-settings-workflows--training-voice ()
  "Edit the global named-voice assignment for semantic training explanations.
The active palette resolves this name; the default is annotate. Changing the
assignment does not edit the shared named voice or enable training. Customize
has separate Apply and Save actions. Returning with q does not save it."
  (interactive)
  (require 'emacsvox-aural-explanation)
  (emacsvox-settings-workflows--reading-options
   '(emacsvox-aural-training-voice) "*Customize Training Explanation Voice*"
   'emacsvox-settings-workflows--training-voice))

(defun emacsvox-settings-workflows--source-toggle-label (option label)
  "Describe buffer-local OPTION with LABEL in the captured source."
  (format "%s: %s" label
          (if (buffer-local-value option
               (emacsvox-aural-menu--source (emacsvox-aural-menu--context)))
              "on" "off")))

(defun emacsvox-settings-workflows--voice-lock ()
  "Toggle legacy face/personality voice mapping in the captured buffer.
Semantic presentation and explicit face rules remain independent.  This uses
Voice Lock's change hooks and does not save a startup default."
  (interactive)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (voice-lock-mode (if voice-lock-mode -1 1)))
  (emacsvox-settings-workflows--say
   (emacsvox-settings-workflows--source-toggle-label 'voice-lock-mode "Voice Lock in source")))

(defun emacsvox-settings-workflows--global-voice-lock ()
  "Turn Voice Lock on or off across existing and new buffers.
This updates existing buffers and the policy for new buffers.  Modes may opt
out on startup.  It does not disable semantic presentation or explicit face
rules.  Save this global default separately; local overrides are not saved."
  (interactive)
  (global-voice-lock-mode (if global-voice-lock-mode -1 1))
  (emacsvox-settings-workflows--say
   (format "Global Voice Lock: %s" (if global-voice-lock-mode "on" "off"))))

(defun emacsvox-settings-workflows--header-line ()
  "Toggle the header line in the buffer where you opened settings.
Any existing header is hidden; enabling uses Emacsvox's buffer-name header,
not the previous custom header.  Other buffers and startup defaults stay
unchanged.  This action applies immediately and has no Save operation."
  (interactive)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (let ((emacsvox-speak-messages nil) (emacsvox-use-icons nil))
      (emacsvox-toggle-header-line)))
  (emacsvox-settings-workflows--say
   (emacsvox-settings-workflows--source-toggle-label 'header-line-format "Header line in source")))

(defun emacsvox-settings-workflows--save-voice-lock ()
  "Save only global Voice Lock through Customize.
Local Voice Lock, local silence and earcon switches are not saved here."
  (interactive)
  (customize-save-variable 'global-voice-lock-mode global-voice-lock-mode)
  (emacsvox-settings-workflows--say "Global Voice Lock default saved" 'save-object))

(defun emacsvox-settings-workflows--caps-lock ()
  "Toggle global keyboard Caps Lock announcements for this session.
Speak state changes while an X11 Emacs frame has focus, including WSLg when
its X display reports the keyboard indicator.  Requires xset.  Entering Emacs
or enabling announces Caps Lock on when active, and stays quiet when off.
Keyboard input while on adds the selected tone or spoken reminder.  The tone
overlays current speech; spoken reminders follow normal key feedback.
Modifier presses alone also remind when Python 3 and libX11 are available.
Their spoken reminder can interrupt older main speech.  Releases stay silent.
Native Wayland, Windows, macOS and terminal frames are unsupported.
Save the Caps Lock default separately to keep it across restarts."
  (interactive)
  (emacsvox-caps-lock-mode (if emacsvox-caps-lock-mode -1 1))
  (emacsvox-settings-workflows--say
   (format "Caps Lock announcements: %s" (if emacsvox-caps-lock-mode "on" "off"))))

(defun emacsvox-settings-workflows--save-caps-lock ()
  "Save only the global Caps Lock announcement preference through Customize.
This controls future Emacsvox sessions; it does not change keyboard Caps Lock
state or save Voice Lock, earcon or buffer-local settings."
  (interactive)
  (require 'emacsvox-caps-lock)
  (customize-save-variable 'emacsvox-caps-lock-mode emacsvox-caps-lock-mode)
  (emacsvox-settings-workflows--say "Caps Lock announcement default saved" 'save-object))

(defun emacsvox-settings-workflows--silence ()
  "Silence or restore the captured item's mapped voice in its source buffer.
This toggles the existing local personality/face suppression, which can affect
other text with that mapping in the same buffer.  It neither retunes a shared
voice nor silences every presentation.  A globally inaudible mapping cannot be
restored here.  Changes last for this buffer and are not saved."
  (interactive)
  (require 'voice-setup)
  (let (report cue)
    ;; Keep the existing target selection and local-map lifecycle, but combine
    ;; its message and cue into one interruptible menu announcement.
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq report (apply #'format format-string args))))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (setq cue icon))))
      (emacsvox-aural-menu--call-at-item #'voice-setup-toggle-silence-personality))
    (when report (emacsvox-settings-workflows--say report cue))))

(defun emacsvox-settings-workflows--icons ()
  "Toggle earcons only in the captured source buffer for this session.
This creates a local override.  Speech remains available when earcons are off.
Use Inherit to remove the override and follow the current global default."
  (interactive)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (emacsvox-toggle-icons))
  (emacsvox-settings-workflows--say
   (emacsvox-settings-workflows--source-toggle-label 'emacsvox-use-icons "Earcons in source")))

(defun emacsvox-settings-workflows--default-icons ()
  "Toggle the earcon default for buffers without a local override.
Existing local overrides, including the source's, remain unchanged.  This is
session state, not a Customize option; there is no startup save here.  Turning
it off also removes menu cues in buffers inheriting the default."
  (interactive)
  (set-default 'emacsvox-use-icons (not (default-value 'emacsvox-use-icons)))
  (emacsvox-settings-workflows--say
   (format "Earcon default: %s" (if (default-value 'emacsvox-use-icons) "on" "off"))))

(defun emacsvox-settings-workflows--inherit-icons ()
  "Remove the captured buffer's earcon override and follow the global default.
This affects the source buffer immediately and does not save startup settings."
  (interactive)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (kill-local-variable 'emacsvox-use-icons))
  (emacsvox-settings-workflows--say
   (concat (emacsvox-settings-workflows--source-toggle-label 'emacsvox-use-icons "Earcons in source")
           ", following default")))

(defun emacsvox-settings-workflows--preview-label-name ()
  "Describe the global voice comparison label policy."
  (require 'emacsvox-aural-preview)
  (pcase emacsvox-aural-preview-label-verbosity
    ('names "engine and voice names")
    ('brief "letters or numbers")
    (_ "no labels")))

(defun emacsvox-settings-workflows--preview-label-choice (value label)
  "Describe VALUE's LABEL and whether it is selected."
  (concat label (when (eq value emacsvox-aural-preview-label-verbosity) ", selected")))

(defun emacsvox-settings-workflows--preview-label-apply (value)
  "Apply comparison label VALUE and return to the invoking control."
  (customize-set-variable 'emacsvox-aural-preview-label-verbosity value)
  (transient--stack-pop)
  (transient--show)
  (emacsvox-settings-workflows--say
   (concat "Comparison labels: " (emacsvox-settings-workflows--preview-label-name))))

(defun emacsvox-settings-workflows--preview-names ()
  "Identify physical comparison samples by engine and voice name.
This global policy keeps each label in the same cancellable sequence as its
unchanged sample.  It applies immediately; Save defaults separately."
  (interactive) (emacsvox-settings-workflows--preview-label-apply 'names))
(defun emacsvox-settings-workflows--preview-brief ()
  "Identify physical comparison samples only by letter or sequence number.
The sample text stays unchanged.  This global policy applies immediately;
Save defaults separately."
  (interactive) (emacsvox-settings-workflows--preview-label-apply 'brief))
(defun emacsvox-settings-workflows--preview-unlabelled ()
  "Omit identifying labels from physical voice comparisons globally.
Samples keep their text and order, but no longer say which voice is playing.
This applies immediately; Save defaults separately."
  (interactive) (emacsvox-settings-workflows--preview-label-apply nil))

(transient-define-prefix emacsvox-settings-preview-labels ()
  "Choose physical voice comparison labels; navigation changes nothing.
Enter applies the selected policy and returns.  Cancel retains the old policy."
  ["Comparison labels (global)"
   ("n" (lambda () (emacsvox-settings-workflows--preview-label-choice 'names "Engine and voice names"))
    emacsvox-settings-workflows--preview-names :transient transient--do-replace)
   ("b" (lambda () (emacsvox-settings-workflows--preview-label-choice 'brief "Letters or numbers"))
    emacsvox-settings-workflows--preview-brief :transient transient--do-replace)
   ("o" (lambda () (emacsvox-settings-workflows--preview-label-choice nil "No labels"))
    emacsvox-settings-workflows--preview-unlabelled :transient transient--do-replace)]
  ["Finish"
   ("q" "Cancel" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (require 'emacsvox-aural-preview)
  (transient-setup 'emacsvox-settings-preview-labels nil nil :scope (emacsvox-aural-menu--context))
  (transient--show)
  (with-selected-window transient--window
    (transient--goto-button
     (emacsvox-transient--menu-suffix
      (pcase emacsvox-aural-preview-label-verbosity
        ('names 'emacsvox-settings-workflows--preview-names)
        ('brief 'emacsvox-settings-workflows--preview-brief)
        (_ 'emacsvox-settings-workflows--preview-unlabelled)))))
  (emacsvox-transient--speak-button))

(defun emacsvox-settings-workflows--pitch-label ()
  "Describe the current Omnivox contrast, including when opened from search."
  (require 'omnivox-voices)
  (format "Omnivox pitch contrast: %g" omnivox-average-pitch-contrast))

(defun emacsvox-settings-workflows--pitch-contrast (&optional delta)
  "Set global pitch contrast; Shift arrows change it by 0.1.
Zero neutralises average pitch, 0.5 is the gentle default, 1 restores the
historical curve, and values through 2 increase contrast.  This scales every
ACSS average-pitch level rather than retuning one named voice.  It affects
subsequent Omnivox speech and previews via live logical-voice registration;
other speech backends are unaffected.  Save the default separately."
  (interactive)
  (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
  (require 'omnivox-voices)
  (let ((value (if delta
                   (max 0.0 (min 2.0 (+ omnivox-average-pitch-contrast (* delta 0.1))))
                 (emacsvox-aural-menu--read-number
                  "Omnivox average-pitch contrast (0 to 2): " omnivox-average-pitch-contrast))))
    (unless (and (numberp value) (<= 0 value 2))
      (user-error "Pitch contrast must be from 0 to 2"))
    (customize-set-variable 'omnivox-average-pitch-contrast value)
    (emacsvox-settings-workflows--say (format "Pitch contrast: %g" omnivox-average-pitch-contrast))))

(defun emacsvox-settings-workflows--voice-presentation-save ()
  "Save global comparison labels and Omnivox pitch contrast through Customize.
This does not save a palette, named voice, physical choice, or engine order."
  (interactive)
  (dolist (option '(emacsvox-aural-preview-label-verbosity omnivox-average-pitch-contrast))
    (customize-save-variable option (symbol-value option)))
  (emacsvox-settings-workflows--say "Voice presentation defaults saved" 'save-object))

;;;###autoload
(transient-define-prefix emacsvox-settings-voice-presentation ()
  "Set comparison labels and overall Omnivox pitch contrast globally.
Changes apply now; Save defaults explicitly to keep them across restarts."
  :refresh-suffixes t
  ["Voice presentation (global)"
   ("l" (lambda () (concat "Comparison labels: " (emacsvox-settings-workflows--preview-label-name)))
    emacsvox-settings-preview-labels :transient transient--do-stack)
   ("p" (lambda () (emacsvox-settings-workflows--pitch-label))
    emacsvox-settings-workflows--pitch-contrast :transient t)]
  ["Save and finish"
   ("w" "Save voice presentation defaults" emacsvox-settings-workflows--voice-presentation-save :transient t)
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (require 'emacsvox-aural-preview)
  (require 'omnivox-voices)
  (transient-setup 'emacsvox-settings-voice-presentation nil nil :scope (emacsvox-aural-menu--context)))

;;;###autoload
(transient-define-prefix emacsvox-settings-switches ()
  "Control Voice Lock, Caps Lock announcements, earcons and local switches.
Global Voice Lock and Caps Lock announcements have separate Customize saves.
Other switches last for the session or buffer; Help explains each scope."
  :refresh-suffixes t
  ["Captured buffer"
   ("v" (lambda () (emacsvox-settings-workflows--source-toggle-label 'voice-lock-mode "Voice Lock"))
    emacsvox-settings-workflows--voice-lock :transient t)
   ("s" "Silence or restore mapped voice at captured item" emacsvox-settings-workflows--silence :transient t)
   ("e" (lambda () (emacsvox-settings-workflows--source-toggle-label 'emacsvox-use-icons "Earcons"))
    emacsvox-settings-workflows--icons :transient t)
   ("i" "Inherit earcon default" emacsvox-settings-workflows--inherit-icons :transient t)
   ("h" (lambda () (emacsvox-settings-workflows--source-toggle-label 'header-line-format "Header line"))
    emacsvox-settings-workflows--header-line :transient t)]
  ["Global policy"
   ("V" (lambda () (format "Voice Lock: %s" (if global-voice-lock-mode "on" "off")))
    emacsvox-settings-workflows--global-voice-lock :transient t)
   ("E" (lambda () (format "Earcon default: %s" (if (default-value 'emacsvox-use-icons) "on" "off")))
    emacsvox-settings-workflows--default-icons :transient t)
   ("k" (lambda () (format "Caps Lock announcements: %s" (if emacsvox-caps-lock-mode "on" "off")))
    emacsvox-settings-workflows--caps-lock :transient t)
   ("c" "Caps Lock reminder choice and tone" emacsvox-caps-lock-settings :transient transient--do-stack)]
  ["Save and finish"
   ("w" "Save global Voice Lock default" emacsvox-settings-workflows--save-voice-lock :transient t)
   ("K" "Save Caps Lock announcement default" emacsvox-settings-workflows--save-caps-lock :transient t)
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (require 'emacsvox-aural-compatibility-voice)
  (transient-setup 'emacsvox-settings-switches nil nil :scope (emacsvox-aural-menu--context)))

(define-minor-mode emacsvox-settings-workflows--dictionary-return-mode
  "Return from a linked dictionary editor without taking letters from fields."
  :lighter nil
  :keymap
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'emacsvox-settings-workflows--dictionary-return)
    (define-key map (kbd "q")
                '(menu-item "Return to pronunciation settings" emacsvox-settings-workflows--dictionary-return
                            :filter (lambda (command) (unless (widget-field-at (point)) command))))
    map))

(defun emacsvox-settings-workflows--dictionary-return ()
  "Return to pronunciation settings, retaining in-memory dictionary edits.
This neither saves dictionaries nor rolls back edits.  C-c C-c works inside
fields too; q remains literal text in editable fields."
  (interactive)
  (let ((editor (current-buffer))
        (return emacsvox-aural-ui--return-function))
    (unless (and return (funcall return))
      (user-error "The menu's source buffer is no longer available"))
    (with-current-buffer editor
      (emacsvox-settings-workflows--dictionary-return-mode -1)
      (setq emacsvox-aural-ui--return-function nil))))

(defun emacsvox-settings-workflows--dictionary-edit ()
  "Edit an existing Emacs pronunciation dictionary using its widget editor.
Choose a file, directory or mode dictionary.  Fields update the in-memory
collection; Save writes dictionaries to their own file, not Customize or the
Omnivox host.  Return with C-c C-c, or q outside fields, retaining edits.
Reopen to resume the buffer; Refresh applies entries to the captured source.
Opening alone neither enables source pronunciations nor writes a file."
  (interactive)
  (require 'wid-edit)
  (let* ((context (emacsvox-aural-menu--context))
         (source (emacsvox-aural-menu--source context))
         opened)
    (emacsvox-aural-menu--open-browser
     (lambda ()
       (when (zerop (hash-table-count emacsvox-pronounce-dictionaries))
         (user-error "No dictionaries to edit; define an entry or load a dictionary first"))
       (let* ((keys (mapcar #'symbol-name (hash-table-keys emacsvox-pronounce-dictionaries)))
              (key (completing-read "Edit Emacs dictionary: " keys nil t))
              (existing (get-buffer (format "*Dict: %s" key))))
         (if existing
             (pop-to-buffer existing)
           ;; The legacy opener enables source pronunciations as a side effect.
           ;; Inspection through settings must preserve the captured buffer.
           (let ((emacsvox-pronounce-table emacsvox-pronounce-table))
             (emacsvox-pronounce-edit-pronunciations key)))
         (setq opened (current-buffer))
         (emacsvox-aural-ui-register-interface source)
         (setq-local emacsvox-aural-ui-source-position (plist-get context :position)
                     emacsvox-aural-ui-source-guard (plist-get context :guard))
         (emacsvox-settings-workflows--dictionary-return-mode 1)
         opened))
     'emacsvox-settings-workflows--dictionary-edit)
    (with-current-buffer opened
      (emacsvox-settings-workflows--say
       "Emacs dictionary editor. Tab moves fields. Save writes dictionaries. Control C Control C returns; q returns outside fields."
       'open-object))))

(defun emacsvox-settings-workflows--dictionary-define ()
  "Define a pronunciation at the captured source, choosing its scope.
Buffer entries are temporary.  File, directory and mode entries update the
in-memory dictionaries and need a separate Save to the Emacs dictionary file.
The existing prompt can load saved dictionaries first; no speech restart is
needed.  The captured item must still be valid."
  (interactive)
  (emacsvox-aural-menu--call-at-item #'emacsvox-pronounce-define-pronunciation)
  (emacsvox-settings-workflows--say
   "Pronunciation defined. Save file, directory, or mode dictionaries separately."))

(defun emacsvox-settings-workflows--dictionary-load ()
  "Load an Emacs dictionary file into the in-memory collection.
This reads the existing Lisp dictionary format, separate from host punctuation.
Refresh the captured buffer afterward to use the loaded entries.  Finish and
close existing widget editors first: their retained fields are not reloaded.
Loading neither writes dictionaries nor restarts speech."
  (interactive)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (unless (eq t (call-interactively #'emacsvox-pronounce-load-dictionaries))
      (user-error "Dictionary load did not complete; check the file and reported error")))
  (emacsvox-settings-workflows--say "Emacs dictionaries loaded. Refresh the source to use them."))

(defun emacsvox-settings-workflows--dictionary-refresh ()
  "Rebuild and enable the captured buffer's pronunciation table.
This uses its file, directory and mode dictionaries, replacing temporary
buffer-only entries.  It neither saves dictionaries nor restarts speech."
  (interactive)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (emacsvox-pronounce-refresh-pronunciations))
  (emacsvox-settings-workflows--say "Source pronunciations refreshed from dictionaries"))

(defun emacsvox-settings-workflows--dictionary-toggle ()
  "Toggle pronunciation substitution in the captured buffer.
Turning on composes the table from applicable dictionaries; turning off clears
it, including temporary buffer-only entries.  An empty table has no effect.
This switch is temporary and is not saved with dictionaries."
  (interactive)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (emacsvox-pronounce-toggle-dictionaries))
  (emacsvox-settings-workflows--say (emacsvox-settings-workflows--dictionary-label)))

(defun emacsvox-settings-workflows--dictionary-label ()
  "Describe pronunciation substitution in the captured source."
  (format "Source pronunciations: %s"
          (if (buffer-local-value 'emacsvox-pronounce-table
               (emacsvox-aural-menu--source (emacsvox-aural-menu--context)))
              "on" "off")))

(defun emacsvox-settings-workflows--dictionary-save ()
  "Save file, directory and mode dictionaries to an Emacs dictionary file.
Choose a file.  The prompt offers the configured name in the Emacsvox
user directory.  The file excludes buffer-only entries.  Saving is
independent of Customize and host punctuation settings.  You can keep
speech running."
  (interactive)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (call-interactively #'emacsvox-pronounce-save-dictionaries))
  (emacsvox-settings-workflows--say "Emacs pronunciation dictionaries saved" 'save-object))

;;;###autoload
(transient-define-prefix emacsvox-settings-dictionaries ()
  "Manage Emacs pronunciation dictionaries for words and phrases.
These dictionaries have their own Save file, separate from Customize and
Omnivox punctuation.  Opening the menu changes nothing."
  :refresh-suffixes t
  ["Define and edit"
   ("d" "Define pronunciation with explicit scope" emacsvox-settings-workflows--dictionary-define :transient t)
   ("e" "Edit existing dictionary (widget fields)" emacsvox-settings-workflows--dictionary-edit :transient transient--do-suspend)]
  ["Captured buffer"
   ("t" (lambda () (emacsvox-settings-workflows--dictionary-label))
    emacsvox-settings-workflows--dictionary-toggle :transient t)
   ("r" "Refresh from dictionaries (replaces buffer-only entries)" emacsvox-settings-workflows--dictionary-refresh :transient t)]
  ["Dictionary files"
   ("l" "Load dictionaries from file" emacsvox-settings-workflows--dictionary-load :transient t)
   ("w" "Save dictionaries to file" emacsvox-settings-workflows--dictionary-save :transient t)]
  ["Finish"
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-dictionaries nil nil :scope (emacsvox-aural-menu--context)))

;;;###autoload
(transient-define-prefix emacsvox-settings-presentation ()
  "Manage presentation features and explicitly scoped rule drafts."
  :refresh-suffixes t
  ["Presentation (global)"
   ("f" "Presentation Options: activate, copy, edit" emacsvox-settings-workflows--features :transient transient--do-suspend)
   ("v" (lambda () (emacsvox-settings-workflows--face-label)) emacsvox-settings-workflows--face :transient t)
   ("w" "Save visual-face default" emacsvox-settings-workflows--save-face :transient t)]
  ["Feedback rules: save inside each editor"
   ("o" "Combined feedback rules" emacsvox-settings-workflows--overrides :transient transient--do-suspend)
   ("p" "Personal rules (persistent)" emacsvox-settings-workflows--personal :transient transient--do-suspend)
   ("s" "Session rules (temporary)" emacsvox-settings-workflows--session :transient transient--do-suspend)
   ("b" "Captured buffer rules (temporary)" emacsvox-settings-workflows--buffer :transient transient--do-suspend)]
  ["Presentation switches"
   ("l" "Voice Lock, local silence, and earcons" emacsvox-settings-switches :transient transient--do-stack)]
  ["Learn about feedback"
   ("h" "Semantic vocabulary reference" emacsvox-settings-workflows--semantics :transient transient--do-suspend)
   ("t" (lambda () (emacsvox-settings-workflows--training-label)) emacsvox-settings-workflows--training :transient t)
   ("V" "Training explanation voice (separate Save)" emacsvox-settings-workflows--training-voice :transient transient--do-suspend)]
  ["Finish"
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-presentation nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-workflows--profiles ()
  "Manage saved presentation profiles using their existing activation rules."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-profiles
   #'emacsvox-aural-list-profiles 'emacsvox-settings-workflows--profiles))
(defun emacsvox-settings-workflows--palettes ()
  "Manage palette inheritance, reset, import, portable export, and full backup."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-voice-palettes
   #'emacsvox-aural-list-voice-palettes 'emacsvox-settings-workflows--palettes))
(defun emacsvox-settings-workflows--drafts ()
  "Resume an unfinished draft directly in its owning editor.
Choose among retained drafts when more than one exists.  Opening writes nothing;
the editor keeps its existing save, discard, and finish choices."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-home
   #'emacsvox-aural-home-drafts 'emacsvox-settings-workflows--drafts))

;;;###autoload
(transient-define-prefix emacsvox-settings-setups ()
  "Open saved setups or resume unfinished edits; each editor has its own Save."
  ["Saved setups: activation and startup are separate"
   ("p" "Presentation profiles: inspect, create, activate" emacsvox-settings-workflows--profiles :transient transient--do-suspend)
   ("v" "Palettes: inheritance, reset, import and export" emacsvox-settings-workflows--palettes :transient transient--do-suspend)]
  ["Unfinished work"
   ("c" "Changed settings, saved defaults and drafts" emacsvox-settings-changes :transient transient--do-suspend)
   ("d" "Resume retained drafts" emacsvox-settings-workflows--drafts :transient transient--do-suspend)]
  ["Finish"
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-setups nil nil :scope (emacsvox-aural-menu--context)))


(defun emacsvox-settings-workflows--doctor ()
  "Inspect installation findings without changing settings or starting speech.
Doctor's r runs the selected repair explicitly; q returns to this menu."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-doctor
   #'emacsvox-aural-doctor 'emacsvox-settings-workflows--doctor))

(defun emacsvox-settings-workflows--spatial ()
  "Explain available spatial backends and current output policy.
This report changes no routing or saved settings; q returns to this menu."
  (interactive)
  (emacsvox-settings-workflows--open 'emacsvox-aural-explanation
   (lambda ()
     (interactive)
     (pop-to-buffer (emacsvox-aural-describe-spatial-capabilities)))
   'emacsvox-settings-workflows--spatial))

(defun emacsvox-settings-workflows--speech-status ()
  "Compare this buffer's policy with each running speech worker.
See recent voices, fallback, dictionary matches and output without reading
the speech logs.  Older workers show fewer details.  Press q to return."
  (interactive)
  (emacsvox-settings-workflows--open
   'emacsvox-speech-status #'emacsvox-speech-status
   'emacsvox-settings-workflows--speech-status))

(defun emacsvox-settings-workflows--diagnostic-buffer (name suffix)
  "Show existing speech diagnostics for NAME, returning to SUFFIX."
  (let (buffer map)
    (emacsvox-aural-menu--open-browser
     (lambda ()
       (tts-show-diagnostics name)
       (setq buffer (window-buffer (selected-window)))
       (with-current-buffer buffer
         (setq map (current-local-map))
         (use-local-map (copy-keymap (or map (make-sparse-keymap)))))
       buffer)
     suffix)
    (with-current-buffer buffer
      (let ((return emacsvox-aural-ui--return-function))
        (local-set-key
         (kbd "q")
         (lambda ()
           (interactive)
           (setq emacsvox-aural-ui--return-function nil)
           (use-local-map map)
           (quit-window)
           (funcall return)))))))

(defun emacsvox-settings-workflows--main-diagnostics ()
  "Read retained local main speech-server output, without starting a server.
If no diagnostics exist, report that fact.  q returns to this menu."
  (interactive)
  (emacsvox-settings-workflows--diagnostic-buffer
   "Speaker" 'emacsvox-settings-workflows--main-diagnostics))

(defun emacsvox-settings-workflows--notification-diagnostics ()
  "Read retained local notification-server output, without starting a server.
Remote speech may have no local diagnostics.  q returns to this menu."
  (interactive)
  (emacsvox-settings-workflows--diagnostic-buffer
   "Notify" 'emacsvox-settings-workflows--notification-diagnostics))

(defun emacsvox-settings-workflows--logging-label ()
  "Describe the current session's diagnostic logging."
  (format "Log spoken text: %s"
          (if emacsvox-aural-diagnostic-log-file "on" "off")))

(defun emacsvox-settings-workflows--logging ()
  "Log speech text for this session.  Emacsvox masks words marked as secret.
Unmarked words can include private information.  Use the last log path
or ~/.emacsvox-aural-diagnostics.log.  Advanced options control the file
and retention.  This command leaves the startup default unchanged."
  (interactive)
  (let ((emacsvox-speak-messages nil))
    (emacsvox-aural-toggle-diagnostic-logging))
  (emacsvox-transient--submit-text
   (emacsvox-settings-workflows--logging-label)
   (emacsvox-transient--menu-facts 'diagnostics 'command-menu-value-changed)
   'state-change 'select-object))

(defun emacsvox-settings-workflows--reading-value (option)
  "Return reading OPTION in the selected buffer or global-default scope."
  (let* ((context (emacsvox-aural-menu--context))
         (source (emacsvox-aural-menu--source context)))
    (if (cdr (plist-get context :settings)) (default-value option)
      (buffer-local-value option source))))

(defun emacsvox-settings-workflows--reading-set (option value)
  "Set reading OPTION to VALUE in the captured scope for this session."
  (let* ((context (emacsvox-aural-menu--context))
         (source (emacsvox-aural-menu--source context)))
    (when (cdr (plist-get context :settings)) (set-default option value))
    (with-current-buffer source (set (make-local-variable option) value))))

(defun emacsvox-settings-workflows--quiet-label ()
  "Describe quiet speech in the selected scope."
  (format "Quiet speech: %s"
          (if (emacsvox-settings-workflows--reading-value 'tts-quiet) "on" "off")))

(defun emacsvox-settings-workflows--quiet ()
  "Toggle quiet speech in the selected scope for this session.
Quiet suppresses subsequent source speech; it does not stop current playback.
Explicit menu feedback remains spoken. r restores speech in the source and
global default. Global scope changes both the default and captured source,
preserving other buffers' explicit overrides. There is no startup Save."
  (interactive)
  (emacsvox-settings-workflows--reading-set
   'tts-quiet (not (emacsvox-settings-workflows--reading-value 'tts-quiet)))
  (emacsvox-settings-workflows--say
   (concat (emacsvox-settings-workflows--quiet-label) ". r restores speech")))

(defun emacsvox-settings-workflows--restore-reading-speech ()
  "Restore source speech and the global default, regardless of selected scope.
Remove the captured source's quiet override. Other buffers with explicit quiet
overrides remain quiet. This neither restarts speech nor saves startup settings."
  (interactive)
  (let ((source (emacsvox-aural-menu--source (emacsvox-aural-menu--context))))
    (set-default 'tts-quiet nil)
    (with-current-buffer source (kill-local-variable 'tts-quiet)))
  (emacsvox-settings-workflows--say "Speech restored in source and global default"))

(defun emacsvox-settings-workflows--nonprinting-label ()
  "Describe nonprinting naming and any overriding octal-stripping policy."
  (concat "Name nonprinting characters: "
          (if (emacsvox-settings-workflows--reading-value 'tts-speak-nonprinting-chars)
              (if (emacsvox-settings-workflows--reading-value 'tts-strip-octals)
                  "on, suppressed by octal stripping" "on")
            "off")))

(defun emacsvox-settings-workflows--nonprinting ()
  "Toggle naming selected control characters and legacy bytes 127 through 255.
Octal stripping takes precedence and suppresses this naming step entirely.
Source text stays unchanged. Global scope changes the default and captured
source; other explicit buffer overrides remain. This is session state only."
  (interactive)
  (emacsvox-settings-workflows--reading-set
   'tts-speak-nonprinting-chars
   (not (emacsvox-settings-workflows--reading-value 'tts-speak-nonprinting-chars)))
  (emacsvox-settings-workflows--say (emacsvox-settings-workflows--nonprinting-label)))

(defun emacsvox-settings-workflows--octals-label ()
  "Describe removal of legacy bytes 127 through 255 from speech."
  (format "Strip octals (legacy bytes): %s"
          (if (emacsvox-settings-workflows--reading-value 'tts-strip-octals) "on" "off")))

(defun emacsvox-settings-workflows--octals ()
  "Toggle removing legacy bytes 127 through 255 from spoken text.
This affects DEL and raw eight-bit bytes, not decoded Unicode accents. It also
suppresses nonprinting naming, even for controls outside the stripped range.
Source text stays unchanged. Global scope changes the default and captured
source; other explicit overrides remain. This is session state only."
  (interactive)
  (emacsvox-settings-workflows--reading-set
   'tts-strip-octals (not (emacsvox-settings-workflows--reading-value 'tts-strip-octals)))
  (emacsvox-settings-workflows--say
   (concat (emacsvox-settings-workflows--octals-label) ". "
           (emacsvox-settings-workflows--nonprinting-label))))

(defun emacsvox-settings-workflows--character-scale-label ()
  "Describe the selected multiplier for isolated-letter speech rate."
  (format "Character rate: %g times"
          (emacsvox-settings-workflows--reading-value 'tts-character-scale)))

(defun emacsvox-settings-workflows--character-scale (&optional delta)
  "Set isolated-letter rate scaling from 0.1 to 4; Shift arrows adjust by 0.1.
One uses the ordinary rate; smaller values slow letters and larger values
speed them up. Omnivox supports this; some legacy backends ignore it.
Phonetic names and spoken punctuation names use ordinary speech instead.
Global scope changes the default and captured source. Local scope changes
only the source. This is session state, with no startup Save."
  (interactive)
  (let* ((context (emacsvox-aural-menu--context))
         (source (emacsvox-aural-menu--source context))
         (global (cdr (plist-get context :settings))))
    (unless (process-live-p tts-speaker-process)
      (user-error "Start speech before changing character rate"))
    (let* ((current (emacsvox-settings-workflows--reading-value 'tts-character-scale))
           (value (if delta (max 0.1 (min 4.0 (+ current (* delta 0.1))))
                    (emacsvox-aural-menu--read-number "Character rate multiplier (0.1 to 4): " current))))
      (unless (and (numberp value) (<= 0.1 value 4.0))
        (user-error "Character rate must be from 0.1 to 4"))
      (with-current-buffer source (tts-set-character-scale value global))
      (emacsvox-settings-workflows--say
       (emacsvox-settings-workflows--character-scale-label)))))

(defun emacsvox-settings-workflows--reading-inherit ()
  "Follow global defaults for all four reading controls in the source buffer.
Remove its character-rate, quiet, nonprinting-naming and octal-stripping
overrides. The current defaults apply immediately; letter rate is sent with
the next letter. Menu feedback remains spoken if the default is quiet."
  (interactive)
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (dolist (option '(tts-character-scale tts-quiet tts-speak-nonprinting-chars tts-strip-octals))
      (kill-local-variable option)))
  (emacsvox-settings-workflows--say "Source reading controls now follow global defaults"))

(defun emacsvox-settings-workflows--reading-preview ()
  "Speak a sample letter a at the displayed character-rate multiplier.
This explicit preview speaks even while quiet is enabled. It uses the source
buffer's ordinary rate and voice, without changing its reading settings."
  (interactive)
  (let ((value (emacsvox-settings-workflows--reading-value 'tts-character-scale)))
    (unless (process-live-p tts-speaker-process) (user-error "Start speech before previewing"))
    (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
      (let ((tts-quiet nil) (tts-character-scale value)) (tts-letter "a")))))

;;;###autoload
(transient-define-prefix emacsvox-settings-reading-controls ()
  "Adjust session reading controls for the captured buffer or global defaults.
Menu feedback remains spoken while quiet is enabled. r restores source speech
and the global default. These controls do not save startup settings."
  :refresh-suffixes t
  ["Reading controls (session)"
   ("c" (lambda () (emacsvox-settings-workflows--character-scale-label)) emacsvox-settings-workflows--character-scale :transient t)
   ("Q" (lambda () (emacsvox-settings-workflows--quiet-label)) emacsvox-settings-workflows--quiet :transient t)
   ("n" (lambda () (emacsvox-settings-workflows--nonprinting-label)) emacsvox-settings-workflows--nonprinting :transient t)
   ("o" (lambda () (emacsvox-settings-workflows--octals-label)) emacsvox-settings-workflows--octals :transient t)
   ("g" (lambda () (concat "Scope: " (emacsvox-aural-menu--scope-label))) emacsvox-aural-menu--toggle-scope :transient t)]
  ["Preview and restore"
   ("p" "Preview letter a (even while quiet)" emacsvox-settings-workflows--reading-preview :transient t)
   ("r" "Restore speech in source and global default" emacsvox-settings-workflows--restore-reading-speech :transient t)
   ("i" "Follow defaults for all four source reading controls" emacsvox-settings-workflows--reading-inherit :if emacsvox-aural-menu--local-scope-p :transient t)]
  ["Reading workflows"
   ("w" "Line reading and wrapping" emacsvox-reading-settings :transient transient--do-stack)
   ("a" "Repeat cleanup (global session)" emacsvox-settings-reading-repeats :transient transient--do-stack)
   ("f" "Column filtering (source; remembered ranges)" emacsvox-settings-reading-columns :transient transient--do-stack)
   ("s" "Speech chunking (source session)" emacsvox-settings-reading-chunks :transient transient--do-stack)]
  ["Finish"
   ("q" "Back (keep session changes)" transient-quit-one)
   ("C-q" "Close all menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-reading-controls nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-workflows--reading-source ()
  "Return the live captured source for a reading workflow."
  (emacsvox-aural-menu--source (emacsvox-aural-menu--context)))

(defun emacsvox-settings-workflows--reading-snapshot (options)
  "Capture local bindings of OPTIONS in the reading source."
  (with-current-buffer (emacsvox-settings-workflows--reading-source)
    (mapcar (lambda (option)
              (list option (local-variable-p option) (copy-tree (symbol-value option))))
            options)))

(defun emacsvox-settings-workflows--reading-restore (snapshot)
  "Restore source bindings from SNAPSHOT, including inheritance."
  (with-current-buffer (emacsvox-settings-workflows--reading-source)
    (dolist (entry snapshot)
      (if (nth 1 entry) (set (make-local-variable (car entry)) (copy-tree (nth 2 entry)))
        (kill-local-variable (car entry))))))

(defun emacsvox-settings-workflows--reading-line-preview ()
  "Read the captured line with its current reading settings, even while quiet.
Use the source's punctuation, repeat patterns, column filter and chunking.
This does not edit text, move source point or remember new settings."
  (interactive)
  (unless (process-live-p tts-speaker-process) (user-error "Start speech before previewing"))
  (emacsvox-aural-menu--call-at-item
   (lambda ()
     (interactive)
     (let ((tts-quiet nil))
       (tts-stop)
       (emacsvox-speak-line)))))

(defun emacsvox-settings-workflows--repeat-label ()
  "Describe the global session pattern list."
  (format "Browse and preview patterns: %d active"
          (length (default-value 'tts-cleanup-repeats))))

(defun emacsvox-settings-workflows--pattern-label (pattern index)
  "Describe PATTERN, using INDEX to distinguish concealed choices.
Keep each spoken character name under the same marks as its character."
  (let ((label (emacsvox--quoted-choice pattern)))
    (if (emacsvox-aural--private-printed-value-p pattern t t)
        (format "%d. %s" index label)
      (let ((text (emacsvox--plain-yank-choice pattern)))
        (concat label ": "
                (string-join
                 (cl-loop for char across text for pos from 0
                          for name = (or (get-char-code-property char 'name)
                                         (format "character %d" char))
                          collect (apply #'propertize (downcase name) (text-properties-at pos text)))
                 ", "))))))

(defun emacsvox-settings-workflows--repeat-choice ()
  "Choose a literal pattern by its text or spoken character names."
  ;; Keep original strings out of the completion data, including the values
  ;; attached to each label.  Use the list captured when the picker opened.
  (let* ((patterns (default-value 'tts-cleanup-repeats))
         (choices (cl-loop for pattern in patterns for index from 0
                           collect (cons (emacsvox-settings-workflows--pattern-label
                                          pattern (1+ index))
                                         index))))
    (unless choices (user-error "No active repeat patterns; add one first"))
    (let ((label (emacsvox-transient--read
                  #'emacsvox-aural-ui--read-choice "Pattern (Tab lists choices): " choices)))
      (nth (cdr (assoc label choices)) patterns))))

(defun emacsvox-settings-workflows--repeat-browse ()
  "Browse active patterns without editing; select one to hear four repetitions.
With punctuation All, runs of three or more become a count and pattern.
Other punctuation modes remove the run. Preview uses the source punctuation
mode, speaks even while quiet, and leaves the global pattern list unchanged."
  (interactive)
  (unless (process-live-p tts-speaker-process) (user-error "Start speech before previewing"))
  (let ((pattern (emacsvox-settings-workflows--repeat-choice)))
    (with-current-buffer (emacsvox-settings-workflows--reading-source)
      (let ((tts-quiet nil))
        (tts-stop)
        (tts-speak (concat "Before " (apply #'concat (make-list 4 pattern)) " after"))))))

(defun emacsvox-settings-workflows--repeat-add ()
  "Add a literal repeating pattern to the global session list.
Runs of three or more are counted with punctuation All, removed otherwise.
Spaces are literal; empty patterns and line breaks are rejected. Changes
affect subsequent speech in all buffers and have no startup Save here."
  (interactive)
  (emacsvox-settings-workflows--reading-source)
  (let ((pattern (emacsvox-transient--read #'read-string "Literal repeat pattern: ")))
    (when (or (string-empty-p pattern) (string-match-p "[\n\r]" pattern))
      (user-error "Enter a nonempty pattern without line breaks"))
    (set-default 'tts-cleanup-repeats
                 (cons pattern (delete pattern (copy-sequence (default-value 'tts-cleanup-repeats)))))
    (emacsvox-settings-workflows--say "Pattern active globally for this session")))

(defun emacsvox-settings-workflows--repeat-remove ()
  "Choose and remove one pattern from the global session list.
Tab lists patterns with spoken character names. Cancellation changes nothing.
Restore opening list reverses this menu visit's changes."
  (interactive)
  (emacsvox-settings-workflows--reading-source)
  (let ((pattern (emacsvox-settings-workflows--repeat-choice)))
    (set-default 'tts-cleanup-repeats
                 (delete pattern (copy-sequence (default-value 'tts-cleanup-repeats))))
    (emacsvox-settings-workflows--say "Pattern removed from global session cleanup")))

(defun emacsvox-settings-workflows--repeat-disable ()
  "Disable repeat cleanup globally for this session by clearing its pattern list.
Restore opening list recovers the patterns present when this menu opened.
This does not change punctuation settings or edit source text."
  (interactive)
  (emacsvox-settings-workflows--reading-source)
  (set-default 'tts-cleanup-repeats nil)
  (emacsvox-settings-workflows--say "Repeat cleanup disabled globally for this session"))

(defun emacsvox-settings-workflows--repeat-restore ()
  "Restore the global pattern list captured on entry to this menu.
This reverses all list changes since entry, including disabling cleanup.
Leaving and reopening captures a new opening list. No startup file is written."
  (interactive)
  (let ((context (emacsvox-aural-menu--context)))
    (emacsvox-aural-menu--source context)
    (set-default 'tts-cleanup-repeats (copy-sequence (plist-get context :repeat-opening))))
  (emacsvox-settings-workflows--say "Opening repeat list restored globally"))

;;;###autoload
(transient-define-prefix emacsvox-settings-reading-repeats ()
  "Manage repeat cleanup globally for this session; no startup Save.
Browsing leaves settings unchanged. Restore opening list reverses edits."
  :refresh-suffixes t
  ["Repeat cleanup (global session)"
   ("b" (lambda () (emacsvox-settings-workflows--repeat-label)) emacsvox-settings-workflows--repeat-browse :transient t)
   ("a" "Add literal pattern" emacsvox-settings-workflows--repeat-add :transient t)
   ("d" "Remove chosen pattern" emacsvox-settings-workflows--repeat-remove :transient t)
   ("x" "Disable all repeat cleanup" emacsvox-settings-workflows--repeat-disable :transient t)]
  ["Preview and recovery"
   ("p" "Preview captured line" emacsvox-settings-workflows--reading-line-preview :transient t)
   ("u" "Restore opening list" emacsvox-settings-workflows--repeat-restore :transient t)]
  ["Finish" ("q" "Back (keep session changes)" transient-quit-one)
   ("C-q" "Close all menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-reading-repeats nil nil
                   :scope (plist-put (copy-sequence (emacsvox-aural-menu--context))
                                     :repeat-opening (copy-sequence (default-value 'tts-cleanup-repeats)))))

(defun emacsvox-settings-workflows--column-key ()
  "Return the source's existing file or mode filter-store key."
  (with-current-buffer (emacsvox-settings-workflows--reading-source)
    (or (buffer-file-name) (symbol-name major-mode))))

(defun emacsvox-settings-workflows--column-state ()
  "Return the column visit state, rejecting a changed file or mode identity."
  (let ((state (plist-get (emacsvox-aural-menu--context) :column-visit)))
    (unless (equal (plist-get state :key) (emacsvox-settings-workflows--column-key))
      (user-error "Source file or mode changed; reopen Column filtering"))
    state))

(defun emacsvox-settings-workflows--column-format (ranges)
  "Show zero-based, end-exclusive RANGES as inclusive character positions."
  (if (null ranges) "none"
    (mapconcat (lambda (range) (format "%d-%d" (1+ (car range)) (cadr range))) ranges ", ")))

(defun emacsvox-settings-workflows--column-parse (text)
  "Parse inclusive one-based ranges in TEXT without evaluating Lisp."
  (unless (string-empty-p (string-trim text))
    (mapcar
     (lambda (part)
       (unless (string-match "\\`[ \t]*\\([0-9]+\\)\\(?:[ \t]*-[ \t]*\\([0-9]+\\)\\)?[ \t]*\\'" part)
         (user-error "Use ranges such as 1-10, 21-25, or a single position"))
       (let* ((start (string-to-number (match-string 1 part)))
              (end (if (match-string 2 part) (string-to-number (match-string 2 part)) start)))
         (unless (<= 1 start end most-positive-fixnum)
           (user-error "Positions must be positive integers, with start no greater than end"))
         (list (1- start) end)))
     (split-string text "," nil))))

(defun emacsvox-settings-workflows--column-label ()
  "Describe active character ranges in the source buffer."
  (format "Ranges: %s"
          (emacsvox-settings-workflows--column-format
           (buffer-local-value 'emacsvox-speak-line-column-filter
                               (emacsvox-settings-workflows--reading-source)))))

(defun emacsvox-settings-workflows--column-direction-label ()
  "Describe whether selected ranges are skipped or spoken."
  (if (buffer-local-value 'emacsvox-speak-line-invert-filter
                          (emacsvox-settings-workflows--reading-source))
      "Direction: speak only selected ranges" "Direction: skip selected ranges"))

(defun emacsvox-settings-workflows--column-edit ()
  "Set source ranges using inclusive character positions, such as 1-10, 21-25.
Tabs count as one character, not their displayed width. A range extending
past a short line is ignored entirely. Empty input disables and remembers
no ranges. Ranges are remembered by file, or mode for non-file buffers, and
saved on normal Emacs exit. They are offered for explicit restoration later;
they do not automatically activate on file entry. Direction is session-only.
This affects whole-line speech, not partial-line commands or table reading."
  (interactive)
  (let* ((state (emacsvox-settings-workflows--column-state))
         (source (emacsvox-settings-workflows--reading-source))
         (current (buffer-local-value 'emacsvox-speak-line-column-filter source))
         (ranges (emacsvox-settings-workflows--column-parse
                  (emacsvox-transient--read #'read-string "Character ranges (empty disables): "
                                            (if current (emacsvox-settings-workflows--column-format current) "")))))
    (emacsvox-settings-workflows--column-state)
    (emacsvox-speak-load-filter-settings)
    (unless (plist-get state :store-captured)
      (setf (plist-get state :stored)
            (copy-tree (gethash (intern (plist-get state :key)) emacsvox-speak-filter-table 'absent))
            (plist-get state :store-captured) t))
    (with-current-buffer source (emacsvox-speak-line-set-column-filter ranges))
    (emacsvox-settings-workflows--say
     (concat (emacsvox-settings-workflows--column-label) ". Remembered; saved on Emacs exit"))))

(defun emacsvox-settings-workflows--column-direction ()
  "Switch between skipping the ranges and speaking only those ranges.
This affects the captured buffer for this session; direction is not saved
with remembered ranges. With no active ranges, whole-line speech is unchanged."
  (interactive)
  (emacsvox-settings-workflows--column-state)
  (with-current-buffer (emacsvox-settings-workflows--reading-source)
    (setq-local emacsvox-speak-line-invert-filter (not emacsvox-speak-line-invert-filter)))
  (emacsvox-settings-workflows--say (emacsvox-settings-workflows--column-direction-label)))

(defun emacsvox-settings-workflows--column-disable ()
  "Speak complete lines in the captured buffer, retaining remembered ranges.
This disables its active filter for this session. Restore remembered ranges
enables the stored selection again, using the current direction."
  (interactive)
  (emacsvox-settings-workflows--column-state)
  (with-current-buffer (emacsvox-settings-workflows--reading-source)
    (setq-local emacsvox-speak-line-column-filter nil))
  (emacsvox-settings-workflows--say "Column filtering disabled here; remembered ranges retained"))

(defun emacsvox-settings-workflows--column-recall ()
  "Activate remembered ranges for the captured file or non-file buffer mode.
Read the existing filter store without changing it. Direction is unchanged;
no remembered entry is an error, not an invented default range."
  (interactive)
  (let ((state (emacsvox-settings-workflows--column-state)))
    (emacsvox-speak-load-filter-settings)
    (let ((ranges (gethash (intern (plist-get state :key)) emacsvox-speak-filter-table 'absent)))
      (when (eq ranges 'absent) (user-error "No remembered ranges for this file or mode"))
      (unless (emacsvox-speak--valid-column-filter-p ranges)
        (user-error "Remembered ranges are invalid; enter new ranges"))
      (with-current-buffer (emacsvox-settings-workflows--reading-source)
        (setq-local emacsvox-speak-line-column-filter (copy-tree ranges)))))
  (emacsvox-settings-workflows--say (emacsvox-settings-workflows--column-label)))

(defun emacsvox-settings-workflows--column-restore ()
  "Undo this visit's range and direction changes in the source.
Restore its opening local bindings and the remembered entry from before the
first edit. Other files and modes retain their entries. The restored store
will be written on normal Emacs exit. Reopening begins a new undo boundary."
  (interactive)
  (let ((state (emacsvox-settings-workflows--column-state)))
    (when (plist-get state :store-captured)
      (let ((key (intern (plist-get state :key))) (stored (plist-get state :stored)))
        (if (eq stored 'absent) (remhash key emacsvox-speak-filter-table)
          (puthash key (copy-tree stored) emacsvox-speak-filter-table))))
    (emacsvox-settings-workflows--reading-restore (plist-get state :opening)))
  (emacsvox-settings-workflows--say "Opening column settings and remembered entry restored"))

;;;###autoload
(transient-define-prefix emacsvox-settings-reading-columns ()
  "Filter whole-line speech in the captured source, regardless of parent scope.
Emacs remembers edited ranges by file or mode and saves them on exit.
Direction lasts for this session.  Opening the menu, previewing and
navigating leave the stored ranges unchanged."
  :refresh-suffixes t
  ["Column filtering (source buffer)"
   ("e" (lambda () (emacsvox-settings-workflows--column-label)) emacsvox-settings-workflows--column-edit :transient t)
   ("v" (lambda () (emacsvox-settings-workflows--column-direction-label)) emacsvox-settings-workflows--column-direction :transient t)
   ("p" "Preview captured line" emacsvox-settings-workflows--reading-line-preview :transient t)]
  ["Recovery"
   ("x" "Disable here; keep remembered ranges" emacsvox-settings-workflows--column-disable :transient t)
   ("r" "Restore remembered ranges" emacsvox-settings-workflows--column-recall :transient t)
   ("u" "Undo this visit, including remembered edits" emacsvox-settings-workflows--column-restore :transient t)]
  ["Finish" ("q" "Back (keep changes; ranges saved on exit)" transient-quit-one)
   ("C-q" "Close all menus" transient-quit-all)]
  (interactive)
  (let ((context (copy-sequence (emacsvox-aural-menu--context))))
    (transient-setup
     'emacsvox-settings-reading-columns nil nil
     :scope (plist-put context :column-visit
                       (list :key (emacsvox-settings-workflows--column-key)
                             :opening (emacsvox-settings-workflows--reading-snapshot
                                       '(emacsvox-speak-line-column-filter emacsvox-speak-line-invert-filter))
                             :store-captured nil :stored nil)))))

(defun emacsvox-settings-workflows--chunk-label ()
  "Describe the source's syntax-class separators without changing them."
  (concat "Separator syntax: "
          (emacsvox--quoted-choice
           (buffer-local-value 'tts-chunk-separator-syntax (emacsvox-settings-workflows--reading-source)))))

(defun emacsvox-settings-workflows--chunk-whitespace-p ()
  "Return non-nil when source chunking includes whitespace."
  (string-match-p "[- ]" (buffer-local-value 'tts-chunk-separator-syntax
                                            (emacsvox-settings-workflows--reading-source))))

(defun emacsvox-settings-workflows--chunk-set-whitespace (enabled)
  "Set whitespace chunking to ENABLED, retaining the other separator classes."
  (with-current-buffer (emacsvox-settings-workflows--reading-source)
    (let ((syntax (replace-regexp-in-string "[- ]" "" tts-chunk-separator-syntax)))
      (tts-set-chunk-separator-syntax (concat syntax (if enabled "-" "")))))
  (emacsvox-settings-workflows--say
   (if enabled "Whitespace boundaries included in this buffer"
     "Whitespace boundaries excluded in this buffer")))

(defun emacsvox-settings-workflows--chunk-clauses ()
  "Exclude whitespace boundaries, retaining the source's other syntax classes.
Text is generally grouped around punctuation and clause boundaries, according
to the mode syntax table. This changes only the captured buffer this session."
  (interactive) (emacsvox-settings-workflows--chunk-set-whitespace nil))

(defun emacsvox-settings-workflows--chunk-words ()
  "Include whitespace boundaries for smaller, often word-sized speech pieces.
Retain the source's other separator classes. This affects speech processing;
audible phrasing depends on the engine. Tracked-reading limits are separate."
  (interactive) (emacsvox-settings-workflows--chunk-set-whitespace t))

(defun emacsvox-settings-workflows--chunk-edit ()
  "Choose separator syntax classes for the source buffer in this session.
Each class uses the source mode's syntax table.  Use . for punctuation,
- or space for whitespace, w for words, _ for symbols, parentheses for
opening or closing delimiters, double quote for strings, $ for paired
delimiters, backslash for escape, apostrophe for character quote, < or >
for comment start or end, ! for generic comment, and | for generic string.
An empty setting means no separators.  Restore opening setting reverses
this visit's edits.  You cannot save this setting for startup."
  (interactive)
  (let* ((source (emacsvox-settings-workflows--reading-source))
         (value (emacsvox-transient--read #'read-string "Separator syntax classes: "
                                         (buffer-local-value 'tts-chunk-separator-syntax source))))
    (unless (cl-every (lambda (char) (memq char '(?\s ?- ?. ?w ?_ ?\( ?\) ?\" ?$ ?\\ ?' ?< ?> ?! ?|))) value)
      (user-error "Invalid syntax class; use Help for the supported codes"))
    (with-current-buffer source (tts-set-chunk-separator-syntax value))
    (emacsvox-settings-workflows--say (emacsvox-settings-workflows--chunk-label))))

(defun emacsvox-settings-workflows--chunk-inherit ()
  "Remove the source's chunking override and follow the current global default.
This also replaces a mode-installed local separator choice. It changes no
startup setting or tracked-reading size limit. Undo can restore the mode choice."
  (interactive)
  (with-current-buffer (emacsvox-settings-workflows--reading-source)
    (kill-local-variable 'tts-chunk-separator-syntax))
  (emacsvox-settings-workflows--say "Source chunking now follows the global default"))

(defun emacsvox-settings-workflows--chunk-restore ()
  "Restore the source's opening chunking choice and local or inherited scope.
This reverses this menu visit's changes. Reopening captures a new setting."
  (interactive)
  (emacsvox-settings-workflows--reading-restore
   (plist-get (emacsvox-aural-menu--context) :chunk-opening))
  (emacsvox-settings-workflows--say "Opening chunking setting restored"))

;;;###autoload
(transient-define-prefix emacsvox-settings-reading-chunks ()
  "Choose source speech boundaries for this session, regardless of parent scope.
Arrow navigation does not apply a choice. Use preview to compare phrasing."
  :refresh-suffixes t
  ["Speech chunking (source buffer)"
   ("c" (lambda () (concat "Exclude whitespace boundaries" (unless (emacsvox-settings-workflows--chunk-whitespace-p) " (current)"))) emacsvox-settings-workflows--chunk-clauses :transient t)
   ("w" (lambda () (concat "Include whitespace boundaries" (when (emacsvox-settings-workflows--chunk-whitespace-p) " (current)"))) emacsvox-settings-workflows--chunk-words :transient t)
   ("e" (lambda () (emacsvox-settings-workflows--chunk-label)) emacsvox-settings-workflows--chunk-edit :transient t)
   ("p" "Preview captured line" emacsvox-settings-workflows--reading-line-preview :transient t)]
  ["Recovery"
   ("i" "Follow global separator default" emacsvox-settings-workflows--chunk-inherit :transient t)
   ("u" "Restore opening setting" emacsvox-settings-workflows--chunk-restore :transient t)]
  ["Finish" ("q" "Back (keep session changes)" transient-quit-one)
   ("C-q" "Close all menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-reading-chunks nil nil
                   :scope (plist-put (copy-sequence (emacsvox-aural-menu--context)) :chunk-opening
                                     (emacsvox-settings-workflows--reading-snapshot '(tts-chunk-separator-syntax)))))

(defun emacsvox-settings-workflows--reading-options (options title command)
  "Customize OPTIONS in TITLE and return to the menu item COMMAND."
  (require 'emacsvox-settings)
  (emacsvox-aural-menu--open-browser
   (lambda ()
     (custom-buffer-create
      (mapcar (lambda (option) (list option 'custom-variable)) options) title)
     (let ((buffer (window-buffer (selected-window))))
       (with-current-buffer buffer
         (use-local-map (copy-keymap (current-local-map)))
         (local-set-key (kbd "q") #'emacsvox-settings--custom-quit))
       buffer)) command))

(defun emacsvox-settings-workflows--reading-rates ()
  "Customize the global base and step used by predefined speech-rate levels.
These options change the calculation for future level selections, not the
current rate. Use Customize's Apply or Save; q returns to this menu."
  (interactive)
  (emacsvox-settings-workflows--reading-options
   '(tts-speech-rate-base tts-speech-rate-step)
   "*Customize Predefined Speech Rates*" 'emacsvox-settings-workflows--reading-rates))

(defun emacsvox-settings-workflows--reading-punctuation ()
  "Customize automatic punctuation policies by major mode.
The first matching mode wins; explicit buffer overrides take precedence.
Use Customize's Apply or Save, then restore automatic policy in affected
buffers to re-evaluate it. q returns to this menu."
  (interactive)
  (emacsvox-settings-workflows--reading-options
   '(tts-punctuation-mode-policy-alist)
   "*Customize Punctuation Policy*" 'emacsvox-settings-workflows--reading-punctuation))

(defun emacsvox-settings-workflows--reading-emoji ()
  "Choose how speech names Greek letters, emoji, arrows and box drawings.
The naming switch, list of approved sequences and limit apply to all four.
Buffer-local settings take precedence. Use Apply or Save, then q to return."
  (interactive)
  (require 'emacsvox-emoji)
  (emacsvox-settings-workflows--reading-options
   '(emacsvox-emoji-naming-enabled emacsvox-emoji-greek-letters
     emacsvox-emoji-approved-sequences
     emacsvox-emoji-maximum-count emacsvox-emoji-custom-names)
   "*Customize Emoji Speech*" 'emacsvox-settings-workflows--reading-emoji))

(defun emacsvox-settings-workflows--reading-unicode ()
  "Customize Unicode charset exceptions, replacements and spoken names.
The global exceptions list uses Emacs charset names, not individual characters.
It affects client-side conversion and individual-character naming.  Replacement
and name rules apply when the adapter enables client-side Unicode conversion;
modern Omnivox can handle the original text instead.  Adapter initialization
may replace charset exceptions.  Use Customize's Apply or Save; q returns here."
  (interactive)
  (emacsvox-settings-workflows--reading-options
   '(tts-unicode-untouched-charsets tts-unicode-character-replacement-alist
     tts-unicode-name-transformation-rules-alist)
   "*Customize Unicode Speech*" 'emacsvox-settings-workflows--reading-unicode))

(defun emacsvox-settings-workflows--reading-messages ()
  "Customize global spoken-message exclusions and tooltip speech.
Exclusions are literal strings; Customize updates the active filter when
you Apply or Save. Tooltip speech is a separate switch. q returns here."
  (interactive)
  (require 'emacsvox-advice)
  (emacsvox-settings-workflows--reading-options
   '(emacsvox-speak-messages-filter emacsvox-speak-tooltips)
   "*Customize Message Speech*" 'emacsvox-settings-workflows--reading-messages))

;;;###autoload
(transient-define-prefix emacsvox-settings-reading ()
  "Discover advanced reading defaults without changing them on entry.
Each item opens Customize, where Apply and Save remain explicit."
  ["Advanced reading defaults (Customize)"
   ("r" "Predefined speech-rate base and step" emacsvox-settings-workflows--reading-rates :transient transient--do-suspend)
   ("p" "Automatic punctuation by major mode" emacsvox-settings-workflows--reading-punctuation :transient transient--do-suspend)
   ("e" "Emoji names, Greek letters and limits" emacsvox-settings-workflows--reading-emoji :transient transient--do-suspend)
   ("u" "Unicode exceptions, replacements and names" emacsvox-settings-workflows--reading-unicode :transient transient--do-suspend)
   ("m" "Message exclusions and tooltip speech" emacsvox-settings-workflows--reading-messages :transient transient--do-suspend)]
  ["Finish"
   ("q" "Back" transient-quit-one)
   ("C-q" "Close all menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-reading nil nil :scope (emacsvox-aural-menu--context)))

(defun emacsvox-settings-workflows--diagnostic-options ()
  "Customize diagnostic log location, size, retention, and buffer visibility.
Use Customize's Apply and Save explicitly.  Buffer naming changes take effect
on speech restart; this view does not restart speech.  q returns to this menu."
  (interactive)
  (require 'emacsvox-settings)
  (emacsvox-aural-menu--open-browser
   (lambda ()
     (custom-buffer-create
      '((emacsvox-aural-diagnostic-log-file custom-variable)
        (emacsvox-aural-diagnostic-log-max-bytes custom-variable)
        (emacsvox-aural-diagnostic-log-retained-files custom-variable)
        (tts-hide-diagnostic-buffers custom-variable))
      "*Customize Speech Diagnostics*")
     (let ((buffer (window-buffer (selected-window))))
       (with-current-buffer buffer
         (use-local-map (copy-keymap (current-local-map)))
         (local-set-key (kbd "q") #'emacsvox-settings--custom-quit))
       buffer))
   'emacsvox-settings-workflows--diagnostic-options))

;;;###autoload
(transient-define-prefix emacsvox-settings-diagnostics ()
  "Inspect speech and presentation.  Doctor offers individual repairs.
Diagnostic logs can include private text.  Words marked as secret are masked."
  :refresh-suffixes t
  ["Inspect without changing settings"
   ("d" "Aural Doctor: findings and explicit repairs" emacsvox-settings-workflows--doctor :transient transient--do-suspend)
   ("s" "Spatial capabilities and policy" emacsvox-settings-workflows--spatial :transient transient--do-suspend)
   ("v" "Speech status and recent voices" emacsvox-settings-workflows--speech-status :transient transient--do-suspend)
   ("m" "Main speech diagnostics" emacsvox-settings-workflows--main-diagnostics :transient transient--do-suspend)
   ("n" "Notification speech diagnostics" emacsvox-settings-workflows--notification-diagnostics :transient transient--do-suspend)]
  ["Logging"
   ("l" (lambda () (emacsvox-settings-workflows--logging-label)) emacsvox-settings-workflows--logging :transient t)
   ("A" "Advanced diagnostic options" emacsvox-settings-workflows--diagnostic-options :transient transient--do-suspend)]
  ["Finish"
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (transient-setup 'emacsvox-settings-diagnostics nil nil :scope (emacsvox-aural-menu--context)))

(provide 'emacsvox-settings-workflows)
;;; emacsvox-settings-workflows.el ends here
