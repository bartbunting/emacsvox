;;; emacsvox-mail-quote-settings.el --- Mail quotation feedback -*- lexical-binding: t; -*-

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

;; One depth per draft.  A session choice must be able to restore the
;; shared sound even when a personal rule gives one reader its own voice.

;;; Code:

(require 'emacsvox-aural-menu)
(require 'emacsvox-aural-editor)
(require 'emacsvox-aural-preview)
(require 'emacsvox-aural-tools)
(require 'emacsvox-mail-quotes)
(require 'emacsvox-tone-editor)

(defconst emacsvox-mail-quote--targets
  '((shared . "Shared") (message . "Message") (notmuch . "Notmuch") (gnus . "Gnus"))
  "The common setting and the three optional overrides, in display order.")

(defun emacsvox-mail-quote--default (level)
  "Return the bundled voice for LEVEL."
  (list :voice (nth (1- level) emacsvox-aural--mail-quote-voices)))

(defun emacsvox-mail-quote--id (level target part session)
  "Return the rule name for LEVEL, TARGET, PART and SESSION scope."
  (intern (format "settings-mail-quote-%d-%s-%s%s"
                  level target part (if session "-session" ""))))

(defun emacsvox-mail-quote--rules (level choices session)
  "Build personal or SESSION rules for the CHOICES at LEVEL.
Style only the prose.  Place one sound on the entire quotation, even
when it contains a link or emphasis.  Remove the previous sound when
a more specific choice replaces it, including when choosing a voice."
  (let ((sound (intern (format "mail-quote-sound-%d" level))))
    (cl-loop
     for (target . _) in emacsvox-mail-quote--targets
     for value = (alist-get target choices)
     for common = (eq target 'shared)
     for match = (append (unless common (list :module target))
                         (list :mail-quote-level level))
     when (and value (or session (not common)
                         (not (equal value (emacsvox-mail-quote--default level)))))
     append
     (list
      (list :id (emacsvox-mail-quote--id level target 'voice session)
            :match (append match '(:mail-quote-prose t))
            :render (list :content (if (plist-get value :voice) value '(:voice default))))
      (list :id (emacsvox-mail-quote--id level target 'sound session)
            :match match
            :render (list :before
                          (append (list :remove (list sound))
                                  (when (plist-get value :kind)
                                    (list :append (list (append (list :id sound) value)))))))))))

(defun emacsvox-mail-quote--owned (level session)
  "Return this menu's rules for LEVEL in the personal or SESSION layer."
  (let ((ids (cl-loop for (target . _) in emacsvox-mail-quote--targets
                      append (list (emacsvox-mail-quote--id level target 'voice session)
                                   (emacsvox-mail-quote--id level target 'sound session)))))
    (cl-remove-if-not (lambda (rule) (memq (plist-get rule :id) ids))
                      (if session emacsvox-aural-session-rules emacsvox-aural-user-rules))))

(defun emacsvox-mail-quote--read (level rules session)
  "Read LEVEL from owned RULES in the personal or SESSION layer.
Require an exact round trip to avoid overwriting hand-edited rules."
  (let ((choices (list (cons 'shared (emacsvox-mail-quote--default level)))))
    (dolist (entry emacsvox-mail-quote--targets)
      (let* ((target (car entry))
             (id (emacsvox-mail-quote--id level target 'voice session))
             (pair (cl-member id rules :key (lambda (r) (plist-get r :id))))
             (content (plist-get (plist-get (car pair) :render) :content))
             (before (plist-get (plist-get (cadr pair) :render) :before))
             (action (car (plist-get before :append))))
        (when pair
          (setf (alist-get target choices) (copy-tree (or (cddr action) content))))))
    (unless (equal rules (emacsvox-mail-quote--rules level choices session))
      (user-error "Quotation rules were edited elsewhere. Use the rule editor"))
    choices))

(defun emacsvox-mail-quote--draft (level)
  "Capture the active choices at LEVEL and both layers for conflict checks."
  (let* ((personal (emacsvox-mail-quote--owned level nil))
         (session (emacsvox-mail-quote--owned level t))
         (saved (emacsvox-mail-quote--read level personal nil))
         (choices (if session (emacsvox-mail-quote--read level session t) saved)))
    (list :level level :target 'shared :choices choices :initial (copy-tree choices)
          :personal (copy-tree personal) :session (copy-tree session))))

(defun emacsvox-mail-quote--current ()
  "Return the quotation draft shared with the tone editor."
  (plist-get (emacsvox-aural-menu--context) :mail-quote))

(defun emacsvox-mail-quote--value (draft &optional target)
  "Look up TARGET or the selected entry in DRAFT, following inheritance."
  (let ((choices (plist-get draft :choices)))
    (or (alist-get (or target (plist-get draft :target)) choices)
        (alist-get 'shared choices))))

(defun emacsvox-mail-quote--replace (rules old new)
  "Keep RULES other than OLD and append NEW at the end of their layer."
  (append (cl-remove-if (lambda (rule) (memq rule old)) rules) new))

(defun emacsvox-mail-quote--commit (draft save)
  "Apply all choices in DRAFT for one depth, saving them when SAVE is set."
  (let* ((level (plist-get draft :level))
         (choices (plist-get draft :choices))
         (personal (emacsvox-mail-quote--owned level nil))
         (session (emacsvox-mail-quote--owned level t))
         (rules (emacsvox-mail-quote--rules level choices (not save))))
    (unless (and (equal personal (plist-get draft :personal))
                 (equal session (plist-get draft :session)))
      (user-error "Quotation settings changed. Discard this draft first"))
    (when (cl-some (lambda (buffer)
                     (with-current-buffer buffer
                       (and (memq emacsvox-aural-editor-scope '(personal session))
                            emacsvox-aural-editor-dirty)))
                   (buffer-list))
      (user-error "Finish the unsaved personal or session rules first"))
    (when save
      (let ((emacsvox-aural-editor-scope 'personal))
        (emacsvox-aural-editor--commit-layer
         (emacsvox-mail-quote--replace emacsvox-aural-user-rules personal rules)))
      (setf (plist-get draft :personal) (copy-tree rules)))
    (when (or session (not save))
      (let ((emacsvox-aural-editor-scope 'session)
            (replacement (unless save rules)))
        (emacsvox-aural-editor--commit-layer
         (emacsvox-mail-quote--replace emacsvox-aural-session-rules session replacement))
        (setf (plist-get draft :session) (copy-tree replacement))))
    (setf (plist-get draft :initial) (copy-tree choices))))

(defun emacsvox-mail-quote--stage (draft value)
  "Use VALUE for the selected entry in DRAFT.  Nil restores inheritance."
  (let ((target (plist-get draft :target)))
    (setf (alist-get target (plist-get draft :choices) nil t)
          (or value (and (eq target 'shared)
                         (emacsvox-mail-quote--default (plist-get draft :level)))))))

(defun emacsvox-mail-quote--sample (draft)
  "Resolve a short example with DRAFT, without reading the source message."
  (let* ((level (plist-get draft :level))
         (target (plist-get draft :target))
         (module (if (eq target 'shared) 'message target))
         ;; Preview Shared even when Message has its own setting.
         (choices (if (eq target 'shared)
                      (list (cons 'shared (emacsvox-mail-quote--value draft)))
                    (plist-get draft :choices)))
         (emacsvox-aural-session-rules
          (emacsvox-mail-quote--replace
           emacsvox-aural-session-rules (emacsvox-mail-quote--owned level t)
           (emacsvox-mail-quote--rules level choices t)))
         (emacsvox-aural--current-rules-cache (make-hash-table :test #'equal))
         (emacsvox-use-icons t)
         (emacsvox-aural-ui-interface-buffer t)
         (text (copy-sequence "Can we meet on Tuesday?")))
    (emacsvox-mail-quotes--annotate text 0 (length text) module level 'quote-sample)
    (let ((prepared (emacsvox-aural-prepare-text
                     text nil (emacsvox-aural-capture-context nil 'navigation))))
      (list (emacsvox-aural-concrete-plan-at 0 prepared)
            (substring-no-properties prepared)))))

(defun emacsvox-mail-quote--preview ()
  "Read a sample with the selected voice, earcon or tone.
Shared previews the common setting without any mode override.  Preview
enables icons privately.  Nothing in your message is read or changed."
  (interactive)
  (let ((context (emacsvox-aural-menu--context)))
    (with-current-buffer (emacsvox-aural-menu--source context)
      (emacsvox-aural-preview-play-runs
       (list (emacsvox-mail-quote--sample (emacsvox-mail-quote--current)))))))

(defun emacsvox-mail-quote--stop ()
  "Stop the current sample without changing this draft."
  (interactive)
  (emacsvox-aural-preview-stop))

(defun emacsvox-mail-quote--tone-data (&optional factory)
  "Return the selected tone or a FACTORY starting point for a new tone."
  (let ((value (emacsvox-mail-quote--value (emacsvox-mail-quote--current))))
    (if (or factory (not (eq (plist-get value :kind) 'tone)))
        (emacsvox-tone-editor--data 660 50 100 '(:waveform sine))
      (emacsvox-tone-editor--data
       (plist-get value :pitch) (plist-get value :duration)
       (* 100 (plist-get value :volume)) (plist-get value :shape)))))

(defun emacsvox-mail-quote--tone (data)
  "Convert tone editor DATA to a quotation action."
  (list :kind 'tone :pitch (plist-get data :pitch) :duration (plist-get data :duration)
        :volume (/ (plist-get data :volume) 100.0) :shape (emacsvox-tone-editor--shape data)))

(defun emacsvox-mail-quote--tone-keep (data _save)
  "Keep tone DATA in the level draft until explicitly applied or saved."
  (emacsvox-mail-quote--stage (emacsvox-mail-quote--current)
                              (emacsvox-mail-quote--tone data)))

(defun emacsvox-mail-quote--tone-preview (data sample)
  "Play tone DATA alone or with a quotation when SAMPLE is set."
  (let ((draft (copy-tree (emacsvox-mail-quote--current)))
        (context (emacsvox-aural-menu--context)))
    (emacsvox-mail-quote--stage draft (emacsvox-mail-quote--tone data))
    (with-current-buffer (emacsvox-aural-menu--source context)
      (let ((run (emacsvox-mail-quote--sample draft)))
        (unless sample (setf (cadr run) nil))
        (emacsvox-aural-preview-play-runs (list run))))))

(defun emacsvox-mail-quote--edit-tone ()
  "Design a tone for the selected quotation level and reader.
Space plays the tone.  P reads an example.  A or W keeps the tone in
the quotation draft.  Return there to apply or save the whole level."
  (interactive)
  (let ((help "Keep this tone in the quotation draft. Return with q and apply or save the level there.")
        (message "Tone in draft. Press q to return to the quotation level."))
    (emacsvox-tone-editor--open
     (emacsvox-aural-menu--context)
     (list :label "Mail quotation tone"
           :read #'emacsvox-mail-quote--tone-data :apply #'emacsvox-mail-quote--tone-keep
           :preview #'emacsvox-mail-quote--tone-preview
           :apply-label "Keep in quotation draft" :save-label "Keep in quotation draft"
           :apply-help help :save-help help :apply-message message :save-message message
           :current-label "Play starting tone"
           :current-help "Hear the tone in the quotation draft or the starting tone for a new choice."
           :sample-label "Read a quoted reply"))))

(defun emacsvox-mail-quote--name (value)
  "Describe the voice or sound in VALUE."
  (pcase (plist-get value :kind)
    ('tone (format "tone %s Hz, %s milliseconds"
                   (plist-get value :pitch) (plist-get value :duration)))
    ('cue (format "earcon %s" (plist-get value :cue)))
    (_ (format "voice %s" (plist-get value :voice)))))

(defun emacsvox-mail-quote--label (target)
  "Show the current choice for TARGET and whether it follows Shared."
  (let ((draft (emacsvox-mail-quote--current)))
    (concat (alist-get target emacsvox-mail-quote--targets) ", "
            (unless (alist-get target (plist-get draft :choices)) "uses shared ")
            (emacsvox-mail-quote--name (emacsvox-mail-quote--value draft target))
            (when (eq target (plist-get draft :target)) ", selected"))))

(defun emacsvox-mail-quote--depth (level)
  "Describe the range of quotations covered by LEVEL."
  (if (= level 4) "Level 4 and deeper" (format "Level %d" level)))

(defun emacsvox-mail-quote--summary (level)
  "Show the shared setting for LEVEL without changing it."
  (let ((label (emacsvox-mail-quote--depth level)))
    (condition-case nil
        (let ((draft (emacsvox-mail-quote--draft level)))
          (concat label ", " (emacsvox-mail-quote--name (emacsvox-mail-quote--value draft))
                  (when (> (length (plist-get draft :choices)) 1) ", overrides")
                  (when (plist-get draft :session) ", session")))
      (user-error (concat label ", edited elsewhere")))))

(defun emacsvox-mail-quote--title ()
  "Identify the draft's depth, target and unsaved changes."
  (let ((draft (emacsvox-mail-quote--current)))
    (concat (emacsvox-mail-quote--depth (plist-get draft :level)) ", "
            (alist-get (plist-get draft :target) emacsvox-mail-quote--targets)
            (unless (equal (plist-get draft :initial) (plist-get draft :choices))
              ", pending changes"))))

(defun emacsvox-mail-quote--say (text)
  "Speak TEXT as replaceable settings feedback."
  (emacsvox-transient--submit-text
   text (emacsvox-transient--menu-facts 'mail-quotation 'command-menu-value-changed)
   'state-change 'select-object))

(defun emacsvox-mail-quote--select (target)
  "Direct subsequent edits to TARGET without changing the sound."
  (let ((draft (emacsvox-mail-quote--current)))
    (setf (plist-get draft :target) target)
    (emacsvox-mail-quote--say (emacsvox-mail-quote--label target))))

(defun emacsvox-mail-quote--choose (value)
  "Stage VALUE and describe the result for this target."
  (let ((draft (emacsvox-mail-quote--current)))
    (emacsvox-mail-quote--stage draft value)
    (emacsvox-mail-quote--say
     (concat "Draft, " (emacsvox-mail-quote--label (plist-get draft :target))))))

(defun emacsvox-mail-quote--voice ()
  "Choose a voice from the active palette for ordinary quoted text.
Default uses the normal reading voice.  Links and emphasis keep their
own voices.  A voice replaces any quotation tone or earcon here."
  (interactive)
  (let* ((value (emacsvox-mail-quote--value (emacsvox-mail-quote--current)))
         (old (or (plist-get value :voice) 'default))
         (names (remove "inaudible" (emacsvox-aural-editor-voice-candidates old)))
         (name (emacsvox-transient--read #'completing-read
                                          "Quotation voice: " names nil t nil nil
                                          (symbol-name old))))
    (emacsvox-mail-quote--choose (list :voice (intern name)))))

(defun emacsvox-mail-quote--earcon ()
  "Choose an auditory icon before a quotation, followed by ordinary speech.
You need auditory icons enabled for this sound during reading.  The
recording follows your sound pack.  Space previews your draft."
  (interactive)
  (let* ((value (emacsvox-mail-quote--value (emacsvox-mail-quote--current)))
         (old (plist-get value :cue))
         (names (emacsvox-aural-tools--earcon-remap-candidates))
         (name (emacsvox-transient--read #'completing-read
                                          "Quotation earcon: " names nil t nil nil
                                          (and old (symbol-name old)))))
    (when (string-empty-p name) (user-error "Choose an earcon"))
    (emacsvox-mail-quote--choose (list :kind 'cue :cue (intern name)))))

(defun emacsvox-mail-quote--reset ()
  "Restore inheritance in this draft for the selected reader.
For Shared, restore the bundled voice.  Any other overrides remain."
  (interactive)
  (emacsvox-mail-quote--choose nil))

(defun emacsvox-mail-quote--discard ()
  "Drop pending edits at this level and reread the active settings."
  (interactive)
  (let* ((context (emacsvox-aural-menu--context))
         (draft (emacsvox-mail-quote--current))
         (fresh (emacsvox-mail-quote--draft (plist-get draft :level))))
    (setf (plist-get fresh :target) (plist-get draft :target)
          (plist-get context :mail-quote) fresh)
    (emacsvox-mail-quote--say (concat "Discarded edits. "
                                     (emacsvox-mail-quote--label (plist-get fresh :target))))))

(defun emacsvox-mail-quote--finish (save)
  "Apply one level and optionally SAVE it for future sessions."
  (let ((context (emacsvox-aural-menu--context))
        (draft (emacsvox-mail-quote--current)))
    (with-current-buffer (emacsvox-aural-menu--source context)
      (emacsvox-mail-quote--commit draft save))
    (emacsvox-mail-quote--say
     (concat (emacsvox-mail-quote--depth (plist-get draft :level))
             (if save " saved and applied" " applied for this session")))))

(defun emacsvox-mail-quote--apply ()
  "Use this level's shared choice and overrides until Emacs exits.
Your personal rules stay on disk.  Other quotation levels are unchanged."
  (interactive)
  (emacsvox-mail-quote--finish nil))

(defun emacsvox-mail-quote--save ()
  "Save and apply the four displayed choices for this quotation level.
This replaces any temporary choices for this level.  Other levels and
unrelated presentation rules remain in place."
  (interactive)
  (emacsvox-mail-quote--finish t))

(transient-define-prefix emacsvox-mail-quote-settings--level ()
  "Edit the shared sound and any overrides for one quotation level."
  :refresh-suffixes t
  [:description emacsvox-mail-quote--title
   ("a" (lambda () (emacsvox-mail-quote--label 'shared))
    (lambda () "Edit the common choice for every mode without its own override."
      (interactive) (emacsvox-mail-quote--select 'shared)) :transient t)
   ("m" (lambda () (emacsvox-mail-quote--label 'message))
    (lambda () "Edit the voice or sound when composing a reply in Message mode."
      (interactive) (emacsvox-mail-quote--select 'message)) :transient t)
   ("n" (lambda () (emacsvox-mail-quote--label 'notmuch))
    (lambda () "Edit quotations in Notmuch messages. Drafts use Message mode."
      (interactive) (emacsvox-mail-quote--select 'notmuch)) :transient t)
   ("g" (lambda () (emacsvox-mail-quote--label 'gnus))
    (lambda () "Edit quotations when reading Gnus articles."
      (interactive) (emacsvox-mail-quote--select 'gnus)) :transient t)]
  ["Change selected entry"
   ("v" "Choose voice" emacsvox-mail-quote--voice :transient t)
   ("e" "Choose earcon" emacsvox-mail-quote--earcon :transient t)
   ("t" "Design tone" emacsvox-mail-quote--edit-tone :transient transient--do-stack)
   ("r" (lambda () (if (eq 'shared (plist-get (emacsvox-mail-quote--current) :target))
                       "Restore bundled voice" "Use shared choice"))
    emacsvox-mail-quote--reset :transient t)]
  ["Preview and finish"
   ("SPC" "Read sample" emacsvox-mail-quote--preview :transient t)
   ("s" "Stop sample" emacsvox-mail-quote--stop :transient t)
   ("A" "Apply level for session" emacsvox-mail-quote--apply :transient t)
   ("S" "Save and apply level" emacsvox-mail-quote--save :transient t)
   ("D" "Discard pending changes" emacsvox-mail-quote--discard :transient t)
   ("q" "Back and discard pending changes" transient-quit-one)
   ("C-q" "Close and discard pending changes" transient-quit-all)])

(defun emacsvox-mail-quote--open (level)
  "Open LEVEL and keep the source of the parent menu."
  (let ((context (copy-sequence (emacsvox-aural-menu--context))))
    (transient-setup 'emacsvox-mail-quote-settings--level nil nil
                     :scope (plist-put context :mail-quote (emacsvox-mail-quote--draft level)))))

;;;###autoload
(transient-define-prefix emacsvox-mail-quote-settings ()
  "Choose a voice, earcon or tone for each level of quoted mail.
Message, Notmuch and Gnus share the choices unless you override a level
in one mode.  Preview a draft before applying or saving it."
  :refresh-suffixes t
  ["Shared mail quotation levels"
   ("1" (lambda () (emacsvox-mail-quote--summary 1))
    (lambda () "Edit the nearest reply, usually marked by a single greater-than sign."
      (interactive) (emacsvox-mail-quote--open 1)) :transient transient--do-stack)
   ("2" (lambda () (emacsvox-mail-quote--summary 2))
    (lambda () "Edit text quoted inside the nearest reply."
      (interactive) (emacsvox-mail-quote--open 2)) :transient transient--do-stack)
   ("3" (lambda () (emacsvox-mail-quote--summary 3))
    (lambda () "Edit the third quotation level, leaving older replies unchanged."
      (interactive) (emacsvox-mail-quote--open 3)) :transient transient--do-stack)
   ("4" (lambda () (emacsvox-mail-quote--summary 4))
    (lambda () "Use one choice for level four and every deeper quotation."
      (interactive) (emacsvox-mail-quote--open 4)) :transient transient--do-stack)]
  ["Finish"
   ("q" "Back" transient-quit-one)
   ("C-q" "Close menus" transient-quit-all)]
  (interactive)
  (let ((context (if (or transient--prefix transient-current-prefix)
                     (emacsvox-aural-menu--context)
                   (emacsvox-aural-menu--capture nil))))
    (emacsvox-aural-menu--source context)
    (transient-setup 'emacsvox-mail-quote-settings nil nil :scope context)))

(provide 'emacsvox-mail-quote-settings)
;;; emacsvox-mail-quote-settings.el ends here
