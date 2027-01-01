;;; emacsvox-settings.el --- Settings discovery -*- lexical-binding: t; -*-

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
;; Search settings and action destinations with captured source context.
;;; Code:
(require 'emacsvox-aural-menu)
(require 'cus-edit)
(defvar emacsvox-settings-integrations--menus)
(declare-function emacsvox-terminal--profile-choices "emacsvox-terminal-catalogue" ())
(declare-function emacsvox-settings-integrations--loaded-p "emacsvox-settings-integrations" (kind))

(defconst emacsvox-settings--destinations
  '(("Line reading, visual wrapping, continuation and screen rows" emacsvox-reading-settings emacsvox-reading-settings "m")
    ("Tree entry feedback speech earcon or tone" emacsvox-tree-settings emacsvox-tree-settings "e")
    ("Tree exit feedback" emacsvox-tree-settings emacsvox-tree-settings "x")
    ("Tree level change feedback" emacsvox-tree-settings emacsvox-tree-settings "l")
    ("Diagram flow and pipeline arrows" emacsvox-tree-settings emacsvox-tree-settings "f")
    ("Diagram branch feedback" emacsvox-tree-settings emacsvox-tree-settings "b")
    ("Diagram return feedback" emacsvox-tree-settings emacsvox-tree-settings "r")
    ("Diagram sample with pending feedback" emacsvox-tree-settings emacsvox-tree-settings "d")
    ("Table reading and navigation" emacsvox-table-settings emacsvox-table-settings "m")
    ("Predefined speech-rate base and step" emacsvox-settings-workflows emacsvox-settings-reading "r")
    ("Character speech rate multiplier" emacsvox-settings-workflows emacsvox-settings-reading-controls "c")
    ("Quiet speech" emacsvox-settings-workflows emacsvox-settings-reading-controls "Q")
    ("Restore speech from quiet mode" emacsvox-settings-workflows emacsvox-settings-reading-controls "r")
    ("Name nonprinting characters" emacsvox-settings-workflows emacsvox-settings-reading-controls "n")
    ("Strip octals from spoken text" emacsvox-settings-workflows emacsvox-settings-reading-controls "o")
    ("Repeat cleanup patterns" emacsvox-settings-workflows emacsvox-settings-reading-repeats "b")
    ("Column filtering for line speech" emacsvox-settings-workflows emacsvox-settings-reading-columns "e")
    ("Column filter direction" emacsvox-settings-workflows emacsvox-settings-reading-columns "v")
    ("Speech chunking and whitespace boundaries" emacsvox-settings-workflows emacsvox-settings-reading-chunks "w")
    ("Advanced speech chunk separator syntax" emacsvox-settings-workflows emacsvox-settings-reading-chunks "e")
    ("Automatic punctuation policy by major mode" emacsvox-settings-workflows emacsvox-settings-reading "p")
    ("Emoji names, Greek letters, approved sequences and limits" emacsvox-settings-workflows emacsvox-settings-reading "e")
    ("Unicode exceptions, replacements and names" emacsvox-settings-workflows emacsvox-settings-reading "u")
    ("Message exclusions and tooltip speech" emacsvox-settings-workflows emacsvox-settings-reading "m")
    ("Muggles: enable, disable and save navigation menus" emacsvox-aural-menu emacsvox-aural-menu "m")
    ("Table titles and data order" emacsvox-table-settings emacsvox-table-settings "t")
    ("Automatic or on-demand table reading" emacsvox-table-settings emacsvox-table-settings "a")
    ("Table coordinates" emacsvox-table-settings emacsvox-table-settings "c")
    ("Table repeated headings" emacsvox-table-settings emacsvox-table-settings "r")
    ("Table entry detail and dimensions" emacsvox-table-settings emacsvox-table-settings "e")
    ("Table vertical edges: stop or leave" emacsvox-table-settings emacsvox-table-settings "v")
    ("Table settings inheritance and migration" emacsvox-table-settings emacsvox-table-settings "I")
    ("Emacs pronunciation dictionaries" emacsvox-settings-workflows emacsvox-settings-dictionaries "d")
    ("Pronunciation substitution in source buffer" emacsvox-settings-workflows emacsvox-settings-dictionaries "t")
    ("Voice comparison labels" emacsvox-settings-workflows emacsvox-settings-voice-presentation "l")
    ("Library preview off before alongside or after announcement" emacsvox-aural-menu emacsvox-aural-menu-sounds "L")
    ("Omnivox average pitch contrast" emacsvox-settings-workflows emacsvox-settings-voice-presentation "p")
    ("Voice Lock in source buffer" emacsvox-settings-workflows emacsvox-settings-switches "v")
    ("Global Voice Lock" emacsvox-settings-workflows emacsvox-settings-switches "V")
    ("Silence mapped voice at captured item" emacsvox-settings-workflows emacsvox-settings-switches "s")
    ("Earcons in source buffer" emacsvox-settings-workflows emacsvox-settings-switches "e")
    ("Earcon global default" emacsvox-settings-workflows emacsvox-settings-switches "E")
    ("Caps Lock announcements" emacsvox-settings-workflows emacsvox-settings-switches "k")
    ("Caps Lock reminder style" emacsvox-caps-lock-settings emacsvox-caps-lock-settings "r")
    ("Caps Lock reminder tone" emacsvox-caps-lock-settings emacsvox-caps-lock-settings "e")
    ("Feedback history limit" emacsvox-settings-workflows emacsvox-settings-history "l")
    ("Aural interface history recording" emacsvox-settings-workflows emacsvox-settings-history "i")
    ("Aural Doctor and recovery" emacsvox-settings-workflows emacsvox-settings-diagnostics "d")
    ("Speech status and recent voices" emacsvox-settings-workflows emacsvox-settings-diagnostics "v")
    ("Spatial capabilities" emacsvox-settings-workflows emacsvox-settings-diagnostics "s")
    ("Main speech diagnostics" emacsvox-settings-workflows emacsvox-settings-diagnostics "m")
    ("Notification speech diagnostics" emacsvox-settings-workflows emacsvox-settings-diagnostics "n")
    ("Diagnostic logging" emacsvox-settings-workflows emacsvox-settings-diagnostics "l")
    ("Tune the named voice at point" emacsvox-settings-workflows emacsvox-settings-feedback "t")
    ("Combined feedback rules" emacsvox-settings-workflows emacsvox-settings-presentation "o")
    ("Training explanations" emacsvox-settings-workflows emacsvox-settings-presentation "t")
    ("Training explanation voice" emacsvox-settings-workflows emacsvox-settings-presentation "V")
    ("Semantic vocabulary reference" emacsvox-settings-workflows emacsvox-settings-presentation "h")
    ("Edit current and recent feedback" emacsvox-settings-workflows emacsvox-settings-feedback "c")
    ("Presentation features and scoped rules" emacsvox-settings-workflows emacsvox-settings-presentation "f")
    ("Saved setups, profiles and drafts" emacsvox-settings-workflows emacsvox-settings-setups "p")
    ("Integration speech settings" emacsvox-settings-integrations emacsvox-settings-integrations "a")
    ("Corfu input label speech earcon or both" emacsvox-settings-integrations emacsvox-settings-integrations--corfu "i")
    ("Shell/comint automatic output speech" emacsvox-settings-integrations emacsvox-settings-integrations--comint "s")
    ("Shell/comint background output monitoring" emacsvox-settings-integrations emacsvox-settings-integrations--comint "b")
    ("Terminal automatic foreground speech" emacsvox-settings-integrations emacsvox-settings-integrations--eat "s")
    ("Terminal background cues and unread count" emacsvox-settings-integrations emacsvox-settings-integrations--eat "b")
    ("Terminal prompt feedback" emacsvox-settings-integrations emacsvox-settings-integrations--eat "p")
    ("Terminal automatic feedback detail" emacsvox-settings-integrations emacsvox-settings-integrations--eat "d")
    ("Terminal running output" emacsvox-settings-integrations emacsvox-settings-integrations--eat "r")
    ("Terminal progress feedback" emacsvox-settings-integrations emacsvox-settings-integrations--eat "g")
    ("Terminal periodic interval" emacsvox-settings-integrations emacsvox-settings-integrations--eat "i")
    ("Terminal application profile" emacsvox-settings-integrations emacsvox-settings-integrations--eat "a")
    ("Terminal editing on alternate screens (tmux)" emacsvox-settings-integrations emacsvox-settings-integrations--eat "t")
    ("Terminal output on alternate screens" emacsvox-settings-integrations emacsvox-settings-integrations--eat "o")
    ("Agent session speech level" emacsvox-settings-integrations emacsvox-settings-integrations--agent "s")
    ("Agent Shell input activation automatic or explicit" emacsvox-settings-integrations emacsvox-settings-integrations--agent "i")
    ("Agent Shell input state feedback speech earcon or both" emacsvox-settings-integrations emacsvox-settings-integrations--agent "e")
    ("Agent foreground speech default" emacsvox-settings-integrations emacsvox-settings-integrations--agent "f")
    ("Agent background speech default" emacsvox-settings-integrations emacsvox-settings-integrations--agent "b")
    ("Agent thought feedback" emacsvox-settings-integrations emacsvox-settings-integrations--agent "t")
    ("Agent tool output verbosity" emacsvox-settings-integrations emacsvox-settings-integrations--agent "o")
    ("Agent permission feedback" emacsvox-settings-integrations emacsvox-settings-integrations--agent "p")
    ("Agent tool call announcements" emacsvox-settings-integrations emacsvox-settings-integrations--agent "c")
    ("Agent processing start and finish cues" emacsvox-settings-integrations emacsvox-settings-integrations--agent "l")
    ("Agent automatic content limit" emacsvox-settings-integrations emacsvox-settings-integrations--agent "a")
    ("Agent line navigation limit" emacsvox-settings-integrations emacsvox-settings-integrations--agent "n")
    ("Agent block navigation limit" emacsvox-settings-integrations emacsvox-settings-integrations--agent "k")
    ("Agent Shell status icon spoken labels" emacsvox-settings-integrations emacsvox-settings-integrations--agent "x")
    ("Agent Shell out-of-turn speech delay" emacsvox-settings-integrations emacsvox-settings-integrations--agent "d")
    ("Notmuch search completion" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "c")
    ("Notmuch per-field characters" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "f")
    ("Notmuch per-field utf-8 bytes" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "b")
    ("Notmuch total characters" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "t")
    ("Notmuch total utf-8 bytes" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "B")
    ("Notmuch spoken search fields (ordered list)" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "s")
    ("Notmuch spoken message fields (ordered list)" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "m")
    ("Notmuch spoken search field separator" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "S")
    ("Notmuch spoken message field separator" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "M")
    ("Notmuch search status tags and fallback cues" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "i")
    ("Notmuch message status tags and fallback cues" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "I")
    ("Notmuch semantic status cues" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "p")
    ("Notmuch MIME inspection limits" emacsvox-settings-integrations emacsvox-settings-integrations--notmuch "A")
    ("EWW section navigation autospeak" emacsvox-settings-integrations emacsvox-settings-integrations--eww "s")
    ("EWW suppress images" emacsvox-settings-integrations emacsvox-settings-integrations--eww "i")
    ("EWW page outlining: SHR-aware or native" emacsvox-settings-integrations emacsvox-settings-integrations--eww "o")
    ("EWW browser identity default for Emacs HTTP requests" emacsvox-settings-integrations emacsvox-settings-integrations--eww "m")
    ("Org table movement feedback" emacsvox-settings-integrations emacsvox-settings-integrations--org "c")
    ("Markdown automatic reading mode" emacsvox-settings-integrations emacsvox-settings-integrations--markdown "r")
    ("Info node speech amount" emacsvox-settings-integrations emacsvox-settings-integrations--info "c")
    ("Changed settings, saved defaults and drafts" emacsvox-settings-workflows emacsvox-settings-setups "c")
    ("Speech rate" emacsvox-aural-menu emacsvox-aural-menu-speech "r")
    ("Punctuation levels and profiles" emacsvox-aural-menu emacsvox-aural-menu-punctuation "p")
    ("Punctuation pronunciations" emacsvox-aural-menu emacsvox-aural-menu-punctuation "e")
    ("Indentation presentation" emacsvox-indentation emacsvox-indentation "p")
    ("Indentation pitch and duration" emacsvox-indentation emacsvox-indentation-tone "b")
    ("Capitalisation indication and camel case" emacsvox-capitalization emacsvox-capitalization "i")
    ("Capital-letter beep" emacsvox-capitalization emacsvox-capitalization "l")
    ("All-caps beep" emacsvox-capitalization emacsvox-capitalization "a")
    ("Spelling voice tone and earcon feedback" emacsvox-spelling emacsvox-spelling "v")
    ("Spelling tone pitch" emacsvox-spelling emacsvox-spelling "p")
    ("Spelling tone duration" emacsvox-spelling emacsvox-spelling "d")
    ("Spelling tone volume" emacsvox-spelling emacsvox-spelling "l")
    ("Spelling tone editor waveform pulse width sawtooth pitch sweep envelope curve attack decay sustain release presets" emacsvox-spelling emacsvox-spelling "E")
    ("Spelling tone timing before or alongside speech" emacsvox-spelling emacsvox-spelling "m")
    ("Character echo" emacsvox-interaction emacsvox-interaction "c")
    ("Word echo" emacsvox-interaction emacsvox-interaction "w")
    ("Completed-line echo" emacsvox-interaction emacsvox-interaction "l")
    ("Point indication and presentation" emacsvox-interaction emacsvox-interaction "i")
    ("Spoken messages" emacsvox-interaction emacsvox-interaction "m")
    ("Delayed phonetics" emacsvox-interaction emacsvox-interaction "d")
    ("Menu navigation and announcements" emacsvox-aural-menu emacsvox-aural-menu-navigation "m")
    ("Output volumes" emacsvox-aural-menu emacsvox-aural-menu-sounds "t")
    ("Line and boundary cues" emacsvox-aural-menu emacsvox-aural-menu-line-cues "b")
    ("Mail quote depth, voices, tones and earcons in Message, Notmuch and Gnus"
     emacsvox-mail-quote-settings emacsvox-mail-quote-settings "1")
    ("Notification routing and history" emacsvox-output-settings emacsvox-output-settings "r")
    ("Spatial output and separation" emacsvox-output-settings emacsvox-output-settings "d")
    ("Sound packs" emacsvox-aural-menu emacsvox-aural-menu-sounds "p")
    ("Voices and engines" emacsvox-aural-menu emacsvox-aural-menu-voices "b")
    ("Voice palettes" emacsvox-aural-menu emacsvox-aural-menu-voices "p"))
  "Search labels, defining features, destination prefixes, and selected keys.")

(defconst emacsvox-settings--actions
  '(("Change this feedback" emacsvox-settings-workflows emacsvox-settings-feedback "c")
    ("Browse Muggles" emacsvox-aural-menu emacsvox-aural-menu "m")
    ("Browse voices" emacsvox-aural-menu emacsvox-aural-menu-voices "b")
    ("Preferred speech engine" emacsvox-aural-menu emacsvox-aural-menu-voices "e")
    ("Speech rate" emacsvox-aural-menu emacsvox-aural-menu-speech "r")
    ("Punctuation" emacsvox-aural-menu emacsvox-aural-menu-punctuation "e")
    ("Audio output" emacsvox-aural-menu emacsvox-aural-menu-sounds "t")
    ("Review notifications" emacsvox-output-settings emacsvox-output-settings "h")
    ("Return to source item" emacsvox-aural-menu emacsvox-aural-menu "b")
    ("Resume unfinished changes" emacsvox-settings-workflows emacsvox-settings-setups "d")
    ("Explain this item" emacsvox-settings-workflows emacsvox-settings-feedback "x")
    ("Choose a voice for this item" emacsvox-settings-workflows emacsvox-settings-feedback "v")
    ("Edit the named voice used here" emacsvox-settings-workflows emacsvox-settings-feedback "t")
    ("Change a sound for this item" emacsvox-settings-workflows emacsvox-settings-feedback "e")
    ("Your feedback rules" emacsvox-settings-workflows emacsvox-settings-presentation "o")
    ("Define an Emacs pronunciation" emacsvox-settings-workflows emacsvox-settings-dictionaries "d")
    ("Edit Emacs dictionaries" emacsvox-settings-workflows emacsvox-settings-dictionaries "e")
    ("Choose voice comparison labels" emacsvox-settings-workflows emacsvox-settings-voice-presentation "l")
    ("Adjust overall pitch contrast" emacsvox-settings-workflows emacsvox-settings-voice-presentation "p")
    ("Silence or restore mapped voice here" emacsvox-settings-workflows emacsvox-settings-switches "s")
    ("Enable or disable earcons" emacsvox-settings-workflows emacsvox-settings-switches "e")
    ("Toggle header line in current buffer" emacsvox-settings-workflows emacsvox-settings-switches "h")
    ("Set feedback history policy" emacsvox-settings-workflows emacsvox-settings-history "l")
    ("Recent feedback" emacsvox-settings-workflows emacsvox-settings-feedback "h")
    ("Presentation profiles" emacsvox-settings-workflows emacsvox-settings-setups "p")
    ("Voice palettes" emacsvox-aural-menu emacsvox-aural-menu-voices "p")
    ("Voice Workbench" emacsvox-aural-menu emacsvox-aural-menu-voices "w")
    ("Presentation options" emacsvox-settings-workflows emacsvox-settings-presentation "f")
    ("Current buffer rules" emacsvox-settings-workflows emacsvox-settings-presentation "b")
    ("Semantic vocabulary" emacsvox-settings-workflows emacsvox-settings-presentation "h")
    ("Sound packs" emacsvox-aural-menu emacsvox-aural-menu-sounds "p")
    ("Spatial capabilities" emacsvox-settings-workflows emacsvox-settings-diagnostics "s")
    ("Spatial settings" emacsvox-output-settings emacsvox-output-settings "d")
    ("Explain feedback as you navigate" emacsvox-settings-workflows emacsvox-settings-presentation "t")
    ("Aural Doctor" emacsvox-settings-workflows emacsvox-settings-diagnostics "d")
    ("Read the Emacsvox manual" emacsvox-aural-menu emacsvox-aural-menu "i"))
  "Canonical action labels and focused destinations.")

(defconst emacsvox-settings--search-aliases
  '(("Capitalisation indication and camel case" "Capitalization indication and camel case")
    ("Agent processing start and finish cues" "Agent processing lifecycle cues")
    ("Corfu input label speech earcon or both"
     "Shell tab completion" "Corfu completion" "emacsvox-corfu-input-feedback")
    ("Terminal running output" "short groups" "latest line" "all lines in order")
    ("Terminal progress feedback" "progress bars" "terminal percentages" "progress milestones")
    ("Terminal periodic interval" "periodic progress" "progress interval")
    ("Terminal editing on alternate screens (tmux)"
     "GNU Screen editing" "tmux editing" "dialogue field editing")
    ("Terminal output on alternate screens"
     "terminal panes" "pane changes" "window changes" "GNU Screen output"
     "less pages" "whiptail menus" "dialog menus" "Git staging" "git add -p")
    ("Tree level change feedback" "tree tone" "tree tone editor" "tree pitch"
     "tree depth tone" "tree tone presets" "tree level voice")
    ("Line reading, visual wrapping, continuation and screen rows"
     "wrapped line sounds" "wrapped row volume" "wrapped row tone editor")
    ("Indentation pitch and duration" "indentation tone editor" "indentation tone presets")
    ("Spelling tone editor waveform pulse width sawtooth pitch sweep envelope curve attack decay sustain release presets"
     "spelling tone presets")
    ("Capital-letter beep" "caps beep" "capital beep" "capital tone editor" "capital tone presets")
    ("All-caps beep" "allcaps beep" "all caps beep" "caps beep")
    ("Caps Lock announcements" "capslock" "keyboard lock state")
    ("Caps Lock reminder style" "caps lock speech or tone")
    ("Caps Lock reminder tone" "caps lock tone" "keyboard lock tone" "caps lock tone editor")
    ("Explain this item" "Feedback for this item")
    ("Recent feedback" "Recent aural feedback")
    ("Unicode exceptions, replacements and names"
     "Legacy Unicode replacements and names" "untouched charsets"
     "character sets left unchanged" "tts-unicode-untouched-charsets")
    ("Toggle header line in current buffer" "header-line" "buffer header")
    ("Notmuch MIME inspection limits" "Notmuch MIME depth limit" "Notmuch MIME node limit" "MIME nodes"
     "attachment inspection" "emacsvox-notmuch-mime-depth-limit"
     "emacsvox-notmuch-mime-node-limit"))
  "Additional search terms for settings, displayed under their original labels.")

(defun emacsvox-settings--entry-available-p (entry)
  "Whether ENTRY belongs to core settings or an already loaded integration."
  (if (eq (nth 1 entry) 'emacsvox-settings-integrations)
      (progn
        (require 'emacsvox-settings-integrations)
        (let ((kind (car (rassq (nth 2 entry) emacsvox-settings-integrations--menus))))
          (or (null kind) (emacsvox-settings-integrations--loaded-p kind))))
    t))

(defun emacsvox-settings--open (entry)
  "Open settings ENTRY with the current captured source and scope."
  (let* ((context (emacsvox-aural-menu--context))
         (command (nth 2 entry)))
    (unless (emacsvox-settings--entry-available-p entry)
      (user-error "Open this integration before changing its settings"))
    (emacsvox-aural-menu--source context)
    (require (nth 1 entry))
    ;; These entry functions capture an undo boundary without applying edits.
    ;; Search must establish it just as ordinary submenu entry does.
    (if (memq command '(emacsvox-settings-reading-repeats
                        emacsvox-settings-reading-columns emacsvox-settings-reading-chunks))
        (funcall command)
      (transient-setup command nil nil :scope
                       (if (memq command '(emacsvox-indentation emacsvox-indentation-tone))
                           (plist-get context :settings) context)))
    (transient--show)
    (with-selected-window transient--window
      (transient--goto-button
       (cl-find (nth 3 entry) transient--suffixes
                :key (lambda (suffix) (oref suffix key)) :test #'equal)))))
(defun emacsvox-settings--terminal-aliases (label)
  "Find LABEL under each terminal name and any available editor profiles."
  (let ((topics (list (string-remove-prefix "Terminal " label))))
    (when (equal label "Terminal application profile")
      (require 'emacsvox-terminal-catalogue)
      (dolist (choice (emacsvox-terminal--profile-choices))
        (push (concat (caddr choice) " profile") topics)))
    (cl-loop for name in '("Term" "EAT" "Ghostel" "Term, EAT and Ghostel")
             append (mapcar (lambda (topic) (concat name " " topic)) topics))))

(defun emacsvox-settings--aliases-for (entries)
  "Include terminal and application names when ENTRIES offers their settings."
  (let ((aliases emacsvox-settings--search-aliases))
    (dolist (entry entries aliases)
      (when (eq (nth 2 entry) 'emacsvox-settings-integrations--eat)
        (let ((label (car entry)))
          (push (cons label (append (emacsvox-settings--terminal-aliases label)
                                    (cdr (assoc label aliases))))
                aliases))))))

(defun emacsvox-settings--find (prompt entries)
  "Read a destination from ENTRIES with PROMPT, then focus its control."
  (setq entries (seq-filter #'emacsvox-settings--entry-available-p entries))
  (emacsvox-settings--open
   (assoc (emacsvox-transient--read #'emacsvox-aural-ui--read-choice
                                   prompt entries (emacsvox-settings--aliases-for entries))
          entries)))

;;;###autoload
(defun emacsvox-settings-search ()
  "Find a focused setting and select its control without activating it."
  (interactive)
  (emacsvox-settings--find "Emacsvox setting: " emacsvox-settings--destinations))

;;;###autoload
(defun emacsvox-settings-search-actions ()
  "Find an action and select its focused-menu control without activating it.
Match partial names without case sensitivity.  RET accepts a search result;
another RET activates its control.  q returns to the menu where you searched."
  (interactive)
  (emacsvox-settings--find "Emacsvox action: " emacsvox-settings--actions))
(defun emacsvox-settings--speech ()
  "Open speech settings for this buffer." (interactive)
  (emacsvox-settings--open (assoc "Speech rate" emacsvox-settings--destinations)))
(defun emacsvox-settings--indentation ()
  "Open indentation for this buffer." (interactive)
  (emacsvox-settings--open (assoc "Indentation presentation" emacsvox-settings--destinations)))
(defun emacsvox-settings--interaction ()
  "Open typing and interaction for this buffer." (interactive)
  (emacsvox-settings--open (assoc "Character echo" emacsvox-settings--destinations)))
(defun emacsvox-settings--capitalization ()
  "Open capitalization for this buffer." (interactive)
  (emacsvox-settings--open (assoc "Capitalisation indication and camel case" emacsvox-settings--destinations)))
(defun emacsvox-settings--mode-group ()
  "Return the captured source mode's actual Customize group, if known."
  (with-current-buffer (emacsvox-aural-menu--source (emacsvox-aural-menu--context))
    (custom-group-of-mode major-mode)))
(defun emacsvox-settings--custom-quit ()
  "Use Customize's normal finish action, then return to the originating menu."
  (interactive)
  (let ((return emacsvox-aural-ui--return-function))
    (Custom-buffer-done)
    (when return (funcall return))))
(defun emacsvox-settings--custom (group command)
  "Open Customize GROUP and return to menu suffix COMMAND with q."
  (emacsvox-aural-menu--open-browser
   (lambda ()
     (customize-group group)
     (let ((buffer (window-buffer (selected-window))))
       (with-current-buffer buffer
         (use-local-map (copy-keymap (current-local-map)))
         (local-set-key (kbd "q") #'emacsvox-settings--custom-quit))
       buffer)) command))
(defun emacsvox-settings--mode ()
  "Open the captured major mode's Customize group."
  (interactive)
  (emacsvox-settings--custom
   (or (emacsvox-settings--mode-group) (user-error "This mode has no known Customize group"))
   'emacsvox-settings--mode))
(defun emacsvox-settings--advanced ()
  "Open the complete Emacsvox Customize group."
  (interactive)
  (emacsvox-settings--custom 'emacsvox 'emacsvox-settings--advanced))
(defun emacsvox-settings--buffer-title ()
  "Describe the captured buffer and its major mode."
  (let ((source (emacsvox-aural-menu--source (emacsvox-aural-menu--context))))
    (format "Settings for %s (%s)"
            (emacsvox-aural--spoken-buffer-name source)
            (buffer-local-value 'major-mode source))))
;;;###autoload
(transient-define-prefix emacsvox-settings-buffer ()
  "Find settings relevant to the captured source buffer."
  [:description emacsvox-settings--buffer-title
   ("s" "Speech rate and punctuation" emacsvox-settings--speech :transient transient--do-stack)
   ("i" "Indentation" emacsvox-settings--indentation :transient transient--do-stack)
   ("t" "Typing, point, and interaction" emacsvox-settings--interaction :transient transient--do-stack)
   ("c" "Capitalisation" emacsvox-settings--capitalization :transient transient--do-stack)
   ("d" "Changed settings and drafts" emacsvox-settings-changes :transient transient--do-suspend)
   ("j" "Integration speech settings" emacsvox-settings-integrations :transient transient--do-stack)
   ("m" "Major-mode settings (Customize)" emacsvox-settings--mode :inapt-if-not emacsvox-settings--mode-group :transient transient--do-suspend)]
  ["Discover more"
   ("/" "Find an Emacsvox setting" emacsvox-settings-search :transient transient--do-stack)
   ("a" "Find an action" emacsvox-settings-search-actions :transient transient--do-suspend)
   ("A" "Advanced Emacsvox settings (Customize)" emacsvox-settings--advanced :transient transient--do-suspend)
   ("q" "Back" transient-quit-one)
   ("C-q" "Close all menus" transient-quit-all)]
  (interactive)
  (let ((context (copy-sequence (emacsvox-aural-menu--context))))
    ;; Buffer discovery starts locally without changing the parent's scope flag.
    (setq context (plist-put context :settings
                             (cons (emacsvox-aural-menu--source context) nil)))
    (transient-setup 'emacsvox-settings-buffer nil nil :scope context)))
(provide 'emacsvox-settings)
;;; emacsvox-settings.el ends here
