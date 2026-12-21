;;; emacsvox-sounds.el --- auditory icons  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs, auditory icons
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
;; This module provides the interface for generating auditory icons.
;;  It also defines sound themes for auditory icons.
;; @subsection Design goal:
;;
;; @itemize
;; @item   Auditory icons should be used to
;; provide additional feedback, not as a gimmick.
;; @item   The Emacsvox interface
;; should be usable at all times with the icons turned off.
;; @item  Command @code{emacsvox-toggle-icons} toggles the
;; use of auditory icons. This flag is buffer-local; use an
;; interactive prefix argosy @code{C-u} to toggle auditory icons on/off
;; globally.
;; @item  Use @code{setq-default emacsvox-use-icons nil)} to turn
;; auditory icons  off at startup; default is to use auditory icons globally.
;; @item   General principle for using auditory icons:
;; @enumerate
;; @item Convey information about events taking place in parallel.
;;@item  For instance, if making a selection automatically moves the current
;; focus to the next choice, We speak the next choice, while
;; indicating the fact that something was selected with an auditory
;; icon.
;; @item Speed up task completion --- auditory icons take less time than
;; the accompanying spoken feedback.
;; @end enumerate
;; @item This module provides  a mapping between names in the elisp
;; world and actual sound files.
;; @item icon names are symbols,
;; sound files  are strings ---  fully-qualified file-names.
;; @item Modules that  use auditory icons
;;  use icon names and not  actual file names.
;; @item Icons are played either using a local player, or by sending
;; appropriate commands to the speech server (local or cloud).
;; @item  This is determined by the value of @code{emacsvox-play-program}.
;; @item As of
;; Emacsvox 13.0, this module defines a sound-pack architecture for
;; auditory icons.  Bundled packs live below @file{sounds/packs/}; personal
;; packs live below @file{~/.emacsvox/sounds/packs/} by default.
;; @item The bundled packs are @code{chimes} and @code{3d}.  Additional
;; pack directories containing @file{button.ogg}, or a data-only
;; @file{emacsvox-sound-pack.el} manifest, are discovered dynamically.
;; @item Contrast this with @code{prompts} --- they  dont belong to any theme.
;; @end itemize
;; @subsection Designing Auditory Icons
;; Here are some notes on what I have learnt while designing and using
;; auditory icons over the years:
;; @enumerate
;;@item  Auditory icons should be short  --- use command @code{soxi} or
;; @code{;} in a dired buffer to see duration of a sound file. Use
;; the bundled themes as a guide.
;; @item Sounds have many properties, eg: duration, gain, pitch, at
;; the basic level.
;;@item  Even more important is the nature of the sound and what it sounds
;; like in the context of the overall speech output  where that sound is used.
;; @item This is why  the gain of icons  @strong{should never be} normalized in
;; my view---  tuning icons is as complex as picking
;; colors from  a color palette.
;; @item The included themes have been optimized over years of use and
;; are primarily tuned for using with headphones.
;; @end enumerate
;; If @code{emacsvox-play-program} is set to @code{nil},
;; we serve icons, otherwise play
;;them using a local player.
;;; Code:
;;  required modules

(eval-when-compile (require 'cl-lib))

(defvar emacsvox-sounds-dir
  (eval-when-compile
    (expand-file-name
     "../../sounds/"
     (file-name-directory
      (or load-file-name byte-compile-current-file buffer-file-name))))
  "Auditory icons directory.
Normally defined by `emacsvox-preamble'; this fallback also lets the
sound library load independently during native compilation.")

(defvar sox-play (executable-find "play")
  "Location of the SoX play command.
Normally defined by `emacsvox-preamble'; this fallback also lets the
sound library load independently during native compilation.")

(require 'emacsvox-aural-resources)
(emacsvox-aural-register-bundled-resources emacsvox-sounds-dir)
(require 'emacsvox-aural-schemes)
(require 'emacsvox-aural-transport)

(defvar tts-speaker-process)
(defvar tts-program)

;;;   Auditory Icons:

(defvar-local emacsvox-use-icons t
  "Turn on auditory icons.
Use `emacsvox-toggle-icons' bound to
\\[emacsvox-toggle-icons].")

(defun emacsvox-toggle-icons (&optional prefix)
  "Toggle use of auditory icons.
Optional interactive PREFIX arg toggles global value."
  (interactive "P")
  
  (setq  emacsvox-use-icons (not emacsvox-use-icons))
  (when prefix (setq-default emacsvox-use-icons emacsvox-use-icons))
  (when (called-interactively-p 'interactive)
    (message "Turned %s auditory icons %s"
             (if emacsvox-use-icons  'on 'off)
             (if prefix "" "locally"))
    (when emacsvox-use-icons (emacsvox-icon 'on))))

(defun emacsvox-icon (icon)
  "Produce an auditory ICON."
  (emacsvox-aural-present-legacy-icon icon))
;;;  emacsvox-prompts:

(defvar emacsvox-prompts-dir
  (expand-file-name "prompts" emacsvox-sounds-dir)
  "Where pre-defined prompt files are located.")

(defun emacsvox-sounds-cache-prompts ()
  "Populate sounds cache with prompts"
  (emacsvox-sounds-cache-rebuild emacsvox-prompts-dir))

;;; Sounds Cache:

(defvar emacsvox-sounds-cache (make-hash-table)
  "Cache sound file names.
Key is a sound-name --- a symbol.
Value is a string, a fully qualified filename. ")

(defsubst emacsvox-sounds-cache-put (sound file)
  "Map  sound to file."
  
  (puthash sound file emacsvox-sounds-cache))

(defsubst emacsvox-sounds-cache-get (sound )
  "Return file that is mapped to sound."
  
  (gethash sound emacsvox-sounds-cache ; or default to button
           (gethash 'button emacsvox-sounds-cache)))

(defun emacsvox-sounds-resource (icon)
  "Return  resource, either a fully qualified file name or an
icon-name, as string."
  
  (let ((f (emacsvox-sounds-cache-get icon)))
    (cond
     ((null emacsvox-play-program) f)
     ((string= emacsvox-play-program emacsvox-pactl) ; pactl->sample-name
      (if (gethash icon emacsvox-sounds-cache) (symbol-name icon)
        "button"))
                                        ; sox-play -> filename
     (t f))))

;;; Sound packs

(defvar emacsvox-sounds-current-theme
  (expand-file-name "packs/chimes/" emacsvox-sounds-dir)
  "Current theme for  icons, a fully-qualified directory. ")

(defconst emacsvox-pactl (executable-find "pactl") "PaCtl Executable.")

(defvar emacsvox-sounds-owned-samples (make-hash-table :test #'equal)
  "Pulse/PipeWire samples uploaded and therefore owned by Emacsvox.

Keys are sample identifiers and values are their concrete resource paths.")

(define-error 'emacsvox-sounds--sample-error
  "Could not upload Pulse/PipeWire sample")

(defun emacsvox-sounds--release-sample (sample-id)
  "Forget owned SAMPLE-ID and finish its removal before reusing the name."
  (remhash sample-id emacsvox-sounds-owned-samples)
  (when emacsvox-pactl
    (ignore-error file-error
      (call-process emacsvox-pactl nil nil nil "remove-sample" sample-id))))

(defun emacsvox-sounds-ensure-sample (resource sample-id)
  "Ensure RESOURCE is uploaded to Pulse/PipeWire as SAMPLE-ID."
  (unless emacsvox-pactl
    (error "Pulse/PipeWire sample playback is unavailable"))
  (let ((existing
         (gethash sample-id emacsvox-sounds-owned-samples)))
    (unless (equal existing resource)
      (when existing
        (emacsvox-sounds--release-sample sample-id))
      ;; Playback needs the sample and only a completed upload has a status.
      (let ((status
             (call-process
              emacsvox-pactl nil nil nil
              "upload-sample" resource sample-id)))
        (unless (and (integerp status) (zerop status))
          (signal 'emacsvox-sounds--sample-error (list sample-id resource)))
        ;; Identify this upload even if a later one uses the same path.
        (puthash sample-id (copy-sequence resource)
                 emacsvox-sounds-owned-samples))))
  sample-id)

(defun emacsvox-sounds-release-samples (&optional keep)
  "Unload owned Pulse/PipeWire samples except identifiers in KEEP."
  (let (remove)
    (maphash
     (lambda (sample-id _resource)
       (unless (member sample-id keep)
         (push sample-id remove)))
     emacsvox-sounds-owned-samples)
    (dolist (sample-id remove)
      (emacsvox-sounds--release-sample sample-id)))
  t)

(add-hook 'kill-emacs-hook #'emacsvox-sounds-release-samples)

;; Called when  selecting themes.
(defun emacsvox-sounds-cache-rebuild (dir)
  "Rebuild sound cache for `dir', a directory containing sound files.
It is called  to cache sounds in our theme and prompts directories."
  (when (file-exists-p dir)
    (cl-loop
     for f in (directory-files dir 'full "\\.ogg$") do
     (emacsvox-sounds-cache-put (intern (file-name-base f)) f))))

(defun emacsvox-sounds-cache-install-fallbacks ()
  "Populate registered cue aliases and fallbacks in the current cache."
  (maphash
   (lambda (cue _record)
     (unless (gethash cue emacsvox-sounds-cache)
       (when-let* ((resource
                    (emacsvox-aural--resolve-cue-in-assets
                     cue emacsvox-sounds-cache)))
         (puthash cue resource emacsvox-sounds-cache))))
   emacsvox-aural-cue-registry))

(defsubst ems--upload-pulse-samples ()
  "Upload samples to Pulse"
  (cl-loop
   for k being the hash-keys of emacsvox-sounds-cache
   using (hash-values v) do
   (let* ((sample-id (symbol-name k))
          (status
           (call-process emacsvox-pactl nil 0 nil
                         "upload-sample" v sample-id)))
     (when (and (integerp status) (zerop status))
       (puthash
        sample-id v emacsvox-sounds-owned-samples)))))

(defsubst ems--samples-not-loaded-p (sample &rest others)
  "Return non-nil when a working server lacks SAMPLE or any of OTHERS."
  (with-temp-buffer
    (when (eq 0 (ignore-error file-error
                  (call-process emacsvox-pactl nil t nil
                                "list" "short" "samples")))
      ;; The short list gives the index and name in the first two columns.
      (let ((loaded (cl-loop for line in (split-string (buffer-string) "\n" t)
                             collect (cadr (split-string line "\t")))))
        (cl-some (lambda (name) (not (member name loaded)))
                 (cons sample others))))))

(defvar emacsvox-sounds-current-pack 'chimes
  "Registered resource pack supplying the current auditory cues.

The value is nil when a compatibility caller selects an unregistered
directory.")

(defvar emacsvox-sounds--silent-theme-selection nil
  "Non-nil suppresses theme-selection notification and confirmation feedback.")

(defun emacsvox-sounds--fallback-resource-pack ()
  "Return the best registered sound pack after a selected pack disappears."
  (let ((scheme-pack
         (condition-case nil
             (emacsvox-aural-effective-scheme-provider 'resource-pack)
           (error nil))))
    (cond
     ((and
       scheme-pack
       (emacsvox-aural-resource-pack scheme-pack)
       (eq
        (emacsvox-aural-resource-pack-kind
         (emacsvox-aural-resource-pack scheme-pack))
        'sound))
      scheme-pack)
     ((and
       (emacsvox-aural-resource-pack 'chimes)
       (eq
        (emacsvox-aural-resource-pack-kind
         (emacsvox-aural-resource-pack 'chimes))
        'sound))
      'chimes))))

(defun emacsvox-sounds-refresh-resource-providers (&rest _providers)
  "Refresh cached assets after sound-pack or module-overlay changes."
  (let ((previous emacsvox-sounds-current-pack))
    (when previous
      (when
          (not
           (emacsvox-aural-resource-pack emacsvox-sounds-current-pack))
        (setq emacsvox-sounds-current-pack
              (emacsvox-sounds--fallback-resource-pack))
        (setq
         emacsvox-sounds-current-theme
         (and
          emacsvox-sounds-current-pack
          (emacsvox-aural-resource-pack-directory
           (emacsvox-aural-resource-pack emacsvox-sounds-current-pack)))))
      (when (not (eq previous emacsvox-sounds-current-pack))
        (emacsvox-sounds-release-samples))
      (clrhash emacsvox-sounds-cache)
      (when
          (and
           emacsvox-sounds-current-pack
           (emacsvox-aural-resource-pack emacsvox-sounds-current-pack))
        (maphash
         #'emacsvox-sounds-cache-put
         (emacsvox-aural-effective-assets emacsvox-sounds-current-pack t)))
      (emacsvox-sounds-cache-install-fallbacks)
      (when
          (and
           (not (eq previous emacsvox-sounds-current-pack))
           emacsvox-play-program
           emacsvox-pactl
           (string= emacsvox-play-program emacsvox-pactl))
        (ems--upload-pulse-samples))
      (when
          (and
           (not (eq previous emacsvox-sounds-current-pack))
           (fboundp 'emacsvox-aural-configuration-changed))
        (emacsvox-aural-configuration-changed 'sound-pack))))
  emacsvox-sounds-cache)

(add-hook
 'emacsvox-aural-resource-overlays-changed-hook
 #'emacsvox-sounds-refresh-resource-providers)

(add-hook
 'emacsvox-aural-resource-packs-changed-hook
 #'emacsvox-sounds-refresh-resource-providers)

(defun emacsvox-sounds--pack-for-theme (theme)
  "Return the registered sound pack selected by THEME, or nil."
  (cond
   ((and (symbolp theme)
         (emacsvox-aural-resource-pack theme)
         (eq
          (emacsvox-aural-resource-pack-kind
           (emacsvox-aural-resource-pack theme))
          'sound))
    theme)
   ((stringp theme)
    (let ((named (intern-soft theme)))
      (or
       (and named
            (emacsvox-aural-resource-pack named)
            (eq
             (emacsvox-aural-resource-pack-kind
              (emacsvox-aural-resource-pack named))
             'sound)
            named)
       (let ((expanded (directory-file-name (expand-file-name theme)))
             found)
         (maphash
          (lambda (id pack)
            (when
                (and
                 (eq (emacsvox-aural-resource-pack-kind pack) 'sound)
                 (equal
                  expanded
                  (directory-file-name
                   (emacsvox-aural-resource-pack-directory pack))))
              (setq found id)))
          emacsvox-aural-resource-pack-registry)
         found))))))

(defun emacsvox-sounds-select-theme (&optional theme)
  "Select registered resource pack or compatibility directory THEME."
  (interactive
   (list
    (intern
     (completing-read
      "Theme: "
      (emacsvox-aural-resource-pack-candidates 'sound)
      nil 'must-match nil nil "chimes"))))
  (setq theme (or theme 'chimes))
  (emacsvox-aural-refresh-discovered-resource-packs)
  (let* ((pack-id (emacsvox-sounds--pack-for-theme theme))
         (theme-directory
          (if pack-id
              (emacsvox-aural-resource-pack-directory
               (emacsvox-aural-resource-pack pack-id))
            (expand-file-name theme))))
    (emacsvox-sounds-release-samples)
    (clrhash emacsvox-sounds-cache)
    (cond
     (pack-id
      (when (emacsvox-aural-resource-pack 'prompts)
        (emacsvox-aural-refresh-resource-pack 'prompts))
      (emacsvox-aural-refresh-resource-pack pack-id)
      ;; Refresh hooks may have rebuilt the previously active pack.
      (clrhash emacsvox-sounds-cache)
      (maphash
       #'emacsvox-sounds-cache-put
       (emacsvox-aural-effective-assets pack-id t)))
     (t
      (emacsvox-sounds-cache-prompts)
      (emacsvox-sounds-cache-rebuild theme-directory)))
    (emacsvox-sounds-cache-install-fallbacks)
    (when (and emacsvox-play-program emacsvox-pactl
               (string= emacsvox-play-program emacsvox-pactl)
               (or (called-interactively-p 'interactive)
                   (ems--samples-not-loaded-p "item" "waking-up")))
      (ems--upload-pulse-samples))
    (setq
     emacsvox-sounds-current-pack pack-id
     emacsvox-sounds-current-theme theme-directory)
    (when
        (and
         (not emacsvox-sounds--silent-theme-selection)
         (fboundp 'emacsvox-aural-configuration-changed))
      (emacsvox-aural-configuration-changed 'sound-pack))
    (unless emacsvox-sounds--silent-theme-selection
      (emacsvox-icon 'button))))

(defvar ems--play-args nil
  "Arguments passed to play program.
Automatically Set when the player is selected, do not set by hand.")

(defcustom emacsvox-play-program
  emacsvox-pactl
  "Local player for immediate auditory icons.
With nil the speech server plays the icons.  Omnivox uses that route.
Other setups default to PulseAudio or PipeWire when pactl is installed
and to the speech server otherwise.  You can select SoX explicitly."
  :type
  `(choice
    (const :tag "Speech server" nil)
    ,@(when emacsvox-pactl `((const :tag "PulseAudio or PipeWire" ,emacsvox-pactl)))
    ,@(when sox-play `((const :tag "SoX" ,sox-play))))
  :set
  #'(lambda(sym val)
      (set-default sym val)
      (cond; only 3 valid states:
       ((null val) (setq ems--play-args nil)) ; serve icons
       ((string= emacsvox-pactl val) (setq ems--play-args "play-sample"))
       ((string= sox-play val) (setq ems--play-args "-q"))))
  :group 'emacsvox)

;;; Implementation: emacsvox-icon methods

(defun emacsvox-sounds--tcl-word (value)
  "Return string VALUE encoded as one double-quoted Tcl word."
  (unless (stringp value)
    (error "Tcl resource argument must be a string: %S" value))
  (when (string-match-p "\0" value)
    (error "Tcl resource argument cannot contain NUL"))
  (concat
   "\""
   (mapconcat
    (lambda (character)
      (pcase character
        (?\\ "\\\\")
        (?\" "\\\"")
        (?$ "\\$")
        (?\[ "\\[")
        (?\n "\\n")
        (?\r "\\r")
        (?\t "\\t")
        ((pred (lambda (value) (< value 32)))
         (format "\\u%04x" character))
        (_ (char-to-string character))))
    value "")
   "\""))

(defun emacsvox-queue-resource (resource)
  "Queue concrete auditory RESOURCE on the ordered speech stream."
  (emacsvox-aural--delivery-send-typed
   tts-speaker-process
   (format "a %s\n" (emacsvox-sounds--tcl-word
                      (omnivox-remote-resource resource))) 'queue))

(defun emacsvox-sounds-spatial-capability ()
  "Return the selected local cue player's spatial capability."
  (if
      (and
       emacsvox-play-program
       sox-play
       (equal emacsvox-play-program sox-play))
      'stereo
    'centered))

(defconst emacsvox-sounds--launch-ordered-cue-servers
  '("dtk-exp" "dtk-soft" "espeak" "outloud"
    "windows-dtk" "windows-outloud")
  "Servers whose queued cue player starts before following speech.")

(defun emacsvox-sounds-queued-cue-capabilities (&optional server player)
  "Return declared queued-cue capabilities for SERVER and PLAYER.

SERVER defaults to `tts-program'.  PLAYER defaults to `EMACSVOX_PLAY', or
the generic server default, paplay.  The descriptor concerns cues inside a
speech-server transaction, not standalone cues played directly by Emacs.

An unobserved completion means that dispatch does not report when audio ends;
it must not be treated as successful playback completion."
  (let* ((server
          (file-name-nondirectory
           (or server (and (boundp 'tts-program) tts-program) "")))
         (player (or player (getenv "EMACSVOX_PLAY") "/usr/bin/paplay"))
         (native-windows-player
          (and
           (member server '("windows-dtk" "windows-outloud"))
           (string= (file-name-nondirectory player) "windows-play"))))
    (cond
     (native-windows-player
      (list
       :server server :player player
       :ordering 'accepted-before-speech
       :overlap t
       :cancellation 'scoped
       :completion 'unobserved))
     ((member server emacsvox-sounds--launch-ordered-cue-servers)
      (list
       :server server :player player
       :ordering 'launch-before-speech
       :overlap t
       :cancellation 'unsupported
       :completion 'unobserved))
     (t
      (list
       :server server :player player
       :ordering 'unknown
       :overlap 'unknown
       :cancellation 'unknown
       :completion 'unknown)))))

(defun emacsvox-sounds--sox-balance-arguments (balance)
  "Return SoX effects implementing normalized stereo BALANCE.

The input is first normalized to two channels.  Balance then preserves the
near channel and attenuates the far channel without changing total ordering."
  (let* ((balance
          (emacsvox-aural-spatial-clamp balance))
         (left (if (> balance 0.0) (- 1.0 balance) 1.0))
         (right (if (< balance 0.0) (+ 1.0 balance) 1.0)))
    (list
     "channels" "2" "remix" "-m"
     (format "1v%.6f" left)
     (format "2v%.6f" right))))

(defun emacsvox-sounds--play-sample (resource sample-id)
  "Request playback of RESOURCE and forget a lost SAMPLE-ID."
  (emacsvox-sounds-ensure-sample resource sample-id)
  (let* ((owned emacsvox-sounds-owned-samples)
         (upload (gethash sample-id owned)))
    (make-process
     :name "Play" :buffer nil
     :command (list emacsvox-pactl "play-sample" sample-id)
     :sentinel
     (lambda (player _event)
       ;; A server restart loses samples. Reload on the next request
       ;; without replaying a stale cue or dropping a newer upload.
       (when (and (memq (process-status player) '(exit signal failed))
                  (not (zerop (process-exit-status player)))
                  (eq upload (gethash sample-id owned)))
         (remhash sample-id owned))))))

(defun emacsvox-sounds-play-concrete-cue
    (resource sample-id &optional balance)
  "Play concrete cue RESOURCE, using SAMPLE-ID for Pulse/PipeWire.

Apply normalized stereo BALANCE when the selected local player supports it."
  (let ((process-connection-type nil))
    (cond
     ((null emacsvox-play-program)
      (emacsvox-aural--delivery-send-typed
       tts-speaker-process
       (format "p %s\n" (emacsvox-sounds--tcl-word
                          (omnivox-remote-resource resource))) 'neutral))
     ((and
       emacsvox-pactl
       (string= emacsvox-play-program emacsvox-pactl))
      (emacsvox-sounds--play-sample resource sample-id))
     (t
      (apply
       #'start-process
       "Play" nil emacsvox-play-program
       (append
        (when ems--play-args (list ems--play-args))
        (list resource)
        (when
            (and
             (numberp balance)
             (not (zerop balance))
             (eq (emacsvox-sounds-spatial-capability) 'stereo))
          (emacsvox-sounds--sox-balance-arguments balance))))))))

;;;;   queue an auditory icon
(defun emacsvox-queue-icon (icon)
  "Queue auditory icon ICON.
Used by TTS layer to play icons that are found as text property
`auditory-icon' on text being spoken.
This is a private function and  might go away."
  (emacsvox-aural-queue-legacy-icon icon))

;;;;   serve an auditory icon
(defun emacsvox-serve-icon (icon)
  "Serve auditory icon ICON."
  
  (emacsvox-aural--delivery-send-typed
   tts-speaker-process
   (format
    "p %s\n"
    (emacsvox-sounds--tcl-word
     (omnivox-remote-resource (emacsvox-sounds-cache-get icon)))) 'neutral))

;;;;   Play an icon

(defun emacsvox-play-icon (icon)
  "Play ICON through the configured Emacsvox audio route.
When `emacsvox-play-program' is nil, the speech server plays the cue.
You can select a local player with that option."
  (emacsvox-aural-present-legacy-icon icon))

(provide  'emacsvox-sounds)

;;; emacsvox-sounds.el ends here
