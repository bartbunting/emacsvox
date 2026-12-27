;;; omnivox-language.el --- Reading languages and preferred voices -*- lexical-binding: t; -*-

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

;; Freeze the reading buffer's policy before speech moves to a scratch buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tts-voice-api)

(declare-function custom-file "cus-edit" (&optional no-error))
(declare-function emacsvox-frame-speech-call "emacsvox-frame-speech" (endpoint function &rest args))
(declare-function emacsvox-aural--call-independent-callback "emacsvox-aural-transport" (function &rest arguments))
(declare-function tts-notify "tts-speak" (text &optional dont-log))
(declare-function tts--dispatch-owner-for "tts-lifecycle" (process identifier))
(declare-function tts--dispatch-enqueue "tts-lifecycle" (owner function arguments &optional terminal))
(declare-function tts--dispatch-owner-context "tts-lifecycle" (owner))

(defvar emacsvox-aural-submission-lane)
(defvar emacsvox-aural-submission-occasion)
(defvar emacsvox-aural-submission-context)
(defvar-local omnivox-language--last-notice nil)

(defcustom emacsvox-reading-language nil
  "Language tag for ordinary foreground reading with Omnivox.
Nil uses the usual palette.  A buffer can override or inherit this default."
  :type '(choice (const :tag "Use usual palette" nil) (string :tag "Language tag"))
  :group 'tts)

(defcustom emacsvox-language-voice-preferences nil
  "Ordered voice and language preferences for each requested reading language.
Each entry has the form (LANGUAGE ON-MISSING TIERS).  Each tier contains
(MATCHING TAG VOICES).  Omnivox tries the listed (ENGINE-ID VOICE-ID) pairs
in order, then other eligible voices matching that tier.  With MATCHING
set to range, fr also matches fr-CA.  ON-MISSING is usual or pause."
  :type '(repeat (list (string :tag "Requested language")
                       (choice (const :tag "Announce and use usual voice" usual)
                               (const :tag "Announce and pause" pause))
                       (repeat :tag "Tiers in priority order"
                               (list (choice (const exact) (const range))
                                     (string :tag "Language tag")
                                     (repeat :tag "Preferred voices in order"
                                             (list (string :tag "Engine ID")
                                                   (string :tag "Voice ID")))))))
  :group 'tts)

(defun omnivox-language--pronunciation-context (process)
  "Return the application command for a capable PROCESS on connect or reset.
The reading language travels separately with each foreground timeline."
  (when (and (processp process)
             (member "pronunciation_dictionaries_v1"
                     (plist-get (process-get process 'omnivox--control-capabilities) :features)))
    "tts_set_pronunciation_context emacs -\n"))

(defun omnivox-language--tag-p (tag)
  "Return non-nil for a supported nonempty language TAG."
  (let ((case-fold-search nil))
    (and (stringp tag) (<= (length tag) 64)
         (string-match-p "\\`[A-Za-z]\\{1,8\\}\\(?:-[A-Za-z0-9]\\{1,8\\}\\)*\\'" tag)
         (not (equal (car (split-string (downcase tag) "-")) "und")))))

(defun omnivox-language--wire-voice (pair)
  "Validate PAIR and copy its physical identity."
  (pcase-let ((`(,engine ,voice) pair))
    (unless (and (stringp engine) (string-match-p "\\`[a-zA-Z0-9_.-]\\{1,128\\}\\'" engine)
                 (stringp voice) (<= 1 (string-bytes voice) 4096)
                 (not (string-match-p "[[:cntrl:]]" voice)))
      (user-error "Invalid preferred voice %S" pair))
    (list :engine_id (substring-no-properties engine) :voice_id (substring-no-properties voice))))

(defun omnivox-language--request (tag)
  "Build an independent, bounded wire policy for TAG."
  (unless (omnivox-language--tag-p tag) (user-error "Invalid reading language %s" tag))
  (let* ((profile (assoc-string tag emacsvox-language-voice-preferences t))
         (missing (if profile (nth 1 profile) 'usual))
         (tiers (if profile (nth 2 profile)
                  (cons (list 'exact tag nil)
                        (unless (string-search "-" tag) (list (list 'range tag nil)))))))
    (unless (and (memq missing '(usual pause)) (<= 1 (length tiers) 16)
                 (<= (cl-loop for tier in tiers sum (length (nth 2 tier))) 32))
      (user-error "Choose one to 16 tiers, up to 32 preferred voices and a fallback action"))
    (list :requested (substring-no-properties tag) :on_missing (symbol-name missing)
          :tiers (vconcat
                  (cl-loop for (matching language voices) in tiers collect
                           (progn
                             (unless (and (memq matching '(exact range)) (omnivox-language--tag-p language))
                               (user-error "Invalid language tier for %s" tag))
                             (list :matching (symbol-name matching) :tag (substring-no-properties language)
                                   :voices (vconcat (mapcar #'omnivox-language--wire-voice voices)))))))))

(defun omnivox-language--capture (occasion)
  "Capture the current reading policy for foreground OCCASION."
  (when (and emacsvox-reading-language
             (not (eq occasion 'notification))
             (not (eq emacsvox-aural-submission-lane 'notification))
             (eq (plist-get (tts-voice-capabilities) :language-selection) 'logical-voices))
    (omnivox-language--request emacsvox-reading-language)))

(defun omnivox-language--tags ()
  "Collect saved and advertised languages for completion."
  (delete-dups
   (append (mapcar #'car emacsvox-language-voice-preferences)
           (cl-loop for engine in (plist-get (tts-voice-inventory) :engines) append
                    (cl-loop for v in (plist-get engine :voices)
                             for tag = (plist-get v :language)
                             when (omnivox-language--tag-p tag) collect tag)))))

(defun omnivox-language--read (prompt &optional initial)
  "Read a language tag using PROMPT and optional INITIAL input."
  (let ((tag (string-trim (completing-read prompt (omnivox-language--tags) nil nil initial))))
    (unless (or (string-empty-p tag) (omnivox-language--tag-p tag))
      (user-error "Enter a language tag such as fr or fr-CA"))
    tag))

;;;###autoload
(defun emacsvox-set-reading-language (language &optional global)
  "Set LANGUAGE for this buffer.  Empty input restores its inherited default.
With a prefix argument GLOBAL, save the default for ordinary reading."
  (interactive (list (omnivox-language--read
                      (if current-prefix-arg "Default reading language (empty for usual voice): "
                        "Buffer reading language (empty to inherit): "))
                     current-prefix-arg))
  (when (and language (string-empty-p language)) (setq language nil))
  (when language (omnivox-language--request language))
  (cond (global (customize-save-variable 'emacsvox-reading-language language))
        (language (setq-local emacsvox-reading-language language))
        (t (kill-local-variable 'emacsvox-reading-language)))
  (setq omnivox-language--last-notice nil)
  (message "%s reading language %s%s" (if global "Default" "Buffer")
           (or (if global (default-value 'emacsvox-reading-language) emacsvox-reading-language)
               "uses the usual voice")
           (if (and global (not (custom-file t))) " for this Emacs session" "")))

(defun omnivox-language--voice-choices (tag matching)
  "Return named physical voice choices matching TAG under MATCHING."
  (let ((case-fold-search t))
    (cl-loop for engine in (plist-get (tts-voice-inventory) :engines) append
             (cl-loop for v in (plist-get engine :voices)
                      for language = (plist-get v :language)
                      for id = (plist-get v :voice-id)
                      for engine-id = (plist-get engine :engine-id)
                      when (and (omnivox-language--tag-p language) id engine-id
                                (string-match-p (concat "\\`" (regexp-quote tag)
                                                        (if (eq matching 'range) "\\(?:-\\|\\'\\)" "\\'"))
                                                language))
                      collect (list (format "%s (%s, %s, %s)" (plist-get v :display-name)
                                            language engine-id id) engine-id id)))))

;;;###autoload
(defun emacsvox-edit-language-voices (language)
  "Replace the preferred voices, language tiers and fallback action for LANGUAGE.
Pick voices in priority order. Empty voice input finishes a tier. Quit with
C-g before choosing the fallback action to keep the previous settings."
  (interactive (list (omnivox-language--read "Edit preferences for language: " emacsvox-reading-language)))
  (unless (omnivox-language--tag-p language) (user-error "Choose a language first"))
  (let ((tag language) (original (copy-tree (assoc-string language emacsvox-language-voice-preferences t))) tiers)
    (while (not (string-empty-p tag))
      (let* ((matching (if (equal (completing-read
                                   (format "Match %s: " tag) '("Exact tag" "Include regional and script variants")
                                   nil t nil nil "Exact tag") "Exact tag") 'exact 'range))
             (choices (omnivox-language--voice-choices tag matching))
             voices name)
        (while (and choices
                    (not (string-empty-p
                          (setq name (completing-read "Prefer voice next (empty for any matching voice): "
                                                      choices nil t)))))
          (push (cdr (assoc name choices)) voices)
          (setq choices (assoc-delete-all name choices)))
        (push (list matching tag (nreverse voices)) tiers)
        (setq tag (omnivox-language--read "Next fallback language tier (empty to finish): "))))
    (let* ((missing (if (equal (completing-read "When these voices are unavailable: "
                                                '("Announce and use usual voice" "Announce and pause") nil t
                                                nil nil "Announce and use usual voice")
                               "Announce and pause") 'pause 'usual))
           (entry (list language missing (nreverse tiers)))
           (updated (cons entry (cl-remove language emacsvox-language-voice-preferences
                                           :key #'car :test #'string-equal-ignore-case))))
      (let ((current (assoc-string language emacsvox-language-voice-preferences t)))
        (unless (or (equal original current) (equal entry current))
          (user-error "Preferences for %s changed during editing. Reopen them to continue" language)))
      (let ((emacsvox-language-voice-preferences updated)) (omnivox-language--request language))
      (customize-save-variable 'emacsvox-language-voice-preferences updated)
      (message (if (custom-file t) "Saved voice preferences for %s"
                 "Using voice preferences for %s in this Emacs session") language))))

(defun omnivox-language--notify (source tag mode)
  "Explain the first fallback of MODE for TAG in SOURCE."
  (when (buffer-live-p source)
    (with-current-buffer source
      (when (and (stringp emacsvox-reading-language)
                 (string-equal-ignore-case tag emacsvox-reading-language)
                 (not (equal omnivox-language--last-notice (cons tag mode))))
        (setq omnivox-language--last-notice (cons tag mode))
        (let ((emacsvox-aural-submission-context nil)
              (emacsvox-aural-submission-occasion 'notification)
              (emacsvox-aural-submission-lane 'notification))
          (tts-notify
           (format (pcase mode
                     ('usual "No preferred voice for %s is available. Using the usual voice.")
                     ('pause "No preferred voice for %s is available. Reading paused.")
                     ('unsupported "This speech worker cannot select %s. Using the usual voice."))
                   tag)))))))

(defun omnivox-language--unsupported (context)
  "Apply the missing-language policy in CONTEXT on an older speech path."
  (when-let* ((request (plist-get context :reading-language))
              (tag (plist-get request :requested)))
    (if (equal (plist-get request :on_missing) "pause")
        (user-error "Reading paused. This speech worker cannot select %s" tag)
      (emacsvox-aural--call-independent-callback
       #'omnivox-language--notify (plist-get context :source-buffer) tag 'unsupported))))

(defun omnivox-language--handle-line (process line)
  "Deliver language feedback only to the dispatch owning LINE on PROCESS."
  (when (string-prefix-p "__EMACSVOX_LANGUAGE__ " line)
    (when (string-match "\\`__EMACSVOX_LANGUAGE__ \\([0-9]+\\) \\([a-zA-Z0-9-]+\\) \\(usual\\|pause\\)\\'" line)
      (let* ((id (string-to-number (match-string 1 line)))
             (tag (match-string 2 line)) (mode (if (equal (match-string 3 line) "usual") 'usual 'pause))
             (owner (tts--dispatch-owner-for process id))
             (context (and owner (tts--dispatch-owner-context owner))))
        (when (and context (equal tag (plist-get context :reading-language-tag)))
          (tts--dispatch-enqueue owner #'emacsvox-frame-speech-call
                                 (list (plist-get context :reading-language-endpoint)
                                       #'omnivox-language--notify (plist-get context :reading-language-source)
                                       tag mode)))))
    t))

(provide 'omnivox-language)
;;; omnivox-language.el ends here
