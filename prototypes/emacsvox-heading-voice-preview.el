;;; emacsvox-heading-voice-preview.el --- Compare spoken heading levels -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later
;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, multimedia
;; URL: https://github.com/bartbunting/emacsvox

;; This file is part of Emacsvox.  You may redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 2 of the License, or (at your option)
;; any later version.  See COPYING for details.

;;; Commentary:

;; Load this file in Emacsvox and run M-x emacsvox-heading-voice-preview.
;; Listen for three levels of nesting and the return to ordinary text.
;; Use a prefix argument to compare the same pitches with reverb.
;; Run M-x emacsvox-heading-depth-preview to hear all eight levels.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'emacsvox-aural-preview)
(require 'tts-voice-api)

(defconst emacsvox-heading-voice-preview--paul
  '(:kind exact :engine-id "dectalk" :voice-id "paul" :scope session))
(defconst emacsvox-heading-voice-preview--eloquence
  '(:kind exact :engine-id "eloquence" :voice-id "v2" :scope session))

(defconst emacsvox-heading-voice-preview--outline
  '("Project notes." "Installation." "Linux." "Package sources."
    "Local mirrors." "Signing keys." "Key rotation." "Recovery steps."))

(defun emacsvox-heading-voice-preview--heading (selector title pitch reverb)
  "Make a heading preview for SELECTOR with TITLE, PITCH and optional REVERB."
  (list :selector selector :text title :acss (list :average-pitch (/ pitch 9.0))
        :effects (and reverb '(:reverb 0.45))))

(defun emacsvox-heading-voice-preview--passage (selector label letter reverb)
  "Build the passage for SELECTOR with LABEL and comparison LETTER.
When REVERB is non-nil, apply reverb to each heading."
  (let ((body (list :selector selector :text "The installer checks for existing packages.")))
    (append
     (butlast (emacsvox-aural-preview-labelled-entry body label letter))
     (cl-loop for title in emacsvox-heading-voice-preview--outline
              for pitch from 6 to 8
              collect (emacsvox-heading-voice-preview--heading selector title pitch reverb))
     (list body))))

(defun emacsvox-heading-voice-preview (&optional reverb)
  "Compare three heading levels and body text on two physical voices.
With prefix argument REVERB, add reverb to the headings.
The comparison uses your speech rate and saves no settings."
  (interactive "P")
  (let ((entries
         (append
          (emacsvox-heading-voice-preview--passage
           emacsvox-heading-voice-preview--paul
           "DECtalk Perfect Paul" "A" reverb)
          (emacsvox-heading-voice-preview--passage
           emacsvox-heading-voice-preview--eloquence
           "Eloquence Adult Female One" "B" reverb))))
    (tts-preview-voices entries #'emacsvox-heading-voice-preview--report)))

(defun emacsvox-heading-voice-preview--report (result)
  "Announce a failed preview or missing cues in RESULT."
  (let* ((items (plist-get result :results))
         (failed (seq-find (lambda (item) (eq (plist-get item :status) 'failed)) items)))
    (cond
     ((eq (plist-get result :status) 'failed)
      (message "Heading preview failed. %s"
               (or (plist-get failed :message) (plist-get result :message)
                   "Check the speech backend.")))
     ((seq-some (lambda (item) (or (plist-get item :degraded-acss)
                                   (plist-get item :degraded-effects))) items)
      (message "The speech backend could not apply all heading cues.")))))

(defun emacsvox-heading-depth-preview (&optional eloquence)
  "Hear heading pitch rise in whole steps from 3 to 6, then half steps to 8.
Headings use 45% reverb.  The final sentence uses ordinary speech.
Use DECtalk Perfect Paul, or Eloquence Adult Female One with prefix ELOQUENCE."
  (interactive "P")
  (let ((selector (if eloquence emacsvox-heading-voice-preview--eloquence
                    emacsvox-heading-voice-preview--paul)))
    (tts-preview-voices
     (append
      (cl-loop for title in emacsvox-heading-voice-preview--outline
               for pitch in '(3 4 5 6 6.5 7 7.5 8)
               collect (emacsvox-heading-voice-preview--heading selector title pitch t))
      (list (list :selector selector :text "The installer checks for existing packages.")))
     #'emacsvox-heading-voice-preview--report)))

(defun emacsvox-heading-depth-cue-comparison (&optional eloquence)
  "Compare level numbers and a lower pitch pattern on an eight-level outline.
Use DECtalk Perfect Paul, or Eloquence Adult Female One with prefix ELOQUENCE."
  (interactive "P")
  (let ((selector (if eloquence emacsvox-heading-voice-preview--eloquence
                    emacsvox-heading-voice-preview--paul)))
    (tts-preview-voices
     (cl-loop for numbered in '(t nil) append
              (append
               (list (list :selector selector
                           :text (if numbered "Spoken level numbers." "Lower pitch pattern.")))
               (cl-loop for title in emacsvox-heading-voice-preview--outline
                        for level from 1
                        for pitch in (if numbered '(6 7 8 9 9 9 9 9) '(6 7 8 9 1 2 3 4))
                        collect (emacsvox-heading-voice-preview--heading
                                 selector
                                 (if (and numbered (> level 4))
                                     (format "Level %d. %s" level title)
                                   title)
                                 pitch t))
               (list (list :selector selector :text "The installer checks for existing packages."))))
     #'emacsvox-heading-voice-preview--report)))

(provide 'emacsvox-heading-voice-preview)
;;; emacsvox-heading-voice-preview.el ends here
