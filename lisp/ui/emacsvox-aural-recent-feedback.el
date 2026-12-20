;;; emacsvox-aural-recent-feedback.el --- Browse frozen feedback -*- lexical-binding: t; -*-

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

;; Spoken browsing, replay, inspection, and remapping of bounded retained aural
;; presentations.

;;; Code:

(require 'cl-lib)
(require 'help-mode)
(require 'subr-x)
(require 'tabulated-list)
(require 'emacsvox-aural-history)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-tools)
(require 'emacsvox-aural-explanation)
(require 'emacsvox-aural-description)

(declare-function emacsvox-aural-change-feedback
                  "emacsvox-aural-change-feedback" (&optional record))
(declare-function emacsvox-aural-feedback-details
                  "emacsvox-aural-feedback-details" (record))
(declare-function emacsvox-speak-help "emacsvox-speak" ())
(declare-function tts-speak "tts-speak" (text))
(declare-function emacsvox-aural-replay--play "emacsvox-aural-replay"
                  (record &optional indices speech-action))

(defun emacsvox-aural-recent-feedback--record (&optional id)
  "Return the retained feedback record for optional row ID."
  (let ((id
         (or id
             (tabulated-list-get-id)
             (user-error "Move to a recent feedback row first"))))
    (or
     (cl-find
      id emacsvox-aural-presentation-history
      :key #'emacsvox-aural-presentation-record-id
      :test #'eql)
     (user-error
      "Feedback record %s has expired; press g to refresh" id))))

(defun emacsvox-aural-recent-feedback--actions (record)
  "Return the ordered before and after actions from RECORD."
  (emacsvox-aural-inspection--actions
   (emacsvox-aural-inspection--record-view record)))

(defun emacsvox-aural-recent-feedback--cues (record)
  "Return the concrete cue actions from RECORD."
  (emacsvox-aural-inspection--actions
   (emacsvox-aural-inspection--record-view record) 'cue))

(defun emacsvox-aural-recent-feedback--tones (record)
  "Return the concrete tone actions from RECORD."
  (emacsvox-aural-inspection--actions
   (emacsvox-aural-inspection--record-view record) 'tone))

(defun emacsvox-aural-recent-feedback--clean-text (text &optional width)
  "Return single-line TEXT, optionally truncated to WIDTH."
  (let ((text
         (string-trim
          (replace-regexp-in-string
           "[[:space:]\n\r]+" " " (or text "")))))
    (if (and width (> (string-width text) width))
        (truncate-string-to-width text width nil nil "...")
      text)))

(defun emacsvox-aural-recent-feedback--voiced-text (content &optional text)
  "Keep CONTENT's voice on TEXT for both interface and ordinary reading.
Interface commands use the frozen content.  Voice Lock reads the
voice request when reviewing a line or region of the same buffer."
  (let* ((text (or text (emacsvox-aural-concrete-content-text content) ""))
         (request (emacsvox-aural-concrete-content-voice-request content))
         (voice (if (emacsvox-aural-voice-inaudible-p request) 'inaudible
                  (unless (eq request 'default) request))))
    (propertize text 'emacsvox-aural-recent-feedback-voice content
                'personality (copy-tree voice))))

(defun emacsvox-aural-recent-feedback--content (record)
  "Return a concise description of RECORD's retained content preview."
  (let* ((view (emacsvox-aural-inspection--record-view record))
         (contents (emacsvox-aural-inspection--contents view))
         (spoken (cl-some #'emacsvox-aural-concrete-content-speak contents))
         (text
          (emacsvox-aural-recent-feedback--clean-text
           (mapconcat
            (lambda (content)
              ;; Keep text silenced by a rule available for inspection.
              ;; Respect explicit mutes even on a wholly silent entry.
              (if (or spoken (emacsvox-aural-voice-inaudible-p
                              (emacsvox-aural-concrete-content-voice-request content)))
                  (emacsvox-aural-recent-feedback--voiced-text content)
                (substring-no-properties
                 (or (emacsvox-aural-concrete-content-text content) ""))))
            contents
            "")
           72))
         (speech (emacsvox-aural-inspection--actions view 'speech)))
    (cond
     ((and spoken (not (string-empty-p text))) text)
     ((not (string-empty-p text))
      (format "Content suppressed: %s" text))
     (speech
      (format
       "Speech: %s"
       (mapconcat
        (lambda (action)
          (emacsvox-aural-recent-feedback--clean-text
           (emacsvox-aural-concrete-action-text action)))
        speech ", ")))
     ((emacsvox-aural-inspection--actions view 'cue) "Earcon only")
     ((emacsvox-aural-inspection--actions view 'tone)
      (format
       "Tone: %s"
       (mapconcat
        (lambda (action)
          (emacsvox-aural-humanize
           (emacsvox-aural-concrete-action-tone action)))
        (emacsvox-aural-inspection--actions view 'tone)
        ", ")))
     ((cl-some
       (lambda (action)
         (eq (emacsvox-aural-concrete-action-kind action) 'pause))
       (emacsvox-aural-inspection--actions view))
      "Pause only")
     (t "No audible output"))))

(defun emacsvox-aural-recent-feedback--voice (record)
  "Return a concise exact voice description for RECORD."
  (emacsvox-aural-inspection--voice-description
   (emacsvox-aural-inspection--record-view record)))

(defun emacsvox-aural-recent-feedback--cue-summary (record)
  "Return the ordered earcon names from RECORD."
  (if-let* ((cues (emacsvox-aural-recent-feedback--cues record)))
      (mapconcat
       (lambda (action)
         (emacsvox-aural-humanize
          (emacsvox-aural-concrete-action-cue action)))
       cues ", ")
    "none"))

(defun emacsvox-aural-recent-feedback--semantic-fallback-count (record)
  "Return the number of semantic fallback matches retained in RECORD."
  (cdr (emacsvox-aural-inspection--status-counts
        (emacsvox-aural-inspection--record-view record))))

(defun emacsvox-aural-recent-feedback--status (record)
  "Return fallback and degradation status for RECORD."
  (let* ((view (emacsvox-aural-inspection--record-view record))
         (counts (emacsvox-aural-inspection--status-counts view))
         (degradations (car counts))
         (fallbacks (cdr counts))
         parts)
    (when (> degradations 0)
      (push
       (format
        "%d %s"
        degradations
        (if (= degradations 1) "degradation" "degradations"))
       parts))
    (when (> fallbacks 0)
      (push
       (format
        "%d semantic %s"
        fallbacks
        (if (= fallbacks 1) "fallback" "fallbacks"))
       parts))
    (when
        (eq (emacsvox-aural-inspection--view-basis view) 'retained-preview)
      (push
       (format
        "preview %d of %d bytes"
        (string-bytes
         (or
          (emacsvox-aural-presentation-record-payload-preview record)
          ""))
        (emacsvox-aural-presentation-record-payload-byte-count record))
       parts))
    (if parts
        (string-join (nreverse parts) ", ")
      "ok")))

(defun emacsvox-aural-recent-feedback--speak (text)
  "Speak interface TEXT with retained content voices where annotated."
  (if (not (fboundp 'tts-speak))
      (message "%s" text)
    ;; Keep the recorded voices when presenting this review.  Replanning
    ;; the prepared string as a new submission would replace them.
    (let* ((id (cl-incf emacsvox-aural--submission-sequence))
           (context (copy-sequence
                     (or emacsvox-aural-submission-context
                         (emacsvox-aural-capture-context 'aural-tools 'navigation))))
           (prepared
            (emacsvox-aural-prepare-text
             text (or emacsvox-aural-submission-facts '(:role aural-interface))
             (plist-put context :presentation-transaction-id id)))
           (position 0))
      (while (< position (length text))
        (let* ((start position)
               (original (emacsvox-aural-concrete-plan-at start prepared))
               (limit (next-single-property-change
                       start emacsvox-aural-concrete-plan-property
                       prepared (length text))))
          (while (< position limit)
            (let* ((end (next-single-property-change
                         position 'emacsvox-aural-recent-feedback-voice
                         text limit))
                   (voice (get-text-property
                           position 'emacsvox-aural-recent-feedback-voice text))
                   (plan (copy-emacsvox-aural-concrete-plan original))
                   (content
                    (copy-emacsvox-aural-concrete-content
                     (or voice (emacsvox-aural-concrete-plan-content original)))))
              ;; Split neutral gaps as well as retained voices.  Each original
              ;; UI plan keeps its actions only at its real outer boundaries.
              (unless (= position start)
                (setf (emacsvox-aural-concrete-plan-before plan) nil
                      (emacsvox-aural-concrete-plan-object-start-p plan) nil)
                (remove-text-properties position end '(pause nil) prepared))
              (unless (= end limit)
                (setf (emacsvox-aural-concrete-plan-after plan) nil
                      (emacsvox-aural-concrete-plan-object-end-p plan) nil))
              (setf (emacsvox-aural-concrete-content-text content)
                    (substring-no-properties text position end)
                    (emacsvox-aural-concrete-plan-content plan) content)
              (put-text-property
               position end emacsvox-aural-concrete-plan-property plan prepared)
              (setq position end)))))
      (let ((emacsvox-aural--current-submission-id id))
        (emacsvox-aural-call-with-presentation-transaction
         id #'tts-speak prepared)))))

(defun emacsvox-aural-recent-feedback--entry (record)
  "Return a tabulated-list entry for RECORD."
  (let* ((plan (emacsvox-aural-presentation-record-plan record))
         (facts (emacsvox-aural-concrete-plan-facts plan))
         (context (emacsvox-aural-concrete-plan-context plan)))
    (list
     (emacsvox-aural-presentation-record-id record)
     (vector
      (emacsvox-aural-recent-feedback--content record)
      (emacsvox-aural-explanation-facts-description facts context)
      (emacsvox-aural-recent-feedback--clean-text
       (or
        (emacsvox-aural-presentation-record-source-buffer-name record)
        "unknown"))
      (emacsvox-aural-humanize
       (or (plist-get context :occasion) 'unknown))
      (emacsvox-aural-recent-feedback--voice record)
      (emacsvox-aural-recent-feedback--cue-summary record)
      (emacsvox-aural-recent-feedback--status record)
      (format-time-string
       "%H:%M:%S"
       (emacsvox-aural-presentation-record-queued-at record))))))

(defun emacsvox-aural-recent-feedback--entries ()
  "Return newest-first tabulated entries for retained feedback."
  (mapcar
   #'emacsvox-aural-recent-feedback--entry
   emacsvox-aural-presentation-history))

(defun emacsvox-aural-recent-feedback-refresh (&optional id)
  "Refresh recent feedback, preserving optional record ID."
  (interactive)
  (emacsvox-aural-ui-refresh-tabulated
   (lambda ()
     (setq
      tabulated-list-entries
      (emacsvox-aural-recent-feedback--entries)))
   id
   (when-let* ((record (car emacsvox-aural-presentation-history)))
     (emacsvox-aural-presentation-record-id record))))

(defun emacsvox-aural-recent-feedback--refresh-live ()
  "Refresh open feedback lists without selecting them or speaking a row."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'emacsvox-aural-recent-feedback-mode)
        (emacsvox-aural-recent-feedback-refresh))))
  (emacsvox-aural-ui-refresh-home-if-live))

(add-hook 'emacsvox-aural--history-limit-changed-hook
          #'emacsvox-aural-recent-feedback--refresh-live)

(defun emacsvox-aural-tools--speak-history-setting (text)
  "Speak history setting TEXT without recording that announcement."
  (let ((emacsvox-aural-submission-context
         (plist-put
          (emacsvox-aural-capture-context
           'aural-tools 'state-change)
          :history-recording-inhibited t)))
    (if (fboundp 'tts-speak)
        (tts-speak text)
      (message "%s" text)))
  text)

(defun emacsvox-aural-toggle-interface-history-recording ()
  "Toggle retention of presentations originating inside Aural interfaces."
  (interactive)
  (setq
   emacsvox-aural-history-record-interface-presentations
   (not emacsvox-aural-history-record-interface-presentations))
  (when (derived-mode-p 'emacsvox-aural-recent-feedback-mode)
    (emacsvox-aural-recent-feedback-refresh))
  (emacsvox-aural-ui-refresh-home-if-live)
  (emacsvox-aural-tools--speak-history-setting
   (format
    "Aural interface history recording %s"
    (if emacsvox-aural-history-record-interface-presentations
        "on"
      "off")))
  emacsvox-aural-history-record-interface-presentations)

(defun emacsvox-aural-set-history-limit (limit)
  "Set the retained presentation history LIMIT for this Emacs session.

LIMIT may be any natural number.  Zero disables history.  Lowering the limit
immediately discards the oldest excess records; increasing it affects future
recording.  Customize `emacsvox-aural-presentation-history-limit' to persist
the value across sessions."
  (interactive
   (list
    (read-number
     "Maximum retained aural presentations: "
     emacsvox-aural-presentation-history-limit)))
  (emacsvox-aural--set-history-limit 'emacsvox-aural-presentation-history-limit limit)
  (emacsvox-aural-tools--speak-history-setting
   (if (zerop limit)
       "Aural presentation history disabled"
     (format
      "Aural presentation history limit %d. Larger histories retain more spoken text in memory"
      limit)))
  limit)

(defun emacsvox-aural-recent-feedback-speak-current ()
  "Speak all useful fields for the feedback record at point."
  (interactive)
  (let* ((entry
          (or
           (tabulated-list-get-entry)
           (user-error "Move to a recent feedback row first")))
         (summary
          (format
           (concat
            "%s%s Object %s. Source %s. Occasion %s. Voice %s. "
            "Earcons %s. Status %s. Queued at %s.")
           (aref entry 0)
           (if (string-match-p (rx (any ".?!…") eos) (aref entry 0)) "" ".")
           (aref entry 1)
           (aref entry 2)
           (aref entry 3)
           (aref entry 4)
           (aref entry 5)
           (aref entry 6)
           (aref entry 7))))
    (emacsvox-aural-ui--speak-feedback
     (propertize summary
                 emacsvox-aural-facts-property '(:role aural-interface)
                 emacsvox-aural-object-property
                 (list 'recent-feedback (tabulated-list-get-id)))
     nil)
    summary))

(defun emacsvox-aural-recent-feedback-explain ()
  "Open a readable review of the retained feedback record at point."
  (interactive)
  (require 'emacsvox-aural-feedback-details)
  (emacsvox-aural-feedback-details (emacsvox-aural-recent-feedback--record)))

(defun emacsvox-aural-recent-feedback-replay ()
  "Replay the presentation at point using its recorded actual voices."
  (interactive)
  (require 'emacsvox-aural-replay)
  (let* ((record (emacsvox-aural-recent-feedback--record))
         (id (emacsvox-aural-presentation-record-id record)))
    (when
        (emacsvox-aural-presentation-record-effective-payload-truncated-p
         record)
      (user-error
       "Presentation %s retains only a %d-byte preview of %d bytes and cannot be replayed completely"
       id
       (string-bytes
        (or
         (emacsvox-aural-presentation-record-payload-preview record)
         ""))
       (emacsvox-aural-presentation-record-payload-byte-count record)))
    (let ((emacsvox-aural--history-recording-inhibited t))
      (emacsvox-aural-replay--play record))
    (emacsvox-aural-recent-feedback-refresh id)
    record))

(defun emacsvox-aural-recent-feedback-audition-cues ()
  "Audition only the exact earcons in the feedback record at point."
  (interactive)
  (let* ((record (emacsvox-aural-recent-feedback--record))
         (cues (emacsvox-aural-recent-feedback--cues record)))
    (unless cues
      (user-error "This feedback record contains no earcons"))
    (emacsvox-aural-preview-play-cues cues)
    (emacsvox-aural-preview-message
     "Auditioning %s"
     (emacsvox-aural-recent-feedback--cue-summary record))
    cues))

(defun emacsvox-aural-recent-feedback-remap-voice ()
  "Prepare a voice override from the frozen feedback record at point."
  (interactive)
  (emacsvox-aural-remap-voice-at-point
   (emacsvox-aural-recent-feedback--record)))

(defun emacsvox-aural-recent-feedback-remap-earcon ()
  "Prepare an earcon override from the frozen feedback record at point."
  (interactive)
  (emacsvox-aural-remap-earcon-at-point
   (emacsvox-aural-recent-feedback--record)))

(defun emacsvox-aural-recent-feedback-change ()
  "Guide a change using the explicitly selected frozen feedback record."
  (interactive)
  (require 'emacsvox-aural-change-feedback)
  (emacsvox-aural-change-feedback (emacsvox-aural-recent-feedback--record)))

(defun emacsvox-aural-recent-feedback-help ()
  "Display and speak recent aural feedback help."
  (interactive)
  (emacsvox-aural-ui-with-help-window
    (princ
     (concat
      "Recent Aural Feedback\n\n"
      "Each row is one bounded frozen presentation that was actually queued.\n"
      "Choose a row to replay, explain, or prepare a change to what you heard.\n"
      "Replay and explanation retain the frozen output.\n"
      "C opens a separate proposed change; its preview uses current rules.\n\n"
      "n or down next       p or up previous\n"
      "left/right column    . speak titled cell\n"
      "SPC speak record     RET or e open feedback details\n"
      "P replay all         c audition only its earcons\n"
      "r prepare voice remap from this record\n"
      "R replace, suppress, or restore one exact earcon\n"
      "i include/exclude Aural UI feedback\n"
      "L set retained history limit\n"
      "g refresh            h settings menu\n"
      "q quit\n")))
  (when (fboundp 'emacsvox-speak-help)
    (emacsvox-speak-help)))

(define-derived-mode
    emacsvox-aural-recent-feedback-mode
    emacsvox-aural-tabulated-mode
  "Aural-Feedback"
  "Spoken browser for bounded recently queued aural presentations."
  (emacsvox-aural-ui-configure-tabulated
   "recent aural feedback"
   #'emacsvox-aural-recent-feedback-speak-current
   #'emacsvox-aural-recent-feedback-refresh)
  (setq
   tabulated-list-format
   [("Content" 34 nil)
    ("Object" 32 nil)
    ("Source" 22 nil)
    ("Occasion" 14 nil)
    ("Voice" 18 nil)
    ("Earcons" 24 nil)
    ("Status" 24 nil)
    ("Time" 8 nil)])
  (setq tabulated-list-padding 2)
  (setq-local emacsvox-aural-ui-speech-function
              #'emacsvox-aural-recent-feedback--speak)
  (add-hook
   'tabulated-list-revert-hook
   #'emacsvox-aural-recent-feedback-refresh nil t)
  (tabulated-list-init-header))

(dolist
    (binding
     '(("RET" . emacsvox-aural-recent-feedback-explain)
       ("e" . emacsvox-aural-recent-feedback-explain)
       ("P" . emacsvox-aural-recent-feedback-replay)
       ("C" . emacsvox-aural-recent-feedback-change)
       ("c" . emacsvox-aural-recent-feedback-audition-cues)
       ("r" . emacsvox-aural-recent-feedback-remap-voice)
       ("R" . emacsvox-aural-recent-feedback-remap-earcon)
       ("i" . emacsvox-aural-toggle-interface-history-recording)
       ("L" . emacsvox-aural-set-history-limit)
       ("h" . emacsvox-aural-menu)
       ("?" . emacsvox-aural-recent-feedback-help)))
  (define-key
   emacsvox-aural-recent-feedback-mode-map
   (kbd (car binding))
   (cdr binding)))

;;;###autoload
(defun emacsvox-aural-list-recent-feedback (&optional source-buffer)
  "Open the spoken browser for bounded retained aural feedback.

SOURCE-BUFFER supplies the ordinary source to retain for navigation and
possible buffer-local remapping.  History itself contains only frozen data,
buffer names, and positions."
  (interactive)
  (unless emacsvox-aural-presentation-history
    (user-error
     "No recent aural feedback is retained; history limit is %s"
     emacsvox-aural-presentation-history-limit))
  (let* ((source
          (emacsvox-aural-inspection-remember-source-buffer
           (or source-buffer (current-buffer))))
         (buffer (get-buffer-create "*Recent Aural Feedback*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'emacsvox-aural-recent-feedback-mode)
        (emacsvox-aural-recent-feedback-mode))
      (emacsvox-aural-inspection-attach-source source)
      (emacsvox-aural-recent-feedback-refresh))
    (emacsvox-aural-ui-pop-to-buffer buffer)
    buffer))

(provide 'emacsvox-aural-recent-feedback)

;;; emacsvox-aural-recent-feedback.el ends here
