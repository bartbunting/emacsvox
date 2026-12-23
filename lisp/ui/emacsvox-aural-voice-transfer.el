;;; emacsvox-aural-voice-transfer.el --- Compare related speech presets -*- lexical-binding: t; -*-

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
;; Expand Fallbacks in the named voice editor and choose a US English
;; Eloquence, OpenEVV or Clarus voice.  Select Copy tuning to another
;; synthesiser.  Review the skipped settings and compare both voices before
;; adding the copy to the draft.  The copy shares the named voice's common
;; settings.  Its engine controls can be edited independently.

;;; Code:
(require 'emacsvox-aural-voice-editor)
(require 'omnivox-parameters)
(declare-function omnivox--native-tuning-supported-p "omnivox-voices" (process))

(defconst emacsvox-aural-voice-transfer--schemas
  '(("clarus" . "clarus.voice.v1") ("eloquence" . "eloquence.eci-units.v1")
    ("openevv" . "openevv.eci-units.v1")))

(defconst emacsvox-aural-voice-transfer--presets
  '(("v1" "en-us:adult-male-1") ("v2" "en-us:adult-female-1")
    ("v3" "en-us:child-1") ("v4" "en-us:adult-male-2")
    ("v5" "en-us:adult-male-3") ("v6" "en-us:adult-female-2" ambiguous)
    ("v7" "en-us:elderly-female-1") ("v8" "en-us:elderly-male-1" ambiguous))
  "OpenEVV and Clarus pairs.  Eloquence v6 and v8 have different identities.")

(defun emacsvox-aural-voice-transfer--preset (engine pair)
  "Return ENGINE's voice ID for PAIR."
  (if (equal engine "clarus") (cadr pair) (car pair)))

(defun emacsvox-aural-voice-transfer--targets (selector inventory)
  "List available target selectors for SELECTOR in INVENTORY.
An ambiguous source requires an explicit choice with no suggested match."
  (let* ((engine (plist-get selector :engine-id))
         (voice (pcase (plist-get selector :kind)
                  ('exact (plist-get selector :voice-id))
                  ('engine-default
                   (plist-get (tts--voice-preview-engine engine inventory) :default-voice-id))))
         (pair (cl-find voice emacsvox-aural-voice-transfer--presets :test #'equal
                        :key (lambda (p) (emacsvox-aural-voice-transfer--preset engine p))))
         targets)
    (unless (and pair (assoc engine emacsvox-aural-voice-transfer--schemas))
      (user-error "Choose a known US English preset first"))
    (dolist (item emacsvox-aural-voice-transfer--schemas)
      (let* ((target (car item))
             (manual (and (nth 2 pair) (member "eloquence" (list engine target)))))
        (unless (equal target engine)
          (dolist (candidate (if manual emacsvox-aural-voice-transfer--presets (list pair)))
            (let* ((id (emacsvox-aural-voice-transfer--preset target candidate))
                   (to (list :kind 'exact :scope 'local :engine-id target :voice-id id))
                   (found (ignore-errors (tts--resolve-voice-preview-selector to inventory))))
              (when found
                (push (cons (format "%s, %s (%s)%s" target
                                    (or (plist-get (plist-get found :voice) :display-name) id)
                                    id (if manual ", manual choice, no exact match" ""))
                            to) targets)))))))
    (nreverse targets)))

(defun emacsvox-aural-voice-transfer--parameter (from to key)
  "Translate known native KEY from FROM to TO without inferring units."
  (cond
   ((equal key (if (equal from "clarus") "head-size" "head_size"))
    (if (equal to "clarus") "head-size" "head_size"))
   ((member key '("roughness" "breathiness")) key)
   ((and (not (member "clarus" (list from to)))
         (member key '("gender" "pitch_baseline" "pitch_fluctuation" "speed" "volume"))) key)))

(defun emacsvox-aural-voice-transfer--proposal (snapshot source target catalogue)
  "Return an independent SNAPSHOT proposal from SOURCE for TARGET and CATALOGUE."
  (let* ((result (emacsvox-aural-voice-editing--keep
                  snapshot (list :selectors (list target)) 'physical 'fallback))
         (rows (emacsvox-aural-voice-editing--rows result))
         (row (car (last rows)))
         (from (plist-get (plist-get source :selector) :engine-id))
         (to (plist-get target :engine-id))
         (native (plist-get source :native))
         (schema (cdr (assoc to emacsvox-aural-voice-transfer--schemas)))
         (qualified (and (equal from (plist-get native :engine-id))
                         (equal (cdr (assoc from emacsvox-aural-voice-transfer--schemas))
                                (plist-get native :schema-id))
                         (equal to (plist-get catalogue :engine-id))
                         (equal (plist-get target :voice-id) (plist-get catalogue :voice-id))
                         (equal schema (plist-get (plist-get catalogue :identity) :schema_id))))
         (adjustments (copy-tree (plist-get source :adjustments)))
         copied skipped edits)
    (when (equal to "clarus")
      (dolist (key '(:stress :richness))
        (when (plist-member adjustments key)
          (push (substring (symbol-name key) 1) skipped)
          (cl-remf adjustments key))))
    (setf (plist-get row :adjustments) adjustments)
    (dolist (edit (plist-get native :parameters))
      (let* ((key (and qualified (emacsvox-aural-voice-transfer--parameter from to (car edit))))
             (descriptor (and key (cl-find key (plist-get catalogue :parameters) :test #'equal
                                           :key (lambda (d) (plist-get d :id)))))
             (type (plist-get descriptor :value_type))
             (value (plist-get (cdr edit) :value)))
        (if (and (omnivox-parameters--editable-p descriptor)
                 (equal (plist-get type :kind) "integer")
                 (or (eq (plist-get (cdr edit) :op) 'default)
                     (and (eq (plist-get (cdr edit) :op) 'set)
                          (omnivox-parameters--accepts-p type value))))
            (progn
              (push (cons key (copy-tree (cdr edit))) edits)
              (push (format "%s %s" (plist-get descriptor :label) (or value "default")) copied))
          (push (car edit) skipped))))
    (when edits
      (nconc row (list :native (list :engine-id to :schema-id schema :parameters (nreverse edits)))))
    (setq result (plist-put result :choices (emacsvox-aural-routing--validate-choices rows nil t)))
    (list :snapshot result :id (plist-get row :id) :copied (nreverse copied) :skipped (nreverse skipped))))

(defun emacsvox-aural-voice-transfer--current-p (review)
  "Check REVIEW against the current draft and speech inventory."
  (let ((process (plist-get review :process)))
    (and (eq review (emacsvox-aural-voice-editor--get :transfer))
         (= (plist-get review :revision)
            (emacsvox-aural-voice-draft-revision (emacsvox-aural-voice-editor--draft)))
         (eq process tts-speaker-process)
         (or (null process)
             (and (process-live-p process) (not (process-get process 'tts--speech-process-retiring))
                  (equal (plist-get review :epoch) (omnivox-parameters--epoch process)))))))

(defun emacsvox-aural-voice-transfer--cancel-request (review)
  "Detach REVIEW from discovery without cancelling other listeners."
  (when-let* ((timer (plist-get review :retry)))
    (cancel-timer timer))
  (when-let* ((waiter (plist-get review :waiter)))
    (omnivox-parameters--cancel waiter)))

(defun emacsvox-aural-voice-transfer--finish (review &optional accept)
  "Close REVIEW and optionally ACCEPT its fallback as one undoable edit."
  (unless (and (eq review (emacsvox-aural-voice-editor--get :transfer))
               (or (not accept) (and (plist-get review :proposal)
                                     (emacsvox-aural-voice-transfer--current-p review))))
    (user-error "The voice or speech connection changed. Start the copy again"))
  (emacsvox-aural-voice-transfer--cancel-request review)
  (emacsvox-aural-voice-editor-stop)
  (emacsvox-aural-voice-editor--put :transfer nil)
  (if accept
      (progn
        (emacsvox-aural-voice-editor--put :expanded t)
        (emacsvox-aural-voice-editor--changed (plist-get (plist-get review :proposal) :snapshot))
        (emacsvox-aural-voice-editor--locate
         (cons 'choice (1- (length (plist-get (emacsvox-aural-voice-editor--working) :choices)))))
        (emacsvox-aural-ui-speak "Added a fallback to the draft. The primary voice is unchanged."))
    (emacsvox-aural-voice-editor-refresh)
    (emacsvox-aural-ui-speak "Copy cancelled. Draft unchanged.")))

(defun emacsvox-aural-voice-transfer--compare (review)
  "Audition the two exact choices in REVIEW using the same sample text."
  (unless (emacsvox-aural-voice-transfer--current-p review)
    (user-error "The voice or speech connection changed. Start the copy again"))
  (let* ((proposal (plist-get review :proposal))
         (snapshot (plist-get proposal :snapshot))
         (text (emacsvox-aural-voice-editor--get :text))
         entries)
    (dolist (id (list (plist-get review :source) (plist-get proposal :id)))
      (let* ((entry (emacsvox-aural-voice-editing--cascade
                     snapshot (emacsvox-aural-voice-editor--get :palette)
                     (emacsvox-aural-voice-editor--get :policy) text nil id))
             (label (if entries "Copy." "Source.")))
        (push (plist-put (plist-put (copy-tree entry) :text label) :role 'label) entries)
        (push entry entries)))
    (emacsvox-aural-voice-editor--start-entries
     emacsvox-aural-voice-editor--context (nreverse entries) (plist-get review :revision))))

(defun emacsvox-aural-voice-transfer--render (review)
  "Insert the spoken REVIEW controls in the editor."
  (let ((proposal (plist-get review :proposal)))
    (insert "\nCopy tuning\n")
    (cond
     ((not (emacsvox-aural-voice-transfer--current-p review))
      (insert "The voice or connection changed. Start the copy again.\n"))
     (proposal
      (emacsvox-aural-voice-editor--button
       'transfer-summary (plist-get review :summary) #'emacsvox-aural-voice-editor-speak)
      (emacsvox-aural-voice-editor--button
       'transfer-compare "Compare source and copy" (lambda () (emacsvox-aural-voice-transfer--compare review)))
      (emacsvox-aural-voice-editor--button
       'transfer-add "Add copy as last fallback in draft" (lambda () (emacsvox-aural-voice-transfer--finish review t))))
     (t (emacsvox-aural-voice-editor--button
         'transfer-summary "Checking destination settings" #'emacsvox-aural-voice-editor-speak)))
    (emacsvox-aural-voice-editor--button
     'transfer-cancel "Cancel copy" (lambda () (emacsvox-aural-voice-transfer--finish review)))))

(defun emacsvox-aural-voice-transfer--ready (review source target label reply)
  "Prepare REVIEW for SOURCE, TARGET and LABEL after catalogue REPLY."
  (let* ((proposal (emacsvox-aural-voice-transfer--proposal
                    (emacsvox-aural-voice-editor--working) source target
                    (and (eq (plist-get reply :status) 'ready) (plist-get reply :catalogue))))
         (summary (concat label ". Uses shared settings and compatible choice adjustments."
                          (when-let* ((items (plist-get proposal :copied)))
                            (concat " Copies " (string-join items ", ") "."))
                          (when-let* ((items (plist-get proposal :skipped)))
                            (concat " Skips " (replace-regexp-in-string "[-_]" " " (string-join items ", ")) "."))
                          (when (and reply (not (eq (plist-get reply :status) 'ready)))
                            " Destination engine controls unavailable."))))
    (setf (plist-get review :proposal) proposal (plist-get review :summary) summary)
    (emacsvox-aural-voice-editor-refresh)
    (when (and (eq (current-buffer) (window-buffer (selected-window)))
               (not (emacsvox-aural-voice-editor--get :engine-controls))
               (or (null reply) (eq (get-text-property (point) 'voice-field) 'transfer-summary)))
      (emacsvox-aural-voice-editor--locate 'transfer-summary)
      (emacsvox-aural-voice-editor-speak))))

(defun emacsvox-aural-voice-transfer--receive (buffer review source target label deadline reply)
  "Handle REPLY for the copy of SOURCE to TARGET in BUFFER.
Keep REVIEW and LABEL while a busy worker finishes qualifying before DEADLINE."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (emacsvox-aural-voice-transfer--current-p review)
        (setf (plist-get review :waiter) nil)
        (let ((delay (max 0.2 (/ (or (plist-get reply :retry-after-ms) 200) 1000.0))))
          (if (and (eq (plist-get reply :status) 'busy) (< (+ (float-time) delay) deadline))
              (setf (plist-get review :retry)
                    (run-at-time delay nil #'emacsvox-aural-voice-transfer--request
                                 buffer review source target label deadline))
            (emacsvox-aural-voice-transfer--ready review source target label reply)))))))

(defun emacsvox-aural-voice-transfer--request (buffer review source target label deadline)
  "Check TARGET for REVIEW in BUFFER, retrying a busy worker until DEADLINE.
SOURCE supplies the edits and LABEL names the selected destination."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (emacsvox-aural-voice-transfer--current-p review)
        (setf (plist-get review :retry) nil
              (plist-get review :waiter)
              (omnivox-parameters--request
               (plist-get review :process) (plist-get target :engine-id) (plist-get target :voice-id)
               (lambda (reply)
                 (emacsvox-aural-voice-transfer--receive
                  buffer review source target label deadline reply))))))))

(defun emacsvox-aural-voice-transfer--start (id)
  "Review a translated fallback for the current draft choice ID."
  (let* ((revision (emacsvox-aural-voice-draft-revision (emacsvox-aural-voice-editor--draft)))
         (snapshot (emacsvox-aural-voice-editor--working))
         (rows (emacsvox-aural-voice-editing--rows snapshot))
         (source (cl-find id rows :key (lambda (r) (plist-get r :id)) :test #'equal))
         (inventory (tts-voice-inventory))
         (process tts-speaker-process)
         (review (list :source id :revision revision :process process :proposal nil :summary nil :retry nil :waiter nil
                       :epoch (and process (omnivox-parameters--epoch process))))
         (buffer (current-buffer))
         (targets (emacsvox-aural-voice-transfer--targets (plist-get source :selector) inventory))
         (label (if targets (completing-read "Copy tuning to which voice? " targets nil t)
                  (user-error "No related US English presets available on another synthesiser")))
         (target (cdr (assoc label targets))))
    (unless target (user-error "Choose a destination voice"))
    (when (cl-some (lambda (row)
                     (let* ((selector (plist-get row :selector))
                            (physical (ignore-errors (tts--resolve-voice-preview-selector selector inventory))))
                       (and (equal (plist-get target :engine-id) (plist-get physical :engine-id))
                            (equal (plist-get target :voice-id) (plist-get physical :voice-id)))))
                   rows)
      (user-error "This voice is already in the draft. Its settings are unchanged"))
    (emacsvox-aural-voice-transfer--cancel-request (emacsvox-aural-voice-editor--get :transfer))
    (emacsvox-aural-voice-editor--put :transfer review)
    (unless (emacsvox-aural-voice-transfer--current-p review)
      (emacsvox-aural-voice-editor--put :transfer nil)
      (user-error "The voice or connection changed. Choose the source again"))
    (emacsvox-aural-voice-editor--put :inventory inventory)
    (if (not (and (plist-get source :native) process (omnivox--native-tuning-supported-p process)))
        (emacsvox-aural-voice-transfer--ready review source target label nil)
      (emacsvox-aural-voice-editor-refresh)
      (emacsvox-aural-voice-editor--locate 'transfer-summary)
      (emacsvox-aural-voice-transfer--request buffer review source target label (+ (float-time) 5)))))

(provide 'emacsvox-aural-voice-transfer)
;;; emacsvox-aural-voice-transfer.el ends here
