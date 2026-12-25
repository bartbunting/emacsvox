;;; emacsvox-aural-voice-runtime.el --- Owned voice routing -*- lexical-binding: t; -*-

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

;; Connect immutable owned voice resolution to current configuration and the
;; existing adapter apply service.  Physical discovery stays in the adapters.

;;; Code:

(require 'emacsvox-aural-voice-data)
(require 'emacsvox-aural-schemes)

(declare-function emacsvox-aural-effective-voice-palette "emacsvox-aural-providers" ())
(declare-function tts-apply-voice-configuration "tts-voice-api" (&optional callback))
(declare-function tts-voice-inventory "tts-voice-api" ())
(declare-function voice-setup--generated-acss-p "voice-setup" (voice))
(declare-function voice-setup--generated-acss "voice-setup" (voice))

(defvar emacsvox-aural-voice-runtime--palette nil
  "Explicit palette bound while compiling or inspecting an inactive voice.")

(defvar emacsvox-aural-voice-runtime--defer-apply nil
  "Non-nil when the caller arranges registration of the updated voices.")

(defvar emacsvox-aural-voice-runtime--last-snapshot nil
  "Owned palette state last observed by the configuration bridge.")

(defvar emacsvox-aural-voice-runtime--resolution-snapshot nil
  "Private palette and prepared data bound only during synchronous preparation.
Never retain this binding across request writes, callbacks or user input.")

(defun emacsvox-aural-voice-runtime--call-with-resolution-snapshot (function)
  "Call FUNCTION with a fresh snapshot of the active owned palette.
Explicit queries for another palette or staged profile keep their own inputs.
Every invocation, including a nested operation, captures fresh settings."
  (let* ((emacsvox-aural-voice-runtime--resolution-snapshot nil)
         (palette (emacsvox-aural-voice-runtime--palette)))
    (if (not (emacsvox-aural-voice-runtime--owned-p palette))
        (funcall function)
      (let* ((profile (emacsvox-aural-voice-runtime--profile))
             (emacsvox-aural-voice-runtime--resolution-snapshot
              (cons palette
                    (emacsvox-aural-voice-data--prepare-resolution
                     palette emacsvox-aural-voice-palette-registry
                     emacsvox-aural-routing--choice-sets
                     (emacsvox-aural-voice-runtime--policy profile)))))
        (funcall function)))))

(defun emacsvox-aural-voice-runtime--palette (&optional palette)
  "Return explicit PALETTE or the currently effective selection."
  (or palette emacsvox-aural-voice-runtime--palette
      (car emacsvox-aural-voice-runtime--resolution-snapshot)
      (emacsvox-aural-effective-voice-palette)))

(defun emacsvox-aural-voice-runtime--entries ()
  "Return independent active definitions, reusing this operation's snapshot."
  (if (and emacsvox-aural-voice-runtime--resolution-snapshot
           (eq (emacsvox-aural-voice-runtime--palette)
               (car emacsvox-aural-voice-runtime--resolution-snapshot)))
      (mapcar
       (lambda (item)
         (let* ((entry (plist-get item :entry)) (properties (cdr entry)))
           (cons (car entry)
                 (copy-tree (if (plist-member properties :personality)
                                (plist-get properties :personality)
                              (plist-get properties :style))))))
       (plist-get (cdr emacsvox-aural-voice-runtime--resolution-snapshot) :entries))
    (emacsvox-aural-effective-voice-entries
     (emacsvox-aural-voice-runtime--palette))))

(defun emacsvox-aural-voice-runtime--owned-p (&optional palette)
  "Return non-nil when PALETTE owns physical choices."
  (if (and emacsvox-aural-voice-runtime--resolution-snapshot
           (eq (emacsvox-aural-voice-runtime--palette palette)
               (car emacsvox-aural-voice-runtime--resolution-snapshot)))
      t
    (when-let* ((record (gethash (emacsvox-aural-voice-runtime--palette palette)
                               emacsvox-aural-voice-palette-registry)))
      (eq (plist-get (emacsvox-aural-voice-palette-data-form record) :routing) 'owned))))

(defun emacsvox-aural-voice-runtime--profile (&optional profile)
  "Return explicit staged PROFILE or a snapshot of current workstation policy."
  (emacsvox-aural-routing-effective-profile-data
   (or profile (emacsvox-aural-routing-profile-from-omnivox
                'voice-runtime "Current workstation routing"))))

(defun emacsvox-aural-voice-runtime--resolve (voice &optional palette profile)
  "Resolve VOICE in PALETTE using explicit snapshots of local and session state.
PROFILE optionally supplies staged workstation policy for inspection."
  (let ((palette (emacsvox-aural-voice-runtime--palette palette)))
    (if (and (null profile) emacsvox-aural-voice-runtime--resolution-snapshot
             (eq palette (car emacsvox-aural-voice-runtime--resolution-snapshot)))
        (emacsvox-aural-voice-data--resolve-prepared
         voice (cdr emacsvox-aural-voice-runtime--resolution-snapshot))
      (emacsvox-aural-voice-data--resolve
       voice palette emacsvox-aural-voice-palette-registry
       emacsvox-aural-routing--choice-sets
       (emacsvox-aural-voice-runtime--policy
        (emacsvox-aural-voice-runtime--profile profile))))))

(defun emacsvox-aural-voice-runtime--policy (profile)
  "Extract independent workstation policy from effective PROFILE."
  (list :engine-order (copy-sequence (plist-get profile :engine-order))
        :disabled-engines (copy-sequence (plist-get profile :disabled-engines))
        :fallback (copy-tree (plist-get profile :fallback))))

(defun emacsvox-aural-voice-runtime--owned (voice &optional palette profile)
  "Return complete VOICE resolution, or nil when the name is absent.
PALETTE and PROFILE optionally select inactive data for inspection."
  (when (emacsvox-aural-voice-runtime--owned-p palette)
    (let ((result (emacsvox-aural-voice-runtime--resolve voice palette profile)))
      (and (eq (plist-get result :mode) 'owned) result))))

(defun emacsvox-aural-voice-runtime--validate (&optional palette)
  "Validate complete metadata in PALETTE before applying."
  (when (emacsvox-aural-voice-runtime--owned-p palette)
    (let ((emacsvox-aural-voice-runtime--palette
           (emacsvox-aural-voice-runtime--palette palette)))
      (emacsvox-aural-voice-runtime--call-with-resolution-snapshot
       (lambda ()
         (dolist (entry (emacsvox-aural-voice-runtime--entries))
           (emacsvox-aural-voice-runtime--owned (car entry))))))))

(defun emacsvox-aural-voice-runtime--validate-selection (&optional palette)
  "Reject unresolved definitions and rule references when selecting PALETTE."
  (setq palette (emacsvox-aural-voice-runtime--palette palette))
  (emacsvox-aural-voice-runtime--validate palette)
  (when-let* ((missing (emacsvox-aural-validate-voice-palette palette)))
    (user-error "Palette %s has unavailable personality definitions: %S" palette missing))
  (emacsvox-aural--validate-rule-voice-references
   (append (emacsvox-aural-effective-scheme-rules)
           (emacsvox-aural--feature-fragment-rules)
           (emacsvox-aural--compile-rule-list emacsvox-aural-user-rules 'user "user rules")
           (emacsvox-aural--compile-rule-list emacsvox-aural-session-rules 'session "session rules"))
   palette)
  (maphash
   (lambda (_ fragment)
     (emacsvox-aural--validate-rule-voice-references
      (cl-remove-if-not #'emacsvox-aural-rule-enabled
                        (emacsvox-aural-scheme-rules
                         (emacsvox-aural-module-fragment-compiled fragment)))
      palette))
   emacsvox-aural-module-fragment-registry)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when emacsvox-aural-buffer-rules
        (emacsvox-aural--validate-rule-voice-references
         (emacsvox-aural--compile-rule-list emacsvox-aural-buffer-rules 'buffer (buffer-name))
         palette))))
  t)

(defun emacsvox-aural-voice-runtime--snapshot ()
  "Capture owned data that must be registered after a palette or session change."
  (when (emacsvox-aural-voice-runtime--owned-p)
    (let* ((entries (emacsvox-aural-voice-data--entries
                     (emacsvox-aural-voice-runtime--palette) emacsvox-aural-voice-palette-registry))
           (ids (mapcar (lambda (item) (plist-get (cdr (plist-get item :entry)) :local-choices)) entries)))
      (list (emacsvox-aural-voice-runtime--palette) entries
            (copy-tree (cl-remove-if-not (lambda (set) (member (plist-get set :id) ids))
                                        emacsvox-aural-routing--choice-sets))))))

(defun emacsvox-aural-voice-runtime--configuration-changed (&rest _)
  "Apply changed owned definitions and choices through the acknowledged service."
  (let ((snapshot (emacsvox-aural-voice-runtime--snapshot)))
    (unless (equal snapshot emacsvox-aural-voice-runtime--last-snapshot)
      (emacsvox-aural-voice-runtime--validate)
      (setq emacsvox-aural-voice-runtime--last-snapshot snapshot)
      (let ((operation (cl-incf emacsvox-aural-routing--apply-operation))
            (palette (emacsvox-aural-voice-runtime--palette)))
        (unless emacsvox-aural-voice-runtime--defer-apply
          (when (fboundp 'tts-apply-voice-configuration)
            (emacsvox-aural-routing--publish-apply-status
             (list :status 'applying :palette palette))
            (condition-case error-data
                (tts-apply-voice-configuration
                 (lambda (result)
                   (when (= operation emacsvox-aural-routing--apply-operation)
                     (emacsvox-aural-routing--publish-apply-status
                      (append (list :palette palette) result)))))
              (error
               (emacsvox-aural-routing--publish-apply-status
                (list :status 'failed :palette palette
                      :message (error-message-string error-data)))))))))))

(defun emacsvox-aural-voice-runtime--definition-style (definition &optional seen)
  "Read raw DEFINITION without compiling, routing or registering a voice.
SEEN prevents personality-variable cycles; opaque personalities are rejected."
  (cond
   ((null definition)
    (cl-loop for dimension in emacsvox-aural-voice-dimensions
             append (list (emacsvox-aural--voice-dimension-key dimension) nil)))
   ((emacsvox-aural-voice-style-p definition) (copy-tree definition))
   ((emacsvox-aural--acss-p definition)
    (emacsvox-aural--acss-to-voice-style definition))
   ((and (fboundp 'voice-setup--generated-acss-p)
         (voice-setup--generated-acss-p definition))
    (emacsvox-aural--acss-to-voice-style
     (voice-setup--generated-acss definition)))
   ((and (symbolp definition) (not (memq definition seen)))
    (let ((settings (intern-soft (format "%s-settings" definition))))
      (cond
       ((and settings (boundp settings) (proper-list-p (symbol-value settings)))
        (cl-loop for dimension in emacsvox-aural-voice-dimensions
                 for index from 0
                 append (list (emacsvox-aural--voice-dimension-key dimension)
                              (nth index (symbol-value settings)))))
       ((boundp definition)
        (emacsvox-aural-voice-runtime--definition-style
         (symbol-value definition) (cons definition seen)))
       (t (user-error "No inspectable settings for personality %s" definition)))))
   (t (user-error "Cannot inspect this personality definition"))))

(defun emacsvox-aural-voice-runtime--preview-policy (resolved)
  "Return the complete generic preview policy for RESOLVED workstation state."
  (let* ((policy (plist-get resolved :policy))
         (fallback (plist-get policy :fallback)))
    (list :preferred-engines
          (or (copy-sequence (plist-get policy :engine-order))
              (when (fboundp 'tts-voice-inventory)
                (when-let* ((preferred (plist-get (tts-voice-inventory) :preferred-engine-id)))
                  (list preferred))))
          :allow-same-language-on-requested-engine (plist-get fallback :allow-same-language)
          :global-default (copy-tree (plist-get fallback :global-default))
          :fallback-engines (copy-sequence (plist-get fallback :engines)))))

(add-hook 'emacsvox-aural-configuration-changed-hook
          #'emacsvox-aural-voice-runtime--configuration-changed)
(add-hook 'emacsvox-aural-routing-profile-changed-hook
          #'emacsvox-aural-voice-runtime--configuration-changed)

(provide 'emacsvox-aural-voice-runtime)

;;; emacsvox-aural-voice-runtime.el ends here
