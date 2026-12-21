;;; emacsvox-terminal-registry.el --- Register terminal readers and editor profiles  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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

;; Load the readers declared in the terminal catalogue. Keep each
;; editor's detector independent of its interpreter. The boundary tests
;; check which library owns each callback.

;;; Code:

(require 'emacsvox-terminal-session)
(require 'emacsvox-terminal-catalogue)

(eval-when-compile (require 'cl-lib))

(autoload 'emacsvox-terminal--editor-call "emacsvox-terminal-editor")
(autoload 'emacsvox-terminal--present-editor-results "emacsvox-terminal-editor")
(autoload 'emacsvox-terminal--editor-blank-row "emacsvox-terminal-editor")

(defun emacsvox-terminal--defer-methods (options library keys)
  "Autoload the callbacks for KEYS in OPTIONS from LIBRARY."
  (dolist (key keys)
    (when-let* ((method (plist-get options key)))
      (autoload method (symbol-name library)))))

(defun emacsvox-terminal--load-reader (options)
  "Load the reader in OPTIONS, deferring editor callbacks until used."
  (let ((library (plist-get options :library)))
    (if (plist-get options :profile)
        (progn
          (emacsvox-terminal--defer-methods
           options (or (plist-get options :display-library) library)
           '(:detect :visible :entry :opening :describe :cursor :selection-row))
          (emacsvox-terminal--defer-methods
           options library
           '(:return :evidence :interpret :resolve :cancel :reset
             :selection :quiet-plan :quiet-result)))
      (require library))))

(dolist (reader emacsvox-terminal--readers)
  (emacsvox-terminal--load-reader (cdr reader)))

(defun emacsvox-terminal--profile-reader (&optional profile)
  "Return operations for PROFILE, defaulting to the active input profile."
  (let ((kind (or profile emacsvox-eat-application-profile)))
    (unless (eq kind 'terminal)
      (let ((options (cdr (assq kind emacsvox-terminal--readers))))
        (and (plist-get options :profile) options)))))

(defun emacsvox-terminal--profile-call (operation &rest args)
  "Call the active profile's OPERATION with ARGS if it supplies one."
  (when-let* ((reader (emacsvox-terminal--profile-reader))
              (method (plist-get reader operation)))
    (if (memq operation '(:interpret :resolve :cancel :reset))
        (emacsvox-terminal--editor-call reader operation args)
      (apply method args))))

(defun emacsvox-terminal--detect-profile (screen)
  "Find the first registered profile proved by SCREEN."
  (cl-loop for (kind . options) in emacsvox-terminal--readers
           for detect = (plist-get options :detect)
           when (and detect (funcall detect screen)) return kind))

(defun emacsvox-terminal--reader-property (context property)
  "Look up PROPERTY for the reader that owns CONTEXT."
  (plist-get (cdr (assq (plist-get context :kind) emacsvox-terminal--readers)) property))

(defun emacsvox-terminal--reader-first (property &rest arguments)
  "Return the first reader claim for PROPERTY with ARGUMENTS."
  (catch 'claimed
    (dolist (reader emacsvox-terminal--readers)
      (when-let* (((not (plist-get (cdr reader) :profile)))
                  (method (plist-get (cdr reader) property))
                  (result (apply method arguments)))
        (throw 'claimed result)))))

(defun emacsvox-terminal--activity-label (activity)
  "Return the reader's short name for ACTIVITY."
  (or (plist-get activity :label) (emacsvox-terminal--reader-property activity :label)))

(defun emacsvox-terminal--reader-explanation (reason)
  "Return a reader's fixed explanation of REASON after the view has changed."
  (seq-some (lambda (reader) (alist-get reason (plist-get (cdr reader) :explanations)))
            emacsvox-terminal--readers))

(defun emacsvox-terminal--expired-reason-p (reason)
  "Whether REASON explains an action that expired, even after a fallback."
  (or (eq reason 'activity-unconfirmed)
      (seq-some (lambda (reader) (memq reason (plist-get (cdr reader) :expiry-reasons)))
                emacsvox-terminal--readers)))

(provide 'emacsvox-terminal-registry)
;;; emacsvox-terminal-registry.el ends here
