;;; omnivox-punctuation.el --- Review and edit host punctuation -*- lexical-binding: t; -*-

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

;; Omnivox supplies defaults and validates edits on the selected local speech
;; host.  This interface edits a draft of saved overrides; it neither owns
;; pronunciation tables nor changes active speech as a side effect of saving.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'emacsvox-aural-ui)
(require 'omnivox-library)
(require 'omnivox-punctuation-profiles)
(require 'omnivox-preferences)
(declare-function tts-restart "tts" ())
(declare-function emacsvox-speak-help "emacsvox-speak" ())

(defvar-local omnivox-punctuation--levels '("none" "some" "all"))
(defvar-local omnivox-punctuation--review nil)
(defvar-local omnivox-punctuation--profiles nil)
(defvar-local omnivox-punctuation--saved-profiles nil)
(defvar-local omnivox-punctuation--defaults nil)
(defvar-local omnivox-punctuation--draft nil)
(defvar-local omnivox-punctuation--saved nil)
(defvar-local omnivox-punctuation--level "some")
(defvar-local omnivox-punctuation--status "Saved settings; active speech may differ")
(defvar-local omnivox-punctuation--parent nil)

(defun omnivox-punctuation--request (command)
  "Send punctuation COMMAND to the selected local speech host."
  (let ((service (omnivox-library--service)))
    (unwind-protect
        (progn
          (let ((host (omnivox-library--request service '(:command "host"))))
            (unless (eql 1 (plist-get host :punctuation_configuration_version))
              (user-error "Update the local Omnivox speech host to use the punctuation editor"))
            (when (and (plist-member command :profiles_json)
                       (not (eql 1 (plist-get host :punctuation_profiles_configuration_version))))
              (user-error "Update the local Omnivox host to save named profiles")))
          (let ((reply (omnivox-library--request service command)))
            (unless (equal (plist-get reply :type) "punctuation_configuration")
              (error "Unexpected punctuation configuration response"))
            (plist-get reply :review)))
      (when (process-live-p service) (delete-process service)))))

(defun omnivox-punctuation--builtins (review)
  "Offer only the built-in tables supplied by the speech host in REVIEW."
  (if (plist-member (plist-get review :defaults) :most)
      omnivox-punctuation-profiles--levels
    '("none" "some" "all")))

(defun omnivox-punctuation--tables (data levels)
  "Decode punctuation tables in host plist DATA for LEVELS."
  (mapcar
   (lambda (level)
     (let ((table (make-hash-table :test #'equal))
           (entries (plist-get data (intern (concat ":" level)))))
       (while entries
         (let ((key (substring (symbol-name (pop entries)) 1))
               (value (pop entries)))
           (unless (and (= (length key) 1) (or (stringp value) (eq value :null)))
             (error "Invalid host punctuation entry"))
           (puthash key value table)))
       (cons level table)))
   levels))

(defun omnivox-punctuation--accept (review)
  "Replace this buffer's saved baseline and draft with host REVIEW."
  (unless (and (stringp (plist-get review :path))
               (string-match-p "\\`[a-f0-9]\\{64\\}\\'" (or (plist-get review :sha256) "")))
    (error "Missing punctuation file identity"))
  (let* ((levels (omnivox-punctuation--builtins review))
         (defaults (omnivox-punctuation--tables (plist-get review :defaults) levels))
         (draft (omnivox-punctuation--tables (plist-get review :overrides) levels))
         (profiles (plist-get review :profiles)) metadata)
    (while profiles
      (let* ((id (substring (symbol-name (pop profiles)) 1))
             (entry (pop profiles)) (base (plist-get entry :base)))
        (unless (and (member base levels)
                     (omnivox-punctuation-profiles--mode-p (list 'profile id (intern base))))
          (error "Invalid saved punctuation profile"))
        (setq id (omnivox-punctuation-profiles--label id))
        (push (cons id base) metadata)
        (setq defaults (append defaults (list (cons id (copy-hash-table (cdr (assoc base defaults))))))
              draft (append draft (omnivox-punctuation--tables
                                   (list (intern (concat ":" id)) (plist-get entry :overrides)) (list id))))))
    (setq omnivox-punctuation--review review
          omnivox-punctuation--profiles metadata
          omnivox-punctuation--saved-profiles (copy-tree metadata)
          omnivox-punctuation--levels (mapcar #'car draft)
          omnivox-punctuation--defaults defaults
          omnivox-punctuation--draft draft
          omnivox-punctuation--saved
          (mapcar (lambda (entry) (cons (car entry) (copy-hash-table (cdr entry)))) draft))
    (unless (member omnivox-punctuation--level omnivox-punctuation--levels)
      (setq omnivox-punctuation--level "some"))))

(defun omnivox-punctuation--dirty-p ()
  "Whether the draft differs from the last successful read or save."
  (not
   (and (equal omnivox-punctuation--profiles omnivox-punctuation--saved-profiles)
        (= (length omnivox-punctuation--draft) (length omnivox-punctuation--saved))
   (cl-every
    (lambda (entry)
      (let ((table (cdr entry))
            (saved (cdr (assoc (car entry) omnivox-punctuation--saved))))
        (and saved (= (hash-table-count table) (hash-table-count saved))
             (cl-loop for key being the hash-keys of table using (hash-values value)
                      always (equal value (gethash key saved :absent))))))
    omnivox-punctuation--draft))))

(defun omnivox-punctuation--table (tables)
  "Return the selected level in TABLES."
  (cdr (assoc omnivox-punctuation--level tables)))

(defun omnivox-punctuation--value (character)
  "Return CHARACTER's effective value in the selected draft level."
  (let ((override (gethash character (omnivox-punctuation--table omnivox-punctuation--draft) :absent)))
    (if (eq override :absent)
        (if-let* ((base (cdr (assoc omnivox-punctuation--level omnivox-punctuation--profiles))))
            (let ((omnivox-punctuation--level base)) (omnivox-punctuation--value character))
          (gethash character (omnivox-punctuation--table omnivox-punctuation--defaults) :null))
      override)))

(defun omnivox-punctuation--description (value)
  "Describe VALUE without calling preservation silence."
  (if (eq value :null) "Preserve character" (concat "Speak: " value)))

(defun omnivox-punctuation--character-name (character)
  "Return an explicit Unicode name for CHARACTER."
  (format "U+%04X %s" (string-to-char character)
          (or (get-char-code-property (string-to-char character) 'name) "Unnamed character")))

(defun omnivox-punctuation--render (&optional selected)
  "Refresh the draft view, retaining SELECTED character and column."
  (let ((keys (make-hash-table :test #'equal))
        (table (omnivox-punctuation--table omnivox-punctuation--draft))
        (saved (or (omnivox-punctuation--table omnivox-punctuation--saved) (make-hash-table :test #'equal))))
    (dolist (tables (list omnivox-punctuation--defaults omnivox-punctuation--draft
                         omnivox-punctuation--saved))
      (dolist (entry tables)
        (maphash (lambda (key _value) (puthash key t keys)) (cdr entry))))
    (setq header-line-format
          (format " %s | %s | RET edit, l level/profile, N new profile, a add, s save, R reload, r restart, ? help"
                  omnivox-punctuation--level
                  (if (omnivox-punctuation--dirty-p) "Unsaved edits" omnivox-punctuation--status)))
    (emacsvox-aural-ui-refresh-tabulated
     (lambda ()
       (setq tabulated-list-entries
             (mapcar
              (lambda (key)
                (let ((override (gethash key table :absent)))
                  (list key
                        (vector (omnivox-punctuation--character-name key)
                                (omnivox-punctuation--description (omnivox-punctuation--value key))
                                (concat
                                 (if (eq override :absent) "Default" "Override")
                                 (unless (equal override (gethash key saved :absent)) "; unsaved"))))))
              (sort (hash-table-keys keys) #'string<))))
     selected)))

(defun omnivox-punctuation-speak-row ()
  "Speak the current character's name, level, pronunciation and source."
  (interactive)
  (let ((row (or (tabulated-list-get-entry) (user-error "Choose a character first"))))
    (emacsvox-aural-ui-speak
     (format "%s. %s level. %s. %s."
             (aref row 0) omnivox-punctuation--level (aref row 1) (aref row 2)))))

(defun omnivox-punctuation--change (character action &optional name)
  "Set CHARACTER to ACTION, using NAME for speak; retain other levels."
  (let ((code (and (= (length character) 1) (string-to-char character))))
    (unless (and code (<= code #x10ffff) (not (<= #xd800 code #xdfff))
                 (not (memq (get-char-code-property code 'general-category) '(Cc Zs Zl Zp))))
      (user-error "Enter one Unicode character, excluding whitespace and controls")))
  (when (equal action "Speak a name")
    (unless (and (stringp name) (<= 1 (string-bytes name) 64)
                 (equal name (string-trim name))
                 (not (string-match-p "[[:cntrl:]]" name)))
      (user-error "Use a spoken name of 1 to 64 UTF-8 bytes without controls or edge spaces")))
  (let ((table (omnivox-punctuation--table omnivox-punctuation--draft)))
    (pcase action
      ("Speak a name" (puthash character name table))
      ("Preserve character" (puthash character :null table))
      ("Restore default" (remhash character table))
      (_ (user-error "Unknown punctuation action"))))
  (omnivox-punctuation--render character)
  (emacsvox-aural-ui-speak
   (format "%s. %s level. %s. %s."
           (omnivox-punctuation--character-name character) omnivox-punctuation--level
           (omnivox-punctuation--description (omnivox-punctuation--value character)) action)))

(defun omnivox-punctuation-edit (&optional character)
  "Edit CHARACTER, or the selected character, in the current level."
  (interactive)
  (let* ((character (or character (tabulated-list-get-id) (user-error "Choose a character first")))
         (action (completing-read
                  (format "%s, %s: " (omnivox-punctuation--character-name character) omnivox-punctuation--level)
                  '("Speak a name" "Preserve character" "Restore default") nil t))
         (name (when (equal action "Speak a name")
                 (read-string "Spoken name: " (let ((value (omnivox-punctuation--value character)))
                                               (and (stringp value) value))))))
    (omnivox-punctuation--change character action name)))

(defun omnivox-punctuation-add ()
  "Add or edit a Unicode character in the current level."
  (interactive)
  (let ((character (read-string "Character to add: ")))
    (unless (= (length character) 1) (user-error "Enter exactly one character"))
    (omnivox-punctuation-edit character)))

(defun omnivox-punctuation-default ()
  "Restore the current character's shipped default in this level."
  (interactive)
  (omnivox-punctuation--change
   (or (tabulated-list-get-id) (user-error "Choose a character first")) "Restore default"))

(defun omnivox-punctuation-level (level)
  "Review and edit punctuation LEVEL without discarding drafts."
  (interactive (list (completing-read "Punctuation level: " omnivox-punctuation--levels nil t)))
  (unless (member level omnivox-punctuation--levels) (user-error "Unknown punctuation level"))
  (setq omnivox-punctuation--level level)
  (omnivox-punctuation--render)
  (omnivox-punctuation-speak-row))

(defun omnivox-punctuation-save ()
  "Save all draft levels on the speech host, without restarting speech."
  (interactive)
  (unless (omnivox-punctuation--dirty-p) (user-error "No punctuation changes to save"))
  (let ((tables (make-hash-table :test #'equal)) (profiles (make-hash-table :test #'equal)))
    (dolist (entry omnivox-punctuation--draft)
      (let* ((name (car entry))
             (base (cdr (assoc name omnivox-punctuation--profiles))))
        (cond
         (base
          (puthash (if (equal name (omnivox-punctuation-profiles--label "most")) "most" name)
                   (list :base base :overrides (cdr entry)) profiles))
         ;; Editing an older level alone should not raise the minimum server
         ;; version.  An explicit empty object clears the last Most override.
         ((or (not (equal name "most")) (> (hash-table-count (cdr entry)) 0)
              (plist-member (plist-get omnivox-punctuation--review :overrides) :most))
          (puthash name (cdr entry) tables)))))
    ;; Errors deliberately leave the draft and original revision intact.
    (omnivox-punctuation--accept
     (omnivox-punctuation--request
      (append (list :command "punctuation-save"
                    :expected_sha256 (plist-get omnivox-punctuation--review :sha256)
                    :punctuation_json (decode-coding-string
                                       (json-serialize tables :null-object :null) 'utf-8 t))
              (when (plist-member omnivox-punctuation--review :profiles)
                (list :profiles_json (decode-coding-string
                                      (json-serialize profiles :null-object :null) 'utf-8 t)))))))
  (setq omnivox-punctuation--status "Saved; reload punctuation or restart speech to apply")
  (omnivox-punctuation--render)
  (emacsvox-aural-ui-speak omnivox-punctuation--status))

(defun omnivox-punctuation-new-profile (id base)
  "Create draft profile ID inheriting built-in BASE; Save does not activate it."
  (interactive (list (read-string "Profile ID (lowercase): ")
                     (completing-read "Inherit built-in level: "
                                      (omnivox-punctuation--builtins omnivox-punctuation--review) nil t)))
  (unless (plist-member omnivox-punctuation--review :profiles)
    (user-error "Update Omnivox to create named punctuation profiles"))
  (unless (member base (omnivox-punctuation--builtins omnivox-punctuation--review))
    (user-error "Choose a built-in level available on this speech host"))
  (unless (omnivox-punctuation-profiles--mode-p (list 'profile id (intern base)))
    (user-error "Use 1–32 lowercase letters, digits, hyphens or underscores, starting with a letter"))
  (setq id (omnivox-punctuation-profiles--label id))
  (when (member id omnivox-punctuation--levels) (user-error "Profile already exists"))
  (when (>= (length omnivox-punctuation--profiles) 32) (user-error "At most 32 profiles are supported"))
  (push (cons id base) omnivox-punctuation--profiles)
  (setq omnivox-punctuation--levels (append omnivox-punctuation--levels (list id))
        omnivox-punctuation--draft (append omnivox-punctuation--draft (list (cons id (make-hash-table :test #'equal))))
        omnivox-punctuation--defaults (append omnivox-punctuation--defaults
                                             (list (cons id (copy-hash-table (cdr (assoc base omnivox-punctuation--defaults))))))
        omnivox-punctuation--level id)
  (omnivox-punctuation--render)
  (emacsvox-aural-ui-speak (format "Draft profile %s, inheriting %s. Edit pronunciations, then Save and Reload to select it." id base)))

(defun omnivox-punctuation-delete-profile ()
  "Remove the selected named profile from the draft after confirmation."
  (interactive)
  (let ((id omnivox-punctuation--level))
    (unless (assoc id omnivox-punctuation--profiles) (user-error "Built-in levels cannot be deleted"))
    (when (yes-or-no-p (format "Remove profile %s from this draft? " id))
      (setq omnivox-punctuation--profiles (assoc-delete-all id omnivox-punctuation--profiles)
            omnivox-punctuation--draft (assoc-delete-all id omnivox-punctuation--draft)
            omnivox-punctuation--defaults (assoc-delete-all id omnivox-punctuation--defaults)
            omnivox-punctuation--levels (delete id omnivox-punctuation--levels)
            omnivox-punctuation--level "some")
      (omnivox-punctuation--render)
      (emacsvox-aural-ui-speak "Profile removed from draft. Saved selections retain their built-in fallback."))))

(defun omnivox-punctuation-refresh ()
  "Read saved settings again, asking before discarding draft edits."
  (interactive)
  (when (or (not (omnivox-punctuation--dirty-p))
            (yes-or-no-p "Discard unsaved punctuation edits and read the saved file? "))
    (omnivox-punctuation--accept
     (omnivox-punctuation--request '(:command "punctuation-review")))
    (setq omnivox-punctuation--status "Saved settings; active speech may differ")
    (omnivox-punctuation--render)
    (omnivox-punctuation-speak-row)))

(defun omnivox-punctuation-reload ()
  "Reload this saved punctuation file independently on current speech workers."
  (interactive)
  (when (omnivox-punctuation--dirty-p)
    (user-error "Save or discard punctuation edits before reloading"))
  (let ((buffer (current-buffer)))
    (setq omnivox-punctuation--status "Reload requested; speech remains available")
    (omnivox-punctuation--render)
    (omnivox-reload-punctuation
     (lambda (results)
       (let ((summary (omnivox-preferences--summary results)))
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setq omnivox-punctuation--status summary)
             (omnivox-punctuation--render)))
         (emacsvox-aural-ui-speak summary)))
     (plist-get omnivox-punctuation--review :path))))

(defun omnivox-punctuation-restart ()
  "Explicitly restart this session's speech workers with saved settings."
  (interactive)
  (when (omnivox-punctuation--dirty-p) (user-error "Save or discard punctuation edits before restarting"))
  ;; Reject a changed target/file before interrupting working speech.
  (let ((current (omnivox-punctuation--request '(:command "punctuation-review"))))
    (unless (equal (plist-get current :sha256) (plist-get omnivox-punctuation--review :sha256))
      (user-error "Saved settings or speech host changed; refresh before restarting")))
  (when (yes-or-no-p "Restart this session's main and notification speech with saved settings? ")
    (tts-restart)
    (setq omnivox-punctuation--status "Restart requested; refresh speech status to verify")
    (omnivox-punctuation--render)
    (emacsvox-aural-ui-speak omnivox-punctuation--status)))

(defun omnivox-punctuation--kill-query ()
  "Protect unsaved edits when this buffer is killed."
  (or (not (omnivox-punctuation--dirty-p))
      (yes-or-no-p "Discard unsaved punctuation edits? ")))

(defun omnivox-punctuation-quit ()
  "Return to the originating view; retain this buffer and its draft."
  (interactive)
  (if emacsvox-aural-ui--return-function
      (emacsvox-aural-quit)
    (let ((parent omnivox-punctuation--parent))
      (quit-window)
      (when (buffer-live-p parent) (pop-to-buffer parent)))))

(defun omnivox-punctuation-help ()
  "Explain punctuation editing and its save/restart boundary."
  (interactive)
  (let ((path (plist-get omnivox-punctuation--review :path)))
   (emacsvox-aural-ui-with-help-window
    (princ (format "Punctuation on the speech host\n\nFile: %s\n\n"
                   path))
    (princ "This view shows saved settings and your draft, not verified live settings.\n\n")
    (princ "l chooses a level or profile. N creates a profile; X deletes a draft profile.\n")
    (princ "RET edits: speak a name, preserve the character, or restore its default.\n")
    (princ "a adds a character; d restores the selected default in this level.\n")
    (princ "s saves all levels and profiles. Saving never restarts speech.\n")
    (princ "R reloads saved punctuation independently.\n")
    (princ "M-x omnivox-reload-preferences also reloads word dictionaries, capital pitch, chunking and Reset defaults.\n")
    (princ "Failed reload keeps working speech. A pending outcome can finish later.\n")
    (princ "r explicitly restarts both speech workers after confirmation.\n")
    (princ "g refreshes from the file and asks before discarding edits.\n")
    (princ "q returns to the previous view and retains your unfinished draft.\n\n")
    (princ "Preserve leaves the character for the engine's pronunciation and pauses.\n")
    (when (plist-member (plist-get omnivox-punctuation--review :defaults) :most)
      (princ "Most names symbols in code and filenames. With its default names,\n")
      (princ "sentence endings, decimal points and apostrophes inside words stay quiet.\n"))
    (princ "Org normally selects some. Configure both straight and curly apostrophes\n")
    (princ "there to name them in prose. Each built-in level is independent.\n")
    (princ "After reload, tts-set-punctuations offers available foreground profiles.\n")
    (princ "Mode policies accept (profile ID FALLBACK); absent profiles use FALLBACK; older workers also require matching catalogues.\n")))
  (when (fboundp 'emacsvox-speak-help) (emacsvox-speak-help)))

(define-derived-mode omnivox-punctuation-mode emacsvox-aural-tabulated-mode "Punctuation"
  "Review saved host punctuation and edit a separate draft."
  (emacsvox-aural-ui-configure-tabulated
   "Punctuation characters" #'omnivox-punctuation-speak-row #'omnivox-punctuation-refresh)
  (setq tabulated-list-format [("Character" 48 t) ("Pronunciation" 32 t) ("Source" 18 t)]
        tabulated-list-padding 2)
  (add-hook 'kill-buffer-query-functions #'omnivox-punctuation--kill-query nil t)
  (tabulated-list-init-header))

(dolist (binding '(("RET" . omnivox-punctuation-edit) ("e" . omnivox-punctuation-edit)
                   ("N" . omnivox-punctuation-new-profile) ("X" . omnivox-punctuation-delete-profile)
                   ("a" . omnivox-punctuation-add) ("d" . omnivox-punctuation-default)
                   ("l" . omnivox-punctuation-level) ("s" . omnivox-punctuation-save)
                   ("R" . omnivox-punctuation-reload) ("r" . omnivox-punctuation-restart) ("g" . omnivox-punctuation-refresh)
                   ("q" . omnivox-punctuation-quit) ("?" . omnivox-punctuation-help)))
  (define-key omnivox-punctuation-mode-map (kbd (car binding)) (cdr binding)))

;;;###autoload
(defun omnivox-punctuation ()
  "Review and edit punctuation on the selected local Omnivox speech host.
The host supplies defaults and validates saved overrides.  Saving does not
restart speech.  Reopening retains any unfinished draft in this buffer."
  (interactive)
  (let ((parent (current-buffer))
        (existing (get-buffer "*Omnivox Punctuation*")))
    (if (and existing (buffer-local-value 'omnivox-punctuation--review existing))
        (progn
          (with-current-buffer existing
            (setq omnivox-punctuation--parent parent
                  emacsvox-aural-ui--return-function nil))
          (emacsvox-aural-ui-pop-to-buffer existing))
      (let ((review (omnivox-punctuation--request '(:command "punctuation-review")))
            (buffer (get-buffer-create "*Omnivox Punctuation*")))
        (with-current-buffer buffer
          (omnivox-punctuation-mode)
          (setq omnivox-punctuation--parent parent)
          (omnivox-punctuation--accept review)
          (omnivox-punctuation--render "’"))
        (emacsvox-aural-ui-pop-to-buffer buffer)))))

(provide 'omnivox-punctuation)
;;; omnivox-punctuation.el ends here
