;;; emacsvox-icomplete.el --- Speech for Icomplete and Fido  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, completion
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

;; Use the choices Emacs displays in the minibuffer.  Fido also lets
;; you close a buffer or delete a file from the list.

;;; Code:

(require 'cl-lib)
(require 'icomplete)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-aural-source)

(declare-function emacsvox--minibuffer-prompt-text "emacsvox-advice-input")
(declare-function emacsvox--buffer-name-prompt-p "emacsvox-advice-input")

(declare-function emacsvox--completion-field-mask "emacsvox-advice-input")
(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")
(declare-function emacsvox--completion-default-form "emacsvox-advice-input")
(declare-function emacsvox--protect-default-choice "emacsvox-advice-input")

(defun emacsvox-icomplete--choice (name category)
  "Keep input, title and default masks on a speech copy of NAME in CATEGORY."
  (let ((mask (emacsvox--completion-field-mask (point-max))))
    (cond
     ((and mask
           ;; A mark on the directory alone does not mask a public file.
           (or (not minibuffer-completing-file-name)
               (emacsvox-aural--masked-completion-p
                (+ (minibuffer-prompt-end)
                   (length (file-name-directory (minibuffer-contents-no-properties))))
                (point-max))))
      (propertize name 'emacsvox-aural--password-source mask))
     ((eq category 'buffer)
      (emacsvox--protect-buffer-name (emacsvox--protect-default-choice name)))
     (t (emacsvox--protect-default-choice name)))))

(defun emacsvox-icomplete--no-match (&optional directory)
  "Report an empty completion list after any change to DIRECTORY."
  (emacsvox-aural-submit
   (if directory (concat directory " No match") "No match")
   :module (if fido-mode 'fido 'icomplete) :occasion 'state-change
   :facts '(:role candidate :completion-index -1 :events (operation-failed))
   :delivery-policy (unless tts-stop-immediately 'ordered)
   :interruption-policy (if tts-stop-immediately 'lane 'none)))

(defvar-local emacsvox-icomplete--prompt nil
  "Prompt awaiting Icomplete's first display.")

(defvar-local emacsvox-icomplete--tick nil
  "Input modification count at the last display.")

(defvar-local emacsvox-icomplete--last nil
  "Last displayed choice for speech, or `empty' for an empty list.")

(defun emacsvox-icomplete--active-p ()
  "Return non-nil when Icomplete owns this minibuffer's display."
  (and (minibufferp) icomplete-mode
       (memq #'icomplete-post-command-hook post-command-hook)
       (not (bound-and-true-p vertico--input))
       (not (emacsvox-aural--password-input-start))))

(defvar-local emacsvox-icomplete--last-directory nil
  "Last directory presented in a Fido file prompt.")

(defun emacsvox-icomplete--directory ()
  "Return the current Fido file directory with the input's presentation."
  (when (and fido-mode minibuffer-completing-file-name)
    (if-let* ((dir (file-name-directory (minibuffer-contents-no-properties)))
              (start (minibuffer-prompt-end)))
        (emacsvox-aural-source-substring start (+ start (length dir)))
      default-directory)))

(declare-function emacsvox-pronounce-remove-local-entry "emacsvox-pronounce")
(declare-function emacsvox--file-default-offset "emacsvox-advice-input")

(defun emacsvox-icomplete--file-prompt (text directory)
  "Read DIRECTORY once in TEXT, even when Emacs omits it from the input."
  (emacsvox-pronounce-remove-local-entry default-directory)
  (setq emacsvox-icomplete--last-directory (emacsvox-aural--feedback-copy directory))
  (let ((end (- (minibuffer-prompt-end) (point-min))))
    ;; An absolute default can repeat the directory in the editable field.
    (when-let* ((default (and (stringp minibuffer-default) minibuffer-default))
                ((string-suffix-p default text))
                ((> (length text) (- (point-max) (point-min))))
                (offset (emacsvox--file-default-offset default))
                ((or (equal directory default-directory)
                     (equal directory (substring default 0 offset)))))
      (let ((pos (- (length text) (length default))))
        (setq text (concat (substring text 0 pos) (substring text (+ pos offset))))))
    (if (file-name-directory (minibuffer-contents-no-properties))
        text
      (concat (substring text 0 end) directory (substring text end)))))

(defun emacsvox-icomplete--prepare-prompt ()
  "Save the prompt for a selection shown immediately on entry.
The first post-command hook reads the prompt even if Icomplete
skips computing its list because another key is waiting."
  (when (and (emacsvox-icomplete--active-p) icomplete-show-matches-on-no-input)
    (let ((text (emacsvox--minibuffer-prompt-text)))
      (setq emacsvox-icomplete--prompt
            (if-let* ((dir (emacsvox-icomplete--directory)))
                (emacsvox-icomplete--file-prompt text dir)
              text)))))

(defun emacsvox-icomplete--index ()
  "Return the selected position in the displayed list.
Horizontal rotation puts the new choice first."
  (if (and icomplete-scroll completion-all-sorted-completions
           (eq completion-all-sorted-completions icomplete--scrolled-completions))
      (length icomplete--scrolled-past)
    0))

(defun emacsvox-icomplete--facts (event index)
  "Describe EVENT on the selected candidate at INDEX."
  (list :role 'candidate :states '(selected) :events (list event)
        :completion-index index))

(defun emacsvox-icomplete--selected (name display)
  "Apply the displayed voices and masks to the choice named NAME.
Use the highlighted text in DISPLAY when it includes the whole name.
Horizontal lists can show just a suffix."
  (let* ((pos (and display (text-property-any 0 (length display)
                                               'icomplete-selected t display)))
         (label (if (and pos (eql pos (string-search name display pos)))
                    (substring display pos (+ pos (length name)))
                  name)))
    (emacsvox-icomplete--choice label (when (emacsvox--buffer-name-prompt-p) 'buffer))))

(defun emacsvox-icomplete--opening (prompt choice)
  "Join PROMPT and CHOICE without repeating a value already read."
  (let ((default (or (car-safe minibuffer-default) minibuffer-default)))
    (cond
     ((and (or (equal choice (emacsvox--completion-default-form default choice))
               (equal choice (minibuffer-contents-no-properties)))
           (or (string-search choice prompt)
               (string-search (emacsvox-aural--feedback-copy choice)
                              (emacsvox-aural--feedback-copy prompt))))
      prompt)
     ((string-blank-p prompt) choice)
     (t (concat (string-trim-right prompt) " " choice)))))

(defun emacsvox-icomplete--present (display prompt moved edited review)
  "Read the new choice in DISPLAY without calling the provider again.
PROMPT is present on entry.  MOVED means explicit choice navigation
and EDITED means the input changed since the previous display.
REVIEW checks the choice after completion left the input alone."
  (let* ((all completion-all-sorted-completions)
         (name (car-safe all))
         (choice (and name (emacsvox-icomplete--selected name display)))
         (key (or (emacsvox-aural--feedback-copy choice) 'empty))
         (previous emacsvox-icomplete--last)
         (directory (emacsvox-icomplete--directory))
         (dot (and directory (equal name "./")))
         (path (emacsvox-aural--feedback-copy directory))
         (changed (and directory (not (equal path emacsvox-icomplete--last-directory))))
         (index (emacsvox-icomplete--index)))
    (setq emacsvox-icomplete--last key emacsvox-icomplete--last-directory path)
    (cond
     ((not choice)
      (when (or moved review changed (and edited (not (eq previous 'empty))))
        (emacsvox-icomplete--no-match (and changed directory))))
     ((or prompt moved review changed
          (and edited (or (not (equal key previous))
                          (and (zerop index) (not (consp (cdr all)))))))
      (emacsvox-aural-submit
       (cond (dot (or prompt directory))
             (prompt (emacsvox-icomplete--opening prompt choice))
             (changed (concat directory " " choice))
             (t choice))
       :module (if fido-mode 'fido 'icomplete) :occasion 'navigation
       :facts (if dot '(:role field :field-kind directory :events (focus-entered))
                (emacsvox-icomplete--facts 'focus-entered index))
       :compatibility-actions (when moved (list (emacsvox-aural-compatibility-icon 'item)))
       :delivery-policy (when (or prompt (not tts-stop-immediately)) 'ordered)
       :interruption-policy (if (or prompt (not tts-stop-immediately)) 'none 'lane))))))

(defvar-local emacsvox-icomplete--review nil
  "Input count for a completion key that left the input unchanged.")

(declare-function emacsvox-advice-completion--protect-buffer-input
                  "emacsvox-advice-completion" (&optional partial))

(defun emacsvox-icomplete--completed (before &optional index)
  "Read the result of completing BEFORE, or request the highlighted choice.
INDEX is supplied when explicitly inserting a selected candidate."
  (when (emacsvox-icomplete--active-p)
    (if (equal before (minibuffer-contents-no-properties))
        ;; Tab can invalidate the cache.  Follow the resulting display.
        (setq emacsvox-icomplete--review num-input-keys)
      (emacsvox-advice-completion--protect-buffer-input t)
      (setq emacsvox-icomplete--last-directory
            (emacsvox-aural--feedback-copy (emacsvox-icomplete--directory)))
      (let* ((text (emacsvox-aural-source-substring (minibuffer-prompt-end) (point-max)))
             (start (and minibuffer-completing-file-name
                         (string-match "[^/]+/?\\'" text))))
        (emacsvox-aural-submit
         (if start (substring text start) text)
         :module (if fido-mode 'fido 'icomplete) :occasion 'state-change
         :facts (if index (emacsvox-icomplete--facts 'completion-input-updated index)
                  '(:role candidate :events (completion-input-updated) :completion-index -1))
         :compatibility-actions (list (emacsvox-aural-compatibility-icon 'complete)))))
    t))

(defun emacsvox-icomplete--insert (original)
  "Read what ORIGINAL inserted on a deliberate force-completion command."
  (if (not (and (emacsvox-icomplete--active-p)
                (ems-interactive-p 'icomplete-force-complete)))
      (funcall original)
    (let ((before (minibuffer-contents-no-properties))
          (index (emacsvox-icomplete--index)))
      (prog1 (funcall original)
        (emacsvox-icomplete--completed before index)))))

(advice-add 'icomplete-force-complete :around #'emacsvox-icomplete--insert)

(defun emacsvox-icomplete--display (original)
  "Follow the choice ORIGINAL displays after a command in this minibuffer."
  (if (not (emacsvox-icomplete--active-p))
      (funcall original)
    (let ((before (overlay-get icomplete-overlay 'after-string))
          (prompt emacsvox-icomplete--prompt)
          (review (eq num-input-keys emacsvox-icomplete--review))
          (previous emacsvox-icomplete--tick))
      (setq emacsvox-icomplete--prompt nil emacsvox-icomplete--review nil)
      (prog1 (funcall original)
        (let* ((after (overlay-get icomplete-overlay 'after-string))
               (display (and (eq (current-buffer) (overlay-buffer icomplete-overlay))
                             (not (eq before after)) after))
               (moved (and previous (memq real-this-command
                                           '(icomplete-forward-completions
                                             icomplete-backward-completions
                                             icomplete-vertical-goto-first
                                             icomplete-vertical-goto-last))))
               (tick (buffer-chars-modified-tick))
               (edited (and previous (/= tick previous)
                            (not (memq real-this-command
                                       '(icomplete-fido-kill minibuffer-complete
                                         icomplete-force-complete))))))
          (setq emacsvox-icomplete--tick tick)
          (cond
           ((and prompt (not (and display (car-safe completion-all-sorted-completions))))
            (let ((tts-stop-immediately nil))
              (tts-with-punctuations 'all (tts-speak prompt))))
           ((or moved (and display (or prompt edited review)))
            (emacsvox-icomplete--present display prompt moved edited review))
           (edited (setq emacsvox-icomplete--last nil))))))))

(advice-add 'icomplete-post-command-hook :around #'emacsvox-icomplete--display)

(declare-function emacsvox--remember-minibuffer-choice "emacsvox-advice-input")
(defvar emacsvox--minibuffer-choice)
(defvar minibuffer--require-match)

(defun emacsvox-icomplete--accept (original)
  "Follow a choice made by ORIGINAL through the minibuffer exit.
A fast Return can precede the first display.  Observe the completion
Emacs actually performs, even when the previous list is unavailable.
Free text bypasses the completion callback."
  (if (not (and (emacsvox-icomplete--active-p)
                (memq ems--interactive-fn-name
                      '(icomplete-force-complete-and-exit icomplete-fido-ret icomplete-ret))))
      (funcall original)
    (let* ((source (current-buffer))
           (module (if fido-mode 'fido 'icomplete))
           (index (emacsvox-icomplete--index))
           (exit (plist-get completion-extra-properties :exit-function))
           (report
            (lambda (text status)
              (prog1 (when exit (funcall exit text status))
                (when (eq source (current-buffer))
                  (emacsvox--remember-minibuffer-choice
                   module (emacsvox-icomplete--facts 'accepted index) 'complete)))))
           (completion-extra-properties
            (plist-put (copy-sequence completion-extra-properties) :exit-function report)))
      ;; Acceptance leaves the command nonlocally.  A refusal returns
      ;; here, including the first key in a two-step confirmation.
      (prog1 (funcall original)
        (when (eq source (current-buffer))
          (setq emacsvox--minibuffer-choice nil)
          (when (and minibuffer--require-match
                     (not (memq minibuffer-completion-confirm
                                '(confirm confirm-after-completion))))
            (emacsvox-icomplete--no-match)))))))

(advice-add 'icomplete-force-complete-and-exit :around #'emacsvox-icomplete--accept)

(defun emacsvox-icomplete--removal-result (name buffer)
  "Report the result of trying to remove NAME, optionally a live BUFFER."
  (let ((refused (buffer-live-p buffer)))
    (emacsvox-aural-submit
     (if refused "Buffer still open" (concat (if buffer "Closed " "Deleted ") name))
     :module 'fido :occasion 'state-change
     :facts (list :role 'candidate
                  :events (if refused '(operation-failed) '(operation-completed)))
     :compatibility-actions
     (unless refused
       (list (emacsvox-aural-compatibility-icon
              (if buffer 'close-object 'delete-object)))))))

(declare-function emacsvox--protect-default-copies "emacsvox-advice-input")

(defun emacsvox-icomplete--removal-question (prompt choice file)
  "Protect CHOICE and the directory of a FILE in Fido's PROMPT.
Emacs expands the path before asking, losing the input properties."
  (let* ((end (if (string-suffix-p "? " prompt) (- (length prompt) 2) (length prompt)))
         (pos (cl-search choice prompt :from-end t :end2 end))
         (directory (and file (file-name-directory (minibuffer-contents-no-properties))))
         (start (minibuffer-prompt-end))
         (limit (+ start (length directory))))
    (when pos
      (setq prompt (concat (substring prompt 0 pos) choice
                           (substring prompt (+ pos (length choice))))))
    (when-let* ((mask (and directory (emacsvox--completion-field-mask limit))))
      (if-let* ((from (cl-search directory prompt :from-end t :end2 (or pos end))))
          (progn
            (emacsvox--protect-default-copies
             (emacsvox-aural-source-substring start limit) nil directory)
            (setq prompt (concat (substring prompt 0 from) directory
                                 (substring prompt (+ from (length directory))))))
        ;; An abbreviated directory can expand into a different string.
        ;; In that case only the path boundaries are reliable.
        (setq prompt (copy-sequence prompt))
        (put-text-property
         (if (string-prefix-p "Delete file " prompt) (length "Delete file ") 0)
         (or pos end) 'emacsvox-aural--password-source mask prompt)))
    prompt))

(defun emacsvox-icomplete--remove (original name category)
  "Confirm removal of NAME in CATEGORY and report how ORIGINAL finished."
  (let* ((buffer (and (eq category 'buffer) (get-buffer name)))
         (choice (emacsvox-icomplete--choice name category))
         (ask (symbol-function 'yes-or-no-p))
         (emacsvox-aural-submission-module 'fido)
         asked accepted)
    ;; Fido discards both the answer and the operation's return value.
    ;; A buffer may ask further questions before allowing the kill.
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (prompt)
                 (if asked (funcall ask prompt)
                   (setq asked t)
                   (setq accepted
                         (funcall ask (emacsvox-icomplete--removal-question
                                       prompt choice (not (eq category 'buffer)))))))))
      (prog1 (funcall original)
        (when accepted
          (emacsvox-icomplete--removal-result choice buffer))))))

(defun emacsvox-icomplete--kill (original)
  "Let ORIGINAL edit input or confirm removal of an existing Fido choice."
  (if (not (and (minibufferp) (ems-interactive-p 'icomplete-fido-kill)
                (>= (point) (icomplete--field-end))))
      (funcall original)
    (let ((name (car-safe (completion-all-sorted-completions)))
          (category (icomplete--category)))
      (cond
       ((not name) (emacsvox-icomplete--no-match) nil)
       ((memq category '(buffer file project-file))
        (emacsvox-icomplete--remove original name category))
       (t (funcall original))))))

(advice-add 'icomplete-fido-kill :around #'emacsvox-icomplete--kill)

(provide 'emacsvox-icomplete)
;;; emacsvox-icomplete.el ends here
