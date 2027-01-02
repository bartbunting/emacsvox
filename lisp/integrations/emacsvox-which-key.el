;;; emacsvox-which-key.el --- Speech-enable Which-Key -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, Which-Key, keybindings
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
;; Which-Key displays available keybindings in a popup after pressing
;; a prefix key. This module speech-enables Which-Key to provide auditory
;; feedback for available bindings, supporting navigation through pages
;; and speaking the current binding options.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'which-key nil 'noerror)

;;;  Silence byte-compiler about special variables:

(defvar which-key--buffer)
(defvar which-key--pages-obj)
(defvar which-key--automatic-display)
(defvar which-key-inhibit)
(defvar emacsvox--message-presenter)

;;;  Forward declarations:

(autoload 'ems-canonicalize-key-description "emacsvox-advice-help")
(declare-function which-key--pages-widths "which-key")
(declare-function which-key--popup-showing-p "which-key")
(declare-function which-key--current-key-string "which-key")
(declare-function emacsvox--help-page-state "emacsvox-advice-help" (name))
(declare-function emacsvox--help-page-window "emacsvox-advice-help" (name previous))
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status"
                  (module text facts occasion &optional icon))

;;;  Map faces to voices:

(voice-setup-add-map
 '((which-key-key-face voice-bolden)
   (which-key-separator-face voice-smoothen)
   (which-key-note-face voice-annotate)
   (which-key-command-description-face voice-monotone)
   (which-key-local-map-description-face voice-brighten)
   (which-key-highlighted-command-face voice-animate)
   (which-key-group-description-face voice-bolden-medium)
   (which-key-special-key-face voice-lighten)
   (which-key-docstring-face voice-annotate)))

;;;  Bookkeeping variables:

(defvar emacsvox-which-key--page-cache nil
  "Cache of last which-key page content for speaking.")

(defvar emacsvox-which-key--auto-speak t
  "When non-nil, automatically speak which-key popups.")

(defvar emacsvox-which-key--display-id 0
  "Identity of the current set of bindings across page turns.")

(defvar emacsvox-which-key--echo 'outside
  "Echo-area text collected while Which-Key displays a page.")

(defvar emacsvox-which-key--undo nil
  "Non-nil for the first parent page displayed by Undo Key.")

;;;  Helper functions:

(defun emacsvox--advice-which-key--propertize-key-around (original key)
  "Keep the full name when ORIGINAL abbreviates a special KEY to one letter."
  (let* ((label (funcall original key))
         (index (and (stringp label) (< (length label) (length key))
                     (text-property-any 0 (length label) 'face 'which-key-special-key-face
                                        label))))
    (when (and index (equal key (emacsvox-aural--feedback-copy key)))
      (put-text-property
       index (1+ index) 'emacsvox-which-key--special
       (substring-no-properties key index (+ 1 index (- (length key) (length label))))
       label))
    label))

(advice-add 'which-key--propertize-key :around
            #'emacsvox--advice-which-key--propertize-key-around '((name . emacsvox)))

(defun emacsvox-which-key--key-name (key next)
  "Speak KEY as in Help.  NEXT is an abbreviated key after a modifier."
  (let ((case-fold-search nil))
    (cond
     ((and next (string-suffix-p "-" key))
      ;; The special key has its own voice.  Keep only the modifiers here.
      (string-remove-suffix (ems-canonicalize-key-description next)
                            (ems-canonicalize-key-description (concat key next))))
     (t
      ;; Which-Key removes angle brackets and can use arrows for Left and Right.
      (when (string-match (rx (or string-start "-" " ")
                              (group (or "backtab" "deletechar" "←" "→")) string-end)
                          key)
        (let ((name (pcase (match-string 1 key)
                      ("←" "<left>") ("→" "<right>")
                      (other (concat "<" other ">")))))
          (setq key (replace-match name t t key 1))))
      (ems-canonicalize-key-description key)))))

(defun emacsvox-which-key--spoken-page (page)
  "Expand only the key labels on PAGE, preserving their voices."
  (let* ((text (emacsvox-aural--replay-copy page t))
         (limit (length text)) (start 0) parts)
    (while (< start limit)
      (let* ((end (next-property-change start text limit))
             (part (substring text start end))
             (special (get-text-property start 'emacsvox-which-key--special text)))
        (when (or special (eq 'which-key-key-face (get-text-property start 'face text)))
          (let ((next (and (< end limit)
                           (get-text-property end 'emacsvox-which-key--special text))))
            (setq part (apply #'propertize
                              (emacsvox-which-key--key-name (or special part) next)
                              (text-properties-at start text)))))
        (push part parts)
        (setq start end)))
    (apply #'concat (nreverse parts))))

(defun emacsvox-which-key--popup-text ()
  "Copy the visible bindings while the popup's visibility rules apply."
  (when (and which-key--pages-obj (buffer-live-p which-key--buffer)
             (not (eq which-key-popup-type 'minibuffer))
             (or (eq which-key-popup-type 'custom) (which-key--popup-showing-p)))
    (with-current-buffer which-key--buffer
      (let ((page (emacsvox-aural-source-substring (point-min) (point-max))))
        ;; One cue identifies the page.  Do not announce each binding
        ;; as a button or split a key name at the button's first letter.
        (remove-list-of-text-properties
         0 (length page)
         '(auditory-icon emacsvox-aural--button-start button category help-echo action)
         page)
        (emacsvox-which-key--spoken-page page)))))

(defun emacsvox-which-key--number ()
  "Return the number of the current page."
  (and which-key--pages-obj (car (which-key--pages-page-nums which-key--pages-obj))))

(defun emacsvox-which-key--page-info ()
  "Return the current position for a list with several pages."
  (when-let* ((page (emacsvox-which-key--number))
              (total (which-key--pages-num-pages which-key--pages-obj)))
    (when (> total 1) (format "page %d of %d" page total))))

(defun emacsvox-which-key--numbered (text)
  "Put the page number first in TEXT, removing only Which-Key's own counter."
  (let* ((page (emacsvox-which-key--number))
         (total (which-key--pages-num-pages which-key--pages-obj))
         (info (emacsvox-which-key--page-info))
         (left (eq which-key-show-prefix 'left))
         (counter (and info (format (if left "%d/%d" "(%d of %d)") page total)))
         (at (and counter (string-search counter text))))
    (when (and at (eq (get-text-property at 'face text)
                      (if left 'which-key-separator-face 'which-key-note-face)))
      (setq text (concat (substring text 0 at) (substring text (+ at (length counter))))))
    (propertize (if info (concat info "\n" text) text)
                emacsvox-aural-object-property
                (list 'which-key-page emacsvox-which-key--display-id page total))))

(defun emacsvox-which-key--present (text occasion &optional icon)
  "Present TEXT and its optional ICON together for OCCASION."
  (let ((facts (append '(:role field :field-kind key-binding)
                       (pcase occasion
                         ('navigation '(:events (focus-entered)))
                         ('state-change '(:events (visibility-changed))))))
        (actions (when icon (list (emacsvox-aural-compatibility-icon icon)))))
    (cond
     (text
      (emacsvox-aural-submit
       text :module 'which-key :occasion occasion :facts facts
       :interruption-policy (if tts-stop-immediately 'lane 'none)
       :compatibility-actions actions))
     (actions
      (emacsvox-aural-submit-actions
       :module 'which-key :occasion occasion :facts facts
       :compatibility-actions actions)))))

(defun emacsvox-which-key--remember-page (text)
  "Return the numbered live TEXT and keep a separate copy for replay."
  (let ((page (emacsvox-which-key--numbered text)))
    (setq emacsvox-which-key--page-cache (emacsvox-aural--replay-copy page))
    page))

;;;  Interactive command to speak cached content:

(defun emacsvox-which-key-speak ()
  "Speak the current or last which-key popup content."
  (interactive)
  (if-let* ((text (emacsvox-which-key--popup-text)))
      (emacsvox-which-key--present (emacsvox-which-key--remember-page text) 'inspection)
    (if emacsvox-which-key--page-cache
        (emacsvox-which-key--present emacsvox-which-key--page-cache 'inspection)
      (message "No which-key content available"))))

;;;  Advice interactive commands:

(defun emacsvox--advice-which-key--echo-around (original text)
  "Capture TEXT for the page that owns it.  Keep the visual echo from ORIGINAL."
  (if (eq emacsvox-which-key--echo 'outside)
      (funcall original text)
    (prog1 (let ((emacsvox-speak-messages nil)) (funcall original text))
      (when (and (not inhibit-message)
                 (or (eq which-key-popup-type 'minibuffer) emacsvox-speak-messages))
        (setq emacsvox-which-key--echo (emacsvox-which-key--spoken-page text))))))

(defun emacsvox--advice-which-key--show-page-around (original &optional delta)
  "Announce the page ORIGINAL displays, including a move by DELTA.
Which-Key's Help dispatcher turns pages without an interactive paging command."
  (let ((before (emacsvox-which-key--number))
        (emacsvox-which-key--echo nil)
        (outer (bound-and-true-p emacsvox--message-presenter)))
    ;; Which-Key clears the truncation notice as soon as it creates the
    ;; popup.  Caching it can silence the next deliberate toggle.
    (prog1
        (let ((emacsvox--message-presenter
               (lambda (args text)
                 (or (and (null message-log-max)
                          (eq (current-buffer) which-key--buffer)
                          (equal (car args) "Truncate long lines %s%s"))
                     (and outer (funcall outer args text))))))
          (funcall original delta))
      (when-let* ((page (emacsvox-which-key--number))
                  (bindings (if (eq which-key-popup-type 'minibuffer)
                                emacsvox-which-key--echo
                              (emacsvox-which-key--popup-text))))
        (let* ((turn (and delta (not (equal before page))))
               (opening (null delta))
               (undo (and opening emacsvox-which-key--undo))
               (occasion (cond ((or turn undo) 'navigation)
                               (opening 'state-change) (t 'inspection)))
               (icon (cond (undo 'item)
                           (turn 'scroll)
                           ((not opening) nil)
                           ((not which-key--automatic-display) 'open-object)
                           (emacsvox-which-key--auto-speak 'help)))
               (status (and (eq which-key-show-prefix 'echo)
                            (not (eq which-key-popup-type 'minibuffer))
                            emacsvox-which-key--echo)))
          (when opening (cl-incf emacsvox-which-key--display-id))
          (when undo (setq emacsvox-which-key--undo nil))
          (let ((text (emacsvox-which-key--remember-page
                       (if status (concat bindings "\n" status) bindings))))
            (emacsvox-which-key--present
             (cond (undo
                    (propertize (if emacsvox-which-key--auto-speak (concat "undo\n" text) "undo")
                                emacsvox-aural-object-property
                                (get-text-property 0 emacsvox-aural-object-property text)))
                   (emacsvox-which-key--auto-speak text)
                   (turn (emacsvox-which-key--page-info)))
             occasion icon)))))))

(defun emacsvox-which-key--without-wrap (original step)
  "Let ORIGINAL page by STEP, handling a page list used as a number."
  (condition-case err
      (funcall original)
    (wrong-type-argument
     ;; Emacs 30 and 31 compare the entire rotated list to the boundary.
     ;; Leave other type errors and working Which-Key versions alone.
     (if (not (and which-key--pages-obj (eq (cadr err) 'number-or-marker-p)
                   (consp (caddr err))
                   (eq (caddr err) (which-key--pages-page-nums which-key--pages-obj))))
         (signal (car err) (cdr err))
       (let ((which-key-inhibit t) (page (emacsvox-which-key--number)))
         (cond
          ((< step 0) (when (> page 1) (which-key-turn-page step)))
          ((< page (which-key--pages-num-pages which-key--pages-obj))
           (which-key-turn-page step))
          (t (which-key-show-standard-help))))))))

(defun emacsvox--advice-which-key-show-next-page-no-cycle-around (original)
  "Move forward with ORIGINAL, opening standard Help at the end."
  (emacsvox-which-key--without-wrap original 1))

(defun emacsvox--advice-which-key-show-previous-page-no-cycle-around (original)
  "Move back with ORIGINAL unless already on the first page."
  (emacsvox-which-key--without-wrap original -1))

(advice-add 'which-key-show-next-page-no-cycle :around
            #'emacsvox--advice-which-key-show-next-page-no-cycle-around
            '((name . emacsvox)))
(advice-add 'which-key-show-previous-page-no-cycle :around
            #'emacsvox--advice-which-key-show-previous-page-no-cycle-around
            '((name . emacsvox)))

(defun emacsvox--advice-which-key--hide-popup-after (&rest _)
  "Announce popup hidden."
  (when (ems-interactive-p 'which-key--hide-popup)
    (tts-stop 'all)
    (emacsvox-icon 'close-object)))

(advice-add
 'which-key--hide-popup :after
 #'emacsvox--advice-which-key--hide-popup-after
 '((name . emacsvox)))

(defun emacsvox--advice-which-key-abort-around (original &rest args)
  "Stop a dismissed popup's reading when ORIGINAL quits with ARGS."
  (if (not (and which-key--pages-obj
                (or (which-key--popup-showing-p) (eq which-key-popup-type 'minibuffer))
                (seq-find #'ems-interactive-p
                          '(which-key-abort which-key-C-h-dispatch which-key-show-keymap))))
      (apply original args)
    ;; Which-Key hides the popup and calls `keyboard-quit' without returning.
    (unwind-protect (apply original args)
      (unless (which-key--popup-showing-p)
        (tts-stop 'all)
        (emacsvox-which-key--present nil 'state-change 'close-object)))))

(advice-add 'which-key-abort :around #'emacsvox--advice-which-key-abort-around
            '((name . emacsvox)))

(defun emacsvox--advice-which-key-undo-key-around (original &rest args)
  "Present Undo with the parent bindings displayed by ORIGINAL with ARGS.
Which-Key can read another key before returning.  Speak on display so
the confirmation cannot interrupt the bindings or a later command."
  (let ((emacsvox-which-key--undo
         (seq-some #'ems-interactive-p
                   '(which-key-undo-key which-key-undo which-key-C-h-dispatch
                     which-key-show-keymap))))
    (apply original args)))

(advice-add
 'which-key-undo-key :around
 #'emacsvox--advice-which-key-undo-key-around
 '((name . emacsvox)))

(defun emacsvox--advice-which-key-show-standard-help-around (original &rest args)
  "Report the bindings page if ORIGINAL displays Help for ARGS."
  (if (not (seq-some #'ems-interactive-p
                     '(which-key-show-standard-help which-key-C-h-dispatch
                       which-key-show-next-page-no-cycle which-key-show-keymap)))
      (apply original args)
    (let ((before (emacsvox--help-page-state "*Help*")))
      (prog1 (apply original args)
        (when (emacsvox--help-page-window "*Help*" before)
          (if (eq which-key--prefix-help-cmd-backup 'describe-prefix-bindings)
              (emacsvox-speak--echo-result
               'which-key "Displayed key bindings in help window" nil 'navigation 'help)
            (emacsvox-which-key--present nil 'navigation 'help)))))))

(advice-add
 'which-key-show-standard-help :around
 #'emacsvox--advice-which-key-show-standard-help-around
 '((name . emacsvox)))

;;;  Toggle auto-speak:

(defun emacsvox-which-key-toggle-auto-speak ()
  "Toggle automatic speaking of which-key popups."
  (interactive)
  (setq emacsvox-which-key--auto-speak (not emacsvox-which-key--auto-speak))
  (emacsvox-speak--echo-result
   'which-key (if emacsvox-which-key--auto-speak
                  "Which-key auto-speak enabled"
                "Which-key auto-speak disabled")
   nil 'state-change (if emacsvox-which-key--auto-speak 'on 'off)))

;;;  Setup:

(defun emacsvox-which-key-setup ()
  "Setup Emacsvox support for Which-Key."
  (advice-add 'which-key--echo :around #'emacsvox--advice-which-key--echo-around
              '((name . emacsvox)))
  (advice-add 'which-key--show-page :around #'emacsvox--advice-which-key--show-page-around
              '((name . emacsvox))))

(eval-after-load "which-key" #'emacsvox-which-key-setup)

(provide 'emacsvox-which-key)

;;; emacsvox-which-key.el ends here
