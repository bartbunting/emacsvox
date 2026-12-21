;;; emacsvox-erc.el --- speech-enable erc -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, erc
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
;; erc.el is a modern Emacs client for IRC including color
;; and font locking support. 
;; erc.el - an Emacs IRC client (by Alexander L. Belikoff)
;; http://www.cs.cmu.edu/~berez/irc/erc.el

;;; Code:

;;  required modules
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'erc)
;;;   variables

(cl-declaim (special emacsvox-sounds-dir))

;;;  personalities 

(defgroup emacsvox-erc nil
  "Emacsvox extension for IRC client ERC."
  :group 'emacsvox
  :prefix "emacsvox-erc-")

(defcustom emacsvox-erc-ignore-notices t
  "When non-nil, skip automatic feedback for ordinary ERC notices.
Error notices still follow the room's monitoring settings.  You can
read any notice explicitly in its buffer."
  :type 'boolean
  :group 'emacsvox-erc)

(voice-setup-add-map
 '(
   (erc-direct-msg-face voice-animate)
   (erc-input-face voice-smoothen)
   (erc-bold-face voice-bolden)
   (erc-inverse-face voice-lighten-extra)
   (erc-underline-face voice-brighten-medium)
   (erc-prompt-face voice-animate)
   (erc-action-face voice-monotone-extra)
   (erc-error-face voice-bolden-and-animate)
   (erc-dangerous-host-face voice-brighten-extra)
   (erc-pal-face voice-animate-extra)
   (erc-keyword-face voice-animate)
   ))

;;;   helpers

;;;  advice interactive commands
(cl-declaim (special emacsvox-pronounce-internet-smileys-pronunciations))
(emacsvox-pronounce-augment
 'erc-mode
 emacsvox-pronounce-internet-smileys-pronunciations)

(defvar voice-lock-mode)

(defun emacsvox--advice-erc-mode-after (&rest _)
  "Turn on voice lock mode."
  (emacsvox-pronounce-refresh-pronunciations)
  (setq voice-lock-mode t))

(advice-add 'erc-mode :after #'emacsvox--advice-erc-mode-after)

(defun emacsvox--advice-erc-select-after (&rest _)
  "Announce an interactively selected ERC buffer."
  (when (ems-interactive-p 'erc-select)
    (emacsvox-icon 'open-object) (emacsvox-speak-mode-line)))

(advice-add 'erc-select :after #'emacsvox--advice-erc-select-after)

(defun emacsvox--advice-erc-send-current-line-around (original &rest args)
  "Call ORIGINAL with ARGS and cue only input accepted by ERC."
  (if (not (ems-interactive-p 'erc-send-current-line))
      (apply original args)
    ;; Ignored blank lines and aborted input also return normally.
    (let* (completed
           (erc-send-completed-hook
            (cons (lambda (_line) (setq completed t)) erc-send-completed-hook)))
      (prog1 (apply original args)
        (when completed (emacsvox-icon 'select-object))))))

(advice-add 'erc-send-current-line :around
            #'emacsvox--advice-erc-send-current-line-around)

;;;  monitoring chatrooms 
(defvar emacsvox-erc-room-monitor nil
  "Local to each chat room. If turned on,
user is notified about activity in the room.")
(make-variable-buffer-local 'emacsvox-erc-room-monitor)

(defvar emacsvox-erc-people-to-monitor nil
  "List of strings specifying people to monitor in a given room.")

(make-variable-buffer-local
 'emacsvox-erc-people-to-monitor)

(defvar emacsvox-erc-monitor-my-messages t
  "If T, then messages to your specified nick will be
spoken.")

(make-variable-buffer-local 'emacsvox-erc-monitor-my-messages)

(defcustom emacsvox-erc-my-nick ""
  "My IRC nick."
  :type 'string
  :group 'emacsvox-erc)

(defun emacsvox-erc--nick (name)
  "Return the nickname from a typed NAME or a saved sender label."
  (save-match-data
    (when (string-match "\\`<\\([^>\n]+\\)>\\'" name)
      (setq name (match-string 1 name)))
    (substring name (or (string-match "[^~&@%+]" name) 0))))

(defun emacsvox-erc--sender (text)
  "Return the sender of TEXT and the position after the sender label.
Prefer ERC's own nickname, even when a display name or timestamp is
present.  Also recognise plain chat and action lines without properties."
  (save-match-data
    (let* ((limit (length text))
           (start (text-property-not-all 0 limit 'erc--speaker nil text))
           (nick (and start (get-text-property start 'erc--speaker text))))
      (cond
       ((stringp nick)
        (let* ((end (next-single-property-change start 'erc--speaker text limit))
               (shown (substring text start end)))
          (cons (if (equal nick shown) shown nick) end)))
       ((string-match "\\`<\\([^> \t\n]+\\)>" text)
        (cons (emacsvox-erc--nick (match-string 1 text)) (match-end 0)))
       ((string-match "\\`\\*[ \t]+\\([^ \t\n]+\\)" text)
        (cons (emacsvox-erc--nick (match-string 1 text)) (match-end 0)))))))

(defun emacsvox-erc--same-person-p (a b)
  "Compare nicknames A and B using this connection's IRC case rules."
  (erc-nick-equal-p (emacsvox-erc--nick a) (emacsvox-erc--nick b)))

(defun emacsvox-erc--suggest-person ()
  "Offer the speaker on this line or the nearest preceding message."
  (save-excursion
    (beginning-of-line)
    (let ((more t) name)
      (while (and more (not name))
        (when (or (memq (char-after) '(?< ?*))
                  (text-property-not-all (point) (pos-eol) 'erc--speaker nil))
          (setq name (car (emacsvox-erc--sender
                           (emacsvox-aural-source-substring (point) (pos-eol))))))
        (setq more (zerop (forward-line -1))))
      (when name
        ;; The prompt must stay editable even on a read-only chat line.
        (let ((copy (substring-no-properties name)))
          (dotimes (pos (length name))
            (dolist (property '(personality secret emacsvox-aural--password-source))
              (when-let* ((value (get-text-property pos property name)))
                (put-text-property pos (1+ pos) property value copy))))
          (concat "<" copy ">"))))))

(defun emacsvox-erc-read-person (action)
  "Prompt for an ERC nickname on which to perform ACTION."
  (let ((minibuffer-allow-text-properties t))
    (read-from-minibuffer (format "%s person: " (string-trim action))
                          (emacsvox-erc--suggest-person))))

(defun emacsvox-erc--report-monitor (text &optional icon)
  "Display and speak TEXT once, with ICON only for a change."
  (let ((emacsvox-speak-messages nil))
    (prog1 (message "%s" text)
      (emacsvox-aural-submit
       text :module 'erc :occasion 'state-change
       :compatibility-actions (and icon (list (emacsvox-aural-compatibility-icon icon)))))))

(defun emacsvox-erc-add-name-to-monitor (name &optional quiten-pronunciation)
  "Monitor NAME in this room, including actions and status-prefixed messages.
With a prefix argument, add a local pronunciation that silences NAME."
  (interactive (list (emacsvox-erc-read-person "Add") current-prefix-arg))
  (unless (eq major-mode 'erc-mode)
    (error "Not in an ERC buffer."))
  (when quiten-pronunciation
    (emacsvox-pronounce-add-local-entry name ""))
  (if (cl-find name emacsvox-erc-people-to-monitor :test #'emacsvox-erc--same-person-p)
      (emacsvox-erc--report-monitor "Already monitored")
    (push name emacsvox-erc-people-to-monitor)
    (emacsvox-erc--report-monitor
     (concat "Monitoring " (emacsvox-erc--nick name)) 'select-object)))

(defun emacsvox-erc-delete-name-from-monitor (name)
  "Stop monitoring NAME in this room."
  (interactive (list (emacsvox-erc-read-person "Delete")))
  (unless (eq major-mode 'erc-mode)
    (error "Not in an ERC buffer."))
  (if (not (cl-find name emacsvox-erc-people-to-monitor :test #'emacsvox-erc--same-person-p))
      (emacsvox-erc--report-monitor "Not monitored")
    (setq emacsvox-erc-people-to-monitor
          (cl-remove name emacsvox-erc-people-to-monitor :test #'emacsvox-erc--same-person-p))
    (emacsvox-erc--report-monitor
     (concat "Stopped monitoring " (emacsvox-erc--nick name)) 'delete-object)))

(defcustom emacsvox-erc-speak-all-participants nil
  "Speak all things said if t."
  :type 'boolean
  :group 'emacsvox-erc)

(make-variable-buffer-local 'emacsvox-erc-speak-all-participants)

(defun emacsvox-erc--mentions-nick-p (string nick &optional body)
  "Match a whole IRC nickname NICK in STRING starting at BODY."
  (when (and (stringp nick) (not (string-blank-p nick)))
    (save-match-data
      (let ((start (or body (cdr (emacsvox-erc--sender string)) 0)))
        (cl-loop while (string-match erc-valid-nick-regexp string start)
                 do (setq start (match-end 0))
                 thereis (erc-nick-equal-p nick (match-string 0 string)))))))

(defun emacsvox-erc-compute-message (string _buffer)
  "Return STRING if this room monitors the sender or a nickname in the message."
  (let* ((speaker (emacsvox-erc--sender string))
         (sender (or (car speaker) (car (split-string string)))))
    (when (or emacsvox-erc-speak-all-participants
              (and sender (not (string-prefix-p "***" string))
                   (cl-find sender emacsvox-erc-people-to-monitor
                            :test #'emacsvox-erc--same-person-p))
              (and emacsvox-erc-monitor-my-messages
                   (emacsvox-erc--mentions-nick-p
                    string emacsvox-erc-my-nick (or (cdr speaker) 0))))
      string)))

(defvar emacsvox-erc--notice-context nil
  "Target and error status while ERC formats a notice.")

(defun emacsvox--advice-erc-display-message-around (original parsed type buffer &rest args)
  "Keep the notice TYPE and BUFFER while ORIGINAL formats PARSED and ARGS."
  (let* ((types (ensure-list type))
         (emacsvox-erc--notice-context
          (and (memq 'notice types) (cons buffer (memq 'error types)))))
    (apply original parsed type buffer args)))

(advice-add 'erc-display-message :around #'emacsvox--advice-erc-display-message-around)

(defun emacsvox--advice-erc-make-notice-around (original message)
  "Identify a notice from ORIGINAL independently of how ERC highlights MESSAGE."
  (let* ((target (car emacsvox-erc--notice-context))
         (ordinary (not (cdr emacsvox-erc--notice-context)))
         ;; ERC can echo the message before applying insertion filters.
         ;; Let a monitored room present only the accepted line.
         (quiet (with-current-buffer (if (buffer-live-p target) target (current-buffer))
                  (or emacsvox-erc-room-monitor
                      (and ordinary emacsvox-erc-ignore-notices))))
         (emacsvox-speak-messages (and emacsvox-speak-messages (not quiet)))
         (notice (funcall original message)))
    (when (and ordinary (> (length notice) 0))
      (put-text-property 0 1 'emacsvox-erc--notice t notice))
    notice))

(advice-add 'erc-make-notice :around #'emacsvox--advice-erc-make-notice-around)

(defun emacsvox-erc--ignore-notice-p (string)
  "Check STRING after ERC has applied any additional error highlighting."
  (and emacsvox-erc-ignore-notices
       (get-text-property 0 'emacsvox-erc--notice string)
       (not (memq 'erc-error-face
                  (ensure-list (get-text-property 0 'font-lock-face string))))))

(ems-generate-switcher
 'emacsvox-erc-toggle-speak-all-participants
 'emacsvox-erc-speak-all-participants
 "Toggle state of ERC speak all participants..
Interactive 
PREFIX arg means toggle the global default value, and then
set the current local value to the result.")

(defvar emacsvox-erc--accepted-range nil
  "Bounds of the message accepted by the current ERC insertion.")

(defun emacsvox-erc--remember-insertion ()
  "Record the range ERC narrowed to after filtering and formatting."
  (setq emacsvox-erc--accepted-range
        (cons (copy-marker (point-min)) (copy-marker (point-max)))))

(defun emacsvox-erc--present-insertion (start end)
  "Present the accepted ERC message between START and END."
  (save-restriction
    (widen)
    (let ((emacsvox-speak-messages nil)
          (msg (emacsvox-aural--feedback-copy
                (string-remove-suffix
                 "\n" (emacsvox-aural-source-substring start end)) t)))
      (unless (string-blank-p msg)
        (emacsvox-icon 'progress)
        (message "%s" (substring-no-properties (emacsvox-aural--feedback-copy msg)))
        (tts-with-punctuations tts-punctuation-mode
          (tts-speak msg))))))

(defun emacsvox--advice-erc-insert-line-around (original string buffer)
  "Let ORIGINAL insert STRING into BUFFER and announce only an accepted message."
  (let ((room (or buffer
                  (and (boundp 'erc-server-process) (processp erc-server-process)
                       (process-buffer erc-server-process)))))
    (if (not (and (stringp string) (buffer-live-p room)
                  (buffer-local-value 'emacsvox-erc-room-monitor room)))
        (funcall original string buffer)
      (with-current-buffer room
        ;; A rejected line never reaches this hook.  Wait for insertion
        ;; to finish so the copy includes every change made by ERC.
        (let ((emacsvox-erc--accepted-range nil)
              (erc-insert-post-hook
               (append erc-insert-post-hook '(emacsvox-erc--remember-insertion))))
          (prog1 (funcall original string buffer)
            (when (and emacsvox-erc--accepted-range
                       (not (emacsvox-erc--ignore-notice-p string))
                       (emacsvox-erc-compute-message string room))
              (emacsvox-erc--present-insertion
               (car emacsvox-erc--accepted-range) (cdr emacsvox-erc--accepted-range)))))))))

(advice-add 'erc-insert-line :around
            #'emacsvox--advice-erc-insert-line-around)

(ems-generate-switcher 'emacsvox-erc-toggle-room-monitor
                       'emacsvox-erc-room-monitor
                       "Toggle state of ERC room monitor.
Interactive 
PREFIX arg means toggle the global default value, and then
set the current local value to the result.")

(ems-generate-switcher 'emacsvox-erc-toggle-my-monitor
                       'emacsvox-erc-monitor-my-messages
                       "Toggle state of ERC  monitor of my messages.
Interactive PREFIX arg means toggle the global default value, and then
set the current local value to the result.")

;;;  silence server messages 

(defun emacsvox--advice-erc-parse-server-response-around
    (orig-fun &rest args)
  "Run the ERC server parser once with automatic message speech silenced."
  (let ((emacsvox-speak-messages nil))
    (apply orig-fun args)))

(advice-add 'erc-parse-server-response :around
            #'emacsvox--advice-erc-parse-server-response-around)

;;;  define emacsvox keys
(cl-declaim (special erc-mode-map))
(when (and (boundp 'erc-mode-map)
           (keymapp erc-mode-map))
  (define-key erc-mode-map
              (kbd "C-c SPC") 'emacsvox-erc-toggle-speak-all-participants)
  (define-key erc-mode-map (kbd "C-c m")
              'emacsvox-erc-toggle-my-monitor)
  (define-key erc-mode-map (kbd "C-c C-m") 'emacsvox-erc-toggle-room-monitor)
  (define-key erc-mode-map (kbd "C-c C-a")
              'emacsvox-erc-add-name-to-monitor)
  (define-key erc-mode-map
              (kbd "C-c C-d") 'emacsvox-erc-delete-name-from-monitor))

;;;  cricket rules 
(defvar emacsvox-erc-cricket-bowling-figures-pattern
  " [0-9]+-[0-9]+-[0-9]+-[0-9] "
  "Pattern for matching bowling figures.")

(defun emacsvox-erc-cricket-convert-bowling-figures (pattern)
  "Pronounce bowling figures in cricket."
  (let ((fields (split-string pattern "-")))
    (format " %s for %s off %s overs with %s maidens "
            (cond
             ((string-equal "0" (cl-fourth fields)) 
              "none")
             (t (cl-fourth fields)))
            (cl-third fields)
            (cl-first fields)
            (cond
             ((string-equal "0" (cl-second fields)) 
              "no")
             (t (cl-second fields))))))

(defvar emacsvox-erc-cricket-4-6-pattern
  " [0-9]+x[46]"
  "Matches pattern used to  score number of fours and sixes in IRC #cricket.")

(defun emacsvox-erc-cricket-convert-4-6-pattern (pattern)
  "Convert 4/6 pattern for IRC cricket channels."
  (format "%s %s"
          (substring pattern 0 -2)
          (cond
           ((string-equal "4" 
                          (substring pattern -1))
            "fours")
           (t "sixes"))))
(defun emacsvox-erc-setup-cricket-rules ()
  "Set up #cricket channels."
  (interactive)
  (emacsvox-pronounce-add-local-entry
   "km/h," " kays, ")
  (emacsvox-pronounce-add-local-entry
   emacsvox-erc-cricket-bowling-figures-pattern
   (cons 're-search-forward
         'emacsvox-erc-cricket-convert-bowling-figures))
  (emacsvox-pronounce-add-local-entry
   emacsvox-erc-cricket-4-6-pattern
   (cons 're-search-forward
         'emacsvox-erc-cricket-convert-4-6-pattern))
  (emacsvox-pronounce-add-local-entry
   " [0-9]+nb"
   (cons
    're-search-forward
    #'(lambda (pattern)
        (format "%s no balls "
                (substring pattern 0 -2)))))
  (emacsvox-pronounce-add-local-entry
   "[0-9]+b"
   (cons
    're-search-forward
    #'(lambda (pattern)
        (format "%s balls "
                (substring pattern 0 -1)))))
  (emacsvox-pronounce-add-local-entry
   " [0-9]+w "
   (cons
    're-search-forward
    #'(lambda (pattern)
        (format "%s wides "
                (substring pattern 0 -1)))))
  (tts-set-punctuations 'some))

(provide 'emacsvox-erc)

;;; emacsvox-erc.el ends here
