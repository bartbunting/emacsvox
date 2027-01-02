;;; emacsvox-tab-bar.el --- Speech-enable tab-bar  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop tab-bar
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

;; tab-bar == tabs for window configuration.
;; Speech-enable tab-bar interaction.  If you have
;; @var{browse-url-new-window-flag} set to T to have EWW open Web
;; pages in a new buffer, then set
;; @var{eww-browse-url-new-window-is-tab} to nil to avoid leaking
;; tabs.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-input-protection)
(require 'tab-bar)

(defvar emacsvox--message-presenter)
(defvar emacsvox-last-message)
(declare-function emacsvox--present-code-line "emacsvox-advice-editing")

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (tab-bar voice-bolden)
   (tab-bar-tab voice-animate)
   (tab-bar-tab-inactive voice-smoothen)
   (tab-line voice-lighten)))

;;; Tab changes:

(defun emacsvox-tab-bar--name (tab)
  "Keep the marks on TAB's own title or its automatic buffer name."
  (let ((name (or (alist-get 'name tab) "")))
    (if (alist-get 'explicit-name tab) name (emacsvox--protect-buffer-name name))))

(defun emacsvox-tab-bar--notify (text icon)
  "Read TEXT with one ICON on the usual notification stream."
  (emacsvox-aural-submit-notification
   text :module 'tab-bar
   :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
   :occasion (if (memq icon '(select-object tick-tick)) 'navigation 'state-change)
   :compatibility-actions (list (emacsvox-aural-compatibility-icon icon)))
  text)

(defsubst emacsvox-tab-bar-speak-tab-name ()
  "Speak name of current tab."
  (emacsvox-tab-bar--notify
   (emacsvox-tab-bar--name (assq 'current-tab (funcall tab-bar-tabs-function)))
   'tick-tick))

(defconst emacsvox-tab-bar--switch-commands
  '(tab-next tab-previous tab-select tab-last tab-recent tab-switch
    tab-bar-switch-to-tab tab-bar-select-tab tab-bar-select-tab-by-name
    tab-bar-switch-to-next-tab tab-bar-switch-to-prev-tab
    tab-bar-switch-to-last-tab tab-bar-switch-to-recent-tab))

(defconst emacsvox-tab-bar--open-commands
  '(tab-new tab-new-to tab-duplicate tab-undo tab-window-detach
    tab-bar-new-tab tab-bar-new-tab-to tab-bar-duplicate-tab
    tab-bar-undo-close-tab tab-bar-move-window-to-tab split-tab tab-bar-split-tab))

(defconst emacsvox-tab-bar--close-commands
  '(tab-close tab-close-other tab-close-group tab-bar-close-other-tabs
    tab-bar-close-tab tab-bar-close-tab-by-name tab-bar-close-group-tabs
    merge-tabs tab-bar-merge-tabs))

(defconst emacsvox-tab-bar--move-commands
  '(tab-move tab-move-to tab-bar-move-tab tab-bar-move-tab-to tab-bar-move-tab-backward))

(defun emacsvox-tab-bar--closed-name (name)
  "Echo and speak the actual closed tab NAME once."
  (let ((text (concat "Closed tab " name)))
    (let ((emacsvox-speak-messages nil)) (message "%s" text))
    (emacsvox-aural-submit
     text :module 'tab-bar :occasion 'state-change
     :interruption-policy (if tts-stop-immediately 'lane 'none)
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'close-object)))))

(defun emacsvox-tab-bar--change (target original &rest args)
  "Report TARGET's result after ORIGINAL runs with ARGS.
Tab aliases can call each other.  A switch by name can create a
tab and a hook can block some or all of a requested deletion."
  (if (not (ems-interactive-p target)) (apply original args)
    (let* ((frame (selected-frame))
           (tabs (funcall tab-bar-tabs-function))
           (count (length tabs))
           (index (cl-position 'current-tab tabs :key #'car))
           ;; Completion can hand back an unmarked copy of the name.
           (closing (and (eq target 'tab-bar-close-tab-by-name)
                         (cl-find (car args) tabs :key (lambda (tab) (alist-get 'name tab))
                                  :test #'equal)))
           (name (and closing (emacsvox-tab-bar--name closing)))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (arguments text)
              (or (member (car arguments)
                          '("Selected tab '%s'" "Renamed tab to '%s'" "Added new tab at %s"
                            "Deleted tab and switched to %s" "Deleted all other tabs"))
                  (and outer (funcall outer arguments text))))))
      (prog1 (apply original args)
        (let* ((after (funcall tab-bar-tabs-function))
               (new-count (length after))
               (current (assq 'current-tab after))
               (position (cl-position current after))
               (title (emacsvox-tab-bar--name current)))
          (cond
           ((memq target emacsvox-tab-bar--close-commands)
            (when (or (not (frame-live-p frame)) (< new-count count))
              (if name (emacsvox-tab-bar--closed-name name)
                (emacsvox-tab-bar--notify title 'close-object))))
           ((or (> new-count count) (not (eq frame (selected-frame))))
            (emacsvox-tab-bar--notify title 'open-object))
           ((and position (not (eq index position)))
            (if (memq target emacsvox-tab-bar--move-commands)
                (emacsvox-tab-bar--notify
                 (format "Tab %d of %d, %s" (1+ position) new-count title) 'task-done)
              (emacsvox-tab-bar--notify title 'select-object)))))))))

(dolist (target (append emacsvox-tab-bar--switch-commands emacsvox-tab-bar--open-commands
                        emacsvox-tab-bar--close-commands emacsvox-tab-bar--move-commands))
  (when (commandp target)
    (advice-add target :around (apply-partially #'emacsvox-tab-bar--change target)
                '((name . emacsvox)))))

(defun emacsvox-tab-bar--transfer (target original &rest args)
  "Announce the tab moved by TARGET only once it leaves the starting frame."
  (if (not (ems-interactive-p target)) (apply original args)
    (let* ((frame (selected-frame))
           (tabs (funcall tab-bar-tabs-function))
           (count (length tabs))
           (detach (not (eq target 'tab-bar-move-tab-to-frame)))
           (number (if detach (car args) (nth 2 args)))
           (item (if (integerp number) (nth (1- number) tabs) (assq 'current-tab tabs)))
           (name (emacsvox-tab-bar--name item)))
      (prog1 (apply original args)
        (cond
         ;; A nonpositive count doesn't advance to a destination frame.
         ;; Emacs can still remove the starting frame in this case.
         ((and (not detach) (not (nth 3 args)) (<= (prefix-numeric-value (car args)) 0))
          (unless (frame-live-p frame)
            (emacsvox-speak--window-destination 'close-object)))
         ((or (not (frame-live-p frame))
              (< (length (funcall tab-bar-tabs-function frame)) count))
          (emacsvox-tab-bar--notify name (if detach 'open-object 'task-done))))))))

(dolist (target '(tab-detach tab-bar-detach-tab tab-bar-move-tab-to-frame))
  (advice-add target :around (apply-partially #'emacsvox-tab-bar--transfer target)
              '((name . emacsvox))))

(defun emacsvox-tab-bar--history (original &rest args)
  "Read the window or line restored by ORIGINAL with ARGS."
  (if (not (or (ems-interactive-p 'tab-bar-history-back)
               (ems-interactive-p 'tab-bar-history-forward)))
      (apply original args)
    (let ((before (current-window-configuration)) (start (point)))
      (prog1 (apply original args)
        (cond
         ((not (window-configuration-equal-p before (current-window-configuration)))
          (emacsvox-speak--window-destination 'select-object))
         ((/= start (point))
          (emacsvox--present-code-line 'tab-bar 'large-movement)))))))

(dolist (target '(tab-bar-history-back tab-bar-history-forward))
  (advice-add target :around #'emacsvox-tab-bar--history '((name . emacsvox))))

;;; Tab Switcher commands:

(defun emacsvox-tab-bar--protect-list (buffer)
  "Keep automatic titles protected in the list printed in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((start (+ (point) tab-switcher-column 1))
                    ((< start (pos-eol)))
                    (tab (get-text-property start 'tab))
                    ((not (alist-get 'explicit-name tab)))
                    (name (emacsvox-tab-bar--name tab))
                    ((equal name (buffer-substring-no-properties start (pos-eol)))))
          (emacsvox--restore-inserted-masks start (emacsvox-aural--mask-passwords name)))
        (forward-line 1))))
  buffer)

(advice-add 'tab-switcher-noselect :filter-return #'emacsvox-tab-bar--protect-list
            '((name . emacsvox)))

(defun emacsvox-tab-bar--row (icon &optional hint)
  "Read the visible tab row with ICON and optional HINT."
  (let* ((flag (+ (pos-bol) tab-switcher-column))
         (start (1+ flag))
         (text (when (and (< start (pos-eol)) (get-text-property start 'tab))
                 (emacsvox-aural-source-substring start (pos-eol))))
         (actions (list (emacsvox-aural-compatibility-icon icon))))
    (cond
     (text
      ;; The tab property holds an entire window configuration.
      (remove-list-of-text-properties 0 (length text) '(tab) text)
      (emacsvox-aural-submit
       (concat (when (eq (char-after flag) ?D) "Marked for deletion, ")
               text (when hint (concat ". " hint)))
       :module 'tab-bar :occasion 'navigation :facts '(:events (focus-entered))
       :compatibility-actions actions))
     ((eq icon 'large-movement)
      (emacsvox--present-code-line 'tab-bar icon))
     (t (emacsvox-aural-submit-actions :module 'tab-bar :occasion 'state-change
                                       :compatibility-actions actions)))))

(defun emacsvox-tab-bar--list (original &rest args)
  "Read the initial row of the switcher opened by ORIGINAL with ARGS."
  (if (not (or (ems-interactive-p 'tab-list) (ems-interactive-p 'tab-switcher)))
      (apply original args)
    (let* (hint
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (arguments text)
              (cond
               ((equal (car arguments) "Commands: d, x; RET; q to quit; ? for help.")
                (when (and emacsvox-speak-messages (not inhibit-message)
                           (not (and (bound-and-true-p ems--message-filter)
                                     (string-match-p ems--message-filter text))))
                  (setq hint text))
                t)
               ((equal (car arguments) "Added new tab at %s") t)
               (outer (funcall outer arguments text))))))
      (prog1 (apply original args)
        (when (derived-mode-p 'tab-switcher-mode)
          (when hint (setq emacsvox-last-message (emacsvox-aural--replay-copy hint)))
          (emacsvox-tab-bar--row 'open-object hint))))))

(dolist (target '(tab-list tab-switcher))
  (advice-add target :around #'emacsvox-tab-bar--list '((name . emacsvox))))

(defun emacsvox-tab-bar--mark-count ()
  "Count flags that Tab Switcher can execute."
  (save-excursion
    (goto-char (point-min))
    (let ((pattern (concat "^" (make-string tab-switcher-column ?\s) "D"))
          (count 0))
      (save-match-data
        (while (re-search-forward pattern nil t)
          (when (get-text-property (point) 'tab) (cl-incf count))))
      count)))

(defun emacsvox-tab-bar--switcher (target original &rest args)
  "Read TARGET's actual result after calling ORIGINAL with ARGS."
  (if (not (ems-interactive-p target)) (apply original args)
    (let* ((start (pos-bol))
           (action (pcase target
                     ((or 'tab-switcher-delete 'tab-switcher-delete-backwards) 'delete-object)
                     ((or 'tab-switcher-unmark 'tab-switcher-backup-unmark) 'unmark-object)))
           (marks (and action (emacsvox-tab-bar--mark-count)))
           (count (and (memq target '(tab-switcher-select tab-switcher-execute))
                       (length (funcall tab-bar-tabs-function)))))
      (prog1 (apply original args)
        (cond
         (count
          (when (< (length (funcall tab-bar-tabs-function)) count)
            (if (eq target 'tab-switcher-select)
                (emacsvox--present-code-line 'tab-bar 'select-object)
              (emacsvox-tab-bar--row 'task-done))))
         ((and action (/= marks (emacsvox-tab-bar--mark-count)))
          (emacsvox-tab-bar--row action))
         ((/= start (pos-bol))
          (emacsvox-tab-bar--row 'large-movement)))))))

(dolist (target '(tab-switcher-select tab-switcher-execute
                  tab-switcher-prev-line tab-switcher-next-line
                  tab-switcher-unmark tab-switcher-backup-unmark
                  tab-switcher-delete tab-switcher-delete-backwards))
  (advice-add target :around (apply-partially #'emacsvox-tab-bar--switcher target)
              '((name . emacsvox))))

(provide 'emacsvox-tab-bar)

;;; emacsvox-tab-bar.el ends here
