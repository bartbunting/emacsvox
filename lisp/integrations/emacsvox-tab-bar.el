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
         ((not (compare-window-configurations before (current-window-configuration)))
          (emacsvox-speak--window-destination 'select-object))
         ((/= start (point))
          (emacsvox--present-code-line 'tab-bar 'large-movement)))))))

(dolist (target '(tab-bar-history-back tab-bar-history-forward))
  (advice-add target :around #'emacsvox-tab-bar--history '((name . emacsvox))))

;;; Tab Switcher commands:

(cl-loop
 for target in '(tab-list tab-switcher)
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue after interactively opening the Tab Switcher."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'open-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-tab-switcher-execute-after (&rest _)
  "Cue after interactively deleting marked tabs."
  (when (ems-interactive-p 'tab-switcher-execute)
    (emacsvox-icon 'task-done)))

(advice-add
 'tab-switcher-execute :after
 #'emacsvox--advice-tab-switcher-execute-after
 '((name . emacsvox)))

(cl-loop
 for target in '(tab-switcher-prev-line tab-switcher-next-line)
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactive Tab Switcher movement."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'large-movement)
         (emacsvox-speak-line)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in '(tab-switcher-unmark tab-switcher-backup-unmark)
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactively unmarking a tab."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'unmark-object)
         (emacsvox-speak-line)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in '(tab-switcher-delete tab-switcher-delete-backwards)
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactively marking a tab for deletion."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'delete-object)
         (emacsvox-speak-line)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-tab-switcher-select-after (&rest _)
  "Cue and speak after interactively selecting a tab."
  (when (ems-interactive-p 'tab-switcher-select)
    (emacsvox-icon 'select-object)
    (emacsvox-speak-line)))

(advice-add
 'tab-switcher-select :after
 #'emacsvox--advice-tab-switcher-select-after
 '((name . emacsvox)))

(provide 'emacsvox-tab-bar)

;;; emacsvox-tab-bar.el ends here
