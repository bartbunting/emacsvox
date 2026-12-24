;;; emacsvox-wizards.el --- Magic -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop Wizards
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

;; Contains various wizards for the Emacsvox desktop.

;;; Code:

;;; Forward variable declarations:

(defvar default-directory)
(defvar emacsvox-copy-associated-location)
(defvar emacsvox-copy-file-location-history)
(defvar emacsvox-pronounce-date-mm-dd-yyyy-pattern)
(defvar emacsvox-pronounce-date-yyyy-mm-dd-pattern)
(defvar emacsvox-pronounce-date-yyyymmdd-pattern)
(defvar emacsvox-wizards--project-shell-directory)
(defvar emacsvox-wizards--shells-table)
(defvar emacsvox-wizards-content-extensions)
(defvar emacsvox-wizards-mm-dd-yyyy-date-pronounce)
(defvar emacsvox-wizards-pdf-to-text-options)
(defvar emacsvox-wizards-pdf-to-text-program)
(defvar emacsvox-wizards-vc-console)
(defvar emacsvox-wizards-vc-viewer-command)
(defvar emacsvox-wizards-yyyy-mm-dd-date-pronounce)
(defvar emacsvox-wizards-yyyymmdd-date-pronounce)
(defvar gmaps-location-table)
(defvar gmaps-my-address)
(defvar last-input-event)
(defvar locate-command)
(defvar locate-make-command-line)
(defvar major-mode)
(defvar minibuffer-history)
(defvar temporary-file-directory)

;;   Required modules:

(eval-when-compile
  (require 'cl-lib))
(require 'cl-extra)
(eval-when-compile
  (require 'subr-x)
  (require 'derived)
  (require 'light)
  (require 'let-alist))
(require 'g-utils)
(require 'gmaps)
(require 'find-func)
(require 'comint)
(require 'shell)
(require 'dired)
(require 'org)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-we)
(require 'color)
(eval-when-compile
  (require 'calendar)
  (require 'cus-edit)
  (require 'desktop)
  (require 'emacsvox-table-ui)
  (require 'emacsvox-xslt)
  (require 'find-dired)
  (require 'gweb)
  (require 'lisp-mnt)
  (require 'org)
  (require 'shell)
  (require 'solar)
  (require 'term)
  (require 'texinfo))
(require 'emacsvox-url-template)
(declare-function word-at-point "thingatpt" (&optional no-properties))
(declare-function sox-play "sox" t)

;;; Forward Decls:

(declare-function emacsvox-forms-find-file "emacsvox-forms" (filename))
(declare-function emacsvox-toggle-inaudible-or-comint-autospeak "emacsvox-comint" ())
(declare-function ntc-name-this-color "ext:name-this-color" (color-code))
(declare-function ntc-shade-this-color "ext:name-this-color" (color-code))
(declare-function ntc--get-closest-color "ext:name-this-color" (color-code))
(declare-function ntc--struct-name "ext:name-this-color" (color) t)
(declare-function ntc--struct-shade "ext:name-this-color" (color) t)
(declare-function org-table-previous-row "emacsvox-org" nil)
(declare-function
 emacsvox-org-table-speak-current-element "emacsvox-org-tables" nil)
(declare-function emacsvox-org-table-speak-coordinates "emacsvox-org-tables" nil)
(declare-function emacsvox-org-table-speak-both-headers-and-element
                  "emacsvox-org-tables" nil)
(declare-function emacsvox-org-table-speak-row-header-and-element
                  "emacsvox-org-tables" nil)
(declare-function emacsvox-org-table-speak-column-header-and-element
                  "emacsvox-org-tables" nil)
;;; Appease Emacs-30:

(declare-function iimage-recenter "iimage" (&optional arg))

;;; defgroup:
(defgroup emacsvox-wizards nil
  "Wizards for the Emacsvox desktop."
  :group 'emacsvox
  :prefix "emacsvox-wizards-")

;;; Read JSON file:

(defsubst ems--json-read-file (filename)
  "Use native json implementation if available to read json file."
  (cond
   ((fboundp 'json-parse-buffer)
    (with-current-buffer (find-file-noselect filename)
      (goto-char (point-min))
      (prog1
          (json-parse-buffer :object-type 'alist)
        (kill-buffer ))))
   (t (json-read-file filename))))

;;;   Emacsvox News and Documentation

;;;###autoload
(defun emacsvox-view-emacsvox-news ()
  "Display emacsvox News for a given version."
  (interactive)
  
  (find-file-read-only
   (expand-file-name
    (completing-read "News: "
                     (directory-files emacsvox-etc-directory nil "NEWS*"))
    emacsvox-etc-directory))
  (emacsvox-icon 'news)
  (org-mode)
  (org-next-visible-heading 1)
  (emacsvox-speak-line))

;;;###autoload
(defun emacsvox-view-emacsvox-tips ()
  "Browse  Emacsvox productivity tips."
  (interactive)
  
  (emacsvox-xslt-without-xsl
   (browse-url
    (format "file:///%stips.html"
            emacsvox-etc-directory)))
  (emacsvox-icon 'help)
  (emacsvox-speak-mode-line))

;;;  utility function to copy documents:

(defvar emacsvox-copy-file-location-history nil
  "History list for prompting for a copy location.")

(defvar emacsvox-copy-associated-location nil
  "Buffer local variable that records where we copied this document last.")

(make-variable-buffer-local
 'emacsvox-copy-associated-location)

(defun emacsvox-copy-current-file ()
  "Copy file visited in current buffer to new location.
Prompts for the new location and preserves modification time
  when copying.  If location is a directory, the file is copied
  to that directory under its current name ; if location names
  a file in an existing directory, the specified name is
  used.  Asks for confirmation if the copy will result in an
  existing file being overwritten."
  (interactive)
  (let ((file (or (buffer-file-name)
                  (error "Current buffer is not visiting any file")))
        (location (read-file-name
                   "Copy current file to location: "
                   emacsvox-copy-associated-location ;default
                   (car
                    emacsvox-copy-file-location-history)))
        (minibuffer-history (or
                             emacsvox-copy-file-location-history
                             minibuffer-history)))
    (setq emacsvox-copy-associated-location location)
    (when (file-directory-p location)
      (unless
          (string-equal location (car emacsvox-copy-file-location-history))
        (push location emacsvox-copy-file-location-history))
      (setq location
            (expand-file-name
             (file-name-nondirectory file)
             location)))
    (copy-file
     file location
     1                                  ;prompt before overwriting
     t                                  ;preserve
                                        ;modification time
     )
    (emacsvox-icon 'select-object)
    (message "Copied current document to %s" location)))

(defun emacsvox-link-current-file ()
  "Link (hard link) file visited in current buffer to new location.
Prompts for the new location and preserves modification time
  when linking.  If location is a directory, the file is copied
  to that directory under its current name ; if location names
  a file in an existing directory, the specified name is
  used.  Signals an error if target already exists."
  (interactive)
  (let ((file (or (buffer-file-name)
                  (error "Current buffer is not visiting any file")))
        (location (read-file-name
                   "Link current file to location: "
                   emacsvox-copy-associated-location ;default
                   (car
                    emacsvox-copy-file-location-history)))
        (minibuffer-history (or
                             emacsvox-copy-file-location-history
                             minibuffer-history)))
    (setq emacsvox-copy-associated-location location)
    (when (file-directory-p location)
      (unless
          (string-equal location (car emacsvox-copy-file-location-history))
        (push location emacsvox-copy-file-location-history))
      (setq location
            (expand-file-name
             (file-name-nondirectory file)
             location)))
    (add-name-to-file
     file location)
    (emacsvox-icon 'select-object)
    (message "Linked current document to %s" location)))

(defun emacsvox-symlink-current-file ()
  "Link (symbolic link) file visited in current buffer to new location.
Prompts for the new location and preserves modification time
  when linking.  If location is a directory, the file is copied
  to that directory under its current name ; if location names
  a file in an existing directory, the specified name is
  used.  Signals an error if target already exists."
  (interactive)
  (let ((file (or (buffer-file-name)
                  (error "Current buffer is not visiting any file")))
        (location (read-file-name
                   "Symlink current file to location: "
                   emacsvox-copy-associated-location ;default
                   (car
                    emacsvox-copy-file-location-history)))
        (minibuffer-history (or
                             emacsvox-copy-file-location-history
                             minibuffer-history)))
    (setq emacsvox-copy-associated-location location)
    (when (file-directory-p location)
      (unless
          (string-equal location (car emacsvox-copy-file-location-history))
        (push location emacsvox-copy-file-location-history))
      (setq location
            (expand-file-name
             (file-name-nondirectory file)
             location)))
    (make-symbolic-link
     file location)
    (emacsvox-icon 'select-object)
    (message "Symlinked  current doc>ument to %s" location)))

;;;  pop up messages buffer

;;;###autoload
(defun emacsvox-speak-popup-messages ()
  "Pop up Messages  and switch to it."
  (interactive)
  (select-window (view-echo-area-messages))
  (emacsvox-icon 'open-object)
  (emacsvox-read-previous-line))

(defvar emacsvox-speak-network-interfaces-list
  (ems--get-active-network-interfaces)
  "Used when prompting for an interface to query.")

;;;  Show active network interfaces

(defun emacsvox-speak-hostname ()
  "Speak host name."
  (interactive)
  (message (system-name)))

;;;  Elisp Utils:

(defun emacsvox-wizards-next-interactive-defun ()
  "Move point to the next interactive defun"
  (interactive)
  (end-of-defun)
  (re-search-forward "^ *(interactive")
  (beginning-of-defun)
  (emacsvox-speak-line))

;;;   simple phone book

(defcustom emacsvox-speak-telephone-directory
  (expand-file-name "tel-dir" emacsvox-user-directory)
  "File holding telephone directory.
This is just a text file, and we use grep to search it."
  :group 'emacsvox-speak
  :type 'string)

(defvar emacsvox-speak-telephone-directory-command
  "grep -i "
  "Command used to look up names in the telephone directory.")

;;;###autoload
(defun emacsvox-speak-telephone-directory (&optional edit)
  "Lookup and display a phone number.
With prefix arg, opens the phone book for editing."
  (interactive "P")
  (cond
   (edit
    (funcall-interactively #'find-file emacsvox-speak-telephone-directory))
   ((file-exists-p emacsvox-speak-telephone-directory)
    (emacsvox-shell-command
     (format "%s %s %s"
             emacsvox-speak-telephone-directory-command
             (read-from-minibuffer "Lookup number for: ")
             emacsvox-speak-telephone-directory)))
   (t (error "First create your phone directory in %s"
             emacsvox-speak-telephone-directory))))

;;;  find file as root

;; http://emacs-fu.blogspot.com/
;; 2013/03/editing-with-root-privileges-once-more.html
;;;###autoload
(defun emacsvox-wizards-find-file-as-root (file)
  "Automatically edit file with root-privileges (using
tramp/sudo), if the file is not writable by user."
  (interactive
   (list
    (cond
     ((eq major-mode 'dired-mode) (dired-file-name-at-point))
     (t (ido-read-file-name "Edit as root: ")))))
  (unless (file-writable-p file)
    (setq file (concat "/sudo:root@localhost:" file)))
  (find-file file)
  (when (called-interactively-p 'interactive)
    (emacsvox-icon 'open-object)
    (emacsvox-speak-mode-line)))

;;;  browse chunks

(defun emacsvox-wizards-move-and-speak (command count)
  "Speaks a chunk of text bounded by point and a target position.
Target position is specified using a navigation command and a
count that specifies how many times to execute that command
first.  Point is left at the target position.  Interactively,
command is specified by pressing the key that invokes the
command."
  (interactive
   (list
    (lookup-key global-map
                (read-key-sequence "Key:"))
    (read-minibuffer "Count:")))
  (let ((orig (point)))
    (push-mark orig)
    (funcall command count)
    (emacsvox-speak-region orig (point))))

;;;   Learn mode

;;;###autoload
(defun emacsvox-learn-emacs ()
  "Helps you learn the keys.  You can press keys and hear what they do.
To leave, press \\[keyboard-quit]."
  (interactive)
  (ems-with-messages-silenced
   (let ((continue t))
     (while continue
       (call-interactively 'describe-key-briefly)
       (sit-for 4)
       (when (and (numberp last-input-event)
                  (= last-input-event 7))
         (setq continue nil)))
     (message "Leaving learn mode "))))

;;;###autoload
(defun emacsvox-describe-emacsvox ()
  "Give a brief overview of emacsvox."
  (interactive)
  (describe-function 'emacsvox)
  (switch-to-buffer "*Help*")
  (tts-set-punctuations 'all)
  (emacsvox-speak-buffer))

;;;  Frame Nav:

(defun emacsvox-next-frame-or-buffer (&optional frame)
  "Move to next buffer.
With optional interactive prefix arg `frame', move to next frame instead."
  (interactive "P")
  (cond
   (frame (funcall-interactively #'other-frame 1))
   (t (call-interactively #'next-buffer))))

(defun emacsvox-previous-frame-or-buffer (&optional frame)
  "Move to previous buffer.
With optional interactive prefix arg `frame', move to previous frame instead."
  (interactive "P")
  (cond
   (frame (funcall-interactively #'other-frame -1))
   (t (call-interactively #'previous-buffer))))

;;;   readng different displays of same buffer

;;;###autoload
(defun emacsvox-speak-this-buffer-other-window-display ( window)
  "Speak this buffer as displayed in a different frame or window.  Emacs
allows you to display the same buffer in multiple windows or
frames.  These different windows can display different
portions of the buffer.  This is equivalent to leaving a
book open at places at once.  This command allows you to
listen to the places where you have left the book open.  "
  (interactive (list (read-number "Frame Or Window: " 0)))
  (let ((win nil)
        (window-list (get-buffer-window-list (current-buffer) nil 'visible)))
    (or (numberp window)
        (setq window
              (read-minibuffer "Display    to speak")))
    (setq win (nth (% window (length window-list)) window-list))
    (save-excursion
      (save-window-excursion
        (emacsvox-speak-region
         (window-point win)
         (window-end win 'update))))))

;;;###autoload
(defun emacsvox-speak-this-buffer-previous-display ()
  "Speak this buffer as displayed in a `previous' window.
See documentation for command
`emacsvox-speak-this-buffer-other-window-display' for the
meaning of `previous'."
  (interactive)
  (let ((count (length (get-buffer-window-list
                        (current-buffer)
                        nil 'visible))))
    (emacsvox-speak-this-buffer-other-window-display (1- count))))
;;;###autoload
(defun emacsvox-speak-this-buffer-next-display ()
  "Speak this buffer as displayed in a `previous' window.
See documentation for command
`emacsvox-speak-this-buffer-other-window-display' for the
meaning of `next'."
  (interactive)
  (emacsvox-speak-this-buffer-other-window-display 1))

(defun emacsvox-select-this-buffer-other-window-display (&optional arg)
  "Switch to this buffer as displayed in a different frame.
Emacs allows you to display the same buffer in multiple windows
or frames.  These different windows can display different
portions of the buffer.  This is equivalent to leaving a book
open at multiple places at once.  "
  (interactive "P")
  (let ((window
         (or arg
             (condition-case nil
                 (read (format "%c" last-input-event))
               (error nil))))
        (win nil)
        (window-list (get-buffer-window-list
                      (current-buffer)
                      nil 'visible)))
    (or (numberp window)
        (setq window
              (read-minibuffer "Display to select")))
    (setq win
          (nth (% window (length window-list))
               window-list))
    (select-frame (window-frame win))
    (emacsvox-speak-line)
    (emacsvox-icon 'select-object)))
;;;###autoload
(defun emacsvox-select-this-buffer-previous-display ()
  "Select this buffer as displayed in a `previous' window.
See documentation for command
`emacsvox-select-this-buffer-other-window-display' for the
meaning of `previous'."
  (interactive)
  (let ((count (length (get-buffer-window-list
                        (current-buffer)
                        nil 'visible))))
    (emacsvox-select-this-buffer-other-window-display (1- count))))
;;;###autoload
(defun emacsvox-select-this-buffer-next-display ()
  "Select this buffer as displayed in a `next' frame.
See documentation for command
`emacsvox-select-this-buffer-other-window-display' for the
meaning of `next'."
  (interactive)
  (emacsvox-select-this-buffer-other-window-display 1))

;;;   Display properties conveniently

;; Useful for developing emacsvox:
;; Display selected properties of interest

(defvar emacsvox-property-table
  '(("personality" . "personality")
    ("auditory-icon" . "auditory-icon")
    ("action" . "action"))
  "Properties emacsvox is interested in.")

;;;###autoload
(defun emacsvox-show-style-at-point ()
  "Show value of property personality (and possibly face) at point."
  (interactive)
  (let ((f (get-text-property (point) 'face))
        (style (tts-get-style))
        (msg nil))
    (setq msg
          (concat
           (propertize
            (format "%s" (or style "No Style "))
            'personality style )
           (when f
             (concat
              " for "
              (propertize
               (format "%s" (or f ""))
               'face f)))))
    (message msg)))

(declare-function emacsvox--observe-copy "emacsvox-advice-editing")
(declare-function emacsvox--mark-printed-value "emacsvox-advice-editing"
                  (start end value &optional sensitive))

(defun emacsvox-wizards--property-text (value input)
  "Format VALUE with its recording marks or the marks of its EWW INPUT."
  (let ((text (format "%s" value)))
    (cond
     ((stringp value) (emacsvox-aural--replay-copy text t))
     ((or input (emacsvox-aural--private-printed-value-p value))
      (with-temp-buffer
        (insert text)
        (emacsvox--mark-printed-value (point-min) (point-max) (or input value))
        (buffer-string)))
     (t text))))

;;;###autoload
(defun emacsvox-show-property-at-point (&optional property)
  "Show and copy PROPERTY at point.  Prompt when several properties apply.
Retain marks on visible words.  Leave passwords out of the kill ring.
Read each interactive result even when message speech is off.  If a
copy filter declines the value, also say “Nothing copied”."
  (interactive
   (let
       ((properties (text-properties-at (point))))
     (cond
      ((and properties
            (= 2 (length properties)))
       (list (car properties)))
      (properties
       (list
        (intern
         (completing-read
          "Display property: "
          (cl-loop
           for p in properties and i from 0 if (cl-evenp i) collect p)))))
      (t (emacsvox-speak--status-report "No property set at point" t t)
         nil))))
  (when property
    (let* ((requested (called-interactively-p 'any))
           input
           (value (emacsvox-aural--field-property-copy
                   property (get-text-property (point) property)
                   (lambda (text) (setq input text)))))
      (cond
       ;; Widget stores the original character in `secret'.  EWW puts
       ;; the password itself in two properties, even on padding.
       ((and value
             (or (eq property 'secret)
                 (and (memq property '(eww-form field))
                      (consp value)
                      (or (equal (plist-get value :type) "password")
                          (and (widgetp value) (widget-get value :secret))))
                 (emacsvox-aural--private-printed-value-p value nil t)))
        (emacsvox-speak--status-report "Hidden password. Nothing copied" requested t))
       (t
        (require 'emacsvox-advice-editing)
        (let* ((text (emacsvox-wizards--property-text value input))
               (copy (emacsvox--observe-copy #'kill-new (list text) t 'declined)))
          (emacsvox-speak--status-report
           (if (eq (cdr copy) 'declined) (concat text ". Nothing copied") text)
           requested t)
          (car copy)))))))

;;;   moving across blank lines

;;;###autoload
(defun emacsvox-skip-blank-lines-forward ()
  "Move forward across blank lines, then speak line.
"
  (interactive)
  (let ((save-syntax (char-syntax 10))
        (start (point))
        (newlines nil)
        (skipped nil)
        (skip 0))
    (unwind-protect
        (progn
          (modify-syntax-entry 10 " ")
          (end-of-line)
          (setq skip (skip-syntax-forward " "))
          (cond
           ((zerop skip)
            (message "Did not move "))
           ((eobp)
            (message "At end of buffer"))
           (t
            (beginning-of-line)
            (setq newlines (1- (count-lines start (point))))
            (when (> newlines 0)
              (setq skipped
                    (format "skip %d " newlines))
              (put-text-property 0 (length skipped)
                                 'personality
                                 'voice-annotate skipped))
            (emacsvox-icon 'select-object)
            (tts-speak
             (concat skipped (ems--this-line))))))
      (modify-syntax-entry 10 (format "%c" save-syntax)))))
;;;###autoload
(defun emacsvox-skip-blank-lines-backward ()
  "Move backward  across blank lines, then speak line. "
  (interactive)
  (let ((save-syntax (char-syntax 10))
        (newlines nil)
        (start (point))
        (skipped nil)
        (skip 0))
    (unwind-protect
        (progn
          (modify-syntax-entry 10 " ")
          (beginning-of-line)
          (setq skip (skip-syntax-backward " "))
          (cond
           ((zerop skip)
            (message "Did not move "))
           ((bobp)
            (message "At start  of buffer"))
           (t
            (beginning-of-line)
            (setq newlines (1- (count-lines start (point))))
            (when (> newlines 0)
              (setq skipped (format "skip %d " newlines))
              (put-text-property 0 (length skipped)
                                 'personality
                                 'voice-annotate skipped))
            (emacsvox-icon 'select-object)
            (tts-speak
             (concat skipped (ems--this-line))))))
      (modify-syntax-entry 10 (format "%c" save-syntax)))))

;;; Moving across spaces:
;;;###autoload
(defun emacsvox-skip-space-forwar ()
  "Skip forward across blanks."
  (interactive)
  (tts-notify  (skip-syntax-forward " "))
  (emacsvox-speak-char t))

;;;###autoload
(defun emacsvox-skip-space-backward ()
  "Skip back across blanks."
  (interactive)
  (tts-notify  (skip-syntax-backward " "))
  (emacsvox-speak-preceding-char))

;;;  ansi term

;;;  shell-toggle

;; inspired by eshell-toggle
;; switch to the shell buffer, and cd to the directory
;; that is the default-directory for the previously current
;; buffer.
;;;###autoload
(defun emacsvox-wizards-shell-toggle ()
  "Switch to  shell  and cd to
  directory of the previously current buffer."
  (interactive)
  
  (let ((dir default-directory))
    (shell)
    (unless (string-equal (expand-file-name dir)
                          (expand-file-name default-directory))
      (shell-cd dir))
    (emacsvox-icon 'select-object)
    (emacsvox-speak-mode-line)))

;;;  pdf wizard

(defvar emacsvox-wizards-pdf-to-text-program
  "pdftotext"
  "Command for running pdftotext.")

(defcustom emacsvox-wizards-pdf-to-text-options
  "-layout"
  "options to Command for running pdftotext."
  :type '(choice
          (const :tag "None" nil)
          (string :tag "Options" "-layout"))
  :group 'emacsvox-wizards)

(defun emacsvox-wizards-pdf-open (filename &optional ask-pwd)
  "Open pdf file as text.
Optional interactive prefix arg ask-pwd prompts for password."
  (interactive
   (list
    (let ((completion-ignored-extensions nil))
      (expand-file-name
       (completing-read
        "PDF: "
        (directory-files-recursively default-directory "\\.pdf$" 'dirs))))
    current-prefix-arg))
  (cl-assert (string-match ".pdf$"filename) t "Not a PDF file.")
  (let ((passwd (when ask-pwd (read-passwd "User Password:")))
        (output-buffer
         (format "%s"
                 (file-name-sans-extension
                  (file-name-nondirectory filename)))))
    (shell-command
     (format
      "%s %s %s  %s - | cat -s "
      emacsvox-wizards-pdf-to-text-program
      emacsvox-wizards-pdf-to-text-options
      (if passwd
          (format "-opw %s -upw %s" passwd passwd)
        "")
      (shell-quote-argument
       (expand-file-name filename)))
     output-buffer)
    (switch-to-buffer output-buffer)
    (set-buffer-modified-p nil)
    (text-mode)
    (view-mode)
    (emacsvox-speak-mode-line)
    (emacsvox-icon 'open-object)))

;;;  tramp wizard

(defcustom emacsvox-wizards-tramp-locations nil
  "Tramp locations used by Emacsvox tramp wizard.
Locations added here via custom can be opened using command
emacsvox-wizards-tramp-open-location
bound to \\[emacsvox-wizards-tramp-open-location]."
  :type '(repeat
          (cons :tag "Tramp"
                (string :tag "Name")
                (string :tag "Location")))
  :group 'emacsvox-wizards)

;;;###autoload
(defun emacsvox-wizards-tramp-open-location (name)
  "Open specified tramp location.
Location is specified by name."
  (interactive
   (list
    (let ((completion-ignore-case t))
      (completing-read
       "Location:"
       emacsvox-wizards-tramp-locations nil 'must-match))))
  
  (let ((location (cdr (assoc name emacsvox-wizards-tramp-locations))))
    (find-file  location)))

;;;  customize emacsvox

(declare-function emacsvox-custom-goto-group "emacsvox-custom" nil)

;;;###autoload
(defun emacsvox-customize ()
  "Customize Emacsvox."
  (interactive)
  (customize-group 'emacsvox)
  (emacsvox-icon 'open-object)
  (emacsvox-custom-goto-group))

;;;  squeeze blank lines in current buffer:
;;;###autoload
(defun emacsvox-wizards-squeeze-blanks (start end)
  "Squeeze multiple blank lines."
  (interactive "r")
  (shell-command-on-region start end
                           "cat -s"
                           (current-buffer)
                           'replace)
  (indent-region (point-min) (point-max))
  (untabify (point-min) (point-max))
  (delete-trailing-whitespace))

;;;   count slides in region: (LaTeX specific.

(defun emacsvox-wizards-count-slides-in-region (start end)
  "Count slides starting from point."
  (interactive "r")
  (how-many "begin\\({slide}\\|{part}\\)"
            start end 'interactive))

;;;   file specific  headers via occur

(defvar emacsvox-occur-pattern nil
  "Regexp pattern used to identify header lines by command
emacsvox-wizards-occur-header-lines.")
(make-variable-buffer-local 'emacsvox-occur-pattern)
;;;###autoload
(defun emacsvox-wizards-how-many-matches (start end &optional prefix)
  "If you define a file local variable
called `emacsvox-occur-pattern' that holds a regular expression
that matches  lines of interest, you can use this command to
run `how-many' to count  matching header lines.
With interactive prefix arg, prompts for and remembers the file local pattern."
  (interactive
   (list
    (point)
    (mark)
    current-prefix-arg))
  
  (cond
   ((and (not prefix)
         (boundp 'emacsvox-occur-pattern)
         emacsvox-occur-pattern)
    (how-many emacsvox-occur-pattern start end 'interactive))
   (t
    (let ((pattern (read-from-minibuffer "Regular expression: ")))
      (setq emacsvox-occur-pattern pattern)
      (how-many pattern start end 'interactive)))))

;;;###autoload
(defun emacsvox-wizards-occur-header-lines (&optional prefix)
  "If you define a file local variable called
`emacsvox-occur-pattern' that holds a regular expression that
matches header lines, you can use this command to
run `occur' to find matching header lines. With prefix arg,
prompts for and sets value of the file local pattern."
  (interactive "P")
  
  (cond
   ((and (not prefix)
         (boundp 'emacsvox-occur-pattern)
         emacsvox-occur-pattern)
    (occur emacsvox-occur-pattern)
    (message "Displayed header lines in other window.")
    (emacsvox-icon 'open-object))
   (t
    (let ((pattern (read-from-minibuffer "Regular expression: ")))
      (setq emacsvox-occur-pattern pattern)
      (occur pattern)))))

;;;    Switching buffers, killing buffers etc

;;;###autoload
(defun emacsvox-kill-buffer-quietly ()
  "Kill current buffer without  confirmation."
  (interactive)
  (kill-buffer nil)
  (when (called-interactively-p 'interactive)
    (emacsvox-icon 'close-object)
    (emacsvox-speak-mode-line)))

;;;  VC viewer
(defvar emacsvox-wizards-vc-viewer-command
  "setterm -dump %s -file %s"
  "Command line for dumping out virtual console.  Make sure you have
access to /dev/vcs* by adding yourself to the appropriate group.  On
Ubuntu and Debian this is group `tty'.")

(define-derived-mode emacsvox-wizards-vc-view-mode special-mode
  "VC Viewer  Interaction"
  "Major mode for interactively viewing virtual console contents.\n\n
\\{emacsvox-wizards-vc-view-mode-map}")

(defvar emacsvox-wizards-vc-console nil
  "Buffer local value specifying console we are viewing.")

(make-variable-buffer-local 'emacsvox-wizards-vc-console)

;;;###autoload
(defun emacsvox-wizards-vc-viewer (console)
  "View contents of  virtual console."
  (interactive "nConsole:")
  (ems-with-messages-silenced
   (let ((command
          (format emacsvox-wizards-vc-viewer-command
                  console
                  (expand-file-name
                   (format "vc-%s.dump" console)
                   temporary-file-directory)))
         (buffer (get-buffer-create
                  (format "*vc-%s*" console))))
     (shell-command command buffer)
     (switch-to-buffer buffer)
     (kill-all-local-variables)
     (insert-file-contents
      (expand-file-name
       (format "vc-%s.dump" console)
       temporary-file-directory))
     (set-buffer-modified-p nil)
     (emacsvox-wizards-vc-view-mode)
     (setq emacsvox-wizards-vc-console console)
     (goto-char (point-min))
     (when (called-interactively-p 'interactive) (emacsvox-speak-line)))))

(defun emacsvox-wizards-vc-viewer-refresh ()
  "Refresh view of VC we're viewing."
  (interactive)
  
  (unless (eq major-mode
              'emacsvox-wizards-vc-view-mode)
    (error "Not viewing a virtual console."))
  (let ((console emacsvox-wizards-vc-console)
        (command
         (format emacsvox-wizards-vc-viewer-command
                 emacsvox-wizards-vc-console
                 (expand-file-name
                  (format "vc-%s.dump"
                          emacsvox-wizards-vc-console)
                  temporary-file-directory)))
        (inhibit-read-only t)
        (orig (point)))
    (shell-command command)
    (fundamental-mode)
    (erase-buffer)
    (insert-file-contents
     (expand-file-name
      (format "vc-%s.dump"
              console)
      temporary-file-directory))
    (set-buffer-modified-p nil)
    (goto-char orig)
    (emacsvox-wizards-vc-view-mode)
    (setq emacsvox-wizards-vc-console console)
    (when (called-interactively-p 'interactive)
      (emacsvox-speak-line))))

(defun emacsvox-wizards-vc-n ()
  "Accelerator for VC viewer."
  (interactive)
  
  (emacsvox-wizards-vc-viewer (format "%c" last-input-event))
  (emacsvox-speak-line)
  (emacsvox-icon 'open-object))

(cl-declaim (special emacsvox-wizards-vc-view-mode-map))

(define-key emacsvox-wizards-vc-view-mode-map
            "\C-l" 'emacsvox-wizards-vc-viewer-refresh)

;;;  longest line in region
;;;###autoload
(defun emacsvox-wizards-find-longest-line-in-region (start end)
  "Find longest line in region and move to it. "
  (interactive "r")
  (let ((max 0)
        (where nil))
    (save-excursion
      (goto-char start)
      (while (and (not (eobp))
                  (< (point) end))
        (when
            (< max
               (- (line-end-position)
                  (line-beginning-position)))
          (setq max (- (line-end-position)
                       (line-beginning-position)))
          (setq where (line-beginning-position)))
        (forward-line 1)))
    (when (called-interactively-p 'interactive)
      (message "Longest line is %s columns"
               max)
      (goto-char where))
    max))

(defun emacsvox-wizards-find-shortest-line-in-region (start end)
  "Find shortest line in region.
Moves to the shortest line when called interactively."
  (interactive "r")
  (let ((min 1)
        (where (point)))
    (save-excursion
      (goto-char start)
      (while (and (not (eobp))
                  (< (point) end))
        (when
            (< (- (line-end-position)
                  (line-beginning-position))
               min)
          (setq min (- (line-end-position)
                       (line-beginning-position)))
          (setq where (line-beginning-position)))
        (forward-line 1)))
    (when (called-interactively-p 'interactive)
      (message "Shortest line is %s columns"
               min)
      (goto-char where))
    min))

;;;  longest para in region
;;;###autoload
(defun emacsvox-wizards-find-longest-paragraph-in-region (start end)
  "Find longest paragraph in region, and move to it. "
  (interactive "r")
  (save-restriction
    (narrow-to-region start end)
    (let ((max 0)
          (where nil)
          (para-start start))
      (save-excursion
        (goto-char start)
        (while (and (not (eobp))
                    (< (point) end))
          (forward-paragraph 1)
          (when (< max (- (point) para-start))
            (setq max (- (point) para-start))
            (setq where para-start))
          (setq para-start (point))))
      (when (called-interactively-p 'interactive)
        (message "Longest paragraph is %s characters, starts at %s" max where)
        (goto-char (1+ where)))
      max)))

(defun emacsvox-wizards-find-longest-sentence-in-region (start end)
  "Find longest sentence in region, and move to it. "
  (interactive "r")
  (save-restriction
    (narrow-to-region start end)
    (let ((max 0)
          (where nil)
          (sen-start start))
      (save-excursion
        (goto-char start)
        (while (and (not (eobp))
                    (< (point) end))
          (funcall forward-sentence-function)
          (when (< max (- (point) sen-start))
            (setq max (- (point) sen-start))
            (setq where sen-start))
          (setq sen-start (point))))
      (when (called-interactively-p 'interactive)
        (message "Longest sentence is %s words, %s characters, starts at
%s"
                 (count-words-region where (point)) max where)
        (goto-char (1+ where)))
      max)))

;;;  face wizard
;;;###autoload
(defun emacsvox-wizards-show-face (face)
  "Show  properties of  face."
  (interactive
   (list
    (read-face-name "Face")))
  (let ((output (get-buffer-create "*emacsvox-face-display*")))
    (save-current-buffer
      (set-buffer output)
      (setq buffer-read-only nil)
      (erase-buffer)
      (insert (format "Face: %s\n" face))
      (cl-loop for a in
               (mapcar #'car face-attribute-name-alist)
               do
               (unless (eq 'unspecified (face-attribute face a))
                 (insert
                  (format "%s\t%s\n"
                          a
                          (face-attribute face a)))))
      (insert
       (format "Documentation: %s\n"
               (face-documentation face)))
      (setq buffer-read-only t))
    (when (called-interactively-p 'interactive)
      (switch-to-buffer output)
      (goto-char (point-min))
      (emacsvox-speak-mode-line)
      (emacsvox-icon 'open-object))))

;;;  ISO dates
;; implementation based on icalendar.el

;;;###autoload
(defun emacsvox-wizards-speak-iso-datetime (iso)
  "Speak ISO date-time."
  (interactive
   (list
    (read-from-minibuffer "ISO DateTime:"
                          (word-at-point))))
  (ems-with-messages-silenced
   (let ((time (emacsvox-pronounce-decode-iso-datetime iso)))
     (tts-with-punctuations 'some (tts-speak time))
     (message time))))

;;;  date pronouncer wizard
(defvar emacsvox-wizards-mm-dd-yyyy-date-pronounce nil
  "Toggled by wizard to record how we are pronouncing mm-dd-yyyy
dates.")

;;;###autoload
(defun emacsvox-wizards-toggle-mm-dd-yyyy-date-pronouncer ()
  "Toggle pronunciation of mm-dd-yyyy dates."
  (interactive)
  (cond
   (emacsvox-wizards-mm-dd-yyyy-date-pronounce
    (setq emacsvox-wizards-mm-dd-yyyy-date-pronounce nil)
    (emacsvox-pronounce-remove-local-entry
     emacsvox-pronounce-date-mm-dd-yyyy-pattern))
   (t (setq emacsvox-wizards-mm-dd-yyyy-date-pronounce t)
      (emacsvox-pronounce-add-local-entry
       emacsvox-pronounce-date-mm-dd-yyyy-pattern
       (cons #'re-search-forward
             'emacsvox-pronounce-mm-dd-yyyy-date))))
  (message "Will %s pronounce mm-dd-yyyy date strings in
  English."
           (if emacsvox-wizards-mm-dd-yyyy-date-pronounce "" "
  not ")))

(defvar emacsvox-wizards-yyyy-mm-dd-date-pronounce nil
  "Toggled by wizard to record how we are pronouncing yyyy-mm-dd
  dates.")

(defun emacsvox-wizards-toggle-yyyy-mm-dd-date-pronouncer ()
  "Toggle pronunciation of yyyy-mm-dd dates."
  (interactive)
  (cond
   (emacsvox-wizards-yyyy-mm-dd-date-pronounce
    (setq emacsvox-wizards-yyyy-mm-dd-date-pronounce nil)
    (emacsvox-pronounce-remove-local-entry
     emacsvox-pronounce-date-yyyy-mm-dd-pattern))
   (t (setq emacsvox-wizards-yyyy-mm-dd-date-pronounce t)
      (emacsvox-pronounce-add-local-entry
       emacsvox-pronounce-date-yyyy-mm-dd-pattern
       (cons #'re-search-forward
             'emacsvox-pronounce-yyyy-mm-dd-date))))
  (message "Will %s pronounce yyyy-mm-dd date strings in
  English."
           (if emacsvox-wizards-yyyy-mm-dd-date-pronounce
               "" " not ")))

(defvar emacsvox-wizards-yyyymmdd-date-pronounce nil
  "Toggled by wizard to record how we are pronouncing yyyymmdd dates.")

;;;###autoload
(defun emacsvox-wizards-toggle-yyyymmdd-date-pronouncer ()
  "Toggle pronunciation of yyyymmdd  dates."
  (interactive)
  (cond
   (emacsvox-wizards-yyyymmdd-date-pronounce
    (setq emacsvox-wizards-yyyymmdd-date-pronounce nil)
    (emacsvox-pronounce-remove-local-entry
     emacsvox-pronounce-date-yyyymmdd-pattern))
   (t (setq emacsvox-wizards-yyyymmdd-date-pronounce t)
      (emacsvox-pronounce-add-local-entry
       emacsvox-pronounce-date-yyyymmdd-pattern
       (cons 're-search-forward
             'emacsvox-pronounce-yyyymmdd-date))))
  (message "Will %s pronounce YYYYMMDD date strings in
  English."
           (if emacsvox-wizards-yyyymmdd-date-pronounce "" "
  not ")))

;;;  units wizard

;;;###autoload
(defun emacsvox-wizards-units ()
  "Run units."
  (interactive)
  
  (with-environment-variables
      (("PAGER" "cat"))
    (make-comint "units" (executable-find "units") nil "--verbose"))
  (switch-to-buffer "*units*")
  (emacsvox-icon 'select-object)
  (goto-char (point-max))
  (unless emacsvox-comint-autospeak
    (emacsvox-toggle-inaudible-or-comint-autospeak))
  (emacsvox-speak-mode-line))

;;;  shell history:

;;;  Organizing Shells: next, previous, tag

(defun ems--shell-pushd-if-needed (dir target)
  "Helper: execute pushd in shell `target' if needed."
  (with-current-buffer target
    (unless (string= (expand-file-name dir) default-directory)
      (goto-char (point-max))
      (insert (format "pushd %s" dir))
      (comint-send-input)
      (shell-process-pushd dir))))

(defun emacsvox-wizards-get-shells ()
  "Return list of shell buffers."
  (cl-loop
   for b in (buffer-list)
   when (with-current-buffer b (eq major-mode 'shell-mode)) collect b))

(defun emacsvox-wizards-switch-shell (direction)
  "Switch to next/previous shell buffer.
Direction specifies previous/next."
  (let* ((shells (emacsvox-wizards-get-shells))
         (target nil))
    (cond
     ((> (length shells) 1)
      (when (> direction 0) (bury-buffer))
      (setq target
            (if (> direction 0)
                (cl-second shells)
              (nth (1- (length shells)) shells)))
      (funcall-interactively #'switch-to-buffer target))
     ((= 1 (length shells)) (shell "1-shell"))
     (t (call-interactively #'shell)))))

;;;###autoload
(defun emacsvox-wizards-shell (&optional prefix)
  "Run Emacs  `shell' command when not in a shell buffer, or
when called with a prefix argument. When called from a shell buffer,
switches to `next' shell buffer. When called from outside a shell
buffer, find the most `appropriate shell' and switch to it. Once
switched, set default directory in that target shell to the directory
of the source buffer."
  (interactive "P")
  
  (cond
   ((or prefix (not (eq major-mode 'shell-mode)))
    (let ((dir default-directory)
          (shells (emacsvox-wizards-get-shells))
          (target nil)
          (target-len 0))
      (cl-loop
       for s in shells do
       (let ((sd
              (with-current-buffer s
                (expand-file-name
                 emacsvox-wizards--project-shell-directory))))
         (when
             (and
              (string-prefix-p sd dir)
              (> (length sd) target-len))
           (setq target s)
           (setq target-len (length sd)))))
      (cond
       (target (funcall-interactively #'switch-to-buffer target)
               (ems--shell-pushd-if-needed dir target))
       (t (call-interactively #'shell)))))
   (t (call-interactively 'emacsvox-wizards-cycle-to-next-buffer))))

;; Inspired by package project-shells from melpa --- but simplified.

(defvar emacsvox-wizards--shells-table (make-hash-table :test #'eq)
  "Table mapping live shell buffers to keys.")

(defun emacsvox-wizards--build-shells-table ()
  "Populate hash-table with live shell buffers."
  
  ;; First, remove dead buffers
  (cl-loop
   for k being the hash-keys of emacsvox-wizards--shells-table
   unless (buffer-live-p (gethash k emacsvox-wizards--shells-table))
   do (remhash k emacsvox-wizards--shells-table))
  (let ((shells (emacsvox-wizards-get-shells))
        (v (hash-table-values emacsvox-wizards--shells-table)))
    ;; Add in live shells that are new
    (mapc
     #'(lambda (s)
         (when (not (memq s v))
           (puthash
            (hash-table-count emacsvox-wizards--shells-table)
            s emacsvox-wizards--shells-table)))
     shells)))

;;;###autoload
(defun emacsvox-wizards-shell-by-key (&optional prefix)
  "Switch to shell buffer by key. This provides a predictable
  means for switching to a specific shell buffer. When invoked
  from a non-shell-mode buffer that is a dired-buffer or is
  visiting a file, invokes `cd ' in the shell to change to the.
  value of `default-directory' When already in a shell buffer,
  interactive prefix arg `prefix' causes this shell to be
  re-keyed if appropriate --- see
  \\[emacsvox-wizards-shell-re-key] for an explanation of how
  re-keying works."
  (interactive "P")
  (unless (emacsvox-wizards-get-shells) (shell))
  (emacsvox-wizards--build-shells-table)
  (cond
   ((and prefix (eq major-mode 'shell-mode))
    (emacsvox-wizards-shell-re-key
     (read (format "%c" last-input-event))
     (current-buffer)))
   (t
    (let* ((directory default-directory)
           (key
            (%
             (read (format "%c" last-input-event))
             (length (hash-table-keys emacsvox-wizards--shells-table))))
           (buffer (gethash key emacsvox-wizards--shells-table)))
      (when ;  source determines target directory
          (or (eq major-mode 'dired-mode) buffer-file-name)
        (unless prefix (ems--shell-pushd-if-needed directory buffer)))
      (funcall-interactively #'switch-to-buffer buffer)))))

(defcustom emacsvox-wizards-project-shells nil
  "Project shells, a list of shell-name/initial-directory pairs."
  :type '(repeat
          (list
           (string :tag "Buffer Name")
           (directory :tag "Directory")
           (boolean :tag "AutoSpeak")))
  :group 'emacsvox-wizards)

(defvar-local emacsvox-wizards--project-shell-directory "~/"
  "Default directory for a given project shell.")

;;;###autoload
(defun emacsvox-wizards-project-shells-initialize ()
  "Create shells per `emacsvox-wizards-project-shells'."
  
  (unless emacsvox-wizards-project-shells (shell))
  (cl-loop
   for entry in (reverse emacsvox-wizards-project-shells) do
   (ems-with-messages-silenced
    (let* ((tts-quiet t)
           (name (cl-first entry))
           (dir (cl-second entry))
           (auto (cl-third entry))
           (default-directory dir))
      (with-current-buffer (shell name)
        (setq emacsvox-comint-autospeak auto)
        (setq emacsvox-wizards--project-shell-directory dir)))))
  (emacsvox-wizards--build-shells-table))

(defun emacsvox-wizards-shell-directory-set ()
  "Define current directory as this shell's project directory."
  (interactive)
  
  (setq emacsvox-wizards--project-shell-directory default-directory)
  (emacsvox-icon 'task-done)
  (message (abbreviate-file-name default-directory)))

;;;###autoload
(defun emacsvox-wizards-shell-directory-reset (&optional prefix)
  "Set current directory to this shell's initial directory if one was
defined.  If not in a shell buffer, switch to our Home shell buffer.
With interactive prefix-arg, change this shell's  project directory to
the current directory."
  (interactive "P")
  
  (cond
   ((and prefix (eq major-mode 'shell-mode))
    (setq emacsvox-wizards--project-shell-directory default-directory)
    (emacsvox-icon 'item)
    (message "%s" (abbreviate-file-name default-directory)))
   ((and (eq major-mode 'shell-mode)
         (process-live-p (get-buffer-process (current-buffer))))
    (emacsvox-icon 'item)
    (ems--shell-pushd-if-needed
     emacsvox-wizards--project-shell-directory (current-buffer))
    (message (abbreviate-file-name default-directory)))
   (t
    (funcall-interactively #'switch-to-buffer "Home"))))

(defun emacsvox-wizards-shell-re-key (key buffer)
  "Re-key shell-buffer `buffer' to be accessed via key `key'. The old shell
buffer keyed by `key'gets the key of buffer `buffer'."
  (cond
   ((eq buffer (gethash key emacsvox-wizards--shells-table))
    (message "Rekey: Nothing to do"))
   (t
    (setq key ;;; works as a circular list
          (% key (length (hash-table-keys emacsvox-wizards--shells-table))))
    (let ((swap-buffer (gethash key emacsvox-wizards--shells-table))
          (swap-key nil))
      (cl-loop
       for k being the hash-keys of emacsvox-wizards--shells-table do
       (when (eq buffer (gethash k emacsvox-wizards--shells-table))
         (setq swap-key k)))
      (puthash key buffer emacsvox-wizards--shells-table)
      (when swap-key
        (puthash swap-key swap-buffer emacsvox-wizards--shells-table))
      (message "%s is now  on %s" (buffer-name buffer) key)))))

;;;  show commentary:

(defun ems-cleanup-commentary (commentary)
  "Cleanup commentary."
  (save-current-buffer
    (set-buffer (get-buffer-create " *doc-temp*"))
    (erase-buffer)
    (insert commentary)
    (goto-char (point-min))
    (goto-char (point-min))
    (goto-char (point-min))
    (delete-blank-lines)
    (goto-char (point-min))
    (while (re-search-forward "^;+ ?" nil t)
      (replace-match "" nil t))
    (buffer-string)))

;;;  Bullet navigation

(defun emacsvox-wizards-next-bullet ()
  "Navigate to and speak next `bullet'."
  (interactive)
  (search-forward-regexp
   "\\(^ *[0-9]+\\. \\)\\|\\( O \\) *")
  (emacsvox-icon 'item)
  (emacsvox-speak-line))

(defun emacsvox-wizards-previous-bullet ()
  "Navigate to and speak previous `bullet'."
  (interactive)
  (search-backward-regexp
   "\\(^ *[0-9]+\\. \\)\\|\\(^O\s\\) *")
  (emacsvox-icon 'item)
  (emacsvox-speak-line))

;;;  Start or switch to term:

;;;  Espeak: MultiLingual Wizard

(defvar emacsvox-wizards-espeak-voices-alist nil
  "Association list of ESpeak voices to voice codes.")

(defun emacsvox-wizards-espeak-build-voice-table ()
  "Build up alist of espeak voices."
  
  (with-temp-buffer
    (shell-command "espeak-ng  --voices" (current-buffer))
    (goto-char (point-min))
    (forward-line 1)
    (while (not (eobp))
      (let ((fields
             (split-string
              (buffer-substring
               (line-beginning-position) (line-end-position)))))
        (push (cons (cl-fourth fields) (cl-second fields))
              emacsvox-wizards-espeak-voices-alist))
      (forward-line 1))))

(defun emacsvox-wizards-espeak-get-voice-code ()
  "Read and return ESpeak voice code with completion."
  
  (or emacsvox-wizards-espeak-voices-alist
      (emacsvox-wizards-espeak-build-voice-table))
  (let ((completion-ignore-case t))
    (cdr
     (assoc
      (completing-read "Lang:"
                       emacsvox-wizards-espeak-voices-alist)
      emacsvox-wizards-espeak-voices-alist))))

;;;###autoload
(defun emacsvox-wizards-espeak-string (string)
  "Speak string in lang via ESpeak.
Lang is obtained from property `lang' on string, or via an
interactive prompt."
  (interactive "sString: ")
  (let ((lang (get-text-property 0 'lang string)))
    (unless lang
      (setq lang
            (cond
             ((called-interactively-p 'interactive)
              (emacsvox-wizards-espeak-get-voice-code))
             (t "en"))))
    (shell-command
     (format "espeak -v %s '%s'" lang string))))

;;;###autoload
(defun emacsvox-wizards-espeak-region (start end)
  "Speak region using ESpeak polyglot wizard."
  (interactive "r")
  (save-excursion
    (goto-char start)
    (while (< start end)
      (goto-char
       (next-single-property-change
        start 'lang
        (current-buffer) end))
      (emacsvox-wizards-espeak-string (buffer-substring start (point)))
      (skip-syntax-forward " ")
      (setq start (point)))))

;;;###autoload
(defun emacsvox-wizards-espeak-line ()
  "Speak line using espeak polyglot wizard."
  (interactive)
  (ems-with-messages-silenced
   (emacsvox-wizards-espeak-region
    (line-beginning-position) (line-end-position))))

;;;  Emacs Dev utilities

;;;###autoload
(defun emacsvox-wizards-show-eval-result (form)
  "Pretty-print and view Lisp evaluation results."
  (interactive
   (list
    (read-from-minibuffer
     "Eval: "
     nil read-expression-map t
     'read-expression-history)))
  
  (let ((buffer (get-buffer-create "*emacsvox:Eval*"))
        (print-length nil)
        (eval-expression-print-length nil)
        (print-level nil)
        (eval-expression-print-level nil)
        (result (eval form)))
    (let ((private (emacsvox-aural--private-printed-value-p result)))
      (with-current-buffer buffer
        (setq buffer-undo-list t)
        (erase-buffer)
        (ignore-errors (cl-prettyprint result))
        ;; Printing turns protected strings and their properties into plain text.
        ;; Keep even a partial printout protected when formatting fails.
        (when private
          (add-text-properties
           (point-min) (point-max)
           '(emacsvox-aural--password-source hidden
             rear-nonsticky (emacsvox-aural--password-source))))
        (set-buffer-modified-p nil)))
    (pop-to-buffer buffer)
    (emacs-lisp-mode)
    (goto-char (point-min))
    (emacsvox-speak--destination 'open-object)))

(defun emacsvox-wizards-show-memory-used ()
  "Convenience command to view state of memory used in this session so far."
  (interactive)
  (let ((buffer (get-buffer-create "*emacsvox-memory*")))
    (save-current-buffer
      (set-buffer buffer)
      (erase-buffer)
      (insert
       (apply 'format
              "Memory Statistics
 cons cells:\t%d
 floats:\t%d
 vectors:\t%d
 symbols:\t%d
 strings:\t%d
 miscellaneous:\t%d
 integers:\t%d\n"
              (memory-use-counts)))
      (insert "\nInterpretation of these statistics:\n")
      (insert (documentation 'memory-use-counts))
      (goto-char (point-min)))
    (pop-to-buffer buffer)
    (emacsvox-icon 'open-object)
    (emacsvox-speak-mode-line)))

;;;###autoload
(defun emacsvox-wizards-enumerate-matching-commands (pattern)
  "Return list of commands whose names match pattern."
  (interactive "sFilter Regex: ")
  (let ((result nil))
    (mapatoms
     #'(lambda (s)
         (when (and (commandp s)
                    (string-match pattern (symbol-name s)))
           (push s result))))
    result))

(defun emacsvox-wizards--advised-p (symbol)
  "Return non-nil when SYMBOL has native Emacsvox advice."
  (catch 'emacsvox-advice-found
    (advice-mapc
     (lambda (function properties)
       (let ((name (alist-get 'name properties)))
         (when
             (or
              (and name
                   (string-prefix-p "emacsvox" (format "%s" name)))
              (and (symbolp function)
                   (string-prefix-p
                    "emacsvox" (symbol-name function))))
           (throw 'emacsvox-advice-found t))))
     symbol)
    nil))

;;;###autoload
(defun emacsvox-wizards-enumerate-uncovered-commands (pattern &optional bound)
  "Enumerate unadvised commands matching pattern.
Optional interactive prefix arg `bound'
filters out commands that dont have an active key-binding."
  (interactive "sFilter Regex:\nP")
  (let ((result nil))
    (mapatoms
     #'(lambda (s)
         (let ((name (symbol-name s)))
           (when
               (and
                (string-match pattern name)
                (commandp s)
                (if bound (where-is-internal s nil nil t) t)
                (not (string-match "^emacsvox" name))
                (not (string-match "^ad-Orig" name))
                (not (emacsvox-wizards--advised-p s)))
             (push s result)))))
    (sort result
          #'(lambda (a b) (string-lessp (symbol-name a) (symbol-name b))))))

;;;###autoload
(defun emacsvox-wizards-module-enumerate-uncovered-commands (m)
  "Enumerate uncovered commands from module m"
  (interactive (list (read-library-name)))
  (let ((result nil)
        (f
         (format "%sc"
                 (find-library-name m))))
    (mapatoms
     #'(lambda (s)
         (when
             (and
              (commandp s)
              (string= f (symbol-file s))
              (not (emacsvox-wizards--advised-p s)))
           (push s result))))
    (sort result
          #'(lambda (a b)
              (string-lessp (symbol-name a) (symbol-name b))))))

;;;###autoload
(defun emacsvox-wizards-enumerate-unmapped-faces (&optional pattern)
  "Enumerate unmapped faces matching pattern."
  (interactive "sPattern:")
  (or pattern (setq pattern "."))
  (let ((buffer (get-buffer-create "*Result*"))
        (result
         (delq
          nil
          (mapcar
           #'(lambda (s)
               (let ((name (symbol-name s)))
                 (when
                     (and
                      (string-match pattern name)
                      (null (voice-setup-get-voice-for-face s)))
                   s)))
           (face-list)))))
    (setq result
          (sort result
                #'(lambda (a b)
                    (string-lessp (symbol-name a) (symbol-name b)))))
    (when (called-interactively-p 'interactive)
      (with-help-window buffer
        (cl-prettyprint result)
        (funcall-interactively #'pop-to-buffer buffer)))
    result))

(defun emacsvox-wizards-enumerate-undefined-faces ()
  "utility function to enumerate possibly old, obsolete maps that we have still
mapped to voices."
  (interactive)
  (delq nil
        (mapcar
         #'(lambda (face) (unless (facep face) face))
         (cl-loop for k being the hash-keys of voice-setup-face-voice-table
                  collect k))))

;;;###autoload
(defun emacsvox-wizards-enumerate-matching-faces (pattern)
  "Enumerate  faces matching pattern."
  (interactive "sPattern:")
  (let ((buffer (get-buffer-create "*Result*"))
        (result
         (delq
          nil
          (mapcar
           #'(lambda (s)
               (let ((name (symbol-name s)))
                 (when (string-match pattern name) name)))
           (face-list)))))
    (setq result
          (sort result
                #'(lambda (a b)
                    (string-lessp a b))))
    (when (called-interactively-p 'interactive)
      (with-help-window buffer
        (cl-prettyprint result)
        (funcall-interactively #'pop-to-buffer buffer)))
    result))

;;;  Shell Helper: Path Cleanup

(defun emacsvox-wizards-cleanup-shell-path ()
  "Cleans up duplicates in shell path env variable."
  (interactive)
  (let ((p (cl-delete-duplicates (parse-colon-path (getenv "PATH"))
                                 :test #'string=))
        (result nil))
    (setq result (mapconcat #'identity p ":"))
    (kill-new (format "export PATH=\"%s\"" result))
    (setenv "PATH" result)
    (message (setenv "PATH" result))))

(defun emacsvox-wizards-exec-path-from-shell ()
  "Update exec-path from shell path."
  (interactive)
  (emacsvox-wizards-cleanup-shell-path)
  (let ((dirs (split-string (getenv "PATH") ":"))
        (updated (copy-sequence exec-path)))
    (cl-loop
     for d in dirs do
     (cl-pushnew d updated :test #'string-equal))
    (setq exec-path updated)))

;;;  Run shell command on current file:

;;;###autoload
(defun emacsvox-wizards-shell-command-on-current-file (command)
  "Prompts for and runs shell command on current file."
  (interactive (list (read-shell-command "Command: ")))
  (shell-command (format "%s %s" command (buffer-file-name))))

;;;  Filtered buffer lists:

(defun emacsvox-wizards-view-buffers-filtered-by-predicate (predicate)
  "Display list of buffers filtered by specified predicate."
  (let ((buffer-list
         (cl-loop
          for b in (buffer-list)
          when (funcall predicate b) collect b))
        (buffer (get-buffer-create (format "*: Filtered Buffer Menu"))))
    (cl-assert buffer-list t "No buffers in this mode.")
    (when buffer-list
      (with-current-buffer buffer
        (Buffer-menu-mode)
        (list-buffers--refresh buffer-list)
        (tabulated-list-print))
      buffer)))

(defun emacsvox-wizards-view-buffers-filtered-by-mode (mode)
  "Display list of buffers filtered by specified mode."
  (switch-to-buffer
   (emacsvox-wizards-view-buffers-filtered-by-predicate
    #'(lambda (buffer)
        (with-current-buffer buffer
          (eq major-mode mode)))))
  (rename-buffer (format "Buffers Filtered By  %s" mode) 'unique)
  (emacsvox-icon 'open-object)
  (emacsvox-speak-line))

;;;###autoload
(defun emacsvox-wizards-view-buffers-filtered-by-this-mode ()
  "Buffer menu filtered by  mode of current-buffer."
  (interactive)
  (emacsvox-wizards-view-buffers-filtered-by-mode major-mode))

;;;###autoload
(defun emacsvox-wizards-view-buffers-filtered-by-m-player-mode ()
  "Buffer menu filtered by  m-player mode."
  (interactive)
  (switch-to-buffer
   (emacsvox-wizards-view-buffers-filtered-by-predicate
    #'(lambda (buffer)
        (with-current-buffer buffer
          (and
           (eq major-mode 'emacsvox-m-player-mode)
           (process-live-p (get-buffer-process buffer)))))))
  (rename-buffer "*Media Player Buffers*" 'unique)
  (emacsvox-icon 'open-object)
  (emacsvox-speak-line))

;;;###autoload
(defun emacsvox-wizards-eww-buffer-list ()
  "Display list of  EWW buffers."
  (interactive)
  (emacsvox-wizards-view-buffers-filtered-by-mode 'eww-mode))

;;;  TuneIn:

;;;###autoload
(defun emacsvox-wizards-tune-in-radio-browse (&optional category)
  "Browse Tune-In Radio.
Optional interactive prefix arg `category' prompts for a category."
  (interactive "P")
  (emacsvox-url-template-open
   (emacsvox-url-template-get
    (if category "Online RadioTime Categories" "Online RadioTime Browser"))))

;;;###autoload
(defun emacsvox-wizards-tune-in-radio-search ()
  "Search Tune-In Radio."
  (interactive)
  (emacsvox-url-template-open
   (emacsvox-url-template-get "Online RadioTime Search")))

;;;  Sports API:

(defvar emacsvox-wizards--xmlstats-standings-uri
  "https://erikberg.com/%s/standings.json"
  "URI Rest end-point template for standings in a given sport.
At present, handles mlb, nba.")

(defun emacsvox-wizards-xmlstats-standings-uri (sport)
  "Return REST URI end-point,
where `sport' is either mlb or nba."
  (format emacsvox-wizards--xmlstats-standings-uri sport))

(defun emacsvox-wizards--format-mlb-standing (s)
  "Format  MLB standing."
  (let-alist s
    (format
     "* %s %s  are %s in the %s %s.
They are at  %s/%s after %s games for an average of %s.
Current streak is %s; Win/Loss at Home: %s/%s, Away: %s/%s, Conference: %s/%s.
\n"
     .first_name .last_name .ordinal_rank .conference .division
     .won .lost .games_played .win_percentage
     .streak .home_won .home_lost .away_won .away_lost
     .conference_won .conference_lost)))

(defun emacsvox-wizards-mlb-standings (&optional raw)
  "Display MLB standings as of today.
Optional interactive prefix arg shows  unprocessed results."
  (interactive "P")
  (let ((buffer (get-buffer-create "*MLB Standings*"))
        (date (format-time-string "%B %e %Y"))
        (inhibit-read-only t)
        (standings
         (g-json-from-url (emacsvox-wizards-xmlstats-standings-uri "mlb"))))
    (with-current-buffer buffer
      (erase-buffer)
      (special-mode)
      (org-mode)
      (insert (format "* Standings: %s\n\n" date))
      (cond
       (raw
        (cl-loop
         for s across (g-json-get 'standing standings) do
         (cl-loop
          for f in s do
          (insert (format "%s:\t%s\n"
                          (car f) (cdr f))))
         (insert "\n")))
       (t
        (cl-loop
         for s across (g-json-get 'standing standings) do
         (insert (emacsvox-wizards--format-mlb-standing s)))))
      (goto-char (point-min))
      (funcall-interactively #'switch-to-buffer buffer))))

(defun emacsvox-wizards--format-nba-standing (s)
  "Format  NBA standing."
  (let-alist s
    (format
     "%s %s  are %s in the %s %s.
They are at  %s/%s after %s games for an average of %s.
Current streak is %s; Win/Loss at Home: %s/%s, Away: %s/%s, Conference: %s/%s.
\n"
     .first_name .last_name .ordinal_rank .conference .division
     .won .lost .games_played .win_percentage
     .streak .home_won .home_lost .away_won .away_lost
     .conference_won .conference_lost)))

(defun emacsvox-wizards-nba-standings (&optional raw)
  "Display NBA standings as of today.
Optional interactive prefix arg shows  unprocessed results."
  (interactive "P")
  (let ((buffer (get-buffer-create "*NBA Standings*"))
        (date (format-time-string "%B %e %Y"))
        (inhibit-read-only t)
        (standings
         (g-json-from-url (emacsvox-wizards-xmlstats-standings-uri "nba"))))
    (with-current-buffer buffer
      (erase-buffer)
      (special-mode)
      (insert (format "Standings: %s\n\n" date))
      (cond
       (raw
        (cl-loop
         for s across (g-json-get 'standing standings) do
         (cl-loop
          for f in s do
          (insert (format "%s:\t%s\n"
                          (car f) (cdr f))))
         (insert "\n")))
       (t
        (cl-loop
         for s across (g-json-get 'standing standings) do
         (insert (emacsvox-wizards--format-nba-standing s)))))
      (goto-char (point-min))
      (funcall-interactively #'switch-to-buffer buffer))))

;;;  Color at point:
(defun ems--color-diff (c1 c2)
  "Color difference"
  (color-cie-de2000
   (apply #'color-srgb-to-lab (color-name-to-rgb c1))
   (apply #'color-srgb-to-lab (color-name-to-rgb c2))))

;;;###autoload
(defun emacsvox-wizards-set-colors ()
  "Prompt for foreground and background colors."
  (interactive)
  (let ((bg (read-color "Background: "))
        (fg (read-color "Foreground: ")))
    (set-background-color bg)
    (set-foreground-color fg)
    (emacsvox-wizards-color-diff-at-point)))

;;;###autoload
(defun emacsvox-wizards-color-diff-at-point (&optional set)
  "Speak difference between background and foreground color at point.
With interactive prefix arg, set foreground and background color first."
  (interactive "P")
  (when set (call-interactively #'emacsvox-wizards-set-colors))
  (let* ((fg (foreground-color-at-point))
         (bg (background-color-at-point))
         (diff (ems--color-diff fg bg)))
    (message "Color distance is %.2f between %s and %s which is %s" diff
             (ems--color-name fg) (ems--color-name bg)
             (cdr (assq 'background-mode (frame-parameters))))))

(defun ems--color-hex (color)
  "Return Hex value for color."
  (apply #'color-rgb-to-hex (append (color-name-to-rgb color) '(2))))
(defvar ems--color-table (make-hash-table :test #'equal)
  "Table to memoize ntc color names.")

(defun ems--color-name (color)
  "Return the name and shade of COLOR when available, or COLOR itself."
  (interactive "P")
  (or (gethash color ems--color-table)
      (if (require 'name-this-color nil t)
          (let* ((match (cdr (ntc--get-closest-color color)))
                 (name (ntc--struct-name match))
                 (shade (ntc--struct-shade match)))
            (puthash color
                     (if (string= name shade) name
                       (concat (propertize name 'personality 'voice-bolden)
                               " shaded "
                               (propertize shade 'personality 'voice-annotate)))
                     ems--color-table))
        color)))

(defun emacsvox-wizards-frame-colors ()
  "Display frame's foreground/background color setting."
  (interactive)
  (message "%s on %s"
           (ems--color-name
            (frame-parameter (selected-frame) 'foreground-color))
           (ems--color-name
            (frame-parameter (selected-frame) 'background-color))))

(defun emacsvox-wizards--set-color (color)
  "Set color as foreground or background."
  (let ((choice (read-char "f:foreground, b:background")))
    (cl-case choice
      (?b (set-background-color color))
      (?f (set-foreground-color color)))
    (emacsvox-icon 'select-object)
    (call-interactively #'emacsvox-wizards-frame-colors)))

;;;###autoload
(defun emacsvox-wizards-colors ()
  "Display list of colors and setup a callback to activate color
under point as either the foreground or background color."
  (interactive)
  (list-colors-display nil nil '#'emacsvox-wizards--set-color))

;;;###autoload
(defun emacsvox-wizards-color-at-point ()
  "Echo foreground/background color at point."
  (interactive)
  (let ((weight (faces--attribute-at-point :weight))
        (slant (faces--attribute-at-point :slant))
        (family (faces--attribute-at-point :family)))
    (message "%s %s %s %s on %s"
             (if family family "")
             (if (eq 'normal weight) "" weight)
             (if (eq 'normal slant) "" slant)
             (ems--color-name (foreground-color-at-point))
             (ems--color-name (background-color-at-point)))))

;;;  Color Wheel:
(cl-defstruct ems--color-wheel
  "Color wheel holds RGB balues and step-size."
  red green blue step)

(defun ems--color-wheel-hex (w)
  "Return color value as hex."
  (format "#%02X%02X%02X"
          (ems--color-wheel-red w)
          (ems--color-wheel-green w)
          (ems--color-wheel-blue w)))

(defun ems--color-wheel-name (wheel)
  "Name of color  the wheel is set to currently."
  (ntc-name-this-color
   (format "#%02X%02X%02X"
           (ems--color-wheel-red wheel)
           (ems--color-wheel-green wheel)
           (ems--color-wheel-blue wheel))))

(defun ems--color-wheel-shade (wheel)
  "Shade of color  the wheel is set to currently."
  (ntc-shade-this-color
   (format "#%02X%02X%02X"
           (ems--color-wheel-red wheel)
           (ems--color-wheel-green wheel)
           (ems--color-wheel-blue wheel))))

(defun ems--color-wheel-describe (w fg)
  "Describe the current state of this color wheel."
  (let ((name (ems--color-wheel-name w))
        (hexcol
         (format "#%02X%02X%02X"
                 (ems--color-wheel-red w)
                 (ems--color-wheel-green w)
                 (ems--color-wheel-blue w)))
        (hex
         (format "%02X %02X %02X"
                 (ems--color-wheel-red w)
                 (ems--color-wheel-green w)
                 (ems--color-wheel-blue w)))
        (msg nil))
    (cond
     ((string= fg "red")
      (put-text-property 0 2 'personality 'voice-bolden hex))
     ((string= fg "green")
      (put-text-property 3 5 'personality 'voice-bolden hex))
     ((string= fg "blue")
      (put-text-property 6 8 'personality 'voice-bolden hex)))
    (setq msg (format "%s is a %s shade: %s"
                      name (ems--color-wheel-shade w) hex))
    (setq msg
          (propertize msg 'face `(:foreground ,fg :background ,hexcol)))
    msg))

;;;###autoload
(defun emacsvox-wizards-color-wheel (start)
  "Explore color names and shades using the optional name-this-color package.
START is a list of red, green and blue values between zero and one.
When called interactively, prompt for the starting color.

Keyboard Commands During Interaction:
Up/Down: Increase/Decrement along current axis using specified step-size.
=: Set value on current axis to number read from minibuffer.
Left/Right: Switch color axis along which to move.
b/f: Quit  wheel after setting background/foreground color to current value.
n: Read color name from minibuffer.
c: Complement  current color.
s: Set stepsize to number read from minibuffer.
q: Quit color wheel, after copying current hex value to kill-ring."
  (interactive '(nil))
  (unless (require 'name-this-color nil t)
    (user-error "The color wheel requires the name-this-color package"))
  (unless start
    (setq start (color-name-to-rgb (read-color "Start Color: "))))
  (setq start (mapcar #'(lambda (c) (round (* 255 c))) start))
  (let ((continue t)
        (colors '("red" "green" "blue"))
        (color "red")
        (this 0)
        (event nil)
        (w (make-ems--color-wheel
            :red (cl-first start)
            :green (cl-second start)
            :blue (cl-third start)
            :step 8)))
    (while continue
      (setq event (read-event (ems--color-wheel-describe w color)))
      (cond
       ((eq event ?c)
        (emacsvox-icon 'button)
        (setf (ems--color-wheel-red w) (- 255 (ems--color-wheel-red w)))
        (setf (ems--color-wheel-green w)
              (- 255 (ems--color-wheel-green w)))
        (setf (ems--color-wheel-blue w)
              (- 255 (ems--color-wheel-blue w))))
       ((eq event ?q)
        (setq continue nil)
        (emacsvox-icon 'close-object)
        (message "Copied color %s %s to kill ring"
                 (ems--color-wheel-hex w)
                 (ems--color-wheel-name w))
        (kill-new (ems--color-wheel-hex w)))
       ((eq event ?f)
        (setq continue nil)
        (emacsvox-icon 'close-object)
        (set-foreground-color (ems--color-wheel-hex w))
        (message "Setting foreground  color  to %s %s"
                 (ems--color-wheel-hex w)
                 (ems--color-wheel-name w))
        (kill-new (ems--color-wheel-hex w)))
       ((eq event ?b)
        (setq continue nil)
        (emacsvox-icon 'close-object)
        (set-background-color (ems--color-wheel-hex w))
        (message "Setting background color  to %s %s"
                 (ems--color-wheel-hex w)
                 (ems--color-wheel-name w))
        (kill-new (ems--color-wheel-hex w)))
       ((eq event ?s)
        (setf (ems--color-wheel-step w) (read-number "Step size: ")))
       ((eq event 'left)
        (setq this (% (+ this 2) 3))
        (setq color (elt colors this))
        (tts-speak (format "%s Axis" color)))
       ((eq event 'right)
        (setq this (% (+ this 1) 3))
        (setq color (elt colors this))
        (tts-speak (format "%s Axis" color)))
       ((eq event ?n)
        (setq start
              (mapcar #'(lambda (c) (round (* 255 c)))
                      (color-name-to-rgb (read-color "Start Color: "))))
        (setf (ems--color-wheel-red w) (cl-first start))
        (setf (ems--color-wheel-green w) (cl-second start))
        (setf (ems--color-wheel-blue w) (cl-third start)))
       ((eq event ?=)
        (cond
         ((string= color "red")
          (setf (ems--color-wheel-red w) (read-number "Red:"))
          (setf (ems--color-wheel-red w)
                (min 255 (ems--color-wheel-red w))))
         ((string= color "green")
          (setf (ems--color-wheel-green w) (read-number "Green:"))
          (setf (ems--color-wheel-green w)
                (min 255 (ems--color-wheel-green w))))
         ((string= color "blue")
          (setf (ems--color-wheel-blue w) (read-number "Blue:"))
          (setf (ems--color-wheel-blue w)
                (min 255 (ems--color-wheel-blue w))))
         (t (error "Unknown color %s" color))))
       ((eq event 'up)
        (cond
         ((string= color "red")
          (cl-incf (ems--color-wheel-red w) (ems--color-wheel-step w))
          (setf (ems--color-wheel-red w)
                (min 255 (ems--color-wheel-red w))))
         ((string= color "green")
          (cl-incf (ems--color-wheel-green w) (ems--color-wheel-step w))
          (setf (ems--color-wheel-green w)
                (min 255 (ems--color-wheel-green w))))
         ((string= color "blue")
          (cl-incf (ems--color-wheel-blue w) (ems--color-wheel-step w))
          (setf (ems--color-wheel-blue w)
                (min 255 (ems--color-wheel-blue w))))
         (t (error "Unknown color %s" color))))
       ((eq event 'down)
        (cond
         ((string= color "red")
          (cl-decf (ems--color-wheel-red w) (ems--color-wheel-step w))
          (setf (ems--color-wheel-red w)
                (max 0 (ems--color-wheel-red w))))
         ((string= color "green")
          (cl-decf (ems--color-wheel-green w) (ems--color-wheel-step w))
          (setf (ems--color-wheel-green w)
                (max 0 (ems--color-wheel-green w))))
         ((string= color "blue")
          (cl-decf (ems--color-wheel-blue w) (ems--color-wheel-step w))
          (setf (ems--color-wheel-blue w)
                (max 0 (ems--color-wheel-blue w))))
         (t (error "Unknown color %s" color))))
       (t
        (message
         "Left/Right Switches primary, Up/Down increases/decreases."))))))

;;;  Swap Foreground And Background:

;;;###autoload
(defun emacsvox-wizards-swap-fg-and-bg ()
  "Swap foreground and background."
  (interactive)
  (let ((fg (foreground-color-at-point))
        (bg (background-color-at-point)))
    (set-foreground-color bg)
    (set-background-color fg)
    (call-interactively #'emacsvox-wizards-color-diff-at-point)))

;;; Modus Theme And Friends:
;;;###autoload
(defun emacsvox-wizards-show-theme (palette)
  "Display colors in  palette.
Prompts for a color palette variable as used in the modus theme and
  its variants,
and pops to a buffer that describes the colors used in that palette."
  (interactive
   (list
    (intern
     (completing-read
      "Palette: "
      (cl-loop
       for s being the symbols
       when (and (boundp s)
                 (not (functionp s))
                 (string-match ".*palette$" (symbol-name s))) collect
       s)))))                           ; done reading input
  (with-current-buffer (get-buffer-create    "*Colors*") ; produce output
    (let ((inhibit-read-only  t))
      (erase-buffer)
      (insert (format "%s\n" palette))
      (cl-loop
       for p in  (symbol-value palette)
       when (stringp (cl-second p)) do
       (let ((c (ems--color-name (cl-second p))))
         (insert (format "%s:\t%s\t%s\n" (cl-first p) c (cl-second p))))))
    (setq buffer-read-only t)
    (special-mode))
  (emacsvox-icon 'open-object)
  (funcall-interactively #'switch-to-buffer "*Colors*")
  (goto-char (point-min))
  (emacsvox-speak-line))
;;;  Utility: Read from a pipe helper:

;; For use from etc/emacs-pipe.pl
;; Above can be used as a printer command in XTerm

(defun emacsvox-wizards-pipe ()
  "convenience function"
  (pop-to-buffer (get-buffer-create " *piped*"))
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

;;;  Customize Saved Settings  By Pattern:

;; Emacs' built-in customize-saved can be slow if the saved
;; customizations are many. This function allows one to clean-up
;; saved settings in smaller groups by specifying a pattern to match.

(defun emacsvox-wizards-customize-saved (pattern)
  "Customize saved options matching `pattern'.  This command enables
updating custom settings for a specific package or group of packages."
  (interactive "sFilter Pattrern: ")
  (let ((found nil))
    (mapatoms #'(lambda (symbol)
                  (and (string-match pattern (symbol-name symbol))
                       (or (get symbol 'saved-value)
                           (get symbol 'saved-variable-comment))
                       (boundp symbol)
                       (push (list symbol 'custom-variable) found))))
    (when (not found) (user-error "No saved user options matching %s"
                                  pattern))
    (ems-with-messages-silenced
     (emacsvox-icon 'progress)
     (custom-buffer-create
      (custom-sort-items found t nil)
      (format "*Customize %d Saved options Matching %s*" (length
                                                          found) pattern)))
    (emacsvox-icon 'task-done)
    (emacsvox-speak-mode-line)))

;;;  NOAA Weather API:

(defvar  ems--noaa-grid-endpoint
  "https://api.weather.gov/points/")

(defsubst ems--noaa-get-gridpoint (geo)
  "Return NOAA gridpoint from geo-coordinates."
  
  (let-alist geo
    (format "%s%.4f,%.4f" ems--noaa-grid-endpoint .lat .lng)))

;; NOAA: format time
;; NOAA data has a ":" in tz

(defsubst ems--noaa-time (fmt iso)
  "Utility function to correctly format ISO date-time strings from NOAA."
  ;; first strip offending ":" in tz
  (when (and (= (length iso) 25) (char-equal ?: (aref iso 22)))
    (setq iso (concat (substring iso 0 22) "00")))
  (format-time-string fmt (date-to-time iso)))

(defsubst ems--noaa-url (&optional geo)
  "Return NOAA Weather API REST end-point for specified lat/long.
Location is a Lat/Lng pair retrieved from Google Maps API."
  
  (cl-assert (or geo gmaps-my-address) nil "Location not specified.")
  (unless geo (setq geo (gmaps-address-geocode gmaps-my-address)))
  (let-alist ;;; return forecast url
      (g-json-from-url (ems--noaa-get-gridpoint geo))
    .properties.forecast))

(defun ems--noaa-get-data (ask)
  "Internal function that gets NOAA data and returns a results buffer."
  (let* ((buffer (get-buffer-create "*NOAA Weather*"))
         (inhibit-read-only t)
         (emacsvox-speak-messages nil)
         (date nil)
         (fmt "%A  %H:%M %h %d")
         (address
          (if (and ask (= 16 (car ask)))
              (completing-read
               "Address:"
               gmaps-location-table)
            gmaps-my-address))
         (geo (if (and ask (= 16 (car ask)))
                  (gmaps-address-geocode address)
                (gmaps-address-geocode gmaps-my-address)))
         (url (ems--noaa-url geo)))
    (with-current-buffer buffer
      (erase-buffer)
      (org-mode)
      (setq header-line-format (format "NOAA Weather For %s" address))
      ;; produce Daily forecast
      (setq fill-column 80)
      (let-alist (g-json-from-url url)
        (insert
         (format "* Forecast At %s For %s\n\n"
                 (ems--noaa-time fmt .properties.updateTime)
                 address))
        (cl-loop
         for p across .properties.periods do
         (let-alist p
           (insert
            (format
             "* Forecast For %s: %s\n\n%s\n\n"
             .name .shortForecast .detailedForecast)))
         ))
      (let-alist ;;; Now produce hourly forecast
          (g-json-from-url (concat url "/hourly"))
        (insert
         (format
          "\n* Hourly Forecast:Updated At %s \n"
          (ems--noaa-time fmt .properties.updateTime)))
        (cl-loop
         for p across .properties.periods do
         (let-alist p
           (unless (and
                    date
                    (string= date (ems--noaa-time "%x" .startTime)))
             (insert
              (format "** %s\n" (ems--noaa-time "%A %X" .startTime)))
             (setq date (ems--noaa-time "%x" .startTime)))
           (insert
            (format
             "  - %s %s %s:  Wind Speed: %s Wind Direction: %s\n"
             (ems--noaa-time "%R" .startTime)
             .shortForecast
             .temperature .windSpeed .windDirection))))
        (fill-region (point-min) (point-max) 'full))
      (setq buffer-read-only t)
      (goto-char (point-min)))
    buffer))

;;;###autoload
(defun emacsvox-wizards-noaa-weather (&optional ask)
  "Display weather  using NOAA Weather API.
Address is a string and can include house-number, street name,
city and zip.  Data is retrieved only once, subsequent calls
switch to previously displayed results. Kill that buffer or use
an interactive prefix arg (C-u) to get new data.  Optional second
interactive prefix arg (C-u C-u) asks for location address;
Default is to display weather for `gmaps-my-address'."
  (interactive "P")
  (let ((buffer
         (cond
          (ask (ems--noaa-get-data ask))
          ((get-buffer "*NOAA Weather*") (get-buffer "*NOAA Weather*"))
          (t (ems--noaa-get-data ask)))))
    (switch-to-buffer buffer)
    (emacsvox-icon 'select-object)
    (emacsvox-speak-line)))

;;;  generate declare-function statements:

(declare-function help--symbol-completion-table
                  "help-fns" (string pred action))

(defun emacsvox-wizards-gen-fn-decl (f &optional ext)
  "Generate declare-function call for function `f'.
Optional interactive prefix arg ext says this comes from an
external package."
  (interactive
   (list
    (read
     (completing-read
      "Function:"
      #'help--symbol-completion-table
      #'functionp))))
  (cl-assert (functionp f) t "Not a valid function")
  (let ((file (symbol-file f 'defun))
        (arglist (help-function-arglist f 'preserve)))
    (cl-assert file t "Function definition not found")
    (setq file (file-name-base file))
    (insert
     (format
      "(declare-function %s \"%s\" %s)\n"
      f
      (if ext (format "ext:%s" file) file)
      arglist))))

;;;  Google Newspaper:
(declare-function eww-display-dom-by-element "emacsvox-eww" (tag))

;;;###autoload
(defun emacsvox-wizards-google-news ()
  "Clean up news.google.com."
  (interactive)
  
  (add-hook
   'emacsvox-eww-post-hook
   #'(lambda nil (eww-display-dom-by-element 'h3)))
  (message "Press l to expand all sections.")
  (emacsvox-we-xslt-pipeline-filter
   `((,emacsvox-we-xsl-filter "//main") ;specs
     (,emacsvox-we-xsl-junk "//menu|//*[contains(@role,\"button\")]"))
   "https://news.google.com"
   'speak))

;;;  Use Threads To Call Command Asynchronously:

;; Experimental: Handle with care.

;;;###autoload
(defun emacsvox-wizards-execute-asynchronously (key)
  "Read key-sequence, then execute its command on a new thread."
  (interactive (list (read-key-sequence "Key Sequence: ")))
  (let ((l (local-key-binding key))
        (g (global-key-binding key))
        (k
         (when-let* ((map (get-text-property (point) 'keymap)))
           (lookup-key map key))))
    (cl-flet
        ((do-it (command)
           (make-thread command)
           (message "Running %s on a new thread." command)))
      (cond
       ((commandp k) (do-it k))
       ((commandp l) (do-it l))
       ((commandp g) (do-it g))
       (t (error "%s is not bound to a command." key))))))

;;;   Free Geo IP:

(defun emacsvox-wizards-free-geo-ip (&optional reverse-geocode)
  "Return list consisting of city and region_name.
Optional interactive prefix arg reverse-geocodes using Google Maps."
  (interactive "P")
  (let-alist
      (g-json-from-url "https://freegeoip.app/json")
    (if reverse-geocode
        (tts-speak
         (gmaps-reverse-geocode
          `((lat . ,.latitude) (lng . ,.longitude ))))
      (tts-speak-list (list  .city .region_name)))))

;;;  Open Frame On Remote Emacs:

(defcustom emacsvox-wizards-remote-workstation ""
  "Name of remote workstation."
  :type 'string
  :group 'emacsvox-wizards)

(defun emacsvox-wizards-remote-frame ()
  "Open a frame on a remote Emacs.
Remote workstation is  `emacsvox-wizards-remote-workstation'.
Works best when you already are ssh-impel-ed in and have a talking
  remote Emacs in   a local XTerm."
  (interactive )
  
  (cl-assert
   (> (length emacsvox-wizards-remote-workstation) 0) t
   "Set emacsvox-wizards-remote-workstation first.")
  (let ((title
         `((name .
                 ,(format
                   "%s:Emacs"
                   (cl-first
                    (split-string
                     emacsvox-wizards-remote-workstation "\\.")))))))
    (with-environment-variables
        (("TERM" "xterm"))
      (start-process
       "REmacs" "*REmacs*" "ssh"
       "-Y" ;;; forward Trusted X11
       emacsvox-wizards-remote-workstation
       "emacsclient" "-c"
       "-a" "''"
       "-F" (shell-quote-argument (prin1-to-string title))))))

;;;  describe-voice at point:
;;;###autoload
(defun emacsvox-wizards-describe-voice(personality)
  "Describe  voice --- analogous to \\[describe-face].
When called interactively, `personality' defaults to first
personality at point. "
  (interactive
   (list
    (let* ((v (tts-get-style)))
      (setq v
            (if (listp v)
                (mapcar #'symbol-name v)
              (symbol-name v)))
      (when (listp v) (setq v (cl-first v)))
      (read-from-minibuffer
       "Personality: "
       nil nil 'read nil  v))))
  (let ((settings nil)
        (n '(family average-pitch pitch-range stress richness punctuations))
        (values nil))
    (when personality
      (setq settings (intern (format "%s-settings" personality))))
    (cond
     ((symbol-value settings) ;;; globally bound, display it
      (setq values (symbol-value settings))
      (with-help-window (help-buffer)
        (with-current-buffer standard-output
          (insert (format "Personality: %s\n\n" personality ))
          (put-text-property (point-min) (point)
                             'personality personality)
          (cl-loop
           for i from 0 to (1- (length n))do
           (insert (format "%s: %s\n"
                           (elt n i) (elt values i))))))
      (when (called-interactively-p 'interactive)
        (emacsvox-speak-help)))
     (t (message "%s doesn't look like a valid personality." personality)))))

;;;  tex utils:

;;;###autoload
(defun emacsvox-wizards-end-of-word (arg)
  "Move forward ARG words and read the line with point indicated.
With a negative ARG, move backward to a word beginning."
  (interactive "p")
  (forward-word (or arg 1))
  (when (called-interactively-p 'interactive)
    (let ((emacsvox-show-point t))
      (emacsvox-speak-line))))

;;;###autoload
(defun emacsvox-wizards-comma-at-end-of-word ()
  "Move to the end of current word and add a comma."
  (interactive)
  (forward-word 1)
  (insert-char ?,))

;;;###autoload
(defun emacsvox-wizards-lacheck-buffer-file ()
  "Run Lacheck on the file visited by the current buffer."
  (interactive)
  (unless buffer-file-name
    (user-error "Buffer is not visiting a file"))
  (compile (concat "lacheck " (shell-quote-argument buffer-file-name))))

(declare-function emacsvox--tie-tex-words "emacsvox-advice-editing")

;;;###autoload
(defun emacsvox-wizards-tex-tie-current-word (n)
  "Tie adjacent words with up to N tildes, one by default.
Replace spaces or tabs on this line.  Stop at punctuation or the end
of the line.  A universal prefix makes up to four ties."
  (interactive "p")
  (require 'emacsvox-advice-editing)
  (emacsvox--tie-tex-words n 'wizards 'emacsvox-wizards-tex-tie-current-word))

;;; Snarf contents of a delimiter

;;;###autoload
(defun emacsvox-wizards-snarf-sexp (&optional delete)
  "Snarf the contents between delimiters at point.
Optional interactive prefix arg deletes it."
  (interactive "P")
  (let ((orig (point))
        (pair nil)
        (pairs
         '((?< ?>)
           (?\[ ?\])
           (?\( ?\))
           (?{ ?})
           (?\" ?\")
           (?' ?')
           (?` ?')
           (?| ?|)
           (?* ?*)
           (?/ ?/)
           (?- ?-)
           (?_ ?_)
           (?~ ?~)))
        (char (char-after))
        (stab nil))
    (setq pair
          (or (assq char pairs)
              (list char (read-char "Close Delimiter: "))))
    (setq stab (copy-syntax-table))
    (with-syntax-table stab
      (cond
       ((= (cl-first pair) (cl-second pair))
        (modify-syntax-entry (cl-first pair) "\"" )
        (modify-syntax-entry (cl-second pair) "\"" ))
       (t
        (modify-syntax-entry (cl-first pair) "(")
        (modify-syntax-entry (cl-second pair) ")")))
      (save-excursion
        (forward-sexp)
        (cond
         (delete
          (kill-region (1+ orig) (1- (point)))
          (emacsvox-icon 'delete-object))
         (t (kill-ring-save (1+ orig) (1- (point)))
            (emacsvox-icon 'mark-object)))
        (tts-speak (car kill-ring))))))

;;; Brightness Alert:

;; Watch for screen brightness changes and let user know if screen
;; comes on:

(defvar emacsvox-brightness-alert-delay 30
  "Number of seconds of idle time
before brightness is checked.")

(defvar emacsvox-brightness-timer nil
  "Idle timer that runs our brightness alert.")

(defcustom emacsvox-brightness-autoblack nil
  "Set to T to automatically turn display black."
  :type 'boolean
  :group 'emacsvox-wizards)

(defun emacsvox-brightness-alert ()
  "Check  brightness, alert and autoblack if set."
  
  (with-local-quit
    (unless (zerop (light-get))
      (emacsvox-icon 'alert-user)
      (when emacsvox-brightness-autoblack (light-black))
      (message "Brightness %s." (light-get)))))

(defun emacsvox-brightness-alert-toggle ()
  "Toggle brightness alert."
  (interactive)
  
  (cond
   ((null emacsvox-brightness-timer)
    (setq emacsvox-brightness-timer
          (run-with-timer
           emacsvox-brightness-alert-delay
           emacsvox-brightness-alert-delay
           'emacsvox-brightness-alert)))
   (t (cancel-timer emacsvox-brightness-timer)
      (setq emacsvox-brightness-timer nil)))
  (when (called-interactively-p 'interactive)
    (message "turned %s brightness alert"
             (if emacsvox-brightness-timer "on" "off"))
    (emacsvox-icon
     (if emacsvox-brightness-timer 'on 'off))))

(defun emacsvox-brightness-autoblack-toggle ()
  "Toggle brightness autoblack."
  (interactive)
  
  (setq emacsvox-brightness-autoblack (not emacsvox-brightness-autoblack))
  (when (called-interactively-p 'interactive)
    (message "Turned %s autoblack"
             (if emacsvox-brightness-autoblack ' "on" "off"))
    (emacsvox-icon
     (if emacsvox-brightness-autoblack 'on 'off))))

;;;  Content Locator:

;; Content locate wizard:
;; Like  m-player-locate-media but for documents (tex,html, org, pdf

(defvar emacsvox-wizards-content-extensions
  (eval-when-compile
    (let
        ((ext
          '("tex" "org" "html" "pdf")))
      (concat
       "\\."
       (regexp-opt (append ext (mapcar #'upcase ext)) 'parens)
       "$")))
  "Content extensions.")

(defun emacsvox-wizards-locate-content (pattern)
  "Locate content matching  pattern.  The results can be
 opened by \\[emacsvox-dired-open-this-file] locally bound to C-RET ."
  (interactive "sSearch Pattern: ")
  (let ((inhibit-read-only t)
        (locate-make-command-line
         #'(lambda (s) (list locate-command "-i" "--regexp" s))))
    (locate-with-filter
     (mapconcat #'identity
                (split-string pattern)
                "[ '/\"_.,-]")
     emacsvox-wizards-content-extensions)
    (goto-char (point-min))
    (emacsvox-icon 'open-object)
    (rename-buffer (format "Content  matching %s" pattern))
    (emacsvox-speak-mode-line)))

;;; BC Sounds:

(defun emacsvox-wizards-bbc-iplayer ()
  "Browse BBC Schedule from get_iplayer radio cache.
Bug: First run fails to bind keys.   Works on subsequent runs."
  (interactive)
  (funcall-interactively
   #'emacsvox-forms-find-file
   (expand-file-name "forms/get-iplayer.el" emacsvox-etc-directory)))

;;; Portfolio:

;;;###autoload
(defun emacsvox-wizards-portfolio ()
  "View stock quotes"
  (interactive )
  (emacsvox-url-template-open (emacsvox-url-template-get "CNBC Quotes")))

;;;  end of file

;; byte-compile-warnings: (noruntime )

;;; emacsvox-wizards.el ends here
