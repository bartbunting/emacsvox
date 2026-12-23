;;; emacsvox-webspace.el --- Webspaces -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop webspace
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
;; WEBSPACE == Smart Web Gadgets For The Emacsvox Desktop
;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-curl)
(defvar emacsvox-webspace-feeds)
(defvar emacsvox-webspace-headlines)
(defvar emacsvox-webspace-headlines-buffer)
(defvar emacsvox-webspace-headlines-period)
(defvar emacsvox-xslt)
(defvar emacsvox-xslt-directory)
(defvar g-curl-options)

;;  Required modules: 

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-we)
(require 'ring)
(require 'derived)
(require 'gweb)
(require 'emacsvox-feeds)

;;;  WebSpace Mode:

;; Define a derived-mode called WebSpace that is generally useful for
;; hypetext display.

(define-derived-mode emacsvox-webspace-mode special-mode
  "Webspace Interaction"
  "Major mode for Webspace interaction.\n\n
\\{emacsvox-webspace-mode-map}")

(cl-declaim (special emacsvox-webspace-mode-map))
(set-keymap-parent emacsvox-webspace-mode-map button-buffer-map)
(cl-loop for k in
         '(
           ("q" bury-buffer)
           ("." emacsvox-webspace-filter)
           ("'" emacsvox-speak-rest-of-buffer)
           ("<" beginning-of-buffer)
           (">" end-of-buffer)
           ("/" search-forward)
           ("?" search-backward)
           ("y" emacsvox-webspace-yank-link)
           ("n" forward-button)
           ("p" backward-button)
           ("f" forward-button)
           ("b" backward-button))
         do
         (emacsvox-keymap-update emacsvox-webspace-mode-map k))

(defun emacsvox-webspace-act-on-link (action &rest args)
  "Apply action to link under point."
  (let ((link (get-text-property (point) 'link)))
    (if link
        (apply action link args)
      (message "No link under point."))))

(declare-function emacsvox--plain-yank-choice "emacsvox-input-protection")
(declare-function emacsvox--observe-choice-copy "emacsvox-advice-editing")
(declare-function emacsvox--present-copy "emacsvox-advice-editing")

(defun emacsvox-webspace-yank-link ()
  "Copy the link at point to the kill ring."
  (interactive)
  (let* ((button (button-at (point)))
         (link (and button
                    (or (cl-second (button-get button 'feed))
                        (button-get button 'link)
                        (button-get button 'url)))))
    (unless (stringp link) (error "No link under point"))
    (require 'emacsvox-input-protection)
    (require 'emacsvox-advice-editing)
    (let ((saved (cdr (emacsvox--observe-choice-copy
                       #'kill-new (list link) (emacsvox--plain-yank-choice link)))))
      (emacsvox--present-copy 'webspace saved)
      (let ((emacsvox-speak-messages nil))
        (message "%s" (if (stringp saved) saved "Nothing copied"))))))

(defun emacsvox-webspace-open ()
  "Open headline at point by following its link property."
  (interactive)
  (emacsvox-webspace-act-on-link 'browse-url))

(defun emacsvox-webspace-filter ()
  "Open headline at point and filter for content."
  (interactive)
  (let ((link (get-text-property (point) 'link)))
    (if link
        (emacsvox-we-xslt-filter
         emacsvox-we-recent-xpath-filter
         link 'speak)
      (message "No link under point."))))

;;;  WebSpace Display:

(defun emacsvox-webspace-display (infolet)
  "Displays specified infolet.
Infolets use the same structure as mode-line-format and header-line-format.
Generates auditory and visual display."
  
  (setq header-line-format infolet)
  (emacsvox-aural-submit
   (format-mode-line header-line-format)
   :module 'webspace :occasion 'state-change :lane 'main
   :compatibility-actions (list (emacsvox-aural-compatibility-icon 'progress))
   :delivery-policy 'replaceable :replacement-key 'speaker :interruption-policy 'lane))

;;;###autoload
(define-prefix-command 'emacsvox-webspace 'emacsvox-webspace-keymap)

(cl-declaim (special emacsvox-webspace-keymap))

(cl-loop for k in
         '(
           ("h" emacsvox-webspace-headlines)
           (" " emacsvox-webspace-headlines-browse)
           )
         do
         (define-key emacsvox-webspace-keymap (cl-first k) (cl-second k)))

;;;  Headlines:

(cl-defstruct emacsvox-webspace-fs
  feeds
  titles ; (title url)
  timer slow-timer
  index)

(defvar emacsvox-webspace-headlines nil
  "Feedstore structure to use a continuously updating ticker.")

(defvar emacsvox-webspace-headlines-period '(0 1800 0)
  "How often we fetch from a feed.")
(defun emacsvox-webspace-feed-titles (feed-url)
  "Return a list  `((title url)...) given an RSS/Atom  feed  URL."
  (with-temp-buffer
    (shell-command
     (format "%s %s %s | %s %s - "
             emacsvox-curl g-curl-options feed-url
             emacsvox-xslt
             (expand-file-name "feed-titles.xsl" emacsvox-xslt-directory))
     (current-buffer))
    (goto-char (point-min))
    ;; newline -> spc
    (while (re-search-forward "\n" nil t) (replace-match " "))
    (goto-char (point-min))
    (read (current-buffer))))

(defun emacsvox-webspace-headlines-fetch (feed)
  "Add headlines from specified feed to our cache.
Newly found headlines are inserted into the ring within our feedstore."
  (let* ((last-update (get-text-property 0 'last-update feed))
         (titles (emacsvox-webspace-fs-titles emacsvox-webspace-headlines))
         (new-titles nil))
    (when                     ; check if we need to add from this feed
        (or (null last-update)          ;  at most every half hour
            (time-less-p
             emacsvox-webspace-headlines-period  (time-since last-update)))
      (put-text-property 0 1 'last-update (current-time) feed)
      (setq new-titles (emacsvox-webspace-feed-titles feed))
      (when (listp new-titles)
        (mapc
         #'(lambda (h)
             (unless (ring-member titles h)
               (ring-insert titles h)))
         new-titles)))))

(defun emacsvox-webspace-fs-next (fs)
  "Return next feed and increment index for fs."
  (let ((feed-url
         (aref
          (emacsvox-webspace-fs-feeds fs)
          (emacsvox-webspace-fs-index fs))))
    (setf (emacsvox-webspace-fs-index fs)
          (% (1+ (emacsvox-webspace-fs-index fs))
             (length (emacsvox-webspace-fs-feeds fs))))
    feed-url))

(defun emacsvox-webspace-headlines-populate ()
  "populate fs with headlines from all feeds."
  
  (dotimes (_i (length (emacsvox-webspace-fs-feeds
                        emacsvox-webspace-headlines)))
    (condition-case nil
        (emacsvox-webspace-headlines-fetch
         (emacsvox-webspace-fs-next emacsvox-webspace-headlines))
      (error nil))))

(defun emacsvox-webspace--fetch-next ()
  "Fetch from the next ticker feed if it is due for an update."
  (with-local-quit
    (emacsvox-webspace-headlines-fetch
     (emacsvox-webspace-fs-next emacsvox-webspace-headlines))))

(defun emacsvox-webspace-headlines-refresh ()
  "Update headlines."
  (emacsvox-webspace--fetch-next)
  (emacsvox-icon 'progress)
  t)

(defun emacsvox-webspace-headlines-update ()
  "Setup news updates.
Updated headlines found in emacsvox-webspace-headlines."
  (interactive)
  
  (let ((timer nil)
        (slow-timer nil))
    (setq timer
          (run-with-idle-timer
           60 t 'emacsvox-webspace-headlines-refresh))
    (setq slow-timer
          (run-with-idle-timer
           3600
           t 'emacsvox-webspace-headlines-populate))
    (setf (emacsvox-webspace-fs-timer emacsvox-webspace-headlines) timer)
    (setf
     (emacsvox-webspace-fs-slow-timer emacsvox-webspace-headlines)
     slow-timer)))

(defun emacsvox-webspace-next-headline ()
  "Return next headline to display."
  
  (let ((titles (emacsvox-webspace-fs-titles emacsvox-webspace-headlines)))
    (when (ring-empty-p titles)
      (emacsvox-webspace--fetch-next))
    (if (ring-empty-p titles)
        "No News Is Good News"
      (let ((headline (ring-remove titles 0)))
        (ring-insert-at-beginning titles headline)
        (car headline)))))
(defcustom emacsvox-webspace-feeds
  nil
  "Feeds to use in Headline Ticker."
  :type '(repeat (string :tag "URL"))
  :group 'emacsvox-webspace)

;;;###autoload
(defun emacsvox-webspace-headlines ()
  "Startup Headlines ticker using RSS/Atom  feeds."
  (interactive)
  (cl-assert
   emacsvox-webspace-feeds
   t "First add some feeds to emacsvox-webspace-feeds.")
  (unless emacsvox-webspace-headlines
    (setq emacsvox-webspace-headlines
          (make-emacsvox-webspace-fs
           :feeds
           (apply #'vector emacsvox-webspace-feeds)
           :titles (make-ring (* 10 (length emacsvox-webspace-feeds)))
           :index 0)))
  (unless (emacsvox-webspace-fs-timer emacsvox-webspace-headlines)
    (call-interactively 'emacsvox-webspace-headlines-update))
  (emacsvox-webspace-display '((:eval (emacsvox-webspace-next-headline)))))

(defvar emacsvox-webspace-headlines-buffer "*Headlines*"
  "Name of buffer that displays headlines.")

(defvar-local emacsvox-webspace--listing nil
  "Identity and original modification tick of this generated list.")

(defun emacsvox-webspace--find-list (kind name)
  "Find an untouched Webspace list of KIND requested under NAME."
  (cl-find-if
   (lambda (buffer)
     (and (buffer-local-value 'emacsvox-webspace--listing buffer)
          (with-current-buffer buffer
            (and (eq major-mode 'emacsvox-webspace-mode)
                 (not buffer-file-name)
                 (not (buffer-base-buffer))
                 (not (buffer-modified-p))
                 (not (buffer-narrowed-p))
                 (equal emacsvox-webspace--listing
                        (list kind name (buffer-name) (buffer-chars-modified-tick)))))))
   (buffer-list)))

(defun emacsvox-webspace--finish-list (kind name)
  "Record the generated list of KIND and requested NAME before mode hooks run."
  (let ((listing (list kind name (buffer-name) (buffer-chars-modified-tick))))
    (set-buffer-modified-p nil)
    (emacsvox-webspace-mode)
    (setq emacsvox-webspace--listing listing)))

(defun emacsvox-webspace-headlines-browse ()
  "Display buffer of browsable headlines."
  (interactive)
  (unless emacsvox-webspace-headlines
    (error "No cached headlines in this Emacs session."))
  (let* ((name emacsvox-webspace-headlines-buffer)
         (buffer (or (emacsvox-webspace--find-list 'headlines name)
                     (generate-new-buffer name))))
    (with-current-buffer buffer
      (setq buffer-undo-list  t)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (goto-char (point-min))
        (insert "Press enter to open stories.\n\n")
        (put-text-property (point-min) (point) 'face 'font-lock-doc-face)
        (cl-loop
         for h in
         (delq nil
               (ring-elements
                (emacsvox-webspace-fs-titles emacsvox-webspace-headlines)))
         and position  from 1
         do
         (insert (format "\n%d\t" position))
         (emacsvox-webspace-headlines-insert-button h))
        (goto-char (point-min))
        (flush-lines "^ *$")
        (emacsvox-webspace--finish-list 'headlines name)))
    (switch-to-buffer buffer))
  (goto-char (point-min))
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

(define-button-type 'emacsvox-webspace-headline
  'follow-link t
  'link nil
  'help-echo "Open Headline"
  'action #'emacsvox-webspace-headline-action)

(defun emacsvox-webspace-headline-action (button)
  "Open story associated with this button."
  (browse-url (button-get button 'link)))

(defun emacsvox-webspace-headlines-insert-button (headline)
  "Insert a button for this headline at point."
  (insert-text-button
   (car headline)
   'type 'emacsvox-webspace-headline
   'link (cadr headline)))

;;;  Feed Reader:

;; In memory of Google Reader:

(defvar emacsvox-webspace-reader-buffer "Reader"
  "Name of Reader buffer.")

;; New Reader using emacsvox-feeds:

(define-button-type 'emacsvox-webspace-feed-link
  'follow-link t
  'feed nil
  'help-echo "Open Feed"
  'action #'emacsvox-webspace-feed-reader-action)

(defun emacsvox-webspace-feed-reader-insert-button (feed)
  "Insert a button for this feed at point."
  (insert-text-button
   (cl-first feed) ; label
   'type 'emacsvox-webspace-feed-link
   'feed feed))

(defun emacsvox-webspace-feed-reader-action (button)
  "Open feed associated with this button."
  (emacsvox-feeds-browse-feed (button-get button 'feed)))

;;;###autoload
(defun emacsvox-webspace-feed-reader (&optional refresh)
  "Display Feed Reader Feed list in a WebSpace buffer.
Optional interactive prefix arg forces a refresh."
  (interactive "P")
  
  (if-let* ((buffer (and (not refresh)
                         (emacsvox-webspace--find-list
                          'reader emacsvox-webspace-reader-buffer))))
      (switch-to-buffer buffer)
    (emacsvox-webspace-feed-reader-create))
  (goto-char (point-min))
  (emacsvox-speak-mode-line)
  (emacsvox-icon 'open-object))

(defun emacsvox-webspace-feed-reader-create ()
  "Prepare the feed reader, leaving other buffers and edited lists intact."
  (let* ((name emacsvox-webspace-reader-buffer)
         (buffer (or (emacsvox-webspace--find-list 'reader name)
                     (generate-new-buffer name))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (goto-char (point-min))
        (insert "Press enter to open feeds.\n\n")
        (put-text-property (point-min) (point) 'face 'font-lock-doc-face)
        (cl-loop
         for f in emacsvox-feeds
         and position  from 1 do
         (insert (format "%d\t" position))
         (emacsvox-webspace-feed-reader-insert-button f)
         (insert "\n"))
        (emacsvox-webspace--finish-list 'reader name)))
    (switch-to-buffer buffer)))

(provide 'emacsvox-webspace)

;;; emacsvox-webspace.el ends here
