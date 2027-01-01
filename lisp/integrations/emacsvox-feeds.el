;;; emacsvox-feeds.el --- Atom, RSS -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, RSS, Atom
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
;; This module provides Feeds support for Emacsvox

;;  required modules

;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-feeds)
(defvar emacsvox-feeds-archive-file)
(eval-when-compile (require 'cl-lib))
(require 'cl-extra)
(require 'emacsvox-preamble)
(require 'emacsvox-xslt)
(require 'url)
(require 'eww)
(require 'browse-url)
(defvar emacsvox-eww-post-hook)
(defvar emacsvox-we-xsl-p)
(defvar emacsvox-feeds--post-hook nil
  "Actions to run after displaying the feed requested by this command.")
(defvar emacsvox-feeds--reload-target nil
  "EWW buffer to update in place after a successful reload.")
(defvar-local emacsvox-feeds--reload-number 0
  "Number of the latest feed reload requested in this buffer.")

(declare-function emacsvox-eww-autospeak "emacsvox-eww" ())
(declare-function emacsvox-eww--browse-with-reader "emacsvox-eww")
(declare-function emacsvox-eww--restore-feed "emacsvox-eww" ())
(declare-function emacsvox-eww-run-post-process-hook "emacsvox-eww")
(declare-function emacsvox--save-generated-settings "emacsvox-speak" (file generate))
(declare-function emacsvox--plain-yank-choice "emacsvox-input-protection" (text))

;;;   feed cache

(defgroup emacsvox-feeds nil
  "RSS Feeds for the Emacsvox desktop."
  :group 'emacsvox)

(defvar emacsvox-feeds-feeds-table (make-hash-table :test #'equal)
  "Hash table to enable efficient feed look up when adding feeds.")

(defun emacsvox-feeds-cache-feeds (&optional feeds)
  "Index FEEDS or the current subscriptions by URL."
  (dolist (feed (or feeds emacsvox-feeds))
    ;; Keep the original URL's speech properties for the feed reader.
    (puthash (substring-no-properties (cl-second feed)) feed
             emacsvox-feeds-feeds-table)))

(defcustom emacsvox-feeds
  '(
    ("Wired News" "http://www.wired.com/news_drop/netcenter/netcenter.rdf"  rss)
    ("BBC Podcast Directory" "http://www.bbc.co.uk/podcasts.opml" opml)
    ("CNet Tech News"  "http://feeds.feedburner.com/cnet/tcoc"  rss)
    )
  "Table of RSS/Atom feeds.
The feed list is persisted to file saved-feeds on exit."
  :type
  '(repeat
    (list :tag "Feed"
          (string :tag "Title")
          (string :tag "URI")
          (choice
           :tag "Type"
           (const :tag "RSS" rss)
           (const :tag "opml" opml)
           (const :tag "Atom" atom))))
  :initialize  'custom-initialize-reset
  :set
  #'(lambda (sym val)
      (set-default
       sym
       (sort
        val
        #'(lambda (a b)
            (string-lessp
             (downcase (string-trim (cl-first a)))
             (downcase (string-trim (cl-first b)))))))
      (setq emacsvox-feeds-feeds-table (make-hash-table :test #'equal))
      (emacsvox-feeds-cache-feeds val))
  :group 'emacsvox-feeds)

(defun emacsvox-feeds--archive-entries ()
  "Keep speech marks on feed names and URLs without saving live objects."
  (require 'emacsvox-input-protection)
  (cl-loop for (title url . rest) in emacsvox-feeds
           collect (cons (emacsvox--plain-yank-choice title)
                         (cons (emacsvox--plain-yank-choice url) rest))))

(add-hook
 'kill-emacs-hook
 (lambda ()
   (when (and (not noninteractive) (bound-and-true-p emacsvox-feeds))
     (let ((emacsvox-feeds (emacsvox-feeds--archive-entries)))
       (emacsvox--persist-variable
        'emacsvox-feeds (expand-file-name "saved-feeds" emacsvox-user-directory))))))

(defun emacsvox-feeds-added-p (feed-url)
  "Check if this feed has been added before."
  
  (gethash feed-url emacsvox-feeds-feeds-table))

;;;###autoload
(defun emacsvox-feeds-add-feed (title url type)
  "Add specified feed to our feed store."
  (interactive
   (list
    (read-from-minibuffer "Title: ")
    (read-from-minibuffer "URL: ")
    (cl-ecase (read-char-exclusive "a Atom, o OPML, r RSS: ")
      (?a 'atom)
      (?o 'opml)
      (?r 'rss))))
  
  (let ((found (emacsvox-feeds-added-p url)))
    (cond
     (found (message "Feed already present  as %s" (cl-first found)))
     (t (push (list title url type) emacsvox-feeds)
        (setopt emacsvox-feeds emacsvox-feeds)
        (message "Added feed as %s" title)))))

(defun emacsvox-feeds-delete-feed (title)
  "Delete specified feed from our feed store."
  (interactive
   (list (completing-read "Delete:" (mapcar #'cl-first emacsvox-feeds))))
  
  (setq emacsvox-feeds
        (cl-remove-if
         #'(lambda (f) (string= title (cl-first f)))
         emacsvox-feeds))
  (setopt emacsvox-feeds emacsvox-feeds)
  (message "Deleted %s" title))

(defvar emacsvox-feeds-archive-file
  (expand-file-name "feeds.el" emacsvox-user-directory)
  "Feed archive.")

(defun emacsvox-feeds-archive-feeds ()
  "Save your feed subscriptions in `emacsvox-feeds-archive-file'.
Skip the save if the archive has unsaved edits."
  (interactive)
  (require 'emacsvox-speak)
  (let ((feeds (emacsvox-feeds--archive-entries)))
    (when (eq t (emacsvox--save-generated-settings
                 emacsvox-feeds-archive-file
                 (lambda () (ems-with-messages-silenced (cl-prettyprint feeds)))))
      (emacsvox-icon 'save-object)
      (message "Archived %d %s in %s" (length feeds)
               (if (= (length feeds) 1) "feed" "feeds")
               emacsvox-feeds-archive-file))))

(defun emacsvox-feeds--read-archive ()
  "Read the complete feed list without disturbing an open archive."
  (if-let* ((editor (find-buffer-visiting emacsvox-feeds-archive-file)))
      (with-current-buffer editor
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-min))
            (read (current-buffer)))))
    (with-temp-buffer
      (insert-file-contents emacsvox-feeds-archive-file)
      (read (current-buffer)))))

(defun emacsvox-feeds-restore-feeds ()
  "Replace your subscriptions with the archived feeds, sorted by title.
If you have the archive open, read its current contents."
  (interactive)
  (unless (file-exists-p emacsvox-feeds-archive-file)
    (user-error "No archived feeds to restore. "))
  (setopt emacsvox-feeds (emacsvox-feeds--read-archive)))

(defun emacsvox-feeds-fastload-feeds ()
  "Replace your subscriptions in archive order and offer to save the setting.
If you have the archive open, read its current contents."
  (interactive)
  (unless (file-exists-p emacsvox-feeds-archive-file)
    (error "No archived feeds to restore. "))
  (setq emacsvox-feeds (emacsvox-feeds--read-archive))
  (clrhash emacsvox-feeds-feeds-table)
  (emacsvox-feeds-cache-feeds)
  (when (y-or-n-p
         (format "After restoring  we have a total of %d feeds. Save? "
                 (length emacsvox-feeds)))
    (customize-save-variable 'emacsvox-feeds emacsvox-feeds)))

;;;  display  feeds:
;;;###autoload
(defun emacsvox-feeds-feed-display (feed-url style &optional speak)
  "Fetch FEED-URL asynchronously and display it with STYLE.
If SPEAK is non-nil, read the first screen when the feed arrives."
  (let* ((read-process-output-max (* 1024 1024))
         (actions emacsvox-feeds--post-hook)
         (target emacsvox-feeds--reload-target)
         (page (when target (buffer-local-value 'eww-data target)))
         (number (when target
                   (with-current-buffer target (cl-incf emacsvox-feeds--reload-number)))))
    (url-retrieve
     feed-url
     (lambda (status)
       (let ((response (current-buffer)))
         (unwind-protect
             (when (or (not target)
                       (and (buffer-live-p target)
                            (with-current-buffer target
                              (and (= number emacsvox-feeds--reload-number)
                                   (eq eww-data page)))))
               (let ((emacsvox-feeds--post-hook actions)
                     (emacsvox-feeds--reload-target target))
                 (emacsvox-feeds-render status feed-url style speak)))
           (when (buffer-live-p response) (kill-buffer response)))))))
  (message "pulling feed.")
  (emacsvox-icon 'item))

(defun emacsvox-feeds-render (status feed-url style speak)
  "Check retrieval STATUS and display FEED-URL with STYLE.
If SPEAK is non-nil, read the rendered feed."
  (if-let* ((failure (plist-get status :error)))
      (message "%s" (error-message-string failure))
    (require 'emacsvox-eww)
    (let ((inhibit-read-only t)
          (browse-url-browser-function 'eww-browse-url)
          (coding-system-for-read 'utf-8)
          (coding-system-for-write 'utf-8)
          (emacsvox-xslt-options "--nonet --novalid")
          (actions emacsvox-feeds--post-hook))
      (goto-char (point-min))
      (unless (re-search-forward "\r?\n\r?\n" nil t)
        (user-error "Could not find the feed body"))
      (delete-region (point-min) (point))
      (unless (re-search-forward "[^ \t\r\n]" nil t)
        (user-error "The feed response was empty"))
      (decode-coding-region (point-min) (point-max) 'utf-8)
      (emacsvox-xslt-region
       style (point-min) (point-max)
       (list (emacsvox-xslt--string-param "base" feed-url)) 'no-comment)
      ;; A failed converter can leave an empty buffer after reporting
      ;; its error.  Do not open a blank page as a successful feed.
      (unless (save-excursion
                (goto-char (point-min))
                (skip-chars-forward " \t\r\n")
                (eobp))
        ;; A different EWW page may have opened while the feed was loading.
        (let ((emacsvox-we-xsl-p nil)
              (reader
               (lambda ()
                 (setq eww-data (plist-put eww-data :url feed-url)
                       eww-data (plist-put eww-data :emacsvox-feed-style style))
                 (emacsvox-eww--restore-feed)
                 (let ((emacsvox-eww-post-hook (copy-sequence actions)))
                   (when speak (emacsvox-eww-autospeak))
                   (emacsvox-eww-run-post-process-hook)))))
          (if (not emacsvox-feeds--reload-target)
              (emacsvox-eww--browse-with-reader reader nil 'transient)
            (let ((emacsvox-eww-post-hook (list reader)))
              (encode-coding-region (point-min) (point-max) 'utf-8)
              (goto-char (point-min))
              (insert "Content-Type: text/html; charset=utf-8\n\n")
              (goto-char (point-min))
              (eww-render nil feed-url nil emacsvox-feeds--reload-target))))))))

;;;###autoload
(defun emacsvox-feeds-rss-display (feed-url)
  "Display RSS feed."
  (interactive (list (ems--read-url)))
  
  (emacsvox-icon 'open-object)
  (emacsvox-feeds-feed-display feed-url emacsvox-rss-xsl 'speak))

;;;###autoload
(defun emacsvox-feeds-opml-display (feed-url)
  "Display OPML feed."
  (interactive (list (ems--read-url)))
  
  (emacsvox-feeds-feed-display feed-url emacsvox-opml-xsl 'speak))

;;;###autoload
(defun emacsvox-feeds-select-feed (feed-type)
  "Prompt for feed-type (Atom, RSS, OPML and open it."
  (interactive
   (list
    (read-char "a Atom, o OPML, r RSS")))
  (cl-case feed-type
    (?a (call-interactively 'emacsvox-feeds-atom-display))
    (?o (call-interactively 'emacsvox-feeds-opml-display))
    (?r (call-interactively 'emacsvox-feeds-rss-display))
    (otherwise (keyboard-quit))))

;;;###autoload
(defun emacsvox-feeds-atom-display (feed-url)
  "Display ATOM feed."
  (interactive (list (ems--read-url)))
  
  (emacsvox-icon 'open-object)
  (emacsvox-feeds-feed-display feed-url emacsvox-atom-xsl 'speak))

;;;  Validate Feed:

;;;   view feed

;;; Helper:
(defun emacsvox-feeds-browse-feed (feed &optional speak)
  "Display specified feed.
Argument `feed' is a feed structure (label url type)."
  (let ((uri (cl-second feed))
        (type  (cl-third feed))
        (style nil))
    (setq style
          (cond
           ((eq type 'rss)emacsvox-rss-xsl)
           ((eq type 'opml) emacsvox-opml-xsl)
           ((eq type 'atom) emacsvox-atom-xsl)
           (t (error "Unknown feed type %s" type))))
    (emacsvox-feeds-feed-display uri style speak)))

;;;###autoload
(defun emacsvox-feeds-browse (feed)
  "Browse   feed."
  (interactive
   (list
    (let ((completion-ignore-case t))
      (completing-read "Feed:" emacsvox-feeds nil 'must-match))))
  (let ((emacsvox-feeds--post-hook (list (lambda () (emacsvox-icon 'open-object)))))
    (emacsvox-feeds-browse-feed (assoc feed emacsvox-feeds) 'speak)))

;;;  Finding Feeds:

(define-button-type 'emacsvox-feeds-feed-button
  'follow-link t
  'action 'emacsvox-feeds-feed-button-action
  'link nil ;site url
  'url nil; site url
  )

(defun emacsvox-feeds-feed-button-action (button)
  "Open feed associated with this button."
  (let ((browse-url-browser-function  'eww-browse-url)
        (url (button-get button 'url))
        (link (button-get button 'link)))
    (cond
     ((zerop (length url)) ; missing feed url
      (browse-url link))
     ((string-match "atom" url)
      (emacsvox-feeds-atom-display url))
     ((string-match "blogspot" url)
      (emacsvox-feeds-atom-display url))
     ((string-match "rss" url)
      (emacsvox-feeds-rss-display url))
     (t (emacsvox-feeds-rss-display url)))))

(provide 'emacsvox-feeds)

;;; emacsvox-feeds.el ends here
