;;; emacsvox-websearch.el --- search utilities  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, WWW interaction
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

;; This module provides utility functions for searching the WWW

;;; Code:

;;; Forward variable declarations:

(defvar calendar-mark-ring)
(defvar emacsvox-eww-masquerade)
(defvar emacsvox-google-toolbelt)
(defvar emacsvox-websearch-google-lite)


;;  required modules
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-google)
(require 'gweb)
(declare-function word-at-point "thingatpt" (&optional no-properties))
(declare-function calendar-cursor-to-date "calendar" (&optional error event))
(declare-function emacsvox-eww-autospeak "emacsvox-eww" nil)
(declare-function emacsvox-eww--call-with-page-actions "emacsvox-eww")

(declare-function gweb-google-autocomplete "gweb" (&optional prompt))
(declare-function calendar-astro-date-string "cal-julian" (&optional date))
;;;###autoload
(define-prefix-command 'emacsvox-websearch)
(cl-declaim (special emacsvox-websearch))

(cl-loop
 for b in
 '(
   ("C-a"       emacsvox-websearch-amazon-search)
   ("SPC"       emacsvox-websearch-google-feeling-lucky)
   ("?"         emacsvox-websearch-help)
   ("G"         emacsvox-websearch-gutenberg)
   ("a"         emacsvox-websearch-google-lite)
   ("f"         emacsvox-websearch-foldoc-search)
   ("g"         emacsvox-websearch-google)
   ("i"         emacsvox-websearch-google-with-toolbelt)
   ("j"         emacsvox-websearch-ask-jeeves)
   ("n"         emacsvox-websearch-google-news)
   ("u"         emacsvox-websearch-web-filter-google)
   ("w"         emacsvox-websearch-wikipedia-search)
   ("y"         emacsvox-websearch-youtube-search))
 do
 (emacsvox-keymap-update emacsvox-websearch b ))

(defun emacsvox-websearch-help ()
  "Displays key mapping used by Emacsvox Websearch."
  (interactive)
  (funcall-interactively 'describe-bindings (kbd "C-e /") ))

;;;  helpers to read the query

(defvar ems--ws-history nil
  "Holds history of search queries.")

(defsubst emacsvox-websearch-read (prompt)
  "Read search query"
  (let* ((minibuffer-allow-text-properties t)
         (q (g--query-text (read-from-minibuffer prompt nil nil nil 'ems--ws-history))))
    (cl-pushnew q ems--ws-history :test #'string=)
    q))

;;; post-processor
(defun emacsvox-websearch--match-action (locator speaker args)
  "Return an action that reads the match for LOCATOR using SPEAKER and ARGS."
  (lambda ()
    (when (eq (window-buffer) (current-buffer))
      (if (search-forward locator nil t)
          (progn
            (recenter 0)
            (apply speaker args))
        (message "Your search appears to have failed.")))))

(defun emacsvox-websearch-post (locator speaker &rest args)
  "Set up post processing steps on a result page.
LOCATOR is a string to search for in the results page.
SPEAKER is a function to call to speak relevant information.
ARGS specifies additional arguments to SPEAKER if any."
  (add-hook 'emacsvox-eww-post-hook
            (emacsvox-websearch--match-action locator speaker args) 'at-end))

(defun emacsvox-websearch--find-query (base query)
  "Search BASE for QUERY and read the matching line on its own page."
  (require 'emacsvox-eww)
  (let ((url (concat base (g--encode-parts query #'url-hexify-string))))
    (emacsvox-eww--call-with-page-actions
     url (list (emacsvox-websearch--match-action query #'emacsvox-speak-line nil))
     #'browse-url url)))

;;;  FolDoc

(defun emacsvox-websearch-foldoc-search (query)
  "Perform a FolDoc search. "
  (interactive (list (emacsvox-websearch-read "Computing Dict: ")))
  (emacsvox-websearch--find-query "http://foldoc.org/" query))

;;;  Gutenberg

(defun emacsvox-websearch-gutenberg (type query)
  "Perform an Gutenberg search"
  (interactive
   (list
    (read-char "Author a, Title t")
    (emacsvox-websearch-read "Gutenberg query: ")))
  (emacsvox-websearch--find-query
   (concat "http://digital.library.upenn.edu/webbin/book/search?"
           (cl-ecase type
             (?a "author=")
             (?t "title=")))
   query))

;;;  google

(defvar emacsvox-websearch-google-uri
  "https://www.google.com/search?q="
  "Base  URI for Google search")

(defvar emacsvox-websearch-google-options nil
  "Additional options to pass to Google e.g. &xx=yy...")

(defvar emacsvox-websearch-google-lite
  "https://www.google.com/search?num=25&lite=90586&q=%s"
  "Using Google Lite.")

(defvar emacsvox-websearch-wf-google
  "https://www.google.com/search?num=25&lite=90586&udm=14&q=%s"
  "Using Google Lite with Web Filter turned on.")

(defvar emacsvox-eww-post-hook)
(declare-function emacsvox-eww--read-first-window "emacsvox-eww")

(defun emacsvox-websearch--read-google (&optional prompt)
  "Complete a query at PROMPT without changing an existing results page."
  (if (not (derived-mode-p 'eww-mode)) (gweb-google-autocomplete prompt)
    (let ((emacsvox-google-query nil))
      (gweb-google-autocomplete prompt))))

(defun emacsvox-websearch--read-results ()
  "Read the first results in place, skipping the filter summary when possible."
  (when (eq (window-buffer) (current-buffer))
    (goto-char (point-min))
    (save-restriction
      ;; The XPath filter appends its own heading, even for an empty result.
      (when-let* ((end (save-excursion
                         (goto-char (point-max))
                         (re-search-backward
                          (rx bol "Summary:" (+ space) (+ digit)
                              (+ space) "Nodes" (+ space) "Matching" (+ space))
                          nil t)))
                  ((get-text-property end 'h2))
                  ((save-excursion (re-search-forward "[^[:space:]]" end t))))
        (narrow-to-region (point-min) end))
      (let* ((first (text-property-not-all (point-min) (point-max) 'h nil))
             (after (or (save-excursion (re-search-forward (rx "Search" (+ space) "Tools") nil t))
                        (and first (get-text-property first 'h1)
                             (next-single-property-change first 'h nil (point-max)))))
             (result (and after (text-property-not-all after (point-max) 'h nil))))
        (goto-char (or result first (point-min))))
      (emacsvox-eww--read-first-window))))

(defun emacsvox-websearch--google-page (query kind &optional tools)
  "Open QUERY in Google view KIND and keep TOOLS with the result.
With TOOLS set to t, prompt for an option before opening the page."
  (require 'emacsvox-eww)
  (let* ((lucky (eq kind 'lucky))
         (emacsvox-eww-masquerade
          (if (memq kind '(lite web)) t emacsvox-eww-masquerade))
         (belt (let ((emacsvox-google-toolbelt nil))
                 (cond
                  ((eq tools t) (emacsvox-google--choose-tool (emacsvox-google-toolbelt)))
                  (tools tools)
                  (t (emacsvox-google-toolbelt)))))
         (url (concat
               (pcase kind
                 ('lite (format emacsvox-websearch-google-lite query))
                 ('web (format emacsvox-websearch-wf-google query))
                 (_ (concat emacsvox-websearch-google-uri query "&num=25")))
               emacsvox-websearch-google-options
               (emacsvox-google-toolbelt-to-tbs belt)
               (emacsvox-google-toolbelt-to-tbm belt)
               (when lucky (concat "&btnI=" (url-hexify-string "I'm Feeling Lucky")))))
         (actions
          (let ((emacsvox-eww-post-hook nil))
            (emacsvox-google-cache-query query)
            (emacsvox-google-cache-toolbelt belt)
            (if lucky (emacsvox-eww-autospeak)
              (add-hook 'emacsvox-eww-post-hook #'emacsvox-websearch--read-results 'at-end))
            emacsvox-eww-post-hook)))
    (if lucky
        (emacsvox-eww--call-with-page-actions url actions #'browse-url url)
      (emacsvox-eww--call-with-page-actions
       url actions #'emacsvox-we-extract-by-id-list ems--google-filter url))))

(defun emacsvox-websearch-google (query &optional flag)
  "Perform a Google search.  First optional interactive prefix arg
`flag' prompts for additional search options. Second interactive
prefix arg is equivalent to hitting the I'm Feeling Lucky button on Google. "
  (interactive (list (emacsvox-websearch--read-google) current-prefix-arg))
  (emacsvox-websearch--google-page
   query (and (equal flag '(16)) 'lucky) (equal flag '(4))))

(defun emacsvox-websearch-google-lite (query &optional options)
  "Use Google Lite.
Optional prefix arg prompts for toolbelt options."
  (interactive (list (emacsvox-websearch--read-google "Q: ") current-prefix-arg))
  (emacsvox-websearch--google-page query 'lite (and options t)))

(defun emacsvox-websearch-web-filter-google (query &optional options)
  "Use Google Lite with Web filter.
Optional prefix arg prompts for toolbelt options."
  (interactive
   (list (emacsvox-websearch--read-google "WFGoogle: ") current-prefix-arg))
  (emacsvox-websearch--google-page query 'web (and options t)))

(defun emacsvox-websearch-google-with-toolbelt (query)
  "Launch Google search with toolbelt."
  (interactive (list (emacsvox-websearch--read-google "IGoogle: ")))
  (emacsvox-websearch-google-lite query 'use-toolbelt))

(defun emacsvox-websearch-google-feeling-lucky (query)
  "Do a I'm Feeling Lucky Google search."
  (interactive
   (list
    (emacsvox-websearch--read-google "Google Lucky Search: ")))
  (emacsvox-websearch-google query '(16)))

(defun emacsvox-websearch-google-search-in-date-range ()
  "Use this from inside the calendar to do Google date-range searches."
  (interactive)
  
  (let ((from (string-to-number (calendar-astro-date-string (calendar-cursor-to-date t))))
        (to (string-to-number (calendar-astro-date-string
                               (or (car calendar-mark-ring) (user-error "No mark set")))))
        (query (emacsvox-websearch-read "Google for: ")))
    (emacsvox-websearch-google
     (concat
      (g--encode-parts query #'url-hexify-string)
      (format "+daterange:%s-%s"
              (min from to)
              (max from to))))))

(when (featurep 'calendar)
  (cl-declaim (special calendar-mode-map))
  (unless (lookup-key calendar-mode-map "gg")
    (define-key calendar-mode-map "gg"
                'emacsvox-websearch-google-search-in-date-range)))

;;;  Google News

(defun emacsvox-websearch-google-news ()
  "Invoke Google News url template."
  (interactive)
  (let ((name "Google News Search"))
    (emacsvox-url-template-open (emacsvox-url-template-get name))))

;;;   Ask Jeeves

(defun emacsvox-websearch-ask-jeeves (query)
  "Ask Jeeves for the answer."
  (interactive (list (emacsvox-websearch-read "Ask Jeeves for: ")))
  (emacsvox-websearch--find-query
   "http://www.ask.com/web?qsrc=0&o=0&ASKDSBHO=0&q=" query))

;;;  wikipedia

(defun emacsvox-websearch-wikipedia-search (query)
  "Search Wikipedia using Google.
Use URL Template `wikipedia at point' to advantage in the results buffer."
  (interactive
   (list (emacsvox-websearch-read "Search Wikipedia: ")))
  (emacsvox-websearch-google
   (g--encode-parts (concat "site:wikipedia.org " query) #'url-hexify-string)))

;;;  YouTube Search:

(defun emacsvox-websearch-youtube-search (query)
  "YouTube search."
  (interactive (list (gweb--read-youtube-query)))
  (emacsvox-websearch-google
   (g--encode-parts (concat "site:youtube.com " query) #'url-hexify-string)))

;;;  Shopping at Amazon

(defun emacsvox-websearch-amazon-search ()
  "Amazon search."
  (interactive)
  (browse-url "http://www.amazon.com/access"))

(provide 'emacsvox-websearch)

;;; emacsvox-websearch.el ends here
