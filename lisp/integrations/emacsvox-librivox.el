;;; emacsvox-librivox.el --- LIBRIVOX API client  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop librivox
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
;; LIBRIVOX == @url{http://www.librivox.org} --- Free Audio Books.
;; API Info: @url{https://librivox.org/api/info}
;; It provides a simple Web  API
;; This module implements an Emacsvox Librivox client.
;; 
;; @subsection Usage
;; 
;; main entry point is command @code{emacsvox-librivox} bound to @kbd{C-; l}.
;; This prompts with the following choices:
;; @itemize
;; @item @kbd{a} Author --- Search  by Author.
;; @item @kbd{t} Title --- Search  by Title.
;; @item @kbd{g} Genre --- Search  by Genre --- with minibuffer completion.
;; @item @kbd{p} Play --- Play a  book.
;; @item @kbd{d} Directory --- Browse local cache.
;; @end itemize
;; 
;; Search results are displayed in a Web page that provides controls
;; for accessing the book.

;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-curl)
(defvar emacsvox-xslt)
(defvar g-curl-options)
(defvar eww-data)
(defvar emacsvox-eww-post-hook)
(defvar emacsvox-we-xsl-p)
(defvar emacsvox-we-url-executor)

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'dom)
(require 'dom-addons)
(require 'g-utils)
(declare-function emacsvox-xslt-get "emacsvox-xslt" (style))
(declare-function emacsvox-eww--browse-with-reader "emacsvox-eww")
(declare-function emacsvox-eww-run-post-process-hook "emacsvox-eww")

;;;  Variables:

(defvar emacsvox-librivox-buffer-name
  "Librivox Interaction*"
  "Name of Librivox interaction buffer.")

;;;  API:

(defvar emacsvox-librivox-api-base
  "https://librivox.org/api/feed/"
  "Base REST end-point for Librivox API  access.")

;; audiobooks:
;; Params from API Documentation:

;; * id - fetches a single record
;; * since - takes a UNIX timestamp
;; returns all projects cataloged since that time
;; * author - all records by that author last name
;; * title - all matching titles
;; * genre - all projects of the matching genre
;; * extended - =1 will return the full set of data about the project
;; * limit (default is 50)
;;   * offset
(defvar emacsvox-librivox-results-limit 100
  "Number of results to retrieve at a time.")

(defun emacsvox-librivox-audiobooks-uri (pattern  offset)
  "Search URI for audiobooks."
  
  (concat
   emacsvox-librivox-api-base
   (format "audiobooks?offset=%s&limit=%s&format=json&"
           offset emacsvox-librivox-results-limit)
   pattern))

;; Audio Tracks API:
;;; Params:
;; * id - of track itself
;; * project_id - all tracks for project

(defun emacsvox-librivox-audiotracks-base (pattern)
  "Base URI for audiotracks."
  
  (concat emacsvox-librivox-api-base "audiotracks?format=json&" pattern))

;; Simple Authors API:
;;; Params:
;; * id - of author
;; * last_name - exact match

(defun emacsvox-librivox-authors-base ()
  "Base URI for authors."
  
  (concat emacsvox-librivox-api-base "authors"))

;;;  Search Commands:

(defun emacsvox-librivox-display-author (author)
  "Display single author."
  (insert
   (format "%s, " (g-json-get 'last_name author))
   (format "%s " (g-json-get 'first_name author))
   (format "(%s -- %s \n" (g-json-get 'dob author) (g-json-get 'dod author))
   "<br/>"))

(defun emacsvox-librivox-display-authors (authors)
  "Display authors."
  (insert "\n\n<p>\n")
  (cond
   ((= (length authors)1)
    (emacsvox-librivox-display-author (aref authors 0)))
   (t
    (cl-loop
     for a across authors
     do
     (emacsvox-librivox-display-author a))))
  (insert "</p>\n\n"))

(defun emacsvox-librivox-display-book (book position)
  "Render book results."
  (let ((title (g-json-get 'title book))
        (rss (g-json-get 'url_rss book))
        (zip (g-json-get 'url_zip_file book))
        (text (g-json-get 'url_text_source book))
        (time (g-json-get 'totaltime book))
        (desc (g-json-get 'description book)))
    (insert  (format "<h2>%s. %s</h2>\n\n" position title))
    (insert "<table><tr>\n")
    (when rss (insert (format "<td><a   href='%s'>Listen </a></td>\n" rss)))
    (when zip (insert (format "<td><a href='%s'>Download</a></td>\n" zip)))
    (when text (insert (format "<td><a href='%s'>Full Text</a></td>\n" text)))
    (when time (insert (format "<td>Time: %s</td>\n" time)))
    (insert "</tr></table>\n\n")
    (emacsvox-librivox-display-authors (g-json-get 'authors book))
    (when desc (insert "<p>" desc "</p>\n\n"))))

(defvar-local emacsvox-librivox--results-page nil
  "Non-nil while LibriVox handles links on this EWW page.")

(defun emacsvox-librivox--restore-page (&rest _)
  "Keep the player with its search results through EWW history."
  (let ((results (plist-get eww-data :emacsvox-librivox)))
    (cond
     (results (setq-local emacsvox-we-url-executor #'emacsvox-librivox-play))
     ((and emacsvox-librivox--results-page
           (eq emacsvox-we-url-executor #'emacsvox-librivox-play))
      (setq emacsvox-we-url-executor nil)))
    (setq emacsvox-librivox--results-page results)))

(add-hook 'eww-after-render-hook #'emacsvox-librivox--restore-page -20)
(advice-add 'eww-restore-history :after #'emacsvox-librivox--restore-page)

(defun emacsvox-librivox--read-page ()
  "Install playback and read the first window of the requested results."
  (setq eww-data (plist-put eww-data :emacsvox-librivox t))
  (emacsvox-librivox--restore-page)
  (let ((emacsvox-eww-post-hook nil))
    (emacsvox-eww-autospeak)
    (emacsvox-eww-run-post-process-hook)))

(defun emacsvox-librivox--render (title books offset)
  "Open BOOKS under TITLE, numbering the first result after OFFSET."
  (require 'emacsvox-eww)
  (with-temp-buffer
    (insert "<title>" title "</title>\n")
    (insert "<h1>" title "</h1>\n")
    (insert
     "<p> Press <code>e e </code> on a <em>listen</em> link to play the
book.</p>")
    ;;; convert to list to avoid strange binding  error  when using a vector
    (setq books (append books nil))
    (cl-loop
     for b in  books
     and i from (1+ offset)
     do
     (emacsvox-librivox-display-book b i))
    (when (= emacsvox-librivox-results-limit (length books))
      (insert
       (format
        "Re-execute this command with an interactive prefix argument and
specify offset %s to get more results."
        (+ offset emacsvox-librivox-results-limit))))
    (let ((emacsvox-we-xsl-p nil))
      (emacsvox-eww--browse-with-reader
       #'emacsvox-librivox--read-page nil 'transient))))

(defun emacsvox-librivox-search (pattern &optional  offset)
  "Search for books.
Argument `pattern' is of the form:
`author=pattern' Search by author.
`title=pattern' Search by title.
^all Browse books.
Optional arg `offset' (default 0) is used for getting more results."
  
  (or offset (setq offset 0))
  (let* ((title
          (format
           "Search: %s Offset: %s"
           (url-unhex-string pattern) offset))
         (url (emacsvox-librivox-audiobooks-uri pattern offset))
         (result (g-json-get-result
                  (format
                   "%s  %s '%s'"
                   emacsvox-curl g-curl-options url)))
         (books (g-json-get 'books result)))
    (if (seq-empty-p books)
        (progn (message "No results.") nil)
      (emacsvox-icon 'task-done)
      (emacsvox-librivox--render title books offset))))

(defvar emacsvox-librivox-genre-list
  '(
    "Non-fiction" "Action & Adventure" "Action & Adventure Fiction"
    "Ancient" "Animals" "Animals & Nature"
    "Anthologies" "Antiquity" "Art, Design & Architecture"
    "Arts" "Astronomy, Physics & Mechanics" "Ballads"
    "Bibles" "Biography & Autobiography" "Business & Economics"
    "Chemistry" "Children's Fiction" "Children's Non-fiction"
    "Christian Fiction" "Christianity - Biographies"
    "Christianity - Commentary"
    "Christianity - Other" "Classics (Antiquity)" "Comedy"
    "Contemporary" "Cooking" "Crafts & Hobbies"
    "Crime & Mystery Fiction" "Culture & Heritage" "Detective Fiction"
    "Douay-Rheims Version" "Drama" "Dramatic Readings"
    "Early Modern" "Earth Sciences" "Education"
    "Elegies & Odes" "Epics" "Epistolary Fiction"
    "Erotica" "Essays" "Essays & Short Works"
    "Exploration" "Family" "Family & Relationships"
    "Family Life" "Fantastic Fiction" "Fantasy Fiction"
    "Fictional Biographies & Memoirs" "Free Verse" "Games"
    "Gardening" "General" "General Fiction"
    "Gothic Fiction" "Health & Fitness" "Historical"
    "Historical Fiction" "History " "Horror & Supernatural Fiction"
    "House & Home" "Humor" "Humorous Fiction"
    "King James Version" "Language learning" "Law"
    "Letters" "Life Sciences" "Literary Collections"
    "Literary Criticism" "Literary Fiction" "Lyric"
    "Mathematics" "Medical" "Medieval"
    "Memoirs" "Middle Ages/Middle History" "Modern"
    "Modern (19th C)" "Modern (20th C)"
    "Multi-version (Weekly and Fortnightly poetry)"
    "Music" "Myths, Legends & Fairy Tales" "Narratives"
    "Nature" "Nature & Animal Fiction" "Nautical & Marine Fiction"
    "Other religions" "Performing Arts" "Philosophy"
    "Plays" "Poetry" "Political Science"
    "Psychology" "Published 1800 -1900" "Published 1900 onward"
    "Published before 1800" "Reference" "Religion"
    "Religious Fiction" "Romance" "Sagas"
    "Satire" "School" "Science"
    "Science Fiction" "Self-Help" "Short Stories"
    "Short non-fiction" "Short works" "Single Author Collections"
    "Single author" "Social Science" "Sonnets"
    "Sports & Recreation" "Sports Fiction"
    "Suspense, Espionage, Political & Thrillers"
    "Technology & Engineering" "Tragedy" "Travel & Geography"
    "Travel Fiction" "True Crime" "War & Military"
    "War & Military Fiction" "Westerns" "Weymouth New Testament"
    "Writing & Linguistics" "Young's Literal Translation"
    )
  "List of genres.")

(defun emacsvox-librivox-search-by-genre (genre &optional offset)
  "Search by genre.
Optional prefix arg `offset' prompts for offset."
  (interactive
   (list
    (let ((completion-ignore-case t))
      (completing-read "Genre: " emacsvox-librivox-genre-list))
    current-prefix-arg))
  
  (when offset (setq offset (read-number "Offset: ")))
  (emacsvox-librivox-search
   (format "genre=%s"
           (url-encode-url genre))
   offset))

(defun emacsvox-librivox-search-by-author (author &optional offset)
  "Search by author. Both exact and partial matches for
`author'. Optional interactive prefix arg `offset' prompts for offset
--- use this for retrieving next set of results."
  (interactive "sAuthor: \nP")
  (when offset
    (setq offset (read-number "Offset: ")))
  (emacsvox-librivox-search
   (format "author=%s"
           (url-hexify-string author))
   offset))

(defun emacsvox-librivox-search-by-title (title &optional offset)
  "Search by title. Both exact and partial matches for `title'. Optional
prefix arg `offset' prompts for offset --- use this for retrieving
more results."
  (interactive "sTitle: \nP")
  (emacsvox-librivox-search
   (format "title=%s"
           (url-hexify-string title))
   offset))

;;;  Top-Level Dispatch:

;;;###autoload
(defun emacsvox-librivox (search-type)
  "Launch a Librivox Search."
  (interactive
   (list
    (read-char "a: Author, t: Title,  p:Play, g:Genre, d: Browse Local")))
  (cl-ecase search-type
    (?d (dired (expand-file-name "librivox" emacsvox-user-directory)))
    (?a (call-interactively 'emacsvox-librivox-search-by-author))
    (?p (call-interactively 'emacsvox-librivox-play))
    (?t (call-interactively 'emacsvox-librivox-search-by-title))
    (?g (call-interactively 'emacsvox-librivox-search-by-genre))))

;;;  Cache Playlists:
(defcustom emacsvox-librivox-local-cache
  (expand-file-name "librivox" emacsvox-user-directory)
  "Location where we cache LIBRIVOX playlists."
  :type 'directory
  :group 'emacsvox-librivox)

(defun emacsvox-librivox-ensure-cache ()
  "Create LIBRIVOX cache directory if needed."
  
  (unless (file-exists-p emacsvox-librivox-local-cache)
    (make-directory  emacsvox-librivox-local-cache 'parents)))

(defun emacsvox-librivox-get-m3u-name (rss)
  "Parse RSS from temporary location to create a real file name."
  (emacsvox-librivox-ensure-cache)
  (cl-assert  (file-exists-p rss) nil "RSS file not found.")
  (with-current-buffer (find-file rss)
    (let* ((title
            (dom-by-tag
             (libxml-parse-xml-region (point-min) (point-max))
             'title)))
      (when title
        (setq title (emacsvox-dom-inner-text (cl-first title)))
        (setq title (replace-regexp-in-string " +" "-" title)))
      (kill-buffer)
      (expand-file-name
       (format "%s.m3u" (or title "Untitled"))
       emacsvox-librivox-local-cache))))

;;;  Play Librivox Streams:

(defun emacsvox-librivox-play (rss-url)
  "Play book stream"
  (interactive
   (list
    (ems--read-url)))
  (let ((file  (make-temp-file "librivox" nil ".rss"))
        (m3u-file nil))
    (shell-command
     (format "%s %s %s > %s"
             emacsvox-curl g-curl-options rss-url file))
    (setq m3u-file (emacsvox-librivox-get-m3u-name file))
    (shell-command
     (format "%s %s %s > \"%s\""
             emacsvox-xslt (emacsvox-xslt-get "rss2m3u.xsl")
             file m3u-file))
    (emacsvox-m-player m3u-file 'playlist)))

(provide 'emacsvox-librivox)

;;; emacsvox-librivox.el ends here
