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
(defvar emacsvox-eww--automatic-name)
(defvar emacsvox-librivox-local-cache)

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'dom)
(require 'dom-addons)
(require 'g-utils)
(require 'xml)
(declare-function emacsvox--plain-yank-choice "emacsvox-input-protection")
(declare-function eww-update-header-line-format "eww")
(declare-function emacsvox-speak--destination "emacsvox-speak-status")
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

(defun emacsvox-librivox--mark-title (title)
  "Keep TITLE's explicit speech properties on the rendered search heading."
  (when (and (equal title (plist-get eww-data :title))
             (or (emacsvox-aural--marked-string-p title)
                 (text-property-not-all 0 (length title) 'personality nil title)))
    (setq eww-data (plist-put eww-data :title title))
    (eww-update-header-line-format)
    (when (equal title (plist-get eww-data :emacsvox-buffer-title))
      (setq eww-data (plist-put eww-data :emacsvox-buffer-title title))
      (when (and (equal (buffer-name) emacsvox-eww--automatic-name)
                 (string-prefix-p title (buffer-name)))
        ;; Without UNIQUE, renaming to the same text leaves the old
        ;; unmarked string in place, even if the header was shortened.
        (setq emacsvox-eww--automatic-name
              (rename-buffer (concat title (substring (buffer-name) (length title)))
                             'unique))))
    ;; SHR can break the heading over several lines.  Match the characters
    ;; in order before carrying a property into the generated page.
    (save-excursion
      (goto-char (point-min))
      (with-silent-modifications
        (catch 'mismatch
          (dotimes (i (length title))
            (unless (eq (aref title i) ?\s)
              (skip-chars-forward " \t\n")
              (unless (eq (char-after) (aref title i)) (throw 'mismatch nil))
              (when-let* ((props (text-properties-at i title)))
                (add-text-properties (point) (1+ (point)) props))
              (forward-char))))))))

(defun emacsvox-librivox--read-page (title)
  "Set up playback and read results with their original TITLE."
  (emacsvox-librivox--mark-title title)
  (setq eww-data (plist-put eww-data :emacsvox-librivox t))
  (emacsvox-librivox--restore-page)
  (let ((emacsvox-eww-post-hook nil))
    (emacsvox-eww-autospeak)
    (emacsvox-eww-run-post-process-hook)))

(defun emacsvox-librivox--render (title books offset)
  "Open BOOKS under TITLE, numbering the first result after OFFSET."
  (require 'emacsvox-eww)
  (with-temp-buffer
    (let ((escaped (xml-escape-string title)))
      (insert "<title>" escaped "</title>\n<h1>" escaped "</h1>\n"))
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
       (lambda () (emacsvox-librivox--read-page title)) nil 'transient))))

(defvar emacsvox-librivox--search-label nil
  "Original field and value before URL encoding strips their speech marks.")

(defun emacsvox-librivox--search-field (field value offset)
  "Find books matching VALUE in FIELD, starting after OFFSET results."
  (let ((emacsvox-librivox--search-label (concat field "=" value)))
    (emacsvox-librivox-search (concat field "=" (url-hexify-string value)) offset)))

(defun emacsvox-librivox-search (pattern &optional  offset)
  "Search for books.
Argument `pattern' is of the form:
`author=pattern' Search by author.
`title=pattern' Search by title.
^all Browse books.
Optional arg `offset' (default 0) is used for getting more results."
  
  (require 'emacsvox-input-protection)
  (unless emacsvox-curl (user-error "Curl is unavailable"))
  (let* ((offset (or offset 0))
         (query (or emacsvox-librivox--search-label (url-unhex-string pattern)))
         (title (format "Search: %s Offset: %s"
                        (replace-regexp-in-string
                         "[ \t\r\n]+" " " (emacsvox--plain-yank-choice query))
                        offset))
         (url (emacsvox-librivox-audiobooks-uri pattern offset))
         (result (g-json-get-result
                  (format "%s %s %s" (shell-quote-argument emacsvox-curl)
                          g-curl-options (shell-quote-argument url))))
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

(defun emacsvox-librivox--read-search (prompt &optional choices)
  "Read a search term with PROMPT, preserving its speech marks.
Use CHOICES for completion when available.  A prefix requests an offset."
  (list (let ((minibuffer-allow-text-properties t))
          (if choices
              (let ((completion-ignore-case t))
                (completing-read prompt choices))
            (read-string prompt)))
        (when current-prefix-arg (read-number "Offset: "))))

(defun emacsvox-librivox-search-by-genre (genre &optional offset)
  "Search by genre.
Optional prefix arg `offset' prompts for offset."
  (interactive (emacsvox-librivox--read-search "Genre: " emacsvox-librivox-genre-list))
  (emacsvox-librivox--search-field "genre" genre offset))

(defun emacsvox-librivox-search-by-author (author &optional offset)
  "Search by author. Both exact and partial matches for
`author'. Optional interactive prefix arg `offset' prompts for offset
--- use this for retrieving next set of results."
  (interactive (emacsvox-librivox--read-search "Author: "))
  (emacsvox-librivox--search-field "author" author offset))

(defun emacsvox-librivox-search-by-title (title &optional offset)
  "Search by title. Both exact and partial matches for `title'. Optional
prefix arg `offset' prompts for offset --- use this for retrieving
more results."
  (interactive (emacsvox-librivox--read-search "Title: "))
  (emacsvox-librivox--search-field "title" title offset))

;;;  Top-Level Dispatch:

;;;###autoload
(defun emacsvox-librivox (search-type)
  "Launch a Librivox Search."
  (interactive
   (list
    (read-char "a: Author, t: Title,  p:Play, g:Genre, d: Browse Local")))
  (cl-ecase search-type
    (?d (let ((shelf (dired emacsvox-librivox-local-cache)))
          (when (and (called-interactively-p 'any)
                     (eq shelf (window-buffer)))
            (let ((emacsvox-aural-submission-module 'librivox))
              (emacsvox-speak--destination 'open-object)))
          shelf))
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
  (cl-assert (file-exists-p rss) nil "RSS file not found.")
  (with-temp-buffer
    (insert-file-contents rss)
    (let* ((feed (libxml-parse-xml-region (point-min) (point-max)))
           (node (car (dom-by-tag feed 'title)))
           (title (if node (string-trim (emacsvox-dom-inner-text node)) ""))
           (name (if (string-empty-p title) "Untitled"
                   (replace-regexp-in-string "[[:space:]/\\\\]+" "-" title))))
      ;; A book title is a single name, even when it starts with a tilde.
      (expand-file-name (concat "./" name ".m3u") emacsvox-librivox-local-cache))))

;;;  Play Librivox Streams:

(defun emacsvox-librivox--make-playlist (rss)
  "Convert RSS in private and replace the saved playlist after success."
  (let* ((playlist (emacsvox-librivox-get-m3u-name rss))
         ;; Refresh a linked cache entry without replacing the link itself.
         (target (file-truename playlist))
         (stage (make-nearby-temp-file
                 (expand-file-name ".librivox-" (file-name-directory target)))))
    (unwind-protect
        (progn
          (unless (and emacsvox-xslt
                       (equal 0 (call-process
                                 emacsvox-xslt nil (list (list :file stage) nil) nil
                                 "--nonet" "--novalid" (emacsvox-xslt-get "rss2m3u.xsl") rss)))
            (user-error "Could not convert the LibriVox feed"))
          (with-temp-buffer
            (insert-file-contents stage)
            (unless (re-search-forward "[^[:space:]]" nil t)
              (user-error "No playable tracks")))
          (when-let* ((buffer (find-buffer-visiting target))
                      ((buffer-modified-p buffer)))
            (user-error "Playlist has unsaved edits"))
          (when (and (file-exists-p target) (not (file-regular-p target)))
            (user-error "Playlist is not a regular file"))
          (rename-file stage target t)
          (setq stage nil)
          playlist)
      (when stage (delete-file stage)))))

(defun emacsvox-librivox-play (rss-url)
  "Play book stream"
  (interactive
   (list
    (ems--read-url)))
  (let ((file (make-temp-file "librivox" nil ".rss")))
    (unwind-protect
        (progn
          (unless (and emacsvox-curl
                       (equal 0 (apply #'call-process emacsvox-curl nil
                                       (list (list :file file) nil) nil
                                       (append (split-string-shell-command g-curl-options)
                                               (list "--fail" "--" rss-url))))
                       (> (file-attribute-size (file-attributes file)) 0))
            (user-error "Could not download the LibriVox feed"))
          (emacsvox-m-player (emacsvox-librivox--make-playlist file) 'playlist))
      (delete-file file))))

(provide 'emacsvox-librivox)

;;; emacsvox-librivox.el ends here
