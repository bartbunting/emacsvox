;;; emacsvox-bookshare.el --- BOOKSHARE client  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop bookshare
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
;; BOOKSHARE == http://www.bookshare.org
;; provides book access to print-disabled users.
;; It provides a simple Web  API http://developer.bookshare.org
;; This module implements an Emacsvox Bookshare client.
;; @subsection  requirements
;; @itemize
;; @item You need to get your own API key
;; @item You need Emacs built with libxml2 support
;; @end itemize
;; 
;; @subsection Usage
;; The main entry point is command
;; @code{emacsvox-bookshare} bound to @kbd{C-e C-b}.
;; This creates a special @strong{Bookshare Interaction} buffer that is
;; placed in @strong{emacsvox-bookshare-mode}.
;; Se the help for that mode on detailed usage instructions and key-bindings.
;; 
;; @subsection Sample Interaction
;; 
;; Assuming you have correctly setup your API key:
;; @itemize
;; @item Customize group @code{emacsvox-bookshare} by pressing @kbd{C-h G}.
;; @item  Press @kbd{C-e C-b} to open or switch to the Bookshare buffer.
;; @item Perform a search @kbd{a} or @kbd{t} for author or title search.
;; @item You will be prompted for your Bookshare password if this is
;; the first time.
;; @item The password will be saved to your configured
;; @code{auth-source} --- usually @code{~/.authinfo.gpg}.
;; You can also use @code{password-store[.]}
;; @item The results of the search appear in the Bookshare buffer.
;; Audio formatting and auditory icons convey 
;; if  a result is already available locally.
;; @item If not available locally, press @kbd{D} to download the content.
;; @item Press @kbd{U} to unpack the downloaded content.
;; @item Press @kbd{e} to  display the entire book.
;; @item Press @kbd{c} to display the table of contents.
;; @item Now, use all of EWW  @xref{emacsvox-eww} extensions  and profit!
;; @end itemize
;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-bookshare-browser-function)
(defvar emacsvox-bookshare-directory)
(defvar emacsvox-bookshare-html-to-text-command)
(defvar emacsvox-bookshare-last-action-uri)
(defvar emacsvox-bookshare-md5-cached-token)
(defvar emacsvox-bookshare-this-book)
(defvar emacsvox-bookshare-toc-xslt)
(defvar emacsvox-bookshare-user-id)
(defvar emacsvox-bookshare-xslt)
(defvar emacsvox-speak-directory-settings)
(defvar emacsvox-we-url-executor)
(defvar emacsvox-we-xsl-filter)
(defvar emacsvox-eww-post-hook)
(defvar emacsvox-xslt)
(defvar emacsvox-xslt-directory)
(defvar eww-data)

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'text-property-search)
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(require 'emacsvox-xslt)
(eval-when-compile (require 'derived)
                   (require 'g-utils))
(require 'dom)
(require 'dom-addons)
(require 'xml)
(declare-function auth-source-search "auth-source" (&rest rest))
(declare-function dired-get-filename "dired" (&optional localp
                                                        no-error))
(unless emacsvox-curl (warn "This module will not work without Curl."))
;;;  Customizations

(defgroup emacsvox-bookshare nil
  "Bookshare Access on the Complete Audio Desktop."
  :group 'emacsvox)

(defcustom emacsvox-bookshare-api-key nil
  "Web API  key for this application.
See http://developer.bookshare.org/docs for details on how to get
  an API key. "
  :type
  '(choice :tag "Key"
           (const :tag "Unspecified" nil)
           (string :tag "API Key"))
  :group 'emacsvox-bookshare)
(put 'emacsvox-bookshare-api-key 'emacsvox-sensitive t)

(defvar emacsvox-bookshare-user-id nil
  "Bookshare user Id.")

(defcustom emacsvox-bookshare-directory
  (eval-when-compile (expand-file-name "~/books/book-share"))
  "Customize this to the root of where books are organized."
  :type 'directory
  :group 'emacsvox-bookshare)

(defvar emacsvox-bookshare-downloads-directory
  (expand-file-name "downloads/" emacsvox-bookshare-directory)
  "Directory where archives are saved on download.")

(defvar emacsvox-bookshare-browser-function
  'eww-browse-url
  "Function to display Bookshare Book content in a WWW browser.
This is used by the various Bookshare view commands to display
  content from Bookshare books.")

;;;  Variables:

(defvar emacsvox-bookshare-api-base
  "https://api.bookshare.org"
  "Base end-point for Bookshare API  access.")

;;;  Helpers:

(defun emacsvox-bookshare-dom-clean-text (dom tag)
  "Extract text from specified tag, and clean up entity references."
  (xml-substitute-special
   (xml-substitute-numeric-entities
    (emacsvox-dom-inner-text (dom-by-tag dom tag)))))

(defsubst emacsvox-bookshare-assert ()
  "Error out if not in Bookshare mode."
  (unless (eq major-mode 'emacsvox-bookshare-mode)
    (error "Not in Bookshare Interaction.")))

(defvar emacsvox-bookshare-md5-cached-token nil
  "Cache MD5 token for future use.")

(defun emacsvox-bookshare-user-password ()
  "User password.
Get user and secret from auth-sources, and memoize the user and
the MD5-encoded secret."
  (unless emacsvox-bookshare-md5-cached-token
    (let ((auth-info (emacsvox-bookshare-get-auth-info)))
      (setq emacsvox-bookshare-user-id (car auth-info))
      (setq emacsvox-bookshare-md5-cached-token (md5 (cdr auth-info)))))
  (format "-H 'X-password: %s'" emacsvox-bookshare-md5-cached-token))

(defun emacsvox-bookshare-get-auth-info()
  "Get the email and password for BookShare if it already exists
in `auth-sources'. If not present, ask for email and password,
and create an entry in the `auth-sources'.

Returns a cons cell where the car is email, and the cdr is password."
  (let* ((auth-source-creation-prompts
          '((user . "Your BookShare.org e-mail: ")
            (secret . "Your BookShare.org password: ")))
         (found
          (nth 0
               (auth-source-search
                :max 1
                :host "api.bookshare.org"
                :port 'https
                :create t
                :require '(:user :secret)))))
    (when found
      (let ((user (plist-get found :user))
            (secret (plist-get found :secret))
            (save-function (plist-get found :save-function)))
        (while (functionp secret) (setq secret (funcall secret)))
        (when (functionp save-function) (funcall save-function))
        (cons user secret)))))

(defun emacsvox-bookshare-rest-endpoint (operation operand &optional noauth)
  "Return  URL  end point for specified operation.
Optional argument `noauth' says no user auth needed."
  (cl-assert emacsvox-bookshare-api-key nil "API key not set.")
  (unless (or  noauth  emacsvox-bookshare-user-id)
    ;;  initialize user-id
    (emacsvox-bookshare-user-password))
  (url-encode-url
   (format "%s/%s/%s/%s?api_key=%s"
           emacsvox-bookshare-api-base operation operand
           (if noauth "" (format "for/%s" emacsvox-bookshare-user-id))
           emacsvox-bookshare-api-key)))

(defun emacsvox-bookshare-page-rest-endpoint ()
  "Generate REST endpoint for the next page of results."
  
  (unless emacsvox-bookshare-last-action-uri
    (error "No query to  page!"))
  (let ((root
         (cl-first (split-string emacsvox-bookshare-last-action-uri "/for")))
        (page nil))
    (setq page (string-match "/page/" root))
    (cond
     (page
      (setq page (split-string root "/page/"));Already paged once
      (format "%s/page/%s/for/%s?api_key=%s"
              (cl-first page)
              (1+ (read (cl-second page)))
              emacsvox-bookshare-user-id
              emacsvox-bookshare-api-key))
     (t
      (format "%s/page/2/for/%s?api_key=%s"
              root
              emacsvox-bookshare-user-id
              emacsvox-bookshare-api-key)))))

(defun emacsvox-bookshare--result-uri (url)
  "Return the part of URL before the account path or API key."
  (substring url 0 (string-match "[?#]\\|/for/" url)))

(defun emacsvox-bookshare-destruct-rest-url (url)
  "Return the operation and search terms for display."
  (nthcdr 2 (split-string
             (substring (emacsvox-bookshare--result-uri url)
                        (length emacsvox-bookshare-api-base))
             "/" 'no-null)))

(defun emacsvox-bookshare-download-url (id fmt)
  "Return  URL  end point for content download.
Argument id specifies content. Argument fmt = 0 for Braille, 1
   for Daisy, 3 for epub-3,6 for audio."
  (format "%s/%s/%s?api_key=%s"
          emacsvox-bookshare-api-base
          (format "download/content/%s/version/%s" id fmt)
          (format "for/%s" emacsvox-bookshare-user-id)
          emacsvox-bookshare-api-key))

(defun emacsvox-bookshare-get-result (command)
  "Run command and return its output."
  
  (g-using-scratch
   (call-process shell-file-name nil t
                 nil shell-command-switch
                 command)
   (goto-char (point-min))
   (message "Size: %d" (buffer-size))
   (libxml-parse-xml-region (point-min) (point-max))))

(defvar emacsvox-bookshare-last-action-uri nil
  "Cache last API call URI.")
(defvar emacsvox-bookshare-curl-options
  " --insecure --location "
  "Common Curl options for Bookshare. Includes --insecure as per
Bookshare docs.")

(defun emacsvox-bookshare-api-call (operation operand &optional no-auth)
  "Make a Bookshare API  call and get the result.
Optional argument `no-auth' says we dont need a user auth."
  
  (setq emacsvox-bookshare-last-action-uri
        (emacsvox-bookshare-rest-endpoint operation operand no-auth))
  (emacsvox-bookshare-get-result
   (format
    "%s %s %s  %s 2>/dev/null"
    emacsvox-curl emacsvox-bookshare-curl-options
    (if no-auth "" (emacsvox-bookshare-user-password))
    emacsvox-bookshare-last-action-uri)))

(defun emacsvox-bookshare-get-more-results ()
  "Get next page of results for last query."
  (interactive)
  
  (setq emacsvox-bookshare-last-action-uri
        (emacsvox-bookshare-page-rest-endpoint))
  (emacsvox-bookshare-get-result
   (format "%s %s %s  %s 2>/dev/null"
           emacsvox-curl emacsvox-bookshare-curl-options
           (emacsvox-bookshare-user-password)
           emacsvox-bookshare-last-action-uri)))

(defun emacsvox-bookshare-generate-target (author title &optional fmt)
  "Generate a suitable filename target."
  
  (expand-file-name
   (replace-regexp-in-string
    "[ _&'\":();]+" "-"
    (format "%s-%s%s.zip"
            author title
            (if  fmt
                (format "-%s" fmt) "")))
   emacsvox-bookshare-downloads-directory))

(defun emacsvox-bookshare-generate-directory (author title)
  "Generate name of unpack directory."
  
  (expand-file-name
   (replace-regexp-in-string
    "[ _&'\":();]+" "-"
    (format "%s/%s" author title))
   emacsvox-bookshare-directory))

(defun emacsvox-bookshare-destruct-target (target)
  "Destruct  a  filename target into components."
  (split-string
   (substring target  0 -4)
   "-" 'no-null))

;;;  Book Actions:

(defvar emacsvox-bookshare-categories nil
  "Cached list of categories.")

(defun emacsvox-bookshare-categories ()
  "Return memoized list of categories."
  
  (or
   emacsvox-bookshare-categories
   (setq
    emacsvox-bookshare-categories
    ;; Cancelling the category prompt must leave the last search pageable.
    (let* ((emacsvox-bookshare-last-action-uri nil)
           (result
            (dom-by-tag
             (emacsvox-bookshare-api-call
              "reference/category/list" "" 'no-auth)
             'result)))
      (cl-loop
       for r in result collect
       (url-encode-url (emacsvox-dom-inner-text (dom-by-tag r 'name))))))))

;;  Following actions return book metadata:

(defun emacsvox-bookshare-isbn-search (query)
  "Perform a Bookshare isbn search."
  (interactive "sISBN: ")
  (emacsvox-bookshare-api-call "book/isbn" query))

(defun emacsvox-bookshare-id-search (query)
  "Perform a Bookshare id search."
  (interactive "sId: ")
  (emacsvox-bookshare-api-call "book/id" query))

;; preference  getter/setter:

(defun emacsvox-bookshare-list-preferences ()
  "Return preference list."
  (interactive)
  (emacsvox-bookshare-api-call
   "user" "preferences/list"))

(defun emacsvox-bookshare-set-preference (preference-id value)
  "Set preference preference-id to value."
  (interactive "sPreference Id:\nsValue: ")
  (emacsvox-bookshare-api-call
   "user"
   (format "preference/%s/set/%s"
           preference-id value)))

;; Following Actions return book-list structures within a bookshare envelope.

(defun emacsvox-bookshare-author-search (query &optional category)
  "Perform a Bookshare author search.
Interactive prefix arg filters search by category."
  (interactive
   (list
    (url-hexify-string
     (read-from-minibuffer "author: "))
    current-prefix-arg))
  (cond
   ((null category)                     ; plain search
    (emacsvox-bookshare-api-call "book/searchFTS/author" query))
   (t                                   ; filter using category:
    (let* ((completion-ignore-case  t)
           (filter
            (completing-read "Category: "
                             (emacsvox-bookshare-categories))))
      (emacsvox-bookshare-api-call
       "book/searchFTS/author"
       (format "%s/category/%s"
               query filter))))))

(defun emacsvox-bookshare-title-search (query &optional category)
  "Perform a Bookshare title search.
Interactive prefix arg filters search by category."
  (interactive
   (list
    (url-hexify-string
     (read-from-minibuffer "Title: "))
    current-prefix-arg))
  (cond
   ((null category)                     ; plain search
    (emacsvox-bookshare-api-call "book/searchFTS/title" query))
   (t                                   ; filter using category:
    (let* ((completion-ignore-case t)
           (filter
            (completing-read "Category: "
                             (emacsvox-bookshare-categories))))
      (emacsvox-bookshare-api-call
       "book/searchFTS/title"
       (format "%s/category/%s"
               query filter))))))

(defun emacsvox-bookshare-title/author-search (query)
  "Perform a Bookshare title/author  search."
  (interactive "sTitle/Author: ")
  (emacsvox-bookshare-api-call "book/searchTA" query))

(defun emacsvox-bookshare-fulltext-search (query)
  "Perform a Bookshare fulltext search."
  (interactive "sFulltext Search: ")
  (emacsvox-bookshare-api-call "book/searchFTS" query))

(defun emacsvox-bookshare-since-search (query &optional category)
  "Perform a Bookshare date  search.
Optional interactive prefix arg filters by category."
  (interactive
   (list
    (read-from-minibuffer "Date:MmDdYyYy")
    current-prefix-arg))
  (cond
   ((null category)                     ; plain search
    (emacsvox-bookshare-api-call "book/search/since" query))
   (t                                   ; filter using category:
    (let* ((completion-ignore-case t)
           (filter
            (completing-read "Category: "
                             (emacsvox-bookshare-categories))))
      (emacsvox-bookshare-api-call
       "book/search/since"
       (format "%s/category/%s"
               query filter))))))

(defun emacsvox-bookshare-browse-latest()
  "Return latest books."
  (interactive)
  (emacsvox-bookshare-api-call "book/browse/latest" ""))

(defun emacsvox-bookshare-browse-popular(&optional category)
  "Browse popular books.
Optional interactive prefix arg prompts for a category to use as a filter."
  (interactive "P")
  (cond
   ((null category)                     ; plain search
    (emacsvox-bookshare-api-call "book/browse/popular" ""))
   (t                                   ; filter using category:
    (let* ((completion-ignore-case t)
           (filter
            (completing-read "Category: "
                             (emacsvox-bookshare-categories))))
      (emacsvox-bookshare-api-call
       "book/browse/popular"
       (format "category/%s" filter))))))

;;;  Periodical Actions:

;; Returns periodical list

(defun emacsvox-bookshare-periodical-list ()
  "Return list of periodicals."
  (interactive)
  (emacsvox-bookshare-api-call
   "periodical" "list"))

;;;  Downloading Content:

(defun emacsvox-bookshare-download-internal (url target)
  "Download a Bookshare archive from URL.  Return zero if saved to TARGET."
  (interactive)
  (let* ((directory (file-name-directory (expand-file-name target)))
         (options (split-string-shell-command
                   (concat emacsvox-bookshare-curl-options " "
                           (emacsvox-bookshare-user-password)))))
    (condition-case nil
        (let ((temp (make-temp-file (expand-file-name ".bookshare-" directory))))
          (unwind-protect
              (let ((status
                     (apply #'call-process emacsvox-curl nil nil nil
                            (append options
                                    (list "--fail" "--silent" "--output" temp url)))))
                (cond
                 ((not (equal 0 status)) (if (integerp status) status 1))
                 ;; A successful transfer can still be an empty or HTML reply.
                 ((not (with-temp-buffer
                         (insert-file-contents-literally temp nil 0 4)
                         (equal (buffer-string) "PK\003\004")))
                  1)
                 (t
                  (rename-file temp target)
                  (setq temp nil)
                  0)))
            (when (and temp (file-exists-p temp)) (delete-file temp))))
      (file-error 1))))

(defun emacsvox-bookshare-download-daisy(id target)
  "Download Daisy format of specified book to target location."
  (interactive)
  (emacsvox-bookshare-download-internal
   (emacsvox-bookshare-download-url id 1)
   target))

(defun emacsvox-bookshare-download-audio(id target)
  "Download audio format of specified book to target location."
  (interactive)
  (emacsvox-bookshare-download-internal
   (emacsvox-bookshare-download-url id 6)
   target))

(defun emacsvox-bookshare-download-epub-3(id target)
  "Download epub-3 format of specified book to target location."
  (interactive)
  (emacsvox-bookshare-download-internal
   (emacsvox-bookshare-download-url id 3)
   target))

(defun emacsvox-bookshare-download-brf (id target)
  "Download the Braille version of book ID to TARGET."
  (interactive)
  (emacsvox-bookshare-download-internal
   (emacsvox-bookshare-download-url id 0)
   target))

;;;  Actions Table:

(defvar emacsvox-bookshare-action-table (make-hash-table :test #'equal)
  "Table mapping Bookshare actions to  handlers.")

(defun emacsvox-bookshare-action-set (action handler)
  "Set up action handler."
  
  (setf (gethash action emacsvox-bookshare-action-table) handler))

(defun emacsvox-bookshare-action-get (action)
  "Retrieve action handler."
  
  (or (gethash action emacsvox-bookshare-action-table)
      (error "No handler defined for action %s" action)))

(define-derived-mode emacsvox-bookshare-mode special-mode
  "Bookshare Library"
  "A Bookshare front-end for the Emacsvox desktop.

The Emacsvox Bookshare front-end is launched by command
emacsvox-bookshare bound to \\[emacsvox-bookshare]

This command switches to a special buffer that has Bookshare
commands bounds to single keystrokes-- see the key-binding list at
the end of this description. Use Emacs online help facility to
look up help on these commands.

emacsvox-bookshare-mode provides the necessary functionality to
Search and download Bookshare material, Manage a local library of
downloaded Bookshare content, And commands to easily read newer
Daisy books from Bookshare.

Here is a list of all emacsvox Bookshare commands  with their key-bindings:
a Author Search
A Author/Title Search
t Title Search
s Full Text Search
d Date Search
b Browse

\\{emacsvox-bookshare-mode-map}"
  (let ((inhibit-read-only t)
        (start (point)))
    (goto-char (point-min))
    (insert "Browse And Read Bookshare Materials\n\n")
    (put-text-property start (point)
                       'face 'font-lock-doc-face)
    (setq header-line-format "Bookshare Library")
    (cd-absolute emacsvox-bookshare-directory)))

(cl-declaim (special emacsvox-bookshare-mode-map))

(cl-loop
 for a in
 '(
   ("+" emacsvox-bookshare-get-more-results)
   ("/" emacsvox-bookshare-title/author-search)
   ("I" emacsvox-bookshare-id-search)
   ("P" emacsvox-bookshare-list-preferences)
   ("S" emacsvox-bookshare-set-preference)
   ("a" emacsvox-bookshare-author-search)
   ("d" emacsvox-bookshare-since-search)
   ("i" emacsvox-bookshare-isbn-search)
   ("l" emacsvox-bookshare-browse-latest)
   ("m" emacsvox-bookshare-periodical-list)
   ("p" emacsvox-bookshare-browse-popular)
   ("s" emacsvox-bookshare-fulltext-search)
   ("t" emacsvox-bookshare-title-search)
   )
 do
 (progn
   (emacsvox-bookshare-action-set (cl-first a) (cl-second a))
   (define-key emacsvox-bookshare-mode-map (kbd (cl-first a))
               'emacsvox-bookshare-action)))

;;;  Bookshare XML  handlers:

(defvar emacsvox-bookshare-handler-table
  (make-hash-table :test #'eq)
  "Table of handlers for processing  Bookshare response elements.")

(defun emacsvox-bookshare-handler-set (element handler)
  "Set up element handler."
  
  (setf (gethash element emacsvox-bookshare-handler-table) handler))

(defun emacsvox-bookshare-handler-get (element)
  "Retrieve action handler."
  
  (let ((handler (gethash element emacsvox-bookshare-handler-table)))
    (if (fboundp handler) handler 'emacsvox-bookshare-recurse)))

(defvar emacsvox-bookshare-response-elements
  '(bookshare debugInfo  version metadata messages string status-code
              book user string downloads-remaining
              id name value editable
              periodical list page num-pages limit result)
  "Bookshare response elements for which we have explicit handlers.")

(cl-loop
 for e in emacsvox-bookshare-response-elements
 do
 (emacsvox-bookshare-handler-set
  e
  (intern (format "emacsvox-bookshare-%s-handler" (symbol-name e)))))

(cl-loop
 for container in
 '(book list periodical user)
 do
 (eval
  `(defun
       ,(intern (format "emacsvox-bookshare-%s-handler"
                        (symbol-name container)))
       (element)
     "Process children silently."
     (mapc #'emacsvox-bookshare-apply-handler (dom-children element)))))

(defun emacsvox-bookshare-apply-handler (element)
  "Lookup and apply installed handler."
  ;; libxml can preserve whitespace inside an otherwise empty list.
  (unless (and (stringp element) (string-blank-p element))
    (funcall (emacsvox-bookshare-handler-get (dom-tag element)) element)))

(defun emacsvox-bookshare-bookshare-handler (response)
  "Handle Bookshare response."
  (unless (eq (dom-tag response) 'bookshare)
    (error "Got %s: Expected <bookshare>" (dom-tag response)))
  (mapc #'emacsvox-bookshare-apply-handler (dom-children response)))

(defalias 'emacsvox-bookshare-version-handler 'ignore)
(defalias 'emacsvox-bookshare-debugInfo-handler 'ignore)

(defun emacsvox-bookshare-recurse (tree)
  "Recurse down tree."
  (insert (format "Begin %s:\n" (dom-tag tree)))
  (mapc #'emacsvox-bookshare-apply-handler (dom-children tree))
  (insert (format "\nEnd %s\n" (dom-tag tree))))

(defun emacsvox-bookshare-messages-handler (messages)
  "Handle messages element."
  
  (let ((start (point)))
    (let ((explanation (emacsvox-dom-inner-text (dom-child-by-tag messages 'string))))
      (unless (string-blank-p explanation)
        (insert (propertize explanation 'bookshare-message t))))
    (insert "\t")
    (insert
     (mapconcat
      #'identity
      (emacsvox-bookshare-destruct-rest-url
       emacsvox-bookshare-last-action-uri)
      " "))
    (add-text-properties
     start (point)
     (list 'uri (emacsvox-bookshare--result-uri emacsvox-bookshare-last-action-uri)
           'face 'font-lock-string-face))
    (insert "\n")))

(defun emacsvox-bookshare-status-code-handler (status-code)
  "Handlestatus-code element."
  
  (let ((start (point)))
    (insert "Status Code: ")
    (insert (emacsvox-dom-inner-text status-code))
    (insert "\t")
    (insert
     (mapconcat
      #'identity
      (emacsvox-bookshare-destruct-rest-url
       emacsvox-bookshare-last-action-uri)
      " "))
    (add-text-properties
     start (point)
     (list 'uri (emacsvox-bookshare--result-uri emacsvox-bookshare-last-action-uri)
           'face 'font-lock-string-face))
    (insert "\n")))

(defun emacsvox-bookshare-page-handler (page)
  "Handle page element."
  (insert (format "Page: %s\t" (emacsvox-dom-inner-text page))))

(defun emacsvox-bookshare-limit-handler (limit)
  "Handle limit element."
  (insert (format "Limit: %s\t" (emacsvox-dom-inner-text limit))))

(defun emacsvox-bookshare-num-pages-handler (num-pages)
  "Handle num-pages element."
  (insert (format "Num-Pages: %s\n" (emacsvox-dom-inner-text num-pages))))

(defun emacsvox-bookshare-display-setting (result)
  "Display user setting result."
  (mapc #'emacsvox-bookshare-apply-handler (dom-children result)))

(defun emacsvox-bookshare-result-handler (result)
  "Handle result element in Bookshare response."
  (insert "\n")
  (cond
   ((dom-child-by-tag result 'editable) ;handle settings
    (emacsvox-bookshare-display-setting result))
   (t ;Book Result
    (let ((start (point))
          (id (emacsvox-dom-inner-text (dom-child-by-tag result 'id)))
          (title (emacsvox-bookshare-dom-clean-text result 'title))
          (author (emacsvox-bookshare-dom-clean-text result 'author))
          (directory nil)
          (target nil)
          (face nil)
          (icon nil))
      (unless ; We found a meaningful author or title
          (and (zerop (length title)) (zerop (length author)))
        (setq
         directory (emacsvox-bookshare-generate-directory author title)
         target (emacsvox-bookshare-generate-target author title))
        ;; Keep the DAISY target for unpacking even when another format
        ;; supplies the download cue.
        (cond
         ((file-directory-p directory)
          (setq face 'highlight
                icon 'item))
         ((or (file-regular-p target)
              (cl-some (lambda (format)
                         (file-regular-p
                          (emacsvox-bookshare-generate-target author title format)))
                       '("brf" "audio" "epub-3")))
          (setq face 'bold
                icon 'select-object))))
      (when title (insert (format "%s\t" title)))
      (when author
        (while (< (current-column)50)
          (insert "\t"))
        (insert (format "By %s" author)))
      (untabify start (point))
      (add-text-properties
       start (point)
       (list
        'bookshare-result t 'author author 'title title 'id id
        emacsvox-aural-object-property
        (unless (string-empty-p id) (list 'bookshare-result id))
        'directory directory 'target target
        'face face 'auditory-icon icon))))))

(defvar emacsvox-bookshare-metadata-filtered-elements
  '(author bookshare-id brf content-id
           daisy images download-format title)
  "Elements in Bookshare Metadata that we filter.")

(defvar emacsvox-bookshare-leaf-elements
  '(string downloads-remaining
           id name value editable)
  "Leaf level elements, just print element name: children.")

(cl-loop
 for e in
 emacsvox-bookshare-leaf-elements
 do
 (eval
  `(defun
       ,(intern (format "emacsvox-bookshare-%s-handler" (symbol-name e)))
       (element)
     ,(format "Handle leaf-level element  %s. " e)
     (insert (format "%s:\t" ,e))
     (mapc #'insert (dom-children  element))
     (insert "\n"))))

(defun emacsvox-bookshare-metadata-handler (metadata)
  "Handle metadata element."
  
  (let* ((children (dom-children metadata))
         (available (dom-by-tag metadata 'download-format))
         (display
          (cl-remove-if
           #'(lambda (c)
               (member (dom-tag c)
                       emacsvox-bookshare-metadata-filtered-elements))
           children)))
    ;;; First render generic metadata items to display
    (mapc
     #'(lambda (child)
         (let ((start (point)))
           (insert
            (format "%s: "
                    (capitalize (symbol-name (dom-tag child)))))
           (put-text-property start (point)
                              'face 'highlight)
           (insert
            (format "%s\n"
                    (xml-substitute-special
                     (xml-substitute-numeric-entities
                      (emacsvox-dom-inner-text child)))))
           (fill-region-as-paragraph start (point))))
     (sort
      display
      #'(lambda (a b)
          (string-lessp (symbol-name (car a)) (symbol-name (car b))))))
                                        ; Show availability:
    (insert
     (format "Available: %s"
             (mapconcat #'emacsvox-dom-inner-text available " ")))))

;;;  Generate Declarations:
(declare-function emacsvox-bookshare-get-author    "emacsvox-bookshare" nil)
(declare-function emacsvox-bookshare-get-title    "emacsvox-bookshare" nil)
(declare-function emacsvox-bookshare-get-id    "emacsvox-bookshare" nil)
(declare-function emacsvox-bookshare-get-metadata
                  "emacsvox-bookshare" nil)
(declare-function emacsvox-bookshare-get-target    "emacsvox-bookshare" nil)
(declare-function emacsvox-bookshare-get-directory "emacsvox-bookshare" nil)

;;  
(cl-loop for p in
         '(author title id metadata target directory)
         do
         (eval
          `(defun ,(intern (format "emacsvox-bookshare-get-%s" p)) ()
             ,(format "Auto-generated function: Get %s at point. " p)
             (get-text-property (point) ',p))))

;;;  Bookshare Mode:

(defun emacsvox-bookshare-define-keys ()
  "Define keys for  Bookshare Interaction."
  
  (cl-loop for k in
           '(
             ("e" emacsvox-bookshare-eww)
             ("q" bury-buffer)
             ("f" emacsvox-bookshare-flush-lines)
             ("v" emacsvox-bookshare-view)
             ("c" emacsvox-bookshare-toc-at-point)
             ("\C-m" emacsvox-bookshare-toc-at-point)
             ("M-n" emacsvox-bookshare-next-result)
             ("n" emacsvox-bookshare-next-result)
             ("p" emacsvox-bookshare-previous-result)
             ("M-p" emacsvox-bookshare-previous-result)
             ("["  backward-page)
             ("]" forward-page)
             ("b" emacsvox-bookshare-browse)
             ("SPC" emacsvox-bookshare-expand-at-point)
             ("U" emacsvox-bookshare-unpack-at-point)
             ("A" emacsvox-bookshare-download-audio-at-point)
             ("3" emacsvox-bookshare-download-epub-3-at-point)
             ("V" emacsvox-bookshare-view-at-point)
             ("C" emacsvox-bookshare-fulltext)
             ("D" emacsvox-bookshare-download-daisy-at-point)
             ("E" emacsvox-bookshare-eww)
             ("B" emacsvox-bookshare-download-brf-at-point)
             ("j" next-line)
             ("k" previous-line)
             )
           do
           (emacsvox-keymap-update  emacsvox-bookshare-mode-map k)))

(emacsvox-bookshare-define-keys)

(defvar emacsvox-bookshare-interaction-buffer "*Bookshare*"
  "Buffer for Bookshare interaction.")

;;;###autoload
(defun emacsvox-bookshare ()
  "Bookshare  Interaction."
  (interactive)
  
  (let ((buffer (get-buffer emacsvox-bookshare-interaction-buffer)))
    (cond
     ((buffer-live-p buffer)
      (switch-to-buffer buffer))
     (t
      (with-current-buffer
          (get-buffer-create emacsvox-bookshare-interaction-buffer)
        (setq buffer-undo-list  t)
        (erase-buffer)
        (setq buffer-read-only t)
        (emacsvox-bookshare-mode))
      (switch-to-buffer emacsvox-bookshare-interaction-buffer)))
    (let ((emacsvox-aural-submission-module 'bookshare))
      (emacsvox-speak--destination 'open-object))))
;; All actions such as searches are handled here.
;; This is also the 
;; top-level entry point for parsing the response.
;; We expect the response to be in a bookshare element.
;; We initiate the recursive descent parse in the function below.

(defun emacsvox-bookshare-action ()
  "Run the action on the invoking key and read the first line of its reply."
  (interactive)
  (emacsvox-bookshare-assert)
  (let ((key (format "%c" last-input-event))
        (inhibit-read-only t)
        start failed next-uri)
    (let* ((emacsvox-bookshare-last-action-uri emacsvox-bookshare-last-action-uri)
           (response (call-interactively (emacsvox-bookshare-action-get key)))
           (status (dom-child-by-tag response 'status-code)))
      (setq failed (and status (string-match-p
                                "\\`[45][0-9][0-9]\\'"
                                (string-trim (emacsvox-dom-inner-text status)))))
      (save-excursion
        (atomic-change-group
          (goto-char (point-max))
          (insert "\n\f\n")
          (setq start (point))
          (emacsvox-bookshare-bookshare-handler response)
          (when (and (not failed) (dom-by-tag response 'list)
                     (not (dom-by-tag response 'result)))
            ;; A status code or page count alone does not explain an empty list.
            (if-let* ((message-start (text-property-any start (point) 'bookshare-message t)))
                (setq start message-start)
              (unless (bolp) (insert "\n"))
              (setq start (point))
              (insert "No Bookshare results\n")))))
      (setq next-uri emacsvox-bookshare-last-action-uri))
    (unless failed (setq emacsvox-bookshare-last-action-uri next-uri))
    (goto-char start)
    ;; A result list starts with a separator before its first title.
    (skip-chars-forward " \t\n")
    (beginning-of-line)
    (emacsvox-aural-call-with-submission
     #'emacsvox-speak--present-physical-line
     :module 'bookshare :occasion 'state-change
     :facts (if failed '(:events (operation-failed)) '(:events (operation-completed)))
     :interruption-policy (if tts-stop-immediately 'lane 'none)
     :arguments (list nil (unless failed
                            (list (emacsvox-aural-compatibility-icon 'task-done)))))))

(defun emacsvox-bookshare-browse ()
  "Browse Bookshare."
  (interactive)
  (let ((action (read-char "p Popular, l Latest")))
    (cl-case action
      (?p (call-interactively 'emacsvox-bookshare-action))
      (?l (call-interactively 'emacsvox-bookshare-action))
      (otherwise (error "Unrecognized browse action.")))))

(defun emacsvox-bookshare--insert-details (id)
  "Insert details for ID without replacing the search used for paging."
  (let* ((emacsvox-bookshare-last-action-uri nil)
         (response (emacsvox-bookshare-id-search id))
         (inhibit-read-only t)
         (title (line-beginning-position))
         (end (line-end-position))
         (properties
          (append (list 'metadata t)
                  (cl-loop for key in (list 'id 'author 'title 'directory 'target
                                             emacsvox-aural-object-property)
                           append (list key (get-text-property title key))))))
    (unless (and response (dom-by-tag response 'metadata))
      (user-error "No Bookshare details for this result"))
    (atomic-change-group
      (goto-char end)
      (insert "\n")
      (let ((start (point)))
        (emacsvox-bookshare-bookshare-handler response)
        (indent-rigidly start (point) 4)
        (add-text-properties start (point) properties)
        (put-text-property title end 'metadata t)
        (cons start (point))))))

(defun emacsvox-bookshare-expand-at-point ()
  "Read details for the current result and keep them below its title."
  (interactive)
  (emacsvox-bookshare-assert)
  (let* ((title (line-beginning-position))
         (id (get-text-property title 'id)))
    (cond
     ((or (null id) (string-empty-p id))
      (user-error "No Bookshare result here"))
     ((get-text-property title 'metadata) (message "Entry already expanded."))
     (t
      (pcase-let ((`(,start . ,end)
                   (save-excursion (emacsvox-bookshare--insert-details id))))
        (goto-char start)
        (emacsvox-aural-call-with-submission
         (lambda ()
           (if-let* ((text (emacsvox-speak-region-content start end)))
               (emacsvox-aural-submit
                text
                :compatibility-actions
                (list (emacsvox-aural-compatibility-icon 'open-object)
                      (emacsvox-aural-compatibility-icon 'large-movement 'after)))
             (emacsvox-speak--windowful-in-range start end)))
         :module 'bookshare :occasion 'inspection
         :interruption-policy (if tts-stop-immediately 'lane 'none)))))))

(defun emacsvox-bookshare--download-source (&optional format)
  "Return the book ID and archive path for FORMAT on the current line."
  (emacsvox-bookshare-assert)
  (save-excursion
    (beginning-of-line)
    (let ((id (emacsvox-bookshare-get-id)))
      (when (or (null id) (string-blank-p id))
        (user-error "No Bookshare result here"))
      (cons id (emacsvox-bookshare-generate-target
                (emacsvox-bookshare-get-author)
                (emacsvox-bookshare-get-title) format)))))

(defun emacsvox-bookshare--download-confirmation (target &optional original)
  "Confirm a download to TARGET, optionally retried from ORIGINAL.
Only the standard archive path is discoverable on the next search."
  (when (or (null original) (equal original (expand-file-name target)))
    (let* ((start (line-beginning-position))
           (directory (get-text-property start 'directory)))
      (add-text-properties
       start (line-end-position)
       (if (and directory (file-directory-p directory))
           '(face highlight auditory-icon item)
         '(face bold auditory-icon select-object)))))
  (emacsvox-speak--echo-result
   'bookshare (format (if original "Downloaded to %s" "Downloaded content to %s") target)
   '(:events (operation-completed)) 'state-change 'task-done))

(defun emacsvox-bookshare-download-daisy-at-point ()
  "Download Daisy version of book under point.
Target location is generated from author and title."
  (interactive)
  (pcase-let ((inhibit-read-only t)
              (`(,id . ,target) (emacsvox-bookshare--download-source)))
    (emacsvox-icon 'select-object)
    (cond
     ((file-exists-p target)
      (message "This content is available locally at %s" target))
     (t
      (cond
       ((zerop (emacsvox-bookshare-download-daisy id target))
        (emacsvox-bookshare--download-confirmation target))
       (t
        (let ((new (read-from-minibuffer "Retry with new target:" target)))
          (if (zerop (emacsvox-bookshare-download-daisy id new))
              (emacsvox-bookshare--download-confirmation new target)
            (error "Error downloading to %s" new)))))))))

(defun emacsvox-bookshare-download-audio-at-point ()
  "Download audio version of book under point.
Target location is generated from author and title."
  (interactive)
  (pcase-let ((inhibit-read-only t)
              (`(,id . ,target) (emacsvox-bookshare--download-source "audio")))
    (emacsvox-icon 'select-object)
    (cond
     ((file-exists-p target)
      (message "This content is available locally at %s" target))
     (t
      (cond
       ((zerop (emacsvox-bookshare-download-audio id target))
        (emacsvox-bookshare--download-confirmation target))
       (t
        (let ((new (read-from-minibuffer "Retry with new target:" target)))
          (if (zerop (emacsvox-bookshare-download-audio id new))
              (emacsvox-bookshare--download-confirmation new target)
            (error "Error downloading to %s" new)))))))))

(defun emacsvox-bookshare-download-epub-3-at-point ()
  "Download epub-3 version of book under point.
Target location is generated from author and title."
  (interactive)
  (pcase-let ((inhibit-read-only t)
              (`(,id . ,target) (emacsvox-bookshare--download-source "epub-3")))
    (emacsvox-icon 'select-object)
    (cond
     ((file-exists-p target)
      (message "This content is available locally at %s" target))
     (t
      (cond
       ((zerop (emacsvox-bookshare-download-epub-3 id target))
        (emacsvox-bookshare--download-confirmation target))
       (t
        (let ((new (read-from-minibuffer "Retry with new target:" target)))
          (if (zerop (emacsvox-bookshare-download-epub-3 id new))
              (emacsvox-bookshare--download-confirmation new target)
            (error "Error downloading to %s" new)))))))))

(defun emacsvox-bookshare-download-brf-at-point ()
  "Download Braille version of book under point.
Target location is generated from author and title."
  (interactive)
  (pcase-let ((inhibit-read-only t)
              (`(,id . ,target) (emacsvox-bookshare--download-source "brf")))
    (emacsvox-icon 'select-object)
    (cond
     ((file-exists-p target)
      (message "This content is available locally at %s" target))
     (t
      (cond
       ((zerop (emacsvox-bookshare-download-brf id target))
        (emacsvox-bookshare--download-confirmation target))
       (t (error "Error downloading content.")))))))

(defun emacsvox-bookshare--unpack (target directory)
  "Publish DIRECTORY only after TARGET unpacks successfully."
  (let ((password (cdr (emacsvox-bookshare-get-auth-info)))
        (parent (file-name-directory directory)))
    (make-directory parent t)
    (let ((stage (make-temp-file (expand-file-name ".bookshare-" parent) t)))
      (unwind-protect
          (let ((default-directory (file-name-as-directory stage)))
            (unless (and (equal 0 (call-process "unzip" nil nil nil
                                                "-qq" "-P" password target))
                         (not (directory-empty-p stage)))
              (user-error "Could not unpack the book. Check the archive and password"))
            (rename-file stage directory)
            (setq stage nil))
        (when stage (delete-directory stage t))))))

(defun emacsvox-bookshare-unpack-at-point ()
  "Unpack the current book and mark the result available on success."
  (interactive)
  (emacsvox-bookshare-assert)
  (let ((inhibit-read-only t)
        (target (emacsvox-bookshare-get-target))
        (directory (emacsvox-bookshare-get-directory)))
    (unless (and target directory) (user-error "No downloaded content here"))
    (unless (file-exists-p target) (user-error "First download this content"))
    (when (file-exists-p directory) (user-error "Already unpacked"))
    (emacsvox-bookshare--unpack target directory)
    (add-text-properties
     (line-beginning-position) (line-end-position)
     '(face highlight auditory-icon item))
    (message "Unpacked content.")))

(defconst emacsvox-bookshare-xslt
  "daisyTransform.xsl"
  "Name of bookshare  XSL transform.")

(defun emacsvox-bookshare-xslt (directory)
  "Return suitable XSL  transform."
  (let ((xsl (expand-file-name emacsvox-bookshare-xslt directory)))
    (cond
     ((file-exists-p xsl) xsl)
     (t (expand-file-name emacsvox-bookshare-xslt emacsvox-xslt-directory)))))

(defconst emacsvox-bookshare-toc-xslt
  "bookshare-toc.xsl"
  "Name of bookshare supplied XSL transform.")

(defun emacsvox-bookshare-toc-xslt ()
  "Return suitable XSL  transform for TOC."

  (expand-file-name emacsvox-bookshare-toc-xslt emacsvox-xslt-directory))
(declare-function emacsvox-xslt-view-file "emacsvox-xslt" (style file))
(declare-function emacsvox-eww--announce-page "emacsvox-eww" (icon &optional untitled))

(defun emacsvox-bookshare--xml-file (directory)
  "Find the XML document in an unpacked Bookshare DIRECTORY."
  (or (cl-find-if #'file-regular-p (directory-files directory t "\\.xml\\'"))
      (user-error "No Bookshare XML file in this directory")))

(defun emacsvox-bookshare--show-toc (directory)
  "Open the contents of DIRECTORY and attach its handler only to this page."
  (require 'emacsvox-eww)
  ;; Local previews render synchronously.  A failed conversion or other
  ;; browser must leave the next EWW page and its reading actions alone.
  (let ((emacsvox-eww-post-hook
         (list (lambda ()
                 (setq eww-data (plist-put eww-data :emacsvox-bookshare-toc t))
                 (emacsvox-bookshare--restore-page)
                 (emacsvox-eww--announce-page 'open-object)))))
    (emacsvox-xslt-view-file
     (emacsvox-bookshare-toc-xslt) (emacsvox-bookshare--xml-file directory))))

(defun emacsvox-bookshare-view-at-point ()
  "View book at point.
Make sure it's downloaded and unpacked first."
  (interactive)
  (let ((target (emacsvox-bookshare-get-target))
        (directory (emacsvox-bookshare-get-directory)))
    (unless (and target (file-exists-p target))
      (user-error "First download this content"))
    (unless (and directory (file-directory-p directory))
      (user-error "First unpack this content"))
    (emacsvox-bookshare-view directory)))

(defun emacsvox-bookshare-url-executor (url)
  "Custom URL executor for use in Bookshare TOC."
  (interactive "sURL: ")
  (cond
   ((string-match "#" url)
    (emacsvox-bookshare-extract-and-view url))
   ((char-equal ??  (aref url (1- (length url))))
    (emacsvox-bookshare-view-page-range (substring url 0 -1)))
   (t (error "Doesn't look like a bookshare-specific URL."))))

(defun emacsvox-bookshare-toc-at-point ()
  "View TOC for book at point.
Make sure it's downloaded and unpacked first."
  (interactive)
  (let ((target (emacsvox-bookshare-get-target))
        (directory (emacsvox-bookshare-get-directory)))
    (cond
     ((null target) (call-interactively 'emacsvox-bookshare-toc))
     ((not (file-exists-p target)) (user-error "First download this content"))
     ((not (and directory (file-directory-p directory)))
      (user-error "First unpack this content"))
     (t (emacsvox-bookshare--show-toc directory)))))

(defun emacsvox-bookshare-extract-xml (url)
  "Extract content referred to by link under point, and return an XML buffer."
  (interactive "sURL: ")
  
  (let ((fields (split-string url "#")))
    (unless (and (= (length fields) 2) (not (string-empty-p (cadr fields))))
      (user-error "No fragment identifier in this link"))
    (let ((document (car fields))
          (id (decode-coding-string (url-unhex-string (cadr fields)) 'utf-8)))
      (if (and (string-prefix-p "file:" document t) (string-suffix-p ".xml" document t))
          (let ((emacsvox-xslt--termination-message "Section unavailable in this book"))
            (emacsvox-xslt-xml-url
             (emacsvox-xslt-get "dtb-page-range.xsl") document
             (list (emacsvox-xslt--string-param "fragment" id)
                   (emacsvox-xslt--string-param "base" document))))
        (require 'emacsvox-we)
        (emacsvox-xslt-url
         emacsvox-we-xsl-filter document
         (emacsvox-xslt-params-from-xpath
          (format "//*[@id=%s]" (emacsvox-xslt--xpath-literal id)) document)
         'no-comment)))))

(declare-function emacsvox-eww--browse-with-reader "emacsvox-eww")
(declare-function emacsvox-eww--read-first-window "emacsvox-eww")

(defun emacsvox-bookshare--browse-extract (result)
  "Read only the page opened for RESULT and release its source buffer."
  (unwind-protect
      (with-current-buffer result
        (require 'emacsvox-eww)
        (let ((browse-url-browser-function emacsvox-bookshare-browser-function))
          (emacsvox-eww--browse-with-reader
           (lambda () (emacsvox-eww--read-first-window)) nil t)))
    (when (buffer-live-p result) (kill-buffer result))))

(defun emacsvox-bookshare-extract-and-view (url)
  "Extract content referred to by link under point, and render via the browser."
  (interactive "sURL: ")
  (emacsvox-bookshare--browse-extract (emacsvox-bookshare-extract-xml url)))

(defun emacsvox-bookshare-view-page-range (url)
  "Play pages in specified page range from URL."
  (interactive "sURL:")
  
  (let* ((start (read-from-minibuffer "Start Page: "))
         (end (read-from-minibuffer "End Page: "))
         (result
          (let ((emacsvox-xslt--termination-message
                 "Page range unavailable. Enter two page numbers from this book in reading order"))
            (emacsvox-xslt-xml-url
             (emacsvox-xslt-get "dtb-page-range.xsl") url
             (list (emacsvox-xslt--string-param "base" url)
                   (emacsvox-xslt--string-param "start" start)
                   (emacsvox-xslt--string-param "end" end))))))
    (emacsvox-bookshare--browse-extract result)))

(defun emacsvox-bookshare-view (directory)
  "View book in specified directory."
  (interactive
   (list
    (let ((completion-ignore-case t)
          (emacsvox-speak-messages nil)
          (read-file-name-completion-ignore-case t))
      (read-directory-name "Book: "
                           (when (eq major-mode 'dired-mode)
                             (dired-get-filename))
                           emacsvox-bookshare-directory))))
  
  (emacsvox-xslt-view-file
   (emacsvox-bookshare-xslt directory) (emacsvox-bookshare--xml-file directory)))

(defun emacsvox-bookshare-toc (directory)
  "View TOC for book in specified directory."
  (interactive
   (list
    (let ((completion-ignore-case t)
          (emacsvox-speak-messages nil)
          (read-file-name-completion-ignore-case t))
      (read-directory-name "Book: "
                           (when (eq major-mode 'dired-mode)
                             (dired-get-filename))
                           emacsvox-bookshare-directory))))
  
  (emacsvox-bookshare--show-toc directory))

(defvar emacsvox-bookshare-html-to-text-command
  "lynx -dump -stdin"
  "Command to convert html to text on stdin.")

(defun emacsvox-bookshare--insert-html (directory)
  "Convert the DAISY book in DIRECTORY to HTML in an empty buffer."
  (let ((file (emacsvox-bookshare--xml-file directory)))
    (unless emacsvox-xslt (user-error "Bookshare requires xsltproc"))
    (unless (and (equal 0 (call-process emacsvox-xslt nil '(t nil) nil
                                        "--nonet" "--novalid"
                                        (emacsvox-bookshare-xslt directory) file))
                 (> (buffer-size) 0))
      (user-error "Could not convert this Bookshare book"))))

(defun emacsvox-bookshare-fulltext (directory)
  "Display fulltext contents of  book in specified directory.
Useful for fulltext search in a book."
  (interactive
   (list
    (or (emacsvox-bookshare-get-directory)
        (let ((completion-ignore-case t)
              (emacsvox-speak-messages nil)
              (read-file-name-completion-ignore-case t))
          (read-directory-name "Book: "
                               (when (eq major-mode 'dired-mode)
                                 (dired-get-filename))
                               emacsvox-bookshare-directory)))))
  
  (let ((buffer (generate-new-buffer "Full Text"))
        ready)
    (unwind-protect
        (with-current-buffer buffer
          (setq buffer-undo-list t)
          (emacsvox-bookshare--insert-html directory)
          (unless (and (equal 0
                              (call-process-region
                               (point-min) (point-max) shell-file-name t '(t nil) nil
                               shell-command-switch
                               emacsvox-bookshare-html-to-text-command))
                       (> (buffer-size) 0))
            (user-error "Could not convert the book to plain text"))
          (setq buffer-read-only t)
          (goto-char (point-min))
          (setq ready t))
      (unless ready (kill-buffer buffer)))
    (switch-to-buffer buffer)
    (let ((emacsvox-aural-submission-module 'bookshare))
      (emacsvox-speak--destination 'open-object))))

(defvar-local emacsvox-bookshare-this-book nil
  "Directory of the current DAISY book, if any.")

(defvar-local emacsvox-bookshare--previous-directory nil
  "Working directory before EWW visited a DAISY book.")

(defvar-local emacsvox-bookshare--toc-active nil
  "Non-nil if Bookshare set the link handler for this contents page.")

(defun emacsvox-bookshare--restore-page (&rest _)
  "Restore the DAISY directory or contents handler for this EWW page."
  (cond
   ((plist-get eww-data :emacsvox-bookshare-toc)
    (setq-local emacsvox-we-url-executor #'emacsvox-bookshare-url-executor)
    (setq emacsvox-bookshare--toc-active t))
   (emacsvox-bookshare--toc-active
    (when (eq emacsvox-we-url-executor #'emacsvox-bookshare-url-executor)
      (setq emacsvox-we-url-executor nil))
    (setq emacsvox-bookshare--toc-active nil)))
  (let ((book (plist-get eww-data :emacsvox-bookshare)))
    (cond
     (book
      (unless emacsvox-bookshare-this-book
        (setq emacsvox-bookshare--previous-directory default-directory))
      (setq default-directory (file-name-as-directory book)))
     (emacsvox-bookshare-this-book
      (when (and emacsvox-bookshare--previous-directory
                 (equal default-directory
                        (file-name-as-directory emacsvox-bookshare-this-book)))
        (setq default-directory emacsvox-bookshare--previous-directory))
      (setq emacsvox-bookshare--previous-directory nil)))
    (setq emacsvox-bookshare-this-book book)))

(add-hook 'eww-after-render-hook #'emacsvox-bookshare--restore-page -20)
(advice-add 'eww-restore-history :after #'emacsvox-bookshare--restore-page)

;;;###autoload
(defun emacsvox-bookshare-eww (directory)
  "Render  book using EWW"
  (interactive
   (list
    (or
     (emacsvox-bookshare-get-directory)
     (when (eq major-mode 'dired-mode) (dired-get-filename))
     (let ((completion-ignore-case t)
           (emacsvox-speak-messages nil)
           (read-file-name-completion-ignore-case t))
       (completing-read
        "Book: "
        (ems--subdirs-recursively emacsvox-bookshare-directory)
        #'(lambda (d)
            (cl-some
             #'(lambda (f) (string-match "\\.ncx$" f))
             (directory-files d))
            ))))))
  (emacsvox-bookshare--open-eww directory nil))

(declare-function emacsvox-eww--read-mark "emacsvox-eww")

(defun emacsvox-bookshare--open-eww (directory position)
  "Open the DAISY book in DIRECTORY and restore its optional POSITION."
  (require 'emacsvox-eww)
  (with-temp-buffer
    (emacsvox-bookshare--insert-html directory)
    (emacsvox-eww--browse-with-reader
     (lambda ()
       (setq eww-data (plist-put eww-data :emacsvox-bookshare directory))
       (emacsvox-bookshare--restore-page)
       (emacsvox-speak-load-directory-settings directory)
       (if position
           (emacsvox-eww--read-mark position)
         (let ((emacsvox-aural-submission-module 'bookshare))
           (emacsvox-speak--destination 'open-object))))
     nil t)))

;;;  Navigation in  Bookshare Interaction

(defun emacsvox-bookshare--move-result (backward)
  "Visit the next title, or the previous one when BACKWARD is non-nil."
  ;; Expanded descriptions have the same ID as the title.
  (let ((match (save-excursion
                 (beginning-of-line)
                 (if backward
                     (text-property-search-backward 'bookshare-result nil nil t)
                   (text-property-search-forward 'bookshare-result nil nil t)))))
    (unless match
      (user-error "No %s Bookshare result" (if backward "previous" "next")))
    (goto-char (prop-match-beginning match))
    (emacsvox-aural-call-with-submission
     #'emacsvox-speak--present-physical-line
     :module 'bookshare :occasion 'navigation :facts '(:events (focus-entered))
     :arguments
     (list nil (unless (get-char-property (point) 'auditory-icon)
                 (list (emacsvox-aural-compatibility-icon 'select-object)))))))

(defun emacsvox-bookshare-next-result ()
  "Move to the next Bookshare title."
  (interactive)
  (emacsvox-bookshare--move-result nil))

(defun emacsvox-bookshare-previous-result ()
  "Move to the previous Bookshare title."
  (interactive)
  (emacsvox-bookshare--move-result t))

(defun emacsvox-bookshare-flush-lines(regexp)
  "Flush lines matching regexp in Bookshare buffer."
  (interactive "sRegexp: ")
  (save-excursion
    (let ((inhibit-read-only t))
      (goto-char (next-single-property-change (point-min) 'face))
      (flush-lines regexp (point) (point-max)))))

(provide 'emacsvox-bookshare)

;;; emacsvox-bookshare.el ends here
