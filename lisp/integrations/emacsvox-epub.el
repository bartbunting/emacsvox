;;; emacsvox-epub.el --- epubs for  desktop -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, epubs Digital Talking Books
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

;; @subsection Introduction
;; 
;; This module implements the Emacsvox EPub
;; Bookshelf --- a unified interface for organizing, locating and
;; reading EPub EBooks on the emacsvox Audio Desktop. The epub
;; reader is built using the Emacs Web Browser (EWW), and all of
;; emacsvox's EWW conveniences are available when reading EBooks ---
;; see @xref{emacsvox-eww} for useful tools including bookmarking
;; and structured navigation. For now it supports epub2 --- it will
;; support epub3 some time in the future.

;; The main entry point is command @command{emacsvox-epub} bound to
;; @kbd{C-e g}. This command opens a new bookshelf buffer unless the
;; user has previously opened a specific bookshelf. A
;; @strong{bookshelf} is a buffer that lists books placed on a given
;; bookshelf --- these are listed by @strong{title} and
;; @strong{author}. The bookshelf buffer is in a special mode that
;; provides single-key commands for adding, removing and finding
;; books, as well as for opening the selected book using Emacs'
;; built-in Web browser (@command{eww}).
;; 
;; The next few sections give a high-level overview of the emacsvox
;; Bookshelf and EPub interaction, followed by detailed documentation
;; on the various commands and user options.

;; @subsection Organizing EBooks On The Emacsvox Desktop
;; 
;; In the simplest case, EBooks can be placed under a specific
;; directory (with sub-directories as needed).
;; Customize   user option @code{emacsvox-epub-library-directory}
;; to point to this location.
;; Here is  a quick summary of commands for
;; organizing, saving and opening  a bookshelf:
;; 
;; @table @kbd
;; @item a
;; emacsvox-epub-bookshelf-add-epub
;; @item b
;; emacsvox-epub-bookshelf-open
;; @item c
;; emacsvox-epub-bookshelf-clear
;; @item d
;; emacsvox-epub-bookshelf-remove-this-book
;; @item r
;; emacsvox-epub-bookshelf-rename
;; @item l
;; emacsvox-epub-locate-epubs
;; @item C-a
;; emacsvox-epub-bookshelf-add-directory
;; @item C-d
;; emacsvox-epub-bookshelf-remove-directory
;; @item C-l
;; emacsvox-epub-bookshelf-redraw
;; @item C-o
;; emacsvox-epub-bookshelf-open-epub
;; @item M-s
;; emacsvox-epub-bookshelf-save
;; @item C-x C-q
;; emacsvox-epub-bookshelf-refresh
;; @item C-x C-s
;; emacsvox-epub-bookshelf-save
;; @end table
;; 
;; @subsection Integrating With Project Gutenberg
;; 
;; Gutenberg integration provides one-shot commands for downloading
;; the latest copy of the Gutenberg catalog and  finding and downloading
;; the desired epub for offline reading.
;; 
;; @table @kbd
;; @item C
;; emacsvox-epub-gutenberg-catalog
;; @item g
;; emacsvox-epub-gutenberg-download
;; @end table
;; Once downloaded, these EBooks can be
;; organized under  @code{emacsvox-epub-library-directory}
;; For  more advanced usage, see the next section
;; on integrating with Calibre catalogs.
;; 
;; @subsection Calibre Integration
;; 
;; Project Calibre enables the indexing and searching of large EBook
;; collections.  Read the Calibre documentation for organizing and
;; indexing your EBook library.  See user options named
;; @code{emacsvox-epub-calibre-*} for customizing emacsvox to work
;; with Calibre.  Once set up, Calibre integration provides the
;; following commands from the @strong{bookshelf} buffer:
;; 
;; @table @kbd
;; @item /
;; emacsvox-epub-calibre-results
;; @item A
;; emacsvox-epub-bookshelf-calibre-author
;; @item S
;; emacsvox-epub-bookshelf-calibre-search
;; @item T
;; emacsvox-epub-bookshelf-calibre-title
;; @end table
;; 
;; @subsection Reading EBooks From The Bookshelf
;; 
;; The most efficient means to read an EBook is to have EWW render
;; the entire book --- this works well even for very large EBooks
;; given that EWW is efficient at rendering HTML. Rendering the
;; entire book means that all of the contents are available for
;; searching. To view an EBook in its entirety, use command
;; @code{emacsvox-epub-eww}. You can open the EPub table of contents
;; with command @code{emacsvox-epub-open}; for a
;; well-constructed epub, this TOC should provide hyperlinks to each
;; section listed in the table of contents.
;; 
;; @table @kbd
;; @item RET
;; emacsvox-epub-eww
;; @item e
;; emacsvox-epub-eww
;; @item f
;; emacsvox-epub-browse-files
;; @item o
;; emacsvox-epub-open
;; @end table

;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-epub-calibre-results)
(defvar emacsvox-epub-calibre-root-dir)
(defvar emacsvox-epub-db)
(defvar emacsvox-epub-db-file)
(defvar emacsvox-epub-gutenberg-cat)
(defvar emacsvox-epub-gutenberg-catalog-url)
(defvar emacsvox-epub-gutenberg-mirror)
(defvar emacsvox-epub-gutenberg-suffix)
(defvar emacsvox-epub-interaction-buffer)
(defvar emacsvox-epub-library-directory)
(defvar emacsvox-epub-scratch)
(defvar emacsvox-epub-this-epub)
(defvar emacsvox-epub-unzip)
(defvar emacsvox-epub-wget)
(defvar emacsvox-epub-zipinfo)
(defvar emacsvox-speak-directory-settings)
(defvar emacsvox-we-url-executor)
(defvar epub-this-epub)
(defvar eww-data)
(defvar locate-command)
(defvar locate-make-command-line)

;; Required Modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'dired)
(require 'emacsvox-xslt)
(require 'eww)
(require 'emacsvox-eww)
(eval-when-compile
  (require 'derived)
  (require 'subr-x))
(require 'dom)
(require 'dom-addons)
(declare-function emacsvox--save-generated-settings "emacsvox-speak" (file generate))
;;; Executables:
;; unzip, wget, zipinfo
(defconst emacsvox-epub-find (executable-find "find") "Find utility")

(defconst emacsvox-epub-wget (executable-find "wget")
  "WGet Executable.")

(defconst emacsvox-epub-unzip (executable-find "unzip")
  "Unzip Executable.")

(defconst emacsvox-epub-zipinfo (executable-find "zipinfo")
  "Zipinfo Executable.")

;;;   Customizations, Variables:

(defgroup emacsvox-epub nil
  "Epubs Digital  Books  for the Emacsvox desktop."
  :group 'emacsvox)

(defcustom emacsvox-epub-library-directory
  (expand-file-name "~/EBooks/")
  "Directory under which we store Epubs."
  :type 'directory
  :group 'emacsvox-epub)

;;;  EPub Implementation:
(defun emacsvox-epub--filename (file)
  "Return an absolute filename for raw or legacy shell-quoted FILE.
An existing literal filename takes precedence over legacy decoding."
  (expand-file-name
   (if (file-exists-p file) file
     (condition-case nil
         (emacsvox-epub-shell-unquote file)
       (error file)))))

(defun emacsvox-epub--archive-output (file program &rest arguments)
  "Run PROGRAM with literal ARGUMENTS for FILE and return its output."
  (unless program (error "EPUB %s: required archive tool is unavailable" file))
  (let ((diagnostics (make-temp-file "emacsvox-epub-errors-")))
    (unwind-protect
        (with-temp-buffer
          (let ((status
                 (condition-case failure
                     (apply #'call-process program nil (list t diagnostics)
                            nil arguments)
                   (file-error
                    (error "EPUB %s: %s" file (error-message-string failure))))))
            (unless (eql status 0)
              (error "EPUB %s: %s failed (%s): %s"
                     file program status
                     (with-temp-buffer
                       (insert-file-contents diagnostics)
                       (string-trim (buffer-string)))))
            (buffer-string)))
      (delete-file diagnostics))))

(defun emacsvox-epub--listing (file command default-command)
  "List FILE with zipinfo, retaining an explicitly customized COMMAND.
DEFAULT-COMMAND identifies the historical template used by the default."
  (let ((path (emacsvox-epub--filename file)))
    (split-string
     (if (equal command default-command)
         (emacsvox-epub--archive-output path emacsvox-epub-zipinfo "-1" path)
       (emacsvox-epub--archive-output
        path shell-file-name shell-command-switch
        (format command (shell-quote-argument path))))
     "\r?\n" t)))

(defun emacsvox-epub--metadata-member (file command default-command pattern)
  "Find one metadata member of FILE using COMMAND and PATTERN."
  (let ((matches (emacsvox-epub--listing file command default-command)))
    (when (equal command default-command)
      (setq matches (cl-remove-if-not
                     (lambda (name) (string-match-p pattern name)) matches)))
    (when (cdr matches)
      (error "EPUB %s: multiple metadata members match %s" file pattern))
    (car matches)))

(defun emacsvox-epub--member-pattern (member)
  "Quote MEMBER for unzip's filename matching, independently of any shell."
  (replace-regexp-in-string "[][?*\\\\-]" "\\\\\\&" member))

;; Helper: dom from file in archive
(defsubst emacsvox-epub-dom-from-archive (epub-file file &optional xml-p)
  "Return DOM from specified file in epub archive."
  
  (with-temp-buffer
    (setq buffer-undo-list  t)
    (let ((path (emacsvox-epub--filename epub-file)))
      (insert (emacsvox-epub--archive-output
               path emacsvox-epub-unzip "-p" path
               (emacsvox-epub--member-pattern file))))
    (cond
     (xml-p (or (libxml-parse-xml-region (point-min) (point-max))
                (error "EPUB %s: invalid XML in %s" epub-file file)))
     (t (libxml-parse-html-region (point-min) (point-max))))))

(defvar emacsvox-epub-toc-path-pattern
  ".ncx$"
  "Pattern match for path component  to table of contents in an Epub.")

(defconst emacsvox-epub--default-toc-command
  (format "%s -1 %%s | grep %s"
          emacsvox-epub-zipinfo
          emacsvox-epub-toc-path-pattern)
  "Historical default TOC command template.")

(defvar emacsvox-epub-toc-command emacsvox-epub--default-toc-command
  "Optional shell template selecting the .ncx member of an EPUB.
The default uses zipinfo directly.  A custom template receives one
shell-quoted filename at %s; do not add quotes around that placeholder.")

(defun emacsvox-epub-do-toc (file)
  "Return location of .ncx file within epub archive."
  
  (emacsvox-epub--metadata-member
   file emacsvox-epub-toc-command emacsvox-epub--default-toc-command
   emacsvox-epub-toc-path-pattern))

(defun emacsvox-epub--member-text (epub element)
  "Read ELEMENT from EPUB without reusing a buffer by name."
  (unless (emacsvox-epub-p epub) (error "Not an EPub object."))
  (unless (member element (emacsvox-epub-ls epub))
    (error "Element not found in EPub. "))
  (let ((path (emacsvox-epub--filename (emacsvox-epub-path epub))))
    (emacsvox-epub--archive-output
     path emacsvox-epub-unzip "-p" path (emacsvox-epub--member-pattern element))))

(defun emacsvox-epub-get-contents (epub element)
  "Return buffer containing contents of element from epub."
  (let ((contents (emacsvox-epub--member-text epub element))
        (buffer (generate-new-buffer
                 (if (bufferp emacsvox-epub-scratch)
                     (buffer-name emacsvox-epub-scratch)
                   emacsvox-epub-scratch))))
    (with-current-buffer buffer
      (buffer-disable-undo)
      (insert contents)
      (set-buffer-modified-p nil))
    buffer))

(defun emacsvox-epub-nav-files (this-epub)
  "Return ordered list of content files from navMap."
  (let* ((navs nil)
         (hash (make-hash-table :test 'equal))
         (value nil)
         (toc (emacsvox-epub-toc this-epub))
         (base (emacsvox-epub-base this-epub))
         (ncx nil))
    (with-temp-buffer
      (insert (emacsvox-epub--member-text this-epub toc))
      (setq ncx (libxml-parse-xml-region (point-min) (point-max))))
    (cl-loop
     for n in (dom-by-tag ncx 'content)
     do
     (setq value
           (emacsvox-epub--resolve-member
            this-epub (car (url-path-and-query (url-generic-parse-url (dom-attr n 'src))))
            base))
     (unless (gethash value hash)
       (puthash value 1 hash)
       (push value navs)))
    (nreverse navs)))

(defvar emacsvox-epub-opf-path-pattern
  ".opf$"
  "Pattern match for path component  to table of contents in an Epub.")

(defconst emacsvox-epub--default-opf-command
  (format "%s -1 %%s | grep %s"
          emacsvox-epub-zipinfo
          emacsvox-epub-opf-path-pattern)
  "Historical default OPF command template.")

(defvar emacsvox-epub-opf-command emacsvox-epub--default-opf-command
  "Optional shell template selecting the .opf member of an EPUB.
The default uses zipinfo directly.  A custom template receives one
shell-quoted filename at %s; do not add quotes around that placeholder.")

(defun emacsvox-epub-do-opf (file)
  "Return location of .opf file within epub archive."
  
  (emacsvox-epub--metadata-member
   file emacsvox-epub-opf-command emacsvox-epub--default-opf-command
   emacsvox-epub-opf-path-pattern))

(defconst emacsvox-epub--default-ls-command
  (format "%s -1 %%s | sort" emacsvox-epub-zipinfo)
  "Historical default archive-list command template.")

(defvar emacsvox-epub-ls-command emacsvox-epub--default-ls-command
  "Optional shell template listing files in an EPUB, one per line.
The default uses zipinfo directly and sorts in Lisp.  A custom template
receives one shell-quoted filename at %s; do not quote that placeholder.")

(defun emacsvox-epub-do-ls (file)
  "Return sorted list of files in an epub archive."
  
  (sort (emacsvox-epub--listing
         file emacsvox-epub-ls-command emacsvox-epub--default-ls-command)
        #'string<))

(cl-defstruct emacsvox-epub
  path                       ; path to .epub file
  toc                        ; path to .ncx file in archive
  base                       ; directory in archive that holds toc.ncx
  opf                        ; path to content.opf
  opf-dom ; parsed content of content.opf
  ls                                 ; list of files in archive
  html                               ; html files in archive
  navs                               ; content files found from navMap
  title  author
  )

(defun emacsvox-epub--metadata-line (value fallback)
  "Keep VALUE on one shelf row, using FALLBACK for an empty field."
  (let ((words (split-string (or value ""))))
    (if words (string-join words " ") fallback)))

(defun emacsvox-epub-make-epub  (epub-file)
  "Construct an epub object given an epub filename."
  (let* ((path (emacsvox-epub--filename epub-file))
        (this nil)
        (ls (emacsvox-epub-do-ls path))
        (toc (emacsvox-epub-do-toc path))
        (opf (emacsvox-epub-do-opf path))
        (opf-dom nil)
        (title nil)
        (author nil))
    (unless (> (length opf) 0) (error "EPUB %s: No Package" path))
    (unless (> (length toc) 0) (error "EPUB %s: No TOC" path))
    (setq opf-dom (emacsvox-epub-dom-from-archive path opf 'xml))
    (setq title (emacsvox-epub--metadata-line
                 (emacsvox-dom-inner-text (dom-by-tag opf-dom 'title)) "Untitled")
          author (emacsvox-epub--metadata-line
                  (emacsvox-dom-inner-text (dom-by-tag opf-dom 'creator)) "Unknown"))
    (setq this 
          (make-emacsvox-epub
           :path path
           :title title
           :author author
           :toc toc
           :base (file-name-directory toc)
           :opf opf
           :opf-dom opf-dom
           :ls ls
           :html
           (cl-remove-if-not #'(lambda (s) (string-match "\\.x?html$" s)) ls)))
    (setf (emacsvox-epub-navs this)  (emacsvox-epub-nav-files this))
    this))

(defvar emacsvox-epub-scratch " *epub-scratch*"
  "Scratch buffer used to process epub.")

(defun emacsvox-epub-shell-unquote (f)
  "Decode legacy filename F produced by `shell-quote-argument'.
No shell expansions or commands are evaluated.  Reject other shell syntax."
  (let ((posix
         (if (equal f "''") ""
           (replace-regexp-in-string
            "\\\\\\(.\\|\n\\)\\|'\n'"
            (lambda (match)
              (if (eq (aref match 0) ?\\) (substring match 1) "\n"))
            f t t))))
    (cond
     ((equal f (shell-quote-argument posix t)) posix)
     ;; Native Windows filenames cannot contain double quotes.  Undo cmd's
     ;; caret quoting and the surrounding CommandLineToArgvW quotes, then
     ;; require a round trip through the selected Emacs's native encoder.
     ((eq system-type 'windows-nt)
      (let* ((plain (replace-regexp-in-string "\\^\\([%!()\"<>&|^]\\)" "\\1" f))
             (native (and (string-prefix-p "\"" plain)
                          (string-suffix-p "\"" plain)
                          (> (length plain) 1)
                          (substring plain 1 -1))))
        (unless (and native (not (string-match-p "\"" native)))
          (error "Invalid legacy EPUB filename: %s" f))
        (when (string-match "\\\\+\\'" native)
          (let ((count (- (length native) (match-beginning 0))))
            (when (cl-evenp count)
              (setq native (substring native 0 (- (/ count 2)))))))
        (unless (equal f (shell-quote-argument native))
          (error "Invalid legacy EPUB filename: %s" f))
        native))
     (t (error "Invalid legacy EPUB filename: %s" f)))))

(defvar-local emacsvox-epub-this-epub nil
  "EPub associated with current buffer.")

(defun emacsvox-epub--restore-page (&rest _)
  "Keep the book and link handler in sync with the current EWW page."
  (let ((book (plist-get eww-data :emacsvox-epub)))
    (when (or book emacsvox-epub-this-epub)
      (setq emacsvox-epub-this-epub book
            epub-this-epub nil)
      (cond
       (book (setq emacsvox-we-url-executor #'emacsvox-epub-url-executor))
       ((eq emacsvox-we-url-executor #'emacsvox-epub-url-executor)
        (setq emacsvox-we-url-executor nil))))))

(add-hook 'eww-after-render-hook #'emacsvox-epub--restore-page -20)
(advice-add 'eww-restore-history :after #'emacsvox-epub--restore-page)

(defun emacsvox-epub--remember-page (epub &optional member)
  "Associate EPUB and its archive MEMBER with this EWW history entry."
  (setq eww-data (plist-put eww-data :emacsvox-epub epub)
        eww-data (plist-put eww-data :emacsvox-epub-member member))
  (emacsvox-epub--restore-page))

(defun emacsvox-epub--goto-fragment (fragment)
  "Move to the rendered target for FRAGMENT, if present."
  (when (and fragment (not (string-empty-p fragment)))
    (let* ((name (string-remove-prefix "#" fragment))
           (target (decode-coding-string (url-unhex-string name) 'utf-8)))
      (goto-char (point-min))
      (when-let* ((match (text-property-search-forward 'shr-target-id target #'member)))
        (goto-char (prop-match-beginning match))))))

(defun emacsvox-epub-browse-content (epub element fragment &optional style)
  "Open ELEMENT in EPUB and start reading at FRAGMENT when available."
  (unless (emacsvox-epub-p epub) (error "Invalid epub"))
  (let ((base (emacsvox-epub-base epub)))
    (when (and base (not (string-prefix-p base element))
               (not (member element (emacsvox-epub-ls epub))))
      (setq element (concat base element)))
    (emacsvox-epub--browse-member epub element fragment style)))

(defun emacsvox-epub--browse-member (epub element fragment &optional style position)
  "Read ELEMENT of EPUB at FRAGMENT, applying STYLE if given.
A saved POSITION takes precedence over the start of the chapter."
  (let ((emacsvox-xslt-options "--nonet --novalid")
        (emacsvox-we-xsl-p nil))
    (with-temp-buffer
      (insert (emacsvox-epub--member-text epub element))
      (when style
        (emacsvox-xslt-region style (point-min) (point-max)))
      ;; Keep relative links intact.  Resolving them against a temporary
      ;; file can discard parent directories before EWW hands us the URL.
      (goto-char (point-min))
      (let ((case-fold-search t))
        (re-search-forward (rx "<head" (or ">" (seq space (* (not ">")) ">"))) nil t))
      (insert "<base href=\"epub:\">")
      (emacsvox-eww--browse-with-reader
       (lambda ()
         (emacsvox-speak-load-directory-settings)
         (emacsvox-epub--remember-page epub element)
         (if position
             (emacsvox-eww--read-mark position)
           (emacsvox-epub--goto-fragment fragment)
           (emacsvox-speak--read-from-point 'epub)))
       nil t))))

(defun emacsvox-epub-browse-files (epub)
  "Browse list of HTML files in  EPub.
Useful if table of contents in toc.ncx is empty."
  (interactive
   (list
    (emacsvox-epub-make-epub
     (or
      (when-let* ((key (get-text-property (point) 'epub)))
        (emacsvox-epub-shell-unquote key))
      (read-file-name "EPub File: ")))))
  (emacsvox-epub--browse-files epub nil))

(defun emacsvox-epub--browse-files (epub position)
  "Open the file list of EPUB, restoring POSITION when present."
  (let ((files (emacsvox-epub-html epub)))
    (with-temp-buffer
      (insert "<base href=\"epub:\"><ol>\n")
      (cl-loop for f in files
               do
               (insert
                (format "<li><a href=\"%s\">%s</a></li>\n"
                        (url-hexify-string f) (xml-escape-string f t))))
      (insert "</ol>\n")
      (emacsvox-eww--browse-with-reader
       (lambda ()
         (emacsvox-epub--remember-page epub)
         (if position
             (emacsvox-eww--read-mark position)
           (let ((emacsvox-aural-module 'epub))
             (emacsvox-speak-buffer))))
       nil t))))

(defconst epub-toc-xsl (emacsvox-xslt-get "epub-toc.xsl")
  "XSL to process .ncx file.")

(defun emacsvox-epub--toc-available-p ()
  "Return non-nil if the processor for the contents page is available."
  (and emacsvox-xslt (executable-find emacsvox-xslt)))

(defun emacsvox-epub-browse-toc (epub)
  "Read the contents of EPUB or its chapter files when xsltproc is unavailable."
  (unless (emacsvox-epub-p epub) (error "Invalid epub"))
  (if (emacsvox-epub--toc-available-p)
      (emacsvox-epub-browse-content epub (emacsvox-epub-toc epub) nil epub-toc-xsl)
    (emacsvox-epub-browse-files epub)))

(defun emacsvox-epub--mark-location ()
  "Return the current book and page, without copying the book metadata.
A full book in the default order uses the original filename format.
A nil member in a page mark identifies the file list."
  (let ((book emacsvox-epub-this-epub))
    (cond
     ((stringp book)
      (let ((path (emacsvox-epub--filename book)))
        (if (plist-get eww-data :emacsvox-epub-use-ncx)
            (list :path path :use-ncx t)
          path)))
     ((and (emacsvox-epub-p book) (eq book (plist-get eww-data :emacsvox-epub))
           (plist-member eww-data :emacsvox-epub-member))
      (list :path (emacsvox-epub-path book)
            :member (plist-get eww-data :emacsvox-epub-member))))))

(defun emacsvox-epub--open-page-mark (location position)
  "Reopen the EPUB page at LOCATION and restore POSITION after rendering."
  (let* ((book (emacsvox-epub-make-epub (plist-get location :path)))
         (member (plist-get location :member))
         (toc (and member (equal member (emacsvox-epub-toc book)))))
    ;; The chapter list has different text and cannot restore this position.
    (when (and toc (not (emacsvox-epub--toc-available-p)))
      (user-error "This contents mark needs xsltproc"))
    (if member
        (emacsvox-epub--browse-member book member nil (and toc epub-toc-xsl) position)
      (emacsvox-epub--browse-files book position))))

(defun emacsvox-epub--resolve-member (epub path base)
  "Resolve URL PATH relative to directory BASE inside EPUB."
  (let* ((file-name-handler-alist nil)
         ;; Use a virtual root.  A leading tilde is part of the filename.
         (root (expand-file-name "/"))
         (name (string-remove-prefix
                root (expand-file-name (concat "./" path) (concat root base))))
         (decoded (decode-coding-string (url-unhex-string name) 'utf-8)))
    (if (or (equal decoded name) (member decoded (emacsvox-epub-ls epub)))
        decoded name)))

(defun emacsvox-epub--link-member (epub link)
  "Resolve LINK against the chapter displayed from EPUB."
  (let ((chapter (plist-get eww-data :emacsvox-epub-member))
        (path (car (url-path-and-query link))))
    (cond
     ((and chapter (string-empty-p path)) chapter)
     ((equal (url-type link) "epub")
      (emacsvox-epub--resolve-member
       epub path (and chapter (not (string-prefix-p "/" path))
                      (file-name-directory chapter))))
     (t
      ;; Older renderers use content IDs or file names relative to the TOC.
      (setq path (string-remove-prefix "/tmp/" path))
      (if (member path (emacsvox-epub-ls epub)) path
        (emacsvox-epub--resolve-member epub path (emacsvox-epub-base epub)))))))

(defun emacsvox-epub-url-executor (url)
  "Follow URL in the current EPUB or open a web link in the browser."
  (interactive "sURL: ")
  (unless emacsvox-epub-this-epub (error "Not an EPub document."))
  (let ((link (url-generic-parse-url url)))
    (if (member (url-type link) '("http" "https"))
        (browse-url url)
      (emacsvox-epub--browse-member
       emacsvox-epub-this-epub
       (emacsvox-epub--link-member emacsvox-epub-this-epub link)
       (url-target link)))))

;;;  Epub Mode:

(defun emacsvox-epub-format-author (name)
  "Format author name, abbreviating if needed."
  (setq name (emacsvox-epub--metadata-line name "Unknown"))
  (let ((len (length name))
        (fields nil))
    (cond
     ((< len 16))
     (t (setq  fields (split-string name))
        (let ((count (length fields))
              (result nil))
          (cond
           ((= 1 count))
           (t
            (setq result
                  (cl-loop for i from 0 to(- count 2)
                           collect
                           (upcase (aref  (nth i fields) 0))))
            (setq result
                  (mapconcat
                   #'(lambda (c) (format "%c" c))
                   result ". "))
            (setq name (format "%s. %s"
                               result
                               (nth (1- count) fields))))))))
    (propertize name 'face 'font-lock-type-face)))

(defun emacsvox-epub-insert-title-author (key epub)
  "Insert a formatted line of the bookshelf of the form Title --- Author."
  (let ((start (point)))
    (insert
     (format
      "%-59s %s\n"
      (propertize (emacsvox-epub--metadata-line
                   (emacsvox-epub-metadata-title epub) "Untitled")
                  'face 'italic)
      (emacsvox-epub-format-author (emacsvox-epub-metadata-author epub))))
    (put-text-property start (point) 'epub key)))

(defun emacsvox-epub-insert-author-title (key epub)
  "Insert a formatted line of the bookshelf of the form Author --- Title ."
  (let ((start (point)))
    (insert
     (format
      "%-19s %s\n"
      (emacsvox-epub-format-author (emacsvox-epub-metadata-author epub))
      (propertize (emacsvox-epub--metadata-line
                   (emacsvox-epub-metadata-title epub) "Untitled")
                  'face 'italic)))
    (put-text-property start (point) 'epub key)))

(defvar-local emacsvox-epub--author-first nil
  "Whether the displayed bookshelf starts each entry with the author.")

(defun emacsvox-epub--shelf-cue (icon occasion event)
  "Present ICON for a shelf command with OCCASION and EVENT."
  (emacsvox-aural-submit-actions
   :module 'epub :occasion occasion :facts (list :events (list event))
   :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))

(defun emacsvox-epub--shelf-selection ()
  "Keep the current file, then prefer a surviving book below it or above it."
  (when-let* ((key (get-text-property (point) 'epub)))
    (if (gethash key emacsvox-epub-db)
        key
      ;; A refresh can remove several consecutive entries.
      (cl-loop for backward in '(nil t)
               thereis
               (save-excursion
                 (cl-loop for row = (emacsvox-epub--adjacent-book backward)
                          while row
                          do (goto-char (prop-match-beginning row))
                          when (gethash (prop-match-value row) emacsvox-epub-db)
                          return (prop-match-value row)))))))

(defun emacsvox-epub-bookshelf-redraw (&optional author-first)
  "Redraw Bookshelf.
Optional interactive prefix arg author-first prints author at the
  left."
  (interactive "P")
  
  (let ((inhibit-read-only t)
        (selection (emacsvox-epub--shelf-selection))
        (formatter (if author-first
                       #'emacsvox-epub-insert-author-title
                     #'emacsvox-epub-insert-title-author)))
    (setq emacsvox-epub--author-first author-first)
    (erase-buffer)
    (maphash formatter emacsvox-epub-db)
    ;; `sort-lines' leaves the newlines behind.  Each newline carries the
    ;; filename used by Return and deletion at the end of that row.
    (goto-char (point-min))
    (sort-subr nil #'ignore
               (lambda ()
                 (goto-char (next-single-property-change (point) 'epub nil (point-max)))))
    (goto-char (point-min))
    (when-let* ((selection)
                (row (text-property-search-forward 'epub selection t)))
      (goto-char (prop-match-beginning row))))
  (when (ems-interactive-p 'emacsvox-epub-bookshelf-redraw)
    (emacsvox-epub--shelf-cue 'task-done 'notification 'refresh-completed)))

(defun emacsvox-epub--refresh-shelf (&optional delete-key)
  "Prepare the updated list before deleting the confirmed file DELETE-KEY."
  (unless (eq major-mode 'emacsvox-epub-mode)
    (error "Not in the EPub Bookshelf."))
  (emacsvox-epub--shelf-editor)
  (let* ((books (or (emacsvox-epub--saved-books) (copy-hash-table emacsvox-epub-db)))
         (before (when delete-key (copy-hash-table books))))
    (let ((emacsvox-epub-db books))
      (emacsvox-epub--update-books)
      (when delete-key
        (unless (gethash delete-key books)
          (user-error "Book missing from the shelf. Refresh the shelf"))
        (remhash delete-key books))
      ;; A failed save must leave both the book and the displayed rows intact.
      (emacsvox-epub-bookshelf-save)
      (when delete-key
        (condition-case err
            (delete-file (emacsvox-epub-shell-unquote delete-key))
          ((error quit)
           (let ((emacsvox-epub-db before))
             (emacsvox-epub-bookshelf-save))
           (signal (car err) (cdr err))))))
    (setq emacsvox-epub-db books)
    (emacsvox-epub-bookshelf-redraw emacsvox-epub--author-first)))

(defun emacsvox-epub-bookshelf-refresh ()
  "Reload the current shelf, remove missing books and redraw it.
Only the default shelf adds new books from the library directory."
  (interactive)
  (emacsvox-epub--refresh-shelf)
  (when (ems-interactive-p 'emacsvox-epub-bookshelf-refresh)
    (emacsvox-epub--shelf-cue 'task-done 'notification 'refresh-completed)))

(define-derived-mode emacsvox-epub-mode special-mode
  "EPub Bookshelf"
  "An EPub Front-end.
Letters do not insert themselves; instead, they are commands.
\\{emacsvox-epub-mode-map}"
  (setq buffer-undo-list  t)
  (setq header-line-format
        (propertize "EPub Bookshelf" 'face 'bold))
  (goto-char (point-min))
  (cd-absolute emacsvox-epub-library-directory)
  (emacsvox-epub-bookshelf-refresh))

(cl-declaim (special emacsvox-epub-mode-map))
(cl-loop
 for k in
 '(
   ("/" emacsvox-epub-calibre-results)
   ("O" emacsvox-epub-open-with-nov)
   ("A" emacsvox-epub-bookshelf-calibre-author)
   ("S" emacsvox-epub-bookshelf-calibre-search)
   ("T" emacsvox-epub-bookshelf-calibre-title)
   ("C" emacsvox-epub-gutenberg-catalog)
   ("G" emacsvox-epub-google)
   ("\C-a" emacsvox-epub-bookshelf-add-directory)
   ("\C-d" emacsvox-epub-bookshelf-remove-directory)
   ("\C-k" emacsvox-epub-delete)
   ("C-l" emacsvox-epub-bookshelf-redraw)
   ("\C-m" emacsvox-epub-eww)
   ("\C-o" emacsvox-epub-bookshelf-open-epub)
   ("\C-x\C-q" emacsvox-epub-bookshelf-refresh)
   ("\C-x\C-s" emacsvox-epub-bookshelf-save)
   ("M-s" emacsvox-epub-bookshelf-save)
   ("a" emacsvox-epub-bookshelf-add-epub)
   ("b" emacsvox-epub-bookshelf-open)
   ("c" emacsvox-epub-bookshelf-clear)
   ("d" emacsvox-epub-bookshelf-remove-this-book)
   ("e" emacsvox-epub-eww)
   ("f" emacsvox-epub-browse-files)
   ("g" emacsvox-epub-gutenberg-download)
   ("l" emacsvox-epub-locate-epubs)
   ("n" emacsvox-epub-next)
   ("o" emacsvox-epub-open)
   ("p" emacsvox-epub-previous)
   ("r" emacsvox-epub-bookshelf-rename)
   ("RET" emacsvox-epub-eww)
   )
 do
 (emacsvox-keymap-update emacsvox-epub-mode-map k))

;;;  Bookshelf Implementation:
(defcustom emacsvox-epub-bookshelf-directory
  (file-name-as-directory
   (expand-file-name "bsf" emacsvox-epub-library-directory))
  "Directory where we keep .bsf files defining various bookshelves."
  :type 'directory
  :group 'emacsvox-epub)

(defvar emacsvox-epub-db-file
  (expand-file-name ".bookshelf.bsf" emacsvox-epub-library-directory)
  "File for the current bookshelf.  The default holds the library list.")

(defvar-local emacsvox-epub--named-shelf nil
  "Name of the opened shelf, or nil for the library list.")

(defvar emacsvox-epub-db (make-hash-table :test  #'equal)
  "In memory cache of epub bookshelf.")

(cl-defstruct emacsvox-epub-metadata
  title
  author)

(defun emacsvox-epub-find-epubs-in-directory (directory)
  "Return a list of all epub files under directory dir."
  (split-string
   (emacsvox-epub--archive-output
    directory emacsvox-epub-find (expand-file-name directory)
    "-type" "f" "-name" "*.[Ee][Pp][Uu][Bb]" "-print0")
   "\0" t))

(defun emacsvox-epub--directory-books (directory &optional recursive)
  "List EPUB files in DIRECTORY, including subdirectories if RECURSIVE."
  (if recursive
      (emacsvox-epub-find-epubs-in-directory directory)
    (cl-remove-if-not #'file-regular-p
                      (directory-files directory t "\\.[Ee][Pp][Uu][Bb]\\'"))))

(defun emacsvox-epub--add-books (files shelf)
  "Read FILES before changing SHELF and return the number added."
  (let (books)
    (dolist (file files)
      (let ((key (shell-quote-argument file)))
        (unless (gethash key shelf)
          (let ((book (emacsvox-epub-make-epub file)))
            (push (cons key (make-emacsvox-epub-metadata
                             :title (emacsvox-epub-title book)
                             :author (emacsvox-epub-author book)))
                  books)))))
    ;; A broken archive must not leave earlier books waiting for a later save.
    (dolist (entry books)
      (puthash (car entry) (cdr entry) shelf))
    (length books)))

(defun emacsvox-epub--update-books ()
  "Drop missing files and return the number of new books."
  (let ((added (emacsvox-epub--add-books
                (unless emacsvox-epub--named-shelf
                  (emacsvox-epub--directory-books emacsvox-epub-library-directory))
                emacsvox-epub-db)))
    (cl-loop for key being the hash-keys of emacsvox-epub-db
             unless (file-exists-p (emacsvox-epub-shell-unquote key))
             do (remhash key emacsvox-epub-db))
    added))

(defun emacsvox-epub-bookshelf-update ()
  "Update bookshelf metadata."
  (emacsvox-epub--shelf-editor)
  (when (> (emacsvox-epub--update-books) 0)
    (emacsvox-epub-bookshelf-save)))

(defun emacsvox-epub--write-shelf (file generate)
  "Write the shelf prepared by GENERATE to FILE, reporting conflicts once."
  (require 'emacsvox-speak)
  (let ((inhibit-message t))
    (pcase (emacsvox--save-generated-settings file generate)
      ('unsaved-edits (user-error "Shelf has unsaved edits"))
      ('file-changed (user-error "Shelf changed on disk")))))

(defun emacsvox-epub-bookshelf-rename (name &optional overwrite)
  "Copy the current shelf to NAME without switching to the copy.
A prefix argument OVERWRITE replaces an existing copy."
  (interactive "sBookshelf Name: \nP")
  (let* ((filename (concat name ".bsf"))
         (target (expand-file-name filename emacsvox-epub-bookshelf-directory)))
    (when (file-equal-p emacsvox-epub-db-file target)
      (user-error "Already the current shelf"))
    (make-directory emacsvox-epub-bookshelf-directory t)
    (if (emacsvox-epub--shelf-editor target)
        (let ((source emacsvox-epub-db-file))
          (when (and (not overwrite) (file-exists-p target))
            (signal 'file-already-exists (list "File already exists" target)))
          (emacsvox-epub--write-shelf target (lambda () (insert-file-contents source))))
      ;; A failed copy must leave the previous list intact.
      (let ((temp (make-temp-file (expand-file-name ".shelf-" (file-name-directory target)))))
        (unwind-protect
            (progn
              (copy-file emacsvox-epub-db-file temp t)
              (rename-file temp target (and overwrite t)))
          (when (file-exists-p temp) (delete-file temp)))))
    (message "Copied current bookshelf to %s" filename)))

(defun emacsvox-epub--save-changes (books)
  "Replace the current shelf with BOOKS only after a successful save."
  (let ((emacsvox-epub-db books))
    (emacsvox-epub-bookshelf-save))
  (setq emacsvox-epub-db books)
  (emacsvox-epub-bookshelf-redraw emacsvox-epub--author-first))

(defun emacsvox-epub--shelf-result (books count operation interactivep)
  "Save BOOKS after COUNT changes for OPERATION and announce if INTERACTIVEP."
  (let* ((changed (> count 0))
         (calibre (eq operation 'calibre))
         (remove (eq operation 'remove))
         (text (cond
                (changed (format "%s %d %s" (if remove "Removed" "Added")
                                 count (if (= count 1) "book" "books")))
                (remove "No books removed")
                (t "No new books"))))
    (when changed
      (emacsvox-epub--save-changes books))
    (when (or changed interactivep calibre)
      (let ((emacsvox-speak-messages (and emacsvox-speak-messages
                                          (not interactivep) (not calibre))))
        (message "%s" text))
      (when interactivep
        (emacsvox-aural-submit
         text :module 'epub :occasion (if changed 'state-change 'inspection)
         :facts (append '(:role field :field-kind summary)
                        (when changed '(:events (operation-completed))))
         :interruption-policy (if tts-stop-immediately 'lane 'none)
         :compatibility-actions
         (when (and changed emacsvox-speak-messages (not calibre))
           (list (emacsvox-aural-compatibility-icon 'key)))))
      text)))

(defun emacsvox-epub-bookshelf-add-directory (directory &optional recursive)
  "Add EPubs found in specified directory to the bookshelf.
Interactive prefix arg searches recursively in directory."
  (interactive "DAdd books from Directory: \nP")
  
  (emacsvox-epub--shelf-editor)
  (let* ((books (copy-hash-table emacsvox-epub-db))
         (files (emacsvox-epub--directory-books directory recursive)))
    (emacsvox-epub--shelf-result
     books (emacsvox-epub--add-books files books)
     'add (ems-interactive-p 'emacsvox-epub-bookshelf-add-directory))))

(defun emacsvox-epub--add-to-shelf (file)
  "Add FILE, select its row in the sorted bookshelf and return the book."
  (let* ((book (emacsvox-epub-make-epub file))
         (books (copy-hash-table emacsvox-epub-db))
         (key (shell-quote-argument (emacsvox-epub-path book)))
         (title (emacsvox-epub-title book)))
    (emacsvox-epub--shelf-editor)
    (puthash key (make-emacsvox-epub-metadata
                  :title title :author (emacsvox-epub-author book))
             books)
    (emacsvox-epub--save-changes books)
    ;; A title can occur on another row or in an author's name.
    (goto-char (point-min))
    (let ((row (text-property-search-forward 'epub key t)))
      (goto-char (prop-match-beginning row))
      (if emacsvox-epub--author-first
          (end-of-line)
        (forward-char (length title))))
    book))

(defun emacsvox-epub--read-book (occasion &optional icon)
  "Read the selected book on OCCASION with its optional ICON."
  (emacsvox-aural-call-with-submission
   #'emacsvox-speak--present-physical-line
   :module 'epub :occasion occasion
   :facts (append '(:role field :field-kind summary)
                  (pcase occasion
                    ('navigation '(:events (focus-entered)))
                    ('state-change '(:events (operation-completed)))))
   :interruption-policy (if tts-stop-immediately 'lane 'none)
   :arguments (list nil (when icon (list (emacsvox-aural-compatibility-icon icon)))
                    (list 'epub-book (line-beginning-position)))))

(defun emacsvox-epub-bookshelf-add-epub (epub-file)
  "Add epub file to current bookshelf."
  (interactive "fAdd Book: ")
  (emacsvox-epub--add-to-shelf epub-file)
  (emacsvox-epub--read-book 'state-change))

(defun emacsvox-epub-bookshelf-open-epub (epub-file)
  "Open epub file and add it to current bookshelf."
  (interactive "fAdd Book: ")
  (emacsvox-epub-browse-toc (emacsvox-epub--add-to-shelf epub-file)))

(defun emacsvox-epub-bookshelf-remove-directory (directory &optional recursive)
  "Remove EPubs found in specified directory from the bookshelf.
Interactive prefix arg searches recursively in directory."
  (interactive "DRemove Directory: \nP")
  
  (emacsvox-epub--shelf-editor)
  (let ((books (copy-hash-table emacsvox-epub-db)) (updated 0))
    (dolist (file (emacsvox-epub--directory-books directory recursive))
      (let ((key (shell-quote-argument file)))
        (when (gethash key books)
          (cl-incf updated)
          (remhash key books))))
    (emacsvox-epub--shelf-result
     books updated 'remove (ems-interactive-p 'emacsvox-epub-bookshelf-remove-directory))))

(defun emacsvox-epub--after-removal (icon)
  "Present ICON and the new selection or the empty bookshelf."
  (if (get-text-property (point) 'epub)
      (emacsvox-epub--read-book 'state-change icon)
    (emacsvox-aural-submit
     "No books" :module 'epub :occasion 'inspection
     :facts '(:role field :field-kind summary :states (empty)
              :events (operation-completed))
     :interruption-policy (if tts-stop-immediately 'lane 'none)
     :compatibility-actions (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-epub-bookshelf-remove-this-book ()
  "Remove the book on current line from this bookshelf.
No book files are deleted."
  (interactive)
  (when-let* ((book (get-text-property (point) 'epub))
              ((gethash book emacsvox-epub-db)))
    (emacsvox-epub--shelf-editor)
    (let ((books (copy-hash-table emacsvox-epub-db)))
      (remhash book books)
      (emacsvox-epub--save-changes books))
    (emacsvox-epub--after-removal 'task-done)))

(defun emacsvox-epub-bookshelf-clear ()
  "Clear all books from bookshelf."
  (interactive)
  
  (when
      (or (not (called-interactively-p 'interactive))
          (y-or-n-p "Clear bookshelf?"))
    (emacsvox-epub--shelf-editor)
    (emacsvox-epub--save-changes (make-hash-table :test #'equal))
    (message "Cleared bookshelf.")))

(defun emacsvox-epub--shelf-editor (&optional file)
  "Return the buffer visiting FILE or the current shelf, refusing unsaved edits."
  (when-let* ((editor (find-buffer-visiting (or file emacsvox-epub-db-file))))
    (when (buffer-modified-p editor)
      (user-error "Shelf has unsaved edits"))
    editor))

(defun emacsvox-epub--read-shelf (file)
  "Read the saved bookshelf in FILE without disturbing a visiting buffer."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((books (condition-case nil
                     (read (current-buffer))
                   ((end-of-file invalid-read-syntax)
                    (user-error "Cannot read bookshelf %s" (file-name-nondirectory file))))))
      (skip-chars-forward " \t\r\n\f")
      (unless (and (hash-table-p books) (eobp))
        (user-error "Expected one bookshelf in %s" (file-name-nondirectory file)))
      (maphash
       (lambda (key book)
         (unless (and (stringp key) (emacsvox-epub-metadata-p book)
                      (stringp (or (emacsvox-epub-metadata-title book) ""))
                      (stringp (or (emacsvox-epub-metadata-author book) "")))
           (user-error "Invalid book in %s" (file-name-nondirectory file))))
       books)
      books)))

(defun emacsvox-epub-bookshelf-save ()
  "Save bookshelf metadata."
  (interactive)
  (emacsvox-epub--shelf-editor)
  (let ((books emacsvox-epub-db))
    (emacsvox-epub--write-shelf
     emacsvox-epub-db-file (lambda () (print books (current-buffer)))))
  (when (ems-interactive-p 'emacsvox-epub-bookshelf-save)
    (emacsvox-epub--shelf-cue 'save-object 'state-change 'operation-completed)))

(defun emacsvox-epub--saved-books ()
  "Return the current shelf from disk or nil for a new library."
  (when (or emacsvox-epub--named-shelf (file-exists-p emacsvox-epub-db-file))
    (emacsvox-epub--read-shelf emacsvox-epub-db-file)))

(defun emacsvox-epub-bookshelf-load ()
  "Load bookshelf metadata from disk."
  (interactive)
  (when-let* ((books (emacsvox-epub--saved-books)))
    (setq emacsvox-epub-db books)))

(defvar emacsvox-speak--header-leading-icon)

(defun emacsvox-epub--announce-shelf (reader)
  "Keep the opening sound with the shelf header read by READER."
  (let ((emacsvox-speak--header-leading-icon 'open-object))
    (emacsvox-aural-call-with-submission
     (if header-line-format reader
       (lambda () (emacsvox-speak--destination 'open-object)))
     :module 'epub :occasion 'navigation :facts '(:events (focus-entered))
     :lane 'notification :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
     :interruption-policy (if tts-stop-immediately 'lane 'none))))

(defun emacsvox-epub-bookshelf-open (bookshelf)
  "Open BOOKSHELF and save subsequent changes to that file."
  (interactive
   (list
    (read-file-name "BookShelf: "
                    (expand-file-name emacsvox-epub-bookshelf-directory)
                    nil t nil
                    #'(lambda (s) (string-match "\\.bsf\\'" s)))))
  
  (let* ((file (expand-file-name bookshelf))
         (books (emacsvox-epub--read-shelf file))
         (name (unless (file-equal-p file (default-value 'emacsvox-epub-db-file))
                 (file-name-base file))))
    ;; Keep the previous shelf and save target if the file cannot be displayed.
    (let ((emacsvox-epub-db books))
      (atomic-change-group (emacsvox-epub-bookshelf-redraw emacsvox-epub--author-first)))
    (setq-local emacsvox-epub-db books
                emacsvox-epub-db-file file)
    (setq emacsvox-epub--named-shelf name
          header-line-format
          (propertize (if name (format "EPub Bookshelf: %s" name) "EPub Bookshelf")
                      'face 'bold))
    (emacsvox-epub--announce-shelf #'emacsvox-speak-header-line)))

;;;  Interactive Commands:

(defvar emacsvox-epub-interaction-buffer "*EPub*"
  "Buffer for EPub interaction.")

;;;###autoload
(defun emacsvox-epub ()
  "EPub  Interaction.
When opened, displays a bookshelf consisting of  epubs found at the
root directory,see \\[emacsvox-epub-mode]"
  (interactive)
  (unless emacsvox-epub-unzip
    (error "Please install unzip."))
  (unless emacsvox-epub-zipinfo
    (error "Please install zipinfo. "))
  (let ((buffer (get-buffer emacsvox-epub-interaction-buffer)))
    (unless (buffer-live-p buffer)
      (with-current-buffer
          (get-buffer-create emacsvox-epub-interaction-buffer)
        (emacsvox-epub-mode)))
    (pop-to-buffer emacsvox-epub-interaction-buffer)
    (emacsvox-epub--announce-shelf #'emacsvox-speak-mode-line)))

(defun emacsvox-epub-open (epub-file)
  "Open specified Epub.
Use an ordinary filename from Lisp.  Legacy shell-quoted filenames
remain accepted when they do not name an existing literal file."
  (interactive
   (list
    (or
     (when-let* ((key (get-text-property (point) 'epub)))
       (emacsvox-epub-shell-unquote key))
     (read-file-name "EPub: " emacsvox-epub-library-directory))))
  (let ((e (emacsvox-epub-make-epub epub-file)))
    (emacsvox-epub-browse-toc e)))

(defvar-local epub-this-epub nil
  "EPub handle.")

(declare-function eww-update-header-line-format "eww" nil)
;;;###autoload
(defun emacsvox-epub-eww (epub-file &optional use-ncx)
  "Display entire book  using EWW from EPub.
Use content listed in toc.ncx  if prefix-arg use-ncx is true.
Default is to  use   the sorted list of html files
in the epub file."
  (interactive
   (list
    (or
     (when-let* ((key (get-text-property (point) 'epub)))
       (emacsvox-epub-shell-unquote key))
     (when (eq major-mode 'dired-mode) (dired-get-filename))
     (let ((completion-ignore-case t)
           (emacsvox-speak-messages nil)
           (read-file-name-completion-ignore-case t))
       (completing-read
        "Book: "
        (directory-files-recursively
         emacsvox-epub-library-directory
         "\\.epub$" 'include-dirs))))
    current-prefix-arg))
  (emacsvox-epub--open-book epub-file use-ncx nil))

(defun emacsvox-epub--follow-book-link ()
  "Follow an internal link in the rendered book and read its destination."
  (interactive nil eww-mode)
  (unless (and (emacsvox-epub-p epub-this-epub)
               (get-text-property (point) 'emacsvox-epub-member)
               (get-text-property (point) 'shr-url))
    (user-error "Not on a link."))
  (let* ((source (get-text-property (point) 'emacsvox-epub-member))
         (link (url-generic-parse-url (get-text-property (point) 'shr-url)))
         (path (car (url-path-and-query link)))
         (fragment (url-target link))
         (member (if (string-empty-p path) source
                   (emacsvox-epub--resolve-member
                    epub-this-epub path
                    (unless (string-prefix-p "/" path) (file-name-directory source)))))
         (chapter (save-excursion
                    (goto-char (point-min))
                    (text-property-search-forward 'emacsvox-epub-member member #'equal)))
         (destination
          (when chapter
            ;; A footnote ID can occur in several chapters.
            (save-excursion
              (save-restriction
                (narrow-to-region (prop-match-beginning chapter) (prop-match-end chapter))
                (goto-char (point-min))
                (if (and fragment (not (string-empty-p fragment)))
                    (emacsvox-epub--goto-fragment fragment)
                  (skip-chars-forward " \t\r\n")
                  (unless (eobp) (point))))))))
    (if destination
        (emacsvox-eww--read-mark destination)
      (emacsvox-aural-submit
       (if chapter "Section not found" "Chapter not in this view")
       :module 'epub :occasion 'navigation :facts '(:events (operation-failed))
       :interruption-policy (if tts-stop-immediately 'lane 'none)))))

(defvar emacsvox-epub--book-link-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'emacsvox-epub--follow-book-link)
    (define-key map [remap emacsvox-we-url-expand-and-execute]
                #'emacsvox-epub--follow-book-link)
    map)
  "Keys for links between locations in the same rendered book.")

(defun emacsvox-epub--insert-chapter (member dom)
  "Render DOM from MEMBER and keep internal links in the book."
  (let ((start (point)))
    (shr-insert-document (dom-by-tag dom 'body))
    (put-text-property start (point) 'emacsvox-epub-member member)
    (save-excursion
      (goto-char start)
      (while-let ((span (text-property-search-forward 'shr-url)))
        (let ((url (prop-match-value span)) (beg (prop-match-beginning span)))
          ;; Leave web links and other protocols to the original browser.
          (unless (or (string-prefix-p "//" url) (url-type (url-generic-parse-url url)))
            (put-text-property
             beg (prop-match-end span) 'keymap
             (make-composed-keymap emacsvox-epub--book-link-map
                                   (get-text-property beg 'keymap)))))))))

(defun emacsvox-epub--open-book (epub-file use-ncx position)
  "Open EPUB-FILE and restore POSITION when present.
With USE-NCX, read chapters in the order listed in the table of contents."
  (let* ((emacsvox-speak-messages nil)
         (epub-file (emacsvox-epub--filename epub-file))
         (directory (file-name-directory epub-file))
         (this-epub (emacsvox-epub-make-epub epub-file))
         (navs (emacsvox-epub-navs this-epub))
         (html (emacsvox-epub-html this-epub))
         (eww-epub (generate-new-buffer "Full Text EPub"))
         (dom nil)
         (inhibit-read-only t))
    (cl-loop
     for f in
     (if use-ncx navs html)
     do
     (setq dom (emacsvox-epub-dom-from-archive epub-file f))
     (with-current-buffer eww-epub
       (setq buffer-undo-list  t)
       (emacsvox-epub--insert-chapter f dom)))
    (with-current-buffer eww-epub
      (eww-mode)
      (setq
       emacsvox-epub-this-epub epub-file
       epub-this-epub this-epub
       default-directory directory)
      (emacsvox-speak-load-directory-settings directory)
      (rename-buffer
       (format
        "%s: %s"
        (emacsvox-epub-title this-epub) (emacsvox-epub-author this-epub))
       'unique)
      (setq eww-data (plist-put eww-data :emacsvox-epub-use-ncx (and use-ncx t)))
      (plist-put eww-data :author (emacsvox-epub-author this-epub))
      (plist-put eww-data :title (emacsvox-epub-title this-epub))
      (eww-update-header-line-format)
      (plist-put eww-data :source nil)
      (plist-put eww-data :dom nil)
      (when emacsvox-eww-post-hook
        (emacsvox-eww-run-post-process-hook))
      (goto-char (point-min)))
    (prog1 (switch-to-buffer eww-epub)
      (if position
          (emacsvox-eww--read-mark position)
        (let ((emacsvox-aural-submission-module 'epub))
          (emacsvox-speak--destination 'open-object))))))

(defvar emacsvox-epub-google-search-template
  (concat  "http://books.google.com/books/feeds/volumes?"
           "min-viewability=full&epub=epub&q=%s")
  "REST  end-point for performing Google Books Search
to find Epubs  having full viewability.")

(defun emacsvox-epub-google (query)
  "Search for Epubs from Google Books."
  (interactive "sGoogle Books Query: ")
  
  (emacsvox-feeds-atom-display
   (format emacsvox-epub-google-search-template
           (url-hexify-string query))))

(defun emacsvox-epub--adjacent-book (backward)
  "Find the next book, or the previous one if BACKWARD, without moving."
  (save-excursion
    (if backward
        (text-property-search-backward 'epub nil nil t)
      (text-property-search-forward 'epub nil nil t))))

(defun emacsvox-epub--move-book (count)
  "Move COUNT books, or review the current book if COUNT is zero."
  (let ((remaining (abs count)) (backward (< count 0)) match)
    (while (and (> remaining 0)
                (setq match (emacsvox-epub--adjacent-book backward)))
      (goto-char (prop-match-beginning match))
      (cl-decf remaining))
    (cond
     ((and (zerop remaining) (get-text-property (point) 'epub))
      (if (zerop count)
          (emacsvox-epub--read-book 'inspection)
        (emacsvox-epub--read-book 'navigation 'select-object)))
     (t
      ;; End of buffer is one line below the last entry.
      (when (and (eobp) (setq match (emacsvox-epub--adjacent-book t)))
        (goto-char (prop-match-beginning match)))
      (let ((book (get-text-property (point) 'epub)))
        (emacsvox-aural-submit
         (if book
             (propertize (if backward "First book" "Last book")
                         emacsvox-aural-object-property
                         (list 'epub-book (line-beginning-position)))
           "No books")
         :module 'epub :occasion 'navigation
         :facts (append '(:role field :field-kind summary :events (operation-failed))
                        (unless book '(:states (empty))))
         :interruption-policy (if tts-stop-immediately 'lane 'none)))))))

(defun emacsvox-epub-next ()
  "Move to the next book and read its entry.
A prefix gives the number of books to move.  Zero reviews the current book."
  (interactive)
  (emacsvox-epub--move-book
   (if (ems-interactive-p 'emacsvox-epub-next) (prefix-numeric-value current-prefix-arg) 1)))

(defun emacsvox-epub-previous ()
  "Move to the previous book and read its entry.
A prefix gives the number of books to move.  Zero reviews the current book."
  (interactive)
  (emacsvox-epub--move-book
   (if (ems-interactive-p 'emacsvox-epub-previous)
       (- (prefix-numeric-value current-prefix-arg))
     -1)))

(defun emacsvox-epub-delete ()
  "Delete EPub under point."
  (interactive)
  (let* ((key (or (get-text-property (point) 'epub)
                  (user-error "No EPub under point.")))
         (file (emacsvox-epub-shell-unquote key)))
    (when (y-or-n-p (format "Delete %s" file))
      (emacsvox-epub--refresh-shelf key)
      (emacsvox-epub--after-removal 'delete-object))))

;;;  Gutenberg Hookup:

;; Offline Catalog:
;; http://www.gutenberg.org/wiki/Gutenberg:Offline_Catalogs
;;; Goal:
;; Snapshot catalog, enable local searches, and pull desired book to local cache
;; using appropriate recipe.
;; http://www.gutenberg.org/ebooks/<bookid>.epub.?noimages?
(defcustom emacsvox-epub-gutenberg-mirror
  "http://www.gutenberg.org/ebooks/"
  "Base URL  for Gutenberg mirror."
  :type 'string
  :group 'emacsvox-epub)

(defcustom emacsvox-epub-gutenberg-suffix ".epub.noimages"
  "Suffix of book type we retrieve."
  :type 'string
  :group 'emacsvox-epub)

(defun emacsvox-epub-gutenberg-download-uri (book-id)
  "Return URL  for downloading Gutenberg EBook."
  (format "%s%s%s"
          emacsvox-epub-gutenberg-mirror
          book-id
          emacsvox-epub-gutenberg-suffix))

(defun emacsvox-epub-gutenberg-browse-uri (book-id)
  "Return URL  for browsing Gutenberg EBook."
  (format "%s%s"
          emacsvox-epub-gutenberg-mirror book-id))

(defun emacsvox-epub-gutenberg-download (book-id &optional download)
  "Open web page for specified book.
Place download url for epub in kill ring.
With interactive prefix arg `download', download the epub."
  (interactive
   (list (read-from-minibuffer "Book-Id:")
         current-prefix-arg))
  (let ((file
         (expand-file-name
          (format "%s%s" book-id emacsvox-epub-gutenberg-suffix)
          emacsvox-epub-library-directory))
        (browse (emacsvox-epub-gutenberg-browse-uri book-id))
        (url (emacsvox-epub-gutenberg-download-uri book-id)))
    (cond
     ((file-exists-p file)
      (browse-url browse)
      (message "Book available locally as %s" file))
     (t (kill-new   url)
        (browse-url browse)
        (when download
          (shell-command
           (format"%s -O %s '%s'"
                  emacsvox-epub-wget file url))
          (message "Downloaded content to %s" file))))))

(defvar emacsvox-epub-gutenberg-catalog-url
  "http://www.gutenberg.org/dirs/GUTINDEX.ALL"
  "URL to Gutenberg index.")

(defvar emacsvox-epub-gutenberg-cat
  (expand-file-name "catalog/GUTINDEX.ALL" emacsvox-epub-library-directory)
  "Local filename of catalog.")

(defun emacsvox-epub-gutenberg-catalog (&optional refresh)
  "Open Gutenberg catalog.
Fetch if needed, or if refresh is T."
  (interactive "P")
  (unless emacsvox-epub-wget
    (error "Please install wget. "))
  (unless
      (file-exists-p (file-name-directory emacsvox-epub-gutenberg-cat))
    (make-directory
     (file-name-directory emacsvox-epub-gutenberg-cat) 'parents))
  (when (or refresh
            (not (file-exists-p emacsvox-epub-gutenberg-cat)))
    (call-process
     emacsvox-epub-wget
     nil nil nil
     "-O"
     emacsvox-epub-gutenberg-cat
     emacsvox-epub-gutenberg-catalog-url))
  (view-file-other-window emacsvox-epub-gutenberg-cat)
  (emacsvox-icon 'task-done))

;;;  Calibre Hookup:

;; Inspired by https://github.com/whacked/calibre-mode.git

(defcustom emacsvox-epub-calibre-root-dir
  (expand-file-name "calibre" emacsvox-epub-library-directory)
  "Root of Calibre library."
  :type 'directory
  :group 'emacsvox-epub)

(defconst emacsvox-epub-sqlite (executable-find "sqlite3")
  "Path to sqlite3.")

(defvar emacsvox-epub--initial-calibre-db
  (expand-file-name "metadata.db" emacsvox-epub-calibre-root-dir)
  "Original default path, shared with the database variable until you set it.")

(defvar emacsvox-epub-calibre-db emacsvox-epub--initial-calibre-db
  "Calibre database file.
By default, searches use metadata.db in the current Calibre library.
Set this to a file name to use that database across library changes.")

;; Record returned by queries:

(cl-defstruct emacsvox-epub-calibre-record
  ;; "b.title,  b.author_sort, b.path,  d.format"
  title author  path format)

;; Helper: Construct query
(defun emacsvox-epub-calibre-build-query (where &optional limit)
  "Build a Calibre query as SQL statement.
Argument  `where' is a simple SQL where clause."
  (concat
   "select "
   "b.title,  b.author_sort, b.path,  d.format"
   " from data as d "
   "left outer join books as b on d.book = b.id "
   " where "
   where
   (when limit (format "limit %s" limit))))

(defun emacsvox-epub--calibre-pattern (pattern)
  "Quote apostrophes in PATTERN, retaining the usual LIKE wildcards."
  (replace-regexp-in-string "'" "''" (downcase pattern) t t))

(defun emacsvox-epub-calibre-query (pattern)
  "Return  search query matching `pattern'.
Searches for matches in both  Title and Author."
  (emacsvox-epub-calibre-build-query
   (format
    "lower(b.author_sort) LIKE '%%%s%%' OR lower(b.title) LIKE '%%%s%%' "
    (emacsvox-epub--calibre-pattern pattern)
    (emacsvox-epub--calibre-pattern pattern))))

(defun emacsvox-epub-calibre-title-query (pattern)
  "Return title search query matching `pattern'."
  (emacsvox-epub-calibre-build-query
   (format "lower(b.title) like '%%%s%%' "
           (emacsvox-epub--calibre-pattern pattern))))

(defun emacsvox-epub-calibre-author-query (pattern)
  "Return author search query matching `pattern'."
  (emacsvox-epub-calibre-build-query
   (format "lower(b.author_sort) like '%%%s%%' "
           (emacsvox-epub--calibre-pattern pattern))))

(defun emacsvox-epub-calibre-get-results (query)
  "Execute query against Calibre DB, and return parsed results."
  (let ((sqlite (or (and emacsvox-epub-sqlite
                         (file-executable-p emacsvox-epub-sqlite)
                         emacsvox-epub-sqlite)
                    (executable-find "sqlite3")))
        ;; A separately assigned path may name the same file as the
        ;; original default.  Only the original object follows the library.
        (database (if (eq emacsvox-epub-calibre-db emacsvox-epub--initial-calibre-db)
                      (expand-file-name "metadata.db" emacsvox-epub-calibre-root-dir)
                    (expand-file-name emacsvox-epub-calibre-db)))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix)
        results)
    (unless sqlite (user-error "SQLite is unavailable"))
    (with-temp-buffer
      ;; Keep the library path and query separate.  SQLite normally
      ;; creates a new database if the requested file does not exist.
      (unless (and (file-regular-p database)
                   (file-readable-p database)
                   (equal 0 (call-process sqlite nil '(t nil) nil
                                          "-batch" "-readonly" "-noheader" "-ascii"
                                          database query)))
        (user-error "Cannot read Calibre database"))
      ;; SQLite's ASCII mode uses record and unit separators.  Titles
      ;; can contain newlines and the literal text @@.
      (dolist (row (split-string (buffer-string) "\036" t))
        (pcase (split-string row "\037" nil)
          (`(,title ,author ,path ,format)
           (push (make-emacsvox-epub-calibre-record
                  :title title :author author :path path :format format)
                 results))
          (_ (user-error "Cannot read Calibre database")))))
    results))

;;;  Add  to bookshelf using calibre search:

(defvar emacsvox-epub-calibre-results nil
  "Results from most recent Calibre search.")

(defvar emacsvox-epub--calibre-results-origin nil
  "The last imported results paired with their absolute library directory.")

(defun emacsvox-epub--calibre-import (query interactivep)
  "Import the books matching QUERY and announce the result if INTERACTIVEP."
  (unless (eq major-mode 'emacsvox-epub-mode)
    (error "Not in an Emacsvox Epub Bookshelf."))
  (let ((root (expand-file-name emacsvox-epub-calibre-root-dir))
        (results (emacsvox-epub-calibre-get-results query)))
    (unless results
      (setq emacsvox-epub-calibre-results nil
            emacsvox-epub--calibre-results-origin nil)
      (error "No results found, check query."))
    (emacsvox-epub--shelf-editor)
    ;; Each format has a result row, often in the same book directory.
    (let* ((directories
            (delete-dups
             (mapcar (lambda (row)
                       (expand-file-name (emacsvox-epub-calibre-record-path row) root))
                     results)))
           (files (cl-mapcan #'emacsvox-epub--directory-books directories))
           (books (copy-hash-table emacsvox-epub-db))
           (added (emacsvox-epub--add-books (delete-dups files) books)))
      (prog1 (emacsvox-epub--shelf-result books added 'calibre interactivep)
        (setq emacsvox-epub-calibre-results results
              emacsvox-epub--calibre-results-origin (cons results root))))))

(defun emacsvox-epub-bookshelf-calibre-search (pattern)
  "Add results of an title/author search to current bookshelf."
  (interactive "sSearch For: ")
  (emacsvox-epub--calibre-import
   (emacsvox-epub-calibre-query pattern)
   (ems-interactive-p 'emacsvox-epub-bookshelf-calibre-search)))

(defun emacsvox-epub-bookshelf-calibre-author (pattern)
  "Add results of an author search to current bookshelf."
  (interactive "sAuthor: ")
  (emacsvox-epub--calibre-import
   (emacsvox-epub-calibre-author-query pattern)
   (ems-interactive-p 'emacsvox-epub-bookshelf-calibre-author)))

(defun emacsvox-epub-bookshelf-calibre-title (pattern)
  "Add results of an title search to current bookshelf."
  (interactive "sTitle: ")
  (emacsvox-epub--calibre-import
   (emacsvox-epub-calibre-title-query pattern)
   (ems-interactive-p 'emacsvox-epub-bookshelf-calibre-title)))

(define-derived-mode emacsvox-calibre-mode special-mode
  "Calibre Interaction On The Emacsvox Audio Desktop"
  "A Calibre Front-end.
Letters do not insert themselves; instead, they are commands.
\\<emacsvox-calibre-mode-map>
\\{emacsvox-calibre-mode-map}"
  (setq buffer-undo-list  t)
  (setq header-line-format
        (propertize "Calibre Results" 'face 'bold))
  (goto-char (point-min))
  (cd-absolute emacsvox-epub-library-directory))

(defun emacsvox-epub-calibre-dired-at-point ()
  "Open directory containing current result."
  (interactive)
  (unless (eq major-mode 'emacsvox-calibre-mode)
    (error "Not in a Calibre Results buffer"))
  (let ((path (get-text-property (point) 'path)))
    (unless path (error "No valid result here"))
    (dired (expand-file-name path emacsvox-epub-calibre-root-dir))
    (emacsvox-aural-call-with-submission
     #'emacsvox-speak--destination :arguments '(open-object)
     :module 'epub :occasion 'navigation :facts '(:events (focus-entered)))))

(cl-declaim (special emacsvox-calibre-mode-map))
(define-key emacsvox-calibre-mode-map "\C-m"
            'emacsvox-epub-calibre-dired-at-point)

(defvar emacsvox-epub--calibre-buffer nil
  "Last Calibre results buffer and its character modification tick.")

(defun emacsvox-epub-calibre-results ()
  "Show most recent Calibre search results."
  (interactive)
  (if (null emacsvox-epub-calibre-results)
      (emacsvox-aural-submit
       "No Calibre results" :module 'epub :occasion 'inspection
       :facts '(:role field :field-kind summary :states (empty))
       :interruption-policy (if tts-stop-immediately 'lane 'none))
    (let ((buffer (emacsvox-eww--listing-buffer
                   emacsvox-epub--calibre-buffer "*Calibre Results*" 'emacsvox-calibre-mode))
          (root (if (eq emacsvox-epub-calibre-results
                        (car emacsvox-epub--calibre-results-origin))
                    (cdr emacsvox-epub--calibre-results-origin)
                  (expand-file-name emacsvox-epub-calibre-root-dir))))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert "Calibre Results\n\n")
          (dolist (row emacsvox-epub-calibre-results)
            (let ((start (point)))
              (insert (emacsvox-epub--metadata-line
                       (emacsvox-epub-calibre-record-title row) "Untitled")
                      "\t" (emacsvox-epub--metadata-line
                            (emacsvox-epub-calibre-record-author row) "Unknown")
                      "\t" (emacsvox-epub-calibre-record-format row) "\n")
              (put-text-property
               start (point) 'path
               (expand-file-name (emacsvox-epub-calibre-record-path row) root))))
          (set-buffer-modified-p nil)
          (setq emacsvox-epub--calibre-buffer
                (cons buffer (buffer-chars-modified-tick)))
          (emacsvox-calibre-mode)))
      ;; Reusing a window can restore its old position in this buffer.
      (switch-to-buffer buffer)
      (goto-char (point-min))
      (forward-line 2)
      (emacsvox-epub--read-book 'navigation 'open-object))))

;;;  Locate epub using Locate:
(defun emacsvox-epub-locate-epubs (pattern)
  "Locate epub files using locate."  (interactive "sSearch Pattern: ")
  
  (let ((locate-make-command-line #'(lambda (s) (list locate-command "-i" s))))
    (locate-with-filter pattern "\\.epub\\'")))

;;;  nov Integration:

(defun emacsvox-epub-open-with-nov ()
  "Open ebook at point in nov-mode."
  (interactive)
  (cl-assert (eq major-mode 'emacsvox-epub-mode)  nil  "Buffer is not
in emacsvox-epub-mode")
  (let ((epub (emacsvox-epub-shell-unquote (get-text-property (point) 'epub))))
    (cl-assert epub nil "No epub  at point.")
    (cl-assert (file-exists-p epub) nil "File does not exist")
    (unless (locate-library "nov") nil "Package nov is  not installed.")
    (funcall-interactively #'find-file epub)))

(provide 'emacsvox-epub)

;;; emacsvox-epub.el ends here
