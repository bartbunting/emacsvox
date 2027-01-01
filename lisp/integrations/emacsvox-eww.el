;;; emacsvox-eww.el --- Speech-enable EWW Browser  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop eww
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

;; EWW == Emacs Web Browser
;;
;; EWW is a light-weight Web browser built into Emacs starting with
;; Emacs-24.4 . This module speech-enables EWW.
;;
;; It implements additional interactive commands for navigating the
;; DOM. It also provides a set of filters for interactively filtering
;; the DOM by various attributes such as id, class and role.
;; Finally, this module updates EWW's built-in key-bindings with
;; Emacsvox conveniences --- for a complete list of key-bindings,
;;invoke  command @code{describe-bindings} in an @code{EWW} buffer by
;;pressing @kbd{C-h b}.

;; @subsection Structured Navigation
;;
;; These commands move through section headers as defined in HTML.
;; @table @kbd
;; @item       1
;; @command{emacsvox-eww-next-h1}
;; Move to next @code{H1} heading.
;; @item       2
;; @command{emacsvox-eww-next-h2}
;; Move to next @code{H2} heading.
;; @item       3
;; @command{emacsvox-eww-next-h3}
;; Move to next @code{H3} heading.
;; @item       4
;; @command{emacsvox-eww-next-h4}
;; Move to next @code{H4} heading.
;; @item       .
;; @command{emacsvox-eww-next-h}
;; Move to next heading. (@code{H1}...@code{H4}).
;; @item       M-1
;; @command{emacsvox-eww-previous-h1}
;; Move to previous @code{H1} heading.
;; @item       M-2
;; @command{emacsvox-eww-previous-h2}
;; Move to previous @code{H2} heading.
;; @item       M-3
;; @command{emacsvox-eww-previous-h3}
;; Move to previous @code{H3} heading.
;; @item       M-4
;; @command{emacsvox-eww-previous-h4}
;; Move to previous @code{H4} heading.
;; @item  ,
;; @command{emacsvox-eww-previous-h}
;; Move to previous heading (@code{H1}...@code{H4}).
;; @end table
;;
;; This next set of DOM commands enable navigating by HTML elements.
;; @table @kbd
;; @item       M-SPC
;; @command{emacsvox-eww-speak-this-element}
;; Speak contents of current element.
;; @item       J
;; @command{emacsvox-eww-next-element-like-this}
;; Jump to next element that is the same as the one under point.
;; If there are multiple HTML elements under point,
;; prompts for element-name using completion.
;; @item       K
;; @command{emacsvox-eww-previous-element-like-this}
;; Jump to previous element that is the same as the one under point.
;; If there are multiple HTML elements under point,
;; prompts for element-name using completion.
;; @item  N
;; @command{emacsvox-eww-next-element-from-history}
;; Jump to next element based on  previous J/K command history.
;; @item       P
;; @command{emacsvox-eww-previous-element-from-history}
;; Jump to previous element based on  previous J/K history.
;; @item       O
;; @command{emacsvox-eww-previous-li}
;; Jump to previous list item.
;; @item       o
;; @command{emacsvox-eww-next-li}
;; Jump to next list item.
;; @item       T
;; @command{emacsvox-eww-previous-table}
;; Jump to previous table in page.
;; @item  t
;; @command{emacsvox-eww-next-table}
;; Jump to next table.
;; @item       [
;;             @command{emacsvox-eww-previous-p}
;;             Jump to previous paragraph.
;;             @item  ]
;; @command{emacsvox-eww-next-p}
;; Jump to next paragraph.
;; @item       b
;; @command{shr-previous-link}
;; Jump to previous link.
;; @item  f
;; @command{shr-next-link}
;; Jump to next link.
;; @item  n
;; @command{emacsvox-eww-next-element}
;; Jump to next element.
;; @item       p
;; @command{emacsvox-eww-previous-element}
;; Jump to previous element.
;; @item       s
;; @command{eww-readable}
;; Use EWW's built-in readable tool.
;; @item :
;; @command{emacsvox-eww-tags-at-point}
;; Display  currently active HTML tags at point.
;; @end table
;;

;; @subsection Filtering Content Using The DOM
;; These commands use EWW's HTML DOM to display different filtered
;; views of the Web page.
;; With an interactive prefix argument, these commands prompt for a
;; list of filters.
;; Command @command{emacsvox-eww-restore} bound to @kbd{DEL} can be used
;; to restore the previous view.
;;
;; @table @kbd
;; @item  A
;; @command{eww-view-dom-having-attribute}
;; Display DOM nodes having specified attribute. Valid attributes
;; are available via completion.
;; @item       C
;; @command{eww-view-dom-having-class}
;; Display DOM nodes having specified class. Valid classes
;; are available via completion.
;; @item  E
;; @command{eww-view-dom-having-elements}
;; Display specified elements from the Dom. Valid element names
;; are available via completion.
;; @item  I
;; @command{eww-view-dom-having-id}
;; Display DOM nodes having specified ID. Valid id values
;; are available via completion.

;; @item  M
;; @command{eww-view-dom-element-having-text}
;; lines containing pattern. Useful to filter down RSS feeds.
;; @item  R
;; @command{eww-view-dom-having-role}
;; Display DOM nodes having specified role. Valid roles
;; are available via completion.
;; @item       M-a
;; @command{eww-view-dom-not-having-attribute}
;; Filter out DOM nodes having specified attribute. Valid attribute values
;; are available via completion.
;; @item       M-c
;; @command{eww-view-dom-not-having-class}
;; Filter out DOM nodes having specified class. Valid class values
;; are available via completion.
;; @item       M-e
;; @command{eww-view-dom-not-having-elements}
;; Filter out  specified element DOM nodes. Valid element names
;; are available via completion.
;; @item       M-i
;; @command{eww-view-dom-not-having-id}
;; Dfilter out Display DOM nodes having specified ID. Valid id values
;; are available via completion.
;; @item       M-r
;; @command{eww-view-dom-not-having-role}
;; Filter out  DOM nodes having specified role. Valid role values
;; are available via completion.
;; @end table
;; @subsection Diving Into (Focusing) On Specific Content
;;
;; Contrast this with filtering described in the previous section.
;; There, we discussed commands that @strong{filter} the DOM to render
;; specific types of elements. For HTML as spoken on the Web, there
;; is a separate use-case that is helpful as a dual to filtering,
;; namely, displaying a specific portion of a page, typically the
;; contents of a @code{div} element.
;; These elements often appear many times on a page, and can be
;; deeply nested, making it difficult to focus on the relevant
;; content on the page, e.g. news sites.
;; Use @kbd{C-d} to focus on the innermost @code{div} at point.
;; The section opens in the same EWW buffer.  Use @kbd{DEL} or
;; @kbd{l} to return to the previous view.
;; Long-term users of Emacsvox who still remember Emacs-W3 will
;; recognize this as the @strong{focus} command implemented by
;; Emacsvox for W3.
;; @subsection Updated  Commands For Following  Links

;; These key-bindings are available when point is on a link. They
;; enable context-specific actions for following links, e.g., to play
;; media streams, or to open various feed-types such as @code{ATOM},
;; @code{RSS}, or @code{OPML}.
;;
;;
;; @table @kbd
;; @item k
;; @command{shr-copy-url}
;; Copy URL under point to the kill-ring.
;; @item ;
;; @command{emacsvox-eww-play-media-at-point}
;; Play media URL under point using @code{emacs-m-player}.
;; Handles URL fragment as time-stamp where we resume; use @kbd{J} in
;; M-Player to jump to that offset.
;; @item u
;; @command{emacsvox-eww-url-to-register}
;;Accumulate url under point to register@code{u}.
;; Sample use-cases include building up a playlist of links in the
;; right sort order after a YT search.
;; @item x
;; @command{emacsvox-feeds-select-feed}
;; Display link under point as an @code{ATOM}, @code{OPML} or @code{RSS} feed.
;; @item y
;; @command{empv-play}
;; Play link -under point as a Youtube stream.
;; @end table
;;
;; @subsection Table Browsing

;; Summary Of Keyboard Commands:
;; @itemize
;; @item @kbd{M-<left>} emacsvox-eww-table-previous-cell@MDash{}
;; Speak previous cell.
;; @item @kbd{M-<right>} emacsvox-eww-table-next-cell @MDash{}
;; Speak previous cell.
;; @item @kbd{M-<up>} emacsvox-eww-table-previous-row @MDash{}
;; Speak cell above.
;; @item @kbd{M-<down>} emacsvox-eww-table-next-row @MDash{}
;; Speak  cell below.
;; @item @kbd{M-.} emacsvox-eww-table-speak-cell @MDash{}
;; Speak current cell.
;; @item @kbd{M-,} emacsvox-eww-table-speak-dimensions @MDash{}
;; Speak number of rows and columns.
;; @item @kbd{C-t} emacsvox-eww-table-data @MDash{}
;; Browse this table in Emacsvox's Table UI
;;  @MDash{} @xref{emacsvox-table-ui}.
;; @end itemize

;; Emacsvox EWW supports table navigation via keys @kbd{M-.},
;; @kbd{M-LEFT} and @kbd{M-RIGHT}, to speak the current, previous and
;; next table cell respectively. The latter commands also move to the
;; cell being spoken.  You can get a sense of the table's size via
;; @kbd{M-,} which speaks the number of rows and cells in the
;; table. This works for plain tables, not nested tables; for nested
;; tables, first have then @strong{unnested} using one of the XSLT
;; transforms like @code{sort-tables}.

;; @subsection Miscellaneous Commands

;; @table @kbd
;; @item ;
;;  @command{emacsvox-eww-play-audio/video}
;; When on an audio element, plays audio under point.
;; @item  C-RET
;; @command {emacsvox-eww-fillin-field}
;; When on an input field, insert  username/password information
;; accessed via auth-source.
;; @item '
;; @command{emacsvox-speak-rest-of-buffer}
;; Speak rest of current Web page starting from point.
;; @item *
;; @command{eww-add-bookmark}
;; Bookmark current Web page.
;; @item = @command{tts-toggle-punctuation-mode}
;; Toggle punctuation mode.
;; @item ?
;; @command{emacsvox-google-similar-to-this-page}
;; Google similarity search.
;; @item C-t
;; @item G @command{emacsvox-google-command}
;; Prefix key to invoke Google-specific commands.
;; @item L
;; @command{emacsvox-eww-links-rel}
;; Display any related links discovered via the document's @code{meta} tag.
;; @item Q
;; @command{emacsvox-kill-buffer-quietly}
;; Delete this buffer.
;; @item V
;; @command{eww-view-source}
;; Display Web page source.
;; @item e
;; @command{emacsvox-we-xsl-map}
;; Prefix key for invoking XSLT-based filters.
;; @item k
;; @command{eww-copy-page-url}
;; Copy page URL to kill-ring.
;; @end table
;;
;; In addition, see commands in
;; @xref{emacsvox-google},  for Google-Search specific commands, many of
;; which are available via prefix-key @kbd{G}.

;; @subsection Filtering Content Using XSLT And XPath

;; @table @kbd
;; @item C-c
;; @command{emacsvox-we-junk-by-class-list}
;; Prompts for list of class-names with completion,
;; and filters out matching elements.
;; @item C-f
;; @command{emacsvox-we-count-matches}
;; Prompts for XPath expression, and returns count of matching elements.
;; @item C-p
;; @command{emacsvox-we-xpath-junk-and-follow}
;; Follows link under point, and displays that page
;; after filtering by a specified XPath expression.
;; @item C-t
;; @command{emacsvox-we-count-tables}
;; Display a count of tables in the page.
;; @item C-x
;; @command{emacsvox-we-count-nested-tables}
;; Counts nested tables.
;; @item C
;; @command{emacsvox-we-extract-by-class-list}
;; Prompts for a list of class-names, and displays matching elements.
;; @item D
;; @command{emacsvox-we-junk-by-class-list}
;; Filters out elements  having specified class attributes.
;; @item I
;; @command{emacsvox-we-extract-by-id-list}
;; Extracts elements by specified list of ID values.
;; @item M
;; @command{emacsvox-we-extract-tables-by-match-list}
;; Extracts tables that match specified selection pattern.
;; @item P
;; @command{emacsvox-we-follow-and-extract-main}
;; Follows link under point, and extracts readable content,
;; by default, this is all paragraphs and headings.
;; @item S
;; @command{emacsvox-we-style-filter}
;; Filters content by style attribute.
;; @item T
;; @command{emacsvox-we-extract-tables-by-position-list}
;; Extracts tables by their position on the page.
;; @item X
;; @command{emacsvox-we-extract-nested-table-list}
;; Extracts nested tables.
;; @item a
;; @command{emacsvox-we-xslt-apply}
;; Prompt for and apply specified XSLT transform to current page.
;; @item b
;; @command{emacsvox-we-follow-and-filter-by-id}
;; Follow link under point, and filter by specified id value.
;; @item c
;; @command{emacsvox-we-extract-by-class}
;; Extracts elements by class.
;; @item d
;; @command{emacsvox-we-junk-by-class}
;; Filters out elements having specified class value.
;; @item e
;; @command{emacsvox-we-url-expand-and-execute}
;; Follow link under point, but pass the result to a custom executor.
;; Availability of special executors for link under point is indicated
;; by auditory icon @strong{item} instead of @strong{button}
;; You can then experiment by pressing @code{RET} or @code {e e}.
;; Special executors are available for Reddit Links, Wikipedia Links etc.
;; @item f
;; @command{emacsvox-we-xslt-filter}
;; Apply a specified XSLT filter (XPath) to current page.
;; @item i
;; @command{emacsvox-we-extract-by-id}
;; Extract elements by id value.
;; @item j
;; @command{emacsvox-we-xslt-junk}
;; Filter out elements matching specified pattern.
;; @item k
;; @command{emacsvox-we-toggle-xsl-keep-result}
;; Debugging tool  --- retains the  HTML source after XSLT.
;; @item m
;; @command{emacsvox-we-extract-table-by-match}
;; Extract matching table.
;; @item p
;; @command{emacsvox-we-xpath-follow-and-filter}
;; Follow link under point, and filter results by a specified XPath filter.
;; @item r
;; @command{emacsvox-we-extract-by-role}
;; Extract elements by specified role value.
;; @item s
;; @command{emacsvox-we-xslt-select}
;; Select default XSLT transform that is applied before rendering the page.
;; @item t
;; @command{emacsvox-we-extract-table-by-position}
;; Extracts tables by their position on the page.
;; @item u
;; @command{emacsvox-we-extract-matching-urls}
;; Display matching links on the page.
;; @item v
;; @command{emacsvox-we-class-follow-and-filter-link}
;; Follow link under point, and filter by specified class value.
;; @item w
;; @command{emacsvox-we-extract-by-property}
;; Extract element using a combination of DOM attributes.
;; @item x
;; @command{emacsvox-we-extract-nested-table}
;; Extract a nested table using a match-list.
;; @item y
;; @command{emacsvox-we-class-follow-and-filter}
;; Follow link under point and filter by class values.
;; @end table
;; @subsection EWW And EBooks On The Emacsvox Audio Desktop
;; Modules emacsvox-epub and emacsvox-bookshare provide EBook
;; front-ends to EPub-2 and Daisy EBooks. Both modules now use EWW to
;; render these EBooks. Module emacsvox-eww provides a simple
;; bookmarking facility --- called eww-marks (to avoid confusion with
;; EWW's Web Bookmarks). When reading an EBook, you can use @code{m}
;; to create an EWW-mark at that position. These marks are
;; automatically saved across Emacs sessions. To open a previously
;; created eww-mark, use command @code{emacsvox-eww-open-mark} bound
;; to @code{C-x r e}. This command reads a eww-mark name with
;; completion. Use this command with an interactive prefix arg to
;; delete a previously created eww-mark.
;;
;; @subsection Extracting Readable Content
;; By default, EWW includes a  simple @strong{readability} filter,
;; @code {eww-readable}   bound to @code{s}.
;; Emacsvox extends this facility with
;; @code{rdrview[ -- see @url{https://github.com/eafer/rdrview }]},
;; a command-line tool that extracts page contents using a
;; @strong{simplified view} filter that mirrors the implementation in Firefox.

;; You can use Emacsvox commands @code{emacsvox-eww-rdr- follow}
;; and @code{emacsvox-eww-rdr-reload} both bound to @code{S}  with
;; variable levels of success on various Web sites.
;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-bookshare-this-book)
(defvar emacsvox-eww-autospeak)
(defvar emacsvox-eww-cache-updated)
(defvar emacsvox-eww-el-cache)
(defvar emacsvox-eww-el-nav-history)
(defvar emacsvox-eww-filter-renderers)
(defvar emacsvox-eww-marks)
(defvar emacsvox-eww-pre-process-hook)
(defvar emacsvox-eww-post-hook)
(defvar emacsvox-feeds--post-hook)
(defvar emacsvox-feeds--reload-target)
(defvar emacsvox-eww-rename-buffer)
(defvar emacsvox-last-message)
(defvar emacsvox-speak--header-leading-icon)
(defvar emacsvox-we-xsl-p)
(defvar emacsvox-we-xsl-transform)
(defvar ems--large-text-size)
(defvar eww-class-cache)
(defvar eww-id-cache)
(defvar eww-itemprop-cache)
(defvar eww-property-cache)
(defvar eww-role-cache)
(defvar outline-search-function)

;;  Required modules:

(eval-when-compile (require 'cl-lib))
(eval-when-compile(require 'subr-x))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-editing)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'eww  )
(require 'text-property-search)
(require 'emacsvox-shr)
(require 'emacsvox-table)
(require 'dom)
(require 'dom-addons)
(require 'emacsvox-we)
(require 'emacsvox-google)
(require 'empv "empv" 'no-error)
(declare-function emacsvox-empv-play-url "emacsvox-empv" (url))
(declare-function emacsvox-epub--open-book "emacsvox-epub" (epub-file use-ncx position))
(declare-function emacsvox-speak--buffer "emacsvox-speak" (arg &optional icon))
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function emacsvox-epub--filename "emacsvox-epub" (file))
(declare-function emacsvox-epub--mark-location "emacsvox-epub" ())
(declare-function emacsvox-epub--open-page-mark "emacsvox-epub" (location position))
(declare-function
 emacsvox-m-player "emacsvox-m-player" (resource &optional play-list))
(declare-function emacsvox-m-player-url "emacsvox-m-player" (url &optional playlist-p))
(declare-function emacsvox-table-ui--display "emacsvox-table-ui" (table name source))
(declare-function emacsvox-url-template-get "emacsvox-url-template" (key))
(declare-function emacsvox-url-template-open "emacsvox-url-template" (ut))

;;; Appease Emacs-30:

(declare-function iimage-recenter "iimage" (&optional arg))

;;;  Helpers:

;;;###autoload
(defsubst emacsvox-eww-browser-check ()
  "Browser check"
  (cl-assert  (eq major-mode 'eww-mode) t (error "Not in EWW")))

;; Return URL under point or URL read from minibuffer.

;; Generate functions emacsvox-eww-current-title and friends:

(cl-loop
 for name in
 '(title  source url dom)
 do
 (eval
  `(defun
       ,(intern (format "emacsvox-eww-current-%s" name)) ()
     , (format "Return eww-current-%s." name)
     
     (plist-get eww-data
                ,(intern (format ":%s" name)))))
 (eval
  `(defun
       ,(intern (format "emacsvox-eww-set-%s" name)) (value)
     , (format "Set eww-current-%s." name)
     (cl-assert (boundp 'eww-data) nil "Not a EWW rendered page.")
     (plist-put eww-data
                ,(intern (format ":%s" name))
                value))))

;;;  Declare generated functions:

(declare-function emacsvox-eww-current-dom "emacsvox-eww" nil)
(declare-function emacsvox-eww-current-title "emacsvox-eww" nil)
(declare-function emacsvox-eww-set-dom "emacsvox-eww" (dom))
(declare-function emacsvox-eww-set-url "emacsvox-eww" (url))
(declare-function emacsvox-eww-set-title "emacsvox-eww" (title))

;;;  Setup EWW Initialization:

(defvar emacsvox-eww-url-at-point
  #'(lambda ()
      (ems-with-messages-silenced
       (let ((url (shr-url-at-point nil)))
         (cond
          ((and url ;;; google  Result
                (stringp url)
                (string-prefix-p (emacsvox-google-result-url-prefix) url))
           (emacsvox-google-canonicalize-result-url url))
          ((and url (stringp url))url)
          (t (error "No URL under point."))))))
  "EWW Url At point that also handle google specialities.")

(add-hook
 'eww-mode-hook
 #'(lambda ()
     
     (outline-minor-mode)
     (emacsvox-pronounce-toggle-dictionaries t)))

(defun emacsvox-eww-shr-outline-toggle ()
  "Toggle between shr and native outliner."
  (interactive)
  
  (cond
   (outline-search-function             ;turn off emacs 30 version:
    (setq-local outline-regexp "^ *[•0-9]+\\.? "
                outline-level 'outline-level
                outline-search-function nil)
    (emacsvox-icon 'off)
    (message "Turned off SHR specific outliner"))
   (t                                   ; Turn on emacs 30 version:
    (setq outline-regexp nil
          outline-level 'shr-outline-level
          outline-search-function 'shr-outline-search)
    (emacsvox-icon 'on)
    (message "Turned on SHR specific outliner"))))

(defvar emacsvox-eww-masquerade t
  "Masquerade flag")

(defun emacsvox-eww-masquerade ()
  "Toggle masquerade."
  (interactive)
  
  (setq emacsvox-eww-masquerade (not emacsvox-eww-masquerade))
  (message "Turned %s masquerade"
           (if emacsvox-eww-masquerade "on" "off"))
  (emacsvox-icon (if emacsvox-eww-masquerade 'on 'off)))

(defvar  emacsvox-eww-masquerade-as
  (format "User-Agent: %s\r\n"
          "Mozilla/5.0 (X11; Linux x86_64) \
AppleWebKit/537.36 (KHTML, like Gecko) \
Chrome/117.0.0.0 \
Safari/537.36"
          )
  "User Agent string sent when masquerading.")

(defun emacsvox--advice-url-http-user-agent-string-filter-return (_)
  "Return the configured EWW user-agent header."
  (if emacsvox-eww-masquerade
      emacsvox-eww-masquerade-as
    "User-Agent: URL/Emacs \r\n"))

(advice-add
 'url-http-user-agent-string :filter-return
 #'emacsvox--advice-url-http-user-agent-string-filter-return
 '((name . emacsvox)))

(defcustom emacsvox-eww-inhibit-images nil
  "Turn this on to avoid rendering images."
  :type 'boolean

  :group 'emacsvox)

(declare-function emacsvox-feeds-feed-display
                  "emacsvox-feeds" (feed-url style &optional speak))

(defun emacsvox-eww-setup ()
  "Setup keymaps etc."
  (setq eww-header-line-format "%t ")
  (emacsvox-pronounce-augment 'eww-mode emacsvox-pronounce-xml-ns)
  (emacsvox-pronounce-add-dictionary-entry
   'eww-mode
   emacsvox-pronounce-rfc-3339-datetime-pattern
   (cons 're-search-forward 'emacsvox-speak-decode-rfc-3339-datetime))
  ;; turn off images on request
  (setq shr-inhibit-images emacsvox-eww-inhibit-images)
  ;; remove "I" "o" from eww-link-keymap
  (cl-loop
   for c in
   '("I" "o")
   do
   (keymap-unset eww-link-keymap c 'remove))
  (define-key eww-text-map  [C-return] 'emacsvox-eww-fillin-field)
  (define-key eww-link-keymap  "S" 'emacsvox-eww-rdr-follow)
  (define-key eww-link-keymap  "u" 'emacsvox-eww-url-to-register)
  (define-key eww-link-keymap  "!" 'emacsvox-eww-shell-cmd-on-url-at-point)
  (define-key eww-link-keymap  "k" 'shr-copy-url)
  (define-key eww-link-keymap ";" 'emacsvox-m-player-url)
  (define-key eww-link-keymap "Y" 'emacsvox-eww-yt-dl)
  (define-key eww-link-keymap "x" 'emacsvox-feeds-select-feed)
  (define-key eww-link-keymap  "y" 'emacsvox-empv-play-url)
  (dolist (binding '(("C-M-<up>" . emacsvox-eww--table-cell-up)
                     ("C-M-<down>" . emacsvox-eww--table-cell-down)))
    (define-key eww-mode-map (kbd (car binding))
                `(menu-item "" ,(cdr binding) :filter
                            ,(lambda (command)
                               (and (emacsvox-shr--table-snapshot) command)))))
  (cl-loop
   for binding  in
   '(

     ( "0" emacsvox-eww-shr-outline-toggle)
     ("'" emacsvox-speak-rest-of-buffer)
     ("*" eww-add-bookmark)
     ("," emacsvox-eww-previous-h)
     ("." emacsvox-eww-next-h)
     ("/" tts-toggle-punctuation-mode)
     ("1" emacsvox-eww-next-h1)
     ("2" emacsvox-eww-next-h2)
     ("3" emacsvox-eww-next-h3)
     ("4" emacsvox-eww-next-h4)
     (":" emacsvox-eww-tags-at-point)
     (";" emacsvox-eww-next-audio/video)
     ("?" emacsvox-google-similar-to-this-page)
     ("A" eww-view-dom-having-attribute)
     ("C" eww-view-dom-having-class)
     ("C-d" emacsvox-eww-dive-into-div)
     ("C-e" emacsvox-keymap)
     ("C-t" emacsvox-eww-table-data)
     ("DEL" emacsvox-eww-restore)
     ("E" eww-view-dom-having-elements)
     ("G" emacsvox-google-command)
     ("I" eww-view-dom-having-id)
     ("J" emacsvox-eww-next-element-like-this)
     ("K" emacsvox-eww-previous-element-like-this)
     ("L" emacsvox-eww-links-rel)
     ("M" eww-view-dom-element-having-text)
     ("M-," emacsvox-eww-table-speak-dimensions)
     ("M-." emacsvox-eww-table-speak-cell)
     ("M-0" emacsvox-eww-previous-h)
     ("M-1" emacsvox-eww-previous-h1)
     ("M-2" emacsvox-eww-previous-h2)
     ("M-3" emacsvox-eww-previous-h3)
     ("M-4" emacsvox-eww-previous-h4)
     ("M-;" emacsvox-eww-previous-audio/video)
     ("M-<down>"  emacsvox-eww-table-next-row)
     ("M-<left>" emacsvox-eww-table-previous-cell)
     ("M-<right>"  emacsvox-eww-table-next-cell)
     ("M-<up>"  emacsvox-eww-table-previous-row)
     ("M-SPC" emacsvox-eww-speak-this-element)
     ("M-a" eww-view-dom-not-having-attribute)
     ("M-c" eww-view-dom-not-having-class)
     ("M-e" eww-view-dom-not-having-elements)
     ("M-i" eww-view-dom-not-having-id)
     ("M-o" org-eww-copy-for-org-mode)
     ("M-r" eww-view-dom-not-having-role)
     ("N" emacsvox-eww-next-element-from-history)
     ("O" emacsvox-eww-previous-li)
     ("P" emacsvox-eww-previous-element-from-history)
     ("Q" emacsvox-kill-buffer-quietly)
     ("R" eww-view-dom-having-role)
     ("S" emacsvox-eww-rdr-reload)
     ("T" emacsvox-eww-previous-table)
     ("V" eww-view-source)
     ("[" emacsvox-eww-previous-p)
     ("\"" emacsvox-eww-reading-settings)
     ("]" emacsvox-eww-next-p)
     ("b" shr-previous-link)
     ("c" emacsvox-eww-browse-chrome)
     ("e" emacsvox-we-xsl-map)
     ("f" shr-next-link)
     ("k" eww-copy-page-url)
     ("m" emacsvox-eww-add-mark)
     ("n" emacsvox-eww-next-element)
     ("o" emacsvox-eww-next-li)
     ("p" emacsvox-eww-previous-element)
     ("s" eww-readable)
     ("t" emacsvox-eww-next-table)
     )
   do
   (emacsvox-keymap-update eww-mode-map binding)))

;;; play media:

(defun emacsvox-eww-play-media-at-point (&optional  playlist-p)
  "Play media url under point.
Interprets url-fragment identifier #nnn as time-offset in
seconds.   Optional
interactive prefix arg `playlist-p' treats link as a playlist.  A
second interactive prefix arg adds mplayer option
-allow-dangerous-playlist-parsing"
  (interactive "P")
  (let ((url (browse-url-url-at-point)))
    (cl-assert (stringp url) t "No URL under point." )
    (kill-new url)
    (cl-pushnew                         ; strip #target
     (cl-first (split-string url "#"))
     emacsvox-m-player-media-history :test #'string=)
    (message " Playing url under point")
    (emacsvox-m-player-url url playlist-p)))

;;;  Inline Helpers:

(defun emacsvox-eww-prepare-eww ()
  "Ensure that we are in an EWW buffer."
  
  (unless (eq major-mode 'eww-mode) (error "Not in EWW buffer."))
  (unless (emacsvox-eww-current-dom) (error "No DOM!"))
  (unless emacsvox-eww-cache-updated
    (eww-update-cache (emacsvox-eww-current-dom))))

(defun emacsvox-eww-post-render-actions ()
  "Post-render actions."
  (emacsvox-eww-prepare-eww))

;;;  Viewing Page metadata: meta, links

(defun emacsvox-eww-links-rel ()
  "Display Link tags of type rel.  Web pages for which alternate links
are available are cued by an auditory icon on the header line."
  (interactive)
  (emacsvox-eww-prepare-eww)
  (let ((alt (dom-alternate-links (emacsvox-eww-current-dom)))
        (base (eww-current-url)))
    (cond
     ((null alt) (message "No alternate links."))
     (t
      (bury-buffer)
      (with-temp-buffer
        (insert "<ol>\n")
        (cl-loop
         for a in alt do
         (insert "<li>")
         (insert
          (format
           "<a href='%s'>%s</a>\n"
           (shr-expand-url (dom-attr a 'href) base)
           (or
            (dom-attr a 'title)
            (dom-attr a 'type)
            (dom-attr a 'media)
            (shr-expand-url (dom-attr a 'href) base))))
         (insert "</li>\n"))
        (insert "</ol>\n")
        (emacsvox-eww-autospeak)
        (browse-url-of-buffer))))))

;;;  Map Faces To Voices:

(voice-setup-add-map
 '(
   (shr-code  voice-monotone)
   (shr-sup  voice-animate)
   (shr-abbreviation  voice-bolden-extra)
   (shr-h1 heading-1)
   (shr-h2 heading-2)
   (shr-h3 heading-3)
   (shr-h4 heading-4)
   (shr-h5 heading-5)
   (shr-h6 heading-6)
   (eww-invalid-certificate  voice-lighten-extra)
   (eww-valid-certificate voice-bolden)
   (eww-form-submit voice-animate)
   (eww-form-checkbox voice-monotone-extra)
   (eww-form-select voice-animate)
   (eww-form-text voice-lighten)
   (eww-form-file voice-smoothen)
   (eww-form-textarea voice-brighten)
   (shr-selected-link  voice-animate)
   (shr-strike-through voice-annotate)))

;;;  Advice Interactive Commands:

(defconst emacsvox-eww--related-commands
  '(eww-up-url eww-top-url eww-next-url eww-previous-url
    eww-bookmark-browse eww-next-bookmark eww-previous-bookmark)
  "Commands that open a related page through the render hook.")

(defvar-local emacsvox-eww--opening-page nil
  "Pair of the pending page and its navigation cue.")

(defun emacsvox-eww--navigation-icon (command)
  "Return the existing destination cue for COMMAND."
  (pcase command
    ((or 'eww-next-bookmark 'eww-previous-bookmark) 'select-object)
    ('eww-follow-link 'button)
    (_ 'open-object)))

(defun emacsvox-eww--announce-page (icon &optional untitled)
  "Announce the destination with ICON and the page tone when UNTITLED."
  (let ((emacsvox-speak--header-leading-icon
         (if untitled (list 'eww-page icon) icon)))
    (emacsvox-aural-call-with-submission
     #'emacsvox-speak-header-line
     :facts '(:events (focus-entered)) :module 'eww :occasion 'navigation
     :lane 'notification :delivery-policy (if tts-stop-immediately 'urgent 'ordered)
     :interruption-policy (if tts-stop-immediately 'lane 'none))))

(cl-loop
 for target in
 (append emacsvox-eww--related-commands '(eww-back-url eww-forward-url eww-history-browse))
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Announce a restored page or wait for its title after retrieval."
       (when (ems-interactive-p ',target)
         (if (or (memq ',target emacsvox-eww--related-commands)
                 (and eww-data (eq eww-data emacsvox-eww--reload-page)))
             (setq emacsvox-eww--opening-page
                   (cons eww-data (emacsvox-eww--navigation-icon ',target)))
           (emacsvox-eww--announce-page 'open-object))))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defvar-local emacsvox-eww-style nil
  "Record if we applied an  xsl style in this buffer.")

(defvar-local emacsvox-eww-feed nil
  "Record if this eww buffer is displaying a feed.")

(defun emacsvox-eww--restore-feed ()
  "Use the feed style saved with this page, clearing it on other pages."
  (setq emacsvox-eww-style (plist-get eww-data :emacsvox-feed-style)
        emacsvox-eww-feed (and emacsvox-eww-style t)))

(defvar-local emacsvox-eww-url-template nil
  "Record if this eww buffer is displaying a url-template.")

(defvar emacsvox-eww--reload-actions nil
  "Reading settings to restore on the requested template page.")

;; Check cache if URL already open, otherwise cache.

(defun emacsvox-eww--restore-reading-settings
    (rate punctuation-override)
  "Restore RATE and explicit PUNCTUATION-OVERRIDE after EWW reconstruction."
  (if punctuation-override
      (tts-set-punctuations punctuation-override)
    (tts-apply-punctuation-mode-policy))
  (tts-set-rate rate))

(defun emacsvox-eww--queue-reading-settings-restore
    (rate punctuation-override)
  "Restore RATE and PUNCTUATION-OVERRIDE after the next EWW render."
  (add-hook 'emacsvox-eww-post-hook #'emacsvox-eww-post-render-actions)
  (add-hook
   'emacsvox-eww-post-hook
   (apply-partially
    #'emacsvox-eww--restore-reading-settings
    rate punctuation-override)
   'at-end))

(defvar-local emacsvox-eww--reload-page nil
  "Page awaiting a reload in this buffer.")

(defun emacsvox--advice-eww-reload-around (original &rest arguments)
  "Reload EWW while preserving feed, template, and speech settings.
If the buffer displays a feed or URL template, reconstruct it and retain its
speech rate and any explicit punctuation override."
  (cond
   ((and (not (car arguments)) (eww-current-url) emacsvox-eww-feed emacsvox-eww-style)
    (let
        ((r tts-speech-rate) (u (eww-current-url))
         (s emacsvox-eww-style)
         (p tts-punctuation-mode-override))
      (let ((emacsvox-eww-post-hook nil))
        (emacsvox-eww--queue-reading-settings-restore r p)
        (let ((emacsvox-feeds--post-hook emacsvox-eww-post-hook)
              (emacsvox-feeds--reload-target (current-buffer)))
          (emacsvox-feeds-feed-display u s 'speak)))))
   ((and (not (car arguments)) (eww-current-url) emacsvox-eww-url-template)
    (let ((n emacsvox-eww-url-template)
          (r tts-speech-rate)
          (p tts-punctuation-mode-override)
          (emacsvox-eww-post-hook nil))
      (emacsvox-eww--queue-reading-settings-restore r p)
      (let ((emacsvox-eww--reload-actions emacsvox-eww-post-hook)
            (emacsvox-eww-post-hook nil))
        (emacsvox-url-template-open (emacsvox-url-template-get n)))))
   (t
    ;; A local redraw never runs the render hook.  An ordinary reload
    ;; can finish later, after another buffer has opened a different page.
    (let ((page (unless (car arguments) eww-data)) completed)
      (when page (setq emacsvox-eww--reload-page page))
      (unwind-protect
          (prog1 (apply original arguments)
            (setq completed t)
            (emacsvox-icon 'eww-page))
        (when (and page (not completed) (eq page emacsvox-eww--reload-page))
          (setq emacsvox-eww--reload-page nil)))))))

(advice-add
 'eww-reload :around #'emacsvox--advice-eww-reload-around
 '((name . emacsvox-reload-wrapper)))

(defun emacsvox-eww--preserve-draft (arguments)
  "Ask EWW for a fresh page if its default name belongs to another buffer.
Keep the source data buffer in ARGUMENTS when rendering local HTML."
  (let ((default (get-buffer "*eww*")))
    (if (and (not (cadr arguments)) default
             (not (eq major-mode 'eww-mode))
             (with-current-buffer default
               (or buffer-file-name (not (eq major-mode 'eww-mode)))))
        (cons (car arguments) (cons t (cddr arguments)))
      arguments)))

(advice-add 'eww :filter-args #'emacsvox-eww--preserve-draft
            '((name . emacsvox-eww-preserve-draft)))

(cl-loop
 for target in
 '(eww eww-open-in-new-buffer eww-reload eww-open-file)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue after an interactive EWW open operation."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'open-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defvar emacsvox-eww-rename-buffer t
  "Result buffer is renamed to document title.")

(defvar-local emacsvox-eww--automatic-name nil
  "The last buffer name assigned by Emacsvox for an EWW page.")

(defun emacsvox-eww-after-render-hook ()
  "Setup Emacsvox for rendered buffer. "
  (emacsvox-eww--restore-feed)
  (emacsvox-google--restore-search)
  (setq emacsvox-eww-url-template (plist-get eww-data :emacsvox-url-template))
  (emacsvox-eww--clear-filter-choices)
  (let ((title (emacsvox-eww-current-title))
        (reload (and eww-data (eq eww-data emacsvox-eww--reload-page)))
        ;; Inline rendering runs before the command's after advice.  Later
        ;; callbacks can only claim the page that the command opened.
        (opening (let ((command ems--interactive-fn-name))
                   (or (and (eq (current-buffer) (window-buffer))
                            (or (memq command emacsvox-eww--related-commands)
                                (eq command 'eww-follow-link))
                            (ems-interactive-p command)
                            (emacsvox-eww--navigation-icon command))
                       (and eww-data (eq eww-data (car emacsvox-eww--opening-page))
                            (cdr emacsvox-eww--opening-page)))))
        (alt (dom-alternate-links (emacsvox-eww-current-dom)))
        untitled)
    (setq emacsvox-eww--reload-page nil
          emacsvox-eww--opening-page nil)
    (when (zerop (length title))
      ;; The reload command already supplies this tone.
      (setq title "U" untitled (not reload)))
    (when emacsvox-eww-rename-buffer
      (setq emacsvox-eww--automatic-name (rename-buffer title 'unique)
            eww-data (plist-put eww-data :emacsvox-buffer-title title)))
    (when (and alt (stringp header-line-format) (length> header-line-format 0))
      (put-text-property 0 1 'auditory-icon 'mark-object header-line-format))
    (emacsvox-speak-voice-annotate-paragraphs)
    (when (and reload (emacsvox-eww-current-dom))
      (emacsvox-eww-post-render-actions))
    (cond
     (emacsvox-eww-post-hook
      (when untitled (emacsvox-icon 'eww-page))
      (when opening (emacsvox-icon opening))
      (emacsvox-eww-run-post-process-hook))
     (opening (emacsvox-eww--announce-page opening untitled))
     ((not reload)
      (let ((emacsvox-speak--header-leading-icon
             (if untitled 'eww-page emacsvox-speak--header-leading-icon)))
        (emacsvox-speak-header-line))))))

(add-hook 'eww-after-render-hook 'emacsvox-eww-after-render-hook)

(cl-loop
 for (target icon) in
 '((eww-beginning-of-text large-movement)
   (eww-end-of-text mark-object)
   (eww-bookmark-yank yank-object))
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue after an interactive EWW field or bookmark operation."
       (when (ems-interactive-p ',target)
         (emacsvox-icon ',icon)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-eww-add-bookmark-after (&rest _)
  "Cue the new bookmark only when EWW added the current URL."
  (when (and (ems-interactive-p 'eww-add-bookmark)
             eww-bookmarks
             (equal (plist-get eww-data :url) (plist-get (car eww-bookmarks) :url)))
    (emacsvox-icon 'mark-object)))

(advice-add 'eww-add-bookmark :after #'emacsvox--advice-eww-add-bookmark-after
            '((name . emacsvox)))

(defun emacsvox--advice-eww-bookmark-kill-around (original &rest arguments)
  "Cue a deletion only if ORIGINAL removed a bookmark from EWW's list.
A row can disappear from an old display while the bookmark remains."
  (if (not (ems-interactive-p 'eww-bookmark-kill))
      (apply original arguments)
    (let ((count (length eww-bookmarks)))
      (prog1 (apply original arguments)
        (when (< (length eww-bookmarks) count)
          (emacsvox-icon 'delete-object))))))

(advice-add 'eww-bookmark-kill :around #'emacsvox--advice-eww-bookmark-kill-around
            '((name . emacsvox)))

(cl-loop
 for target in
 '(eww-list-bookmarks eww-list-histories)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Read the first entry in the displayed EWW list."
       (when (ems-interactive-p ',target)
         (emacsvox-eww--saved-row)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;; Emacs 31 exits EWW through `quit-window'; `eww-quit' no longer exists.

(defun emacsvox--advice-eww-submit-after (&rest _)
  "Cue an interactive form submission after dispatch."
  (when (ems-interactive-p 'eww-submit)
    (emacsvox-icon 'button)))

(advice-add 'eww-submit :after #'emacsvox--advice-eww-submit-after
            '((name . emacsvox)))

(defun emacsvox-eww--control-value (input)
  "Return the selection or boolean checked state of INPUT."
  (if (member (plist-get input :type) '("checkbox" "radio"))
      (and (plist-get input :checked) t)
    (plist-get input :value)))

(defun emacsvox-eww--event-property (event property)
  "Return PROPERTY at the click in EVENT or at point for a key."
  (let* ((click (and event (mouse-event-p event) (event-start event)))
         (window (and click (posn-window click)))
         (pos (if click (posn-point click) (point))))
    (and (integer-or-marker-p pos)
         (get-text-property pos property (when (window-live-p window) (window-buffer window))))))

(defun emacsvox-eww--change-control (original arguments)
  "Run ORIGINAL with ARGUMENTS and read the control only if it changed."
  (let* ((input (emacsvox-eww--event-property (car arguments) 'eww-form))
         (before (emacsvox-eww--control-value input)))
    (prog1 (apply original arguments)
      (when (and input (not (equal before (emacsvox-eww--control-value input))))
        ;; A radio change can redraw several fields and move point.
        (when-let* ((start (text-property-any (point-min) (point-max) 'eww-form input)))
          (emacsvox-shr--speak-control start 'button))))))

(cl-loop
 for target in '(eww-change-select eww-toggle-checkbox)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original &rest arguments)
       "Read the result of an interactive EWW form change."
       (if (ems-interactive-p ',target)
           (emacsvox-eww--change-control original arguments)
         (apply original arguments)))
     (advice-add ',target :around #',function '((name . emacsvox))))))
(defun emacsvox-eww--link-destination (buffer page tick)
  "Report where the link from BUFFER, PAGE and modification TICK led."
  (let* ((url (plist-get eww-data :url))
         (target (and (eq buffer (current-buffer))
                      (= tick (buffer-chars-modified-tick))
                      (not (eq page eww-data))
                      url (plist-get page :url)
                      (eww-same-page-p url (plist-get page :url))
                      (url-target (url-generic-parse-url url)))))
    (cond
     (target
      ;; Emacs 30 resets the page even for a fragment jump.  Keep the
      ;; original DOM for subsequent structural navigation as Emacs 31 does.
      (when (and (plist-get page :dom) (not (plist-get eww-data :dom)))
        (setq eww-data (plist-put (copy-sequence page) :url url)))
      (when (or (member target (get-text-property (point) 'shr-target-id))
                (and (equal target "top") (bobp)))
        (emacsvox-aural-call-with-submission
         #'emacsvox-speak--present-physical-line
         :module 'eww :occasion 'navigation :facts '(:events (focus-entered))
         :interruption-policy (if tts-stop-immediately 'lane 'none)
         :arguments (list nil (list (emacsvox-aural-compatibility-icon 'button))
                          (list 'eww 'position (point))))))
     ((and (derived-mode-p 'eww-mode) url (not (eq page eww-data))
           (not (emacsvox-eww-current-dom)))
      (setq emacsvox-eww--opening-page (cons eww-data 'button)))
     (t (emacsvox-icon 'button)))))

(defun emacsvox--advice-eww-follow-link-around (original &rest arguments)
  "Call ORIGINAL or offer the configured custom URL executor."
  (let ((emacsvox-eww-masquerade t)
        (url (and (eq ems--interactive-fn-name 'eww-follow-link)
                  (emacsvox-eww--event-property (cadr arguments) 'shr-url))))
    (cond
     ((not url) (apply original arguments))
     ((and (functionp emacsvox-we-url-executor)
           (y-or-n-p "Use custom executor? "))
      (ems-interactive-p 'eww-follow-link)
      (prog1 (funcall emacsvox-we-url-executor url)
        (emacsvox-icon 'button)))
     (t
      (let ((buffer (current-buffer)) (page eww-data) (tick (buffer-chars-modified-tick)))
        (prog1 (apply original arguments)
          ;; An immediate render already announced its title.
          (when (ems-interactive-p 'eww-follow-link)
            (emacsvox-eww--link-destination buffer page tick))))))))

(advice-add
 'eww-follow-link :around
 #'emacsvox--advice-eww-follow-link-around
 '((name . emacsvox)))

;;;  web-pre-process

(defun emacsvox-eww--read-first-window ()
  "Apply the reading policy and speak the first windowful."
  (setq emacsvox-we-xpath-filter emacsvox-we-paragraphs-xpath-filter)
  (tts-apply-punctuation-mode-policy)
  (when (eq (window-buffer) (current-buffer))
    (let ((emacsvox-aural-module 'eww))
      (emacsvox-speak--windowful-in-range (point) (point-max)))))

;;;###autoload
(defun emacsvox-eww-autospeak()
  "Setup post process hook to speak the first windowful . "
  (add-hook 'emacsvox-eww-post-hook #'emacsvox-eww--read-first-window 'at-end))

;;;###autoload
(defvar emacsvox-eww-pre-process-hook nil
  "Pre-process hook -- to be used for XSL preprocessing etc.")

(defun emacsvox-eww-run-pre-process-hook (&rest _ignore)
  "Run web pre process hook."
  
  (when emacsvox-eww-pre-process-hook
    (unwind-protect
        (condition-case err
            (let ((inhibit-read-only t))
              (run-hooks 'emacsvox-eww-pre-process-hook))
          (user-error (signal (car err) (cdr err)))
          ((debug error) (message "Caught error  in pre-process hook.")))
      (setq emacsvox-eww-pre-process-hook nil))))

;;;  web-post-process

(defvar emacsvox-eww-post-hook nil
  "Set locally to a  site specific post processor.
Note that the Web browser should reset this hook after using it.")

(defun emacsvox-eww-run-post-process-hook (&rest _ignore)
  "Run web post process hook."
  
  (when     emacsvox-eww-post-hook
    (condition-case nil
        (let ((inhibit-read-only t))
          (run-hooks 'emacsvox-eww-post-hook))
      ((debug error)  (message "Caught error  in post-process hook.")
       (setq emacsvox-eww-post-hook nil)))
    (setq emacsvox-eww-post-hook nil)))

(defvar-local emacsvox-eww--preprocessed-page nil
  "Generated page awaiting display without another XSL transformation.")

(defun emacsvox-eww--defer-reader (url reader &optional temporary-file)
  "Run READER only for the pending page at URL.
If EWW takes ownership of TEMPORARY-FILE, remove it after rendering
or when the waiting buffer is killed."
  (with-current-buffer (window-buffer)
    (when (and (derived-mode-p 'eww-mode) (equal url (eww-current-url))
               (not (emacsvox-eww-current-dom)))
      (let ((page eww-data) prepare cleanup)
        (when temporary-file
          ;; A deferred local read outlives the caller's XSL setting.
          (unless emacsvox-we-xsl-p
            (setq emacsvox-eww--preprocessed-page page))
          (setq cleanup
                (lambda ()
                  (remove-hook 'kill-buffer-hook cleanup t)
                  (when (file-exists-p temporary-file)
                    (delete-file temporary-file))))
          (add-hook 'kill-buffer-hook cleanup nil t))
        (setq prepare
              (lambda ()
                (remove-hook 'eww-after-render-hook prepare t)
                (when cleanup (funcall cleanup))
                (when (eq page emacsvox-eww--preprocessed-page)
                  (setq emacsvox-eww--preprocessed-page nil))
                (when (and (eq eww-data page) (equal url (eww-current-url)))
                  (add-hook 'emacsvox-eww-post-hook reader 'at-end))))
        (add-hook 'eww-after-render-hook prepare -10 t)
        t))))

(defun emacsvox-eww--hand-off-file (file)
  "Give an external browser a minute to open generated FILE.
Remove the original file sooner if Emacs exits.  Leave any replacement alone."
  (let ((original (file-attributes file)) cleanup timer)
    (setq cleanup
          (lambda ()
            (remove-hook 'kill-emacs-hook cleanup)
            (cancel-timer timer)
            (when-let* (original (current (file-attributes file))
                        ((equal (file-attribute-file-identifier original)
                                (file-attribute-file-identifier current)))
                        ((equal (file-attribute-modification-time original)
                                (file-attribute-modification-time current))))
              (delete-file file))))
    (setq timer (run-at-time 60 nil cleanup))
    (add-hook 'kill-emacs-hook cleanup)))

(defun emacsvox-eww--browse-with-reader (reader &optional file transient)
  "Open local FILE or browse this buffer, running READER only for its EWW page.
For a TRANSIENT buffer release its generated HTML file after use."
  (add-hook 'emacsvox-eww-post-hook reader 'at-end)
  (unwind-protect
      (prog1 (if file (eww-open-file file) (browse-url-of-buffer))
        ;; EWW reads local files inline unless a separate program fetches
        ;; them.  A handoff to a different browser has no EWW page to read.
        (when (and (memq reader emacsvox-eww-post-hook)
                   (consp eww-retrieve-command))
          (when-let* ((url (if file (concat "file://" file)
                             (and browse-url-temp-file-name
                                  (browse-url-file-url browse-url-temp-file-name)))))
            (when (and (emacsvox-eww--defer-reader
                        url reader (and transient browse-url-temp-file-name))
                       transient)
              (setq browse-url-temp-file-name nil))))
        (when (and transient (not file) browse-url-temp-file-name
                   (memq reader emacsvox-eww-post-hook))
          ;; The handler accepted the page without loading it into EWW.
          (emacsvox-eww--hand-off-file browse-url-temp-file-name)
          (setq browse-url-temp-file-name nil)))
    (remove-hook 'emacsvox-eww-post-hook reader)
    (when (and transient browse-url-temp-file-name)
      (browse-url-delete-temp-file))))

;;;  xslt transform on request:

(defvar emacsvox-eww--requested-transform nil
  "Address and transformation for the current call to `browse-url'.
Use t for the address when the browser generates the file name.")

(defvar emacsvox-eww--post-url nil
  "Address awaiting page actions, or t for a custom fetcher that chooses it.")

(defun emacsvox-eww--browse-search-results (browser terms)
  "Open generated HTML with BROWSER, protecting repeated search TERMS."
  (let* ((browse-url-browser-function browser)
         (actions (and (eq emacsvox-eww--post-url t) emacsvox-eww-post-hook))
         (emacsvox-eww--post-url nil)
         (emacsvox-eww-post-hook nil)
         (emacsvox-we-xsl-p nil)
         (emacsvox-eww--requested-transform
          (when (emacsvox-aural--marked-string-p terms)
            (cons t (lambda () (emacsvox-we--remember-filter terms))))))
    (emacsvox-eww--browse-with-reader
     (lambda ()
       (let ((emacsvox-eww-post-hook (copy-sequence actions)))
         (emacsvox-eww-autospeak)
         (emacsvox-eww-run-post-process-hook)))
     nil 'transient)))

(defun emacsvox-eww--call-with-page-actions (url actions function &rest arguments)
  "Run ACTIONS on the page FUNCTION opens for URL with ARGUMENTS.
A custom fetcher may hand its page to another reader or to a feed."
  (let* ((inherited (and (eq emacsvox-eww--post-url t) emacsvox-eww-post-hook))
         (emacsvox-eww--post-url url)
         (emacsvox-eww-post-hook (append inherited actions nil))
         (emacsvox-feeds--post-hook emacsvox-eww-post-hook))
    (apply function arguments)))

(defvar emacsvox-eww--render-transform nil
  "Destination and transformation for the current call to `eww-render'.")

(defun emacsvox-eww--browse-with-transform (url transform)
  "Apply TRANSFORM only to the EWW page opened for URL."
  (let ((emacsvox-eww--requested-transform (cons url transform)))
    (browse-url url)))

(defun emacsvox-eww--scope-transform (original url &rest arguments)
  "Keep another URL opened by ORIGINAL free of pending page actions."
  (when (eq t (car emacsvox-eww--requested-transform))
    (setcar emacsvox-eww--requested-transform url))
  (cl-flet ((open-page ()
              (if (and (stringp emacsvox-eww--post-url)
                       (not (equal url emacsvox-eww--post-url)))
                  (let ((emacsvox-eww--post-url nil)
                        (emacsvox-eww-post-hook nil))
                    (apply original url arguments))
                (apply original url arguments))))
    (if (and emacsvox-eww--requested-transform
             (not (equal url (car emacsvox-eww--requested-transform))))
        (let ((emacsvox-eww--requested-transform nil))
          (open-page))
      (open-page))))

(advice-add 'eww :around #'emacsvox-eww--scope-transform
            '((name . emacsvox-scope-transform)))

(defun emacsvox-eww--transform-request (arguments)
  "Keep a filter, bypass or page action with its callback in ARGUMENTS.
EWW normalizes the URL before retrieval and redirects can change it
again.  Use the page object to identify the response instead."
  (let ((transform (or (cdr emacsvox-eww--requested-transform)
                       (and emacsvox-xslt--bypass #'ignore)))
        (scoped emacsvox-eww--post-url)
        (actions emacsvox-eww-post-hook)
        (render (nth 1 arguments))
        (parameters (nth 2 arguments)))
    (if (not (and (or scoped transform) (eq render #'eww-render)
                  (eq (nth 2 parameters) (current-buffer))))
        arguments
      (setq emacsvox-eww--requested-transform nil)
      (when scoped (setq emacsvox-eww--post-url nil emacsvox-eww-post-hook nil))
      (let ((target (current-buffer)) (page eww-data))
        (list (car arguments)
              (lambda (status &rest args)
                (if (and (buffer-live-p target)
                         (eq page (buffer-local-value 'eww-data target)))
                    (let ((emacsvox-eww--render-transform
                           (and transform (cons target transform))))
                      (if (not scoped) (apply render status args)
                        (let ((emacsvox-eww-post-hook
                               (unless (plist-get status :error) actions)))
                          ;; A page can echo a marked term in the title or
                          ;; body.  Capture it before rendering drops marks.
                          (when (and (stringp scoped)
                                     (emacsvox-aural--marked-string-p scoped))
                            (emacsvox-we--remember-filter
                             (g--decode-url-value (subst-char-in-string ?+ ?\s scoped))))
                          (apply render status args))))
                  ;; Let EWW discard the response as for a closed destination.
                  (apply render status (car args) (cadr args) nil (nthcdr 3 args))))
              parameters)))))

(advice-add 'eww-retrieve :filter-args #'emacsvox-eww--transform-request
            '((name . emacsvox-transform-request)))

(defun emacsvox-eww--take-transform (buffer url)
  "Consume the current transformation for BUFFER or an inline page at URL."
  (cond
   ((and emacsvox-eww--render-transform (eq buffer (car emacsvox-eww--render-transform)))
    (prog1 (cdr emacsvox-eww--render-transform)
      (setq emacsvox-eww--render-transform nil)))
   ((and emacsvox-eww--requested-transform (buffer-live-p buffer)
         (equal url (car emacsvox-eww--requested-transform))
         (equal url (with-current-buffer buffer (eww-current-url))))
    (prog1 (cdr emacsvox-eww--requested-transform)
      (setq emacsvox-eww--requested-transform nil)))))

(defun emacsvox--advice-eww-display-html-before
    (_charset url &optional _document _point buffer)
  "Apply XSLT transform if requested."
  (save-excursion
    (let ((transform (emacsvox-eww--take-transform buffer url)))
      (cond
       ((or transform emacsvox-eww-pre-process-hook)
        (when transform (funcall transform))
        (emacsvox-eww-run-pre-process-hook))
       ((and (buffer-live-p buffer)
             (with-current-buffer buffer
               (and emacsvox-eww--preprocessed-page
                    (eq eww-data emacsvox-eww--preprocessed-page)
                    (equal url (eww-current-url))))) nil)
       ((and emacsvox-we-xsl-p emacsvox-we-xsl-transform)
        (emacsvox-xslt-region emacsvox-we-xsl-transform (point)
                              (point-max) emacsvox-we-xsl-params))))))

(advice-add
 'eww-display-html :before
 #'emacsvox--advice-eww-display-html-before
 '((name . emacsvox)))

;;;  DOM Structure In Rendered Buffer:

;; Handle MathML math element:

(defun shr-tag-math (dom)
  "Handle Math Nodes from MathML"
  (shr-ensure-newline)
  (shr-generic dom)
  (shr-ensure-newline))

(cl-loop
 for tag in
 '(h1 h2 h3 h4 h5 h6 div                ; sectioning
      math                              ; mathml
      ul ol dl                          ; Lists
      li dt dd p                        ; block-level: bullets, paras
      pre blockquote                    ; block-level
      a b i em span                     ; in-line
      table)
 for target = (intern (format "shr-tag-%s" tag))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (original dom)
       "Render DOM once, then add Emacsvox SHR navigation properties."
       (let* ((start (point))
              (result (funcall original dom))
              (end (point)))
         ;; Block renderers can add separator lines on either side.
         ;; Inline renderers usually finish on the last letter.
         (when (< start end)
           (save-excursion
             (skip-chars-backward "\n" start)
             (setq end (point))
             (goto-char start)
             (skip-chars-forward "\n" end)
             (setq start (point)))
           ;; Inline neighbours have no separator.  Give each run its
           ;; own value so property searches can reach both of them.
           (if (eq ',tag 'li)
               ;; Nested items already have their own bounds.
               (font-lock-fillin-text-property start end 'li (cons 'shr-tag start))
             (put-text-property start end ',tag
                                (if (memq ',tag '(a b i em span))
                                    (cons 'shr-tag start)
                                  'shr-tag)))
           (when (memq ',tag '(h1 h2 h3 h4 h5 h6))
             (put-text-property start end 'h 'shr-tag)))
         result))
     (advice-add
      ',target :around #',function
      '((name . emacsvox-shr-tag))))))

;;;  Advice readable

(defvar emacsvox-eww--restoring-article nil
  "Non-nil when the restore command will announce the full page.")

(defun emacsvox-eww--read-view ()
  "Read the new view after its opening sound, keeping the voices in the page."
  (let ((emacsvox-aural-module 'eww))
    (emacsvox-speak--buffer nil 'open-object)))

(defun emacsvox--advice-eww-readable-around (original &rest arguments)
  "Call ORIGINAL once and speak the resulting readable contents."
  (let* ((inhibit-read-only t)
         (previous (emacsvox-eww-current-dom))
         (position (point))
         (result (apply original arguments)))
    ;; Failed extraction leaves the document and EWW's explanation in place.
    (unless (eq previous (emacsvox-eww-current-dom))
      (emacsvox-eww--clear-filter-choices)
      (unless eww-readable-adds-to-history
        ;; The previous history entry belongs to a different page.
        (setq eww-data
              (plist-put eww-data :emacsvox-article-position
                         (and (plist-get eww-data :readable)
                              (or (plist-get eww-data :emacsvox-article-position)
                                  position)))))
      (unless emacsvox-eww--restoring-article
        (emacsvox-eww--read-view)))
    result))

(advice-add
 'eww-readable :around #'emacsvox--advice-eww-readable-around
 '((name . emacsvox)))

;;;   Customize image loading:

(defun emacsvox--advice-eww-display-image-around (original buffer)
  "Call ORIGINAL with BUFFER unless EWW image display is inhibited."
  (unless emacsvox-eww-inhibit-images
    (funcall original buffer)))

(advice-add
 'eww-display-image :around
 #'emacsvox--advice-eww-display-image-around
 '((name . emacsvox)))

;;;  element, class, role, id caches:

(defvar-local emacsvox-eww-cache-updated nil
  "Records if caches are updated.")

;; Mark cache to be dirty if we restore history:

(defun emacsvox--advice-eww-restore-history-after (&rest _)
  "Restore the automatic buffer title and the page's filter choices."
  ;; History can restore saved text without running the render hook.
  (emacsvox-eww--restore-feed)
  (emacsvox-google--restore-search)
  (setq emacsvox-eww-url-template (plist-get eww-data :emacsvox-url-template))
  (when-let* ((title (plist-get eww-data :emacsvox-buffer-title))
              (emacsvox-eww-rename-buffer)
              ((equal (buffer-name) emacsvox-eww--automatic-name)))
    (setq emacsvox-eww--automatic-name (rename-buffer title 'unique)))
  (emacsvox-eww--clear-filter-choices)
  (when (emacsvox-eww-current-dom)
    (emacsvox-eww-prepare-eww)))

(advice-add
 'eww-restore-history :after
 #'emacsvox--advice-eww-restore-history-after
 '((name . emacsvox)))

(defvar-local eww-id-cache nil
  "Cache of id values. Is buffer-local.")

(defvar-local eww-class-cache nil
  "Cache of class values. Is buffer-local.")

(defvar-local eww-role-cache nil
  "Cache of role values. Is buffer-local.")

(defvar-local eww-itemprop-cache nil
  "Cache of itemprop values. Is buffer-local.")

(defvar-local eww-property-cache nil
  "Cache of property values. Is buffer-local.")

;; Holds element names as strings.

(defvar-local emacsvox-eww-el-cache nil
  "Cache of element names. Is buffer-local.")

(defun emacsvox-eww--clear-filter-choices ()
  "Discard the previous page's element and attribute choices."
  (dolist (variable '(emacsvox-we-buffer-class-cache emacsvox-we-buffer-id-cache
                      emacsvox-we-buffer-role-cache))
    (kill-local-variable variable))
  (setq emacsvox-eww-cache-updated nil
        emacsvox-eww-el-cache nil
        eww-id-cache nil
        eww-class-cache nil
        eww-role-cache nil
        eww-property-cache nil
        eww-itemprop-cache nil))

(defun eww-update-cache (dom)
  "Update element, role, class and id cache."
  (when (listp dom)                     ; build cache
    (let ((id (dom-attr dom 'id))
          (class (dom-attr dom 'class))
          (role (dom-attr dom 'role))
          (itemprop (dom-attr dom 'itemprop))
          (property (dom-attr dom 'property))
          (el (symbol-name (dom-tag dom)))
          (children (dom-children dom)))
      (when id (cl-pushnew id eww-id-cache :test #'string=))
      (when class
        (dolist (name (split-string class "[ \t\r\n\f]+" t))
          (cl-pushnew name eww-class-cache :test #'string=)))
      (when itemprop (cl-pushnew itemprop eww-itemprop-cache :test #'string=))
      (when role (cl-pushnew role eww-role-cache :test #'string=))
      (when property (cl-pushnew property eww-property-cache :test #'string=))
      (when el (cl-pushnew el emacsvox-eww-el-cache :test #'string=))
      (when children (mapc #'eww-update-cache children)))
    (setq emacsvox-eww-cache-updated t)))

;;;  Filter DOM:
(defvar emacsvox-eww-audio-keymap
  (let  ((map (make-sparse-keymap)))
    (define-key map ";" 'emacsvox-eww-play-audio/video)
    map)
  "Keymap used on audio elements.")

(defun emacsvox-eww--render-media (dom render)
  "Use RENDER for DOM and offer playback only on a media link."
  (let ((start (point))
        (tag (dom-tag dom))
        (source (or (dom-attr dom 'src) (car (shr--extract-best-source dom)))))
    (funcall render dom)
    ;; With no source SHR can expand the empty URL to the page itself.
    ;; Keep the tag for inspection, including on an embedded widget.
    (put-text-property start (point) tag (cons 'shr-tag start))
    (when (and (stringp source) (not (string-blank-p source))
               (get-text-property start 'shr-url))
      (add-text-properties
       start (point)
       (list 'keymap emacsvox-eww-audio-keymap 'help-echo "; to play"
             'emacsvox-eww-media (cons tag start))))))

(defun emacsvox-eww-tag-audio (dom)
  "Render the audio element DOM."
  (emacsvox-eww--render-media dom #'shr-tag-audio))

(defun emacsvox-eww-tag-video (dom)
  "Render the video element DOM."
  (emacsvox-eww--render-media dom #'shr-tag-video))

(defun emacsvox-eww-tag-article (dom)
  "Tag article, then render."
  (let ((start (point)))
    (shr-generic dom)
    (put-text-property start (point) 'article 'shr-tag)))

(defun emacsvox-eww-tag-iframe (dom)
  "Iframe containing YT links"
  (let ((start (point))
        (src (dom-attr dom 'src)))
    (shr-generic dom)
    (insert (format "\nIFrame: %s\n\n" src))
    (shr-urlify  start src)
    (put-text-property start (point) 'iframe 'shr-tag)))

(defalias 'shr-tag-iframe 'emacsvox-eww-tag-iframe)

(defun emacsvox-eww-em-with-space  (dom)
  "render EM node but with space.."
  (insert " ")
  (shr-tag-em dom)
  (insert " "))

(defun emacsvox-eww-span-with-space  (dom)
  "render span  node but with space."
  (insert " ")
  (shr-tag-span dom)
  (insert " "))

(defun emacsvox-eww-strong-with-space  (dom)
  "render STRONG node but with space."
  (insert " ")
  (shr-tag-strong dom)
  (insert " "))
;;;###autoload
(defvar emacsvox-eww-shr-renderers
  '((article . emacsvox-eww-tag-article)
    (audio . emacsvox-eww-tag-audio)
    (iframe . emacsvox-eww-tag-iframe)
    (title . eww-tag-title)
    (video . emacsvox-eww-tag-video)
    (form . eww-tag-form)
    (input . eww-tag-input)
    (textarea . eww-tag-textarea)
    (math . shr-tag-math)
    (meta . eww-tag-meta)
    (button . eww-form-submit)
    (select . eww-tag-select)
    (link . eww-tag-link)
    (a . eww-tag-a))
  "Customize shr rendering for EWW.")
;; Create a special list of renderers to use when filtering
;;;###autoload
(defvar emacsvox-eww-filter-renderers
  (let ((copy (copy-sequence emacsvox-eww-shr-renderers)))
    (cl-pushnew (cons 'em 'emacsvox-eww-em-with-space) copy)
    (cl-pushnew (cons 'strong 'emacsvox-eww-strong-with-space) copy)
    (cl-pushnew (cons 'span 'emacsvox-eww-span-with-space) copy)
    copy)
  "Renderers used when filtering.")

(defun emacsvox-eww--protect-password-edit (start end _old-length)
  "Protect new text from START to END until EWW updates the password field."
  ;; Emacs 31 assigns field properties on a timer.  Use the same
  ;; neighbouring field as EWW if a review arrives before that timer.
  (when (and (bound-and-true-p eww--change-tracker-id) (< start end))
    (let ((form (or (get-text-property end 'eww-form)
                    (and (> start (point-min))
                         (get-text-property (1- start) 'eww-form)))))
      (when (and (equal (plist-get form :type) "password")
                 (not (eq form (get-text-property start 'eww-form))))
        (with-silent-modifications
          (put-text-property start end 'emacsvox-aural--password-source 'concealed))))))

(defconst emacsvox-eww--field-speech-properties
  '(secret emacsvox-aural--password-source emacsvox--overlay-secret
    personality emacsvox--overlay-personality)
  "Properties that belong to individual words in an EWW input.")

(defun emacsvox-eww--field-speech-runs (start end)
  "Record speech properties from START to END across changes to field padding."
  (let (runs)
    (dolist (property emacsvox-eww--field-speech-properties)
      (let ((pos start) from)
        (while (setq from (text-property-not-all pos end property nil))
          (setq pos (next-single-property-change from property nil end))
          (push (list (copy-marker from t) (copy-marker pos)
                      property (get-text-property from property))
                runs))))
    runs))

(defun emacsvox-eww--refresh-text-input (original beg end old-length)
  "Let ORIGINAL refresh an EWW field without copying one word's speech settings.
EWW replaces all properties using a neighbouring character.  Emacs 30
formats the entire field.  Emacs 31 formats the edit from BEG to END
and can add padding if OLD-LENGTH was longer."
  (let* ((tracked (bound-and-true-p eww--change-tracker-id))
         (pos (and (integerp old-length)
                   (if tracked
                       (if (get-text-property end 'eww-form) end (max (point-min) (1- beg)))
                     (field-beginning (point)))))
         (form (and pos (get-text-property pos 'eww-form)))
         (type (plist-get form :type)))
    (if (or (equal type "password") (not (member type eww-text-input-types)))
        (funcall original beg end old-length)
      (let* ((start (max (point-min) (or (cdr (assq :start form)) (min beg pos))))
             (limit (if tracked
                        (next-single-property-change pos 'eww-form nil (point-max))
                      (+ (or (cdr (assq :end form)) end) (max 0 (- end beg old-length)))))
             (stop (min (point-max) (max limit end)))
             (runs (emacsvox-eww--field-speech-runs start stop)))
        (if (null runs)
            (funcall original beg end old-length)
          (let ((last (copy-marker stop t)))
            (unwind-protect
                (funcall original beg end old-length)
              (with-silent-modifications
                (remove-list-of-text-properties start last emacsvox-eww--field-speech-properties)
                (pcase-dolist (`(,from ,to ,property ,value) runs)
                  (when (< from to)
                    (put-text-property from to property value)
                    (emacsvox--overlay-nonsticky from to (list property))))))))))))

(if (fboundp 'eww--process-text-input)
    (advice-add 'eww--process-text-input :around #'emacsvox-eww--refresh-text-input
                '((name . emacsvox)))
  (advice-add 'eww-process-text-input :around #'emacsvox-eww--refresh-text-input
              '((name . emacsvox))))

(defun emacsvox-eww--local-field-inheritance (original &rest arguments)
  "Keep EWW field properties local while ORIGINAL starts the mode with ARGUMENTS.
In Emacs 30, EWW replaces the default for every buffer.  A later insertion
in another buffer can then inherit a muted voice or lose its face."
  (let ((saved (default-value 'text-property-default-nonsticky)))
    (unwind-protect
        (apply original arguments)
      (when (derived-mode-p 'eww-mode)
        (make-local-variable 'text-property-default-nonsticky))
      (set-default 'text-property-default-nonsticky saved))))

;; Emacs 31 already makes the variable local when EWW sets it.
(when (< emacs-major-version 31)
  (advice-add 'eww-mode :around #'emacsvox-eww--local-field-inheritance
              '((name . emacsvox))))

(defun emacsvox-eww--setup-renderers ()
  "Install local EWW renderers and protect pending password edits."
  (setq-local shr-external-rendering-functions
              emacsvox-eww-filter-renderers)
  (add-hook 'after-change-functions #'emacsvox-eww--protect-password-edit nil t))

(add-hook 'eww-mode-hook #'emacsvox-eww--setup-renderers)

(emacsvox-eww-setup)

(defun eww-dom-keep-if (dom predicate)
  "Return filtered DOM  keeping nodes that match  predicate.
 Predicate receives the node to test."
  (cond
   ((not (listp dom)) nil)
   ((funcall predicate dom) dom)
   (t
    (let ((filtered
           (delq nil
                 (mapcar
                  #'(lambda (node) (eww-dom-keep-if node predicate))
                  (dom-children dom)))))
      (when filtered
        (push (dom-attributes dom) filtered)
        (push (dom-tag dom) filtered))))))

(defun eww-dom-remove-if (dom predicate)
  "Return filtered DOM  dropping  nodes that match  predicate.
 Predicate receives the node to test."
  (cond
   ((not (listp dom)) dom)
   ((funcall predicate dom) nil)
   (t
    (let
        ((filtered
          (delq nil
                (mapcar #'(lambda (node) (eww-dom-remove-if  node predicate))
                        (dom-children dom)))))
      ;; Elements such as br, img and input have no children to keep.
      (when (or filtered (null (dom-children dom)))
        (cons (dom-tag dom) (cons (dom-attributes dom) filtered)))))))

(defun eww-attribute-list-tester (attr-list)
  "Return a predicate matching any attribute and value pair in ATTR-LIST.
Only classes are offered as individual names within a list."
  (lambda (node)
    (cl-loop for (attr value) in attr-list
             for actual = (and value (dom-attr node attr))
             when (and actual
                       (if (eq attr 'class)
                           (member value (split-string actual "[ \t\r\n\f]+" t))
                         (equal value actual)))
             return node)))

(defun eww-attribute-tester (attr value)
  "Return predicate that tests for attr=value for use as a DOM filter."
  (eval
   `#'(lambda (node)
        (when
            (string= (dom-attr node (quote ,attr)) ,value) node))))

(defun eww-elements-tester (element-list)
  "Return predicate that tests for presence of element in element-list
for use as a DOM filter."
  (eval
   `#'(lambda (node)
        (when (memq (dom-tag node) (quote ,element-list)) node))))

(defun emacsvox-eww--render-filter (dom)
  "Render DOM, keeping the current page and history if rendering fails."
  (let* ((page eww-data)
         (history eww-history) (index eww-history-position)
         (header header-line-format) (position (point))
         (modified (buffer-modified-p))
         (window (get-buffer-window)) (start (and window (window-start window)))
         rendered)
    (unwind-protect
        (progn
          ;; Saving a page updates its plist and can replace a history
          ;; entry.  Keep both originals intact until SHR finishes.
          (setq eww-data (copy-sequence page)
                eww-history (copy-sequence history))
          (eww-save-history)
          (eww--before-browse)
          (setq eww-data (plist-put (copy-sequence page) :emacsvox-article-position nil))
          (setq rendered
                (condition-case nil
                    (atomic-change-group
                      (erase-buffer)
                      (shr-insert-document dom)
                      t)
                  (error nil))))
      (unless rendered
        (setq eww-data page eww-history history eww-history-position index
              header-line-format header)
        (goto-char position)
        (set-buffer-modified-p modified)
        (when (and start (window-live-p window) (eq (window-buffer window) (current-buffer)))
          (set-window-start window start t))))))

(defun emacsvox-eww-view-helper (filtered-dom)
  "View helper called by various filtering viewers."
  (let ((emacsvox-eww-rename-buffer nil)
        (url (eww-current-url))
        (title (or (emacsvox-eww-current-title) ""))
        (inhibit-read-only t)
        (shr-external-rendering-functions emacsvox-eww-filter-renderers))
    (if (not (emacsvox-eww--render-filter filtered-dom))
        (let (spoken)
          ;; Report each attempt and keep the result available for replay.
          (let ((emacsvox-last-message nil))
            (emacsvox-speak--echo-result
             'eww "Filtering failed." '(:events (operation-failed)) 'state-change)
            (setq spoken emacsvox-last-message))
          (when spoken (setq emacsvox-last-message spoken))
          nil)
      (emacsvox-eww--clear-filter-choices)
      (emacsvox-eww-set-dom filtered-dom)
      (emacsvox-eww-set-url url)
      (emacsvox-eww-set-title
       (if (string-suffix-p ": Filtered" title)
           title
         (concat title ": Filtered")))
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (setq buffer-read-only t)
      (eww-update-header-line-format)
      (emacsvox-eww--read-view))))

(defun emacsvox-eww-read-list (reader)
  "Return list of values  read using reader."
  (let (value-list  value done)
    (cl-loop
     until done
     do
     (setq value (funcall reader))
     (cond
      (value (cl-pushnew value value-list :test #'equal))
      (t (setq done t))))
    value-list))

(defun emacsvox-eww-read-id ()
  "Return id value read from minibuffer."
  
  (unless eww-id-cache (error "No id to filter."))
  (let ((value (completing-read "Value: " eww-id-cache nil 'must-match)))
    (unless (zerop (length value)) value)))

(defun emacsvox-eww--filter-choices (reader multi)
  "Return the chosen values from READER, or nil for an empty first answer.
With MULTI, stop after the last complete choice."
  (if multi (emacsvox-eww-read-list reader)
    (when-let* ((choice (funcall reader))) (list choice))))

(defun emacsvox-eww--exclude-attribute (attribute reader multi)
  "Remove nodes with an ATTRIBUTE value chosen using READER.
With MULTI, allow several choices."
  (when-let* ((values (emacsvox-eww--filter-choices reader multi))
              (pairs (mapcar (lambda (value) (list attribute value)) values))
              (dom (eww-dom-remove-if (emacsvox-eww-current-dom)
                                      (eww-attribute-list-tester pairs))))
    (emacsvox-eww-view-helper (dom-html-add-base dom (eww-current-url)))))

(defun emacsvox-eww--view-matches (matches)
  "Display MATCHES once each, keeping nested matches in their parent."
  (when (cdr matches)
    ;; Compare nodes by identity.  Separate siblings can have identical text
    ;; and attributes.  A reverse search can also put a child first.
    (let ((nested (make-hash-table :test #'eq)))
      (dolist (node matches)
        (let ((pending (dom-non-text-children node)))
          (while pending
            (let ((child (pop pending)))
              (unless (gethash child nested)
                (puthash child t nested)
                (setq pending (nconc (dom-non-text-children child) pending)))))))
      (setq matches (cl-remove-if (lambda (node) (gethash node nested)) matches))))
  (emacsvox-eww-view-helper (dom-html-from-nodes matches (eww-current-url))))

(defun emacsvox-eww--view-attribute (attribute reader multi)
  "Show elements with the ATTRIBUTE value chosen using READER.
With MULTI, accept several choices.  Match literal values, including
individual class names within a list."
  (when-let* ((values (emacsvox-eww--filter-choices reader multi))
              (pattern (if (eq attribute 'class)
                           (concat "\\(?:\\`\\|[ \t\r\n\f]\\)" (regexp-opt values)
                                   "\\(?:[ \t\r\n\f]\\|\\'\\)")
                         (concat "\\`" (regexp-opt values) "\\'")))
              (matches (let ((case-fold-search nil))
                         (dom-elements (emacsvox-eww-current-dom) attribute pattern))))
    (emacsvox-eww--view-matches matches)))

(defun eww-view-dom-having-id (&optional multi)
  "Display DOM filtered by specified id=value test.
Optional interactive arg `multi' prompts for multiple ids."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--view-attribute 'id #'emacsvox-eww-read-id multi))

(defun eww-view-dom-not-having-id (&optional multi)
  "Display DOM filtered by specified nodes not passing  id=value test.
Optional interactive arg `multi' prompts for multiple ids."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--exclude-attribute 'id #'emacsvox-eww-read-id multi))

(defun emacsvox-eww-read-attr-and-value ()
  "Read attr-value pair and return as a list."
  (unless (or eww-role-cache eww-id-cache eww-class-cache
              eww-itemprop-cache eww-property-cache)
    (error "No attributes to filter."))
  (let(attr-names attr value)
    (when eww-class-cache (push "class" attr-names))
    (when eww-id-cache (push "id" attr-names))
    (when eww-itemprop-cache (push "itemprop" attr-names))
    (when eww-property-cache (push "property" attr-names))
    (when eww-role-cache (push "role" attr-names))
    (setq attr (completing-read "Attr: " attr-names nil 'must-match))
    (unless (zerop (length attr))
      (setq attr (intern attr))
      (setq value
            (completing-read
             "Value: "
             (cond
              ((eq attr 'id) eww-id-cache)
              ((eq attr 'itemprop) eww-itemprop-cache)
              ((eq attr 'property) eww-property-cache)
              ((eq attr 'class)eww-class-cache)
              ((eq attr 'role)eww-role-cache))
             nil 'must-match))
      (unless (string-empty-p value) (list attr value)))))

(defun emacsvox-eww--filter-root ()
  "Return the HTML document, including when it is the root of a filtered view."
  (let ((dom (emacsvox-eww-current-dom)))
    (or (dom-child-by-tag dom 'html) dom)))

(defun eww-view-dom-having-attribute (&optional multi)
  "Display DOM filtered by specified attribute=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (when-let* ((pairs (emacsvox-eww--filter-choices
                      #'emacsvox-eww-read-attr-and-value multi))
              (dom (eww-dom-keep-if (emacsvox-eww--filter-root)
                                    (eww-attribute-list-tester pairs))))
    (emacsvox-eww-view-helper (dom-html-add-base dom (eww-current-url)))))

(defun eww-view-dom-not-having-attribute (&optional multi)
  "Display DOM filtered by specified nodes not passing  attribute=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (when-let* ((pairs (emacsvox-eww--filter-choices
                      #'emacsvox-eww-read-attr-and-value multi))
              (dom (eww-dom-remove-if (emacsvox-eww--filter-root)
                                      (eww-attribute-list-tester pairs))))
    (emacsvox-eww-view-helper (dom-html-add-base dom (eww-current-url)))))

(defun emacsvox-eww-read-class ()
  "Return class value read from minibuffer."
  
  (unless eww-class-cache (error "No class to filter."))
  (let ((value (completing-read "Value: " eww-class-cache nil 'must-match)))
    (unless (zerop (length value)) value)))

(defun eww-view-dom-having-class (&optional multi)
  "Display DOM filtered by specified class=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--view-attribute 'class #'emacsvox-eww-read-class multi))

(defun eww-view-dom-not-having-class (&optional multi)
  "Display DOM filtered by specified nodes not passing   class=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--exclude-attribute 'class #'emacsvox-eww-read-class multi))

(defun emacsvox-eww-read-role ()
  "Return role value read from minibuffer."
  
  (unless eww-role-cache (error "No role to filter."))
  (let ((value (completing-read "Value: " eww-role-cache nil 'must-match)))
    (unless (zerop (length value)) value)))

(defun emacsvox-eww-read-prop ()
  "Return property value read from minibuffer."
  
  (unless eww-property-cache (error "No property to filter."))
  (let ((value (completing-read "Value: " eww-property-cache nil 'must-match)))
    (unless (zerop (length value)) value)))

(defun emacsvox-eww-read-itemprop ()
  "Return itemprop value read from minibuffer."
  
  (unless eww-itemprop-cache (error "No itemprop to filter."))
  (let ((value (completing-read "Value: " eww-itemprop-cache nil 'must-match)))
    (unless (zerop (length value)) value)))

(defun eww-view-dom-having-role (multi)
  "Display DOM filtered by specified role=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--view-attribute 'role #'emacsvox-eww-read-role multi))

(defun eww-view-dom-not-having-role (multi)
  "Display DOM filtered by specified  nodes not passing   role=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--exclude-attribute 'role #'emacsvox-eww-read-role multi))

(defun eww-view-dom-having-property (multi)
  "Display DOM filtered by specified property=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--view-attribute 'property #'emacsvox-eww-read-prop multi))

(defun eww-view-dom-not-having-property (multi)
  "Display DOM filtered by specified  nodes not passing   property=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--exclude-attribute 'property #'emacsvox-eww-read-prop multi))

(defun eww-view-dom-having-itemprop (multi)
  "Display DOM filtered by specified itemprop=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--view-attribute 'itemprop #'emacsvox-eww-read-itemprop multi))

(defun eww-view-dom-not-having-itemprop (multi)
  "Display DOM filtered by specified  nodes not passing   itemprop=value test.
Optional interactive arg `multi' prompts for multiple classes."
  (interactive "P")
  
  (emacsvox-eww-prepare-eww)
  (emacsvox-eww--exclude-attribute 'itemprop #'emacsvox-eww-read-itemprop multi))
(defun emacsvox-eww-read-element ()
  "Return element  value read from minibuffer."
  
  (let ((value
         (completing-read "Value: " emacsvox-eww-el-cache nil 'must-match)))
    (unless (zerop (length value)) (intern value))))
(defun eww-view-dom-by-match (pattern)
  "Filter page keeping lines that match pattern."
  (interactive "sPattern:")
  (let ((inhibit-read-only  t))
    (keep-lines pattern)
    (goto-char (point-min))
    (emacsvox-speak-header-line)
    (emacsvox-icon 'open-object)))

(defun eww-view-dom-having-elements (&optional multi)
  "Display DOM filtered by specified elements.
Optional interactive prefix arg `multi' prompts for multiple elements."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (when-let* ((tags (emacsvox-eww--filter-choices #'emacsvox-eww-read-element multi)))
    (if-let* ((dom (dom-by-tag-list (emacsvox-eww-current-dom) tags)))
        (emacsvox-eww--view-matches dom)
      (message "Filtering failed."))))

(defun eww-view-dom-element-having-text (element text &optional reverse )
  "Display DOM filtered by specific element instances  containing
  text. Optional interactive prefix arg `reverse'renders elements
  in reverse order."
  (interactive
   (progn
     (emacsvox-eww-prepare-eww)
     (let ((element (emacsvox-eww-read-element)))
       (list element (and element (read-from-minibuffer "Text:")) current-prefix-arg))))
  (when element
    (if-let* ((matches
               (cl-remove-if-not
                (lambda (node) (string-match text (emacsvox-dom-inner-text node)))
                (dom-by-tag (emacsvox-eww-current-dom) element))))
        (emacsvox-eww--view-matches (if reverse (nreverse matches) matches))
      (message "Filtering failed."))))

(defun eww-view-dom-not-having-elements (multi)
  "Display DOM filtered by specified nodes not passing   el list.
Optional interactive prefix arg `multi' prompts for multiple elements."
  (interactive "P")
  (emacsvox-eww-prepare-eww)
  (when-let* ((tags (emacsvox-eww--filter-choices #'emacsvox-eww-read-element multi))
              (dom (eww-dom-remove-if (emacsvox-eww-current-dom)
                                      (eww-elements-tester tags))))
    (emacsvox-eww-view-helper (dom-html-add-base dom (eww-current-url)))))

(defun emacsvox-eww-restore ()
  "Restore buffer to pre-filtered canonical state."
  (interactive)
  
  (if-let* ((position (plist-get eww-data :emacsvox-article-position)))
      (let ((eww-readable-adds-to-history nil)
            (emacsvox-eww--restoring-article t))
        (eww-readable -1)
        (goto-char position))
    (eww-back-url))
  (emacsvox-speak-header-line)
  (emacsvox-icon 'open-object))

;;;  Filters For Non-interactive  Use:

(defun eww-display-dom-filter-helper (filter arg)
  "Helper for display filters."
  (emacsvox-eww-prepare-eww)
  (let ((dom (funcall  filter  (emacsvox-eww-current-dom)arg)))
    (when dom
      (emacsvox-eww--view-matches dom))))

(defun eww-display-dom-by-id (id)
  "Display DOM filtered by specified id."
  (eww-display-dom-filter-helper #'dom-by-id  id))

(defun eww-display-dom-by-id-list (id-list)
  "Display DOM filtered by specified id-list."

  (eww-display-dom-filter-helper #'dom-by-id-list  id-list))

(defun eww-display-dom-by-class (class)
  "Display DOM filtered by specified class."
  (eww-display-dom-filter-helper #'dom-by-class  class))

(defun eww-display-dom-by-class-list (class-list)
  "Display DOM filtered by specified class-list."

  (eww-display-dom-filter-helper #'dom-by-class-list  class-list))

(defun eww-display-dom-by-element (tag)
  "Display DOM filtered by specified tag."
  (eww-display-dom-filter-helper #'dom-by-tag  tag))

(defun eww-display-dom-by-element-list (tag-list)
  "Display DOM filtered by specified element-list."
  (eww-display-dom-filter-helper #'dom-by-tag-list  tag-list))

(defun eww-display-dom-by-role (role)
  "Display DOM filtered by specified role."
  (eww-display-dom-filter-helper #'dom-by-role  role))

(defun eww-display-dom-by-role-list (role-list)
  "Display DOM filtered by specified role-list."
  (eww-display-dom-filter-helper #'dom-by-role-list  role-list))

;;;  Element Navigation:

(defun emacsvox-eww--move-media (backward)
  "Go to the nearest playable media link, searching in reverse if BACKWARD."
  (let ((match (save-excursion
                 (if backward
                     (text-property-search-backward 'emacsvox-eww-media nil nil t)
                   (text-property-search-forward 'emacsvox-eww-media nil nil t)))))
    (unless match (user-error "No audio/video elements"))
    (goto-char (prop-match-beginning match))
    (emacsvox-aural-call-with-submission
     #'emacsvox-speak--present-physical-line
     :module 'eww :occasion 'navigation :facts '(:events (focus-entered))
     :interruption-policy (if tts-stop-immediately 'lane 'none)
     :arguments (list nil (list (emacsvox-aural-compatibility-icon 'large-movement))
                      (list 'eww-media (car (prop-match-value match)) (point))
                      "Press semicolon to play"))))

(defun emacsvox-eww-next-audio/video ()
  "Go to the next audio or video link."
  (interactive)
  (emacsvox-eww--move-media nil))

(defun emacsvox-eww-previous-audio/video ()
  "Go to the previous audio or video link."
  (interactive)
  (emacsvox-eww--move-media t))

(defvar emacsvox-eww-el-nav-history nil
  "History for element navigation.")

(defun emacsvox-eww--item-content (start end)
  "Read the item starting at START, resuming after children beyond END.
SHR marks the bullet with its continuation indentation.  Stop at the
next peer or outer bullet.  Only matching item identities supply text."
  (let ((item (get-text-property start 'li))
        (indent (get-text-property start 'shr-continuation-indentation))
        (size (- end start))
        (parts (list (emacsvox-speak-region-content start end))))
    (save-excursion
      (goto-char end)
      (while (and (consp item) indent (< size ems--large-text-size)
                  (progn (skip-chars-forward " \t\n")
                         (get-text-property (point) 'li))
                  (let ((bullet (get-text-property (point) 'shr-continuation-indentation)))
                    (or (not bullet) (> bullet indent))))
        (let ((next (next-single-property-change (point) 'li nil (point-max))))
          (when (eq item (get-text-property (point) 'li))
            (cl-incf size (1+ (- next (point))))
            (push (emacsvox-speak-region-content (point) next) parts))
          (goto-char next))))
    (when (< size ems--large-text-size)
      (string-join (nreverse parts) "\n"))))

(defun emacsvox-eww--present-element (tag start end readp &optional inspect)
  "Present TAG from START to END, including its text when READP.
INSPECT means to review the current element instead of moving."
  (let* ((heading (memq tag '(h h1 h2 h3 h4 h5 h6)))
         (icon (cond (inspect 'select-object)
                     (heading 'section)
                     ((eq tag 'li) 'item)
                     ((eq tag 'p) 'paragraph)))
         (level (and heading (get-text-property start 'outline-level)))
         (facts (append (when heading '(:role heading))
                        (when (and (integerp level) (> level 0)) (list :level level))
                        (unless inspect '(:events (focus-entered))))))
    (emacsvox-aural-call-with-submission
     (lambda ()
       (cond
        (readp
         (if-let* ((text (if (eq tag 'li)
                             (emacsvox-eww--item-content start end)
                           (emacsvox-speak-region-content start end))))
             (emacsvox-aural--submit-passage text icon)
           (emacsvox-speak--windowful-in-range start end icon)))
        (icon
         (emacsvox-aural-submit-actions
          :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))))
     :facts facts :module 'eww :occasion (if inspect 'inspection 'navigation)
     :interruption-policy (if tts-stop-immediately 'lane 'none))))

(defun emacsvox-eww--move-element (element speak backward)
  "Find the next ELEMENT, searching in reverse when BACKWARD.
SPEAK is a raw prefix argument or a request for speech from Lisp."
  (let* ((property (if (eq element 'li) 'shr-continuation-indentation element))
         (match (save-excursion
                  ;; Only the bullet's first character is an SHR stop.
                  ;; Skip the current item when going back from its text.
                  (when (and backward (eq element 'li) (get-text-property (point) 'li))
                    (goto-char (previous-single-property-change
                                (1+ (point)) 'li nil (point-min))))
                  (if backward
                      (text-property-search-backward property nil nil t)
                    (text-property-search-forward property nil nil t)))))
    (if match
        (progn
          (goto-char (prop-match-beginning match))
          (setq emacsvox-eww-el-nav-history element)
          (emacsvox-eww--present-element
           element (point)
           (if (eq element 'li)
               (if (get-text-property (point) 'li)
                   (next-single-property-change (point) 'li nil (point-max))
                 (pos-eol))
             (prop-match-end match))
           (cond
            ((null speak) emacsvox-eww-autospeak)
            ((equal speak '(16))
             (setq emacsvox-eww-autospeak (not emacsvox-eww-autospeak)))
            ((or (consp speak) (numberp speak) (eq speak '-))
             (not emacsvox-eww-autospeak))
            (t t))))
      (message "Did not move."))))

(defun emacsvox-eww-next-element (el &optional speak)
  "Move to the next specified HTML element.
A prefix reverses `emacsvox-eww-autospeak' for this jump.
A double universal prefix changes the setting on success.
From Lisp, pass t for SPEAK to request speech."
  (interactive
   (list
    (progn
      (emacsvox-eww-prepare-eww)
      (intern
       (completing-read
        "Element: "
        emacsvox-eww-el-cache nil 'must-match
        nil 'emacsvox-eww-el-cache)))
    current-prefix-arg))
  (emacsvox-eww--move-element el speak nil))

(defun emacsvox-eww-previous-element (el &optional speak)
  "Move to the previous specified HTML element.
A prefix reverses `emacsvox-eww-autospeak' for this jump.
A double universal prefix changes the setting on success.
From Lisp, pass t for SPEAK to request speech."
  (interactive
   (list
    (progn
      (emacsvox-eww-prepare-eww)
      (intern
       (completing-read
        "Element: " emacsvox-eww-el-cache nil 'must-match
        nil 'emacsvox-eww-ell-cache)))
    current-prefix-arg))
  (emacsvox-eww--move-element el speak t))

(defun emacsvox-eww-next-element-from-history ()
  "Move to the next element of the last type visited.
A prefix reverses `emacsvox-eww-autospeak' for this jump.
A double universal prefix changes the setting on success."
  (interactive)
  
  (cond
   (emacsvox-eww-el-nav-history
    (funcall-interactively #'emacsvox-eww-next-element
                           emacsvox-eww-el-nav-history current-prefix-arg))
   (t (error "No elements in navigation history"))))

(defun emacsvox-eww-previous-element-from-history ()
  "Move to the previous element of the last type visited.
A prefix reverses `emacsvox-eww-autospeak' for this jump.
A double universal prefix changes the setting on success."
  (interactive)
  
  (cond
   (emacsvox-eww-el-nav-history
    (funcall-interactively #'emacsvox-eww-previous-element
                           emacsvox-eww-el-nav-history current-prefix-arg))
   (t (error "No elements in navigation history"))))

(defun emacsvox-eww-here-tags ()
  "Return list of enclosing tags at point."
  (cl-loop for (tag value) on (text-properties-at (point)) by #'cddr
           when (or (eq value 'shr-tag) (eq (car-safe value) 'shr-tag))
           collect tag))

(defun emacsvox--advice-shr-fill-line-around (original)
  "Keep an element together when ORIGINAL wraps a rendered line."
  (let ((start (point)))
    (prog1 (funcall original)
      ;; SHR inserts newlines and indentation after rendering the tags.
      ;; Extend only shared navigation properties across these gaps.
      (save-excursion
        (save-match-data
          (let ((end (point)))
            (goto-char start)
            ;; A new paragraph in one list item gets leading indentation.
            (when (and (> start (point-min)) (get-text-property (1- start) 'li))
              (skip-chars-forward " \t" end)
              (let ((item (get-text-property (1- start) 'li)))
                (when (eq item (get-text-property (point) 'li))
                  (put-text-property start (point) 'li item))))
            (while (search-forward "\n" end t)
              (let ((gap (1- (point))))
                (skip-chars-forward " \t" end)
                (when (> gap start)
                  (dolist (tag (cons 'eww-dom (emacsvox-eww-here-tags)))
                    (let ((value (get-text-property (point) tag)))
                      (when (and value (eq (get-text-property (1- gap) tag) value))
                        (put-text-property gap (point) tag value)))))))))))))

(advice-add 'shr-fill-line :around #'emacsvox--advice-shr-fill-line-around
            '((name . emacsvox)))

(defun emacsvox-eww-read-tags-like-this(&optional prompt)
  "Read tag for like-this navigation."
  (let ((tags (emacsvox-eww-here-tags)))
    (cond
     ((null tags) (error "No enclosing element here."))
     ((= 1 (length tags))  (cl-first tags))
     (t (intern
         (completing-read
          (or prompt "Jump to: ")
          (mapcar #'symbol-name tags)
          nil t
          nil emacsvox-eww-el-cache))))))

(defun emacsvox-eww-next-element-like-this (element)
  "Move to the next element of the type at point.
Choose a type if several elements enclose point.
A prefix reverses `emacsvox-eww-autospeak' for this jump.
A double universal prefix changes the setting on success."
  (interactive
   (list (emacsvox-eww-read-tags-like-this)))
  (funcall-interactively #'emacsvox-eww-next-element element current-prefix-arg))

(defun emacsvox-eww-previous-element-like-this (element)
  "Move to the previous element of the type at point.
Choose a type if several elements enclose point.
A prefix reverses `emacsvox-eww-autospeak' for this jump.
A double universal prefix changes the setting on success."
  (interactive
   (list (emacsvox-eww-read-tags-like-this)))
  (funcall-interactively #'emacsvox-eww-previous-element element current-prefix-arg))

(defun emacsvox-eww--element-at-point ()
  "Return (TAG START END) for the current element, or nil.
Prefer the last navigation type when it encloses point.  Otherwise
choose the smallest enclosing element."
  (let ((tags (emacsvox-eww-here-tags))
        best size)
    (when (memq emacsvox-eww-el-nav-history tags)
      (setq tags (list emacsvox-eww-el-nav-history)))
    (dolist (tag tags best)
      (let ((start (previous-single-property-change (1+ (point)) tag nil (point-min)))
            (end (next-single-property-change (point) tag nil (point-max))))
        (when (or (null size) (< (- end start) size))
          (setq best (list tag start end)
                size (- end start)))))))

(defun emacsvox-eww-speak-this-element ()
  "Read the current HTML element without moving point.
Prefer the last navigation type when it encloses point.  Otherwise
read the smallest enclosing element."
  (interactive)
  (pcase (emacsvox-eww--element-at-point)
    (`(,tag ,start ,end)
     (emacsvox-eww--present-element tag start end t t))
    (_ (user-error "No element here"))))

;; Generate next and previous structural navigators:
(defcustom emacsvox-eww-autospeak t
  "Read the element reached by a successful structural jump.
A prefix reverses this setting for one jump.  A double universal
prefix changes the setting for this and subsequent jumps."
  :type 'boolean
  :group 'emacsvox-eww)

(cl-loop
 for  f in
 '(h h1 h2 h3 h4 h5 h6 li dt dd table ol ul dl p)
 do
 (eval
  `(defun ,(intern (format "emacsvox-eww-next-%s" f)) (&optional speak)
     ,(format "Move to the next %s.
A prefix reverses `emacsvox-eww-autospeak' for this jump.
A double universal prefix changes the setting on success.
From Lisp, pass t for SPEAK to request speech." f)
     (interactive "P")
     (funcall-interactively #'emacsvox-eww-next-element ',f speak)))
 (eval
  `(defun ,(intern (format "emacsvox-eww-previous-%s" f)) (&optional speak)
     ,(format "Move to the previous %s.
A prefix reverses `emacsvox-eww-autospeak' for this jump.
A double universal prefix changes the setting on success.
From Lisp, pass t for SPEAK to request speech." f)
     (interactive "P")
     (funcall-interactively #'emacsvox-eww-previous-element ',f speak))))

(defun emacsvox--advice-google-url-filter-args (arguments)
  "Canonicalize a Google result URL in the first of ARGUMENTS."
  (let ((url (car arguments)))
    (if (and
         (stringp url)
         (string-prefix-p (emacsvox-google-result-url-prefix) url))
        (cons
         (emacsvox-google-canonicalize-result-url url)
         (cdr arguments))
      arguments)))

(dolist (target '(url-retrieve-internal url-truncate-url-for-viewing eww))
  (advice-add
   target :filter-args #'emacsvox--advice-google-url-filter-args
   '((name . emacsvox-cleanup-url))))

(defvar emacsvox-eww--copying-url nil
  "Non-nil while a repeated URL copy delegates to SHR.")

(defun emacsvox--advice-shr-maybe-probe-and-copy-url-around (original url)
  "Let ORIGINAL choose whether to copy URL now or check for a redirect."
  (let ((emacsvox-eww--copying-url (ems-interactive-p 'shr-maybe-probe-and-copy-url)))
    (funcall original url)))

(advice-add 'shr-maybe-probe-and-copy-url :around
            #'emacsvox--advice-shr-maybe-probe-and-copy-url-around
            '((name . emacsvox)))

(defun emacsvox-eww--copy-destination (original url origin)
  "Let ORIGINAL copy URL.  Announce the result in ORIGIN if still relevant."
  (let* ((destination (emacsvox--advice-google-url-filter-args (list url)))
         (outcome (ems-with-messages-silenced
                    (emacsvox--observe-copy original destination url 'declined))))
    (when (and (cdr outcome) (buffer-live-p origin))
      (with-current-buffer origin
        (emacsvox--present-copy 'eww (cdr outcome))))
    (car outcome)))

(defun emacsvox--advice-shr-copy-url-around (original url)
  "Report URL only when ORIGINAL has actually copied a destination."
  (cond
   ((not (or emacsvox-eww--copying-url (ems-interactive-p 'shr-copy-url)))
    (ems-with-messages-silenced (funcall original url)))
   ((not url) (funcall original url))
   (t (emacsvox-eww--copy-destination original url (current-buffer)))))

(advice-add 'shr-copy-url :around #'emacsvox--advice-shr-copy-url-around
            '((name . emacsvox)))

(defun emacsvox-eww--copy-origin (window source property url end)
  "Return SOURCE if WINDOW still selects the same link to URL.
Compare both the PROPERTY value and its END to distinguish nearby links."
  (when (and (eq window (selected-window)) (eq source (window-buffer window)))
    (with-current-buffer source
      (let ((pos (window-point window)))
        (and (<= (point-min) pos) (< pos end) (<= end (point-max))
             (eq url (get-text-property pos property))
             (= end (next-single-property-change pos property nil (point-max)))
             source)))))

(defun emacsvox--advice-shr-probe-url-filter-args (args)
  "Keep the origin of an interactive copy until SHR receives a redirect."
  (if (not (and emacsvox-eww--copying-url (eq (cadr args) #'shr-copy-url)))
      args
    (let* ((url (car args)) (copy (cadr args))
           (source (current-buffer)) (window (selected-window))
           (property (if (and (not current-prefix-arg)
                              (get-text-property (point) 'shr-url))
                         'shr-url 'image-url))
           ;; Two links can have the same URL, even on the same line.
           (end (next-single-property-change (point) property nil (point-max))))
      (list
       url
       (lambda (target)
         (let ((emacsvox-eww--copying-url nil)
               (origin (emacsvox-eww--copy-origin window source property url end)))
           ;; SHR saves the redirect even if the reader has moved on.
           (emacsvox-eww--copy-destination copy target origin)))))))

(advice-add 'shr-probe-url :filter-args #'emacsvox--advice-shr-probe-url-filter-args
            '((name . emacsvox)))

;;;  Speech-enable EWW buffer list:

(declare-function vtable-current-object "vtable" ())

(defun emacsvox-eww--listed-buffer ()
  "Return the page on this row of the EWW buffer list.
Emacs 30 puts it on the first character.  Emacs 31 uses a Vtable."
  (when (and (derived-mode-p 'eww-buffers-mode) (< (pos-bol) (point-max)))
    (or (get-text-property (pos-bol) 'eww-buffer)
        (and (fboundp 'vtable-current-object)
             (nth 2 (vtable-current-object))))))

(defun emacsvox-eww--row-title (data &optional page)
  "Return the title in DATA with its row marks, falling back to PAGE."
  (let* ((title (plist-get data :title))
         (text (if (string-blank-p (or title "")) (plist-get data :url) title))
         (case-fold-search nil))
    (cond
     ((string-blank-p (or text "")) (and page (emacsvox-aural--spoken-buffer-name page)))
     (t
      (save-excursion
        (goto-char (pos-bol))
        (if (search-forward text (pos-eol) t)
            (let ((row (emacsvox-aural-source-substring (- (point) (length text)) (point))))
              (remove-list-of-text-properties
               0 (length row) '(eww-buffer eww-bookmark eww-history vtable vtable-object) row)
              row)
          (emacsvox-aural--feedback-copy text t)))))))

(defun emacsvox-eww--listed-title (page)
  "Return the title of PAGE in the buffer list."
  (emacsvox-eww--row-title (buffer-local-value 'eww-data page) page))

(defun emacsvox-eww--saved-row ()
  "Announce the selected bookmark or history entry without its saved page."
  (let* ((data (or (get-text-property (pos-bol) 'eww-history)
                   (get-text-property (pos-bol) 'eww-bookmark)
                   (and (derived-mode-p 'eww-bookmark-mode)
                        (fboundp 'vtable-current-object)
                        (nth 3 (vtable-current-object)))))
         (label (and data (emacsvox-eww--row-title data))))
    (if label
        (emacsvox-aural-submit
         label :module 'eww :occasion 'navigation :facts '(:events (focus-entered))
         :compatibility-actions (list (emacsvox-aural-compatibility-icon 'open-object)))
      (emacsvox-icon 'open-object))))

(defun emacsvox-eww--buffer-row (&optional icon)
  "Present the selected page and optional ICON together."
  (when-let* ((page (emacsvox-eww--listed-buffer))
              ((buffer-live-p page)))
    (emacsvox-aural-submit
     (emacsvox-eww--listed-title page)
     :module 'eww :occasion 'navigation :facts '(:events (focus-entered))
     :compatibility-actions (when icon (list (emacsvox-aural-compatibility-icon icon))))))

(defun emacsvox-eww-speak-buffer-line ()
  "Speak EWW buffer line."
  (cl-assert (eq major-mode 'eww-buffers-mode) nil
             "Not in an EWW buffer listing.")
  (if (emacsvox-eww--listed-buffer)
      (emacsvox-eww--buffer-row)
    (message "Can't find an EWW buffer for this line. ")))

(defun emacsvox--advice-eww-list-buffers-after (&rest _)
  "Read the first row only when EWW displays a list."
  (when (ems-interactive-p 'eww-list-buffers)
    (emacsvox-eww--buffer-row 'open-object)))

(advice-add 'eww-list-buffers :after #'emacsvox--advice-eww-list-buffers-after
            '((name . emacsvox)))

(defvar emacsvox-eww--closing-page nil
  "Buffer list and target of an interactive EWW close.")

(defun emacsvox-eww--preview-after-close (original &rest args)
  "Let ORIGINAL preview with ARGS only when a different page remains."
  (cond
   ((not (eq (current-buffer) (car emacsvox-eww--closing-page))) (apply original args))
   ;; EWW deletes the row even when the page vetoes the kill, then
   ;; always attempts a preview, including on an empty list.
   ((buffer-live-p (cdr emacsvox-eww--closing-page)) (throw 'emacsvox-eww-keep-page nil))
   ((not (= (point-min) (point-max))) (apply original args))))

(defun emacsvox--advice-eww-buffer-kill-around (original &rest args)
  "Keep the selected row if ORIGINAL with ARGS cannot close the page."
  (if-let* (((ems-interactive-p 'eww-buffer-kill))
            (page (emacsvox-eww--listed-buffer))
            ((buffer-live-p page)))
      (let* ((start (point))
             (emacsvox-eww--closing-page (cons (current-buffer) page))
             (result (catch 'emacsvox-eww-keep-page
                       (atomic-change-group (apply original args)))))
        (cond ((buffer-live-p page) (goto-char start))
              ((= (point-min) (point-max))
               (emacsvox-aural-submit
                "No EWW buffers" :module 'eww :occasion 'navigation
                :compatibility-actions (list (emacsvox-aural-compatibility-icon 'close-object))))
              (t (emacsvox-eww--buffer-row 'close-object)))
        result)
    (apply original args)))

(advice-add 'eww-buffer-show :around #'emacsvox-eww--preview-after-close
            '((name . emacsvox)))
(advice-add 'eww-buffer-kill :around #'emacsvox--advice-eww-buffer-kill-around
            '((name . emacsvox)))

(defun emacsvox--advice-eww-buffer-select-around (original &rest args)
  "Keep both selection cues with the page reached by ORIGINAL with ARGS."
  (if-let* (((ems-interactive-p 'eww-buffer-select))
            (page (emacsvox-eww--listed-buffer))
            ((buffer-live-p page))
            (label (emacsvox-eww--listed-title page)))
      (prog1 (apply original args)
        (when (eq page (window-buffer))
          (with-current-buffer page
            (emacsvox-aural-submit
             label :module 'eww :occasion 'navigation :facts '(:events (focus-entered))
             :compatibility-actions
             (list (emacsvox-aural-compatibility-icon 'select-object)
                   (emacsvox-aural-compatibility-icon 'open-object 'after))))))
    (apply original args)))

(advice-add 'eww-buffer-select :around
            #'emacsvox--advice-eww-buffer-select-around
            '((name . emacsvox)))

(cl-loop
 for target in
 '(eww-buffer-show-next eww-buffer-show-previous)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactive EWW buffer-list movement."
       (when (ems-interactive-p ',target)
         (emacsvox-eww--buffer-row 'select-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;;;   EWW Filtering shortcuts:

;;;  Tags At Point:

(defun emacsvox-eww-tags-at-point ()
  "Display tags at point."
  (interactive)
  (let ((tags (emacsvox-eww-here-tags)))
    (if tags
        (progn
          (print tags)
          (emacsvox-aural-call-with-submission
           #'tts-speak-list :module 'eww :occasion 'inspection :arguments (list tags)))
      (emacsvox-aural-submit
       "No element here" :module 'eww :occasion 'inspection
       :facts '(:events (operation-failed))
       :interruption-policy (if tts-stop-immediately 'lane 'none)))))

;;;  Handling Media (audio/video)

;; This should ideally be handled through mailcap. At present, EWW
;; sets eww-use-external-browser-for-content-type to match
;; audio/video (only) and hands those off to
;; eww-browse-with-external-browser. Below, we advice
;; eww-browse-with-external-browser to use emacsvox-m-player
;; instead.

(defun emacsvox--advice-eww-browse-with-external-browser-around
    (original &optional url)
  "Send media URL to Emacsvox or call ORIGINAL for other URLs."
  (let ((url (or url ""))
        (case-fold-search t))
    (if (string-match emacsvox-media-extensions url)
        (emacsvox-m-player url)
      (funcall original url))))

(advice-add
 'eww-browse-with-external-browser :around
 #'emacsvox--advice-eww-browse-with-external-browser-around
 '((name . emacsvox)))

;;;  eww-marks:

;; Bookmarks for use in reading ebooks with EWW:
;; They are called eww-marks to distinguish them from web bookmarks

(defvar emacsvox-eww-marks-file
  (expand-file-name "eww-marks" emacsvox-user-directory)
  "File where we save EWW marks.")
(cl-defstruct emacsvox-eww-mark
  type                             ; daisy, epub, epub-3
  book                             ; pointer to book
  point                            ; location in book
  name                             ; name of mark
  )

(defun emacsvox-eww-marks-load ()
  "Load saved marks."
  (interactive)
  
  (when (file-exists-p emacsvox-eww-marks-file)
    (ems--fastload emacsvox-eww-marks-file)
    emacsvox-eww-marks))

(defvar emacsvox-eww-marks
  (cond
   ((file-exists-p emacsvox-eww-marks-file)
    (emacsvox-eww-marks-load))
   (t
    (make-hash-table :test #'equal)))
  "Stores   EWW-marks.")

(defvar org-stored-links)

(defun emacsvox-eww--save-mark-change (name mark)
  "Save MARK under NAME, or delete NAME if MARK is nil.
Keep the working set intact if writing the file fails."
  (let ((updated (copy-hash-table emacsvox-eww-marks)))
    (cond
     (mark (puthash name mark updated))
     ((gethash name updated) (remhash name updated))
     (t (user-error "No such EWW mark")))
    (let ((emacsvox-eww-marks updated))
      (pcase (ems-with-messages-silenced (emacsvox-eww-marks-save))
        ('unsaved-edits (user-error "EWW marks file has unsaved edits"))
        ('file-changed (user-error "EWW marks file changed on disk"))))
    (setq emacsvox-eww-marks updated)))

(defun emacsvox-eww-add-mark (name)
  "Save NAME at point and store its link for insertion in Org."
  (interactive
   (list
    (concat
     (emacsvox-eww-current-title)": "
     (let ((input (read-from-minibuffer "Mark: " nil nil nil nil "current")))
       (if (zerop (length input))
           "current" input)))))
  (let ((bm
         (make-emacsvox-eww-mark
          :name name
          :type
          (cond
           ((bound-and-true-p emacsvox-epub-this-epub) 'epub)
           ((bound-and-true-p emacsvox-bookshare-this-book)'daisy)
           ((and (eww-current-url)
                 (string-match "^file:///" (eww-current-url))
                 (not (string-match "^file:///tmp" (eww-current-url))))
            'local-file)
           (t (error "EWW marks work in  EPub  and Bookshare buffers.")))
          :book
          (cond
           ((bound-and-true-p emacsvox-epub-this-epub)
            (or (emacsvox-epub--mark-location)
                (user-error "No EPUB chapter to mark")))
           ((bound-and-true-p emacsvox-bookshare-this-book))
           (t (substring (eww-current-url) 7)))
          :point (point))))
    (require 'ol)
    (emacsvox-eww--save-mark-change name bm)
    (cl-pushnew (list (concat "ebook:" name) name) org-stored-links :test #'equal)
    (emacsvox-speak--echo-result
     'eww (format "Created  EWW mark %s." name)
     '(:events (operation-completed)) 'state-change 'mark-object)))

(defun emacsvox-eww-jump-to-mark (bm)
  "Jump to eww-mark `bm' if  there is a buffer displaying that content."
  (let ((book  (emacsvox-eww-mark-book bm))
        (type (emacsvox-eww-mark-type bm))
        (point (emacsvox-eww-mark-point bm))
        (buffer nil))
    (setq
     buffer
     (cond
      ((eq type 'local-file)
       (let ((url (concat "file://" book)))
         (cl-find-if
          (lambda (candidate)
            (with-current-buffer candidate
              ;; EWW sets the URL before loading.  A failed request may
              ;; leave only a loading message at the requested address.
              (and (derived-mode-p 'eww-mode)
                   (equal url (eww-current-url))
                   (or (plist-get eww-data :source)
                       (equal url list-buffers-directory)))))
          (buffer-list))))
      ((eq type 'epub)
       (require 'emacsvox-epub)
       (when (recordp book)
         (user-error "This mark has no chapter. Recreate it in the chapter you want"))
       (let ((location (if (stringp book) (emacsvox-epub--filename book) book)))
         (cl-find-if
          (lambda (candidate)
            (with-current-buffer candidate
              (and (derived-mode-p 'eww-mode)
                   (equal location (emacsvox-epub--mark-location)))))
          (buffer-list))))
      ((eq type 'daisy)
       (require 'emacsvox-bookshare)
       (cl-find-if
        #'(lambda (b)
            (string= book
                     (with-current-buffer b emacsvox-bookshare-this-book)))
        (buffer-list)))
      (t (error "Unknown book type %s" type))))
    (when buffer
      (if point
          (progn
            (pop-to-buffer buffer)
            (emacsvox-eww--read-mark point))
        (funcall-interactively #'pop-to-buffer buffer)
        (emacsvox-icon 'large-movement))
      t)))

(defun emacsvox-eww-delete-mark (name)
  "Delete the saved EWW mark NAME."
  (interactive "sMark Name: ")
  (emacsvox-eww--save-mark-change name nil)
  (emacsvox-speak--echo-result
   'eww (format "Removed Emacsvox EWW mark %s" name)
   '(:events (operation-completed)) 'state-change 'delete-object))

(declare-function emacsvox-bookshare--open-eww "emacsvox-bookshare" (directory position))

(defun emacsvox-eww--read-mark (position)
  "Read the destination at POSITION if the current text still contains it."
  (let ((module (cond ((bound-and-true-p emacsvox-epub-this-epub) 'epub)
                      ((bound-and-true-p emacsvox-bookshare-this-book) 'bookshare)
                      (t 'eww)))
        (interruption (if tts-stop-immediately 'lane 'none)))
    ;; A revised document can end before a saved mark.  Going straight
    ;; to that position would silently move to the end of the buffer.
    (if (not (<= (point-min) position (point-max)))
        (emacsvox-aural-submit
         "Mark outside this text" :module module :occasion 'navigation
         :facts '(:events (operation-failed)) :interruption-policy interruption)
      (goto-char position)
      (emacsvox-aural-call-with-submission
       #'emacsvox-speak--present-physical-line
       :module module :occasion 'navigation :facts '(:events (focus-entered))
       :interruption-policy interruption
       :arguments (list nil (list (emacsvox-aural-compatibility-icon 'large-movement))
                        (list module 'position (point)))))))

;;;###autoload
(defun emacsvox-eww-open-mark (name &optional delete)
  "Open EWW marked location.  With optional interactive prefix
arg `delete', delete that mark instead."
  (interactive
   (list
    (progn
      (when (hash-table-empty-p emacsvox-eww-marks)
        (error "No Emacsvox EWW Marks found."))
      (completing-read "Mark: " emacsvox-eww-marks nil t))
    current-prefix-arg))
  
  (cond
   (delete (emacsvox-eww-delete-mark name))
   (t
    (let* ((bm (or (gethash name emacsvox-eww-marks)
                   (user-error "No such EWW mark")))
           (type (emacsvox-eww-mark-type bm))
           (point (emacsvox-eww-mark-point bm))
           (book (emacsvox-eww-mark-book bm)))
      (cl-assert  type nil "Mark type is not set.")
      (cl-assert book nil "Book not set.")
      (cond
       ((emacsvox-eww-jump-to-mark bm) t)
       ((and (eq type 'epub) (consp book) (plist-member book :member))
        (emacsvox-epub--open-page-mark book point))
       ((eq type 'epub)
        (if (stringp book)
            (emacsvox-epub--open-book book nil point)
          (emacsvox-epub--open-book (plist-get book :path) (plist-get book :use-ncx) point)))
       ((eq type 'local-file)
        (if point
            (emacsvox-eww--browse-with-reader
             (lambda () (emacsvox-eww--read-mark point)) book)
          (eww-open-file book)))
       ((eq type 'daisy)
        (emacsvox-bookshare--open-eww book point))
       (t (error "Unknown book type.")))))))

(defun emacsvox-eww-marks-save ()
  "Save Emacsvox EWW marks."
  (interactive)
  
  (when (hash-table-p emacsvox-eww-marks)
    (emacsvox--persist-variable 'emacsvox-eww-marks
                                emacsvox-eww-marks-file)))

(defvar emacsvox-eww-marks-save-timer
  (run-at-time 3600 3600  #'emacsvox-eww-marks-save)
  "Idle timer for saving EWW marks.")

(define-derived-mode emacsvox-eww-marks-mode special-mode
  "EWW Marks  Browser"
  "A light-weight mode for the `*Emacsvox EWW Marks Browser*'.
 1. Enables org integration via command
 `org-store-link' bound to \\[org-store-link].
 2. Stored links can be inserted into org files in the same directory
via command `org-insert-link' bound to \\[org-insert-link]."
  (setq header-line-format "EWW Marks Browser")
  t)

(defvar emacsvox-eww--marks-buffer nil
  "Last marks browser and its character modification tick.")

(defun emacsvox-eww--listing-buffer (previous name mode)
  "Reuse PREVIOUS only if its MODE and contents are intact.
PREVIOUS pairs a buffer with its character modification tick.
Otherwise create a new buffer using NAME."
  (let ((buffer (car previous)))
    (if (and (buffer-live-p buffer)
             (with-current-buffer buffer
               (and (eq major-mode mode)
                    (not buffer-file-name)
                    (not (buffer-modified-p))
                    (not (buffer-narrowed-p))
                    (equal (cdr previous) (buffer-chars-modified-tick)))))
        buffer
      (generate-new-buffer name))))

;;;###autoload
(defun emacsvox-eww-marks-browse ()
  "List EWW Marks as actionable buttons."
  (interactive)
  (let ((buffer (emacsvox-eww--listing-buffer
                 emacsvox-eww--marks-buffer "EWW Marks" 'emacsvox-eww-marks-mode))
        (speak (ems-interactive-p 'emacsvox-eww-marks-browse)))
    (with-current-buffer buffer
      (unless (eq major-mode 'emacsvox-eww-marks-mode)
        (emacsvox-eww-marks-mode)
        (buffer-disable-undo))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (cl-loop for name being the hash-keys of emacsvox-eww-marks do
                 (insert-text-button
                  name 'action (lambda (b) (emacsvox-eww-open-mark (button-label b))))
                 (insert "\n"))
        (set-buffer-modified-p nil)
        (setq emacsvox-eww--marks-buffer
              (cons buffer (buffer-chars-modified-tick)))))
    (switch-to-buffer buffer)
    (goto-char (point-min))
    (when speak
      (if (eobp)
          (emacsvox-aural-submit
           "No Emacsvox EWW Marks found." :module 'eww :occasion 'navigation
           :facts '(:role field :field-kind summary :states (empty))
           :interruption-policy (if tts-stop-immediately 'lane 'none))
        (emacsvox-aural-call-with-submission
         #'emacsvox-speak--present-physical-line
         :module 'eww :occasion 'navigation :facts '(:events (focus-entered))
         :interruption-policy (if tts-stop-immediately 'lane 'none)
         :arguments (list nil (list (emacsvox-aural-compatibility-icon 'select-object))
                          (list 'eww 'position (point)) nil "EWW Marks Browser"))))
    buffer))

;;;  quick setup for reading:

(defun emacsvox-eww-reading-settings  ()
  "Setup speech-rate, punctuation and split-caps for reading prose."
  (interactive)
  
  (tts-set-rate (+ tts-speech-rate-base (* tts-speech-rate-step  3)))
  (tts-set-punctuations 'some)
  (when tts-split-caps(tts-toggle-split-caps))
  (emacsvox-speak--read-from-point 'eww))

;;;  Shell Command On URL Under Point:
(defvar emacsvox-eww-url-shell-commands
  (delete nil
          (list
           (shell-quote-argument
            (expand-file-name "cbox" emacsvox-etc-directory))))
  "Shell commands we permit on URL under point.")

(defun emacsvox-eww-shell-cmd-on-url-at-point (&optional prompt)
  "Run specified shell command on URL at point. "
  (interactive "P")
  
  (let ((url
         (or (shr-url-at-point nil)
             (browse-url-url-at-point)))
        (cmd
         (if prompt
             (completing-read "Shell Command: "
                              emacsvox-eww-url-shell-commands)
           (cl-first emacsvox-eww-url-shell-commands))))
    (cl-assert url t "No url found")
    ;; CMD intentionally permits configured shell syntax; the URL is data.
    (async-shell-command (format "%s %s" cmd (shell-quote-argument url)))
    (emacsvox-icon 'task-done)))

;;; Smart Tabs:

(defvar emacsvox-eww-smart-tabs
  (make-hash-table :test #'eq)
  "Cache of  URL->Tabs mappings.")

(defsubst emacsvox-eww-smart-tabs-put (key url)
  " Add a  `URL'tou our smart tabs cache. "
  
  (puthash key url emacsvox-eww-smart-tabs))

(defsubst emacsvox-eww-smart-tabs-get (key)
  "Retrieve URL stored in `KEY'"
  
  (gethash key  emacsvox-eww-smart-tabs))

(defun emacsvox-eww-smart-tabs-add (char url )
  "Add a URL to the specified location in smart tabs."
  (interactive
   (list
    (read-char-exclusive "Tab:")
    (read-from-minibuffer "URL:")))
  
  (emacsvox-eww-smart-tabs-put char url)
  (emacsvox-icon 'close-object))

;;;###autoload
(defun emacsvox-eww-smart-tabs (char &optional define)
  "Open URL in EWW keyed by  `char'.
To associate a URL with a char, use this command
with an interactive prefix arg. "
  (interactive
   (list
    (read-char-exclusive "EWWTab:")
    current-prefix-arg))
  
  (unless
      (and
       (bound-and-true-p emacsvox-eww-smart-tabs)
       (not (hash-table-empty-p emacsvox-eww-smart-tabs)))
    (emacsvox-eww-smart-tabs-load))
  (when define
    (emacsvox-eww-smart-tabs-add char (read-from-minibuffer "URL:")))
  (let ((url (emacsvox-eww-smart-tabs-get char)))
    (cl-assert (stringp url) t "No URL stored in this location.")
    (emacsvox-icon 'button)
    (eww url)))

(defun emacsvox-eww-smart-tabs-save ()
  "Save our smart tabs to a file for reloading."
  (interactive)
  (when
      (and
       (bound-and-true-p emacsvox-eww-smart-tabs)
       (not (hash-table-empty-p emacsvox-eww-smart-tabs)))
    (emacsvox--persist-variable
     'emacsvox-eww-smart-tabs
     (expand-file-name "smart-eww-tabs" emacsvox-user-directory))))

(add-hook
 'kill-emacs-hook
 #'emacsvox-eww-smart-tabs-save)

(defun emacsvox-eww-smart-tabs-load ()
  "Load our smart tabsfrom a file."
  (interactive)
  
  (when
      (file-exists-p
       (expand-file-name "smart-eww-tabs" emacsvox-user-directory))
    (ems--fastload
     (expand-file-name "smart-eww-tabs" emacsvox-user-directory))))

;;; Form filling:

(defun emacsvox-eww-fillin-field ()
  "Fill in user or passwd field using auth-source backend."
  (interactive)
  (emacsvox-eww-browser-check)
  (let ((url (eww-current-url)) (start (point)) choice result)
    (cl-assert url t "No current url")
    (setq choice (read-char "u  User, p Password")
          result (cl-case choice
                   (?u (url-user-for-url url))
                   (?p (url-password-for-url url))))
    (cl-assert result t "No value found to insert here")
    (insert result)
    (if (emacsvox-aural--concealed-at-p start (point))
        (tts-speak "hidden password")
      ;; A deliberate password fill can target an ordinary, visible field.
      ;; Keep the inserted value out of recordings on later review too.
      (when (eq choice ?p)
        (emacsvox--protect-yanked-range start (point) t t))
      (emacsvox-speak-line))))

;;; Enable Table Browsing:

;; Only works for plain tables, not nested tables.
;; Point has to be within the displayed table.
;; Property values are part of the content,
;; And consequently the DOM ends up pointing back at itself.
;; This makes looking at the DOM hard, doesn't appear to have any
;; other negatives.
;; Overlays may avoid this problem.

(defun emacsvox--advice-shr-tag-table-1-around (original dom)
  "Render DOM once and cache its table metadata on the inserted text."
  (let ((start (point))
        (result (funcall original dom)))
    (unless (get-text-property start 'table-dom)
      (add-text-properties
       start (point)
       (list 'auditory-icon 'html-table
             'table-start start
             'table-end (1- (point))
             'table-dom dom)))
    result))

(advice-add
 'shr-tag-table-1 :around
 #'emacsvox--advice-shr-tag-table-1-around
 '((name . emacsvox-table-dom)))

(defvar-local emacsvox-eww-table-cell 0
  "Track current table cell to enable table navigation.
Value is specified as a position in the list of table cells.")

(defun emacsvox-eww--table-dom-rows ()
  "Return the current table's rows of DOM cells in document order."
  (let ((table (or (get-text-property (point) 'table-dom)
                   (user-error "No table here"))))
    (mapcar (lambda (row)
              (seq-filter (lambda (cell) (memq (dom-tag cell) '(td th)))
                          (dom-non-text-children row)))
            (dom-by-tag table 'tr))))

(defsubst emacsvox-eww-table-table ()
  "Return every logical row of the current table, including its headers."
  (let ((rows (or (plist-get (get-text-property (point) 'emacsvox-shr-table) :rows)
                  (mapcar (lambda (row)
                            (mapcar (lambda (cell) (string-trim (dom-node-as-text cell))) row))
                          (emacsvox-eww--table-dom-rows)))))
    (vconcat (mapcar #'vconcat rows))))

(defsubst emacsvox-eww-table-cells ()
  "Return the current table's DOM cells in row order."
  (apply #'append (emacsvox-eww--table-dom-rows)))

(defsubst emacsvox-eww-table-row-count ()
  "Return the number of rows, including any header row."
  (length (emacsvox-eww--table-dom-rows)))

(defsubst emacsvox-eww-table-cell-count ()
  "Return the number of cells, including header cells."
  (length (emacsvox-eww-table-cells)))

(defun emacsvox-eww-table-speak-dimensions ()
  "Speak the total number of rows and cells."
  (interactive)
  (let ((rows (or (plist-get (get-text-property (point) 'emacsvox-shr-table) :rows)
                  (emacsvox-eww--table-dom-rows))))
    (tts-speak (format "Table with %d rows and %d cells"
                       (length rows) (cl-loop for row in rows sum (length row))))))

(defun emacsvox-eww--table-cell ()
  "Return the logical HTML cell at point."
  (or (emacsvox-shr--table-snapshot)
      (user-error "No identifiable table cell here")))

(defun emacsvox-eww--speak-table-cell (cell &optional movement-icon)
  "Speak CELL with its field facts and optional MOVEMENT-ICON."
  (setq emacsvox-eww-table-cell (+ (* (plist-get cell :row-index)
                                      (plist-get cell :column-count))
                                   (plist-get cell :column-index)))
  (let* ((text (plist-get cell :data))
         (empty (string-blank-p text))
         (heading (and (plist-get cell :column-titles-p)
                       (zerop (plist-get cell :row-index)))))
    (emacsvox-aural-submit
     (if empty "blank" text)
     :module 'eww :occasion (if movement-icon 'navigation 'inspection)
     :facts (append (list :role 'field :field-kind
                          (if heading 'column-header 'table-cell))
                    (when empty '(:states (empty)))
                    (when movement-icon '(:events (focus-entered))))
     :compatibility-actions
     (when movement-icon (list (emacsvox-aural-compatibility-icon movement-icon))))))

(defun emacsvox-eww-table-speak-cell ()
  "Speak the complete displayed cell at point."
  (interactive)
  (emacsvox-eww--speak-table-cell (emacsvox-eww--table-cell)))

(defun emacsvox-eww--table-cell-down (count)
  "Read the cell COUNT rows below point, stopping at the table edge."
  (interactive "p")
  (pcase (emacsvox-table-reader--destination (emacsvox-eww--table-cell) count 0 t)
    (`(cell ,position)
     (goto-char position)
     (emacsvox-eww--speak-table-cell (emacsvox-eww--table-cell) 'large-movement))
    (`(exit ,direction)
     (emacsvox-icon 'warn-user)
     (tts-speak (if (eq direction 'backward) "First row of table." "Last row of table.")))
    (`(boundary ,text) (emacsvox-icon 'warn-user) (tts-speak text))))

(defun emacsvox-eww--table-cell-up (count)
  "Read the cell COUNT rows above point, stopping at the table edge."
  (interactive "p")
  (emacsvox-eww--table-cell-down (- count)))

(defun emacsvox-eww--table-move (direction row-p edge)
  "Move by a row or cell in DIRECTION.  EDGE selects the first or last cell."
  (emacsvox-eww-browser-check)
  (let* ((cell (emacsvox-eww--table-cell))
         (width (plist-get cell :column-count))
         (size (* width (plist-get cell :row-count)))
         (index (+ (* width (plist-get cell :row-index)) (plist-get cell :column-index)))
         (target (if edge (if (> direction 0) (1- size) 0)
                   (+ index (* direction (if row-p width 1))))))
    (unless (< -1 target size)
      (user-error "On %s %s" (if (> direction 0) "last" "first") (if row-p "row" "cell")))
    (goto-char (nth target (plist-get cell :positions)))
    (emacsvox-eww--speak-table-cell
     (emacsvox-eww--table-cell)
     (cond (row-p 'large-movement) ((> direction 0) 'right) (t 'left)))))

(defun emacsvox-eww-table-previous-row (&optional prefix)
  "Read the previous row in this column.  With PREFIX, go to the first cell."
  (interactive "P")
  (emacsvox-eww--table-move -1 t prefix))

(defun emacsvox-eww-table-next-row (&optional prefix)
  "Read the next row in this column.  With PREFIX, go to the last cell."
  (interactive "P")
  (emacsvox-eww--table-move 1 t prefix))

(defun emacsvox-eww-table-next-cell (&optional prefix)
  "Read the next cell in row order.  With PREFIX, go to the last cell."
  (interactive "P")
  (emacsvox-eww--table-move 1 nil prefix))

(defun emacsvox-eww-table-previous-cell (&optional prefix)
  "Read the previous cell in row order.  With PREFIX, go to the first cell."
  (interactive "P")
  (emacsvox-eww--table-move -1 nil prefix))

(defun emacsvox-eww-table-data ()
  "Open the current table in the table browser, retaining any header row."
  (interactive)
  (require 'emacsvox-table-ui)
  (let* ((model (get-text-property (point) 'emacsvox-shr-table))
         (table (emacsvox-table-make-table (emacsvox-eww-table-table))))
    (when (if model (plist-get model :headerless)
            (not (cl-some (lambda (cell) (eq (dom-tag cell) 'th))
                          (car (emacsvox-eww--table-dom-rows)))))
      (setf (emacsvox-table-column-header table) nil))
    (emacsvox-table-ui--display
     table (format "Table: %s" (emacsvox-eww-current-title))
     (list 'eww (current-buffer) (buffer-chars-modified-tick)))))

;;; Dive Into DOM: div

(defun emacsvox--advice-shr-tag-div-dom-around (original dom)
  "Render DOM once and cache it on the inserted div text."
  (let ((start (point))
        (result (funcall original dom)))
    ;; A nested div has already recorded its own section.
    (font-lock-fillin-text-property start (point) 'eww-dom dom)
    result))

(advice-add
 'shr-tag-div :around
 #'emacsvox--advice-shr-tag-div-dom-around
 '((name . emacsvox-div-dom)))

(defun emacsvox-eww-dive-into-div ()
  "Focus on the innermost div at point in this EWW buffer.
Use \\[emacsvox-eww-restore] to return to the previous view."
  (interactive)
  (let ((dom (get-text-property (point) 'eww-dom)))
    (unless (and dom (memq 'div (emacsvox-eww-here-tags)))
      (user-error "No div here."))
    (emacsvox-eww-view-helper
     (dom-html-from-nodes (list dom) (eww-current-url)))))

;;; Open With External Browser:  Chrome

(defun emacsvox-eww-browse-chrome (url)
  "Open with Chrome."
  (interactive (list (ems--read-url)))
  (browse-url-chrome url))

;;; Repeat Support:
(put 'emacsvox-eww-play-media-at-point
     'repeat-map  'emacsvox-m-player-mode-map)

;;; youtube-dl downloader:

(defun emacsvox-eww-yt-dl (url)
  "Download link at point   using youtube-dl --- works with BBC Sounds. "
  (interactive
   (list (car (browse-url-interactive-arg "Media URL: ")))
   eww-mode)
  
  (cl-assert emacsvox-ytdl t "Install youtube-dl first.")
  (let ((default-directory
         (file-name-as-directory
          (expand-file-name (funcall eww-download-directory)))))
    (access-file default-directory "Cannot download here")
    (async-shell-command
     (format "%s %s"
             (shell-quote-argument emacsvox-ytdl)
             (shell-quote-argument url)))))

(defun emacsvox-eww-url-to-register ()
  "Accumulate  URL in register `u'"
  (interactive)
  (emacsvox-accumulate-to-register ?u #'(lambda () (shr-url-at-point nil))))
;;; Audio element at point:

(defun emacsvox-eww-play-audio/video ()
  "Play the media or linked URL at point."
  (interactive)
  (let ((url (get-text-property (point) 'shr-url)))
    (if (and (stringp url) (not (string-blank-p url))
             (or (get-text-property (point) 'emacsvox-eww-media)
                 (not (or (get-text-property (point) 'audio)
                          (get-text-property (point) 'video)))))
        (progn
          (emacsvox-icon 'button)
          (emacsvox-empv-play-url url))
      (message "No URL here to play"))))

(put 'emacsvox-eww-play-audio/video 'repeat-map 'empv-map)

;;; RDR View:
;; inspired by
;; https://jiewawa.me/2024/04/\
;; another-way-of-integrating-mozilla-readability-in-emacs-eww/

(defconst emacsvox-eww-rdr (executable-find "rdrview")
  "Executable: rdrview.")

(defconst emacsvox-eww-rdr-cmd
  (when emacsvox-eww-rdr
    (list emacsvox-eww-rdr    "-T"   "title,sitename,body"   "-H"  ))
  "Command-line to invoke rdrview.")

(defun emacsvox-eww-rdr-reload ()
  "Reload current Web page using `emacsvox-eww-rdr'."
  (interactive)
  (cl-assert (eq major-mode 'eww-mode) t "Not in an EWW buffer.")
  (let ((eww-retrieve-command   emacsvox-eww-rdr-cmd))
    (emacsvox-eww-autospeak)
    (eww-reload)))

(defun emacsvox-eww-rdr-follow ()
  "Follow link under point, but use rdr to load page."
  (interactive)
  (cl-assert (eq major-mode 'eww-mode) t "Not in an EWW buffer.")
  (let ((eww-retrieve-command   emacsvox-eww-rdr-cmd))
    (emacsvox-eww-autospeak)
    (call-interactively #'eww-follow-link)))

(provide 'emacsvox-eww)

;;; emacsvox-eww.el ends here
