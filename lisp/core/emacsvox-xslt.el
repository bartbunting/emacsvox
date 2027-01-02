;;; emacsvox-xslt.el --- XSLT -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop XSLT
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
;; libxml and libxsl are XML libraries for GNOME.
;; xsltproc is a  xslt processor using libxsl
;; this module defines routines for applying xsl transformations
;; using xsltproc
;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-we-xsl-p)
(defvar emacsvox-speak-messages)
(defvar emacsvox-we-xsl-transform)
(defvar emacsvox-xslt)
(defvar emacsvox-xslt-keep-errors)
(defvar emacsvox-xslt-options)
(defvar eww-retrieve-command)

;;   Required modules:

(require 'emacsvox-preamble)
(require 'browse-url)

(defun emacsvox-xslt--xpath-literal (value)
  "Represent VALUE as one string in an XPath 1.0 expression."
  (cond
   ((not (string-search "'" value)) (concat "'" value "'"))
   ((not (string-search "\"" value)) (concat "\"" value "\""))
   (t (concat "concat('" (string-replace "'" "',\"'\",'" value) "')"))))

(defun emacsvox-xslt--string-param (name value)
  "Pass VALUE to xsltproc as a literal string parameter called NAME."
  (cons name (shell-quote-argument (emacsvox-xslt--xpath-literal value))))

(defun emacsvox-xslt-params-from-xpath (path base)
  "Return params suitable for passing to  emacsvox-xslt-region"
  (list (emacsvox-xslt--string-param "path" path)
        (cons "locator" (shell-quote-argument path))
        (emacsvox-xslt--string-param "base" (or base ""))))

(defun emacsvox-xslt-read ()
  "Read XSLT transformation name from minibuffer."
  
  (expand-file-name
   (read-file-name "XSL Transformation: "
                   emacsvox-xslt-directory
                   (bound-and-true-p emacsvox-we-xsl-transform))))

(defvar emacsvox-xslt-options
  "--html --nonet --novalid --encoding utf-8"
  "Options passed to xsltproc.")

(defvar emacsvox-xslt-keep-errors  nil
  "If non-nil, xslt errors will be preserved in an errors buffer.")

(defvar emacsvox-xslt-nuke-null-char t
  "If T null chars in the region will be nuked.
This is useful when handling bad HTML.")

;;; Macro: without-xsl
(defvar emacsvox-xslt--bypass nil
  "Non-nil when EWW should skip automatic XSL for this request.")

(defmacro emacsvox-xslt-without-xsl (&rest body)
  "Execute body with XSL turned off."
  (declare (indent 1) (debug t))
  `(let ((emacsvox-we-xsl-p nil)
         (emacsvox-xslt--bypass t))
     ,@body))

;;; XSLT Transformer functions:

(defun emacsvox-xslt-make-xsl-transformer  (xsl &optional params)
  "Return a function that can be attached to
emacsvox-eww-pre-process-hook to apply required xslt transform."
  (cond
   ((null params)
    (eval
     `#'(lambda ()
          (emacsvox-xslt-region ,xsl (point) (point-max)))))
   (t
    (eval
     `#'(lambda ()
          (emacsvox-xslt-region ,xsl (point) (point-max) ',params))))))

(defun emacsvox-xslt-make-xsl-transformer-pipeline   (specs url)
  "Return a function that can be attached to
emacsvox-eww-pre-process-hook to apply required xslt transformation
pipeline. Argument `specs' is a list of elements of the form `(xsl params)'."
  (lambda () (emacsvox-xslt--pipeline specs url)))

(defun emacsvox-xslt--replace-input (source start end)
  "Replace START through END in SOURCE with the current result.
Keep byte offsets and adjacent text intact in raw HTTP responses."
  (let ((output (current-buffer)))
    (unless (buffer-local-value 'enable-multibyte-characters source)
      (encode-coding-region (point-min) (point-max) 'utf-8-unix))
    (with-current-buffer source
      (save-excursion
        (goto-char start)
        (atomic-change-group
          (delete-region start end)
          (insert-buffer-substring output))))))

(defun emacsvox-xslt--pipeline (specs url &optional no-comment)
  "Apply every stage in SPECS to the body from point, using URL as its base.
Keep the original on failure.  Pass NO-COMMENT to the final stage."
  (let ((source (current-buffer)) (start (point)) (end (point-max)))
    (with-silent-modifications
      (with-temp-buffer
        (insert-buffer-substring-no-properties source start end)
        (cl-loop for (stage . rest) on specs do
                 (emacsvox-xslt-region
                  (car stage) (point-min) (point-max)
                  (emacsvox-xslt-params-from-xpath (cadr stage) url)
                  (or rest no-comment)))
        (emacsvox-xslt--replace-input source start end)))))

;;;  Functions:

(defun emacsvox-xslt--program ()
  "Return the configured converter or report the missing tool."
  (or (and emacsvox-xslt (executable-find emacsvox-xslt))
      (user-error "This transformation needs xsltproc")))

(defvar emacsvox-xslt--termination-message nil
  "Explanation when the current stylesheet explicitly terminates processing.")

(defun emacsvox-xslt--check (status &optional allow-empty)
  "Check STATUS and the current output before using a transformation.
ALLOW-EMPTY is for attribute lists that can legitimately be empty."
  ;; xsltproc returns 10 for an xsl:message with terminate="yes".
  (when (and (equal 10 status) emacsvox-xslt--termination-message)
    (user-error "%s" emacsvox-xslt--termination-message))
  (unless (equal 0 status)
    (user-error "XSLT transformation failed. Check the document and stylesheet"))
  (unless (or allow-empty
              (save-excursion
                (goto-char (point-min))
                (re-search-forward "[^ \t\r\n\0]" nil t)))
    (user-error "XSLT transformation produced no output")))

(defvar emacsvox-xslt--last-errors nil
  "Last converter error buffer and its character modification tick.")

(defun emacsvox-xslt--error-target ()
  "Reuse unedited converter diagnostics or reserve a separate buffer name."
  (let ((previous (car emacsvox-xslt--last-errors)))
    (if (and (buffer-live-p previous)
             (with-current-buffer previous
               (and (not buffer-file-name) (not buffer-read-only)
                    (not (buffer-narrowed-p))
                    (equal (cdr emacsvox-xslt--last-errors)
                           (buffer-chars-modified-tick)))))
        previous
      ;; Let the shell create it only if the converter writes diagnostics.
      (generate-new-buffer-name "*xslt errors*"))))

(defun emacsvox-xslt--convert (command &optional allow-empty)
  "Run COMMAND in a temporary buffer and check the result.
Use ALLOW-EMPTY for attribute lists.  With an explicit output buffer,
`shell-command' can return a buffer position instead of the exit code."
  (let* ((inhibit-message t) (emacsvox-speak-messages nil)
         (target (and emacsvox-xslt-keep-errors (emacsvox-xslt--error-target)))
         (status (shell-command-on-region
                  (point-min) (point-max) command (current-buffer) 'replace target)))
    (when-let* ((errors (and target (get-buffer target))))
      (with-current-buffer errors
        (setq emacsvox-xslt--last-errors (cons errors (buffer-chars-modified-tick))))
      (bury-buffer errors))
    (emacsvox-xslt--check status allow-empty)))

(defun emacsvox-xslt--transform (xsl start end params no-comment &optional unique)
  "Transform START to END with XSL and PARAMS before replacing the input.
Honor NO-COMMENT.  For UNIQUE, return a sorted list of distinct lines."
  (let* ((command
          (format "%s %s %s %s - %s"
                  (shell-quote-argument (emacsvox-xslt--program))
                  (or emacsvox-xslt-options "")
                  (mapconcat (lambda (pair) (format "--param %s %s" (car pair) (cdr pair)))
                             params " ")
                  (shell-quote-argument xsl)
                  (if emacsvox-xslt-keep-errors "" "2>/dev/null")))
         (source (current-buffer))
         (coding-system-for-write 'utf-8)
         (coding-system-for-read 'utf-8))
    (when (> start end) (cl-rotatef start end))
    (with-temp-buffer
      (insert-buffer-substring-no-properties source start end)
      (emacsvox-xslt--convert command unique)
      (when unique
        (sort-lines nil (point-min) (point-max))
        (delete-duplicate-lines (point-min) (point-max)))
      (unless no-comment
        (goto-char (point-max))
        (insert (format "<!--\n %s \n-->\n" command)))
      (emacsvox-xslt--replace-input source start end))
    source))

;;;###autoload
(defun emacsvox-xslt-region (xsl start end &optional params no-comment)
  "Apply XSLT transformation to region and replace it with the result.  "
  (with-silent-modifications
    (emacsvox-xslt--transform xsl start end params no-comment)))

(defun emacsvox-xslt-run (xsl &optional start end)
  "Run xslt on region, and return output filtered by sort -u.
Region defaults to entire buffer."
  (emacsvox-xslt--transform xsl (or start (point-min)) (or end (point-max)) nil t t))

(defun emacsvox-xslt--fetch (url)
  "Insert the complete response for URL or stop before conversion."
  (let ((curl (or (executable-find "curl")
                  (user-error "Retrieving this document needs curl")))
        (coding-system-for-read 'no-conversion))
    ;; Keep the original bytes so the HTML parser can use the declared encoding.
    (unless (equal 0 (call-process curl nil '(t nil) nil
                                   "--silent" "--fail" "--globoff" "--" url))
      (user-error "Could not retrieve the document for XSLT"))
    (when (zerop (buffer-size))
      (user-error "No document body to transform"))))

(defun emacsvox-xslt--result (command &optional no-comment replace-nulls url)
  "Collect COMMAND in a fresh buffer and release it on error or quit.
Honor NO-COMMENT and REPLACE-NULLS for HTML results.
If URL supplies the input, check the download separately from COMMAND."
  (let ((result (generate-new-buffer " *xslt result*"))
        (coding-system-for-write (if url 'no-conversion 'utf-8))
        (coding-system-for-read 'utf-8)
        ready)
    (unwind-protect
        (with-current-buffer result
          (when url (emacsvox-xslt--fetch url))
          (emacsvox-xslt--convert command)
          (when replace-nulls
            (goto-char (point-min))
            (while (search-forward "\0" nil t)
              (replace-match " ")))
          (unless no-comment
            (goto-char (point-max))
            (insert (format "<!--\n %s \n-->\n" command)))
          (set-buffer-modified-p nil)
          (goto-char (point-min))
          (setq ready t)
          result)
      (unless ready (kill-buffer result)))))

;;;###autoload
(defun emacsvox-xslt-url (xsl url &optional params no-comment)
  "Apply XSLT transformation to url
and return the results in a newly created buffer. "
  (emacsvox-xslt--result
   (format "%s %s --html --novalid %s - %s"
           (shell-quote-argument (emacsvox-xslt--program))
           (mapconcat (lambda (pair) (format "--param %s %s" (car pair) (cdr pair)))
                      params " ")
           (shell-quote-argument xsl)
           (if emacsvox-xslt-keep-errors "" "2>/dev/null"))
   no-comment emacsvox-xslt-nuke-null-char url))

(declare-function emacsvox-eww--browse-with-reader "emacsvox-eww")
(defvar url-http-response-status)

(defun emacsvox-xslt-pipeline-url (specs url &optional  no-comment)
  "Apply XSLT transformation to url
and browse the results.
Argument `specs' is a list of elements of the form
`(xsl xpath)'.
  This uses XSLT processor xsltproc available as
part of the libxslt package."
  (let ((result (url-retrieve-synchronously url)))
    (unless (buffer-live-p result)
      (user-error "Could not retrieve the document for XSLT"))
    (unwind-protect
        (with-current-buffer result
          (when (and (numberp (bound-and-true-p url-http-response-status))
                     (>= url-http-response-status 400))
            (user-error "Document retrieval failed with HTTP %d" url-http-response-status))
          (goto-char (point-min))
          (unless (and (re-search-forward "\r?\n\r?\n" nil t) (not (eobp)))
            (user-error "No document body to transform"))
          (emacsvox-xslt--pipeline specs url no-comment)
          (delete-region (point-min) (point))
          (require 'emacsvox-eww)
          (let ((emacsvox-we-xsl-p nil))
            (emacsvox-eww--browse-with-reader (lambda () nil) nil t)))
      (when (buffer-live-p result) (kill-buffer result)))))

;;;###autoload
(defun emacsvox-xslt-xml-url (xsl url &optional params)
  "Apply XSLT transformation to XML url
and return the results in a newly created buffer. "
  (emacsvox-xslt--result
   (format "%s %s --novalid %s %s %s"
           (shell-quote-argument (emacsvox-xslt--program))
           (mapconcat (lambda (pair) (format "--param %s %s" (car pair) (cdr pair)))
                      params " ")
           (shell-quote-argument xsl)
           (shell-quote-argument url)
           (if emacsvox-xslt-keep-errors "" "2>/dev/null"))
   ;; Text output also supplies playlists.  Never add the command or
   ;; feed address as extra entries.
   t))

;;; handle charent
(defvar emacsvox-xslt-charent-alist
  '(("&lt;" . "<")
    ("&gt;" . ">")
    ("&quot;" . "\"")
    ("&apos;" . "'")
    ("&amp;" . "&"))
  "Entities to unescape when treating badly escaped XML.")

(defun emacsvox-xslt-unescape-charent (start end)
  "Clean up charents in XML."
  (save-excursion
    (save-restriction
      ;; The accessible end follows the text as each entity shrinks.
      (narrow-to-region start end)
      (let ((case-fold-search nil))
        (pcase-dolist (`(,entity . ,replacement) emacsvox-xslt-charent-alist)
          (goto-char (point-min))
          (while (search-forward entity nil t)
            (replace-match replacement t t)))))))

;;;  interactive commands:

(declare-function emacsvox-eww--browse-with-transform "emacsvox-eww")
(declare-function emacsvox-eww--read-first-window "emacsvox-eww")

(defun emacsvox-xslt--preview (&optional speak)
  "Open this transformed buffer in EWW and optionally SPEAK the first window.
Read the local preview before its temporary file goes away."
  (let ((eww-retrieve-command nil) (emacsvox-we-xsl-p nil)
        (browse-url-browser-function 'eww-browse-url)
        (browse-url-new-window-flag (or (buffer-live-p (get-buffer "*eww*"))
                                        browse-url-new-window-flag)))
    (if speak
        (progn
          (require 'emacsvox-eww)
          (emacsvox-eww--browse-with-reader
           (lambda () (emacsvox-eww--read-first-window)) nil t))
      (browse-url-of-buffer))))

;;;###autoload
(defun emacsvox-xslt-view-file(style file)
  "Transform `file' using `style' and preview via browse-url."
  (interactive
   (list
    (read-file-name "Style File: " emacsvox-xslt-directory)
    (read-file-name "File:")))
  
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8)
          (coding-system-for-write 'utf-8)
          (buffer-file-coding-system 'utf-8))
      (emacsvox-xslt--check
       (call-process (emacsvox-xslt--program) nil '(t nil) nil
                     "--novalid" "--nonet" "--stringparam" "base"
                     (browse-url-file-url (expand-file-name file)) style file))
      (emacsvox-xslt--preview))))
;;;###autoload
(defun emacsvox-xslt-view-rss-file (file)
  "View RSS file."
  (interactive "fRSS File:")
  
  (funcall-interactively
   'emacsvox-xslt-view-file
   emacsvox-rss-xsl file))

;;;###autoload
(defun emacsvox-xslt-view-atom-file (file)
  "View Atom file."
  (interactive "fAtom File:")
  
  (funcall-interactively
   'emacsvox-xslt-view-file
   emacsvox-atom-xsl file))

;;;###autoload
(defun emacsvox-xslt-view (style url)
  "Browse URL with specified XSL style."
  (interactive
   (list
    (expand-file-name
     (read-file-name "XSL Transformation: "))
    (ems--read-url)))
  
  (require 'emacsvox-eww)
  (emacsvox-eww--browse-with-transform url (emacsvox-xslt-make-xsl-transformer style)))

(defun emacsvox-xslt-view-xml (style url &optional unescape-charent)
  "Browse XML URL with specified XSL style."
  (interactive
   (list
    (emacsvox-xslt-read)
    (ems--read-url)
    current-prefix-arg))
  (let ((result (emacsvox-xslt-xml-url
                 style url (list (emacsvox-xslt--string-param "base" url))))
        (speak (called-interactively-p 'interactive)))
    (unwind-protect
        (with-current-buffer result
          (when unescape-charent
            (emacsvox-xslt-unescape-charent (point-min) (point-max)))
          (emacsvox-xslt--preview speak))
      (when (buffer-live-p result) (kill-buffer result)))))

(defun emacsvox-xslt-view-region (style start end &optional unescape-charent)
  "Browse XML region with specified XSL style."
  (interactive
   (list
    (emacsvox-xslt-read)
    (point)
    (mark)
    current-prefix-arg))
  ;; The transform replaces its input.  Keep it and the browser's
  ;; temporary file separate from the document being edited.
  (let ((text (buffer-substring-no-properties start end))
        ;; The HTML parser folds tag names and accepts malformed XML.
        (emacsvox-xslt-options "--nonet --novalid --encoding utf-8"))
    (with-temp-buffer
      (insert text)
      (emacsvox-xslt-region style (point-min) (point-max) nil t)
      (when unescape-charent
        (emacsvox-xslt-unescape-charent (point-min) (point-max)))
      (emacsvox-xslt--preview))))

(provide 'emacsvox-xslt)

;;; emacsvox-xslt.el ends here
