;;; g-utils.el --- Google Client Utilities  -*- lexical-binding: t; -*-

;; Copyright (c) 2006 and later, Google Inc.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: BSD-3-Clause

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Google   Atom API, Google Services
;; URL: https://github.com/bartbunting/emacsvox

;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions
;; are met:

;;     * Redistributions of source code must retain the above
;;       copyright notice, this list of conditions and the following
;;       disclaimer.  * Redistributions in binary form must reproduce
;;       the above copyright notice, this list of conditions and the
;;       following disclaimer in the documentation and/or other
;;       materials provided with the distribution.  * The name of the
;;       author may not be used to endorse or promote products derived
;;       from this software without specific prior written permission.

;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
;; "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
;; LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
;; FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
;; COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
;; INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
;; (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
;; SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
;; HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT,
;; STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
;; ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED
;; OF THE POSSIBILITY OF SUCH DAMAGE.

;;; Commentary:
;; Common Code  e.g. helper functions.
;; Used by modules like gphoto, gblogger etc.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'json)
(require 'url-util)
(unless emacsvox-curl (warn "This module will not work without Curl."))
;;;  Customizations:

(defvar g-scratch-buffer" *g scratch*"
  "Scratch buffer we do authentication work.")

(defvar g-curl-options
  (concat "--http1.0 --compressed --silent --location --location-trusted "
          "--max-time 4 --connect-timeout 1")
  "Common options to pass to all Curl invocations.")

(defvar g-html-handler 'browse-url-of-buffer
  "Function that processes HTML.
Receives buffer containing HTML as its argument.")

(defvar g-cookie-options)

(defcustom g-cookie-jar
  nil
  "Cookie jar used for Google services.
Customize this to live on your local disk."
  :type 'file
  :set #'(lambda (sym val)
           
           (setq g-cookie-options
                 (format "--cookie %s --cookie-jar %s"
                         val val))
           (set-default sym val))
  :group 'g)

(defun g-cookie-jar ()
  "Return our cookie jar."
  

  (unless g-cookie-jar (setq g-cookie-jar (make-temp-file ".g-cookie-jar")))
  g-cookie-jar)

(defvar g-cookie-options
  (format "--cookie %s --cookie-jar %s"
          g-cookie-jar g-cookie-jar)
  "Options to pass for using our cookie jar.")

(defun g-cookie-options ()
  "Return cookie jar options."
  
  (unless g-cookie-options
    (setq g-cookie-options
          (format "--cookie %s --cookie-jar %s"
                  (g-cookie-jar) (g-cookie-jar))))
  g-cookie-options)

(defvar g-curl-debug nil "Set to T to see Curl stderr output.")

;;;   buffer bytes rather than buffer size

;; buffer-size returns number of chars.
;; this helper returns number of bytes.
(defun g-buffer-bytes (&optional buffer)
  "Return number of bytes in a buffer."
  (save-excursion
    (and buffer (set-buffer buffer))
    (1- (position-bytes (point-max)))))

;;;  debug helpers

(defun g-curl-debug ()
  "Determines if we show stderr output."
  
  (if g-curl-debug
      ""
    " 2>/dev/null"))

;;;  url encode:

(declare-function emacsvox--plain-yank-choice "emacsvox-input-protection")

(defun g--query-text (str)
  "Keep explicit speech marks from STR without importing editing properties."
  (if (not (object-intervals str)) str
    (require 'emacsvox-input-protection)
    (emacsvox--plain-yank-choice str)))

(defun g--encode-parts (str encoder)
  "Encode STR with ENCODER, keeping speech marks on each escape."
  (let ((parts (object-intervals (g--query-text str))))
    (if (null parts)
        (funcall encoder (substring-no-properties str))
      (mapconcat
       (pcase-lambda (`(,start ,end ,props))
         (apply #'propertize
                (funcall encoder (substring-no-properties str start end))
                props))
       parts))))

(defun g--encoded-api-key (key)
  "Encode KEY for one request and protect it in feedback records."
  (if (stringp key) (propertize (url-hexify-string key) 'secret t) ""))

(defun g--decode-url-value (value)
  "Decode one UTF-8 URL VALUE, preserving literal plus signs and speech marks."
  (save-match-data
    (let ((text (g--query-text value))
          (case-fold-search t))
      (if (not (object-intervals text))
          (decode-coding-string
           (url-unhex-string (if (multibyte-string-p text)
                                 (encode-coding-string text 'utf-8-unix)
                               text))
           'utf-8-unix)
        ;; A mark can start inside a hex pair or a UTF-8 sequence.
        (replace-regexp-in-string
         "%[0-9a-f][0-9a-f]\\(?:%[89ab][0-9a-f]\\)*"
         (lambda (escape)
           (let ((char (decode-coding-string
                        (save-match-data (url-unhex-string escape)) 'utf-8-unix)))
             (dolist (part (object-intervals escape))
               (add-text-properties 0 (length char) (nth 2 part) char))
             char))
         text t t)))))

(defun g-url-encode (str)
  "Encode STR as UTF-8 form data, using plus for spaces."
  (g--encode-parts
   str
   (lambda (part)
     (mapconcat
      (lambda (byte)
        (cond ((= byte ?\s) "+")
              ((or (<= ?a byte ?z) (<= ?A byte ?Z) (<= ?0 byte ?9))
               (char-to-string byte))
              (t (format "%%%02X" byte))))
      (if (multibyte-string-p part)
          (encode-coding-string part 'utf-8-unix)
        part)))))

;;;  transform region

(defvar emacsvox-xslt-options)
(declare-function emacsvox-xslt--transform "emacsvox-xslt")

(defun g-xsl-transform-region (start end xsl)
  "Replace region by result of transforming via XSL."
  (require 'emacsvox-xslt)
  (let ((emacsvox-xslt-options "--nonet --novalid --encoding utf-8"))
    (emacsvox-xslt--transform xsl start end nil t)
    0))

;;;  html unescape

(defvar g-html-charent-alist
  '(("&lt;" . "<")
    ("&gt;" . ">")
    ("&quot;" . "\"")
    ("&apos;" . "'") ("&amp;" . "&"))
  "Alist of HTML character entities to unescape.")

(defun g--replace-html-entities (start end pairs)
  "Replace each source in PAIRS once between START and END."
  (save-excursion
    (save-match-data
      (save-restriction
        (narrow-to-region start end)
        (goto-char (point-min))
        (let ((case-fold-search nil)
              (pattern (regexp-opt (mapcar #'car pairs))))
          (while (re-search-forward pattern nil t)
            (replace-match (cdr (assoc (match-string-no-properties 0) pairs)) t t)))))))

(defun g-html-unescape-region (start end)
  "Unescape HTML entities."
  (g--replace-html-entities start end g-html-charent-alist))

(defun g-html-escape-region (start end)
  "Escape HTML entities."
  (g--replace-html-entities
   start end (mapcar (lambda (pair) (cons (cdr pair) (car pair))) g-html-charent-alist)))

;;;  json conveniences:

(defun g-json-get (key object)
  "Return object.key from json object or nil if not found.
Key must be a symbol.
For using string keys, use g-json-lookup."
  (cdr (assq key object)))
(defun g-json-get-string (key object)
  "Return empty string instead of nil for false."
  (or (g-json-get key object) ""))

;; Make sure to call json-read
;; with json-key-type bound to 'string before using this:

(defun g-json-lookup (key object)
  "Return object.key from json object or nil if not found.
Key  is a string of  the form a.b.c"
  (let ((name  (mapcar #'intern (split-string key "\\." 'omit-null)))
        (v object))
    (while (and name
                (setq v (cdr (assq (car name) v))))
      (setq name (cdr name)))
    (cond
     ((null name) v)
     (t nil))))

(defun g-json-path-lookup (path object)
  "Return objectat path from json object or nil if not
found. Path is a string of the form a.b.[1].c. [n] denotes array
references, poor-man's xpath."
  (let ((name    (split-string path "\\." 'omit-null))
        (key nil)
        (v object))
    (while (and name
                (setq key (car name)))
      (cond
       ((char-equal  (aref  key 0) ?\[)
        (setq v (aref  v (read (substring    key 1 -1)))))
       (t
        (setq key (intern key))
        (setq v (cdr (assq key v)))))
      (setq name (cdr name)))
    (cond
     ((null name) v)
     (t nil))))

(defun g-json-lookup-string  (key object)
  "Like g-json-lookup, but returns empty string for nil."
  (or (g-json-lookup key object) ""))

;;;  helper macros

(defmacro g-using-scratch(&rest body)
  "Evaluate forms in a  ready to use temporary buffer."
  (declare (indent 1) (debug t))
  (let ((scratch (make-symbol "scratch")))
    `(let ((,scratch (generate-new-buffer g-scratch-buffer t))
           (default-process-coding-system (cons 'utf-8 'utf-8)))
       (unwind-protect
           (with-current-buffer ,scratch
             (buffer-disable-undo)
             ,@body)
         (when (buffer-live-p ,scratch) (kill-buffer ,scratch))))))

(defun g--read-response (command)
  "Run COMMAND in a temporary buffer and check the response before using it."
  (let ((status (call-process shell-file-name nil '(t nil) nil
                              shell-command-switch command)))
    (unless (equal 0 status) (user-error "Web request failed with status %s" status)))
  (unless (save-excursion
            (goto-char (point-min))
            (re-search-forward "[^ \t\r\n\0]" nil t))
    (user-error "The web request returned no content")))

(defun g-get-result (command)
  "Run command and return its output."
  
  (g-using-scratch
   (set-buffer-multibyte nil)        ;return raw binary string
   (g--read-response command)
   (buffer-string)))

(defun g-json-get-result (command)
  "Get command results and return json object read from string."
  (cond
   ((fboundp 'json-parse-string)        ; emacs 27.1
    (json-parse-string (g-get-result command) :object-type 'alist))
   (t
    (json-read-from-string (g-get-result command)))))

(defun g--curl-command (url)
  "Build a curl command that retrieves just URL and checks the HTTP status."
  (unless emacsvox-curl (user-error "Curl is unavailable"))
  (format "%s %s --fail --globoff -- %s" (shell-quote-argument emacsvox-curl)
          g-curl-options (shell-quote-argument url)))

(defun g-json-from-url (url)
  "Return JSON read from URL."
  (g-json-get-result (g--curl-command url)))

(defun g-display-result (command style)
  "Display result retrieved by command using specified style.
Typically, content is pulled using Curl , converted to HTML using style  and
  previewed via `g-html-handler'."
  
  (g-using-scratch
   (g--read-response command)
   (when style
     (g-xsl-transform-region (point-min) (point-max) style))
   (funcall g-html-handler (current-buffer))))

(defun g-display-xml-buffer (buffer style)
  "Display XML buffer  using specified style.
XML  is transformed via style
  and previewed via `g-html-handler'."
  
  (if (not style)
      (with-current-buffer buffer (funcall g-html-handler (current-buffer)))
    (with-temp-buffer
      (insert-buffer-substring-no-properties buffer)
      (g-xsl-transform-region (point-min) (point-max) style)
      (funcall g-html-handler (current-buffer)))))

;;;   HTTP Headers:
(defvar g-curl-atom-header
  "--header 'Content-Type: application/atom+xml' --header 'GData-Version: 2'"
  "Content type header for application/atom+xml")

(defvar g-curl-data-binary
  "--data-binary"
  "Curl option for binary data.")

(defvar g-mime-separator
  "--===-=-="
  "Mime separator.")

(defvar g-curl-image-options
  "--http1.0 --data-binary @%s -H 'Content-Type: image/jpeg' -H 'Slug: %s'"
  "Curl options for uploading images.")

(defvar g-crlf-pair
  (format "%c%c%c%c" 13 10 13  10)
  "HTTP headers are ended by a CRLF pair.
Note that in the Curl output, we see lf rather than crlf.")

(defun g-http-headers (start end)
  "Parse HTTP headers in region and return an alist."
  
  (goto-char start)
  (when (search-forward g-crlf-pair end 'no-error)
    (setq end (point)))
  (save-restriction
    (narrow-to-region start end)
    (let ((headers nil)
          (pos nil)
          (fields nil))    (goto-char (point-min))
          (when (looking-at "HTTP/[0-9.]+")
            (skip-syntax-forward "^ ")
            (skip-syntax-forward " ")
            (setq pos (point))
            (skip-syntax-forward "^ ")
            (push
             (cons "Status"
                   (buffer-substring-no-properties
                    pos (point)))
             headers)
            (forward-line 1))
          (while (not (eobp))
            (setq fields
                  (split-string (buffer-substring-no-properties
                                 (line-beginning-position)
                                 (line-end-position))
                                ": "))
            (when (= 2 (length fields))
              (push
               (cons (cl-first fields) (cl-second fields))
               headers))
            (forward-line 1))
          headers)))

(defun g-http-body (start end)
  "Return body from HTTP response."
  
  (goto-char start)
  (cond
   ((search-forward g-crlf-pair end 'no-error)
    (buffer-substring-no-properties (point) end))
   (t "")))

(defun g-http-header (name header-alist)
  "Return specified header from headers-alist."
  (when (assoc name header-alist) (cdr (assoc name header-alist))))

;;;  collect content from user via special buffer:
(defvar g-user-edit-buffer " *User Input*"
  "Special buffer used to read  user input.")

(defun g-get-user-input ()
  "Pop up a temporary buffer and collect user input."
  (let ((input (generate-new-buffer g-user-edit-buffer)))
    (unwind-protect
        (save-window-excursion
          (pop-to-buffer input)
          (local-set-key (kbd "C-c C-c") #'exit-recursive-edit)
          (message "Press C-c C-c when done.")
          (recursive-edit)
          (when (buffer-live-p input)
            (with-current-buffer input (buffer-string))))
      (when (buffer-live-p input) (kill-buffer input)))))

;;;  convert html to text

(defun g-html-string (html-string)
  "Return formatted string."
  (with-temp-buffer
    (insert html-string)
    (shr-render-region  (point-min) (point-max))
    (buffer-string)))

(provide 'g-utils)

;;; g-utils.el ends here
