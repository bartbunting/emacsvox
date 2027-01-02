;;; gweb.el --- Google Search  -*- lexical-binding: t; -*-

;; Copyright (c) 2006 and later, Google Inc.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: BSD-3-Clause

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Google   AJAX API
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
;; Provide Google services --- such as search,
;; search-based completion etc.  For use from within Emacs tools.
;; This is meant to be fast and efficient --- and uses WebAPIs as
;; opposed to HTML scraping.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'json)
(require 'g-utils)

;;;  Customizations

;;;  Variables

(defvar emacsvox-google-query)

(defvar gweb-referer "https://github.com/bartbunting/emacsvox"
  "Referer URL to send to the API.")
(defvar gweb-history nil
  "History of Google Search queries.")

(put 'gweb-history 'history-length 100)
(put 'gweb-history 'history-delete-duplicates t)

(defvar gweb-completion-flag nil
  "Flag that records  Google Suggest in progress.")
;; This is dynamically scoped:
(defvar gweb-completion-corpus ""
  "Corpus to use for completion. Let-bind this for using a different
  corpus.
Default == Web Search.
yt == Youtube .
n == News.")

;;;  google suggest helper:

(defvar gweb-g-suggest-url
  "http://suggestqueries.google.com/complete/search?ds=%s&q=%s&client=chrome"
  "Query Suggest: ds param is empty for Search, Youtube: yt, News: n")

(defun gweb-suggest (input &optional corpus)
  "Get completion list from Google Suggest."
  
  (unless corpus (setq corpus gweb-completion-corpus))
  (when input
    (let* ((url (format gweb-g-suggest-url corpus (g-url-encode input)))
           (js (g-json-from-url url)))
      (when (and (vectorp js) (length> js 1) (vectorp (aref js 1)))
        (cl-loop for candidate across (aref js 1)
                 when (stringp candidate)
                 collect (replace-regexp-in-string "</?b>" "" candidate))))))

(defvar gweb-google-suggest-metadata
  '(metadata .
             (
              ;; Google suggest returns suggestions already sorted
              (display-sort-function . identity)
                                        ; add annots function here
              ))
  "Metadata returned by google-suggest completer.")

(defun gweb-suggest-completer (string predicate action)
  "Generate completions using Google Suggest. "
  
  (cond
   ((eq action 'metadata) gweb-google-suggest-metadata)
   ((and (stringp string) (length> string 0) (sit-for 0.2))
    (let ((window (minibuffer-selected-window)))
      (with-current-buffer (if (window-live-p window)
                               (window-buffer window)
                             (current-buffer))
        ;; Suggestions are optional.  Leave the typed query available.
        (complete-with-action
         action
         (condition-case nil
             (gweb-suggest string gweb-completion-corpus)
           ((file-error user-error json-error) nil))
         string predicate))))))

(defun gweb--autocomplete-helper (&optional prompt raw)
  "Read a query with PROMPT and suggestions from the current corpus.
If RAW is non-nil, leave encoding to the caller."
  (let ((gweb-completion-flag t)
        (completion-ignore-case t)
        (minibuffer-allow-text-properties t)
        (query nil))
    (setq gweb-history (cl-remove-duplicates gweb-history :test #'string-equal))
    (setq query
          (completing-read
           (or prompt "Google: ")
           'gweb-suggest-completer      ; collection
           nil nil                      ; predicate required-match
           (and mark-active (thing-at-point 'word))
           'gweb-history))
    (if raw (g--query-text query) (g-url-encode query))))

(defun gweb-google-autocomplete (&optional prompt)
  "Autocomplete using Google Search corpus."
  
  (tts-stop 'all)
  (let ((gweb-completion-corpus ""))
    (setq-local emacsvox-google-query
                (gweb--autocomplete-helper (or prompt "Google: ")))))

(defun gweb--read-youtube-query (&optional prompt)
  "Read a YouTube search with PROMPT and return the original words."
  (let ((gweb-completion-corpus "yt"))
    (gweb--autocomplete-helper (or prompt "YouTube: ") t)))

(defun gweb-youtube-autocomplete (&optional prompt)
  "Autocomplete using Youtube Search corpus."
  (g-url-encode (gweb--read-youtube-query prompt)))

(defun gweb-news-autocomplete (&optional prompt)
  "Autocomplete using News Search corpus."
  (let ((gweb-completion-corpus "n"))
    (gweb--autocomplete-helper (or prompt "News: "))))
(defun gweb--completion-around (orig-fun args)
  "Insert a space and echo the word in a Google search prompt.
In other prompts leave completion and feedback to ORIG-FUN with ARGS."
  (if gweb-completion-flag
      (prog1 (insert-char ?\s)
        (emacsvox-speak-word))
    (apply orig-fun args)))

(defun gweb--advice-ido-complete-space-around (orig-fun &rest args)
  "Adapt `ido-complete-space' for Google completion."
  (gweb--completion-around orig-fun args))

(defun gweb--advice-minibuffer-complete-word-around (orig-fun &rest args)
  "Adapt `minibuffer-complete-word' for Google completion."
  (gweb--completion-around orig-fun args))

(defconst gweb--completion-advice
  '((ido-complete-space :around
     gweb--advice-ido-complete-space-around)
    (minibuffer-complete-word :around
     gweb--advice-minibuffer-complete-word-around))
  "Current completion targets and their native Gweb advice functions.")

(defun gweb--install-completion-advice ()
  "Install Gweb advice for completion features loaded so far."
  (dolist (entry gweb--completion-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . gweb)))))))

(dolist (feature '(ido minibuffer))
  (eval `(with-eval-after-load ',feature
           (gweb--install-completion-advice))))

(gweb--install-completion-advice)

(provide 'gweb)

;;; gweb.el ends here
