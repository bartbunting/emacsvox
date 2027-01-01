;;; emacsvox-google.el --- Google Search Tools  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop google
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
;; There are a number of search tools that can be implemented on
;; the Google search page --- in a JS-powered browser, these
;; show up as the Google tool-belt.
;; This module implements a minor mode for use in Google result
;; pages that enables these tools via single keyboard commands.
;; Originally all options were available as tbs=p:v
;; Now, some specialized searches, e.g. blog search are tbm=
;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-google-query)
(defvar emacsvox-websearch-google-options)
(defvar gmaps-current-radius)

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(eval-when-compile (require 'derived))
(require 'emacsvox-preamble)
(require 'emacsvox-we)
(require 'gweb)
(require 'url-parse)
(require 'xml)

(defconst ems--google-filter
  '("main")
  "Ids of nodes we keep in Google results page.")

;;;  Data Structures

;; One tool on a tool-belt

(cl-defstruct ems--g-tool
  name ; human readable
  param ; url param bit
  range ; range of possible values
  default
  value ; current setting
  type ;tbs/tbm
  )

(defvar-local emacsvox-google-query nil
  "Current Google Query. ")

(defvar-local emacsvox-google-toolbelt nil
  "List of tools on the toolbelt.")

(defun emacsvox-google-toolbelt-to-tbm (belt)
  "Return value for use in tbm parameter in search queries."
  (let
      ((settings
        (delq nil
              (mapcar
               #'(lambda (tool)
                   (when (eq 'tbm (ems--g-tool-type tool))
                     (cond
                      ((equal (ems--g-tool-value tool)
                              (ems--g-tool-default tool))
                       nil)
                      (t (format "%s"
                                 (ems--g-tool-param tool))))))
               belt))))
    (when settings
      (concat "&tbm="
              (mapconcat #'identity settings ",")))))

(defun emacsvox-google-toolbelt-to-tbs (belt)
  "Return value for use in tbs parameter in search queries."
  (let
      ((settings
        (delq nil
              (mapcar
               #'(lambda (tool)
                   (when (eq 'tbs (ems--g-tool-type tool))
                     (cond
                      ((equal (ems--g-tool-value tool)
                              (ems--g-tool-default tool))
                       nil)
                      (t (format "%s:%s"
                                 (ems--g-tool-param tool)
                                 (ems--g-tool-value tool))))))
               belt))))
    (when settings
      (concat "&tbs="
              (mapconcat #'identity settings ",")))))
(defvar-local emacsvox-google-toolbelt-names  nil
  "Cache of available toolbelt names.")

(defun emacsvox-google-toolbelt ()
  "Returns buffer-local toolbelt or a a newly initialized toolbelt."
  
  (or emacsvox-google-toolbelt
      (setq
       emacsvox-google-toolbelt
       (list
        ;; video vid: 1/0
        (make-ems--g-tool
         :name "video"
         :param "vid"
         :range '(0 1)
         :default 0
         :type 'tbm
         :value 0)
        ;; discussions/forums
        (make-ems--g-tool
         :name "group-discussions"
         :param "dsc"
         :range '(0 1)
         :default 0
         :value 0
         :type 'tbm)
        ;;;In-Depth Article
        (make-ems--g-tool
         :name "in-depth"
         :param "ida"
         :range '(0 1)
         :default 0
         :value 0
         :type 'tbs)

        ;; Books mode
        (make-ems--g-tool
         :name "books"
         :param "bks"
         :range '(0 1)
         :default 0
         :type 'tbm
         :value 0)
        ;; epub
        (make-ems--g-tool
         :name "books-format"
         :param "bft"
         :range '("p" "e")
         :default "e"
         :type 'tbs
         :value "e")
        ;; Books viewability
        (make-ems--g-tool
         :name "books-viewability"
         :param "bkv"
         :range '("a" "f")
         :default "a"
         :value "a"
         :type 'tbs)
        ;; Book Type
        (make-ems--g-tool
         :name "books-type"
         :param "bkt"
         :range '("b" "p" "m")
         :default "b"
         :value "b"
         :type 'tbs)
        ;; Forums Mode
        (make-ems--g-tool
         :name "forums"
         :param "frm"
         :range '(0 1)
         :default 0
         :value 0
         :type 'tbs)
        ;; News Mode
        (make-ems--g-tool
         :name "news"
         :param "nws"
         :range '(0 1)
         :default 0
         :value 0
         :type 'tbm)
        ;; Reviews
        (make-ems--g-tool
         :name "reviews"
         :param "rvw"
         :range '(0 1)
         :default 0
         :value 0
         :type 'tbs)
        ;; Web History Visited
        (make-ems--g-tool
         :name "web-history-visited"
         :param "whv"
         :range '(0 1)
         :default 0
         :type 'tbs
         :value 0)
        ;; Web History Not Visited
        (make-ems--g-tool
         :name "web-history-not-visited"
         :param "whnv"
         :type 'tbs
         :range '(0 1)
         :default 0
         :value 0)
        ;; Images
        (make-ems--g-tool
         :name "images"
         :param "isch"
         :range '(0 1)
         :default 0
         :value 0
         :type 'tbm)
        ;; sort by date
        (make-ems--g-tool
         :name "sort-by-date"
         :param "std"
         :range '(0 1)
         :default 0
         :value 0
         :type 'tbs)
        ;; Timeline
        (make-ems--g-tool
         :name "timeline"
         :param "tl"
         :range '(0 1)
         :default 0
         :type 'tbs
         :value 0)
        ;; Timeline Low
        (make-ems--g-tool
         :name "timeline-low"
         :param "tll"
         :type 'tbs
         :range '("YYYY" "MM")
         :default ""
         :value "")
        ;; Timeline High
        (make-ems--g-tool
         :name "timeline-high"
         :param "tlh"
         :range '("YYYY" "mm")
         :default ""
         :type 'tbs
         :value "")
        ;; more:commercial promotion with prices
        (make-ems--g-tool
         :name "commercial"
         :param "cpk"
         :range '(0 1)
         :default 0
         :type 'tbs
         :value 0)
        ;; verbatim/literal search
        (make-ems--g-tool
         :name "literal"
         :param "li"
         :range '(0 1)
         :default 0
         :type 'tbs
         :value 0)
        ;; shopping
        (make-ems--g-tool
         :name "Shopping"
         :param "shop"
         :range '(0 1)
         :default 0
         :type 'tbm
         :value 0)
        (make-ems--g-tool
         :name "commercial-prices"
         :param "cp"
         :range '(0 1)
         :default 0
         :type 'tbs
         :value 0)
        ;; less:commercial (demotion)
        (make-ems--g-tool
         :name "non-commercial"
         :param "cdcpk"
         :range '(0 1)
         :default 0
         :type 'tbs
         :value 0)
        ;; soc
        (make-ems--g-tool
         :name "social"
         :param "sa"
         :range '(0 1)
         :default 0
         :type 'tbs
         :value 0)))))

;;;   URL Fixup

;; prefix: https://www.google.com/url?q=
;; Suffix: &sa=...

(defun emacsvox-google-canonicalize-result-url (url)
  "Strip out the actual result URL from the redirect wrapper."
  (let* ((prefix (emacsvox-google-result-url-prefix))
         (start (length prefix)))
    (if (not (string-prefix-p prefix url)) url
      (let ((value (substring url start (string-match-p "[&#]" url start))))
        (if (string-empty-p value) url (g--decode-url-value value))))))

(defun emacsvox-google-result-url-prefix ()
  "Return prefix of result urls."
  "https://www.google.com/url?q=")

;;; Cache query, toolbelt

(defvar eww-data)
(defvar emacsvox-eww-post-hook)

(defun emacsvox-google-cache-query (query)
  "Setup post process hook to cache google query when rendered."
  (add-hook 'emacsvox-eww-post-hook
            (lambda ()
              (setq emacsvox-google-query query)
              (when (derived-mode-p 'eww-mode)
                (setq eww-data (plist-put eww-data :emacsvox-google-query query))))
            'at-end))

(defun emacsvox-google-cache-toolbelt (belt)
  "Setup post process hook to cache google toolbelt when rendered."
  (add-hook 'emacsvox-eww-post-hook
            (lambda ()
              (setq emacsvox-google-toolbelt belt emacsvox-google-toolbelt-names nil)
              (when (derived-mode-p 'eww-mode)
                (setq eww-data (plist-put eww-data :emacsvox-google-toolbelt belt))))
            'at-end))

(defun emacsvox-google--restore-search ()
  "Restore the current page's search and clear both on an unrelated page."
  (setq emacsvox-google-query (plist-get eww-data :emacsvox-google-query)
        emacsvox-google-toolbelt (plist-get eww-data :emacsvox-google-toolbelt)
        emacsvox-google-toolbelt-names nil))

;;;   google tools

(declare-function eww-current-url "eww" nil)
(declare-function
 emacsvox-websearch-google "emacsvox-websearch" (arg1 &optional arg2))

(defun emacsvox-google--page-address (url)
  "Check URL before offering or sending it as a Google search term."
  (let* ((parsed (and (stringp url) (url-generic-parse-url url)))
         (host (and parsed (url-host parsed))))
    (unless (and host (not (string-empty-p host))
                 (member (url-type parsed) '("http" "https"))
                 (not (string-match-p "[[:cntrl:]]" url)))
      (user-error "Google search stopped. Use an HTTP or HTTPS page address"))
    (when (or (url-user parsed) (url-password parsed) (string-search "@" host))
      (user-error "Google search stopped. Remove login details from the address"))
    url))

(defun emacsvox-google-who-links-to-this-page ()
  "Search Google for links to the current web page."
  (interactive)
  (emacsvox-websearch-google
   (concat "link:" (g-url-encode (emacsvox-google--page-address (eww-current-url))))))

(defun emacsvox-google-extract-from-cache ()
  "Request the Google cache entry for the web link at point."
  (interactive)
  (browse-url
   (concat "https://webcache.googleusercontent.com/search?q=cache:"
           (g-url-encode (emacsvox-google--page-address (shr-url-at-point nil))))))

(defun emacsvox-google-on-this-site ()
  "Perform a google search restricted to the current WWW site."
  (interactive)
  (when-let* ((url (eww-current-url))
              (parsed (url-generic-parse-url url))
              ((member (url-type parsed) '("http" "https")))
              (host (url-host parsed))
              ((not (or (string-empty-p host) (string-match-p "[@[:space:]]" host)))))
    (let ((minibuffer-allow-text-properties t))
      (emacsvox-websearch-google
       (g-url-encode
        (concat "site:" host " " (read-from-minibuffer "Search this site for: ")))))))

(defvar emacsvox-google-related-uri
  "https://www.google.com/search?hl=en&num=25&q=related:")

(defun emacsvox-google-similar-to-this-page (url)
  "Ask Google to find web pages similar to URL."
  (interactive
   (let ((current (eww-current-url))
         (minibuffer-allow-text-properties t))
     (list (emacsvox-google--page-address
            (read-from-minibuffer
             "URL: " (and current (emacsvox-google--page-address current)) nil nil t)))))
  (emacsvox-we-extract-by-id
   "res" (concat emacsvox-google-related-uri
                 (g-url-encode (emacsvox-google--page-address url)))))

;;;  Interactive Commands

(defun emacsvox-google--choose-tool (belt &optional name)
  "Change one setting on a copy of BELT, prompting for NAME when omitted."
  (let* ((tools (mapcar #'copy-ems--g-tool belt))
         (key (or name (completing-read "Toolbelt: "
                                         (mapcar #'ems--g-tool-name tools) nil t)))
         (tool (cl-find key tools :key #'ems--g-tool-name :test #'equal))
         (range (if tool (ems--g-tool-range tool) (signal 'quit nil))))
    (setf (ems--g-tool-value tool)
          (cond
           ((and (listp range) (= (length range) 2))
            (if (equal (ems--g-tool-value tool) (car range)) (cadr range) (car range)))
           ((listp range) (completing-read "Set tool to: " range nil t))
           ((stringp range) (read-from-minibuffer range))
           (t (error "Unexpected type!"))))
    tools))

(declare-function emacsvox-websearch--google-page "emacsvox-websearch")

(defun emacsvox-google--apply-tool (name)
  "Run the current search with the updated setting for NAME."
  (require 'emacsvox-websearch)
  (let ((tools (emacsvox-google--choose-tool (emacsvox-google-toolbelt) name)))
    (emacsvox-websearch--google-page
     (or emacsvox-google-query (gweb-google-autocomplete)) nil tools)))

(cl-loop
 for this-tool in (emacsvox-google-toolbelt)
 for name = (ems--g-tool-name this-tool) do
 (eval
  `(defun ,(intern (format "ems--g-tb-set-%s" name)) ()
     ,(format "Change  %s in the currently active toolbelt." name)
     (interactive)
     (emacsvox-google--apply-tool ,name))))

(defun emacsvox-google-toolbelt-names ()
  "Return memoized cache of names."
  
  (or emacsvox-google-toolbelt-names
      (setq emacsvox-google-toolbelt-names
            (cl-loop
             for b in (emacsvox-google-toolbelt)
             collect (ems--g-tool-name b)))))

(defun emacsvox-google-toolbelt-names-from-toolbelt (toolbelt)
  "Return list of names in toolbelt."
  (cl-loop
   for b in toolbelt
   collect (ems--g-tool-name b)))

(defun emacsvox-google-toolbelt-change ()
  "Command to change values in the toolbelt and execute the query."
  (interactive)
  (emacsvox-google--apply-tool
   (completing-read "Toolbelt: " (emacsvox-google-toolbelt-names) nil t)))

(defun emacsvox-google-show-toolbelt()
  "Reload search page with toolbelt showing."
  (interactive)
  (let ((emacsvox-websearch-google-options "&tbo=1"))
    (emacsvox-websearch-google emacsvox-google-query)))

(declare-function emacsvox-eww--call-with-page-actions "emacsvox-eww")
(declare-function emacsvox-eww--browse-search-results "emacsvox-eww")
(declare-function emacsvox-eww--present-element "emacsvox-eww")
(declare-function emacsvox-eww--read-first-window "emacsvox-eww")
(declare-function shr-url-at-point "shr" (image-url))
(defvar emacsvox-eww-el-nav-history)

(defun emacsvox-google--read-link ()
  "Read the first heading of the selected result, even at the top."
  (when (eq (window-buffer) (current-buffer))
    (goto-char (point-min))
    (if-let* ((start (text-property-not-all (point-min) (point-max) 'h1 nil)))
        (progn
          (goto-char start)
          (setq emacsvox-eww-el-nav-history 'h1)
          (emacsvox-eww--present-element
           'h1 start (next-single-property-change start 'h1 nil (point-max)) t))
      (emacsvox-eww--read-first-window))))

(defun emacsvox-google-open-link ()
  "Open Google link under point."
  (interactive)
  (require 'emacsvox-eww)
  (let ((url (shr-url-at-point nil)))
    (cl-assert url t "No link under point.")
    (setq url (emacsvox-google-canonicalize-result-url url))
    (emacsvox-eww--call-with-page-actions
     url (list #'emacsvox-google--read-link)
     #'emacsvox-we-extract-by-id-list ems--google-filter url)))

;;;  Sign in, Sign out:

(defvar emacsvox-google-sign-out-url
  "http://www.google.com/accounts/Logout"
  "URL for signing out of Google.")

(defvar emacsvox-google-sign-in-url
  (concat
   "https://accounts.google.com/ServiceLogin"
   "?hl=en&continue=https://www.google.com/")
  "URL for signing in to Google.")

(defun emacsvox-google-sign-in ()
  "Sign in to Google."
  (interactive)
  
  (browse-url emacsvox-google-sign-in-url))

(defun emacsvox-google-sign-out ()
  "Sign out to Google."
  (interactive)
  
  (browse-url emacsvox-google-sign-out-url))

;;;   keymap

(define-prefix-command  'emacsvox-google-command
                        'emacsvox-google-keymap)
(cl-declaim (special emacsvox-google-keymap))
(cl-loop
 for k in
 '(
   ("." emacsvox-google-toolbelt-change)
   ("A" emacsvox-google-sign-in)
   ("a" emacsvox-google-sign-out)
   ("c" emacsvox-google-extract-from-cache)
   ("g" emacsvox-websearch-google)
   ("o" emacsvox-google-open-link)
   ("i" emacsvox-google-what-is-my-ip)
   ("l" emacsvox-google-who-links-to-this-page)
   ("s" emacsvox-google-similar-to-this-page)
   )
 do
 (emacsvox-keymap-update emacsvox-google-keymap k))

;;;  Advice GMaps:

(defun emacsvox--advice-gmaps-after (&rest _)
  "Provide  auditory feedback."
  (when (ems-interactive-p 'gmaps)
    (emacsvox-icon 'open-object) (emacsvox-speak-mode-line)))

(defconst emacsvox-google--result-targets
  '(gmaps-directions gmaps-driving-directions gmaps-bicycling-directions
    gmaps-walking-directions gmaps-transit-directions
    gmaps-places-nearby gmaps-places-search)
  "GMaps commands that display a result buffer.")

(dolist (target emacsvox-google--result-targets)
  (let ((advice-function
         (intern (format "emacsvox--advice-%s-after" target))))
    (eval
     `(defun ,advice-function (&rest _)
        ,(format "Provide speech feedback after `%s'." target)
        (when (ems-interactive-p ',target)
          (emacsvox-speak--read-from-point 'gmaps 'task-done))))))

(defun emacsvox--advice-gmaps-set-current-location-after (&rest _)
  "Speak the current location after setting it."
  (when (ems-interactive-p 'gmaps-set-current-location)
    (emacsvox-speak-header-line)))

(defun emacsvox--advice-gmaps-set-current-radius-after (&rest _)
  "Keep the radius message on screen without interrupting the results."
  (when (ems-interactive-p 'gmaps-set-current-radius)
    (let ((emacsvox-speak-messages nil))
      (message "Radius set to %s. " gmaps-current-radius))))

(defun emacsvox--advice-gmaps-place-details-around (orig-fun &rest args)
  "Call ORIG-FUN once, then speak the place details when interactive."
  (let ((result (apply orig-fun args)))
    (when (ems-interactive-p 'gmaps-place-details)
      (emacsvox-speak-region (point)
                             (or
                              (next-single-property-change (point)
                                                           'place-details)
                              (point-max))))
    result))

(defconst emacsvox-google--advice
  (append
   (mapcar
    (lambda (target)
      (list target :after
            (intern (format "emacsvox--advice-%s-after" target))))
    emacsvox-google--result-targets)
   '((gmaps :after emacsvox--advice-gmaps-after)
     (gmaps-set-current-location :after
      emacsvox--advice-gmaps-set-current-location-after)
     (gmaps-set-current-radius :after
      emacsvox--advice-gmaps-set-current-radius-after)
     (gmaps-place-details :around
      emacsvox--advice-gmaps-place-details-around)))
  "Current GMaps targets and their native advice functions.")

(defun emacsvox-google--install-advice ()
  "Install native advice after the bundled GMaps package loads."
  (dolist (entry emacsvox-google--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'gmaps
  (emacsvox-google--install-advice))

;;;  TTS:

(define-prefix-command 'emacsvox-google-tts)

(defvar-local emacsvox-google-tts-default-language "en-us"
  "Default language used for Google TTS.")

(defvar emacsvox-google-tts-rest-uri
  "https://www.google.com/speech-api/v1/synthesize?lang=%s&text=%s"
  "REST endpoint for network speech synthesis.")

(defun emacsvox-google--tts-check (text)
  "Stop before protected TEXT can reach a network request or a copy."
  (when (or (emacsvox-aural--marked-string-p text)
            (text-property-not-all 0 (length text) 'emacsvox-aural--masked-password nil text))
    (user-error "Google Network TTS stopped. The request contains protected text"))
  text)

(defun emacsvox-google--tts-text (text)
  "Check TEXT for network speech and omit folded and muted words."
  (emacsvox-google--tts-check text)
  (let ((voices (emacsvox-aural-voice-lock-enabled-p))
        (start 0) (size (length text)) parts)
    (while (< start size)
      (let ((end (next-property-change start text size)))
        (push (if (or (emacsvox-aural--string-invisible-p text start)
                      (and voices
                           (emacsvox-aural-voice-inaudible-p
                            (emacsvox-aural--string-style
                             text start (emacsvox-aural--string-face-snapshot text start)))))
                  " "
                (substring-no-properties text start end))
              parts)
        (setq start end)))
    (string-trim (apply #'concat (nreverse parts)))))

(defun emacsvox-google--tts-input (prompt &optional default)
  "Read network speech input with PROMPT, checking before saving history.
With DEFAULT, read a language.  Capture overlays while the prompt is open."
  (let* ((minibuffer-allow-text-properties t)
         (depth (1+ (minibuffer-depth)))
         (source nil)
         (minibuffer-exit-hook
          (cons (lambda ()
                  (when (= (minibuffer-depth) depth)
                    (setq source (emacsvox-aural-source-substring
                                  (minibuffer-prompt-end) (point-max)))))
                minibuffer-exit-hook))
         (answer (if default (read-string prompt nil t default)
                   (read-from-minibuffer prompt nil nil nil t))))
    (when source (emacsvox-google--tts-check source))
    (emacsvox-google--tts-check answer)
    (let ((public (emacsvox-google--tts-text (if (equal source answer) source answer))))
      (when (and history-add-new-input (not (string-empty-p public)))
        (add-to-history 'minibuffer-history public))
      public)))

;;;###autoload
(defun emacsvox-google-tts-speak (text &optional lang)
  "Start Google Network TTS for TEXT in language LANG and copy the URL.
With a prefix argument, ask for the language and use it in this buffer.
Stop before sending or copying a request that contains protected text."
  (interactive (list (emacsvox-google--tts-input "Text: ") current-prefix-arg))
  (let ((public (emacsvox-google--tts-text text)))
    (unless (string-empty-p public)
      (let* ((ask (and current-prefix-arg (not (stringp lang))))
             (language (emacsvox-google--tts-check
                        (if (stringp lang) lang emacsvox-google-tts-default-language)))
             (choice (if ask (emacsvox-google--tts-input "Lang: " language) language))
             (url (format emacsvox-google-tts-rest-uri
                          (url-hexify-string choice) (url-hexify-string public))))
        ;; A nil program starts a pipe even when the player is missing.
        (prog1 (start-process "google-tts" nil (or emacsvox-mpv "mpv") url)
          (when ask (setq emacsvox-google-tts-default-language choice))
          (kill-new url))))))

;;;###autoload
(defun emacsvox-google-tts-region (start end &optional ask-lang)
  "Speak the visible region from START to END using Google Network TTS.
With a prefix argument ASK-LANG, prompt for the language."
  (interactive
   (list (region-beginning) (region-end) current-prefix-arg))
  (emacsvox-google-tts-speak
   (emacsvox-aural-source-substring start end) ask-lang))

;;;###autoload
(defun emacsvox-google-tts-line (&optional lang)
  "Read the current line with Google Network TTS in language LANG."
  (interactive "P")
  (when-let* ((player (emacsvox-google-tts-region (pos-bol) (pos-eol) lang)))
    (tts-notify (number-to-string (line-number-at-pos)))
    player))

(defun emacsvox-google--tts-move (forward)
  "Read the next line with a word if FORWARD, otherwise the previous one."
  (let (target player)
    (save-excursion
      (while (not player)
        (if forward
            (progn
              (forward-line 1)
              (skip-syntax-forward "^w_")
              (when (eobp) (signal 'end-of-buffer nil)))
          (goto-char (pos-bol))
          (skip-syntax-backward "^w_")
          (when (bobp) (signal 'beginning-of-buffer nil))
          (goto-char (pos-bol)))
        (setq target (point)
              player (emacsvox-google-tts-line))))
    (goto-char target)
    player))

;;;###autoload
(defun emacsvox-google-tts-next-line ()
  "Read the next line containing a word with Google Network TTS."
  (interactive)
  (emacsvox-google--tts-move t))

;;;###autoload
(defun emacsvox-google-tts-previous-line ()
  "Read the previous line containing a word with Google Network TTS."
  (interactive)
  (emacsvox-google--tts-move nil))

(cl-declaim (special emacsvox-google-tts))
(cl-loop
 for b in
 '(("l" emacsvox-google-tts-line)
   ("p" emacsvox-google-tts-previous-line)
   ("n" emacsvox-google-tts-next-line)
   ("r" emacsvox-google-tts-region)
   ("s" emacsvox-google-tts-speak))
 do
 (emacsvox-keymap-update  emacsvox-google-tts b))

;;; repeat-mode
(map-keymap
 (lambda (_key cmd)
   (when (symbolp cmd)
     (put cmd 'repeat-map 'emacsvox-google-tts)))
 emacsvox-google-tts)

;;;  What Is My IP:

(defun emacsvox-google-what-is-my-ip ()
  "Show my public IP"
  (interactive)
  (emacsvox-websearch-google "what+is+my+ip"))

;;;  Google Knowledge Graph:

;; Google Knowledge Graph Search API
;;  G https://developers.google.com/knowledge-graph/

(defcustom emacsvox-google-kg-key  nil
  "API Key for Google Knowledge Graph."
  :type
  '(choice
    (const :tag "None" "")
    (string :tag "Key" :value ""))
  :group 'emacsvox-google)
(put 'emacsvox-google-kg-key 'emacsvox-sensitive t)

(defvar emacsvox-google-kg-rest-end-point
  (concat
   "https://kgsearch.googleapis.com/v1/entities:search"
   "?%s=%s&key=%s&indent=1&limit=%s")
  "Rest end-point for KG Search.")

(defun emacsvox-google-kg-id-uri (id)
  "Return URL for KG Search by id."
  
  (format
   emacsvox-google-kg-rest-end-point
   "ids"
   (g--encode-parts (substring id 3) #'url-hexify-string)
   (g--encoded-api-key emacsvox-google-kg-key)
   1))

(defun emacsvox-google-kg-query-uri (query &optional limit)
  "Return URL for KG Search."
  
  (or limit (setq limit 5))
  (format
   emacsvox-google-kg-rest-end-point
   "query"
   (g--encode-parts query #'url-hexify-string)
   (g--encoded-api-key emacsvox-google-kg-key)
   limit))

(defun emacsvox-google-kg-json-ld (query &optional limit)
  "Return JSON-LD structure."
  (or limit (setq limit 5))
  (g-json-from-url
   (emacsvox-google-kg-query-uri query limit)))

(defun emacsvox-google-kg-results (query &optional limit)
  "Return list of results."
  (or limit (setq limit 5))
  (cl-map  'list
           #'(lambda (r) (g-json-get 'result r))
           (g-json-get 'itemListElement
                       (emacsvox-google-kg-json-ld query limit))))

(defun emacsvox-google--kg-text (value)
  "Escape a nonempty text VALUE from a Knowledge Graph result."
  (when (and (stringp value) (not (string-empty-p value)))
    (xml-escape-string value t)))

(defun emacsvox-google-kg-format-result (result)
  "Format result as HTML."
  (let-alist result
    (let* ((detail (and (listp .detailedDescription) .detailedDescription))
           (url (emacsvox-google--kg-text (g-json-get 'url detail)))
           (name (emacsvox-google--kg-text .name))
           (types (cond ((stringp .@type) (emacsvox-google--kg-text .@type))
                        ((sequencep .@type)
                         (mapconcat #'identity
                                    (delq nil (mapcar #'emacsvox-google--kg-text .@type)) ", "))))
           (description (emacsvox-google--kg-text .description))
           (article (emacsvox-google--kg-text (g-json-get 'articleBody detail)))
           (id (emacsvox-google--kg-text .@id))
           (image (and (listp .image)
                       (emacsvox-google--kg-text (g-json-get 'contentUrl .image)))))
      (concat
       "<p>" (if (and name url) (format "<a href='%s'>%s</a>" url name) name)
       (when (and types (not (string-empty-p types)))
         (format " is a <code>[%s]</code>." types))
       (when description (format " <strong>%s</strong>" description))
       "</p>\n"
       (when article (format "<p>%s</p>\n" article))
       ;; The API lookup URL includes the key.  Keep it out of the page,
       ;; saved HTML, copied links and feedback.
       (when id (format "<p>Id: %s</p>\n" id))
       (when image (format "<img src='%s'/>\n" image))))))

(defun emacsvox-google-knowledge-search (query &optional limit)
  "Search Google Knowledge Graph for QUERY, requesting up to LIMIT results.
The default is five.  With a prefix argument, prompt for the limit."
  (interactive
   (let ((minibuffer-allow-text-properties t))
     (list (g--query-text (read-from-minibuffer "Query: "))
           (when current-prefix-arg (read-number "Number of results: ")))))
  (require 'emacsvox-eww)
  (let* ((limit (or limit 5))
         (browser browse-url-browser-function)
         (results (emacsvox-google-kg-results query limit)))
    (unless results (error "No results"))
    (with-temp-buffer
      (insert "<html><head><title>" (xml-escape-string query t) "</title></head><body>\n")
      (cond
       ((> limit 1)
        (insert "<ol>\n")
        (cl-loop
         for r in results do
         (insert "<li>")
         (insert (emacsvox-google-kg-format-result r))
         (insert "</li>\n"))
        (insert "</ol>\n"))
       (t(insert  (emacsvox-google-kg-format-result (cl-first results)))))
      (insert "</body></html>\n")
      (emacsvox-eww--browse-search-results browser query))))
;;; Google from Calendar:
(declare-function calendar-cursor-to-date "calendar" (&optional error event))

(defun emacsvox-google--calendar-search (prompt operator)
  "Read terms with PROMPT and apply OPERATOR to the selected date."
  (cl-assert (eq major-mode 'calendar-mode) t "Not in calendar.")
  (require 'emacsvox-websearch)
  (pcase-let ((`(,month ,day ,year) (calendar-cursor-to-date t))
              (minibuffer-allow-text-properties t))
    (funcall-interactively
     #'emacsvox-websearch-google
     (g-url-encode
      (concat (read-from-minibuffer prompt)
              (format " %s:%d/%02d/%02d" operator year month day))))))

;;;###autoload
(defun emacsvox-google-search-after ()
  "Search Google for results after the date at point in Calendar."
  (interactive)
  (emacsvox-google--calendar-search "Search after: " "after"))

;;;###autoload
(defun emacsvox-google-search-before ()
  "Search Google for results before the date at point in Calendar."
  (interactive)
  (emacsvox-google--calendar-search "Search before: " "before"))

;;; youtube to rss:

(declare-function emacsvox--observe-copy "emacsvox-advice-editing")

(defun emacsvox-google-yt-feed (url)
  "Open the YouTube channel or playlist feed for URL and copy its address."
  (interactive (let ((minibuffer-allow-text-properties t)) (list (ems--read-url))))
  (let* ((parsed (url-generic-parse-url
                  (cond ((string-prefix-p "//" url) (concat "https:" url))
                        ((string-match-p "\\`[^/]+:" url) url)
                        (t (concat "https://" url)))))
         (host (url-host parsed))
         (path (url-filename parsed))
         (case-fold-search nil)
         (query (when-let* ((start (string-search "?" path))) (substring path (1+ start))))
         (playlist (and query (string-match "\\(?:\\`\\|&\\)list=\\([^&]+\\)" query)
                        (match-string 1 query)))
         (channel (and (string-match "\\`/channel/\\([^/?]+\\)" path)
                       (match-string 1 path)))
         (id (when-let* ((value (or playlist channel))) (g--decode-url-value value))))
    (unless (and host (member (url-type parsed) '("http" "https"))
                 (or (equal host "youtu.be")
                     (string-match-p "\\(?:\\`\\|\\.\\)youtube\\(?:-nocookie\\)?\\.com\\'" host))
                 id (string-match-p "\\`[a-zA-Z0-9_-]+\\'" id))
      (user-error "URL is not a channel or playlist."))
    (let ((feed (concat "https://www.youtube.com/feeds/videos.xml?"
                        (if playlist "playlist_id=" "channel_id=") id)))
      (prog1 (funcall-interactively #'emacsvox-feeds-atom-display feed)
        (emacsvox--observe-copy #'kill-new (list feed) t)))))

(provide 'emacsvox-google)

;;; emacsvox-google.el ends here
