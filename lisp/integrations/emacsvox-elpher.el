;;; emacsvox-elpher.el --- Speech-enable ELPHER  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop elpher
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
;; ELPHER ==  gopher/gemini client 
;; Let's see if we can rescue the Content-Oriented Web 
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'url-util)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (elpher-binary voice-monotone)
   (elpher-gemini voice-animate-extra)
   (elpher-gemini-heading1 voice-lighten)
   (elpher-gemini-heading2 voice-brighten)
   (elpher-gemini-heading3 voice-smoothen)
   (elpher-gemini-preformatted voice-monotone)
   (elpher-html voice-bolden)
   (elpher-image voice-annotate)
   (elpher-index voice-lighten)
   (elpher-info voice-monotone)
   (elpher-margin-brackets voice-annotate)
   (elpher-margin-key voice-lighten)
   (elpher-other-url voice-smoothen-extra)
   (elpher-search voice-bolden)
   (elpher-telnet voice-smoothen-extra)
   (elpher-text voice-monotone)
   (elpher-unknown voice-annotate)))

;;;  Interactive Commands:

'(
  elpher-bookmark-current elpher-bookmark-link elpher-bookmarks
  elpher-download
  elpher-download-current
  elpher-info-current
  elpher-info-link

  elpher-set-gopher-coding-system
  elpher-toggle-tls
  elpher-unbookmark-current
  elpher-unbookmark-link
  elpher-view-raw
  )

(defconst emacsvox-elpher--open-targets
  '(elpher-back elpher-back-to-start elpher elpher-root-dir
    elpher-follow-current-link elpher-jump
    elpher-go elpher-go-current elpher-reload)
  "Elpher commands that display a page.")

(cl-loop
 for target in emacsvox-elpher--open-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Speak after `%s' displays a page." target)
     (when (ems-interactive-p ',target)
       (emacsvox-speak-mode-line)
       (emacsvox-icon 'open-object)))))

(defconst emacsvox-elpher--movement-targets
  '(elpher-prev-link elpher-next-link)
  "Elpher link navigation commands.")

(cl-loop
 for target in emacsvox-elpher--movement-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Speak the link selected by `%s'." target)
     (when (ems-interactive-p ',target)
       (when-let* ((button (button-at (point))))
         (emacsvox-aural--submit-button-movement
          (button-start button) (button-end button) 'elpher
          '(:role button :events (focus-entered))))))))

(defconst emacsvox-elpher--advice-targets
  (append emacsvox-elpher--open-targets
          emacsvox-elpher--movement-targets)
  "Current Elpher targets that receive native after advice.")

(declare-function elpher-page-address "elpher")
(declare-function emacsvox--plain-yank-choice "emacsvox-advice-editing")
(declare-function emacsvox--observe-choice-copy "emacsvox-advice-editing")
(declare-function emacsvox--filter-kill "emacsvox-advice-editing")
(declare-function emacsvox--present-copy "emacsvox-advice-editing")
(defvar emacsvox--message-presenter)

(defvar emacsvox-elpher--copy-address nil
  "Page address being copied by the current interactive command.")

(defun emacsvox-elpher--encoded-url (source url)
  "Carry explicit speech marks from SOURCE to the encoded URL.
Keep all the bytes of a percent escape with their original character."
  (cond
   ((equal source url) source)
   ((not (or (emacsvox-aural--marked-string-p source)
             (text-property-not-all 0 (length source) 'personality nil source)))
    url)
   (t
    (let ((copy (copy-sequence url)) (pos 0))
      (catch 'unmatched
        (dotimes (i (length source))
          (let ((start pos) (props (text-properties-at i source)))
            (if (and (< pos (length url)) (eq (aref source i) (aref url pos)))
                (cl-incf pos)
              (let* ((escape (url-hexify-string (substring source i (1+ i))))
                     (end (+ pos (length escape))))
                (unless (and (<= end (length url))
                             (equal escape (substring url pos end)))
                  ;; Normalization changed more than escaping.  Fall back
                  ;; to the protection used when a copy filter rewrites text.
                  (throw 'unmatched
                         (emacsvox--filter-kill 0 (length source) (lambda () url) source)))
                (setq pos end)))
            (when props (add-text-properties start pos props copy))))
        copy)))))

(defun emacsvox-elpher--url-around (original address)
  "Keep speech marks when ORIGINAL serializes the copied ADDRESS."
  (let ((url (funcall original address)))
    (if (not (and address (eq address emacsvox-elpher--copy-address))) url
      (emacsvox-elpher--encoded-url
       (emacsvox--plain-yank-choice (url-recreate-url address)) url))))

(defun emacsvox-elpher--copy-around (original page)
  "Report the URL ORIGINAL saves for PAGE, keeping Elpher's display."
  (if (not (or (ems-interactive-p 'elpher-copy-current-url)
               (ems-interactive-p 'elpher-copy-link-url)))
      (funcall original page)
    (require 'emacsvox-advice-editing)
    (let* ((emacsvox-elpher--copy-address (elpher-page-address page))
           (outer emacsvox--message-presenter)
           (emacsvox--message-presenter
            (lambda (args result)
              (or (equal (car args) "Copied \"%s\" to kill-ring/clipboard.")
                  (and outer (funcall outer args result)))))
           (copy (emacsvox--observe-choice-copy original (list page) t)))
      (when (cdr copy) (emacsvox--present-copy 'elpher (cdr copy)))
      (car copy))))

(defun emacsvox-elpher--install-advice ()
  "Install native advice after the optional Elpher package loads."
  (when (and (fboundp 'elpher-copy-page-url) (fboundp 'elpher-address-to-url))
    (advice-add 'elpher-copy-page-url :around #'emacsvox-elpher--copy-around)
    (advice-add 'elpher-address-to-url :around #'emacsvox-elpher--url-around))
  (dolist (target emacsvox-elpher--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox)))))))

(with-eval-after-load 'elpher
  (emacsvox-elpher--install-advice))

(provide 'emacsvox-elpher)

;;; emacsvox-elpher.el ends here
