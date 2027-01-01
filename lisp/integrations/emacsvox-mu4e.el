;;; emacsvox-mu4e.el --- Speech-enable MU4E  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Robert Melton
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop mu4e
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
;;; MU4E == mu4e: an Emacs front-end for the mu mail indexer/searcher.
;; This module speech-enables mu4e for use on the Emacsvox audio desktop.
;; It covers the four main mu4e views:
;; - Main view (dashboard)
;; - Headers view (message list)
;; - Message view (reading a message)
;; - Compose view (writing a message)

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'mu4e nil 'noerror)

;;; Forward declarations:

(declare-function mu4e-message-at-point "mu4e-message" (&optional noerror))
(declare-function mu4e-message-field "mu4e-message" (msg field))
(declare-function mu4e-contact-name "mu4e-contacts" (contact))
(declare-function mu4e-contact-email "mu4e-contacts" (contact))
(declare-function mu4e-get-headers-buffer "mu4e-window" (&optional buffer-name create))
(declare-function mu4e~headers-goto-docid "mu4e-headers" (docid &optional to-mark))

;;;  Map Faces:

(voice-setup-add-map
 '(
   (mu4e-header-highlight-face voice-bolden)
   (mu4e-unread-face voice-animate)
   (mu4e-flagged-face voice-brighten)
   (mu4e-replied-face voice-monotone)
   (mu4e-header-face voice-smoothen)
   (mu4e-contact-face voice-lighten)
   (mu4e-compose-separator-face voice-bolden-extra)
   (mu4e-draft-face voice-animate-extra)
   (mu4e-trashed-face voice-monotone-extra)
   (mu4e-moved-face voice-monotone-medium)
   (mu4e-attach-number-face voice-brighten)
   (mu4e-cited-1-face voice-smoothen)
   (mu4e-cited-2-face voice-smoothen-medium)
   (mu4e-cited-3-face voice-smoothen-extra)
   (mu4e-cited-4-face voice-monotone)
   (mu4e-cited-5-face voice-monotone-medium)
   (mu4e-cited-6-face voice-monotone-extra)
   (mu4e-cited-7-face voice-lighten)
   (mu4e-compose-header-face voice-bolden)
   (mu4e-context-face voice-animate)
   (mu4e-footer-face voice-monotone)
   (mu4e-header-key-face voice-bolden)
   (mu4e-header-title-face voice-bolden-extra)
   (mu4e-header-value-face voice-lighten)
   (mu4e-highlight-face voice-animate)
   (mu4e-link-face voice-brighten)
   (mu4e-modeline-face voice-bolden)
   (mu4e-region-code voice-monotone)
   (mu4e-special-header-value-face voice-lighten-extra)
   (mu4e-system-face voice-monotone)
   (mu4e-title-face voice-bolden-extra)
   (mu4e-url-number-face voice-brighten)
   (mu4e-warning-face voice-animate-extra)))

;;;  Helpers:

(defvar mu4e-headers-fields)
(defvar mu4e-headers-precise-alignment)
(defvar mu4e--mark-fringe-len)
(defvar mu4e-header-info)
(defvar emacsvox-mu4e--mark-origin nil)

(defun emacsvox-mu4e--header-column (fields)
  "Return the displayed bounds of the first of FIELDS on this header.
Skip mu4e's invisible document number and mark.  Fixed-width columns
use character widths.  Precisely aligned columns end in a display space."
  (when (and (derived-mode-p 'mu4e-headers-mode)
             (bound-and-true-p mu4e--mark-fringe-len)
             (get-text-property (pos-bol) 'invisible))
    (let* ((end (pos-eol))
           (start (+ mu4e--mark-fringe-len
                     (next-single-property-change (pos-bol) 'invisible nil end))))
      (cl-loop
       for (field . width) in mu4e-headers-fields
       while (< start end)
       for stop =
       (cond
        ((not (natnump width)) end)
        ((bound-and-true-p mu4e-headers-precise-alignment)
         (let ((pos start))
           (while (and (< pos end)
                       (not (eq 'space (car-safe (get-text-property pos 'display)))))
             (setq pos (next-single-property-change pos 'display nil end)))
           (min (1+ pos) end)))
        (t (+ start (length (truncate-string-to-width
                             (buffer-substring-no-properties start end) width)))))
       when (memq field fields) return (cons start stop)
       do (setq start (1+ stop))))))

(defun emacsvox-mu4e--view-field (field)
  "Return the bounds of FIELD in the displayed message headers."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (when-let* ((name (plist-get (cdr (assq field mu4e-header-info)) :name))
                  (end (save-excursion (search-forward "\n\n" nil t)))
                  ((re-search-forward (concat "^" (regexp-quote name) ":[ \t]*") end t)))
        (cons (point) (pos-eol))))))

(defun emacsvox-mu4e--merge-mark (text from to key setting)
  "Copy KEY and SETTING to TEXT from FROM to TO without undoing a mute."
  (while (< from to)
    (let ((old (get-text-property from key text))
          (next (next-single-property-change from key text to)))
      (unless (or (eq old 'concealed)
                  (and (eq key 'personality) (emacsvox-aural-voice-inaudible-p old)))
        (put-text-property from next key setting text))
      (setq from next))))

(defun emacsvox-mu4e--copy-header-marks (value bounds)
  "Keep VALUE in full, with speech marks from BOUNDS.
A thread indicator or contact prefix can precede the visible text."
  (when-let* ((bounds) ((not (string-empty-p value)))
              (column (string-trim-right
                       (buffer-substring-no-properties (car bounds) (cdr bounds))))
              (printed (string-remove-suffix "..." (string-remove-suffix "…" column)))
              (at (or (string-search value column)
                      (cl-loop for i below (length printed)
                               when (string-prefix-p (substring printed i) value)
                               return i)))
              (start (+ (car bounds) at))
              (len (if (string-prefix-p value (substring column at))
                       (length value) (- (length printed) at)))
              (row (emacsvox-aural-source-substring start (+ start len))))
    (setq value (copy-sequence value))
    ;; Keep unrelated message metadata out of the summary.  Transferring
    ;; the column face to a clipped prefix could split a word across voices.
    (pcase-dolist (`(,from ,to ,props) (object-intervals row))
      (when (plist-get props 'emacsvox-aural--masked-password)
        (put-text-property from to 'emacsvox-aural--password-source 'concealed value))
      (dolist (key (list 'emacsvox-aural--password-source
                         emacsvox-aural-source-invisible-property))
        (when-let* ((setting (plist-get props key)))
          (emacsvox-mu4e--merge-mark value from to key setting)))
      (let* ((voice (plist-get props 'personality))
             (mirror (plist-get props 'emacsvox--overlay-personality)))
        ;; The highlight moves with point.  Keep the voice underneath it
        ;; and honour a mute supplied by the highlight itself.
        (when (and (consp mirror) (equal voice (car mirror))
                   (not (emacsvox-aural-voice-inaudible-p voice))
                   (eq (get-char-property (+ start from) 'face)
                       'mu4e-header-highlight-face))
          (setq voice (cdr mirror)))
        (when voice (emacsvox-mu4e--merge-mark value from to 'personality voice)))))
  value)

(defun emacsvox-mu4e--header-value (value fields)
  "Keep marks from FIELDS in the list and the message being marked."
  (when (derived-mode-p 'mu4e-headers-mode)
    (setq value (emacsvox-mu4e--copy-header-marks
                 value (emacsvox-mu4e--header-column fields))))
  (let ((view (if (derived-mode-p 'mu4e-view-mode) (current-buffer)
                emacsvox-mu4e--mark-origin))
        (id (plist-get (mu4e-message-at-point t) :docid)))
    (when (and id (buffer-live-p view))
      (with-current-buffer view
        (when (and (derived-mode-p 'mu4e-view-mode)
                   (equal id (plist-get (mu4e-message-at-point t) :docid)))
          (save-restriction
            (widen)
            (setq value (emacsvox-mu4e--copy-header-marks
                         value (emacsvox-mu4e--view-field (car fields)))))))))
  value)

(defun emacsvox-mu4e--subject (msg)
  "Return the subject of MSG, with a fallback for mu4e's empty string."
  (let ((value (mu4e-message-field msg :subject)))
    (if (string-empty-p (or value "")) "No subject"
      (emacsvox-mu4e--header-value value '(:subject :thread-subject)))))

(defun emacsvox-mu4e--sender (msg)
  "Return the first sender of MSG, preserving the displayed name's voice."
  (let ((contact (car (mu4e-message-field msg :from))))
    (if-let* ((name (or (plist-get contact :name) (plist-get contact :email))))
        (emacsvox-mu4e--header-value name '(:from :from-or-to))
      "Unknown")))

(defun emacsvox-mu4e--header-text (msg)
  "Return a summary of MSG with speech marks from its row."
  (when msg
    (let* ((subject (emacsvox-mu4e--subject msg))
           (sender (emacsvox-mu4e--sender msg))
           (flags (mu4e-message-field msg :flags))
           (flag-str
            (mapconcat
             (lambda (f)
               (pcase f
                 ('unread "unread")
                 ('flagged "flagged")
                 ('replied "replied")
                 ('attach "attachment")
                 ('draft "draft")
                 ('trashed "trashed")
                 (_ nil)))
             flags " ")))
      (string-trim-right (format "%s from %s %s" subject sender flag-str)))))

(defun emacsvox-mu4e-speak-header-summary ()
  "Speak a summary of the message at point in headers view."
  (when-let* ((summary (emacsvox-mu4e--header-text (mu4e-message-at-point t))))
    (tts-speak summary)))

(defun emacsvox-mu4e--message-text (msg)
  "Return the message view summary for MSG."
  (when msg
    (let* ((subject (emacsvox-mu4e--subject msg))
           (sender (emacsvox-mu4e--sender msg))
           (date (mu4e-message-field msg :date))
           (date-str (if date (format-time-string "%B %d" date) "")))
      (format "%s from %s %s" subject sender date-str))))

(defun emacsvox-mu4e-speak-message-summary ()
  "Speak a summary of the message in the view buffer."
  (when-let* ((summary (emacsvox-mu4e--message-text (mu4e-message-at-point t))))
    (tts-speak summary)))

;;;  Headers View -- Navigation:

(defvar emacsvox-mu4e--advice nil
  "Current Mu4e targets and their native advice functions.")
(setq emacsvox-mu4e--advice nil)

(defun emacsvox-mu4e--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback ',target))))
      (push (list target :after advice-function) emacsvox-mu4e--advice))))

(defun emacsvox-mu4e--headers ()
  "Return the headers buffer for the current list or message."
  (if (derived-mode-p 'mu4e-headers-mode)
      (current-buffer)
    (and (fboundp 'mu4e-get-headers-buffer) (mu4e-get-headers-buffer))))

(defconst emacsvox-mu4e--message-steps
  '(mu4e-headers-next mu4e-headers-prev mu4e-view-headers-next mu4e-view-headers-prev))

(defconst emacsvox-mu4e--movement-commands
  (append emacsvox-mu4e--message-steps
          '(mu4e-headers-next-unread mu4e-headers-prev-unread
            mu4e-view-headers-next-unread mu4e-view-headers-prev-unread
            mu4e-headers-next-thread mu4e-headers-prev-thread
            mu4e-view-headers-next-thread mu4e-view-headers-prev-thread
            mu4e-thread-goto-next mu4e-thread-goto-prev mu4e-thread-goto-root
            mu4e-view-thread-goto-root)))

(defun emacsvox-mu4e--fold-label ()
  "Read the count mu4e displays in place of one or more folded rows."
  (when-let* ((overlay (cl-find-if (lambda (ov) (overlay-get ov 'mu4e-thread-folded))
                                  (overlays-at (pos-bol))))
              (text (overlay-get overlay 'display))
              ((stringp text)))
    (replace-regexp-in-string
     "\\`1 hidden messages\\>" "1 hidden message"
     (string-trim text "[•[:space:]\\[]+" "[][:space:]]+"))))

(defun emacsvox-mu4e--footer ()
  "Return the result or empty list notice under point."
  (when (and (not (get-text-property (pos-bol) 'msg))
             (get-text-property (pos-bol) 'intangible))
    (emacsvox-aural-source-substring (pos-bol) (pos-eol))))

(defun emacsvox-mu4e--edge (target count)
  "Describe the boundary met by TARGET with prefix COUNT."
  (or (emacsvox-mu4e--footer)
      (cond
       ((= (point-min) (point-max)) "No messages")
       ((memq target '(mu4e-headers-prev-thread mu4e-view-headers-prev-thread
                       mu4e-thread-goto-prev))
        "First thread")
       ((memq target '(mu4e-headers-next-thread mu4e-view-headers-next-thread
                       mu4e-thread-goto-next))
        "Last thread")
       ((memq target emacsvox-mu4e--message-steps)
        (if (if (memq target '(mu4e-headers-prev mu4e-view-headers-prev))
                (> count 0) (< count 0))
            "First message" "Last message")))))

(defvar emacsvox--message-presenter)

(defun emacsvox-mu4e--move-around (original &rest args)
  "Read the row reached by ORIGINAL with ARGS, even while the view loads.
Ordinary steps return document numbers.  Thread and unread searches
can return positions or the result of starting a view request."
  (if-let* ((target (cl-find-if #'ems-interactive-p emacsvox-mu4e--movement-commands)))
      (let* ((headers (emacsvox-mu4e--headers))
             (list-p (eq (current-buffer) headers))
             (step (memq target emacsvox-mu4e--message-steps))
             (count (prefix-numeric-value (car args)))
             (from (plist-get (mu4e-message-at-point t) :docid))
             (outer emacsvox--message-presenter)
             miss
             (emacsvox--message-presenter
              (lambda (arguments text)
                (or (and (eq headers (current-buffer)) (stringp text)
                         (save-match-data
                           (when (string-match "No \\(?:previous\\|next\\) unread message found\\'" text)
                             (setq miss (match-string 0 text)))))
                    (and outer (funcall outer arguments text)))))
             (result (apply original args)))
        (when (buffer-live-p headers)
          (with-current-buffer headers
            (let* ((msg (mu4e-message-at-point t))
                   (id (plist-get msg :docid))
                   (moved (and id (not (equal from id))
                               (or (not step) (equal result id)
                                   (and list-p (not result)))))
                   (review (or (and step (zerop count))
                               (memq target '(mu4e-thread-goto-root mu4e-view-thread-goto-root)))))
              (if (and (not miss) id (or moved review))
                  (emacsvox-mu4e--present
                   (or (emacsvox-mu4e--fold-label)
                       (if list-p (emacsvox-mu4e--header-text msg)
                         (emacsvox-mu4e--message-text msg)))
                   (and moved 'select-object) 'navigation)
                (emacsvox-mu4e--present (or miss (emacsvox-mu4e--edge target count))
                                         nil 'navigation)))))
        result)
    (apply original args)))

(dolist (target emacsvox-mu4e--movement-commands)
  (push (list target :around #'emacsvox-mu4e--move-around) emacsvox-mu4e--advice))

(declare-function emacsvox--speak-scrolled-window "emacsvox-advice-windows" ())

(defconst emacsvox-mu4e--scroll-commands
  '(mu4e-view-scroll-up-or-next mu4e-scroll-up mu4e-scroll-down))

(defun emacsvox-mu4e--scroll (original &rest args)
  "Read a line, page or the next message after ORIGINAL runs with ARGS."
  (if-let* ((target (cl-find-if #'ems-interactive-p emacsvox-mu4e--scroll-commands)))
      (let* ((page (eq target 'mu4e-view-scroll-up-or-next))
             (start (window-start)) (end (window-end nil t))
             (window (selected-window))
             (headers (and page (emacsvox-mu4e--headers)))
             (result (apply original args)))
        (cond
         ((and page result (buffer-live-p headers)
               (with-current-buffer headers
                 (equal result (plist-get (mu4e-message-at-point t) :docid))))
          (with-current-buffer headers
            (emacsvox-mu4e--present (emacsvox-mu4e--message-text (mu4e-message-at-point))
                                    'select-object 'navigation)))
         ((and (eq window (selected-window)) (eq (window-buffer) (current-buffer)))
          (let ((top (window-start)) (bottom (window-end nil t)))
            (cond
             ((= top start)
              (when page
                (emacsvox-mu4e--present
                 (if (bound-and-true-p mu4e-view-scroll-to-next)
                     "Last message" "End of message") nil 'navigation)))
             (page (emacsvox--speak-scrolled-window))
             (t
              (if (< top start) (setq bottom (min start bottom))
                (setq top (max end top)))
              (when (< top bottom)
                (emacsvox-mu4e--present
                 (emacsvox-aural-source-substring top bottom) 'scroll 'navigation)))))))
        result)
    (apply original args)))

(dolist (target emacsvox-mu4e--scroll-commands)
  (push (list target :around #'emacsvox-mu4e--scroll) emacsvox-mu4e--advice))

(defconst emacsvox-mu4e--fold-commands
  '(mu4e-thread-fold mu4e-thread-unfold mu4e-thread-fold-toggle
    mu4e-thread-fold-goto-next mu4e-thread-unfold-goto-next
    mu4e-thread-fold-toggle-goto-next mu4e-thread-fold-all mu4e-thread-unfold-all
    mu4e-thread-fold-toggle-all mu4e-thread-fold-apply-all
    mu4e-view-thread-fold-toggle-goto-next mu4e-view-thread-fold-toggle-all))

(defun emacsvox-mu4e--folds ()
  "Index hidden replies by the first row of each fold.
Repeated folds can put several display overlays on the same rows."
  (let ((folds (make-hash-table :test #'eql)))
    (dolist (ov (overlays-in (point-min) (point-max)) folds)
      (when (and (overlay-get ov 'mu4e-thread-folded) (overlay-get ov 'display))
        (puthash (overlay-start ov) t folds)))))

(defun emacsvox-mu4e--fold-result (before from)
  "Describe changed folds since BEFORE and any movement from FROM."
  (let* ((after (emacsvox-mu4e--folds))
         (closed (cl-count-if-not (lambda (pos) (gethash pos before)) (hash-table-keys after)))
         (opened (cl-count-if-not (lambda (pos) (gethash pos after)) (hash-table-keys before)))
         (row (mu4e-message-at-point t))
         (destination (unless (equal from (plist-get row :docid))
                        (or (emacsvox-mu4e--fold-label)
                            (emacsvox-mu4e--header-text row)
                            (emacsvox-mu4e--footer)))))
    (if (= 0 opened closed)
        (emacsvox-mu4e--present destination 'select-object 'navigation)
      (emacsvox-mu4e--present
       (string-join
        (delq nil (list (when (> closed 0)
                          (format "Collapsed %d %s" closed (if (= closed 1) "thread" "threads")))
                        (when (> opened 0)
                          (format "Expanded %d %s" opened (if (= opened 1) "thread" "threads")))
                        destination))
        ". ")
       (if (> closed 0) 'close-object 'open-object) 'state-change))))

(defun emacsvox-mu4e--fold-around (original &rest args)
  "Follow the visible effects of ORIGINAL with ARGS in the linked list."
  (if-let* (((cl-some #'ems-interactive-p emacsvox-mu4e--fold-commands))
            (headers (emacsvox-mu4e--headers))
            ((buffer-live-p headers)))
      (let ((before (with-current-buffer headers (emacsvox-mu4e--folds)))
            (from (plist-get (mu4e-message-at-point t) :docid)))
        (prog1 (apply original args)
          (when (buffer-live-p headers)
            (with-current-buffer headers
              (emacsvox-mu4e--fold-result before from)))))
    (apply original args)))

(dolist (target emacsvox-mu4e--fold-commands)
  (push (list target :around #'emacsvox-mu4e--fold-around) emacsvox-mu4e--advice))

(defun emacsvox-mu4e--open-message-feedback (_target)
  "Speak a newly opened Mu4e message."
  (emacsvox-mu4e--present (emacsvox-mu4e--message-text (mu4e-message-at-point t))
                          'open-object 'navigation))

(emacsvox-mu4e--register-after-group
 '(mu4e-headers-view-message)
 #'emacsvox-mu4e--open-message-feedback)

(declare-function emacsvox-speak--destination "emacsvox-speak-status" (icon &optional all))

(defconst emacsvox-mu4e--window-commands
  '(mu4e-select-other-view mu4e-view-quit mu4e~headers-quit-buffer mu4e-quit))

(defun emacsvox-mu4e--destination (icon)
  "Use ICON with the row or message in the newly selected window."
  (with-current-buffer (window-buffer)
    (let ((text
           (cond ((derived-mode-p 'mu4e-headers-mode)
                  (or (emacsvox-mu4e--fold-label)
                      (emacsvox-mu4e--header-text (mu4e-message-at-point t))
                      (emacsvox-mu4e--footer)))
                 ((and (derived-mode-p 'mu4e-view-mode)
                       (not (bound-and-true-p mu4e-loading-mode)))
                  (emacsvox-mu4e--message-text (mu4e-message-at-point t))))))
      (if text (emacsvox-mu4e--present text icon 'navigation)
        (emacsvox-speak--destination icon 'all)))))

(defun emacsvox-mu4e--window-around (original &rest args)
  "Report actual view changes after ORIGINAL runs with ARGS.
A confirmation or buffer query can keep the window open."
  (if-let* ((command (cl-find-if #'ems-interactive-p emacsvox-mu4e--window-commands)))
      (let ((before (window-buffer)) (window (selected-window)))
        (prog1 (apply original args)
          (unless (and (eq before (window-buffer)) (eq window (selected-window)))
            (emacsvox-mu4e--destination
             (if (or (eq command 'mu4e-select-other-view)
                     (and (eq command 'mu4e-quit) (car args)))
                 'select-object 'close-object)))))
    (apply original args)))

(dolist (target emacsvox-mu4e--window-commands)
  (push (list target :around #'emacsvox-mu4e--window-around) emacsvox-mu4e--advice))

(defvar emacsvox-message--pending-reply)
(declare-function emacsvox-message--announce-draft "emacsvox-message" (&optional label))
(declare-function emacsvox--protect-source-copy "emacsvox-advice-completion" (text beg end))
(declare-function emacsvox--protect-yanked-range "emacsvox-input-protection"
                  (start end kind &optional incoming))

(defun emacsvox-mu4e--draft-fields (msg)
  "Collect the subject and sender of MSG from the view and its matching row."
  (let* ((view (and (derived-mode-p 'mu4e-view-mode) (current-buffer)))
         (headers (and view (bound-and-true-p mu4e-linked-headers-buffer)
                       (emacsvox-mu4e--headers)))
         (fields (lambda () (list (emacsvox-mu4e--subject msg) (emacsvox-mu4e--sender msg)))))
    (or (and (buffer-live-p headers)
             (with-current-buffer headers
               (save-restriction
                 (widen)
                 (save-excursion
                   (save-match-data
                     (when (and (mu4e~headers-goto-docid (plist-get msg :docid))
                                (equal (plist-get msg :message-id)
                                       (plist-get (mu4e-message-at-point t) :message-id)))
                       (let ((emacsvox-mu4e--mark-origin view))
                         (funcall fields))))))))
        (funcall fields))))

(defvar mu4e--draft-buffer-max-name-length)
(declare-function message-narrow-to-headers-or-head "message")
(declare-function emacsvox--plain-yank-choice "emacsvox-input-protection" (text))

(defun emacsvox-mu4e--protect-title (subject)
  "Keep masks and voices on the portion of SUBJECT used in the buffer name."
  (let* ((name (buffer-name))
         (short (if (bound-and-true-p mu4e--draft-buffer-max-name-length)
                    (truncate-string-to-width subject mu4e--draft-buffer-max-name-length 0 nil t)
                  subject))
         (offset (string-search short name)))
    (if offset
        (pcase-dolist (`(,start ,end ,props) (object-intervals short))
          (dolist (key '(emacsvox-aural--password-source personality))
            (when-let* ((value (plist-get props key)))
              (emacsvox-mu4e--merge-mark name (+ offset start) (+ offset end) key value))))
      (when (emacsvox-aural--marked-string-p subject)
        (put-text-property 0 (length name) 'emacsvox-aural--password-source
                           (emacsvox-aural--printed-mask subject t) name)))))

(defun emacsvox-mu4e--protect-draft (fields)
  "Keep speech marks on FIELDS copied from a message mu4e rereads from disk."
  (save-match-data
    (save-restriction
      (widen)
      (save-excursion
        (dolist (field fields)
          (when (and (not (string-empty-p field))
                     (or (emacsvox-aural--marked-string-p field)
                         (text-property-not-all 0 (length field) 'personality nil field)))
            (let ((case-fold-search nil))
              (goto-char (point-min))
              (while (search-forward field nil t)
                (emacsvox--protect-source-copy field (- (point) (length field)) (point))))))
        (message-narrow-to-headers-or-head)
        (goto-char (point-min))
        (when (re-search-forward "^Subject:[ \t]*" nil t)
          (let ((start (point)) (subject (car fields)))
            (while (and (zerop (forward-line 1)) (looking-at "[ \t]")))
            (let ((end (if (eq (char-before) ?\n) (1- (point)) (point))))
              ;; Rewriting or folding the subject can break the exact match.
              (when (and (emacsvox-aural--marked-string-p subject)
                         (not (string-search subject (buffer-substring-no-properties start end))))
                (emacsvox--protect-yanked-range start end (emacsvox-aural--printed-mask subject t) t))
              (emacsvox-mu4e--protect-title
               (emacsvox--plain-yank-choice (emacsvox-aural-source-substring start end))))))))))

(defconst emacsvox-mu4e--draft-commands
  '(mu4e-compose-new mu4e-compose-mail mu4e-compose-reply mu4e-compose-wide-reply
    mu4e-compose-reply-to mu4e-compose-forward mu4e-compose-edit mu4e-compose-supersede))

(defun emacsvox-mu4e--draft (original type &rest args)
  "Announce the finished draft of TYPE after ORIGINAL processes ARGS."
  (if (not (cl-some #'ems-interactive-p emacsvox-mu4e--draft-commands))
      (apply original type args)
    (let* ((msg (unless (eq type 'new) (mu4e-message-at-point t)))
           (fields (and msg (emacsvox-mu4e--draft-fields msg)))
           (draft (let ((emacsvox-message--pending-reply 'mu4e))
                    (apply original type args))))
      (when (buffer-live-p draft)
        (with-current-buffer draft
          (when fields (emacsvox-mu4e--protect-draft fields))
          (when (and (eq draft (window-buffer)) (derived-mode-p 'mu4e-compose-mode))
            (let ((label (if fields
                             (format "Compose %s. %s" type (emacsvox-aural--spoken-buffer-name))
                           "Compose message")))
              (if (fboundp 'emacsvox-message--announce-draft)
                  (emacsvox-message--announce-draft label)
                (emacsvox-mu4e--present label 'open-object 'navigation))))))
      draft)))

(push '(mu4e--draft :around emacsvox-mu4e--draft) emacsvox-mu4e--advice)

(defvar emacsvox-speak-messages)
(defvar list-buffers-directory)

(defvar-local emacsvox-mu4e--pending-search nil
  "Command awaiting results in this headers buffer.")

(defconst emacsvox-mu4e--search-commands
  '(mu4e-search mu4e-search-edit mu4e-search-narrow mu4e-search-rerun
    mu4e-search-next mu4e-search-prev mu4e-search-maildir mu4e-search-query
    mu4e-search-bookmark mu4e-search-bookmark-edit
    mu4e-search-change-sorting mu4e-search-toggle-property))

(declare-function mu4e-server-last-query "mu4e-server" ())

(defun emacsvox-mu4e--search-started (query &rest _)
  "Remember the interactive command for QUERY in the newly displayed list."
  (when-let* ((command (cl-find-if #'ems-interactive-p emacsvox-mu4e--search-commands))
              ((not (bound-and-true-p mu4e--search-background))))
    (with-current-buffer (window-buffer)
      (when (and (derived-mode-p 'mu4e-headers-mode) (equal list-buffers-directory query))
        (setq emacsvox-mu4e--pending-search command)))))

(defun emacsvox-mu4e--search-result (command status)
  "Read STATUS and the selection after COMMAND has restored point."
  (let* ((row (or (emacsvox-mu4e--fold-label)
                  (emacsvox-mu4e--header-text (mu4e-message-at-point t))
                  (emacsvox-mu4e--footer)))
         (text (string-join
                (delq nil (list (when (eq command 'mu4e-search-narrow) "Narrowed search")
                                status row))
                ". ")))
    (unless (string-empty-p text)
      (emacsvox-mu4e--present text 'open-object 'navigation))))

(defun emacsvox-mu4e--search-finished (original count)
  "Report COUNT and point after ORIGINAL finishes an interactive search.
Check the server's query against the list before consuming the request.
Older results can arrive while a new search is pending."
  (if-let* ((headers (mu4e-get-headers-buffer))
            (command (buffer-local-value 'emacsvox-mu4e--pending-search headers)))
      (let* ((current (equal (plist-get (mu4e-server-last-query) :query)
                             (buffer-local-value 'list-buffers-directory headers)))
             (outer emacsvox--message-presenter)
             status
             (emacsvox--message-presenter
              (lambda (arguments text)
                (or (and (eq (current-buffer) headers) (stringp text)
                         (save-match-data
                           (when (string-match "Found [0-9]+ matching messages?; [0-9]+ hidden" text)
                             (when (and emacsvox-speak-messages (not inhibit-message))
                               (setq status (match-string 0 text)))
                             t)))
                    (and outer (funcall outer arguments text))))))
        (when current
          (with-current-buffer headers (setq emacsvox-mu4e--pending-search nil)))
        (prog1 (funcall original count)
          (when (and current (eq headers (window-buffer)))
            (with-current-buffer headers
              (unless emacsvox-mu4e--pending-search
                (emacsvox-mu4e--search-result command status))))))
    (funcall original count)))

(push '(mu4e--search-execute :after emacsvox-mu4e--search-started) emacsvox-mu4e--advice)
(push '(mu4e~headers-found-handler :around emacsvox-mu4e--search-finished)
      emacsvox-mu4e--advice)

(defconst emacsvox-mu4e--view-mark-commands
  '(mu4e-view-mark-for-delete mu4e-view-mark-for-trash mu4e-view-mark-for-untrash
    mu4e-view-mark-for-move mu4e-view-mark-for-refile mu4e-view-mark-for-flag
    mu4e-view-mark-for-unflag mu4e-view-mark-for-unmark mu4e-view-mark-for-read
    mu4e-view-mark-for-unread mu4e-view-mark-for-something mu4e-view-mark-for-label
    mu4e-view-mark-for-unlabel mu4e-view-unmark mu4e-view-unmark-all
    mu4e-view-mark-thread mu4e-view-mark-subthread mu4e-view-mark-pattern
    mu4e-view-mark-custom))

(defun emacsvox-mu4e--check-view-message ()
  "Require the viewed message in the list that will receive a mark.
After reattaching a view, mu4e can fall back to the selected row
when the new search excludes the message being read."
  (when (and (derived-mode-p 'mu4e-view-mode)
             (bound-and-true-p mu4e-linked-headers-buffer))
    (let* ((headers (emacsvox-mu4e--headers))
           (msg (mu4e-message-at-point t))
           (id (plist-get msg :docid))
           (mid (plist-get msg :message-id))
           (row (when (and id (buffer-live-p headers))
                  (with-current-buffer headers
                    (save-excursion
                      (save-match-data
                        (when (mu4e~headers-goto-docid id)
                          (mu4e-message-at-point t))))))))
      (unless (and row (equal id (plist-get row :docid))
                   (or (not mid) (equal mid (plist-get row :message-id))))
        (user-error "Cancelled. This message is missing from the headers list")))))

(defvar mu4e--mark-map)

(defconst emacsvox-mu4e--mark-commands
  (append emacsvox-mu4e--view-mark-commands
          '(mu4e-headers-mark-for-delete mu4e-headers-mark-for-trash
            mu4e-headers-mark-for-move mu4e-headers-mark-for-refile
            mu4e-headers-mark-for-read mu4e-headers-mark-for-unread
            mu4e-headers-mark-for-flag mu4e-headers-mark-for-unflag
            mu4e-headers-mark-for-untrash mu4e-headers-mark-for-unmark
            mu4e-headers-mark-for-something mu4e-headers-mark-for-action
            mu4e-headers-mark-for-label mu4e-headers-mark-for-unlabel
            mu4e-headers-mark-thread mu4e-headers-mark-subthread
            mu4e-headers-mark-pattern mu4e-headers-mark-custom mu4e-mark-unmark-all)))

(defun emacsvox-mu4e--present (text icon occasion)
  "Present TEXT with ICON for this mu4e OCCASION."
  (when text
    (emacsvox-aural-submit
     text :module 'mu4e :occasion occasion :facts '(:role message)
     :compatibility-actions (when icon (list (emacsvox-aural-compatibility-icon icon))))))

(defun emacsvox-mu4e--mark-result (before start)
  "Describe changes since BEFORE and the row reached from START.
Compare pending actions, including their destinations.  A repeated
mark can move to another message without changing any action."
  (let ((row (mu4e-message-at-point t)) changes)
    (maphash (lambda (id value)
               (unless (equal value (gethash id before))
                 (push (cons id (car value)) changes)))
             mu4e--mark-map)
    (maphash (lambda (id _)
               (unless (gethash id mu4e--mark-map)
                 (push (cons id 'unmark) changes)))
             before)
    (let* ((end (plist-get row :docid))
           (destination (and end (not (equal end start)) (emacsvox-mu4e--header-text row))))
      (if (not changes)
          (emacsvox-mu4e--present destination 'select-object 'navigation)
        (let* ((first (caar changes))
               (mark (cdar changes))
               (deletion (memq mark '(delete trash move refile)))
               (icon (cond (deletion 'delete-object)
                           ((eq mark 'unmark) 'deselect-object)
                           (t 'mark-object)))
               (label (pcase mark
                        ('delete "Marked for deletion") ('trash "Marked for trash")
                        ('move "Marked for moving") ('refile "Marked for refiling")
                        ('unmark "Unmarked") (_ "Marked")))
               (target (unless (cdr changes)
                         (save-excursion
                           (save-match-data
                             (when-let* (((mu4e~headers-goto-docid first))
                                         (msg (mu4e-message-at-point t)))
                               (emacsvox-mu4e--header-text msg)))))))
          (emacsvox-mu4e--present
           (concat (if (cdr changes)
                       (format "%d messages %s" (length changes) (downcase label))
                     (concat label (when target (concat " " target))))
                   (when (and destination (or (cdr changes) (not (equal first end))))
                     (concat ". " destination)))
           icon 'state-change))))))

(defun emacsvox-mu4e--mark-around (original &rest args)
  "Report actual mark changes once after ORIGINAL runs with ARGS."
  (if (or emacsvox-mu4e--mark-origin
          (not (cl-some #'ems-interactive-p emacsvox-mu4e--mark-commands)))
      (apply original args)
    (emacsvox-mu4e--check-view-message)
    (let* ((headers (emacsvox-mu4e--headers))
           (start (plist-get (mu4e-message-at-point t) :docid))
           (before (when (buffer-live-p headers)
                     (with-current-buffer headers
                       (when (hash-table-p (bound-and-true-p mu4e--mark-map))
                         (copy-hash-table mu4e--mark-map)))))
           (emacsvox-mu4e--mark-origin (current-buffer)))
      (prog1 (apply original args)
        (when (and before (buffer-live-p headers))
          (with-current-buffer headers
            (emacsvox-mu4e--mark-result before start)))))))

(dolist (target emacsvox-mu4e--mark-commands)
  (push (list target :around #'emacsvox-mu4e--mark-around) emacsvox-mu4e--advice))

(defconst emacsvox-mu4e--execute-commands
  '(mu4e-mark-execute-all mu4e-view-marked-execute))

(defun emacsvox--advice-mu4e-mark-execute-all-around (original &rest args)
  "Confirm mark actions only when ORIGINAL applies them with ARGS.
mu4e can clear every mark after a refusal.  Its execution hook runs
in the headers buffer, even when the command starts in a message."
  (if (not (cl-some #'ems-interactive-p emacsvox-mu4e--execute-commands))
      (apply original args)
    (emacsvox-mu4e--check-view-message)
    (let* ((headers (emacsvox-mu4e--headers))
           executed
           (observe (lambda (_mark _msg) (setq executed t))))
      (when (buffer-live-p headers)
        (with-current-buffer headers
          (add-hook 'mu4e-mark-execute-pre-hook observe nil t)))
      (unwind-protect
          (prog1 (apply original args)
            (when executed
              (emacsvox-mu4e--present "Executed all marks" 'task-done 'state-change)))
        (when (buffer-live-p headers)
          (with-current-buffer headers
            (remove-hook 'mu4e-mark-execute-pre-hook observe t)))))))

(dolist (target emacsvox-mu4e--execute-commands)
  (push (list target :around #'emacsvox--advice-mu4e-mark-execute-all-around)
        emacsvox-mu4e--advice))

(defun emacsvox-mu4e--main-opened ()
  "Announce the mu4e main view once it has been displayed."
  (with-current-buffer (window-buffer)
    (when (derived-mode-p 'mu4e-main-mode)
      (emacsvox-speak--destination 'open-object 'all))))

(defun emacsvox-mu4e--start (original &optional callback)
  "Follow ORIGINAL's CALLBACK when opening mu4e needs a server reply."
  (if (and callback (ems-interactive-p 'mu4e))
      (funcall original (lambda ()
                          (prog1 (funcall callback)
                            (emacsvox-mu4e--main-opened))))
    (funcall original callback)))

(defun emacsvox-mu4e--open (original &rest args)
  "Confirm a synchronous switch by ORIGINAL with ARGS.
On startup the server callback announces the displayed view."
  (let ((before (window-buffer)))
    (prog1 (apply original args)
      (when (and (ems-interactive-p 'mu4e) (not (car args))
                 (not (eq before (window-buffer))))
        (emacsvox-mu4e--main-opened)))))

(push '(mu4e--start :around emacsvox-mu4e--start) emacsvox-mu4e--advice)
(push '(mu4e :around emacsvox-mu4e--open) emacsvox-mu4e--advice)

(defun emacsvox-mu4e--update-process ()
  "Return the process attached to the mail retrieval buffer."
  (when-let* ((buffer (bound-and-true-p mu4e--update-buffer))
              ((buffer-live-p buffer)))
    (get-buffer-process buffer)))

(defun emacsvox-mu4e--update (original &rest args)
  "Announce a newly launched retrieval by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'mu4e-update-mail-and-index))
      (apply original args)
    (let ((before (emacsvox-mu4e--update-process)))
      (prog1 (apply original args)
        (when-let* ((process (emacsvox-mu4e--update-process))
                    ((not (eq before process))))
          (emacsvox-mu4e--present "Updating mail" 'progress 'state-change))))))

(push '(mu4e-update-mail-and-index :around emacsvox-mu4e--update)
      emacsvox-mu4e--advice)

(defun emacsvox-mu4e--install-advice ()
  "Install advice for Mu4e features loaded so far."
  (dolist (entry emacsvox-mu4e--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox-mu4e)))))))

(dolist (feature '(message mu4e mu4e-compose mu4e-headers mu4e-mark
                   mu4e-search mu4e-update mu4e-view))
  (eval `(with-eval-after-load ',feature
           (emacsvox-mu4e--install-advice))))

(provide 'emacsvox-mu4e)

;;; emacsvox-mu4e.el ends here
