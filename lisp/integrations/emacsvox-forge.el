;;; emacsvox-forge.el --- Speech-enable FORGE  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop forge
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
;; FORGE ==  Work with Github, Gitlab etc from inside magit.
;; This module speech-enables magit/forge.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'eieio)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-input-protection)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (forge-post-author voice-lighten)
   (forge-post-date voice-animate)
   (forge-topic-closed voice-lighten)
   (forge-topic-merged voice-monotone)
   (forge-topic-open voice-bolden)
   (forge-topic-unmerged voice-animate)
   (forge-topic-unread voice-animate)))

;;;  Interactive Commands:

(defconst emacsvox-forge--advice-targets
  '(forge-create-issue forge-create-discussion forge-create-post forge-create-pullreq
    forge-list-discussions forge-list-issues forge-list-notifications forge-list-pullreqs
    forge-list-topics forge-list-global-topics forge-list-global-issues forge-list-global-pullreqs
    forge-visit-discussion forge-visit-issue forge-visit-pullreq forge-visit-topic
    forge-visit-this-topic)
  "Forge commands that open lists, topics or post editors.")

(declare-function magit-section-value-if "ext:magit-section" (condition &optional section))
(declare-function magit-section-match "ext:magit-section" (condition &optional section))
(declare-function magit-current-section "ext:magit-section" ())
(declare-function closql-oref "ext:closql" (obj slot))
(declare-function emacsvox-magit--line-content "emacsvox-magit" (&optional visibility))
(declare-function emacsvox-speak--formatted-header "emacsvox-speak-status" ())
(declare-function emacsvox--protect-source-copy "emacsvox-advice-completion" (text beg end))

(defvar forge-buffer-topic)
(defvar forge-edit-post-hook)
(defvar transient--prefix)
(defvar magit-display-buffer-noselect)

(defvar emacsvox-forge--opening-title nil
  "Topic identity and marked title on the row being visited.")

(defvar-local emacsvox-forge--header-title nil
  "Topic identity and title marks to keep when Forge refreshes the header.")

(defun emacsvox-forge--row-title ()
  "Return the identity and marked title of the topic at point."
  (when-let* (((derived-mode-p 'magit-section-mode))
              (topic (magit-section-value-if '(issue discussion pullreq)))
              ((and (eieio-object-p topic) (object-of-class-p topic 'forge-topic)))
              (title (closql-oref topic 'title))
              ((not (string-empty-p title))))
    (save-match-data
      (save-excursion
        (goto-char (pos-eol))
        (let ((case-fold-search nil))
          (when (search-backward title (pos-bol) t)
            (let ((copy (emacsvox--protect-choice-text
                         title (match-beginning 0) (match-end 0))))
              (when (or (emacsvox-aural--marked-string-p copy)
                        (text-property-not-all 0 (length copy) 'personality nil copy))
                (cons (closql-oref topic 'id) (emacsvox--plain-yank-choice copy))))))))))

(defun emacsvox-forge--protect-header (&rest _)
  "Keep the selected row's marks on the same topic's displayed title."
  (when-let* ((source (or emacsvox-forge--opening-title emacsvox-forge--header-title))
              (title (cdr source))
              ((and forge-buffer-topic (equal (car source) (closql-oref forge-buffer-topic 'id))
                    (stringp header-line-format) (string-suffix-p title header-line-format)))
              (start (- (length header-line-format) (length title))))
    (setq emacsvox-forge--header-title source
          header-line-format (copy-sequence header-line-format))
    (pcase-dolist (`(,from ,to ,props) (object-intervals title))
      (when props
        (add-text-properties (+ start from) (+ start to) props header-line-format)))))

(defun emacsvox-forge--quote (prefix)
  "Read the selected part of a post, or its full body with PREFIX."
  (when (and (derived-mode-p 'forge-topic-mode) (magit-section-match 'post)
             (or (use-region-p) prefix))
    (let* ((region (use-region-p))
           (section (magit-current-section))
           (bounds (if region (list (region-beginning) (region-end))
                     (mapcar (lambda (slot) (slot-value section slot)) '(content end))))
           (source (emacsvox--protect-typed-text
                    (apply #'buffer-substring-no-properties bounds) (car bounds) (cadr bounds))))
      (concat (replace-regexp-in-string "^" "> " (if region source (string-trim source)))
              "\n\n"))))

(defun emacsvox-forge--open-reply (original args quotation)
  "Restore marks on QUOTATION before other draft hooks or display.
Call ORIGINAL with ARGS.  Match only the newly appended quotation."
  (let ((forge-edit-post-hook
         (cons (lambda ()
                 (let ((start (- (point-max) (length quotation))))
                   (when (>= start (point-min))
                     (emacsvox--protect-source-copy quotation start (point-max)))))
               forge-edit-post-hook)))
    (apply original args)))

(defun emacsvox-forge--present (command)
  "Read the heading and focused row of the view selected by COMMAND."
  (let* ((magit (featurep 'emacsvox-magit))
         (heading (and header-line-format (string-trim (emacsvox-speak--formatted-header))))
         (line (if (and magit (derived-mode-p 'magit-section-mode))
                   (emacsvox-magit--line-content)
                 (emacsvox-aural-source-substring (pos-bol) (pos-eol))))
         (content (if (or (not heading) (string-empty-p heading)) line
                    (if (or (string-blank-p line) (equal (string-trim line) "#"))
                        heading
                      (concat heading ". " line)))))
    (emacsvox-aural-submit
     content :module (if magit 'magit 'forge) :occasion 'navigation
     :facts (if magit (list :role 'vcs-view :vcs-view-kind 'other
                            :events '(vcs-view-opened) :vcs-operation command)
              '(:events (focus-entered)))
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'open-object)))))

(defun emacsvox-forge--open (original &rest args)
  "Call ORIGINAL with ARGS and read the Forge view that took focus."
  (let ((command ems--interactive-fn-name))
    (if (not (and (memq command emacsvox-forge--advice-targets)
                  (ems-interactive-p command)))
        (apply original args)
      (let* ((source (current-buffer))
             (menu (bound-and-true-p transient--prefix))
             (post (memq command '(forge-create-post forge-create-issue
                                   forge-create-pullreq forge-create-discussion)))
             (quotation (and (eq command 'forge-create-post) (emacsvox-forge--quote (car args))))
             (emacsvox-forge--opening-title (unless post (emacsvox-forge--row-title))))
        (prog1 (if quotation (emacsvox-forge--open-reply original args quotation)
                 (apply original args))
          (with-current-buffer (window-buffer)
            (when (and (not (bound-and-true-p magit-display-buffer-noselect))
                       (if post
                           (and (derived-mode-p 'forge-post-mode) (not (eq source (current-buffer))))
                         (derived-mode-p 'forge-topic-mode 'forge-topics-mode
                                         'forge-notifications-mode)))
              ;; Let a newly opened Transient menu announce its own controls.
              (unless (and (featurep 'emacsvox-transient)
                           (bound-and-true-p transient--prefix)
                           (not (eq menu transient--prefix)))
                (emacsvox-forge--present command)))))))))

(defun emacsvox-forge--install-advice ()
  "Install native advice after Forge loads."
  (dolist (target emacsvox-forge--advice-targets)
    (when (and (fboundp target) (not (advice-member-p #'emacsvox-forge--open target)))
      (advice-add target :around #'emacsvox-forge--open '((name . emacsvox)))))
  (unless (advice-member-p #'emacsvox-forge--protect-header 'forge-topic-refresh-buffer)
    (advice-add 'forge-topic-refresh-buffer :after #'emacsvox-forge--protect-header)))

(with-eval-after-load 'forge
  (emacsvox-forge--install-advice))

(provide 'emacsvox-forge)

;;; emacsvox-forge.el ends here
