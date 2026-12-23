;;; emacsvox-rst.el --- Speech-enable RST  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop rst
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
;; RST ==  rst-mode for editing rst text files.
;; This module speech-enables rst-mode.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)

;;;  Map Faces

(voice-setup-add-map
 '(
   (rst-block   voice-annotate)
   (rst-external   voice-animate)
   (rst-definition   voice-bolden-medium)
   (rst-directive voice-smoothen)
   (rst-comment   voice-monotone-extra)
   (rst-emphasis1   voice-animate)
   (rst-emphasis2   voice-animate-extra)
   (rst-literal   voice-monotone-medium)
   (rst-reference   voice-bolden)
   (rst-transition   voice-lighten)
   (rst-adornment   voice-animate)
   (rst-level-1 voice-bolden)
   (rst-level-2  voice-bolden-medium)
   (rst-level-3  voice-lighten-medium)
   (rst-level-4 voice-lighten-extra)
   ))

;;;  Speech-enable interactive commands:

(defmacro emacsvox-rst--define-after-advice (target &rest body)
  "Define direct after advice for interactive RST TARGET using BODY."
  (declare (indent 1))
  (let ((function
         (intern (format "emacsvox--advice-%s-after" target))))
    `(progn
       (defun ,function (&rest _)
         ,(format "Provide spoken feedback after `%s'." target)
         (when (ems-interactive-p ',target)
           ,@body))
       (advice-add
        ',target :after #',function '((name . emacsvox))))))

(emacsvox-rst--define-after-advice rst-shift-region
  (emacsvox-icon 'large-movement)
  (emacsvox-speak-line))

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(declare-function emacsvox-speak--destination-text "emacsvox-speak-status" ())
(declare-function rst-all-ttls "rst")
(declare-function rst-Ttl-contains "rst")
(declare-function rst-Ttl-get-title-beginning "rst")

(defun emacsvox-rst--section (original offset)
  "Report the heading reached by ORIGINAL with OFFSET, or the boundary."
  (let ((forward (ems-interactive-p 'rst-forward-section)))
    (if (not (or forward (ems-interactive-p 'rst-backward-section)))
        (funcall original offset)
      (let ((start (point))
            (step (if forward offset (- offset))))
        (prog1 (funcall original offset)
          ;; RST refreshes its title cache during movement.  At an edge
          ;; it can leave point at the start of the same title or at EOB.
          (cond
           ((zerop step) (emacsvox-speak--present-physical-line))
           ((cl-some (lambda (title)
                       (and (= (point) (rst-Ttl-get-title-beginning title))
                            (not (zerop (rst-Ttl-contains title start)))))
                     (rst-all-ttls))
            (emacsvox-speak--present-physical-line
             nil (list (emacsvox-aural-compatibility-icon 'section))))
           (t (emacsvox-aural-submit
               (if (< step 0) "No previous heading" "No next heading")
               :module 'rst :occasion 'navigation))))))))

(dolist (command '(rst-forward-section rst-backward-section))
  (advice-add command :around #'emacsvox-rst--section))

(emacsvox-rst--define-after-advice rst-forward-indented-block
  (emacsvox-icon 'section)
  (emacsvox-speak-line))

(dolist
    (target
     '(rst-adjust
       rst-adjust-section-title
       rst-display-adornments-hierarchy))
  (eval
   `(emacsvox-rst--define-after-advice ,target
      (emacsvox-icon 'task-done)
      (emacsvox-speak-line))))

;; The PDF and slide commands only launch a process.  Its last
;; operation removes a temporary file, so even a failed conversion
;; can return status zero.  Leave regular builds to compilation-mode.

(defun emacsvox-rst--preview-started (process)
  "Confirm a request once Emacs returns the preview PROCESS."
  (when (and (or (ems-interactive-p 'rst-compile-pdf-preview)
                 (ems-interactive-p 'rst-compile-slides-preview))
             (processp process))
    (emacsvox-aural-submit-notification
     (and emacsvox-speak-messages (not inhibit-message) "Preview requested")
     :module 'rst :occasion 'state-change
     :facts '(:events (operation-started))
     :compatibility-actions (list (emacsvox-aural-compatibility-icon 'progress))))
  process)

(dolist (command '(rst-compile-pdf-preview rst-compile-slides-preview))
  (advice-add command :filter-return #'emacsvox-rst--preview-started))

(defun emacsvox-rst--preview-result (status)
  "Confirm the pseudo-XML conversion only on a successful STATUS."
  (when (and (ems-interactive-p 'rst-compile-pseudo-region) (equal status 0))
    (emacsvox-icon 'task-done))
  status)

(advice-add 'rst-compile-pseudo-region :filter-return #'emacsvox-rst--preview-result)

(defun emacsvox-rst--config-result (file)
  "Report FILE or a miss for an explicit configuration search."
  (when (ems-interactive-p 'rst-compile-find-conf)
    (emacsvox-aural-submit
     (or file "No configuration file") :module 'rst :occasion 'navigation
     :compatibility-actions (and file (list (emacsvox-aural-compatibility-icon 'task-done)))))
  file)

(advice-add 'rst-compile-find-conf :filter-return #'emacsvox-rst--config-result)

(defun emacsvox-rst--title-copy (target title)
  "Return TITLE with explicit speech marks from its link TARGET."
  (with-current-buffer (marker-buffer target)
    (save-excursion
      (save-match-data
        (goto-char target)
        (let ((case-fold-search nil))
          (when (search-forward title (pos-eol) t)
            (emacsvox--plain-yank-choice
             (emacsvox-aural-source-substring (- (point) (length title)) (point)))))))))

(defun emacsvox-rst--toc-link (prefix _section source _keymap)
  "Keep explicit speech marks from SOURCE on the title after PREFIX.
RST builds both kinds of contents list from plain strings.  Each link
points to its own heading, even when two titles are identical."
  (when-let* ((start (+ (pos-bol 0) (length prefix)))
              (end (pos-eol 0))
              ((< start end))
              (target (get-text-property start 'rst-toc-target))
              ((and (markerp target) (buffer-live-p source)
                    (eq source (marker-buffer target))))
              (copy (emacsvox-rst--title-copy
                     target (buffer-substring-no-properties start end))))
    (pcase-dolist (`(,from ,to ,props) (object-intervals copy))
      (when props
        (add-text-properties (+ start from) (+ start to) props)))))

(advice-add 'rst-toc-insert-link :after #'emacsvox-rst--toc-link)

(emacsvox-rst--define-after-advice rst-toc
  (emacsvox-icon 'open-object)
  (emacsvox-speak-mode-line))

(dolist (target '(rst-toc-follow-link rst-toc-mode-follow-link-kill
                  rst-goto-section rst-toc-mode-goto-section))
  (eval
   `(emacsvox-rst--define-after-advice ,target
      (emacsvox-speak--present-physical-line
       nil (list (emacsvox-aural-compatibility-icon 'large-movement))))))

(dolist (target '(rst-toc-mode-return rst-toc-mode-return-kill rst-toc-quit-window))
  (eval
   `(emacsvox-rst--define-after-advice ,target
      (emacsvox-aural-submit
       (emacsvox-speak--destination-text)
       :module 'rst :occasion 'state-change :interruption-policy 'lane
       :compatibility-actions (list (emacsvox-aural-compatibility-icon 'close-object))))))

(emacsvox-rst--define-after-advice rst-force-fill-paragraph
  (emacsvox-icon 'fill-object)
  (emacsvox-speak-mode-line))

(emacsvox-rst--define-after-advice rst-mark-section
  (emacsvox-icon 'mark-object)
  (emacsvox-speak-line))

(defun emacsvox-rst--list (original beg end &rest args)
  "Compare the lines at BEG through END after ORIGINAL runs with ARGS."
  (let ((bullet (ems-interactive-p 'rst-bullet-list-region)))
    (if (not (or bullet (ems-interactive-p 'rst-enumerate-region)
                 (ems-interactive-p 'rst-convert-bullets-to-enumeration)))
        (apply original beg end args)
      ;; RST can replace a number with the same number, or edit at
      ;; the start of a line when the region starts inside its text.
      (let* ((start (save-excursion (goto-char beg) (pos-bol)))
             (limit (save-excursion (goto-char end) (copy-marker (pos-eol) t)))
             (before (buffer-substring-no-properties start limit)))
        (unwind-protect
            (prog1 (apply original beg end args)
              (let ((changed (not (equal before (buffer-substring-no-properties start limit)))))
                (emacsvox-aural-submit
                 (cond ((not changed) "List unchanged")
                       (bullet "Bulleted list") (t "Numbered list"))
                 :module 'rst :occasion 'state-change
                 :compatibility-actions
                 (and changed (list (emacsvox-aural-compatibility-icon 'item))))))
          (set-marker limit nil))))))

(dolist (target '(rst-bullet-list-region rst-convert-bullets-to-enumeration
                  rst-enumerate-region))
  (advice-add target :around #'emacsvox-rst--list))

(dolist
    (target
     '(rst-insert-list
       rst-insert-list-new-item
       rst-toc-insert))
  (eval
   `(emacsvox-rst--define-after-advice ,target
      (emacsvox-icon 'open-object)
      (emacsvox-speak-line))))

(dolist
    (target
     '(rst-join-paragraph
       rst-line-block-region
       rst-straighten-adornments
       rst-straighten-bullets-region))
  (eval
   `(emacsvox-rst--define-after-advice ,target
      (emacsvox-icon 'task-done)
      (emacsvox-speak-line))))

(provide 'emacsvox-rst)

;;; emacsvox-rst.el ends here
