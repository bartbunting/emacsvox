;;; emacsvox-magit-repositories.el --- Magit repository-list feedback -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop magit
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

;; Magit repository-list feedback.
;; Load through `emacsvox-magit'.  The facade owns activation.

;;; Code:

(require 'cl-lib)

;; Cross-module declarations.
(declare-function emacsvox-magit--collect-finished-processes "emacsvox-magit" nil)
(defvar emacsvox-magit--git-processes)
(defvar emacsvox-magit--git-results)
(defvar emacsvox--message-presenter)
(declare-function emacsvox-magit--line-content "emacsvox-magit" (&optional visibility))
(declare-function emacsvox-magit--submit-text "emacsvox-magit" (content facts occasion &optional icon icon-phase))
(declare-function emacsvox-magit-repository-facts "emacsvox-magit" (operation &optional event))
(declare-function emacsvox-magit-view-facts "emacsvox-magit" (kind event))
;; End cross-module declarations.
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-input-protection)
(require 'emacsvox-advice-search)
(require 'tabulated-list)
(defvar magit-repolist-columns)

(defun emacsvox-magit--repolist-id ()
  "Return the repository identifier at point, if any."
  (and
   (fboundp 'tabulated-list-get-id)
   (ignore-errors (tabulated-list-get-id))))

(defun emacsvox-magit--repolist-fields (function)
  "Call FUNCTION for each printed repository field and its bounds."
  (let ((start (point-min)) end)
    (while (< start (point-max))
      (setq end (next-single-property-change start 'tabulated-list-column-name nil (point-max)))
      (when-let* ((column (get-text-property start 'tabulated-list-column-name))
                  (id (tabulated-list-get-id start)))
        (funcall function id column start end))
      (setq start end))))

(defun emacsvox-magit--repolist-print (original &rest args)
  "Carry private fields through a repository list redraw by ORIGINAL with ARGS.
The first mark adds padding and refresh can change the row order.
Match the repository, column and text before restoring a field."
  (if (not (derived-mode-p 'magit-repolist-mode))
      (apply original args)
    (let ((masks (make-hash-table :test #'equal)))
      (emacsvox-magit--repolist-fields
       (lambda (id column start end)
         (when (emacsvox-aural--masked-completion-p start end)
           (puthash (list id column (buffer-substring-no-properties start end))
                    (emacsvox-aural--source-masks start end) masks))))
      (prog1 (apply original args)
        (when (> (hash-table-count masks) 0)
          (emacsvox-magit--repolist-fields
           (lambda (id column start end)
             (when-let* ((key (list id column (buffer-substring-no-properties start end)))
                         (mask (gethash key masks)))
               (emacsvox--restore-inserted-masks start mask)))))))))

(defun emacsvox-magit--repository-label (repository &optional line)
  "Read the name of REPOSITORY and protect its copies in a fresh LINE.
Magit can qualify the name for duplicate directories.  Only share
the basename with the final directory in the path column."
  (when (and (stringp repository) (not (string-empty-p repository)))
    (let* ((base (file-name-nondirectory (directory-file-name repository)))
           (label base) (start (line-beginning-position)) (end (line-end-position))
           (case-fold-search nil) positions)
      (save-match-data
        (save-excursion
          (cl-loop
           for (title _ function) in magit-repolist-columns
           for value across (tabulated-list-get-entry)
           when (and (stringp value)
                     (memq function '(magit-repolist-column-ident magit-repolist-column-path)))
           do
           (when-let* ((pos (text-property-any start end 'tabulated-list-column-name title)))
             (goto-char pos)
             (when (search-forward value
                                   (next-single-property-change
                                    pos 'tabulated-list-column-name nil end) t)
               (let ((from (- (point) (length value))))
                 (cond
                  ((eq function 'magit-repolist-column-ident)
                   (setq label (emacsvox--protect-choice-text value from (point)))
                   (when (string-prefix-p base label) (push from positions)))
                  ((equal base (file-name-nondirectory (directory-file-name value)))
                   (push (+ from (- (length (directory-file-name value)) (length base)))
                         positions)))))))))
      (when (string-prefix-p base label)
        (dolist (pos positions)
          (setq base (emacsvox--protect-choice-text base pos (+ pos (length base)))))
        (when (emacsvox-aural--marked-string-p base)
          (setq label (concat base (substring label (length base))))
          (when line
            (pcase-dolist (`(,from ,to ,props) (object-intervals base))
              (when-let* ((kind (plist-get props 'emacsvox-aural--password-source)))
                (dolist (pos positions)
                  (put-text-property (+ (- pos start) from) (+ (- pos start) to)
                                     'emacsvox-aural--password-source kind line)))))))
      label)))

(defun emacsvox-magit--repolist-line ()
  "Read the new row and protect both copies of its name."
  (let ((line (emacsvox-magit--line-content)))
    (emacsvox-magit--repository-label (emacsvox-magit--repolist-id) line)
    line))

(defun emacsvox-magit--repolist-result-content (label)
  "Return LABEL followed by the newly focused repository row."
  (let ((line (emacsvox-magit--repolist-line)))
    (concat
     (propertize (concat label ". ") 'personality 'voice-annotate)
     line)))

(defun emacsvox-magit--repository-marked-p ()
  "Return non-nil when the current row has a repository mark."
  (and (> tabulated-list-padding 0) (eq (char-after (line-beginning-position)) ?*)))

(defun emacsvox-magit--call-repolist-tag
    (original target operation event icon arguments)
  "Call ORIGINAL with ARGUMENTS and present a repository tag change.
TARGET, OPERATION, EVENT, and ICON describe the interaction."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((repository (emacsvox-magit--repolist-id))
           (label (emacsvox-magit--repository-label repository))
           (before (emacsvox-magit--repository-marked-p))
           (result (apply original arguments))
           (next (emacsvox-magit--repolist-id)))
      ;; The first mark can reprint the list with wider padding.
      (cond
       ((and label
             (save-excursion
               (unless (equal repository next) (forward-line -1))
               (and (equal repository (emacsvox-magit--repolist-id))
                    (not (eq before (emacsvox-magit--repository-marked-p))))))
        (emacsvox-magit--submit-text
         (emacsvox-magit--repolist-result-content
          (concat (if (eq operation 'mark) "Marked " "Unmarked ") label))
         (emacsvox-magit-repository-facts operation event)
         'state-change icon))
       ((and next (not (equal next repository)))
        (emacsvox-magit--submit-text
         (emacsvox-magit--repolist-line)
         (emacsvox-magit-view-facts 'repositories 'focus-entered)
         'navigation 'select-object)))
      result)))

(defun emacsvox--advice-magit-repolist-mark-around
    (original &rest arguments)
  "Present an interactively marked repository."
  (emacsvox-magit--call-repolist-tag
   original 'magit-repolist-mark 'mark 'entry-marked
   'mark-object arguments))

(defun emacsvox--advice-magit-repolist-unmark-around
    (original &rest arguments)
  "Present an interactively unmarked repository."
  (emacsvox-magit--call-repolist-tag
   original 'magit-repolist-unmark 'unmark 'entry-unmarked
   'unmark-object arguments))

(defun emacsvox--advice-magit-list-repositories-after (&rest _)
  "Present a repository list opened by the user."
  (when (ems-interactive-p 'magit-list-repositories)
    (with-current-buffer (window-buffer)
      (when (derived-mode-p 'magit-repolist-mode)
        (emacsvox-magit--submit-text
         (emacsvox-magit--repolist-result-content "Repository list")
         (emacsvox-magit-view-facts 'repositories 'vcs-view-opened)
         'navigation 'open-object)))))

(declare-function emacsvox-speak--remember-name "emacsvox-speak-status")

(defvar-local emacsvox-magit--repository-title nil
  "Directory and protected name supplied by the repository list.")

(defun emacsvox-magit--prepare-repository-title (title)
  "Keep the marked directory in TITLE protected after Magit renames a buffer."
  (when (equal default-directory (car emacsvox-magit--repository-title))
    (let ((name (cdr emacsvox-magit--repository-title))
          (case-fold-search nil))
      (save-match-data
        (when (string-match (concat "\\(?:^\\|[ /]\\)\\(" (regexp-quote name)
                                    "\\)\\(?:[/*<]\\|$\\)") title)
          (let ((source (car emacsvox-aural--protected-source-name)))
            (when (equal source title) (setq title source))
            (emacsvox-speak--remember-name
             (concat (substring title 0 (match-beginning 1)) name
                     (substring title (match-end 1))))))))))

(defun emacsvox--advice-magit-repolist-status-around (original &rest args)
  "Follow ORIGINAL with ARGS to the requested repository status."
  (if (not (ems-interactive-p 'magit-repolist-status))
      (apply original args)
    (let* ((id (emacsvox-magit--repolist-id))
           (label (emacsvox-magit--repository-label id))
           (directory (and id (file-name-as-directory (expand-file-name id))))
           (result (apply original args)))
      (with-current-buffer (window-buffer)
        (when (and (derived-mode-p 'magit-status-mode) (equal default-directory directory))
          (when-let* ((base (file-name-nondirectory (directory-file-name directory)))
                      ((and label (string-prefix-p base label)))
                      (name (substring label 0 (length base)))
                      ((emacsvox-aural--marked-string-p name)))
            (setq emacsvox-magit--repository-title (cons directory name))
            (add-function :after (local 'emacsvox-aural--prepare-source-name-function)
                          #'emacsvox-magit--prepare-repository-title))
          (emacsvox-magit--submit-text
           (emacsvox-magit--line-content)
           (append
            (emacsvox-magit-view-facts 'status 'vcs-view-opened)
            '(:vcs-operation open-status))
           'navigation 'open-object)))
      result)))

(defun emacsvox--advice-magit-repolist-refresh-around (original &rest args)
  "Read the resulting list once when ORIGINAL refreshes it with ARGS."
  (if (not (memq ems--interactive-fn-name '(magit-list-repositories revert-buffer)))
      (apply original args)
    (let* ((outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (message value)
              (or (and (derived-mode-p 'magit-repolist-mode)
                       (member (car message)
                               '("Listing repositories..." "Listing repositories...done")))
                  (and outer (funcall outer message value))))))
      (prog1 (apply original args)
        (when (and (derived-mode-p 'magit-repolist-mode) (ems-interactive-p 'revert-buffer))
          (emacsvox-magit--submit-text
           (emacsvox-magit--repolist-result-content "Refreshed repositories")
           (emacsvox-magit-repository-facts 'refresh 'refresh-completed)
           'notification 'task-done))))))

(defun emacsvox-magit--repository-set-description (repositories)
  "Return a concise description of REPOSITORIES."
  (if (eq repositories 'all)
      "all displayed repositories"
    (format
     "%d %s"
     (length repositories)
     (if (= (length repositories) 1) "repository" "repositories"))))

(defun emacsvox-magit--marked-directories ()
  "Collect repository names and paths marked in the displayed list.
Keep marks on the corresponding path component when Magit expands it."
  (let ((paths (make-hash-table :test #'equal)) (case-fold-search nil))
    (when (derived-mode-p 'magit-repolist-mode)
      (save-excursion
        (save-match-data
          (emacsvox-magit--repolist-fields
           (lambda (id column start end)
             (when (emacsvox-aural--masked-completion-p start end)
               (goto-char start)
               (when-let* ((fn (nth 2 (assoc column magit-repolist-columns)))
                           (dir (directory-file-name (expand-file-name id)))
                           (part (pcase fn
                                   ('magit-repolist-column-ident (file-name-nondirectory dir))
                                   ('magit-repolist-column-path
                                    (string-remove-prefix "~" (abbreviate-file-name dir)))))
                           ((not (string-empty-p part))) ((string-suffix-p part dir))
                           ((search-forward part end t))
                           (key (file-name-as-directory dir))
                           (path (gethash key paths key))
                           (offset (- (length dir) (length part)))
                           (copy (emacsvox--protect-choice-text
                                  (substring path offset (length dir))
                                  (- (point) (length part)) (point))))
                 (puthash key (concat (substring path 0 offset) copy "/") paths))))))))
    paths))

(declare-function emacsvox--protect-logged-message "emacsvox-advice-messages" (text))

(defun emacsvox--advice-magit-repolist-fetch-around
    (original repositories &rest arguments)
  "Present aggregate fetch lifecycle for REPOSITORIES."
  (if (not (ems-interactive-p 'magit-repolist-fetch))
      (apply original repositories arguments)
    (let ((emacsvox-magit--git-results (vector 0 nil))
          (emacsvox-magit--git-processes nil)
          (source (current-buffer))
          (paths (emacsvox-magit--marked-directories))
          started
          (description
           (emacsvox-magit--repository-set-description repositories))
          (facts
           (append
            (emacsvox-magit-view-facts 'repositories nil)
            '(:vcs-operation fetch))))
      (condition-case error-data
          (let* ((outer (bound-and-true-p emacsvox--message-presenter))
                 (result
                  ;; Magit says "done" even when the update failed.  Keep
                  ;; the messages on screen and let Git errors through.
                  (let ((emacsvox--message-presenter
                         (lambda (args message)
                           (cond
                            ((and (null (cdr args)) (stringp (car args))
                                  (string-match-p
                                   (rx bos "(" (+ digit) "/" (+ digit)
                                       ") Fetching in " (literal default-directory)
                                       "..." (? "done") eos)
                                   (car args)))
                             (when-let* ((path (gethash default-directory paths))
                                         (message-log-max))
                               (emacsvox--protect-logged-message
                                (string-replace default-directory path (car args))))
                             ;; The first banner follows credential prompts.
                             ;; There is no banner for an empty list.
                             (unless started
                               (setq started t)
                               (emacsvox-magit--submit-text
                                (format "Fetching %s" description)
                                facts 'notification 'progress))
                             t)
                            ((and (eq source (current-buffer)) started
                                  (member (car args) '("Listing repositories..."
                                                       "Listing repositories...done"))) t)
                            (outer (funcall outer args message))))))
                    (apply original repositories arguments)))
                 (_ (emacsvox-magit--collect-finished-processes))
                 (total (aref emacsvox-magit--git-results 0))
                 (failed (length (aref emacsvox-magit--git-results 1))))
            (emacsvox-magit--submit-text
             (cond ((zerop total) "No repositories fetched")
                   ((zerop failed) (format "Fetched %s" description))
                   ((= failed total) (format "Failed to fetch %s" description))
                   (t (format "Fetched %d of %d repositories; %d failed"
                              (- total failed) total failed)))
             (plist-put
              (copy-sequence facts)
              :events (list (if (and (> total 0) (zerop failed))
                                'operation-completed 'operation-failed)))
             'notification (if (and (> total 0) (zerop failed))
                               'task-done 'warn-user))
            result)
        (error
         (emacsvox-magit--submit-text
          (format "Failed to fetch %s" description)
          (plist-put
           (copy-sequence facts)
           :events '(operation-failed))
          'notification 'warn-user)
         (signal (car error-data) (cdr error-data)))))))

(declare-function emacsvox-speak--remember-visited-path "emacsvox-speak-status" (source))

(defun emacsvox-magit--read-repository-file (spec)
  "Read the repository selection and file with SPEC, keeping the file's marks."
  (emacsvox-replace--read-template
   (lambda ()
     (let ((args (advice-eval-interactive-spec spec)))
       (emacsvox-replace--mark-template (cadr args))
       args))))

(defun emacsvox--advice-magit-repolist-find-file-other-frame-around
    (original repositories file &rest arguments)
  "Present FILE after ORIGINAL visits it in REPOSITORIES with ARGUMENTS."
  (interactive #'emacsvox-magit--read-repository-file)
  (if (not (ems-interactive-p 'magit-repolist-find-file-other-frame))
      (apply original repositories file arguments)
    (let ((open (symbol-function 'find-file-other-frame))
          (paths (emacsvox-magit--marked-directories))
          (plain (substring-no-properties file))
          (visited 0))
      (cl-letf (((symbol-function 'find-file-other-frame)
                 (lambda (name &rest args)
                   (let* ((dir (gethash default-directory paths default-directory))
                          (buffer (apply open name args)))
                     (when (and (equal name plain) (buffer-live-p buffer))
                       (cl-incf visited)
                       (with-current-buffer buffer
                         (emacsvox-speak--remember-visited-path
                          (if (file-name-absolute-p file) file (concat dir file)))))
                     buffer))))
        (prog1 (apply original repositories plain arguments)
          (when (> visited 0)
            (emacsvox-magit--submit-text
             (format "Opened %s in %s" file
                     (emacsvox-magit--repository-set-description repositories))
             (append
              (emacsvox-magit-view-facts 'repositories 'operation-completed)
              '(:vcs-operation find-file))
             'state-change 'open-object)))))))

(defconst emacsvox-magit--repolist-around-advice
  '((tabulated-list-print emacsvox-magit--repolist-print)
    (magit-repolist-status emacsvox--advice-magit-repolist-status-around)
    (magit-repolist-refresh emacsvox--advice-magit-repolist-refresh-around)
    (magit-repolist-mark
     emacsvox--advice-magit-repolist-mark-around)
    (magit-repolist-unmark
     emacsvox--advice-magit-repolist-unmark-around)
    (magit-repolist-fetch
     emacsvox--advice-magit-repolist-fetch-around)
    (magit-repolist-find-file-other-frame
     emacsvox--advice-magit-repolist-find-file-other-frame-around))
  "Around advice for repository-list interactions.")

(defconst emacsvox-magit--repolist-after-advice
  '((magit-list-repositories
     emacsvox--advice-magit-list-repositories-after))
  "After advice for repository-list interactions.")

(provide 'emacsvox-magit-repositories)
;;; emacsvox-magit-repositories.el ends here
