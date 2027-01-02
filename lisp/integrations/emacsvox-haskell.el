;;; emacsvox-haskell.el --- Speech-enable HASKELL  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop haskell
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
;; Speech-enable package haskell-mode

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'emacsvox-input-protection)
(declare-function haskell-indentation-mode "ext:haskell-indentation" (&optional arg))
(declare-function haskell-sort-imports-decl-points "ext:haskell-sort-imports" ())

;;;  Map Faces:

(voice-setup-add-map
 '(
   (haskell-c2hs-hook-name-face voice-lighten)
   (haskell-c2hs-hook-pair-face voice-brighten)
   (haskell-constructor-face voice-bolden)
   (haskell-debug-heading-face voice-smoothen-extra)
   (haskell-debug-keybinding-face voice-smoothen)
   (haskell-debug-muted-face voice-annotate)
   (haskell-debug-newline-face voice-monotone-extra)
   (haskell-debug-trace-number-face voice-lighten)
   (haskell-debug-warning-face voice-warning)
   (haskell-definition-face voice-type-personality)
   (haskell-error-face voice-warning)
   (haskell-hole-face voice-bolden)
   (haskell-interactive-face-compile-error voice-warning)
   (haskell-interactive-face-compile-warning voice-warning)
   (haskell-interactive-face-garbage voice-monotone-medium)
   (haskell-interactive-face-prompt voice-brighten)
   (haskell-interactive-face-prompt-cont voice-brighten-extra)
   (haskell-interactive-face-result voice-lighten)
   (haskell-keyword-face voice-keyword-personality)
   (haskell-liquid-haskell-annotation-face voice-bolden-extra)
   (haskell-literate-comment-face voice-monotone-extra)
   (haskell-operator-face voice-smoothen-extra)
   (haskell-pragma-face voice-monotone-medium)
   (haskell-quasi-quote-face voice-string-personality)
   (haskell-type-face voice-type-personality)
   (haskell-warning-face voice-warning)))

;;;  Interactive Commands:
'(
  haskell-delete-nested
  haskell-describe
  haskell-ds-backward-decl
  haskell-ds-forward-decl
  haskell-error-mode
  haskell-font-lock--forward-type
  haskell-hide-toggle
  haskell-hide-toggle-all
  haskell-hoogle
  haskell-hoogle-kill-server
  haskell-hoogle-lookup-from-local
  haskell-hoogle-lookup-from-website
  haskell-hoogle-start-server
  haskell-indent-align-guards-and-rhs
  haskell-indent-cycle
  haskell-indent-insert-equal
  haskell-indent-insert-guard
  haskell-indent-insert-otherwise
  haskell-indent-insert-where
  haskell-indent-mode
  haskell-indent-put-region-in-literate
  haskell-indentation-common-electric-command
  haskell-indentation-indent-backwards
  haskell-indentation-indent-line
  haskell-indentation-indent-rigidly
  haskell-indentation-mode
  haskell-indentation-newline-and-indent
  haskell-kill-nested
  haskell-kill-session-process
  haskell-literate-mode
  haskell-menu
  haskell-menu-mode
  haskell-menu-mode-ret
  haskell-mode
  haskell-mode-enable-process-minor-mode
  haskell-mode-find-uses
  haskell-mode-format-imports
  haskell-mode-generate-tags
  haskell-mode-goto-loc
  haskell-mode-insert-scc-at-point
  haskell-mode-kill-scc-at-point
  haskell-mode-menu
  haskell-mode-show-type-at
  haskell-mode-stylish-buffer
  haskell-mode-tag-find
  haskell-mode-toggle-scc-at-point
  haskell-mode-view-news
  haskell-move-nested-left
  haskell-move-nested-right
  haskell-navigate-imports
  haskell-navigate-imports-go
  haskell-navigate-imports-return
  haskell-presentation-clear
  haskell-presentation-mode
  haskell-process-cabal
  haskell-process-cabal-build
  haskell-process-cabal-macros
  haskell-process-cd
  haskell-process-clear
  haskell-process-do-info
  haskell-process-do-type
  haskell-process-generate-tags
  haskell-process-interrupt
  haskell-process-load-file
  haskell-process-load-or-reload
  haskell-process-minimal-imports
  haskell-process-reload
  haskell-process-reload-devel-main
  haskell-process-restart
  haskell-process-unignore
  haskell-rgrep
  haskell-session-change
  haskell-session-change-target
  haskell-session-kill
  haskell-sort-imports
  haskell-svg-toggle-render-images
  haskell-unicode-input-method-enable
  haskell-update-ghc-support
  haskell-yesod-parse-routes-mode
  )

(defvar emacsvox-haskell--advice nil
  "Current Haskell mode targets and their native advice functions.")
(setq emacsvox-haskell--advice nil)

(defun emacsvox-haskell--align-source (line)
  "Keep marks on the fields Haskell Mode extracts from LINE."
  ;; The caller uses the match data to divide the line before padding it.
  (when line
    (save-match-data
      (emacsvox--protect-choice-text line (pos-bol) (pos-eol)))))

(push '(haskell-align-imports-line-match-it :filter-return emacsvox-haskell--align-source)
      emacsvox-haskell--advice)

(defun emacsvox-haskell--sort-source (original &rest args)
  "Protect the declarations collected by ORIGINAL with ARGS.
Identical imports can be merged.  Keep marks from every occurrence,
including on continuation lines."
  (let ((start (point)) (imports (apply original args)))
    (save-excursion
      (save-match-data
        (let ((end (point)) (copies (make-hash-table :test #'equal)))
          (goto-char start)
          (while (re-search-forward "^import" end t)
            (pcase-let* ((`(,beg . ,last) (haskell-sort-imports-decl-points))
                         (text (buffer-substring-no-properties beg last)))
              (puthash text (emacsvox--protect-choice-text
                             (gethash text copies text) beg last)
                       copies)))
          (mapcar (lambda (text) (gethash text copies text)) imports))))))

(push '(haskell-sort-imports-collect-imports :around emacsvox-haskell--sort-source)
      emacsvox-haskell--advice)

(defun emacsvox-haskell--marked-p (start end)
  "Check START through END for marks that could survive formatting."
  (or (cl-some (lambda (prop) (text-property-not-all start end prop nil))
               '(secret emacsvox--overlay-secret emacsvox-aural--password-source personality))
      (cl-some (lambda (ov) (overlay-get ov 'secret)) (overlays-in start end))))

(defun emacsvox-haskell--format-fields (visit &optional fields)
  "Call VISIT with the key and bounds of each field in marked rows.
With FIELDS, revisit just the rows recorded before formatting.
Stylish Haskell can move the qualified keyword, reorder imports,
merge their members and change padding.  Match members within
the same import group and header.  For ordinary lines, keep
equal rows and repeated words separate."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (let ((case-fold-search nil) (group 0) in-group
            (rows (make-hash-table :test #'equal)))
        (while (< (point) (point-max))
          (let* ((import (looking-at "import[ \t]"))
                 (end (save-excursion
                        (when import
                          (while (looking-at ".*\n[ \t]+[^ \t\n]") (forward-line 1)))
                        (pos-eol)))
                 (body (and import (save-excursion (search-forward "(" end t))))
                 (header (buffer-substring-no-properties (point) (if body (1- body) end)))
                 (row (if import
                          (let ((words (split-string header)))
                            (unless in-group (cl-incf group))
                            (list group (not (null body)) (and (member "qualified" words) t)
                                  (remove "qualified" words)))
                        (setq header (replace-regexp-in-string "[ \t]+" "" header))
                        (cons header (cl-incf (gethash header rows 0)))))
                 (index 0))
            (setq in-group import)
            (when (if fields (gethash row fields) (emacsvox-haskell--marked-p (point) end))
              (while (re-search-forward "[[:alnum:]_']+\\|[^ \t\n]" end t)
                (let* ((word (match-string-no-properties 0))
                       (slot (unless (or (and body (>= (match-beginning 0) body))
                                         (and import (equal word "qualified")))
                               (cl-incf index))))
                  (save-match-data
                    (funcall visit (list row slot word) (match-beginning 0) (point))))))
            (goto-char end)
            (forward-line 1)))))))

(defun emacsvox-haskell--format-marks ()
  "Collect explicit masks and voices before replacing formatted text."
  (when (emacsvox-haskell--marked-p (point-min) (point-max))
    (let ((fields (make-hash-table :test #'equal)))
      (emacsvox-haskell--format-fields
       (lambda (key start end)
         (let* ((word (gethash key fields (nth 2 key)))
                (copy (emacsvox--protect-choice-text word start end)))
           (unless (eq word copy)
             (puthash (car key) t fields)
             (puthash key copy fields)))))
      (unless (zerop (hash-table-count fields)) fields))))

(defun emacsvox-haskell--present-edit (icon phase)
  "Read the resulting line with ICON at PHASE."
  (emacsvox-aural-call-with-submission
   #'emacsvox-speak--present-physical-line
   :arguments (list nil (list (emacsvox-aural-compatibility-icon icon phase)))
   :module 'haskell :occasion 'edit :facts '(:events (object-changed))))

(defun emacsvox-haskell--stylish (original &rest args)
  "Restore marks after ORIGINAL replaces the buffer, including on save."
  (let* ((interactive-p (ems-interactive-p 'haskell-mode-stylish-buffer))
         (tick (buffer-chars-modified-tick))
         (before (and interactive-p (buffer-hash)))
         (fields (emacsvox-haskell--format-marks)))
    (prog1 (apply original args)
      (when (/= tick (buffer-chars-modified-tick))
        (when fields
          (emacsvox-haskell--format-fields
           (lambda (key start end)
             (when-let* ((word (gethash key fields)))
               (emacsvox--restore-inserted-masks start (emacsvox-aural--mask-passwords word))
               (emacsvox--restore-inserted-voices start end word)))
           fields))
        (when (and before (not (equal before (buffer-hash))))
          (emacsvox-haskell--present-edit 'task-done 'after))))))

(push '(haskell-mode-stylish-buffer :around emacsvox-haskell--stylish)
      emacsvox-haskell--advice)

(defvar emacsvox-haskell--navigating nil
  "Non-nil while a Haskell lookup owns any interactive tag fallback.")

(defun emacsvox-haskell--move (target original &rest args)
  "Report TARGET's destination once when ORIGINAL with ARGS changes it."
  (if (or emacsvox-haskell--navigating (not (eq ems--interactive-fn-name target)))
      (apply original args)
    (let ((emacsvox-haskell--navigating t))
      (apply #'emacsvox--code-movement-around
             'haskell target 'large-movement 'before original args))))

(dolist (target
         '(haskell-cabal-beginning-of-section haskell-cabal-beginning-of-subsection
           haskell-cabal-end-of-section haskell-cabal-end-of-subsection
           haskell-cabal-goto-benchmark-section haskell-cabal-goto-common-section
           haskell-cabal-goto-executable-section haskell-cabal-goto-exposed-modules
           haskell-cabal-goto-library-section haskell-cabal-goto-test-suite-section
           haskell-cabal-next-section haskell-cabal-next-subsection
           haskell-cabal-previous-section haskell-cabal-previous-subsection
           haskell-cabal-section-end haskell-forward-sexp haskell-mode-jump-to-def
           haskell-interactive-mode-bol haskell-interactive-mode-beginning
           haskell-interactive-mode-prompt-next haskell-interactive-mode-prompt-previous
           haskell-interactive-mode-error-backward haskell-interactive-mode-error-forward
           haskell-interactive-switch haskell-interactive-switch-back
           haskell-mode-jump-to-def-or-tag haskell-mode-jump-to-tag
           haskell-mode-tag-find haskell-mode-goto-loc haskell-navigate-imports
           haskell-navigate-imports-go haskell-navigate-imports-return))
  (push (list target :around (apply-partially #'emacsvox-haskell--move target))
        emacsvox-haskell--advice))

(defun emacsvox--advice-haskell-cabal-mode-after (&rest _)
  "speak."
  (when (ems-interactive-p 'haskell-cabal-mode)
    (emacsvox-setup-programming-mode)))

(push '(haskell-cabal-mode :after
        emacsvox--advice-haskell-cabal-mode-after)
      emacsvox-haskell--advice)

;;; Interactive input

(defvar haskell-interactive-mode-prompt-start)
(defvar haskell-interactive-mode-old-prompt-start)
(defvar emacsvox--message-presenter)
(declare-function haskell-interactive-at-compile-message "ext:haskell-interactive-mode" ())
(declare-function emacsvox-speak--present-source-line "emacsvox-speak")
(defvar emacsvox-haskell--copying nil
  "Non-nil when copying the current line to the prompt.")

(defun emacsvox-haskell--history-entry (args)
  "Keep marks on the history copy in ARGS.  Leave the process input alone."
  ;; Haskell Mode has already advanced the prompt to the end of the input.
  (let ((start haskell-interactive-mode-old-prompt-start))
    (if (and (markerp start) (eq (marker-buffer start) (current-buffer))
             (<= (point-min) start (point-max)))
        (list (emacsvox--protect-choice-text (car args) start (point-max)))
      args)))

(defun emacsvox-haskell--prompt-copy (args)
  "Keep marks on the line in ARGS when copying it to the prompt."
  ;; Haskell Mode strips the prompt if present, keeping the line's suffix.
  (if-let* (emacsvox-haskell--copying
            (end (pos-eol))
            (start (- end (length (car args))))
            ((>= start (pos-bol))))
      (list (emacsvox--protect-choice-text (car args) start end))
    args))

(defun emacsvox-haskell--input-start ()
  "Return the start of the recalled input or the prompt if the input is empty."
  (let ((start haskell-interactive-mode-prompt-start))
    (when (and (markerp start) (eq (marker-buffer start) (current-buffer))
               (<= (point-min) start (point-max)))
      (if (< start (point-max))
          (marker-position start)
        (save-excursion (goto-char start) (pos-bol))))))

(defun emacsvox-haskell--copy-line (original &rest args)
  "Read the line copied by ORIGINAL with ARGS, including through Return."
  (let ((emacsvox-haskell--copying t)
        (target (if (eq ems--interactive-fn-name 'haskell-interactive-mode-return)
                    'haskell-interactive-mode-return
                  'haskell-interactive-copy-to-prompt)))
    (apply #'emacsvox--repl-history-around
           'haskell 'haskell-history #'emacsvox-haskell--input-start target original args)))

(dolist (entry '((haskell-interactive-mode-history-add :filter-args emacsvox-haskell--history-entry)
                 (haskell-interactive-mode-set-prompt :filter-args emacsvox-haskell--prompt-copy)
                 (haskell-interactive-copy-to-prompt :around emacsvox-haskell--copy-line)))
  (push entry emacsvox-haskell--advice))

(dolist (target '(haskell-interactive-mode-history-previous haskell-interactive-mode-history-next))
  (push (list target :around
              (apply-partially #'emacsvox--repl-history-around
                               'haskell 'haskell-history #'emacsvox-haskell--input-start target))
        emacsvox-haskell--advice))

(declare-function haskell-process-cmd "ext:haskell-process" (process))
(declare-function haskell-process-process "ext:haskell-process" (process))

(defvar emacsvox-haskell--sending nil
  "Buffer where Return is handling input at the GHCi prompt.")

(defvar emacsvox-haskell--queued-inputs (make-hash-table :test #'eq :weakness 'key)
  "GHCi commands awaiting dispatch.  Discarded requests can be collected.")

(defun emacsvox-haskell--handle-input (original &rest args)
  "Track input handled by ORIGINAL with ARGS separately from old lines and errors."
  (let ((emacsvox-haskell--sending
         (and (ems-interactive-p 'haskell-interactive-mode-return) (current-buffer))))
    (apply original args)))

(defun emacsvox-haskell--queue-input (_process command)
  "Follow the interactive COMMAND if Haskell Mode queues it."
  (when (eq emacsvox-haskell--sending (current-buffer))
    (setq emacsvox-haskell--sending nil)
    (puthash command t emacsvox-haskell--queued-inputs)))

(defun emacsvox-haskell--send (original process text)
  "Cue prompt input after ORIGINAL sends TEXT to a running PROCESS."
  (let* ((command (haskell-process-cmd process))
         (input (or (eq emacsvox-haskell--sending (current-buffer))
                    (gethash command emacsvox-haskell--queued-inputs)))
         (child (and input (haskell-process-process process)))
         (running (and (processp child) (eq (process-status child) 'run))))
    (when input
      ;; Replies to a program reading stdin go straight to the running child.
      (setq emacsvox-haskell--sending nil)
      (remhash command emacsvox-haskell--queued-inputs))
    (prog1 (funcall original process text)
      (when running
        (emacsvox-aural-submit-actions
         :module 'haskell :occasion 'state-change
         :facts '(:role command-input :command-interaction-kind repl
                  :events (command-submitted) :command-operation submit
                  :command-input-origin current)
         :compatibility-actions (list (emacsvox-aural-compatibility-icon 'more)))))))

(dolist (entry '((haskell-interactive-handle-expr :around emacsvox-haskell--handle-input)
                 (haskell-process-queue-command :before emacsvox-haskell--queue-input)
                 (haskell-process-send-string :around emacsvox-haskell--send)))
  (push entry emacsvox-haskell--advice))

(defun emacsvox-haskell--follow-error (target original &rest args)
  "Read the source visited by TARGET through ORIGINAL with ARGS.
Space restores the REPL window as soon as the preview finishes."
  (if (not (and (eq target ems--interactive-fn-name)
                (save-match-data (haskell-interactive-at-compile-message))))
      (apply original args)
    (let* ((found next-error-found-function)
           (outer (bound-and-true-p emacsvox--message-presenter))
           (next-error-found-function
            (lambda (from to)
              (funcall found from to)
              (when (and (eq to (window-buffer)) (ems-interactive-p target))
                (with-current-buffer to
                  (emacsvox-speak--present-source-line
                   'haskell (eq target 'haskell-interactive-mode-space))))))
           (emacsvox--message-presenter
            (lambda (message result)
              (or (and (null ems--interactive-fn-name)
                       (member (car message) '("Current locus from %s" "%s locus from %s")))
                  (and outer (funcall outer message result))))))
      (apply original args))))

(dolist (target '(haskell-interactive-mode-return haskell-interactive-mode-space))
  (push (list target :around (apply-partially #'emacsvox-haskell--follow-error target))
        emacsvox-haskell--advice))

;;; Haskell and Cabal edits

(declare-function emacsvox-speak--folded-ranges "emacsvox-speak")

(defun emacsvox-haskell--folds ()
  "Return Hideshow's hidden ranges in reverse order."
  (emacsvox-speak--folded-ranges (overlays-in (point-min) (point-max)) 'hs))

(defun emacsvox-haskell--covers-p (folds ranges)
  "Return non-nil when FOLDS still hide every part of RANGES."
  (cl-every (lambda (range)
              (while (and folds (> (caar folds) (car range))) (pop folds))
              (and folds (>= (cdar folds) (cdr range))))
            ranges))

(defun emacsvox-haskell--fold (target original &rest args)
  "Cue a visibility change after TARGET runs ORIGINAL with ARGS."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let ((before (emacsvox-haskell--folds)))
      (prog1 (apply original args)
        (let ((after (emacsvox-haskell--folds)))
          (unless (equal before after)
            ;; Toggle All can expose and hide blocks in the same action.
            (emacsvox-icon
             (cond ((emacsvox-haskell--covers-p after before) 'close-object)
                   ((emacsvox-haskell--covers-p before after) 'open-object)
                   (t 'modified-object)))))))))

(dolist (target '(haskell-hide-toggle haskell-hide-toggle-all))
  (push (list target :around (apply-partially #'emacsvox-haskell--fold target))
        emacsvox-haskell--advice))

(defun emacsvox-haskell--delete-block (target original &rest args)
  "Read the block TARGET removes through ORIGINAL with ARGS."
  (let ((emacsvox-aural-submission-module 'haskell))
    (emacsvox--deletion-around
     target original args nil (apply-partially #'emacsvox--present-deletion 'kill-sexp))))

(dolist (target '(haskell-delete-nested haskell-kill-nested))
  (push (list target :around (apply-partially #'emacsvox-haskell--delete-block target))
        emacsvox-haskell--advice))

(defun emacsvox-haskell--edit (target icon phase original &rest args)
  "Report the result of TARGET with ICON at PHASE after ORIGINAL takes ARGS."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((start (point))
           (source (current-buffer))
           (tick (buffer-chars-modified-tick))
           ;; Insert Where cycles indentation internally before the final line.
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (if (not (eq target 'haskell-indent-insert-where)) outer
              (lambda (message result)
                (or (member (car message) '("Sole indentation" "Indent cycle (%d)..."))
                    (and outer (funcall outer message result))))))
           ;; A block edit can leave point on a parent or after the region.
           (block (memq target '(haskell-move-nested-right haskell-move-nested-left
                                 haskell-indent-align-guards-and-rhs
                                 haskell-indent-put-region-in-literate)))
           first
           (record (lambda (beg _end _old)
                     (setq first (if first (min first beg) beg))))
           ;; Alignment can reinsert unchanged declarations.
           (before (and (or block (memq target '(haskell-indent-cycle haskell-align-imports
                                                  haskell-mode-format-imports)))
                        (buffer-hash))))
      (prog1 (unwind-protect
                 (progn
                   (when block (add-hook 'after-change-functions record nil t))
                   (apply original args))
               (when (and block (buffer-live-p source))
                 (with-current-buffer source
                   (remove-hook 'after-change-functions record t))))
        (cond
         ((and (/= tick (buffer-chars-modified-tick))
               (or (not before) (not (equal before (buffer-hash)))))
          (save-excursion
            (when first (goto-char first))
            (emacsvox-haskell--present-edit icon phase)))
         ((and (/= start (point)) (eq icon 'select-object))
          (emacsvox--present-code-line 'haskell icon phase)))))))

(dolist (group '((task-done after haskell-align-imports haskell-sort-imports
                           haskell-indent-align-guards-and-rhs
                           haskell-indent-put-region-in-literate
                           haskell-indent-insert-equal haskell-indent-insert-guard
                           haskell-indent-insert-otherwise haskell-indent-insert-where
                           haskell-mode-toggle-scc-at-point
                           haskell-mode-format-imports haskell-auto-insert-module-template)
                 (large-movement before haskell-cabal-indent-line haskell-delete-indentation)
                 (select-object after haskell-move-nested-right haskell-move-nested-left
                                haskell-indent-cycle
                                haskell-indentation-indent-backwards
                                haskell-indentation-indent-line haskell-indentation-indent-rigidly
                                haskell-indentation-newline-and-indent)))
  (pcase-let ((`(,icon ,phase . ,targets) group))
    (dolist (target targets)
      (push (list target :around (apply-partially #'emacsvox-haskell--edit target icon phase))
            emacsvox-haskell--advice))))

(defun emacsvox-haskell--install-advice ()
  "Install advice for Haskell mode features loaded so far."
  (dolist (entry emacsvox-haskell--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(haskell-mode haskell haskell-commands haskell-navigate-imports
                   haskell-cabal haskell-indentation haskell-interactive-mode
                   haskell-session haskell-align-imports haskell-sort-imports
                   haskell-move-nested haskell-process haskell-repl
                   haskell-collapse haskell-indent))
  (eval `(with-eval-after-load ',feature
           (emacsvox-haskell--install-advice))))

;;; haskell-mode-hook:

(add-hook
 'haskell-mode-hook
 #'(lambda ()
     (haskell-indentation-mode )))

(provide 'emacsvox-haskell)

;;; emacsvox-haskell.el ends here
