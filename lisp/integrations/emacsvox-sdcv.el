;;; emacsvox-sdcv.el --- Speech-enable SDCV  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2019, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop sdcv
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
;; SDCV ==  Stardict  Dictionary Interface
;; This module sets up Emacsvox for use with sdcv.
;; You need to have  command-line sdcv installed.
;; You can install additional stardict dictionaries, see
;;  https://wiki.archlinux.org/index.php/sdcv
;; This module sets up Emacs module sdcv to use all the installed
;; dictionaries found on the system.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'let-alist)
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-aural-submission)

;;;  Interactive Commands:

(defvar emacsvox-sdcv--advice nil
  "Current SDCV targets and their native advice functions.")
(setq emacsvox-sdcv--advice
      '((sdcv-region-or-word :filter-return emacsvox-sdcv--query)
        (sdcv-filter :filter-return emacsvox-sdcv--result)
        (sdcv-search-simple :around emacsvox-sdcv--popup)
        (sdcv-search-with-dictionary-args :filter-return emacsvox-sdcv--arguments)
        (sdcv-search-detail :around emacsvox-sdcv--search)
        (sdcv-previous-dictionary :around emacsvox-sdcv--dictionary-around)
        (sdcv-next-dictionary :around emacsvox-sdcv--dictionary-around)
        (sdcv-next-line :around emacsvox-sdcv--line-around)
        (sdcv-prev-line :around emacsvox-sdcv--line-around)))

(defvar sdcv-buffer-name)
(defvar sdcv-current-translate-object)
(defvar sdcv-word-pronounce)
(defvar sdcv-dictionary-simple-list)
(defvar sdcv-mode-map)
(defvar emacsvox-sdcv--popup-command nil)
(declare-function sdcv-region-or-word "sdcv" ())

(defun emacsvox-sdcv--pronounce-p (word)
  "Allow SDCV's automatic pronunciation of WORD unless it is protected."
  (and sdcv-word-pronounce (stringp word)
       (not (text-property-not-all
             0 (length word) 'emacsvox-aural--masked-password nil
             (emacsvox-aural--mask-passwords word)))))

(defun emacsvox-sdcv--popup (original &optional word)
  "Call ORIGINAL with WORD and protect the popup's shell arguments."
  (let* ((query (or word (sdcv-region-or-word)))
         (sdcv-word-pronounce (emacsvox-sdcv--pronounce-p query))
         (emacsvox-sdcv--popup-command t))
    (funcall original query)))

(defun emacsvox-sdcv--arguments (arguments)
  "Quote ARGUMENTS only where SDCV joins them into a shell command."
  (if emacsvox-sdcv--popup-command
      (mapcar #'shell-quote-argument arguments)
    arguments))

(defun emacsvox-sdcv--query (word)
  "Keep explicit masks and voices on the selected WORD for this lookup."
  (save-match-data
    (let ((bounds (if mark-active (cons (region-beginning) (region-end))
                    (bounds-of-thing-at-point 'word))))
      (if (and bounds (equal word (buffer-substring-no-properties (car bounds) (cdr bounds))))
          (let ((copy (emacsvox--plain-yank-choice
                       (buffer-substring (car bounds) (cdr bounds)))))
            (emacsvox--protect-default-copies word (list (car bounds)) copy)
            copy)
        word))))

(defun emacsvox-sdcv--result (text)
  "Carry the lookup's speech properties to whole copies in result TEXT."
  (let ((word sdcv-current-translate-object))
    (when (and (stringp word) (object-intervals word) (not (string-empty-p word)))
      (save-match-data
        (let ((value (emacsvox--plain-yank-choice word))
              (case-fold-search t)
              (pattern (concat (when (string-match-p "\\`\\w" word) "\\<")
                               (regexp-quote (substring-no-properties word))
                               (when (string-match-p "\\w\\'" word) "\\>")))
              (start 0))
          (setq text (copy-sequence text))
          (while (string-match pattern text start)
            (pcase-dolist (`(,from ,to ,props) (object-intervals value))
              (add-text-properties (+ (match-beginning 0) from)
                                   (+ (match-beginning 0) to) props text))
            (setq start (match-end 0)))))))
  text)

(defvar-local emacsvox-sdcv--pending nil
  "Process whose output belongs in this results buffer.")

(declare-function sdcv-pronounce-word "sdcv" (&optional word))

(defun emacsvox-sdcv--report (process)
  "Report PROCESS's actual result in its destination buffer."
  (let* ((status (and (eq (process-status process) 'exit)
                      (process-exit-status process)))
         (heading
          (and (eq status 0)
               (save-excursion
                 (goto-char (point-min))
                 (when (re-search-forward "^-->\\(.+\\)\n-->\\(.+\\)$" nil t)
                   (let ((word-start (match-beginning 2)) (word-end (match-end 2)))
                     (concat (emacsvox-aural-source-substring
                              (match-beginning 1) (match-end 1))
                             " " (emacsvox-aural-source-substring word-start word-end))))))))
    (emacsvox-aural-submit
     (cond (heading)
           ;; SDCV exits with 2 for an unsuccessful search.
           ((memq status '(0 2)) "No definitions found")
           (t "Dictionary lookup failed"))
     :module 'sdcv :occasion 'state-change
     :facts (if heading '(:events (operation-completed)) '(:events (operation-failed)))
     :compatibility-actions
     (when heading (list (emacsvox-aural-compatibility-icon 'task-done))))))

(defun emacsvox-sdcv--finish (finish process event buffer query announce)
  "Run FINISH for PROCESS and EVENT if BUFFER still expects QUERY.
ANNOUNCE a direct search only after SDCV has formatted its output."
  (when (and (buffer-live-p buffer)
             (eq (buffer-local-value 'emacsvox-sdcv--pending buffer) process)
             (memq (process-status process) '(exit signal)))
    (with-current-buffer buffer (setq emacsvox-sdcv--pending nil))
    (let ((sdcv-current-translate-object query)
          (sdcv-buffer-name (buffer-name buffer)))
      (if (not announce)
          (funcall finish process event)
        ;; The initial dictionary jump and its status messages would
        ;; otherwise compete with the result, even on an empty page.
        (let ((init (symbol-function 'sdcv-mode-reinit)))
          (cl-letf (((symbol-function 'sdcv-mode-reinit)
                     (lambda ()
                       (let ((emacsvox-speak-messages nil))
                         (cl-letf (((symbol-function 'emacsvox-speak-line) #'ignore)
                                   ((symbol-function 'emacsvox-speak-visual-line) #'ignore))
                           (funcall init))))))
            (funcall finish process event)))
        (with-current-buffer buffer (emacsvox-sdcv--report process))))))

(defun emacsvox-sdcv--search (original &optional word)
  "Keep ORIGINAL's full lookup tied to WORD and its own buffer."
  (let* ((announce (or (ems-interactive-p 'sdcv-search-pointer)
                       (ems-interactive-p 'sdcv-search-input)))
         (buffer (get-buffer-create sdcv-buffer-name))
         (old (buffer-local-value 'emacsvox-sdcv--pending buffer))
         (pronounce (emacsvox-sdcv--pronounce-p word))
         (emacsvox-sdcv--popup-command nil))
    (when (and old (eq (process-buffer old) buffer))
      ;; Let the old process finish without writing into the new result.
      (set-process-filter old #'ignore)
      (set-process-sentinel old #'ignore)
      (set-process-buffer old nil))
    (let* ((before (get-buffer-process buffer))
           ;; Install the sentinel before the pause for pronunciation.
           ;; Emacs can receive the entire result during that pause.
           (result (let ((sdcv-word-pronounce nil)) (funcall original word)))
           (query (or word sdcv-current-translate-object))
           (process (get-buffer-process buffer)))
      (when-let* ((process) ((not (eq process before)))
                  (finish (process-sentinel process)))
        (with-current-buffer buffer (setq emacsvox-sdcv--pending process))
        (set-process-sentinel
         process (lambda (proc event)
                   (emacsvox-sdcv--finish finish proc event buffer query announce))))
      (if pronounce
          (progn
            (sleep-for 1)
            (when (and process (eq buffer (process-buffer process)))
              (sdcv-pronounce-word word)))
        result))))

(defun emacsvox-sdcv--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function) emacsvox-sdcv--advice))))

(defun emacsvox-sdcv--task-feedback ()
  "Announce completion of an SDCV search."
  (emacsvox-icon 'task-done))

(emacsvox-sdcv--register-after-group
 '(sdcv-search-input+ sdcv-search-pointer+)
 #'emacsvox-sdcv--task-feedback)

(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-sdcv--dictionary-around (original &rest args)
  "Read a new dictionary reached by ORIGINAL with ARGS."
  (if (not (or (ems-interactive-p 'sdcv-next-dictionary)
               (ems-interactive-p 'sdcv-previous-dictionary)))
      (apply original args)
    (let ((start (point)))
      ;; The forward search uses interactive line movement internally.
      (prog1 (cl-letf (((symbol-function 'emacsvox-speak-line) #'ignore)
                       ((symbol-function 'emacsvox-speak-visual-line) #'ignore))
               (apply original args))
        (unless (= start (point))
          (let ((emacsvox-aural-submission-module 'sdcv)
                (emacsvox-aural-submission-facts '(:role heading :events (focus-entered))))
            (emacsvox-speak--present-physical-line
             nil (list (emacsvox-aural-compatibility-icon 'large-movement))
             (list 'sdcv-dictionary (pos-bol)))))))))

(defun emacsvox-sdcv--line-around (original &rest args)
  "Keep ordinary line reading and cue an actual step by ORIGINAL with ARGS."
  (if (not (or (ems-interactive-p 'sdcv-next-line)
               (ems-interactive-p 'sdcv-prev-line)))
      (apply original args)
    ;; A failed step can still put point at the end of the same row.
    (let* ((row (lambda ()
                  (if (or line-move-visual visual-line-mode)
                      (save-excursion (beginning-of-visual-line) (point))
                    (pos-bol))))
           (start (funcall row))
           (emacsvox-aural-submission-module 'sdcv))
      (prog1 (apply original args)
        (unless (= start (funcall row))
          (emacsvox-aural-present-legacy-icon
           'select-object (emacsvox-aural-capture-context 'sdcv 'navigation)))))))

(defun emacsvox-sdcv--install-advice ()
  "Install native advice after SDCV loads."
  (dolist (entry emacsvox-sdcv--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'sdcv
  (emacsvox-sdcv--install-advice))

(defun emacsvox-sdcv-update-dictionary-list ()
  "Update sdcv dictionary lists if necessary by examining
/usr/share/sdcv/dict"
  
  (let ((installed
         (json-parse-string
          (shell-command-to-string "sdcv -jnl ")
          :object-type 'alist)))
    (setq sdcv-dictionary-simple-list
          (cl-loop
           for d across installed collect 
           (let-alist d  .name)))))

(defun emacsvox-sdcv-setup ()
  "Setup Emacsvox for SDCV."
  
  (emacsvox-sdcv-update-dictionary-list)
  (cl-loop
   for binding in
   '(
     ("n" sdcv-next-dictionary)
     ("p" sdcv-previous-dictionary))
   do
   (emacsvox-keymap-update sdcv-mode-map binding)))

(declare-function emacsvox-speak--destination "emacsvox-speak-status")

(defun emacsvox--advice-sdcv-quit-around (original &rest arguments)
  "Read the destination when ORIGINAL with ARGUMENTS leaves SDCV."
  (if (not (ems-interactive-p 'sdcv-quit))
      (apply original arguments)
    (let ((source (window-buffer)))
      (prog1 (apply original arguments)
        (unless (eq source (window-buffer))
          (let ((emacsvox-aural-submission-module 'sdcv))
            (emacsvox-speak--destination 'close-object 'all)))))))

(advice-add 'sdcv-quit :around #'emacsvox--advice-sdcv-quit-around)

(when (bound-and-true-p sdcv-mode-map)
  (emacsvox-sdcv-setup))

(provide 'emacsvox-sdcv)

;;; emacsvox-sdcv.el ends here
