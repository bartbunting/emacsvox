;;; emacsvox-eat-repl.el --- Interactive Python and psql  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, terminals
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

;; A launch suggests a prompt family.  A visible prompt at the cursor
;; confirms it.  Retain only the field and caller, leaving output,
;; editing and speech preferences to the ordinary reply machinery.

;;; Code:

(require 'emacsvox-eat-pager)
(require 'emacsvox-eat-prompt)
(require 'emacsvox-eat-shell)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-eat--repl-command (input)
  "Identify a simple interactive invocation in visible INPUT."
  (when input
    (let ((case-fold-search nil)
          (command (string-trim-right input)))
      (cond
       ((string-match-p
         (rx string-start (? (* (any alnum "/._" ?-)) "/") "python" (? "3" (? "." (+ digit)))
             (* (+ blank) "-" (+ (any "BIqSsEu"))) string-end)
         command)
        'python)
       ((string-match-p
         (rx string-start (? (* (any alnum "/._" ?-)) "/") "psql"
             (* (+ blank) (or (seq "-" (+ (any "AXqtxn")))
                              (seq "-" (any "Udhp") (* blank) (+ (any alnum "_./" ?-)))
                              (seq (any alnum "_") (* (any alnum "_." ?-)))))
             string-end)
         command)
        'psql)))))

(defun emacsvox-eat--repl-prefix (context line)
  "Return (PREFIX READY DATABASE) for the field on LINE in CONTEXT.
A nil READY denotes a request for another line."
  (pcase (plist-get context :language)
    ('python
     (cond ((string-prefix-p ">>> " line) '(">>> " "Python"))
           ((string-prefix-p "... " line) '("... " nil))))
    ('psql
     (when (string-match
            (rx string-start (group (+? (any alnum "_." ?-)))
                (group (any "='\"($*" ?-)) (? (any "*!?")) (any ">#") blank)
            line)
       (let ((database (match-string 1 line)))
         (when (or (not (plist-get context :database))
                   (equal database (plist-get context :database))
                   (equal database (plist-get context :target)))
           (list (match-string 0 line)
                 (and (equal "=" (match-string 2 line)) (concat "psql, " database))
                 database)))))))

(defun emacsvox-eat--repl-plan (screen context operation)
  "Wait for OPERATION in CONTEXT from the current SCREEN."
  (list :before context :origin screen :operation operation :track t
        :timeout (if (eq operation 'submit) 'reply 'completion) :follow-reply t))

(defun emacsvox-eat--repl-connection-target (field screen)
  "Identify a simple connection command after FIELD on SCREEN."
  (when-let* (((eq (plist-get field :language) 'psql))
              (prefix (plist-get field :prefix))
              (row (plist-get screen :cursor-row))
              (line (emacsvox-eat--shell-command-line screen row))
              ((string-prefix-p prefix line)))
    (let ((case-fold-search nil))
      (when (string-match
             (rx string-start (literal prefix) (* blank) "\\c" (? "onnect") (+ blank)
                 (group (+ (any alnum "_." ?-))) (or blank string-end))
             line)
        (match-string 1 line)))))

(defun emacsvox-eat--repl-context (language caller screen)
  "Describe a LANGUAGE invoked from CALLER in SCREEN without saving input."
  (let ((direct (not (plist-get screen :alternate-screen))))
    (list :kind 'repl :language language :caller caller :direct direct
          :area (emacsvox-eat--application-area screen direct))))

(defun emacsvox-eat--repl-open (screen input)
  "Suggest an interpreter launch or another line of INPUT from SCREEN."
  (let ((field (plist-get screen :reader-field)))
    (if (and (eq (plist-get field :kind) 'repl) (not (plist-get field :exit)))
        (let ((target (emacsvox-eat--repl-connection-target field screen)))
          (when target
            (setq field (plist-put (copy-sequence field) :target target)))
          (emacsvox-eat--repl-plan screen field 'submit))
      (when-let* ((language (emacsvox-eat--repl-command input))
                  (prompt (emacsvox-eat--alternate-prompt screen input))
                  ((emacsvox-eat--repl-visible-line screen (plist-get screen :cursor-row))))
        (emacsvox-eat--repl-plan screen (emacsvox-eat--repl-context language prompt screen) 'start)))))

(defun emacsvox-eat--repl-echo-language (origin screen area caller)
  "Check the whole command from ORIGIN after CALLER in AREA of SCREEN."
  (when-let* ((row (emacsvox-eat--alternate-command-row origin screen area))
              ((< row (plist-get screen :cursor-row)))
              (echo (emacsvox-eat--repl-visible-line screen row))
              ((string-prefix-p caller echo)))
    (emacsvox-eat--repl-command (substring echo (length caller)))))

(defun emacsvox-eat--repl-after-echo (origin screen)
  "Recognise a launch echoed on SCREEN after Return on ORIGIN."
  (when-let* (((eq (plist-get origin :alternate-screen) (plist-get screen :alternate-screen)))
              ((emacsvox-eat--repl-visible-line origin (plist-get origin :cursor-row)))
              (caller (emacsvox-eat--alternate-prompt origin (emacsvox-eat--alternate-shell-input origin)))
              (area (emacsvox-eat--application-area origin (not (plist-get origin :alternate-screen))))
              (language (emacsvox-eat--repl-echo-language origin screen area caller)))
    (emacsvox-eat--repl-plan origin (emacsvox-eat--repl-context language caller origin) 'start)))

(defun emacsvox-eat--repl-key (screen event action _direction count)
  "Check EVENT, ACTION and COUNT for an interrupt or end of input on SCREEN.
Treat Control-D as a possible exit only at an empty field."
  (when-let* (((eql count 1))
              (field (plist-get screen :reader-field))
              ((eq (plist-get field :kind) 'repl))
              (prefix (plist-get field :prefix))
              ((not (plist-get field :exit)))
              ((or (eq event ?\C-c)
                   (and (eq action 'delete-or-eof)
                        (equal prefix (emacsvox-eat--repl-visible-line screen (plist-get screen :cursor-row)))))))
    (emacsvox-eat--repl-plan screen field 'interrupt)))

(defun emacsvox-eat--repl-question (context old new row)
  "Keep the interpreter CONTEXT while a question on ROW still matches.
Compare the field in OLD and NEW.  Retain no answer or question text."
  (when-let* ((boundary
               (or (emacsvox-eat--question-at-cursor new)
                   (when-let* ((size (plist-get context :question))
                               ((eql row (plist-get old :cursor-row)))
                               (prior (nth row (plist-get old :rows)))
                               ((<= size (length prior)))
                               ((string-prefix-p (substring prior 0 size)
                                                 (nth row (plist-get new :rows)))))
                     size))))
    (list :reader-field
          (list :kind 'repl :language (plist-get context :language)
                :area (plist-get context :area) :direct (plist-get context :direct)
                :caller (plist-get context :caller) :database (plist-get context :database)
                :question boundary))))

(defun emacsvox-eat--repl-visible-line (screen row)
  "Return the input line at ROW of SCREEN only if all its cells are visible."
  (when-let* (((emacsvox-eat--visible-cursor-p screen))
              ((not (or (plist-get screen :cursor-past-margin) (plist-get screen :mux-control))))
              (line (emacsvox-eat--shell-command-line screen row))
              ((or (null (plist-get screen :styles))
                   (when-let* ((start (emacsvox-eat--snapshot-row-start screen row)))
                     (not (emacsvox-eat--snapshot-range-concealed-p screen start (+ start (length line))))))))
    line))

(defun emacsvox-eat--repl-field (context field &optional answered)
  "Keep FIELD in CONTEXT, including feedback when it ANSWERED a submission."
  (let ((language (plist-get context :language))
        (ready (cadr field)))
    (list :kind 'repl :language language :label (if (eq language 'python) "Python" "psql")
          :caller (plist-get context :caller) :area (plist-get context :area)
          :direct (plist-get context :direct) :database (nth 2 field) :prefix (car field)
          :answer (when answered
                    (if ready (list 'prompt 'ready ready)
                      '(selection continuation "Continuation"))))))

(defun emacsvox-eat--repl-recover (screen)
  "Reidentify a field in a newly exposed SCREEN from its visible launch.
Look back only as far as the nearest other shell.  Never use the
previous pane's state or announce its results on arrival."
  (when-let* ((row (plist-get screen :cursor-row))
              (line (emacsvox-eat--repl-visible-line screen row))
              (field (or (emacsvox-eat--repl-prefix '(:language python) line)
                         (emacsvox-eat--repl-prefix '(:language psql) line)))
              (language (if (nth 2 field) 'psql 'python))
              (prefix (car field))
              ((>= (plist-get screen :cursor-column) (string-width prefix)))
              (area (emacsvox-eat--application-area screen))
              ((emacsvox-eat--alternate-feedback-p 'automatic area))
              (top (plist-get area :top))
              ((< top row (plist-get area :bottom)))
              (context (list :language language :database (nth 2 field))))
    (cl-loop for prior in (reverse (emacsvox-eat--list-slice (plist-get screen :rows) top row))
             for index downfrom (1- row)
             unless (emacsvox-eat--repl-prefix context prior)
             when (string-match emacsvox-eat--shell-history-prefix prior)
             return (let ((prompt (match-string 0 prior)))
                      (when (and (emacsvox-eat--repl-visible-line screen index)
                                 (eq language (emacsvox-eat--repl-command (substring prior (length prompt)))))
                        (emacsvox-eat--repl-field
                         (emacsvox-eat--repl-context language prompt screen) field))))))

(defun emacsvox-eat--repl-advanced-p (action screen area row)
  "Check that the reply to ACTION reached ROW in the same AREA of SCREEN.
The launch must still be visible.  A longer reply in a confirmed
session can scroll beyond the launch.  A status clock alone cannot
explain a new prompt at the scrolling edge."
  (when action
    (let* ((origin (plist-get action :origin))
           (operation (plist-get action :operation))
           (top (plist-get area :top)))
      (cond
       ((eq operation 'return) t)
       ((eq operation 'start)
        (let ((context (plist-get action :before)))
          (eq (plist-get context :language)
              (emacsvox-eat--repl-echo-language origin screen area (plist-get context :caller)))))
       ((> row (plist-get origin :cursor-row)) t)
       ((= row (1- (plist-get area :bottom)))
        (not (equal (emacsvox-eat--reply-history origin top row)
                    (emacsvox-eat--reply-history screen top row))))))))

(defun emacsvox-eat--repl-observe (old new action _now _timeout)
  "Recognise the active field in NEW after OLD or a delivered ACTION."
  (when-let* ((context (or (plist-get action :before) (plist-get old :reader-field)))
              ((not (plist-get context :exit)))
              ((eq (not (plist-get new :alternate-screen)) (plist-get context :direct)))
              (area (emacsvox-eat--application-area new (plist-get context :direct)))
              ((emacsvox-eat--same-area-p (plist-get context :area) area))
              (row (plist-get new :cursor-row))
              ((<= (plist-get area :top) row (1- (plist-get area :bottom))))
              (line (emacsvox-eat--repl-visible-line new row))
              (column (plist-get new :cursor-column)))
    (let* ((operation (plist-get action :operation))
           (advanced (emacsvox-eat--repl-advanced-p action new area row))
           (caller (plist-get context :caller))
           (field (emacsvox-eat--repl-prefix context line))
           (prefix (car field))
           (ready (cadr field)))
      (cond
       ((and advanced (equal line caller) (= column (string-width caller)))
        (list :reader-field (list :kind 'repl :exit t :prefix caller
                                  :answer (list 'prompt 'ready caller))))
       ((and prefix (>= column (string-width prefix))
             (or (and advanced (or ready (not (eq operation 'start)))
                      (= column (string-width line))
                      (string-blank-p (substring line (length prefix))))
                 (and (not advanced) (equal prefix (plist-get context :prefix)))))
        (list :reader-field (emacsvox-eat--repl-field context field advanced)))
       ((or (eq operation 'submit) (plist-get context :question))
        (emacsvox-eat--repl-question context old new row))))))

(defun emacsvox-eat--repl-resolve (action screen now)
  "Return the response to ACTION in SCREEN at NOW, including a nested pager."
  (or (when-let* ((answer (plist-get (plist-get screen :reader-field) :answer)))
        (list :outcome 'results :with-reply t :results (list answer)))
      ;; Inside a multiplexer an ordinary question can end in a colon
      ;; on the last row.  A page must replace the submitted command.
      (when-let* (((eq (plist-get action :operation) 'submit))
                  (origin (plist-get action :origin))
                  (page (emacsvox-eat--pager-result action origin screen now))
                  (area (plist-get (plist-get page :activity) :area))
                  ((or (plist-get area :direct)
                       (not (emacsvox-eat--alternate-command-row origin screen area)))))
        page)))

(provide 'emacsvox-eat-repl)
;;; emacsvox-eat-repl.el ends here
