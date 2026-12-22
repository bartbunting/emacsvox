;;; emacsvox-terminal-repl.el --- Interactive Python and psql  -*- lexical-binding: t; -*-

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

(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-question)
(require 'emacsvox-terminal-reply)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--repl-command (input)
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

(defun emacsvox-terminal--repl-prefix (context line)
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

(defun emacsvox-terminal--repl-plan (screen context operation)
  "Wait for OPERATION in CONTEXT from the current SCREEN."
  (list :before context :origin screen :operation operation :track t
        :timeout (if (eq operation 'submit) 'reply 'completion) :follow-reply t))

(defun emacsvox-terminal--repl-connection-target (field screen)
  "Identify a simple connection command after FIELD on SCREEN."
  (when-let* (((eq (plist-get field :language) 'psql))
              (prefix (plist-get field :prefix))
              (row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--shell-command-line screen row))
              ((string-prefix-p prefix line)))
    (let ((case-fold-search nil))
      (when (string-match
             (rx string-start (literal prefix) (* blank) "\\c" (? "onnect") (+ blank)
                 (group (+ (any alnum "_." ?-))) (or blank string-end))
             line)
        (match-string 1 line)))))

(defun emacsvox-terminal--repl-context (language caller screen)
  "Describe a LANGUAGE invoked from CALLER in SCREEN without saving input."
  (let ((direct (not (plist-get screen :alternate-screen))))
    (list :kind 'repl :language language :caller caller :direct direct
          :area (emacsvox-terminal--application-area screen direct))))

(defun emacsvox-terminal--repl-input-field (screen)
  "Return a confirmed interpreter field accepting input on SCREEN."
  (when-let* ((field (plist-get screen :reader-field))
              ((eq (plist-get field :kind) 'repl))
              ((not (or (plist-get field :exit) (plist-get field :repaint-until)))))
    field))

(defun emacsvox-terminal--repl-open (screen input)
  "Suggest an interpreter launch or another line of INPUT from SCREEN."
  (if-let* ((field (emacsvox-terminal--repl-input-field screen)))
      (let ((target (emacsvox-terminal--repl-connection-target field screen)))
        (when target
          (setq field (plist-put (copy-sequence field) :target target)))
        (emacsvox-terminal--repl-plan screen field 'submit))
    (when-let* ((language (emacsvox-terminal--repl-command input))
                (prompt (emacsvox-terminal--alternate-prompt screen input))
                ((emacsvox-terminal--repl-visible-line screen (plist-get screen :cursor-row))))
      (emacsvox-terminal--repl-plan screen (emacsvox-terminal--repl-context language prompt screen) 'start))))

(defun emacsvox-terminal--repl-echo-language (origin screen area caller)
  "Check the whole command from ORIGIN after CALLER in AREA of SCREEN."
  (when-let* ((row (emacsvox-terminal--alternate-command-row origin screen area))
              ((< row (plist-get screen :cursor-row)))
              (echo (emacsvox-terminal--repl-visible-line screen row))
              ((string-prefix-p caller echo)))
    (emacsvox-terminal--repl-command (substring echo (length caller)))))

(defun emacsvox-terminal--repl-after-echo (origin screen)
  "Recognise a launch echoed on SCREEN after Return on ORIGIN."
  (when-let* (((eq (plist-get origin :alternate-screen) (plist-get screen :alternate-screen)))
              ((emacsvox-terminal--repl-visible-line origin (plist-get origin :cursor-row)))
              (caller (emacsvox-terminal--alternate-prompt origin (emacsvox-terminal--alternate-shell-input origin)))
              (area (emacsvox-terminal--application-area origin (not (plist-get origin :alternate-screen))))
              (language (emacsvox-terminal--repl-echo-language origin screen area caller)))
    (emacsvox-terminal--repl-plan origin (emacsvox-terminal--repl-context language caller origin) 'start)))

(defun emacsvox-terminal--repl-key (screen event action _direction count)
  "Check EVENT, ACTION and COUNT for an interrupt or end of input on SCREEN.
Treat Control-D as a possible exit only at an empty field."
  (when-let* (((eql count 1))
              (field (emacsvox-terminal--repl-input-field screen))
              (prefix (plist-get field :prefix))
              ((or (eq event ?\C-c)
                   (and (eq action 'delete-or-eof)
                        (equal prefix (emacsvox-terminal--repl-visible-line screen (plist-get screen :cursor-row)))))))
    (emacsvox-terminal--repl-plan screen field 'interrupt)))

(defun emacsvox-terminal--repl-question (context old new row)
  "Keep the interpreter CONTEXT while a question on ROW still matches.
Compare the field in OLD and NEW.  Retain no answer or question text."
  (when-let* ((boundary
               (or (emacsvox-terminal--question-at-cursor new)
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

(defun emacsvox-terminal--repl-visible-line (screen row &optional repaint)
  "Return the line at ROW of SCREEN only if all its cells are visible.
During REPAINT the cursor itself can temporarily be hidden."
  (when-let* (((or (emacsvox-terminal--visible-cursor-p screen)
                   (and repaint (eq (plist-get screen :cursor-type) :invisible))))
              ((not (or (plist-get screen :cursor-past-margin) (plist-get screen :mux-control))))
              (line (emacsvox-terminal--shell-command-line screen row))
              ((or (null (plist-get screen :styles))
                   (when-let* ((start (emacsvox-terminal--snapshot-row-start screen row)))
                     (not (emacsvox-terminal--snapshot-range-concealed-p screen start (+ start (length line))))))))
    line))

(defun emacsvox-terminal--repl-field (context field &optional answered)
  "Keep FIELD in CONTEXT, including feedback when it ANSWERED a submission."
  (let ((language (plist-get context :language))
        (ready (cadr field)))
    (list :kind 'repl :language language :label (if (eq language 'python) "Python" "psql")
          :caller (plist-get context :caller) :area (plist-get context :area)
          :direct (plist-get context :direct) :database (nth 2 field) :prefix (car field)
          :answer (when answered
                    (if ready (list 'prompt 'ready ready)
                      '(selection continuation "Continuation"))))))

(defun emacsvox-terminal--repl-recover (screen)
  "Reidentify a field in a newly exposed SCREEN from its visible launch.
Look back only as far as the nearest other shell.  Never use the
previous pane's state or announce its results on arrival."
  (when-let* ((row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--repl-visible-line screen row))
              (field (or (emacsvox-terminal--repl-prefix '(:language python) line)
                         (emacsvox-terminal--repl-prefix '(:language psql) line)))
              (language (if (nth 2 field) 'psql 'python))
              (prefix (car field))
              ((>= (plist-get screen :cursor-column) (string-width prefix)))
              (area (emacsvox-terminal--application-area screen))
              ((emacsvox-terminal--alternate-feedback-p 'automatic area))
              (top (plist-get area :top))
              ((< top row (plist-get area :bottom)))
              (context (list :language language :database (nth 2 field))))
    (cl-loop for prior in (reverse (emacsvox-terminal--list-slice (plist-get screen :rows) top row))
             for index downfrom (1- row)
             unless (emacsvox-terminal--repl-prefix context prior)
             when (string-match emacsvox-terminal--shell-history-prefix prior)
             return (let ((prompt (match-string 0 prior)))
                      (when (and (emacsvox-terminal--repl-visible-line screen index)
                                 (eq language (emacsvox-terminal--repl-command (substring prior (length prompt)))))
                        (emacsvox-terminal--repl-field
                         (emacsvox-terminal--repl-context language prompt screen) field))))))

(defun emacsvox-terminal--repl-advanced-p (action screen area row)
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
              (emacsvox-terminal--repl-echo-language origin screen area (plist-get context :caller)))))
       ((> row (plist-get origin :cursor-row)) t)
       ((= row (1- (plist-get area :bottom)))
        (not (equal (emacsvox-terminal--reply-history origin top row)
                    (emacsvox-terminal--reply-history screen top row))))))))

(defun emacsvox-terminal--repl-observe (old new action now timeout)
  "Recognise the active field in NEW after OLD or a delivered ACTION.
Allow TIMEOUT from NOW for the cursor to return to the same field.
Another partial paint cannot extend the deadline or repeat an answer."
  (when-let* ((context (or (plist-get action :before) (plist-get old :reader-field)))
              ((not (plist-get context :exit)))
              ((eq (not (plist-get new :alternate-screen)) (plist-get context :direct)))
              (area (emacsvox-terminal--application-area new (plist-get context :direct)))
              ((emacsvox-terminal--same-area-p (plist-get context :area) area))
              (row (plist-get new :cursor-row))
              ((<= (plist-get area :top) row (1- (plist-get area :bottom))))
              ;; A delivered quit can return from a pager on another grid.
              ;; Only an unfinished field repaint must stay on its own grid.
              ((or (not (plist-get context :repaint-until))
                   (and (eql row (plist-get old :cursor-row))
                        (emacsvox-terminal--redraw-deadline
                         old new now timeout (plist-get context :repaint-until)))))
              (line (emacsvox-terminal--repl-visible-line new row (not action)))
              (column (plist-get new :cursor-column)))
    (let* ((operation (plist-get action :operation))
           (advanced (emacsvox-terminal--repl-advanced-p action new area row))
           (caller (plist-get context :caller))
           (field (emacsvox-terminal--repl-prefix context line))
           (prefix (car field))
           (same (and prefix (not advanced) (equal prefix (plist-get context :prefix))))
           (visible (emacsvox-terminal--visible-cursor-p new))
           (ready (cadr field)))
      (cond
       ((and (not action) same
             (eql row (plist-get old :cursor-row))
             (or (not visible) (< column (string-width prefix))))
        (when-let* ((deadline (or (plist-get context :repaint-until)
                                  (emacsvox-terminal--redraw-deadline old new now timeout))))
          (list :reader-field
                (plist-put (emacsvox-terminal--repl-field context field) :repaint-until deadline))))
       ((not visible) nil)
       ((and advanced (equal line caller) (= column (string-width caller)))
        (list :reader-field (list :kind 'repl :exit t :prefix caller
                                  :answer (list 'prompt 'ready caller))))
       ((and prefix (>= column (string-width prefix))
             (or (and advanced (or ready (not (eq operation 'start)))
                      (= column (string-width line))
                      (string-blank-p (substring line (length prefix))))
                 same))
        (list :reader-field (emacsvox-terminal--repl-field context field advanced)))
       ((or (eq operation 'submit) (plist-get context :question))
        (emacsvox-terminal--repl-question context old new row))))))

(defun emacsvox-terminal--repl-resolve (_action screen _now)
  "Return a confirmed answer to the current submission in SCREEN."
  (when-let* ((answer (plist-get (plist-get screen :reader-field) :answer)))
    (list :outcome 'results :with-reply t :results (list answer))))

(provide 'emacsvox-terminal-repl)
;;; emacsvox-terminal-repl.el ends here
