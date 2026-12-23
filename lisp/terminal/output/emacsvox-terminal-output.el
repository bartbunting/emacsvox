;;; emacsvox-terminal-output.el --- Terminal output limits and speech text  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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
;; Apply the same progress filter, group limits and omission notices to
;; rendered output and replies inferred from visible rows.

;;; Code:

(require 'emacsvox-terminal-snapshot)
(defvar emacsvox-terminal-running-output)

(defconst emacsvox-terminal--maximum-output-lines 8
  "Maximum terminal output rows spoken in one automatic presentation.")

(defconst emacsvox-terminal--maximum-output-characters 1000
  "Maximum terminal content characters before a bounded truncation notice.")

(defconst emacsvox-terminal--maximum-review-lines 40
  "Maximum retained terminal rows spoken by one explicit review command.")

(defconst emacsvox-terminal--maximum-review-characters 4000
  "Maximum retained terminal characters spoken by one review command.")

(defun emacsvox-terminal--burst-limit (limit)
  "Return the collection LIMIT for one burst of ordinary output.
In ordered mode, allow up to 32 times the normal volume.  A fast
producer must never create an unbounded queue in the process filter."
  (if (eq emacsvox-terminal-running-output 'all) (* 32 limit) limit))

(defun emacsvox-terminal--question-ending-p (text)
  "Whether TEXT ends with a question or field followed by an answer space."
  (let ((case-fold-search t))
    (string-match-p (rx (or (any "?:") "[y/n]" "(y/n)" "[yes/no]" "(yes/no)")
                        (+ blank) string-end)
                    text)))

(defun emacsvox-terminal--percentage-status-p (text)
  "Whether TEXT is a numeric status row without a graphical meter."
  (when-let* ((reading (emacsvox-terminal--read-percentage text)))
    (not (plist-get reading :bar))))

(defconst emacsvox-terminal--progress-fill
  (rx (>= 3 (any "#=.█▓▒░▏▎▍▌▋▊▉-")) (* (any "#=.> █▓▒░▏▎▍▌▋▊▉-")) (or "]" "|"))
  "Graphical fill and closing edge of a terminal progress bar.")

(defun emacsvox-terminal--progress-bar-p (line)
  "Whether LINE contains a percentage and a graphical progress bar.
Keep plain percentages, completion messages and questions audible."
  (and line
       (string-match-p (rx digit "%") line)
       (string-match-p (concat (rx (or "[" "|") (* blank)) emacsvox-terminal--progress-fill) line)
       (not (emacsvox-terminal--question-ending-p line))))

(defconst emacsvox-terminal--progress-line
  (let ((bar (concat (rx (any "[|") (* blank)) emacsvox-terminal--progress-fill)))
    (rx-to-string
     `(seq string-start (* blank)
           (? (group (or "progress" (seq (** 1 24 alpha) "ing"))) (? ":") (+ blank))
           (? (group (regexp ,bar)) (* blank))
           (? (group "[") (* blank))
           (group (** 1 3 digit) (? "." (** 1 6 digit))) "%"
           (? (* blank) (group "]"))
           (* blank) (? (group (regexp ,bar)) (* blank)) string-end)))
  "A whole progress row.  Other words or a question remain ordinary output.")

(defun emacsvox-terminal--read-percentage (line)
  "Return the stage and percentage from LINE, omitting graphical fill."
  (when (and line (< (length line) 1024) (string-search "%" line))
    (save-match-data
      (let ((case-fold-search t))
        (when (string-match emacsvox-terminal--progress-line line)
          (let ((stage (match-string 1 line))
                (bar (or (match-string 2 line) (match-string 6 line)))
                (percent (string-to-number (match-string 4 line))))
            (when (and (<= percent 100)
                       (eq (null (match-beginning 3)) (null (match-beginning 5)))
                       (not (and (match-beginning 2) (match-beginning 6)))
                       (or (not bar)
                           (= (aref bar (1- (length bar))) (if (= (aref bar 0) ?\[) ?\] ?|))))
              (list :state 'working :progress percent
                    :stage (unless (or (null stage) (equal (downcase stage) "progress"))
                             stage)
                    :bar (and bar t)))))))))

(defun emacsvox-terminal--prompt-status-text (status)
  "Return a content-free description of prompt STATUS."
  (pcase status
    ('running "Shell command running")
    ('success "Shell command succeeded")
    ('failure "Shell command failed")))

(defun emacsvox-terminal--with-output-notices (text truncated omitted)
  "Add notices to TEXT for TRUNCATED content and OMITTED lines."
  (when truncated (setq text (concat text " … output truncated")))
  (if (> omitted 0)
      (concat text (format "\n%d additional %s not spoken"
                           omitted (if (= omitted 1) "line" "lines")))
    text))

(defvar emacsvox-aural-module)
(defvar emacsvox-aural-module-fragment-registry)
(defvar emacsvox-aural-source-transform-function)
(declare-function emacsvox-aural--register-module-alias "emacsvox-aural-schemes"
                  (former current))
(declare-function emacsvox-aural-register-module-fragment "emacsvox-aural-schemes"
                  (module data &rest options))

;; Data-only readers need row limits without starting a speech session.
(with-eval-after-load 'emacsvox-aural-schemes
  ;; Preserve saved rules and fragment identifiers from the original reader.
  (emacsvox-aural--register-module-alias 'eat 'terminal)
  (unless (gethash 'eat-separator-content emacsvox-aural-module-fragment-registry)
    (emacsvox-aural-register-module-fragment
     'terminal
     '(:schema-version 1
       :id eat-separator-content
       :summary "Keep terminal separator placeholders silent"
       :rules
       ((:id eat-separator-silent-content
         :match (:module terminal :line-condition separator)
         :render (:content (:speak nil)))))
     :source "emacsvox-terminal-output")))

(defun emacsvox-terminal--separator-row-p (row)
  "Return non-nil for a horizontal Unicode rule or box edge in ROW.
Require at least three horizontal strokes.  Table junctions and vertical
borders retain their meaning and do not qualify."
  (string-match-p
   "\\`[ \t]*[┌┐└┘╭╮╰╯╔╗╚╝]?[─━═]\\{3,\\}[┌┐└┘╭╮╰╯╔╗╚╝]?[ \t]*\\'"
   row))

(defun emacsvox-terminal--speech-row (row)
  "Prepare ROW for speech without changing its source text.
Horizontal rules carry one separator cue.  Omit runs of three or more
horizontal box strokes bounded by whitespace in other rows, retaining
progress figures, table junctions and individual characters."
  (if (emacsvox-terminal--separator-row-p row)
      ;; A nonblank object keeps its cue when TTS skips leading whitespace.
      ;; The module rule suppresses content independently of Voice Lock.
      (propertize "separator"
                  'emacsvox-aural-facts '(:line-condition separator)
                  'emacsvox-aural-object (make-symbol "terminal-separator"))
    (let ((start 0) pieces)
      (while (string-match
              "\\(?:\\`\\|[ \t]\\)\\([─━═]\\{3,\\}\\)\\(?:[ \t]\\|\\'\\)"
              row start)
        (push (substring row start (match-beginning 1)) pieces)
        (setq start (match-end 1)))
      (if pieces
          (apply #'concat (nreverse (cons (substring row start) pieces)))
        row))))

(defun emacsvox-terminal--speech-text (text)
  "Prepare terminal TEXT for speech, preserving its row boundaries."
  (mapconcat #'emacsvox-terminal--speech-row (split-string text "\n" nil) "\n"))

(defun emacsvox-terminal--use-terminal-speech ()
  "Read this terminal or frozen review with the shared speech rules."
  (setq-local emacsvox-aural-module 'terminal
              emacsvox-aural-source-transform-function #'emacsvox-terminal--speech-text))

(defun emacsvox-terminal--line-condition (original line)
  "Recognize terminal separators in LINE before calling ORIGINAL.
Explicit character inspection continues to name the original characters."
  (if (and (eq emacsvox-aural-source-transform-function
               #'emacsvox-terminal--speech-text)
           (emacsvox-terminal--separator-row-p line))
      'separator
    (funcall original line)))

(defun emacsvox-terminal--command-output (rows &optional running width)
  "Prepare ordinary output ROWS, sampling only while RUNNING.
When WIDTH is known, exclude right padding on full-width display
rows from the speech budget.  Keep the original rows for review."
  (let* ((lines (seq-remove #'emacsvox-terminal--progress-bar-p rows))
         (latest (and running (eq emacsvox-terminal-running-output 'latest)))
         (emacsvox-terminal--maximum-output-lines
          (emacsvox-terminal--burst-limit emacsvox-terminal--maximum-output-lines))
         (emacsvox-terminal--maximum-output-characters
          (emacsvox-terminal--burst-limit emacsvox-terminal--maximum-output-characters)))
    (when latest (setq lines (last (seq-remove #'string-blank-p lines))))
    (when width
      (setq lines
            (mapcar (lambda (row)
                      (if (and (string-suffix-p " " row) (= (string-width row) width))
                          (string-trim-right row " +")
                        row))
                    lines)))
    (emacsvox-terminal--bounded-output lines)))

(defun emacsvox-terminal--bounded-output (rows)
  "Return a bounded spoken representation of terminal output ROWS."
  (let* ((total-lines (length rows))
         (shown-count (min total-lines emacsvox-terminal--maximum-output-lines))
         (shown-rows
          (mapcar
           (lambda (row)
             (emacsvox-terminal--speech-row
              (emacsvox-terminal--sanitize-output-row row)))
           (emacsvox-terminal--list-slice rows 0 shown-count)))
         (text (string-join shown-rows "\n"))
         (characters-truncated
          (> (length text) emacsvox-terminal--maximum-output-characters)))
    (when characters-truncated
      (setq text (substring text 0 emacsvox-terminal--maximum-output-characters)))
    (setq text (emacsvox-terminal--with-output-notices
                text characters-truncated (- total-lines shown-count)))
    (unless (string-empty-p (string-trim text)) text)))

(defun emacsvox-terminal--bounded-review-output (rows)
  "Return a bounded explicit-review representation of retained ROWS."
  (let* ((total-lines (length rows))
         (shown-count (min total-lines emacsvox-terminal--maximum-review-lines))
         (shown-rows
          (mapcar
           (lambda (row)
             (emacsvox-terminal--speech-row
              (emacsvox-terminal--sanitize-output-row row)))
           (emacsvox-terminal--list-slice rows 0 shown-count)))
         (text (string-join shown-rows "\n"))
         (characters-truncated
          (> (length text) emacsvox-terminal--maximum-review-characters)))
    (when characters-truncated
      (setq text
            (concat
             (substring text 0 emacsvox-terminal--maximum-review-characters)
             " … review truncated")))
    (when (> total-lines shown-count)
      (setq text
            (concat
             text "\n"
             (format "%d additional retained rows not spoken"
                     (- total-lines shown-count)))))
    (unless (string-empty-p (string-trim text)) text)))

(defun emacsvox-terminal--render-description (description render)
  "Format DESCRIPTION, using RENDER to bound just its rows.
Keep any heading and trailing question outside the row budget."
  (if (stringp description) description
    (or (plist-get description :text)
        (when-let* ((text (funcall render (plist-get description :rows))))
          (concat (plist-get description :prefix) text (plist-get description :suffix))))))

(defun emacsvox-terminal--ordered-groups (text)
  "Split TEXT into short transactions, keeping whole lines where possible."
  (let ((start 0) (end 0) (count 0) groups)
    (while (< start (length text))
      (let* ((limit (min (length text) (+ start emacsvox-terminal--maximum-output-characters)))
             (next (or (string-match "\n" text end) (length text))))
        (cond
         ((and (> next limit) (> end start))
          (push (substring text start (1- end)) groups)
          (setq start end count 0))
         ((> next limit)
          (push (substring text start limit) groups)
          (setq start limit end limit count 0))
         ((or (= next (length text)) (>= (1+ count) emacsvox-terminal--maximum-output-lines))
          (push (substring text start next) groups)
          (setq start (1+ next) end start count 0))
         (t (setq end (1+ next) count (1+ count))))))
    (nreverse groups)))

(provide 'emacsvox-terminal-output)
;;; emacsvox-terminal-output.el ends here
