;;; emacsvox-terminal-line-editing.el --- Identify local terminal edits  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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

;; An explicit history command can select an empty line.  A missing
;; draft or protected input has no reportable result.  For Control-D,
;; wait for the editor to confirm a removal before reporting anything.

;;; Code:

(require 'subr-x)
(require 'emacsvox-terminal-session)

(defun emacsvox-terminal--report-line-edit (report result text)
  "Save RESULT for review and pass it with TEXT to REPORT immediately."
  (emacsvox-terminal--remember-line-result result)
  (funcall report result text))

(defun emacsvox-terminal--draft-deletion-observer (count report)
  "Return a function to REPORT a confirmed deletion of signed COUNT.
Only observe a local edit within this draft.  The editor can send EOF
or signal an error at the boundary.  Keep the removed text's properties
so the recipient can respect hidden or muted characters."
  ;; EOF and failed edits must not repeat a previous local deletion.
  (emacsvox-terminal--remember-line-result nil)
  (let ((draft (emacsvox-terminal--draft-at-point))
        (buffer (current-buffer))
        (generation emacsvox-terminal--generation))
    (when (and draft (integerp count) (/= count 0)
               (<= (car draft) (+ (point) count) (cdr draft))
               (emacsvox-terminal--live-foreground-p)
               (not (emacsvox-terminal--input-protected-p)))
      (lambda (text)
        (when (and (eq buffer (current-buffer))
                   (eql generation emacsvox-terminal--generation)
                   (not (emacsvox-terminal--input-protected-p)))
          (emacsvox-terminal--report-line-edit
           report (if (length= text 1) 'deleted-character 'deleted-text) text))))))

(defun emacsvox-terminal--recall-draft (report)
  "Pass the history result and editable text to REPORT immediately.
Exclude the prompt and any status rows below the line editor."
  (emacsvox-terminal--remember-line-result nil)
  (when-let* (((not (emacsvox-terminal--input-protected-p)))
              (draft (emacsvox-terminal--draft-bounds))
              (text (string-trim-right
                     (buffer-substring-no-properties (car draft) (cdr draft)))))
    (emacsvox-terminal--report-line-edit
     report (if (string-empty-p text) 'empty-history 'history) text)))

(provide 'emacsvox-terminal-line-editing)
;;; emacsvox-terminal-line-editing.el ends here
