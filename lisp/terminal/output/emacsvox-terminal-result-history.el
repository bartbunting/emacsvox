;;; emacsvox-terminal-result-history.el --- Bounded command history by shell  -*- lexical-binding: t; -*-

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

;; Keep only the rows, gaps and prompt joins supplied for confirmed commands.
;; The caller owns each shell identity.  A change of pane address does not
;; transfer a command to a different shell.

;;; Code:

(require 'emacsvox-terminal-snapshot)
(require 'ring)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--result-limit 20
  "Number of recent results held across all panes of one terminal.")

(defconst emacsvox-terminal--result-line-limit 1000
  "Maximum lines retained per command, including gaps.")

(defconst emacsvox-terminal--result-character-limit 64000
  "Maximum characters retained per command, including line breaks.")

(cl-defstruct (emacsvox-terminal--result (:constructor emacsvox-terminal--make-result) (:copier nil))
  "One shell result.  A nil row marks a gap in the observed output.
SCOPE-ID is main or an identity shared by replies to the same shell.
ADDRESS records where the command ran even if that shell moves later.
When a prompt shares the final line, JOINED pairs the character
count on the last display row with the prompt itself."
  scope-id address (lines (make-ring emacsvox-terminal--result-line-limit))
  (size 0) truncated joined)

(defvar-local emacsvox-terminal--result-history nil
  "Recent results in this terminal, newest first.")

(defun emacsvox-terminal--history-reset (&optional keep-main)
  "Discard the terminal's history.  KEEP-MAIN preserves the outer shell."
  (setq emacsvox-terminal--result-history
        (when keep-main
          (seq-filter (lambda (result) (eq 'main (emacsvox-terminal--result-scope-id result)))
                      emacsvox-terminal--result-history))))

(defun emacsvox-terminal--history-locations ()
  "Return pairs of previous pane addresses and shell identities, oldest first."
  (let (locations)
    (dolist (result emacsvox-terminal--result-history locations)
      (when-let* ((place (emacsvox-terminal--result-address result)))
        (push (cons place (emacsvox-terminal--result-scope-id result)) locations)))))

(defun emacsvox-terminal--history-start (scope address)
  "Retain a confirmed command for SCOPE at ADDRESS and return its record.
Even a command with no output counts towards the limit."
  (let ((result (emacsvox-terminal--make-result :scope-id scope :address address)))
    (push result emacsvox-terminal--result-history)
    (when (> (length emacsvox-terminal--result-history) emacsvox-terminal--result-limit)
      (setcdr (nthcdr (1- emacsvox-terminal--result-limit) emacsvox-terminal--result-history) nil))
    result))

(defun emacsvox-terminal--history-views (scope active &optional latest)
  "Return SCOPE's results, newest first, or just the LATEST.
Rows are in display order.  Only the ACTIVE record is still running.
Omit internal identities, pane positions and prompt tracking data."
  (cl-loop for result in emacsvox-terminal--result-history
           when (eq scope (emacsvox-terminal--result-scope-id result))
           collect (list :rows (nreverse (ring-elements (emacsvox-terminal--result-lines result)))
                         :truncated (emacsvox-terminal--result-truncated result)
                         :running (eq result active))
           into views
           until (and latest views)
           finally return views))

(defun emacsvox-terminal--history-has-joins-p ()
  "Check whether any result might share its last row with a prompt.
Avoid identifying the shell on every edit in the usual case."
  (cl-some #'emacsvox-terminal--result-joined emacsvox-terminal--result-history))

(defun emacsvox-terminal--history-join (result end prompt)
  "Remember PROMPT ending at character END of RESULT's last display row."
  (setf (emacsvox-terminal--result-joined result) (cons end prompt)))

(defun emacsvox-terminal--history-joined-tail (scope)
  "Pair the join information with the last observed row of SCOPE.
Only the most recent command can identify a prompt.  A gap ends the match."
  (when-let* ((last (cl-find scope emacsvox-terminal--result-history
                             :key #'emacsvox-terminal--result-scope-id))
              (joined (emacsvox-terminal--result-joined last))
              (lines (emacsvox-terminal--result-lines last))
              ((not (ring-empty-p lines)))
              (tail (ring-ref lines 0)))
    (cons joined tail)))

(defun emacsvox-terminal--history-truncate (result)
  "Mark RESULT as missing earlier text, even if it never reached the ring."
  (setf (emacsvox-terminal--result-truncated result) t))

(defun emacsvox-terminal--history-append (result line)
  "Add a redacted LINE or a gap to RESULT, keeping its recent end."
  (let ((rows (emacsvox-terminal--result-lines result))
        (limit emacsvox-terminal--result-character-limit))
    (when (or line (ring-empty-p rows) (ring-ref rows 0))
      (when (>= (length line) limit)
        (emacsvox-terminal--history-truncate result)
        (setq line (substring line (- 1 limit))))
      (let ((size (1+ (length line))))
        (while (or (= (ring-length rows) emacsvox-terminal--result-line-limit)
                   (> (+ (emacsvox-terminal--result-size result) size) limit))
          (emacsvox-terminal--history-truncate result)
          (cl-decf (emacsvox-terminal--result-size result) (1+ (length (ring-remove rows)))))
        (cl-incf (emacsvox-terminal--result-size result) size)
        (ring-insert rows (and line (emacsvox-terminal--sanitize-output-row line)))))))

(provide 'emacsvox-terminal-result-history)
;;; emacsvox-terminal-result-history.el ends here
