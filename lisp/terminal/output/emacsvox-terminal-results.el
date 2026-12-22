;;; emacsvox-terminal-results.el --- Retain recent shell output for review  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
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
;;
;; Keep results by shell and pane independently of speech.  The scrolling
;; display can supply rows that have left the screen.  In a multiplexer
;; compare only the identified pane and record gaps between redraws.
;; Only an outstanding request needs a comparison with the input row.

;;; Code:

(require 'emacsvox-terminal-frontier)
(require 'emacsvox-terminal-reply)
(require 'emacsvox-terminal-shell-identity)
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

(defvar-local emacsvox-terminal--result-pending nil
  "Evidence for collecting more rows in the newest result.")

(defvar-local emacsvox-terminal--result-resident nil
  "Last shell with a result at an uninterrupted pane address.")

(defun emacsvox-terminal--result-scope (screen)
  "Return a shell location for SCREEN or nil when it cannot be identified."
  (when (and (plist-get screen :size)
             (not (or (plist-get screen :review-only) (plist-get screen :mux-control))))
    (if (not (plist-get screen :alternate-screen)) 'main
      (emacsvox-terminal--shell-location screen emacsvox-terminal--outer-screen))))

(defun emacsvox-terminal--previous-shell (screen address)
  "Recover a shell at ADDRESS from SCREEN and the retained results."
  (let (locations)
    (dolist (result emacsvox-terminal--result-history)
      (when-let* ((place (emacsvox-terminal--result-address result)))
        (push (cons place (emacsvox-terminal--result-scope-id result)) locations)))
    (when locations
      (emacsvox-terminal--identify-shell address screen emacsvox-terminal--outer-screen locations emacsvox-terminal--result-resident))))

(defun emacsvox-terminal--result-owner (screen address)
  "Look up the history at ADDRESS from the visible shell in SCREEN."
  (cond
   ((eq address 'main) 'main)
   ((and emacsvox-terminal--result-resident emacsvox-terminal--result-pending
         (equal address (emacsvox-terminal--shell-id-address emacsvox-terminal--result-resident)))
    emacsvox-terminal--result-resident)
   (address (emacsvox-terminal--previous-shell screen address))))

(defun emacsvox-terminal--result-views (&optional latest)
  "Return the active location's results, newest first, or just the LATEST.
Rows are in display order.  No pending input or buffer markers leave here."
  (when-let* ((screen emacsvox-terminal--screen-snapshot)
              (scope (emacsvox-terminal--result-owner screen (emacsvox-terminal--result-scope screen))))
    (cl-loop for result in emacsvox-terminal--result-history
             when (eq scope (emacsvox-terminal--result-scope-id result))
             collect (list :rows (nreverse (ring-elements (emacsvox-terminal--result-lines result)))
                           :truncated (emacsvox-terminal--result-truncated result)
                           :running (and emacsvox-terminal--result-pending
                                         (not (plist-get emacsvox-terminal--result-pending :unconfirmed))
                                         (eq result (car emacsvox-terminal--result-history))))
             into views
             until (and latest views)
             finally return views)))

(defun emacsvox-terminal--append-result-row (line)
  "Add a redacted LINE or a gap to the current result, keeping its recent end."
  (let* ((result (car emacsvox-terminal--result-history))
         (rows (emacsvox-terminal--result-lines result))
         (limit emacsvox-terminal--result-character-limit))
    (when (or line (ring-empty-p rows) (ring-ref rows 0))
      (when (>= (length line) limit)
        (setf (emacsvox-terminal--result-truncated result) t)
        (setq line (substring line (- 1 limit))))
      (let ((size (1+ (length line))))
        (while (or (= (ring-length rows) emacsvox-terminal--result-line-limit)
                   (> (+ (emacsvox-terminal--result-size result) size) limit))
          (setf (emacsvox-terminal--result-truncated result) t)
          (cl-decf (emacsvox-terminal--result-size result) (1+ (length (ring-remove rows)))))
        (cl-incf (emacsvox-terminal--result-size result) size)
        (ring-insert rows (and line (emacsvox-terminal--sanitize-output-row line)))))))

(defun emacsvox-terminal--result-input ()
  "Reserve the next echoed row for input to a running command.
Remember only the question as shown before the first answer key."
  (when (and emacsvox-terminal--result-pending
             (not (plist-get emacsvox-terminal--result-pending :answer)))
    (let* ((screen emacsvox-terminal--screen-snapshot)
           (end (emacsvox-terminal--question-at-cursor screen))
           (line (and end (nth (plist-get screen :cursor-row) (plist-get screen :rows)))))
      (setf (plist-get emacsvox-terminal--result-pending :answer)
            (if line (substring line 0 end) t)))))

(defun emacsvox-terminal--result-line (line)
  "Keep output LINE, excluding any response to a question."
  (if-let* ((answer (plist-get emacsvox-terminal--result-pending :answer)))
      (progn
        (setf (plist-get emacsvox-terminal--result-pending :answer) nil)
        (when (and (stringp answer) (string-prefix-p answer line))
          (emacsvox-terminal--append-result-row answer)))
    (emacsvox-terminal--append-result-row line)))

(defun emacsvox-terminal--record-result (scope)
  "Give a confirmed command in SCOPE one place in the bounded history."
  (let ((address (unless (eq scope 'main) (emacsvox-terminal--shell-id-address scope))))
    (push (emacsvox-terminal--make-result :scope-id scope :address address) emacsvox-terminal--result-history))
  (when (> (length emacsvox-terminal--result-history) emacsvox-terminal--result-limit)
    (setcdr (nthcdr (1- emacsvox-terminal--result-limit) emacsvox-terminal--result-history) nil)))

(defun emacsvox-terminal--confirm-result ()
  "Accept a delayed command echo before collecting its first reply."
  (when-let* ((scope (plist-get emacsvox-terminal--result-pending :unconfirmed)))
    (setf (plist-get emacsvox-terminal--result-pending :unconfirmed) nil)
    (emacsvox-terminal--record-result scope)))

(defun emacsvox-terminal--finish-result (&optional interrupted screen)
  "Release the comparison, marking INTERRUPTED output or remembering SCREEN."
  (when emacsvox-terminal--result-pending
    (when screen (emacsvox-terminal--confirm-result))
    (unless (plist-get emacsvox-terminal--result-pending :unconfirmed)
      (when interrupted (emacsvox-terminal--append-result-row nil))
      ;; A switch can interrupt a command.  Only the last screen from
      ;; which we collected output can identify the shell on return.
      (when-let* ((result (car emacsvox-terminal--result-history))
                  (scope (emacsvox-terminal--result-scope-id result))
                  ((not (eq scope 'main)))
                  (previous (plist-get emacsvox-terminal--result-pending :screen))
                  (display (or screen (and (plist-get previous :running-prompt) previous))))
        (emacsvox-terminal--remember-shell scope display (car (emacsvox-terminal--result-joined result)))))
    (when-let* ((saved (plist-get emacsvox-terminal--result-pending :boundary)))
      (set-marker (emacsvox-terminal--boundary-marker saved) nil))
    (when interrupted (setq emacsvox-terminal--result-resident nil))
    (setq emacsvox-terminal--result-pending nil)))

(defun emacsvox-terminal--forget-results ()
  "Forget shell output and unfinished comparisons when the session resets."
  (emacsvox-terminal--finish-result)
  (setq emacsvox-terminal--result-history nil emacsvox-terminal--result-resident nil))

(defun emacsvox-terminal--leave-result-panes ()
  "Release pane results on detach or loss of the display.
Another session can reuse the same numbers."
  (emacsvox-terminal--finish-result t)
  (setq emacsvox-terminal--result-resident nil
        emacsvox-terminal--result-history
        (seq-filter (lambda (result) (eq 'main (emacsvox-terminal--result-scope-id result)))
                    emacsvox-terminal--result-history)))

(defun emacsvox-terminal--result-row-start (screen)
  "Locate the start of the cursor row on the main display in SCREEN."
  (when-let* ((start (plist-get screen :display-beginning))
              (row (plist-get screen :cursor-row))
              ((<= (point-min) start (point-max))))
    (save-excursion
      (goto-char start)
      (when (zerop (forward-line row)) (point)))))

(defun emacsvox-terminal--set-result-anchor (position)
  "Track POSITION through trimming or replacement of rendered rows."
  (let* ((saved (plist-get emacsvox-terminal--result-pending :boundary))
         (marker (if saved (emacsvox-terminal--boundary-marker saved) (make-marker))))
    (set-marker marker position)
    (setf (plist-get emacsvox-terminal--result-pending :boundary) (emacsvox-terminal--capture-boundary marker))))

(defun emacsvox-terminal--prepare-result-trim (end)
  "Prepare to preserve a result boundary across deletion up to END.
Check the old context before the deletion.  Capture only the surviving
part of that context and let the normal reader verify it again.  Call
the returned function only after confirming the exact prefix deletion."
  (when-let* ((request emacsvox-terminal--result-pending)
              (saved (plist-get request :boundary))
              (marker (emacsvox-terminal--boundary-marker saved))
              (position (marker-position marker))
              ((<= end position))
              ((emacsvox-terminal--verified-boundary saved position (point-max))))
    (let ((next (save-restriction
                  (narrow-to-region end (point-max))
                  (emacsvox-terminal--capture-boundary marker))))
      (cl-decf (emacsvox-terminal--boundary-position next) (- end (point-min)))
      (lambda ()
        (when (and (eq request emacsvox-terminal--result-pending)
                   (eq saved (plist-get request :boundary))
                   (eql (marker-position marker) (emacsvox-terminal--boundary-position next)))
          (setf (plist-get request :boundary) next))))))

(defun emacsvox-terminal--result-anchor (limit)
  "Find the last confirmed boundary before LIMIT, allowing a repaint."
  (let* ((request emacsvox-terminal--result-pending)
         (saved (plist-get request :boundary))
         (marker (marker-position (emacsvox-terminal--boundary-marker saved)))
         (original (emacsvox-terminal--boundary-position saved))
         (position (or (emacsvox-terminal--verified-boundary saved marker limit)
                       (and (not (eql marker original))
                            (emacsvox-terminal--verified-boundary saved original limit)))))
    ;; A marker at the beginning has no preceding cells to verify.
    ;; Scrollback trimming can leave just the end of a different line.
    (cond
     ((and position
           (or (> position (point-min)) (= position limit)
               (not (plist-get request :skip))
               (save-excursion
                 (goto-char position)
                 (search-forward (plist-get request :prompt) (pos-eol) t))))
      position)
     ((and (eql marker (point-min)) (< marker limit)
           (not (emacsvox-terminal--property :replaces-rows)))
      (emacsvox-terminal--append-result-row nil)
      (setf (plist-get emacsvox-terminal--result-pending :skip) t)
      marker))))

(defun emacsvox-terminal--joined-prompt (screen &optional at-end)
  "Return the prompt end and prompt sharing this shell's last reply in SCREEN.
Compare only the end visible on this row, even when the prompt wraps.
AT-END requires the cursor just after the prompt and no following draft."
  (when-let* (((cl-some #'emacsvox-terminal--result-joined emacsvox-terminal--result-history))
              (row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--shell-command-line screen row))
              (scope (emacsvox-terminal--result-owner screen (emacsvox-terminal--result-scope screen)))
              (last (cl-find scope emacsvox-terminal--result-history :key #'emacsvox-terminal--result-scope-id))
              (joined (emacsvox-terminal--result-joined last))
              (lines (emacsvox-terminal--result-lines last))
              ((not (ring-empty-p lines)))
              (tail (ring-ref lines 0))
              (end (car joined))
              (prompt (cdr joined))
              ((<= 1 end (+ (length tail) (length prompt))))
              (prefix (substring (concat tail prompt) (- end)))
              ((string-prefix-p prefix line))
              ((emacsvox-terminal--visible-cursor-p screen))
              (column (plist-get screen :cursor-column))
              ((if at-end (and (= end (length line)) (= column (string-width prefix)))
                 (>= column (string-width prefix)))))
    joined))

(defun emacsvox-terminal--result-prompt (screen unpainted joined)
  "Identify the prompt before a submitted command in SCREEN.
UNPAINTED allows unseen input.  JOINED identifies a prompt after output."
  (when-let* ((row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--shell-command-line screen row)))
    (if joined
        (and (or unpainted (< (car joined) (length line))) (cdr joined))
      (or (and (not (plist-get screen :alternate-screen))
               emacsvox-terminal--last-prompt
               (let ((prefix (car (last (split-string emacsvox-terminal--last-prompt "\n")))))
                 (and (not (string-blank-p prefix)) (string-prefix-p prefix line) prefix)))
          (when-let* ((offset (emacsvox-terminal--shell-input-start screen)))
            (substring line (or (car (plist-get screen :shell-start)) 0) offset))))))

(defun emacsvox-terminal--begin-result (screen prompt clear)
  "Start a result after PROMPT on SCREEN.  CLEAR can erase its own echo."
  (when-let* ((address (emacsvox-terminal--result-scope screen))
              (start (if (eq address 'main) (emacsvox-terminal--result-row-start screen) t))
              (scope (or (emacsvox-terminal--result-owner screen address)
                         (emacsvox-terminal--make-shell-id :address address))))
    (emacsvox-terminal--finish-result t)
    (setq emacsvox-terminal--result-resident (unless (eq scope 'main) scope))
    (when emacsvox-terminal--result-resident (setf (emacsvox-terminal--shell-id-address scope) address))
    (setq emacsvox-terminal--result-pending
          (list :prompt prompt :serial (plist-get screen :prompt-result-serial)
                :clear-prompt clear :alternate-screen (plist-get screen :alternate-screen)
                :width (car (plist-get screen :size))
                :screen (unless (eq scope 'main) screen) :command-row nil :skip t))
    ;; A rapid Return at an unchanged prompt can be input to a
    ;; multiplexer control that has not appeared yet.  Wait for evidence
    ;; before evicting a real command or attributing a gap to the shell.
    (if (and emacsvox-terminal--result-resident (emacsvox-terminal--alternate-prompt screen))
        (setf (plist-get emacsvox-terminal--result-pending :unconfirmed) scope)
      (emacsvox-terminal--record-result scope))
    (when (eq scope 'main) (emacsvox-terminal--set-result-anchor start))))

(defun emacsvox-terminal--result-ready (screen)
  "Find the output before a returned prompt on the cursor row of SCREEN.
An empty string means that the prompt occupies a row of its own."
  (when-let* (((emacsvox-terminal--visible-cursor-p screen))
              (row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--shell-command-line screen row))
              (prompt (plist-get emacsvox-terminal--result-pending :prompt)))
    (let* ((marked (and (not (plist-get screen :alternate-screen))
                        (not (equal (plist-get emacsvox-terminal--result-pending :serial)
                                    (plist-get screen :prompt-result-serial)))
                        emacsvox-terminal--last-prompt))
           (prefix (if marked (car (last (split-string marked "\n"))) prompt)))
      (cond
       ((emacsvox-terminal--reply-final-text screen prefix line))
       ((and marked (string-prefix-p prefix line)) "")
       ((when-let* ((next (emacsvox-terminal--alternate-prompt screen)))
          (and (emacsvox-terminal--alternate-login-prompt-p next) "")))))))

(defun emacsvox-terminal--collect-result-lines (from end)
  "Retain complete rendered lines in FROM..END, joining terminal wraps."
  (when (< from end)
    (let* ((limit emacsvox-terminal--result-character-limit)
           (start (max from (- end (* 2 limit)))))
      ;; Bound work on a large repaint before inspecting individual cells.
      (when (> start from)
        (setf (emacsvox-terminal--result-truncated (car emacsvox-terminal--result-history)) t)
        (setq start (save-excursion
                      (goto-char start)
                      (or (search-forward "\n" (1- end) t) start))))
      (let ((text (car (emacsvox-terminal--visible-output start end (- end start)))))
        (dolist (line (split-string (string-remove-suffix "\n" text) "\n"))
          (emacsvox-terminal--result-line line))))))

(defun emacsvox-terminal--result-prompt-boundary (from limit)
  "Find the start of a new marked prompt between FROM and LIMIT.
Hold back its whole first row until the shell closes an open mark."
  (let* ((range (car emacsvox-terminal--prompt-ranges))
         (open (and range (not (cdr range))))
         (begin (if open (car range) (car emacsvox-terminal--prompt-identity))))
    (when (and begin (<= from begin limit))
      (if open (save-excursion (goto-char begin) (cons (pos-bol) nil))
        (cons (marker-position begin) t)))))

(defun emacsvox-terminal--wrapped-result (screen begin end ready)
  "Join the soft wraps in BEGIN..END to a returned prompt on SCREEN.
READY holds output on the cursor row.  The prompt itself may also
straddle a wrap.  Leave the unfinished line alone until it matches."
  (let* ((prompt (plist-get emacsvox-terminal--result-pending :prompt))
         (line (emacsvox-terminal--shell-command-line screen (plist-get screen :cursor-row))))
    (when (or ready
              (and (emacsvox-terminal--visible-cursor-p screen) line (not (string-empty-p line))
                   (= (string-width line) (plist-get screen :cursor-column))
                   (string-suffix-p line prompt)))
      (let* ((from (max begin (- end (* 2 emacsvox-terminal--result-character-limit))))
             (prefix (car (emacsvox-terminal--visible-output from end (- end from))))
             (text (if ready (concat prefix ready)
                     (let ((full (concat prefix line)))
                       (when (string-suffix-p prompt full)
                         (string-remove-suffix prompt full))))))
        (when (and text (> from begin))
          (setf (emacsvox-terminal--result-truncated (car emacsvox-terminal--result-history)) t))
        text))))

(defun emacsvox-terminal--main-result (screen ready)
  "Read fresh output on the scrolling display in SCREEN up to READY."
  (let* ((request emacsvox-terminal--result-pending)
         (limit (emacsvox-terminal--result-row-start screen))
         (start (and limit (emacsvox-terminal--result-anchor limit)))
         (width (plist-get request :width)))
    (cond
     ((not start) (emacsvox-terminal--finish-result t))
     ((< start limit)
      (save-excursion
        (goto-char start)
        (when (and (plist-get request :skip)
                   (emacsvox-terminal--forward-output-line limit width))
          (setf (plist-get request :skip) nil))
        (unless (plist-get request :skip)
          (let* ((mark (emacsvox-terminal--result-prompt-boundary (point) (or (emacsvox-terminal--cursor) limit)))
                 (end (or (car mark) limit)))
            ;; A confirmed prompt mark ends the line even at a soft wrap.
            (while (and (not (cdr mark)) (> end (point))
                        (emacsvox-terminal--output-wrap-p (1- end) width))
              (setq end (save-excursion (goto-char (1- end)) (pos-bol))))
            (emacsvox-terminal--collect-result-lines (point) end)
            (cond
             (mark
              (setq ready (and (cdr mark) ""))
              (when (and ready emacsvox-terminal--last-prompt (not (plist-get request :answer))
                         (> end limit) (not (string-search "\n" emacsvox-terminal--last-prompt)))
                (let ((row (car (emacsvox-terminal--display-content limit end nil))))
                  (setf (emacsvox-terminal--result-joined (car emacsvox-terminal--result-history))
                        (cons (+ (length row) (length emacsvox-terminal--last-prompt))
                              emacsvox-terminal--last-prompt)))))
             ((< end limit)
              (setq ready (emacsvox-terminal--wrapped-result screen end limit ready))))
            (emacsvox-terminal--set-result-anchor end)))))))
  (and (not (plist-get emacsvox-terminal--result-pending :skip)) ready))

(defun emacsvox-terminal--check-repainted-result (request screen area ready)
  "Check for a returning prompt on SCREEN after a repaint in AREA.
READY must identify the prompt alone on the waiting row of REQUEST.
A repaint broke output continuity, so mark a gap and collect no new text."
  (when-let* ((row (plist-get request :command-row))
              (before (plist-get request :screen))
              (top (plist-get area :top))
              (end (plist-get before :cursor-row))
              (waiting (nth end (plist-get before :rows))))
    (cond
     ((not (and (equal (plist-get before :size) (plist-get screen :size))
                (emacsvox-terminal--same-area-p (emacsvox-terminal--application-area before) area)
                (emacsvox-terminal--compatible-coverage-p before screen)
                (equal (emacsvox-terminal--reply-history before top (1+ row))
                       (emacsvox-terminal--reply-history screen top (1+ row)))))
      (setf (plist-get request :command-row) nil))
     ((and (equal ready "") (not (plist-get request :answer))
           (< (1+ row) end) (eql end (plist-get screen :cursor-row))
           (string-blank-p waiting)
           (equal (plist-get request :prompt) (emacsvox-terminal--alternate-prompt screen)))
      (emacsvox-terminal--finish-result t screen)))))

(defun emacsvox-terminal--pane-result (screen ready)
  "Collect the confirmed rows of the current pane's reply from SCREEN.
READY identifies the final prompt.  Keep a visible tail after a complete
scroll and mark the break.  Never take later input as part of the reply."
  (let* ((request emacsvox-terminal--result-pending)
         (before (plist-get request :screen))
         (prompt (plist-get request :prompt))
         (area (emacsvox-terminal--application-area screen))
         (span (emacsvox-terminal--reply-span before screen area prompt))
         (source (plist-get span :source))
         (gap (eq source 'gap))
         (mixed (plist-get span :mixed)))
    (cond
     ;; Rotation can replace the shell without moving the cursor to
     ;; another pane.  Check for a known replacement before admitting a gap.
     ((and (or (not span) gap)
           (when-let* ((address (emacsvox-terminal--shell-id-address emacsvox-terminal--result-resident))
                       (shell (emacsvox-terminal--previous-shell screen address)))
             (not (eq shell emacsvox-terminal--result-resident))))
      (emacsvox-terminal--finish-result t))
     ((not span) (emacsvox-terminal--check-repainted-result request screen area ready))
     ((eq source 'waiting) nil)
     ((and gap (or mixed (plist-get request :unconfirmed)))
      (emacsvox-terminal--finish-result t))
     (t
      (emacsvox-terminal--confirm-result)
      (when gap (emacsvox-terminal--append-result-row nil))
      (mapc #'emacsvox-terminal--result-line (plist-get span :rows))
      (if mixed (emacsvox-terminal--finish-result t screen)
        ;; Keep only the row number of a confirmed echo.  A scroll or
        ;; gap invalidates the additional check for in-place updates.
        (setf (plist-get request :command-row)
              (when (eq source 'aligned)
                (if (plist-get before :running-prompt)
                    (and (eql (plist-get span :start) (plist-get before :cursor-row))
                         (plist-get request :command-row))
                  (1- (plist-get span :start))))
              (plist-get request :screen) (append (list :running-prompt prompt) screen))
        ready)))))

(defun emacsvox-terminal--collect-result (screen boundary)
  "Collect command output from SCREEN across a display BOUNDARY.
Return the end and text of a prompt sharing the last row of output.
Recheck the address for pending commands.  Between commands, reuse the
layout classification so ordinary repaints need no extra pane scan."
  (when (and emacsvox-terminal--result-resident
             (or (plist-get screen :activity) (plist-get screen :mux-control)
                 (and (or emacsvox-terminal--result-pending boundary)
                      (not (equal (emacsvox-terminal--shell-id-address emacsvox-terminal--result-resident)
                                  (emacsvox-terminal--result-scope screen))))))
    (setq emacsvox-terminal--result-resident nil))
  (when emacsvox-terminal--result-pending
    (let ((scope (or (plist-get emacsvox-terminal--result-pending :unconfirmed)
                     (emacsvox-terminal--result-scope-id (car emacsvox-terminal--result-history)))))
      (cond
       ((or (if (eq scope 'main)
                (not (eq scope (emacsvox-terminal--result-scope screen)))
              (not (eq scope emacsvox-terminal--result-resident)))
            (not (eql (plist-get emacsvox-terminal--result-pending :width) (car (plist-get screen :size))))
            (not (plist-get screen :cursor-row))
            (plist-get screen :activity) (plist-get screen :reader-field)
            (emacsvox-terminal--protected-row-p) (emacsvox-terminal--paste-input-p))
        (emacsvox-terminal--finish-result t))
       ((emacsvox-terminal--clear-redraw-prompt emacsvox-terminal--result-pending screen)
        (when (equal (emacsvox-terminal--alternate-prompt screen)
                     (plist-get emacsvox-terminal--result-pending :clear-prompt))
          (emacsvox-terminal--finish-result nil screen)))
       (t
        (let* ((ready (emacsvox-terminal--result-ready screen))
               (done (if (eq scope 'main)
                         (emacsvox-terminal--main-result screen ready)
                       (emacsvox-terminal--pane-result screen ready))))
          (when (and done emacsvox-terminal--result-pending)
            (unless (string-empty-p done)
              (unless (plist-get emacsvox-terminal--result-pending :answer)
                (let ((line (emacsvox-terminal--shell-command-line screen (plist-get screen :cursor-row))))
                  (setf (emacsvox-terminal--result-joined (car emacsvox-terminal--result-history))
                        (cons (length line) (plist-get emacsvox-terminal--result-pending :prompt)))))
              (emacsvox-terminal--result-line done))
            (prog1 (emacsvox-terminal--result-joined (car emacsvox-terminal--result-history))
              (emacsvox-terminal--finish-result nil screen)))))))))

(defun emacsvox-terminal--refresh-interrupted-shell (before screen)
  "Follow the shell in BEFORE after a cancelled draft adds a row to SCREEN.
Verify the old history and the return to the same pane before renewing
its fingerprints.  The cancelled input never becomes a command result."
  (when-let* ((emacsvox-terminal--result-history)
              ((not emacsvox-terminal--result-pending))
              (expected (plist-get before :interrupt-prompt))
              ((equal expected (emacsvox-terminal--alternate-prompt screen)))
              ((equal expected (emacsvox-terminal--redrawn-prompt before screen)))
              (address (emacsvox-terminal--result-scope screen))
              ((not (eq address 'main)))
              ((equal address (emacsvox-terminal--result-scope before)))
              (owner (emacsvox-terminal--result-owner before address))
              ((equal address (emacsvox-terminal--shell-id-address owner))))
    (emacsvox-terminal--remember-shell owner screen nil)))

(defun emacsvox-terminal--observe-result (screen boundary &optional origin)
  "Return SCREEN with any prompt confirmed at this display BOUNDARY.
Editing can follow its position as input arrives.  A direct shell can
repaint the same prompt before the output burst settles.  ORIGIN is
the shell view before a pending reply or interrupt."
  (when (and (not boundary) (plist-get origin :interrupt-prompt))
    (emacsvox-terminal--refresh-interrupted-shell origin screen))
  (let* ((joined (emacsvox-terminal--collect-result screen boundary))
         (view (emacsvox-terminal--joined-view screen joined)))
    (if-let* (((not (plist-get screen :alternate-screen)))
              (prompt (or (cdr joined)
                          (and (not (or boundary emacsvox-terminal--result-pending))
                               (plist-get emacsvox-terminal--screen-snapshot :joined-prompt)
                               (cdr (emacsvox-terminal--joined-prompt screen t))))))
        (append (list :joined-prompt prompt) view)
      view)))

(provide 'emacsvox-terminal-results)
;;; emacsvox-terminal-results.el ends here
