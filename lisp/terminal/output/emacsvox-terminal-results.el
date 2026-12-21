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
When a prompt shares the final line, JOINED pairs the character
count on the last display row with the prompt itself."
  scope-id (lines (make-ring emacsvox-terminal--result-line-limit))
  (size 0) truncated joined)

(defvar-local emacsvox-terminal--result-history nil
  "Recent results in this terminal, newest first.")

(defvar-local emacsvox-terminal--result-pending nil
  "Evidence for collecting more rows in the newest result.")

(defun emacsvox-terminal--result-scope (screen)
  "Return a shell location for SCREEN or nil when it cannot be identified."
  (when (and (plist-get screen :size)
             (not (or (plist-get screen :review-only) (plist-get screen :mux-control))))
    (if (not (plist-get screen :alternate-screen)) 'main
      (emacsvox-terminal--shell-location screen emacsvox-terminal--outer-screen))))

(defun emacsvox-terminal--result-views (&optional latest)
  "Return the active location's results, newest first, or just the LATEST.
Rows are in display order.  No pending input or buffer markers leave here."
  (when-let* ((scope (emacsvox-terminal--result-scope emacsvox-terminal--screen-snapshot)))
    (cl-loop for result in emacsvox-terminal--result-history
             when (equal scope (emacsvox-terminal--result-scope-id result))
             collect (list :rows (nreverse (ring-elements (emacsvox-terminal--result-lines result)))
                           :truncated (emacsvox-terminal--result-truncated result)
                           :running (and emacsvox-terminal--result-pending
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

(defun emacsvox-terminal--finish-result (&optional interrupted)
  "Release the comparison for this result, marking INTERRUPTED output."
  (when emacsvox-terminal--result-pending
    (when interrupted (emacsvox-terminal--append-result-row nil))
    (when-let* ((anchor (plist-get emacsvox-terminal--result-pending :marker)))
      (set-marker anchor nil))
    (setq emacsvox-terminal--result-pending nil)))

(defun emacsvox-terminal--forget-results ()
  "Forget shell output and unfinished comparisons when the session resets."
  (emacsvox-terminal--finish-result)
  (setq emacsvox-terminal--result-history nil))

(defun emacsvox-terminal--leave-result-panes ()
  "Release pane results on detach.  Another session can reuse the numbers."
  (emacsvox-terminal--finish-result t)
  (setq emacsvox-terminal--result-history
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
  (let* ((request emacsvox-terminal--result-pending)
         (marker (or (plist-get request :marker) (make-marker))))
    (set-marker marker position)
    (setf (plist-get request :marker) marker
          (plist-get request :position) position
          (plist-get request :proof) (emacsvox-terminal--boundary-fingerprint position))
    (setq emacsvox-terminal--result-pending request)))

(defun emacsvox-terminal--result-anchor (limit)
  "Find the last confirmed boundary before LIMIT, allowing a repaint."
  (let* ((request emacsvox-terminal--result-pending)
         (marker (marker-position (plist-get request :marker)))
         (position
          (seq-find (lambda (pos)
                      (and pos (<= (point-min) pos limit)
                           (equal (emacsvox-terminal--boundary-fingerprint pos)
                                  (plist-get request :proof))))
                    (list marker (plist-get request :position)))))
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

(defun emacsvox-terminal--joined-prompt (screen line)
  "Return the prompt end in LINE and the prompt sharing this shell's last reply.
Compare only the end visible on this row, even when the prompt wraps."
  (when-let* ((scope (emacsvox-terminal--result-scope screen))
              (last (cl-find scope emacsvox-terminal--result-history
                             :key #'emacsvox-terminal--result-scope-id :test #'equal))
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
              ((>= (plist-get screen :cursor-column) (string-width prefix))))
    joined))

(defun emacsvox-terminal--result-prompt (screen unpainted)
  "Identify the prompt before a submitted command in SCREEN.
UNPAINTED means a draft or delivered key can supply unseen input."
  (when-let* ((row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--shell-command-line screen row)))
    (if-let* ((joined (emacsvox-terminal--joined-prompt screen line)))
        (and (or unpainted (< (car joined) (length line))) (cdr joined))
      (or (and (not (plist-get screen :alternate-screen))
               emacsvox-terminal--last-prompt
               (let ((prefix (car (last (split-string emacsvox-terminal--last-prompt "\n")))))
                 (and (not (string-blank-p prefix)) (string-prefix-p prefix line) prefix)))
          (when-let* ((offset (emacsvox-terminal--shell-input-start screen)))
            (substring line (or (car (plist-get screen :shell-start)) 0) offset))))))

(defun emacsvox-terminal--begin-result (screen prompt clear)
  "Start a result after PROMPT on SCREEN.  CLEAR can erase its own echo."
  (when-let* ((scope (emacsvox-terminal--result-scope screen))
              (start (if (eq scope 'main) (emacsvox-terminal--result-row-start screen) t)))
    (emacsvox-terminal--finish-result t)
    (push (emacsvox-terminal--make-result :scope-id scope) emacsvox-terminal--result-history)
    (when (> (length emacsvox-terminal--result-history) emacsvox-terminal--result-limit)
      (setcdr (nthcdr (1- emacsvox-terminal--result-limit) emacsvox-terminal--result-history) nil))
    (setq emacsvox-terminal--result-pending
          (list :prompt prompt :serial (plist-get screen :prompt-result-serial)
                :clear-prompt clear :alternate-screen (plist-get screen :alternate-screen)
                :width (car (plist-get screen :size))
                :screen (unless (eq scope 'main) screen) :skip t))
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
       ((and (not (string-empty-p prefix))
             (string-suffix-p prefix line)
             (= (string-width line) (plist-get screen :cursor-column)))
        (substring line 0 (- (length line) (length prefix))))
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

(defun emacsvox-terminal--pane-result (screen ready)
  "Collect the part of SCREEN below the confirmed pane reply boundary.
READY identifies the final prompt.  A full scroll can remove every
common line.  In that case keep the visible end with an explicit gap."
  (let* ((request emacsvox-terminal--result-pending)
         (before (plist-get request :screen))
         (area (emacsvox-terminal--application-area screen))
         (top (plist-get area :top))
         (end (plist-get screen :cursor-row))
         (rows (plist-get screen :rows))
         (row (or (emacsvox-terminal--reply-boundary before screen area)
                  (and (not (plist-get before :running-prompt))
                       (emacsvox-terminal--confirmed-echo-p before screen area top) top)))
         (gap (and (not row) (= end (1- (plist-get area :bottom)))
                   (emacsvox-terminal--compatible-coverage-p before screen)
                   (emacsvox-terminal--same-area-p (emacsvox-terminal--application-area before) area)
                   (let ((old (emacsvox-terminal--reply-history before top (plist-get before :cursor-row)))
                         (new (emacsvox-terminal--reply-history screen top end)))
                     (and (not (equal old new))
                          (zerop (emacsvox-terminal--shell-history-overlap old new))))))
         (start (cond (gap top) ((and row (< row end)) (1+ row)))))
    (when (and start (<= top start end) (< end (plist-get area :bottom)))
      (let ((body (emacsvox-terminal--list-slice rows start end)))
        (unless (or (emacsvox-terminal--divided-area-p screen area body)
                    (and gap (seq-some (lambda (line)
                                         (string-prefix-p (plist-get request :prompt) line))
                                       body)))
          (when gap (emacsvox-terminal--append-result-row nil))
          (mapc #'emacsvox-terminal--result-line body)
          (setf (plist-get request :screen)
                (append (list :running-prompt (plist-get request :prompt)) screen))
          ready)))))

(defun emacsvox-terminal--observe-result (screen)
  "Collect identified command output in the newly published SCREEN."
  (when emacsvox-terminal--result-pending
    (let ((scope (emacsvox-terminal--result-scope-id (car emacsvox-terminal--result-history))))
      (cond
       ((or (not (equal scope (emacsvox-terminal--result-scope screen)))
            (not (eql (plist-get emacsvox-terminal--result-pending :width) (car (plist-get screen :size))))
            (not (plist-get screen :cursor-row))
            (plist-get screen :activity) (plist-get screen :reader-field)
            (emacsvox-terminal--protected-row-p) (emacsvox-terminal--paste-input-p))
        (emacsvox-terminal--finish-result t))
       ((emacsvox-terminal--clear-redraw-prompt emacsvox-terminal--result-pending screen)
        (when (equal (emacsvox-terminal--alternate-prompt screen)
                     (plist-get emacsvox-terminal--result-pending :clear-prompt))
          (emacsvox-terminal--finish-result)))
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
            (emacsvox-terminal--finish-result))))))))

(provide 'emacsvox-terminal-results)
;;; emacsvox-terminal-results.el ends here
