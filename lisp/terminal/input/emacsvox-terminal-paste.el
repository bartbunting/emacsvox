;;; emacsvox-terminal-paste.el --- Recognise multiline input in rendered terminal cells  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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

;; Compare the rendered echo with bounded fingerprints.  Keep clipboard
;; text out of pending state and report the confirmed boundary to the
;; output collector.  An unmatched reply stays available for speech.

;;; Code:

(require 'emacsvox-terminal-capture)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--paste-echo nil
  "Fingerprints for a possible multiline paste at the live cursor.
After a screen replacement only the size and digest remain for Return.")

(defvar-local emacsvox-terminal--paste-ended-at nil
  "Marker at the end of a recognised multiline paste.")

(defvar-local emacsvox-terminal--submitted-paste nil
  "Screen bounds and fingerprint while the shell repaints a submitted paste.")

(defun emacsvox-terminal--matching-paste-p ()
  "Whether the display may still contain an incomplete paste echo."
  (and (plist-get emacsvox-terminal--paste-echo :start) t))

(defun emacsvox-terminal--paste-input-p ()
  "Whether a paste is still echoing or waiting for submission."
  (and (or emacsvox-terminal--paste-echo emacsvox-terminal--paste-ended-at) t))

(defun emacsvox-terminal--submitted-paste-at-p (end frontier)
  "Whether a submitted paste still ends at END and the output FRONTIER."
  (and emacsvox-terminal--submitted-paste
       (= end (plist-get emacsvox-terminal--submitted-paste :end) frontier)))

(defun emacsvox-terminal--clear-submitted-paste ()
  "Stop checking the submitted paste for padding during a repaint."
  (setq emacsvox-terminal--submitted-paste nil))

(defun emacsvox-terminal--forget-paste-end ()
  "Release the verified paste end when input or the cursor moves on."
  (when emacsvox-terminal--paste-ended-at
    (set-marker emacsvox-terminal--paste-ended-at nil)
    (setq emacsvox-terminal--paste-ended-at nil)))

(defun emacsvox-terminal--forget-paste-echo ()
  "Release all positions owned by the pending paste."
  (when emacsvox-terminal--paste-echo
    (dolist (key '(:start :through))
      (when-let* ((marker (plist-get emacsvox-terminal--paste-echo key)))
        (set-marker marker nil)))
    (setq emacsvox-terminal--paste-echo nil)))

(defun emacsvox-terminal--reset-paste (&optional keep-digest)
  "Release the paste positions, retaining only a fingerprint with KEEP-DIGEST."
  (let ((paste emacsvox-terminal--paste-echo))
    (emacsvox-terminal--forget-paste-end)
    (emacsvox-terminal--forget-paste-echo)
    (when (and paste keep-digest)
      (setq emacsvox-terminal--paste-echo
            (list :size (plist-get paste :size) :digest (plist-get paste :digest))))))

(defun emacsvox-terminal--paste-display-text (text start)
  "Predict the visible echo of multiline TEXT pasted at START.
Readline expands tabs to eight-column stops, counting the prompt
on the first row.  Only a complete match can confirm the echo."
  (let ((input (string-replace "\r" "\n" text)))
    (if (not (string-search "\t" input))
        input
      (save-match-data
        (let ((column (save-excursion (goto-char start) (- start (pos-bol))))
              (from 0) next pieces)
          (while (setq next (string-match "[\t\n]" input from))
            (push (substring-no-properties input from next) pieces)
            (if (eq (aref input next) ?\n)
                (push "\n" pieces)
              (cl-incf column (string-width input from next))
              (push (make-string (- 8 (% column 8)) ?\s) pieces))
            ;; Both a tab stop and a new line start at a multiple of eight.
            (setq column 0 from (1+ next)))
          (push (substring-no-properties input from) pieces)
          (apply #'concat (nreverse pieces)))))))

(defun emacsvox-terminal--paste-digest (text end)
  "Fingerprint the first END characters of visible TEXT.
Take the substring before hashing so multibyte characters count once."
  (secure-hash 'sha256 (if (= end (length text)) text (substring text 0 end))))

(defun emacsvox-terminal--paste-prefixes (input first)
  "Fingerprint prefixes of INPUT at and after the FIRST hard break.
Check the first continuation character promptly.  Space later checks
geometrically to bound the total work even for a long first line."
  (let ((end first) (step 1) checks)
    (while (< end (length input))
      (push (cons end (emacsvox-terminal--paste-digest input end)) checks)
      (setq end (+ first step)
            step (max (* 2 step) (/ first 4))))
    (nreverse checks)))

(defun emacsvox-terminal--remember-paste-echo (text start &optional repaint)
  "Fingerprint multiline TEXT delivered at START without retaining its content.
For a whole-row REPAINT retain the offset of START within its input row."
  (if-let* ((original (plist-get emacsvox-terminal--paste-echo :start)))
      ;; The cursor still belongs to an earlier paste.  Count subsequent
      ;; input rows without retaining the clipboard text.
      (let ((input (emacsvox-terminal--paste-display-text text original)))
        (cl-incf (plist-get emacsvox-terminal--paste-echo :following) (cl-count ?\n input))
        (setf (plist-get emacsvox-terminal--paste-echo :edited) nil
              (plist-get emacsvox-terminal--paste-echo :tail)
              (- (length input) (1+ (cl-position ?\n input :from-end t)))))
    (let* ((input (emacsvox-terminal--paste-display-text text start))
           (first (1+ (string-search "\n" input))))
      (setq emacsvox-terminal--paste-echo
            (list :start (copy-marker start)
                  :offset (and repaint (save-excursion (goto-char start) (- start (pos-bol))))
                  :through (copy-marker start) :seen 0
                  :size (length input) :digest (secure-hash 'sha256 input)
                  :following 0 :first first
                  :checks (emacsvox-terminal--paste-prefixes input first))))))

(defun emacsvox-terminal--paste-progress (paste end chunk)
  "Check PASTE through END, including the latest rendered CHUNK.
Return nil for a possible prefix, `different' for an unrelated reply,
or `end' at the paste boundary.  If scrollback lost the start, count
visible characters to avoid reading the unverified tail."
  (let* ((seen (+ (plist-get paste :seen) (length chunk)))
         (size (plist-get paste :size))
         (checks (plist-get paste :checks))
         latest)
    (setf (plist-get paste :seen) seen)
    (while (and checks (<= (caar checks) seen))
      (setq latest (pop checks)))
    (setf (plist-get paste :checks) checks)
    (cond
     ((and (< seen (plist-get paste :first)) (string-search "\n" chunk))
      'different)
     ((or latest (>= seen size))
      (let ((text (if (= seen (length chunk)) chunk
                    (car (emacsvox-terminal--visible-output (plist-get paste :start) end seen)))))
        (cond
         ((< (length text) seen) (and (>= seen size) 'end))
         ((>= seen size)
          (if (and (or (= seen size) (eq (aref text (1- size)) ?\n)
                       (eq (aref text size) ?\n) (plist-get paste :edited)
                       (> (plist-get paste :following) 0))
                   (equal (plist-get paste :digest) (emacsvox-terminal--paste-digest text size)))
              'end
            'different))
         ((not (equal (cdr latest) (emacsvox-terminal--paste-digest text (car latest)))) 'different)))))))

(defun emacsvox-terminal--finish-paste-echo (paste occupied cursor)
  "Report the boundary at point after PASTE.
OCCUPIED means the last row still belongs to input.  CURSOR is the
paste end when the terminal has not yet printed a reply."
  (emacsvox-terminal--reset-paste)
  (when cursor (setq emacsvox-terminal--paste-ended-at (copy-marker cursor)))
  (list :through (point) :complete t :occupied (or occupied (plist-get paste :edited))))

(defun emacsvox-terminal--skip-following-pastes (paste limit width)
  "Skip further input after PASTE up to LIMIT at WIDTH.
The last hard break starts the final input row.  Its size is
independent of the cursor position where the next paste began."
  (goto-char (plist-get paste :through))
  (while (and (> (plist-get paste :following) 0)
              (emacsvox-terminal--forward-output-line limit width))
    (cl-decf (plist-get paste :following)))
  (set-marker (plist-get paste :through) (point))
  (if (> (plist-get paste :following) 0)
      (list :through (point))
    ;; The final row can itself resemble a question or a completion.
    (let* ((left (plist-get paste :tail))
           (end (emacsvox-terminal--rendered-cursor-end limit))
           (tail (car (emacsvox-terminal--visible-output (point) end (1+ left)))))
      (if (and (< (length tail) left) (not (string-search "\n" tail)))
          (progn
            (cl-decf (plist-get paste :tail) (length tail))
            (set-marker (plist-get paste :through) end)
            (list :through (point)))
        (emacsvox-terminal--finish-paste-echo paste (> left 0) (and (= left (length tail)) end))))))

(defun emacsvox-terminal--match-paste-echo (limit width)
  "Report how far to skip a multiline echo before LIMIT at terminal WIDTH.
Leave the ordinary output frontier behind until the echo is identified
so a different reply remains available for normal presentation."
  (when-let* ((paste emacsvox-terminal--paste-echo))
    (let ((from (plist-get paste :through))
          (end (emacsvox-terminal--rendered-cursor-end limit)))
      ;; Replacing a row moves markers back to its beginning.  Restore the
      ;; expected start before asking the fingerprint to verify the echo.
      (when-let* ((offset (plist-get paste :offset))
                  ((zerop (plist-get paste :seen)))
                  ((save-excursion (goto-char from) (and (bolp) (<= (+ from offset) end)))))
        (set-marker from (+ from offset))
        (set-marker (plist-get paste :start) from))
      (cond
       ((not (and from (<= (point-min) from end))) (emacsvox-terminal--forget-paste-echo))
       ;; A matched first paste can be followed by more input in a later burst.
       ((>= (plist-get paste :seen) (plist-get paste :size))
        (emacsvox-terminal--skip-following-pastes paste limit width))
       (t
        (let* ((left (- (plist-get paste :size) (plist-get paste :seen)))
               (chunk (car (emacsvox-terminal--visible-output from end (1+ left)))))
          (pcase (emacsvox-terminal--paste-progress paste end chunk)
            ('different (emacsvox-terminal--forget-paste-echo))
            ('end
             (goto-char from)
             (dotimes (_ (cl-count ?\n chunk :end left))
               (emacsvox-terminal--forward-output-line limit width))
             (if (> (plist-get paste :following) 0)
                 (progn
                   (set-marker from (point))
                   (emacsvox-terminal--skip-following-pastes paste limit width))
               (emacsvox-terminal--finish-paste-echo
                paste (not (eq (aref chunk (1- left)) ?\n)) (and (= left (length chunk)) end))))
            (_ (set-marker from end) nil))))))))

(defun emacsvox-terminal--check-redrawn-paste (begin end)
  "Check a relocated paste from BEGIN to END just before Return.
A screen clear can move the prompt. Only a full match can establish a
fresh boundary, and the replacement screen itself stays silent."
  (when-let* ((paste emacsvox-terminal--paste-echo)
              ((null (plist-get paste :start)))
              (size (plist-get paste :size))
              ;; Allow a padding cell and a wrap per pasted character.
              (start (max begin (- end (* 3 size))))
              ((>= (- end start) size))
              (text (car (emacsvox-terminal--visible-output start end (- end start))))
              ((>= (length text) size))
              ((equal (plist-get paste :digest)
                      (secure-hash 'sha256 (substring text (- size))))))
    (emacsvox-terminal--forget-paste-end)
    (setq emacsvox-terminal--paste-ended-at (copy-marker end))
    (if (string-suffix-p "\n" text) 'empty 'occupied)))

(defun emacsvox-terminal--paste-screen-digest (start end)
  "Fingerprint the visible screen from START to END before the reply.
Moving up can extend a short row with spaces. Ignore only padding
before a row separator."
  (save-restriction
    (widen)
    (let ((text (car (emacsvox-terminal--display-content start end nil))))
      (secure-hash 'sha256 (replace-regexp-in-string " +\n" "\n" text t t)))))

(defun emacsvox-terminal--padded-paste-p (cursor anchor frontier)
  "Check whether padding moved the paste end from CURSOR to ANCHOR at FRONTIER."
  (when-let* ((paste emacsvox-terminal--submitted-paste)
              ((= cursor (plist-get paste :end)))
              ((> anchor cursor))
              ((= anchor frontier))
              (start (plist-get paste :start))
              ((equal (plist-get paste :digest)
                      (emacsvox-terminal--paste-screen-digest start anchor))))
    ;; Subsequent chunks can move up through more short rows.
    (setf (plist-get paste :end) (marker-position anchor))
    t))

(defun emacsvox-terminal--submit-paste (begin display end occupied)
  "Verify a paste in the rendered buffer from BEGIN to the live cursor END.
DISPLAY starts the visible screen.  OCCUPIED says whether the last
row belongs to input.  A verified redraw can change that answer."
  (when-let* ((redrawn (emacsvox-terminal--check-redrawn-paste begin end)))
    (setq occupied (eq redrawn 'occupied)))
  (when (and emacsvox-terminal--paste-ended-at (= emacsvox-terminal--paste-ended-at end))
    (setq emacsvox-terminal--submitted-paste
          (list :start display :end end :digest (emacsvox-terminal--paste-screen-digest display end)))
    (list :through end :occupied occupied)))

(defun emacsvox-terminal--repainted-paste-end (frontier limit)
  "Recover a submitted paste boundary if a repaint moved FRONTIER back.
Verify the previously visible rows before skipping anything up to LIMIT."
  (when-let* ((paste emacsvox-terminal--submitted-paste)
              (end (plist-get paste :end))
              (start (plist-get paste :start))
              ((and (< frontier end) (<= (point-min) start end limit)))
              ((equal (plist-get paste :digest)
                      (emacsvox-terminal--paste-screen-digest start end))))
    end))

(defun emacsvox-terminal--paste-input (insert)
  "Finish a submission or mark the current paste as edited after INSERT."
  (cond
   ((not (plist-get emacsvox-terminal--paste-echo :start)) (emacsvox-terminal--forget-paste-echo))
   (insert (setf (plist-get emacsvox-terminal--paste-echo :edited) t)))
  (emacsvox-terminal--forget-paste-end))

(provide 'emacsvox-terminal-paste)
;;; emacsvox-terminal-paste.el ends here
