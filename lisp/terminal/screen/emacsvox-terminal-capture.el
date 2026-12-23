;;; emacsvox-terminal-capture.el --- Capture and retain terminal displays  -*- lexical-binding: t; -*-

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

;; Convert rendered buffer properties and adapter observations to data.
;; Layout and application readers only need redacted displays.

;;; Code:

(require 'emacsvox-terminal-session)
(require 'emacsvox-terminal-snapshot)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--face-attributes
  '(:foreground :background :weight :slant :underline :strike-through
    :inverse-video :overline :box)
  "Rendered face attributes retained in terminal style snapshots.")

(defconst emacsvox-terminal--style-signature-version 1
  "Version of normalized style signatures stored in terminal snapshots.")

(defconst emacsvox-terminal--style-trait-order
  '(bold faint italic underline blink crossed-out inverse-like concealed
    foreground-color background-color alternate-font overline boxed
    mouse-highlight interactive)
  "Stable order of semantic traits in normalized terminal style signatures.")

(defvar-local emacsvox-terminal--prompt-result-serial 0
  "Number of shell results followed by a complete prompt in this session.")

(defun emacsvox-terminal--normalize-face-value (value)
  "Return a stable, data-only terminal style signature for face VALUE."
  (let ((plain (emacsvox-terminal--property :plain-face)) faces attributes)
    (cl-labels
        ((walk
          (item)
          (cond
           ((and (symbolp item) (facep item))
            (unless (eq item plain) (push item faces)))
           ((and (stringp item) (facep item))
            (when-let* ((face (intern-soft item))
                        ((not (eq face plain))))
              (push face faces)))
           ((and (proper-list-p item) (keywordp (car item)))
            (walk (plist-get item :inherit))
            (dolist (attribute emacsvox-terminal--face-attributes)
              (when (plist-member item attribute)
                (setf (alist-get attribute attributes)
                      (copy-tree (plist-get item attribute))))))
           ((proper-list-p item) (mapc #'walk item)))))
      (walk value))
    (setq faces (delete-dups (nreverse faces))
          attributes (nreverse attributes))
    (when (or faces attributes)
      (append
       (when faces (list :faces faces))
       (when attributes (list :attributes attributes))))))

(defun emacsvox-terminal--same-color-p (first second)
  "Return non-nil when FIRST and SECOND name the same displayed colour."
  (and (stringp first) (stringp second)
       (or (equal first second)
           (when-let* ((rgb (color-values first)))
             (equal rgb (color-values second))))))

(defun emacsvox-terminal--style-traits (face mouse-face interactive-p)
  "Return stable semantic traits for FACE, MOUSE-FACE, and INTERACTIVE-P."
  (let* ((faces (plist-get face :faces))
         (attributes (plist-get face :attributes))
         (foreground-entry (assq :foreground attributes))
         (background-entry (assq :background attributes))
         (foreground (cdr foreground-entry))
         (background (cdr background-entry))
         (default-foreground (face-foreground 'default nil t))
         (default-background (face-background 'default nil t))
         traits)
    (dolist (named-face faces)
      (when-let* ((trait (or (and (memq named-face '(bold italic)) named-face)
                             (emacsvox-terminal--call :face-trait named-face))))
        (push trait traits)))
    (pcase (alist-get :weight attributes)
      ((or 'semi-bold 'bold 'extra-bold 'ultra-bold) (push 'bold traits))
      ((or 'ultra-light 'extra-light 'light 'semi-light)
       (push 'faint traits)))
    (when (memq (alist-get :slant attributes)
                '(italic oblique reverse-italic reverse-oblique))
      (push 'italic traits))
    (when-let* ((underline (alist-get :underline attributes))
                ((not (eq underline 'unspecified))))
      (push 'underline traits))
    (when-let* ((crossed (alist-get :strike-through attributes))
                ((not (eq crossed 'unspecified))))
      (push 'crossed-out traits))
    (when (or
           (let ((inverse (alist-get :inverse-video attributes)))
             (and inverse (not (eq inverse 'unspecified))))
           (and foreground-entry background-entry
                (equal foreground default-background)
                (equal background default-foreground)))
      (push 'inverse-like traits))
    (when (and (or foreground-entry background-entry)
               (emacsvox-terminal--same-color-p
                (or foreground default-foreground)
                (or background default-background)))
      (push 'concealed traits))
    (when foreground-entry (push 'foreground-color traits))
    (when background-entry (push 'background-color traits))
    (when-let* ((overline (alist-get :overline attributes))
                ((not (eq overline 'unspecified))))
      (push 'overline traits))
    (when-let* ((box (alist-get :box attributes))
                ((not (eq box 'unspecified))))
      (push 'boxed traits))
    (when mouse-face (push 'mouse-highlight traits))
    (when interactive-p (push 'interactive traits))
    (setq traits (delete-dups traits))
    (seq-filter (lambda (trait) (memq trait traits))
                emacsvox-terminal--style-trait-order)))

(defun emacsvox-terminal--style-at (position)
  "Return normalized terminal style facts at buffer POSITION."
  (let ((face
         (emacsvox-terminal--normalize-face-value
          (list
           (get-char-property position 'face)
           (get-char-property position 'font-lock-face))))
        (mouse-face
         (emacsvox-terminal--normalize-face-value
          (get-char-property position 'mouse-face)))
        (interactive-p
         (or
          (get-char-property position 'keymap)
          (get-char-property position 'help-echo))))
    (let ((traits
           (emacsvox-terminal--style-traits face mouse-face interactive-p)))
      ;; Some terminals leave a wrapped private echo in the buffer.
      (when (get-char-property position 'emacsvox-terminal--concealed)
        (cl-pushnew 'concealed traits))
      (when (or face mouse-face interactive-p traits)
        (append
         (when face (list :face face))
         (when mouse-face (list :mouse-face mouse-face))
         (when interactive-p (list :interactive t))
         (when traits (list :traits traits)))))))

(defun emacsvox-terminal--style-runs (beginning end)
  "Return non-default style runs between BEGINNING and END.
Run bounds are offsets from BEGINNING."
  (let ((position beginning)
        runs)
    (while (< position end)
      (let* ((next
              (min
               end
               (or (next-char-property-change position end) end)))
             (style (emacsvox-terminal--style-at position)))
        (when style
          (push
           (list (- position beginning) (- next beginning) style)
           runs))
        (setq position next)))
    (nreverse runs)))

(defun emacsvox-terminal--redact-concealed-text (text styles)
  "Return a same-length copy of TEXT with concealed STYLE cells blanked.
Newlines remain intact so row and cursor offsets continue to describe the
rendered terminal screen."
  (let ((offset 0) pieces)
    (dolist (run styles)
      (when (memq 'concealed (plist-get (caddr run) :traits))
        ;; Keep presentation properties on visible cells.  Rebuild hidden
        ;; spans without properties that might themselves carry content.
        (let* ((start (max offset (car run)))
               (end (min (length text) (cadr run)))
               (blank (make-string (- end start) ?\s)))
          (cl-loop for i from start below end
                   when (eq (aref text i) ?\n) do (aset blank (- i start) ?\n))
          (push (substring text offset start) pieces)
          (push blank pieces)
          (setq offset end))))
    (if pieces
        (apply #'concat (nreverse (cons (substring text offset) pieces)))
      text)))

(defun emacsvox-terminal--display-content (beginning end cursor)
  "Return visible text, style runs and CURSOR offset for BEGINNING through END.
EAT pads wide glyphs with invisible spaces in its buffer.  Removing that
padding keeps string widths aligned with the rendered terminal columns."
  (let* ((styles (emacsvox-terminal--style-runs beginning end))
         (text (emacsvox-terminal--redact-concealed-text
                (buffer-substring-no-properties beginning end) styles))
         (cursor-offset (and cursor (- cursor beginning)))
         (position beginning) (start 0) pieces offsets)
    (while (setq position (text-property-not-all position end 'invisible nil))
      (let* ((next (next-single-property-change position 'invisible nil end))
             (from (- position beginning))
             (to (- next beginning)))
        ;; A concealed wide glyph is already blank.  Keep all its cells.
        (when (and (< to (length text))
                   (= (- to from) (1- (char-width (aref text to))))
                   (string-match-p "\\` +\\'" (substring text from to)))
          (unless offsets (setq offsets (make-vector (1+ (length text)) 0)))
          (cl-loop for i from (1+ from) to to do (aset offsets i 1))
          (push (substring text start from) pieces)
          (setq start to))
        (setq position next)))
    (when offsets
      ;; Map every raw boundary once, including those inside a padding run.
      (let ((removed 0))
        (dotimes (i (length offsets))
          (cl-incf removed (aref offsets i))
          (aset offsets i (- i removed))))
      (dolist (run styles)
        (setf (car run) (aref offsets (car run))
              (cadr run) (aref offsets (cadr run))))
      (setq styles (cl-delete-if (lambda (run) (= (car run) (cadr run))) styles)
            text (apply #'concat (nreverse (cons (substring text start) pieces))))
      (when cursor-offset
        (let ((within (max 0 (min cursor-offset (1- (length offsets))))))
          (cl-incf cursor-offset (- (aref offsets within) within)))))
    (list text styles cursor-offset)))

(defun emacsvox-terminal--visible-line-at-point ()
  "Return the visible part of the current buffer line, including in scrollback."
  (car (emacsvox-terminal--display-content (pos-bol) (pos-eol) nil)))

(defun emacsvox-terminal--rendered-cursor-end (cursor)
  "Return the boundary after the text preceding CURSOR.
An observer working on plain buffer positions needs no conversion."
  (or (emacsvox-terminal--call :cursor-end cursor) (+ 0 cursor)))

(defun emacsvox-terminal--rendered-row-end (begin end)
  "Return the end of the row from BEGIN to END without renderer padding."
  (or (emacsvox-terminal--call :row-end begin end) end))

(defun emacsvox-terminal--visible-output (begin end room)
  "Return (TEXT . TRUNCATED) for at most ROOM visible characters in BEGIN..END.
Check soft breaks at buffer positions before removing wide glyph padding.
A piece of ordinary output stays within one row.  Prompts can span rows."
  (save-excursion
    (goto-char begin)
    (let ((length 0) pieces)
      (while (and (< (point) end) (< length room))
        (let* ((start (point))
               ;; Allow a padding cell per double-width character without
               ;; copying an unbounded prompt or an oversized terminal row.
               (bound (min end (+ start (* 2 (- room length)))))
               (newline (search-forward "\n" bound 'move))
               (limit (if newline (1- newline) (point)))
               (stop (emacsvox-terminal--rendered-row-end start limit))
               (piece (car (emacsvox-terminal--display-content start stop nil))))
          (when (and newline (not (emacsvox-terminal--output-wrap-p limit nil)))
            (setq piece (concat piece "\n")))
          (push piece pieces)
          (cl-incf length (length piece))))
      (let ((text (apply #'concat (nreverse pieces))))
        (cons (if (> length room) (substring text 0 room) text)
              (or (> length room) (< (point) end)))))))

(defun emacsvox-terminal--output-wrap-p (newline width)
  "Does NEWLINE mark a soft wrap at WIDTH in this terminal?"
  (emacsvox-terminal--call :wrap newline width))

(defun emacsvox-terminal--forward-output-line (limit width)
  "Move past one hard line break by LIMIT, ignoring soft wraps at WIDTH.
Return non-nil if a complete line was found."
  (cl-loop while (and (< (point) limit) (search-forward "\n" limit t))
           unless (emacsvox-terminal--output-wrap-p (1- (point)) width)
           return t))

(defun emacsvox-terminal--cursor-coordinates (cursor beginning end)
  "Return zero-based cursor coordinates for CURSOR in BEGINNING..END."
  (when (and cursor (<= beginning cursor) (<= cursor end))
    (save-excursion
      (save-restriction
        (narrow-to-region beginning end)
        (goto-char cursor)
        (cons (1- (line-number-at-pos cursor)) (current-column))))))

(defun emacsvox-terminal--snapshot
    (beginning end cursor coordinates size shape alternate title status
               &optional past-margin)
  "Capture visible BEGINNING through END in the shared terminal format.
CURSOR is a buffer position.  COORDINATES are zero-based row and column,
SIZE is columns and rows.  Preserve cursor SHAPE, ALTERNATE, TITLE, prompt
STATUS and whether the cursor is PAST-MARGIN without retaining markers."
  (let* ((content (emacsvox-terminal--display-content beginning end cursor))
         (text (car content)))
    (list :generation emacsvox-terminal--generation
          :style-version emacsvox-terminal--style-signature-version
          :display-beginning beginning
          :display-end end
          :text text
          :rows (emacsvox-terminal--split-screen-rows text)
          :styles (nth 1 content)
          :cursor-offset (nth 2 content)
          :cursor-past-margin past-margin
          :cursor-row (car coordinates)
          :cursor-column (cdr coordinates)
          :cursor-type shape
          :size (cons (car size) (cdr size))
          :alternate-screen alternate
          :prompt-status status
          :prompt-result-serial emacsvox-terminal--prompt-result-serial
          :title (emacsvox-terminal--sanitize-metadata-value title)
          :cwd (emacsvox-terminal--sanitize-metadata-value default-directory))))

(defun emacsvox-terminal--review-only-reason (view)
  "Return the missing evidence that prevents automatic reading of VIEW.
An ordinary stream of output does not require a visible cursor.
The absence of concealment support alone cannot identify hidden cells."
  (let ((kind (emacsvox-terminal--screen-kind view)))
    (cond
     ((eq (emacsvox-terminal--capability :protected-input) 'unknown) 'protection-unknown)
     ((eq (emacsvox-terminal--capability :redraw) 'unknown) 'redraw-unknown)
     ((eq kind 'unknown) 'screen-unknown)
     ((and (eq kind 'alternate) (eq (plist-get view :cursor-type) :unknown))
      'cursor-unknown))))

(defun emacsvox-terminal--capture-screen ()
  "Capture a data-only view with the evidence available at this redraw.
Do not turn an emulator's default cursor shape into proof of visibility."
  (when-let* (((not (emacsvox-terminal--observation-hold)))
              (view (emacsvox-terminal--call :capture)))
    (unless (and (memq (emacsvox-terminal--capability :cursor-visibility) '(reported tracked))
                 (plist-get view :cursor-type))
      (setq view (plist-put (copy-sequence view) :cursor-type :unknown)))
    (setq view (cons :capabilities (cons (emacsvox-terminal--property :capabilities) view)))
    (if-let* ((reason (emacsvox-terminal--review-only-reason view)))
        (cons :review-only (cons reason view))
      view)))

(defvar-local emacsvox-terminal--outer-screen nil
  "Redacted full display for explicit review when automatic speech uses a pane.")

(defvar-local emacsvox-terminal--screen-snapshot nil
  "Active view used to compare consecutive terminal displays.")

(defun emacsvox-terminal--retained-view ()
  "Return the active view for review, excluding the initial comparison grid."
  (unless (plist-get emacsvox-terminal--screen-snapshot :comparison-only)
    emacsvox-terminal--screen-snapshot))

(defun emacsvox-terminal--retained-display ()
  "Return the full captured display even when a pane or control owns input."
  (or emacsvox-terminal--outer-screen (emacsvox-terminal--retained-view)))

(defun emacsvox-terminal--capture-redraw ()
  "Capture a completed redraw, retaining earlier rows if sampling failed.
Never substitute old rows for a pending paint or a protected input row.
Drop the previous control and activity so review cannot follow stale focus."
  (or (emacsvox-terminal--capture-screen)
      (when-let* ((previous (or emacsvox-terminal--outer-screen emacsvox-terminal--screen-snapshot))
                  ((not (emacsvox-terminal--observation-hold))))
        (let ((view (copy-sequence previous)))
          (setq view (plist-put view :mux-control nil)
                view (plist-put view :activity nil))
          (plist-put view :review-only 'display-unavailable)))))

(defun emacsvox-terminal--publish-views (active outer)
  "Publish ACTIVE and its corresponding OUTER display together.
OUTER is nil when the application occupies the full captured display."
  (setq emacsvox-terminal--outer-screen outer
        emacsvox-terminal--screen-snapshot active))

(defun emacsvox-terminal--seed-empty-display (size)
  "Compare the first paint with an empty grid of SIZE.
This lets a program start on the alternate screen without offering
an artificial blank row for review before it draws anything."
  (emacsvox-terminal--publish-views
   (append '(:comparison-only t)
           (emacsvox-terminal--snapshot
            (point-min) (point-min) (point-min) '(0 . 0) size :unknown nil nil nil))
   nil))

(defun emacsvox-terminal--refine-view (property value)
  "Associate PROPERTY and VALUE with the active view, keeping earlier views intact."
  (emacsvox-terminal--publish-views
   (plist-put (copy-sequence emacsvox-terminal--screen-snapshot) property value)
   emacsvox-terminal--outer-screen))

(defvar-local emacsvox-terminal--review-buffer nil
  "Read-only buffer holding this terminal's explicitly frozen screen review.")

(defvar-local emacsvox-terminal--output-review-buffer nil
  "Read-only buffer holding this terminal's frozen command output.")

(defun emacsvox-terminal--review-buffer-for-source (&optional output)
  "Find or create this terminal's screen review or OUTPUT browser."
  (let ((buffer (if output emacsvox-terminal--output-review-buffer emacsvox-terminal--review-buffer)))
    (if (buffer-live-p buffer) buffer
      (let ((new (generate-new-buffer
                  (format "*%s %s: %s*" (emacsvox-terminal--name) (if output "Output" "Review") (buffer-name)))))
        (if output (setq emacsvox-terminal--output-review-buffer new)
          (setq emacsvox-terminal--review-buffer new))))))

(defun emacsvox-terminal--kill-review-buffer (&optional closing)
  "Release and kill this terminal's reviews when its display is discarded.
If CLOSING is already being killed, detach just that review."
  (let (buffers)
    (when (or (not closing) (eq closing emacsvox-terminal--review-buffer))
      (push emacsvox-terminal--review-buffer buffers)
      (setq emacsvox-terminal--review-buffer nil))
    (when (or (not closing) (eq closing emacsvox-terminal--output-review-buffer))
      (push emacsvox-terminal--output-review-buffer buffers)
      (setq emacsvox-terminal--output-review-buffer nil))
    (unless closing
      (dolist (review buffers)
        (when (buffer-live-p review) (kill-buffer review))))))

(provide 'emacsvox-terminal-capture)
;;; emacsvox-terminal-capture.el ends here
