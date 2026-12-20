;;; emacsvox-eat-capture.el --- Capture and retain EAT displays  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eat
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

;; Read terminal accessors and rendered buffer properties here.  Layout
;; and application readers only need redacted displays.

;;; Code:

(require 'emacsvox-eat-session)
(require 'emacsvox-eat-layout)
(eval-when-compile (require 'cl-lib))

(defvar eat-terminal)
(declare-function eat-term-live-p "eat" (object))
(declare-function eat-term-display-beginning "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-in-alternative-display-p "eat" (terminal))
(declare-function eat-term-size "eat" (terminal))
(declare-function eat-term-title "eat" (terminal))
(declare-function eat-term-cursor-type "eat" (terminal))

(defconst emacsvox-eat--face-attributes
  '(:foreground :background :weight :slant :underline :strike-through
    :inverse-video :overline :box)
  "Rendered face attributes retained in terminal style snapshots.")

(defconst emacsvox-eat--style-signature-version 1
  "Version of normalized style signatures stored in EAT snapshots.")

(defconst emacsvox-eat--style-trait-order
  '(bold faint italic underline blink crossed-out inverse-like concealed
    foreground-color background-color alternate-font overline boxed
    mouse-highlight interactive)
  "Stable order of semantic traits in normalized EAT style signatures.")

(defvar-local emacsvox-eat--prompt-result-serial 0
  "Number of shell results followed by a complete prompt in this session.")

(defconst emacsvox-eat--prompt-status-faces
  '((eat-shell-prompt-annotation-running . running)
    (eat-shell-prompt-annotation-success . success)
    (eat-shell-prompt-annotation-failure . failure))
  "Public EAT prompt annotation faces and their semantic status.")

(defun emacsvox-eat--normalize-face-value (value)
  "Return a stable, data-only terminal style signature for face VALUE."
  (let (faces attributes)
    (cl-labels
        ((walk
          (item)
          (cond
           ((and (symbolp item) (facep item))
            (unless (eq item 'eat-term-font-0) (push item faces)))
           ((and (stringp item) (facep item))
            (when-let* ((face (intern-soft item))
                        ((not (eq face 'eat-term-font-0))))
              (push face faces)))
           ((and (proper-list-p item) (keywordp (car item)))
            (walk (plist-get item :inherit))
            (dolist (attribute emacsvox-eat--face-attributes)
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

(defun emacsvox-eat--same-color-p (first second)
  "Return non-nil when FIRST and SECOND name the same displayed colour."
  (and (stringp first) (stringp second)
       (or (equal first second)
           (when-let* ((rgb (color-values first)))
             (equal rgb (color-values second))))))

(defun emacsvox-eat--style-traits (face mouse-face interactive-p)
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
      (pcase (or (alist-get named-face (plist-get emacsvox-terminal--adapter :face-aliases))
                 named-face)
        ((or 'bold 'eat-term-bold) (push 'bold traits))
        ('eat-term-faint (push 'faint traits))
        ((or 'italic 'eat-term-italic) (push 'italic traits))
        ((or 'eat-term-slow-blink 'eat-term-fast-blink)
         (push 'blink traits))
        ((and (pred symbolp) name)
         (when (string-match-p
                "\\`eat-term-font-[1-9][0-9]*\\'" (symbol-name name))
           (push 'alternate-font traits)))))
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
               (emacsvox-eat--same-color-p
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
                emacsvox-eat--style-trait-order)))

(defun emacsvox-eat--style-at (position)
  "Return normalized terminal style facts at buffer POSITION."
  (let ((face
         (emacsvox-eat--normalize-face-value
          (list
           (get-char-property position 'face)
           (get-char-property position 'font-lock-face))))
        (mouse-face
         (emacsvox-eat--normalize-face-value
          (get-char-property position 'mouse-face)))
        (interactive-p
         (or
          (get-char-property position 'keymap)
          (get-char-property position 'help-echo))))
    (let ((traits
           (emacsvox-eat--style-traits face mouse-face interactive-p)))
      (when (or face mouse-face interactive-p traits)
        (append
         (when face (list :face face))
         (when mouse-face (list :mouse-face mouse-face))
         (when interactive-p (list :interactive t))
         (when traits (list :traits traits)))))))

(defun emacsvox-eat--style-runs (beginning end)
  "Return non-default style runs between BEGINNING and END.
Run bounds are offsets from BEGINNING."
  (let ((position beginning)
        runs)
    (while (< position end)
      (let* ((next
              (min
               end
               (or (next-char-property-change position end) end)))
             (style (emacsvox-eat--style-at position)))
        (when style
          (push
           (list (- position beginning) (- next beginning) style)
           runs))
        (setq position next)))
    (nreverse runs)))

(defun emacsvox-eat--redact-concealed-text (text styles)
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

(defun emacsvox-eat--display-content (beginning end cursor)
  "Return visible text, style runs and CURSOR offset for BEGINNING through END.
EAT pads wide glyphs with invisible spaces in its buffer.  Removing that
padding keeps string widths aligned with the rendered terminal columns."
  (let* ((styles (emacsvox-eat--style-runs beginning end))
         (text (emacsvox-eat--redact-concealed-text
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

(defun emacsvox-eat--rendered-cursor-end (cursor)
  "Return the buffer position after the text preceding CURSOR.
Only EAT uses an integer for a pending wrap on the last cell."
  (cond ((markerp cursor) (marker-position cursor))
        (emacsvox-terminal--adapter cursor)
        (t (1+ cursor))))

(defun emacsvox-eat--visible-output (begin end room)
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
               (limit (min end (+ start (* 2 (- room length)))))
               (newline (search-forward "\n" limit 'move))
               (stop (if (and newline (emacsvox-eat--output-wrap-p (1- newline) nil))
                         (1- newline) (point)))
               (piece (car (emacsvox-eat--display-content start stop nil))))
          (push piece pieces)
          (cl-incf length (length piece))))
      (let ((text (apply #'concat (nreverse pieces))))
        (cons (if (> length room) (substring text 0 room) text)
              (or (> length room) (< (point) end)))))))

(defun emacsvox-eat--output-wrap-p (newline width)
  "Does NEWLINE mark a soft wrap at WIDTH in this terminal?"
  (if emacsvox-terminal--adapter
      (funcall (plist-get emacsvox-terminal--adapter :wrap) newline width)
    (emacsvox-eat--wrap-p newline width)))

(defun emacsvox-eat--wrap-p (newline width)
  "Return non-nil when the rendered row at NEWLINE wrapped at WIDTH.
EAT can retain an old wrap property when a menu erases and rewrites a
shorter row. Its rendered buffer uses one position per terminal cell."
  (and (get-text-property newline 'eat--t-wrap-line)
       (or (null width)
           (save-excursion
             (goto-char newline)
             ;; EAT marks existing text as a field between updates.  The
             ;; newly appended part alone can be shorter than the row.
             (let ((room (- width (- newline (pos-bol)))))
               (or (<= room 0)
                   ;; EAT wraps early if the next glyph cannot fit. The
                   ;; invisible leading cells carry its full display width.
                   (and (< (1+ newline) (point-max))
                        (get-text-property (1+ newline) 'invisible)
                        (> (or (get-text-property (1+ newline) 'eat--t-char-width) 1)
                           room))))))))

(defun emacsvox-eat--forward-output-line (limit width)
  "Move past one hard line break by LIMIT, ignoring soft wraps at WIDTH.
Return non-nil if a complete line was found."
  (cl-loop while (and (< (point) limit) (search-forward "\n" limit t))
           unless (emacsvox-eat--output-wrap-p (1- (point)) width)
           return t))

(defun emacsvox-eat--cursor-coordinates (cursor beginning end)
  "Return zero-based cursor coordinates for CURSOR in BEGINNING..END."
  (when (and cursor (<= beginning cursor) (<= cursor end))
    (save-restriction
      (narrow-to-region beginning end)
      (save-excursion
        (goto-char cursor)
        (cons (1- (line-number-at-pos cursor)) (current-column))))))

(defun emacsvox-eat--prompt-status-in-display (value &optional depth)
  "Return an EAT prompt status represented inside display VALUE.
DEPTH bounds traversal of standard face, string-property, list, and vector
display data.  Only EAT's public prompt annotation faces are recognized."
  (let ((depth (or depth 0)))
    (when (< depth 8)
      (cond
       ((symbolp value)
        (alist-get value emacsvox-eat--prompt-status-faces))
       ((stringp value)
        (let ((position 0)
              (length (length value))
              status)
          (while (and (< position length) (null status))
            (setq status
                  (or
                   (emacsvox-eat--prompt-status-in-display
                    (get-text-property position 'face value) (1+ depth))
                   (emacsvox-eat--prompt-status-in-display
                    (get-text-property position 'font-lock-face value)
                    (1+ depth))
                   (emacsvox-eat--prompt-status-in-display
                    (get-text-property position 'display value) (1+ depth))))
            (setq position
                  (or (next-property-change position value length)
                      length)))
          status))
       ((consp value)
        (or
         (emacsvox-eat--prompt-status-in-display (car value) (1+ depth))
         (emacsvox-eat--prompt-status-in-display (cdr value) (1+ depth))))
       ((vectorp value)
        (seq-some
         (lambda (item)
           (emacsvox-eat--prompt-status-in-display item (1+ depth)))
         value))))))

(defun emacsvox-eat--capture-prompt-status
    (beginning end cursor alternate-screen-p)
  "Return the latest public EAT prompt status in BEGINNING through END.
CURSOR bounds the search to annotations at or before the terminal cursor.
No main-screen prompt annotation is inferred on ALTERNATE-SCREEN-P."
  (unless alternate-screen-p
    (let ((limit (or cursor end))
          best-position
          best-status)
      (dolist (overlay (overlays-in beginning end))
        (when-let* ((position (overlay-start overlay))
                    ((<= beginning position limit))
                    (status
                     (emacsvox-eat--prompt-status-in-display
                      (overlay-get overlay 'before-string))))
          (when (or (null best-position) (>= position best-position))
            (setq best-position position
                  best-status status))))
      best-status)))

(defun emacsvox-terminal--snapshot
    (beginning end cursor coordinates size shape alternate title status
               &optional past-margin)
  "Capture visible BEGINNING through END in the shared terminal format.
CURSOR is a buffer position.  COORDINATES are zero-based row and column,
SIZE is columns and rows.  Preserve cursor SHAPE, ALTERNATE, TITLE, prompt
STATUS and whether the cursor is PAST-MARGIN without retaining markers."
  (let* ((content (emacsvox-eat--display-content beginning end cursor))
         (text (car content)))
    (list :generation emacsvox-eat--generation
          :style-version emacsvox-eat--style-signature-version
          :display-beginning beginning
          :display-end end
          :text text
          :rows (emacsvox-eat--split-screen-rows text)
          :styles (nth 1 content)
          :cursor-offset (nth 2 content)
          :cursor-past-margin past-margin
          :cursor-row (car coordinates)
          :cursor-column (cdr coordinates)
          :cursor-type shape
          :size (cons (car size) (cdr size))
          :alternate-screen alternate
          :prompt-status status
          :prompt-result-serial emacsvox-eat--prompt-result-serial
          :title (emacsvox-eat--sanitize-metadata-value title)
          :cwd (emacsvox-eat--sanitize-metadata-value default-directory))))

(defun emacsvox-eat--capture-screen ()
  "Capture a data-only view through the current terminal adapter."
  (if emacsvox-terminal--adapter
      (funcall (plist-get emacsvox-terminal--adapter :capture))
    (emacsvox-eat--capture-display)))

(defun emacsvox-eat--capture-display ()
  "Read the rendered EAT display through public terminal accessors."
  (when (and eat-terminal (eat-term-live-p eat-terminal))
    (let* ((beginning
            (marker-position (eat-term-display-beginning eat-terminal)))
           (end (marker-position (eat-term-end eat-terminal)))
           (cursor-marker (eat-term-display-cursor eat-terminal))
           ;; EAT returns an integer when its logical cursor is past the
           ;; right margin, and a marker at other positions.
           (cursor (and cursor-marker (+ 0 cursor-marker)))
           (alternate-screen
            (not (null (eat-term-in-alternative-display-p eat-terminal))))
           (size (eat-term-size eat-terminal)))
      (emacsvox-terminal--snapshot
       beginning end cursor
       (emacsvox-eat--cursor-coordinates cursor beginning end)
       size (eat-term-cursor-type eat-terminal) alternate-screen
       (eat-term-title eat-terminal)
       (emacsvox-eat--capture-prompt-status beginning end cursor alternate-screen)
       (integerp cursor-marker)))))

(defvar-local emacsvox-eat--outer-screen nil
  "Redacted full display for explicit review when automatic speech uses a pane.")

(defvar-local emacsvox-eat--screen-snapshot nil
  "Most recent public-API snapshot of the visible EAT screen.")

(defun emacsvox-eat--publish-views (active outer)
  "Publish ACTIVE and its corresponding OUTER display together for review.
OUTER is nil when the application occupies the full captured display."
  (setq emacsvox-eat--outer-screen outer
        emacsvox-eat--screen-snapshot active))

(defun emacsvox-eat--refine-view (property value)
  "Associate PROPERTY and VALUE with the active view, keeping earlier views intact."
  (emacsvox-eat--publish-views
   (plist-put (copy-sequence emacsvox-eat--screen-snapshot) property value)
   emacsvox-eat--outer-screen))

(defun emacsvox-eat--capture-view ()
  "Return the current active view without replacing retained review data."
  (plist-get (emacsvox-eat--layout-views (emacsvox-eat--capture-screen)) :active))

(defvar-local emacsvox-eat--review-buffer nil
  "Read-only buffer holding this terminal's explicitly frozen screen review.")

(defun emacsvox-eat--review-buffer-for-source ()
  "Find or create the frozen review belonging to this terminal."
  (unless (buffer-live-p emacsvox-eat--review-buffer)
    (setq emacsvox-eat--review-buffer
          (generate-new-buffer (format "*%s Review: %s*" (emacsvox-terminal--name) (buffer-name)))))
  emacsvox-eat--review-buffer)

(defun emacsvox-eat--kill-review-buffer (&optional closing)
  "Release and kill this terminal's review when its display is discarded.
If CLOSING is already being killed, detach just that review."
  (when (or (not closing) (eq closing emacsvox-eat--review-buffer))
    (let ((review emacsvox-eat--review-buffer))
      (setq emacsvox-eat--review-buffer nil)
      (when (and (not closing) (buffer-live-p review)) (kill-buffer review)))))

(provide 'emacsvox-eat-capture)
;;; emacsvox-eat-capture.el ends here
