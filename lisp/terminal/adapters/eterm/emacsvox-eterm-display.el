;;; emacsvox-eterm-display.el --- Capture Emacs Term screens  -*- lexical-binding: t; -*-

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

;; Term renders synchronously in its process buffer.  Its process mark
;; follows the application even when point is in scrollback or a draft.
;; Two pieces of terminal state can disappear in the rendering.  Keep
;; the cursor visibility request and mark concealed faces at their source.

;;; Code:

(require 'term)
(require 'emacsvox-terminal-capture)

(defvar term-home-marker)
(defvar term-width)
(defvar term-height)
(defvar emacsvox-eterm-review-p)
(defvar emacsvox-eterm--adapter)

(defvar-local emacsvox-eterm--visibility :unknown
  "Visibility requested by the current child, or :unknown on late attachment.")

(defvar-local emacsvox-eterm--requested-alternate nil
  "Whether the program requested the alternate screen.")

(defvar-local emacsvox-eterm--lower-grid nil
  "Complete terminal rows set aside below the editable input line.")

(defvar-local emacsvox-eterm--redraw-tail nil
  "Rendered cells after a carriage return, valid until the next edit.")

(defun emacsvox-eterm--forget-redraw-tail (&rest _)
  "Release the pending prompt cells as soon as an edit touches them."
  (when emacsvox-eterm--redraw-tail
    (delete-overlay emacsvox-eterm--redraw-tail)
    (setq emacsvox-eterm--redraw-tail nil)))

(defun emacsvox-eterm--forget-lower-grid (&rest _)
  "Drop the saved rows when the grid changes or an edit touches them."
  (when emacsvox-eterm--lower-grid
    (delete-overlay emacsvox-eterm--lower-grid)
    (setq emacsvox-eterm--lower-grid nil)))

(defun emacsvox-eterm--save-controls ()
  "Return the cursor and screen requests that survive a Term mode reset."
  (cons emacsvox-eterm--visibility emacsvox-eterm--requested-alternate))

(defun emacsvox-eterm--reset-display (&optional late controls)
  "Track a new display or restore CONTROLS for the same child.
On LATE attachment without saved controls, cursor visibility is unknown."
  (emacsvox-eterm--forget-lower-grid)
  (emacsvox-eterm--forget-redraw-tail)
  (setq emacsvox-eterm--visibility (if controls (car controls) (if late :unknown :box))
        emacsvox-eterm--requested-alternate
        (if controls (cdr controls) (and (term-using-alternate-sub-buffer) t))))

(defun emacsvox-eterm--observe-controls (chunk)
  "Follow visibility and grid requests in CHUNK and report bells and erasures.
Use Term's parser and its pending prefix.  Emacs 30 drops the private
parameter marker before calling the ANSI handler.  Only a standalone
bell rings.  A recognised title can end with the same byte."
  (let ((prefix term-terminal-undecoded-bytes) events)
    (when (or (string-search "\e" chunk) (string-search "\a" chunk)
              (and prefix (string-search "\e" prefix)))
      (save-match-data
        (let ((bytes (if prefix (concat prefix chunk) chunk)) (offset 0)
              (case-fold-search nil))
          (while (string-match term-control-seq-regexp bytes offset)
            (setq offset (match-end 0))
            (let ((params (match-string 1 bytes))
                  (final (aref bytes (1- offset))))
              (cond
               ((and (eq final ?\a) (= (match-beginning 0) (1- offset)))
                (push 'bell events))
               ((and (eq final ?K) (member params '("" "0" "2")))
                (push 'erase-line events))
               ((and params (memq final '(?h ?l)))
                (let* ((private (string-prefix-p "?" params))
                       (modes (split-string (if private (substring params 1) params) ";")))
                  (when (and private (member "25" modes))
                    (setq emacsvox-eterm--visibility (if (eq final ?h) :box :invisible)))
                  (when (or (member "47" modes)
                            (and private (or (member "1047" modes) (member "1049" modes))))
                    (setq emacsvox-eterm--requested-alternate (eq final ?h)))))
               ((and (eq final ?c) (= (- offset (match-beginning 0)) 2)
                     (eq (aref bytes (- offset 2)) ?\e))
                (emacsvox-eterm--reset-display))))))))
    events))

(defface emacsvox-eterm--concealed '((t nil))
  "Identify concealed Term cells even when both colours are implicit."
  :group 'term)

(defun emacsvox-eterm--mark-concealment (&rest _)
  "Preserve Term's concealment bit on cells written with the current face."
  (when (and term-ansi-current-invisible
             (emacsvox-terminal--attached-p emacsvox-eterm--adapter))
    (push 'emacsvox-eterm--concealed term-current-face)))

(defun emacsvox-eterm--face-trait (face)
  "Interpret a named Term FACE for the shared style reader."
  (pcase face
    ('emacsvox-eterm--concealed 'concealed)
    ('term-bold 'bold)
    ('term-faint 'faint)
    ('term-italic 'italic)
    ('term-underline 'underline)
    ((or 'term-slow-blink 'term-fast-blink) 'blink)))

(defun emacsvox-eterm--owns-buffer-p ()
  "Keep Term review available after the child exits."
  (derived-mode-p 'term-mode))

(defun emacsvox-eterm--cursor ()
  "Return the program cursor, independently of point and review markers."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (marker-position (process-mark process))))

(defun emacsvox-eterm--cursor-end (cursor)
  "Count the last displayed cell when CURSOR is waiting to wrap."
  (if (and term-do-line-wrapping (< cursor (point-max))
           (eql cursor (emacsvox-eterm--cursor)))
      (1+ cursor) cursor))

(defun emacsvox-eterm--alternate-p ()
  "Whether Term is currently displaying its alternate buffer."
  (and (term-using-alternate-sub-buffer) t))

(defun emacsvox-eterm--draft-start ()
  "Return the start of local line input even during pointer review."
  (and (term-in-line-mode) (emacsvox-eterm--cursor)))

(defun emacsvox-eterm--draft-end ()
  "Exclude any displayed rows below Term's editable input."
  (or (and emacsvox-eterm--lower-grid (overlay-start emacsvox-eterm--lower-grid))
      (point-max)))

(defun emacsvox-eterm--join-draft (limit erase)
  "Keep a line ERASE through LIMIT out of the draft Term set aside.
Term inserts a default-face newline to clear the final display row.  Its
process mark stays before that newline, so Return would send it as input."
  (let ((cursor (emacsvox-eterm--cursor))
        (tail emacsvox-eterm--redraw-tail))
    (when (and tail (not (eql (overlay-start tail) (marker-position limit))))
      (emacsvox-eterm--forget-redraw-tail))
    (cond
     ((or (not cursor) (term-in-char-mode) (emacsvox-eterm--alternate-p))
      (emacsvox-eterm--forget-redraw-tail))
     ((and erase (= limit (1+ cursor)) (eq (char-after cursor) ?\n)
           (eq (get-text-property cursor 'font-lock-face) 'default)
           (not (get-text-property cursor 'term-line-wrap)))
      (let ((end (if emacsvox-eterm--redraw-tail (overlay-end tail) limit))
            (inhibit-read-only t) (buffer-undo-list t))
        (emacsvox-eterm--forget-redraw-tail)
        (delete-region cursor end)))
     ;; A carriage return and the erase can come in separate writes.
     ;; Mark only rendered text.  Edits at either edge stay outside.
     ((and (< cursor limit)
           (save-excursion (goto-char cursor) (and (bolp) (<= limit (pos-eol)))))
      (emacsvox-eterm--forget-redraw-tail)
      (let ((cells (make-overlay cursor limit nil t)))
        (overlay-put cells 'modification-hooks '(emacsvox-eterm--forget-redraw-tail))
        (setq emacsvox-eterm--redraw-tail cells))))))

(defun emacsvox-eterm--remember-lower-grid (limit)
  "Track complete rows below the cursor when the program drew through LIMIT.
Term leaves everything after the process mark out of a line-mode write.
A status row can move down with the draft or be drawn again above it.
Keep only a verified set of rows through the bottom of this display."
  (when-let* ((cursor (emacsvox-eterm--cursor))
              ((<= term-home-marker cursor limit))
              ((emacsvox-eterm--alternate-p)))
    (save-excursion
      (save-restriction
        (narrow-to-region term-home-marker limit)
        (goto-char cursor)
        (let ((start (pos-eol)) (row (line-number-at-pos)))
          (when (and (< row term-height) (< start limit)
                     (zerop (forward-line (- term-height row)))
                     (= (line-number-at-pos) term-height))
            (emacsvox-eterm--forget-lower-grid)
            (let ((tail (make-overlay start (pos-eol) nil t)))
              (overlay-put tail 'size (cons term-width term-height))
              (overlay-put tail 'modification-hooks '(emacsvox-eterm--forget-lower-grid))
              (setq emacsvox-eterm--lower-grid tail))))))))

(defun emacsvox-eterm--enter-line (&rest _)
  "Remember visible lower rows before the first local edit."
  (when (and (emacsvox-terminal--attached-p emacsvox-eterm--adapter)
             (term-in-char-mode))
    (emacsvox-eterm--forget-redraw-tail)
    (emacsvox-eterm--remember-lower-grid (point-max))))

(defun emacsvox-eterm--with-lower-grid (view)
  "Complete VIEW with the visible part of the saved rows, omitting the draft."
  (when-let* ((tail emacsvox-eterm--lower-grid)
              ((term-in-line-mode))
              ((eq t (plist-get view :alternate-screen)))
              ((equal (overlay-get tail 'size) (plist-get view :size)))
              (end (overlay-end tail))
              (remaining (- term-height (plist-get view :cursor-row) 1))
              ((> remaining 0)))
    (save-excursion
      (goto-char end)
      (when (and (zerop (forward-line (- 1 remaining)))
                 (> (point) (overlay-start tail))
                 (eq (char-before) ?\n))
        (let* ((content (emacsvox-terminal--display-content (1- (point)) end nil))
               (prefix (plist-get view :text))
               (offset (length prefix))
               (text (concat prefix (car content))))
          (dolist (run (cadr content))
            (cl-incf (car run) offset)
            (cl-incf (cadr run) offset))
          (setf (plist-get view :styles) (append (plist-get view :styles) (cadr content))
                (plist-get view :text) text
                (plist-get view :rows) (emacsvox-terminal--split-screen-rows text))))))
  view)

(defun emacsvox-eterm--row-end (start end)
  "Exclude untouched cursor padding in START..END, preserving actual spaces."
  ;; Term uses the default face for cursor motion and erasure.  Graphic
  ;; runs, including literal spaces, use the Term face or an ANSI face.
  (while (and (< start end) (eq (char-before end) ?\s)
              (eq (get-text-property (1- end) 'font-lock-face) 'default))
    (setq end (1- end)))
  end)

(defun emacsvox-eterm--display-end ()
  "Exclude a local draft and padding after the cursor."
  (or (emacsvox-eterm--draft-start)
      (emacsvox-eterm--row-end (or (emacsvox-eterm--cursor) (point-max)) (point-max))))

(defun emacsvox-eterm--following-p ()
  "Follow a program cursor or editable draft in the selected window."
  (and (not (bound-and-true-p emacsvox-eterm-review-p))
       (if emacsvox-terminal--exit-follow-window
           (eq emacsvox-terminal--exit-follow-window (selected-window))
         (when-let* ((cursor (emacsvox-eterm--cursor)))
           (let ((position (window-point (selected-window))))
             (or (= position cursor) (and (term-in-line-mode) (> position cursor))))))))

(defun emacsvox-eterm--mark-wrap (column)
  "Remember the soft break when Term returns to COLUMN zero after a wrap.
If one write fills the margin exactly, Term moves down at the start of
the next graphic run.  It omits its usual wrap property.  Use an
overlay so Term's buffer and copy behaviour stay unchanged."
  (when (and term-do-line-wrapping (zerop column)
             (emacsvox-terminal--attached-p emacsvox-eterm--adapter)
             ;; A scrollback trim moves the process mark but leaves the
             ;; integer saved at the margin before the trim unchanged.
             (or (= (pos-bol) (+ 2 term-do-line-wrapping))
                 (eql (- (pos-bol) 2) (emacsvox-eterm--cursor)))
             (eq (char-before (pos-bol)) ?\n))
    (let ((break (make-overlay (1- (pos-bol)) (pos-bol) nil t)))
      (overlay-put break 'emacsvox-eterm--wrapped t)
      (overlay-put break 'evaporate t))))

(defun emacsvox-eterm--wrap-p (newline width)
  "Check the soft wrap at NEWLINE, verifying WIDTH when supplied."
  (and (or (get-text-property newline 'term-line-wrap)
           (get-char-property newline 'emacsvox-eterm--wrapped))
       (or (null width)
           (save-excursion (goto-char newline) (>= (current-column) width)))))

(defun emacsvox-eterm--highlight (position)
  "Return the rendered face and any speech personality at POSITION."
  (cons (plist-get (emacsvox-terminal--style-at position) :face)
        (get-char-property position 'personality)))

(defun emacsvox-eterm--color-change (start count)
  "Find the change in live highlighting COUNT steps from START.
A negative COUNT searches backwards.  Ignore line breaks and changes
to properties unrelated to highlighting."
  (let* ((first (max (point-min) term-home-marker))
         (end (min (point-max) (emacsvox-eterm--display-end)))
         (step (if (< count 0)
                   #'previous-char-property-change
                 #'next-char-property-change))
         (limit (if (< count 0) first end))
         (left (abs count))
         (position start))
    (when (and position (<= first position end))
      (save-excursion
        (while (and (> left 0) (/= position limit))
          (setq position (funcall step position limit))
          (when (and (/= position limit) (not (eq (char-after position) ?\n)))
            (goto-char position)
            (skip-chars-backward "\n" first)
            (when (and (> (point) first)
                       (not (equal (emacsvox-eterm--highlight (1- (point)))
                                   (emacsvox-eterm--highlight position))))
              (setq left (1- left))))))
      (and (zerop left) position))))


(defun emacsvox-eterm--paste-bounds ()
  "Provide paste bounds only at the end of the rendered display."
  (when-let* ((cursor (emacsvox-eterm--cursor))
              ((= cursor (emacsvox-eterm--display-end))))
    (list (point-min) (marker-position term-home-marker) cursor)))

(defun emacsvox-eterm--capture ()
  "Capture the current grid, omitting scrollback and unsent text.
A program can request an alternate display that Term cannot render.
Leave automatic interpretation suspended until the grids agree again."
  (when-let* ((cursor (emacsvox-eterm--cursor))
              (start (marker-position term-home-marker))
              (limit (emacsvox-eterm--display-end))
              ;; Erasing through the right edge can add a row terminator
              ;; without moving the cursor or creating another visible row.
              (last (if (and (< cursor limit) (eq (char-before limit) ?\n))
                        (1- limit) limit))
              (end (emacsvox-eterm--row-end cursor last))
              ((<= start cursor end)))
    (let ((alternate (emacsvox-eterm--alternate-p)))
      (emacsvox-eterm--with-lower-grid
       (emacsvox-terminal--snapshot
        start end cursor (emacsvox-terminal--cursor-coordinates cursor start end)
        (cons term-width term-height) emacsvox-eterm--visibility
        (if (eq alternate emacsvox-eterm--requested-alternate) alternate :unknown)
        nil nil (and term-do-line-wrapping t))))))

(defconst emacsvox-eterm--adapter
  '(:name "Term" :owns-buffer emacsvox-eterm--owns-buffer-p :live emacsvox-eterm--cursor
    :capabilities (:cursor-visibility tracked :alternate-screen reported
                   :concealment colours :protected-input explicit :redraw completed)
    :cursor emacsvox-eterm--cursor :cursor-end emacsvox-eterm--cursor-end
    :following emacsvox-eterm--following-p :row-end emacsvox-eterm--row-end
    :alternate emacsvox-eterm--alternate-p :capture emacsvox-eterm--capture
    :wrap emacsvox-eterm--wrap-p :display-end emacsvox-eterm--display-end
    :draft-start emacsvox-eterm--draft-start :draft-end emacsvox-eterm--draft-end
    :paste-bounds emacsvox-eterm--paste-bounds
    :plain-face term :face-trait emacsvox-eterm--face-trait)
  "Operations implemented by Emacs Term for the shared terminal reader.")

(defun emacsvox-eterm--install-display ()
  "Observe concealed cells, wrapping and the rows below a Term draft."
  (advice-add 'term--handle-colors-list :after #'emacsvox-eterm--mark-concealment)
  (advice-add 'term-move-to-column :before #'emacsvox-eterm--mark-wrap)
  (advice-add 'term-line-mode :before #'emacsvox-eterm--enter-line)
  (advice-add 'term-char-mode :after #'emacsvox-eterm--forget-lower-grid))

(provide 'emacsvox-eterm-display)
;;; emacsvox-eterm-display.el ends here
