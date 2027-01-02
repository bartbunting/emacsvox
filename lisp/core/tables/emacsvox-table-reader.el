;;; emacsvox-table-reader.el --- Shared logical table reading  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop tables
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

;; Register adapters and run table commands in the current buffer.  Adapters
;; supply complete cell values, source positions and native Aural feedback.
;; The cells and speech libraries can also serve callers without reader keys.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'emacsvox-aural-source)
(require 'emacsvox-input-protection)
(require 'emacsvox-table-cells)
(require 'emacsvox-table-preferences)
(require 'emacsvox-table-speech)

(defun emacsvox-table-reader--copy-span (start end)
  "Keep the original value and its speech marks from START to END.
A table browser copy includes the whole logical value, even when
narrowing limits what you can review."
  (save-restriction
    (unless (<= (point-min) start end (point-max)) (widen))
    (emacsvox--filter-kill
     start end
     (lambda () (emacsvox--plain-yank-choice (buffer-substring start end))))))

(defun emacsvox-table-reader--plain-cell (cell row column data)
  "Get plain DATA for copying ROW and COLUMN in CELL, keeping voices and marks."
  (let* ((capture (plist-get cell :source-value))
         (clean (plist-get cell :source-clean))
         (span (and clean (nth column (aref (plist-get cell :source-spans) row)))))
    (cond
     (capture (funcall capture cell row column data 'copy))
     (span
      (save-match-data
        ;; Keep original values and marks through markup removal.
        (funcall clean
                 (string-trim
                  (emacsvox-table-reader--copy-span (car span) (cdr span))))))
     (t (emacsvox--plain-yank-choice (string-trim (or data "")))))))

(defun emacsvox-table-reader--exit-destination (region direction)
  "Return a useful point outside table REGION in DIRECTION."
  (pcase direction
    ('backward
     (when (> (car region) (point-min))
       (save-excursion
         (goto-char (car region))
         (backward-char 1)
         (skip-chars-backward " \t\n\r")
         (beginning-of-line)
         (back-to-indentation)
         (point))))
    ('forward
     (when (< (cdr region) (point-max))
       (save-excursion
         (goto-char (cdr region))
         (skip-chars-forward " \t\n\r")
         (back-to-indentation)
         (point))))))

(defun emacsvox-table-reader--copy-text (cell object)
  "Return plain logical CELL, row or column text for OBJECT."
  (let ((row (plist-get cell :row-index))
        (column (plist-get cell :column-index))
        (rows (plist-get cell :rows)))
    (pcase object
      ('cell (emacsvox-table-reader--plain-cell cell row column (plist-get cell :data)))
      ('row
       (string-join
        (cl-loop for data in (nth row rows) for index from 0
                 collect (emacsvox-table-reader--plain-cell cell row index data))
        "\t"))
      ('column
       (string-join
        (cl-loop for items in rows for index from 0
                 collect (emacsvox-table-reader--plain-cell
                          cell index column (nth column items)))
        "\n")))))

(defvar-local emacsvox-table-reader-mode nil
  "Non-nil during explicit table reading.")

(defvar emacsvox-table-reader--adapters nil
  "Alist of (MAJOR-MODE SNAPSHOT SUBMIT [KEYMAP LIFECYCLE]) adapters.
LIFECYCLE may supply :enter and :toggle callbacks for host-owned contexts.
SNAPSHOT returns a fresh cell plist at point, or nil outside a supported table.
SUBMIT accepts text, occasion, presentation and icon.  Adapters retain their
mode's registered Aural facts.  Optional KEYMAP preserves application actions
inside the reading context.  No adapter may edit the source to read it.")

(defvar-local emacsvox-table-reader--adapter nil
  "Adapter selected when explicit reading begins.")
(defvar-local emacsvox-table-reader--entry-enabled nil
  "Offer conditional arrow entry in buffers using the shared reading keys.")
(defvar-local emacsvox-table-reader--region nil
  "Markers delimiting the table in the current reading context.")
(defvar-local emacsvox-table-reader--map-override nil
  "Owned entry in `minor-mode-overriding-map-alist' during reading.")
(defvar-local emacsvox-table-reader--source-visit nil
  "Bounds of an editable source table that can be tracked through edits.")
(defvar-local emacsvox-table-reader--suspended nil
  "Table bounds after quitting or editing, or t without stable bounds.
Resume on explicit entry or when navigation ends the current visit.")

(defvar emacsvox-table-reader--presentation-cell nil
  "Logical cell already selected for the current adapter submission.")

(defvar emacsvox-table-reader--entering nil
  "Non-nil while the first arrow's feedback should announce reader entry.")

(defun emacsvox-table-reader--entry-filter (command)
  "Offer COMMAND only at a supported source table outside reading mode.
Returning nil lets Emacs resolve the existing binding in lower keymaps."
  (when (and emacsvox-table-reader--entry-enabled
             (not emacsvox-table-reader-mode)
             (save-excursion
               (save-match-data (emacsvox-table-reader--snapshot))))
    command))

(defun emacsvox-table-reader--enter-and-move (rows columns)
  "Enter reading and move by ROWS and COLUMNS with one spoken result."
  (let ((cell (emacsvox-table-reader--cell))
        (origin (point)))
    (emacsvox-table-reader--enter cell t)
    ;; Keep boundary and zero-count behaviour relative to the original point.
    (goto-char origin)
    (let ((emacsvox-table-reader--entering t))
      (emacsvox-table-reader--move rows columns t 'stop))))

(defun emacsvox-table-reader--enter-next-row (count)
  "Enter table reading and move COUNT rows down."
  (interactive "p")
  (emacsvox-table-reader--enter-and-move count 0))
(defun emacsvox-table-reader--enter-previous-row (count)
  "Enter table reading and move COUNT rows up."
  (interactive "p")
  (emacsvox-table-reader--enter-and-move (- count) 0))
(defun emacsvox-table-reader--enter-next-column (count)
  "Enter table reading and move COUNT columns right."
  (interactive "p")
  (emacsvox-table-reader--enter-and-move 0 count))
(defun emacsvox-table-reader--enter-previous-column (count)
  "Enter table reading and move COUNT columns left."
  (interactive "p")
  (emacsvox-table-reader--enter-and-move 0 (- count)))

(defvar emacsvox-table-reader--entry-map
  (let ((map (make-sparse-keymap)))
    (dolist (binding '(("C-M-<up>" . emacsvox-table-reader--enter-previous-row)
                       ("C-M-<down>" . emacsvox-table-reader--enter-next-row)
                       ("C-M-<left>" . emacsvox-table-reader--enter-previous-column)
                       ("C-M-<right>" . emacsvox-table-reader--enter-next-column)))
      (define-key map (kbd (car binding))
                  `(menu-item "Table reading" ,(cdr binding)
                              :filter emacsvox-table-reader--entry-filter)))
    map)
  "Conditional arrow bindings that preserve the underlying maps elsewhere.")

(defun emacsvox-table-reader--adapter (&optional noerror)
  "Return the current mode's adapter or, with NOERROR, nil if unsupported."
  (or (seq-find (lambda (entry) (derived-mode-p (car entry)))
                emacsvox-table-reader--adapters)
      (unless noerror (user-error "No table reader for %s" mode-name))))

(defvar-local emacsvox-table-reader--source-cache nil
  "One source table's immutable logical data and its validity key.
Rendered adapters retain their own mapping and are never cached here.")

(defun emacsvox-table-reader--forget-source-cache (&rest _)
  "Release source table data after an edit."
  (setq emacsvox-table-reader--source-cache nil))

(defun emacsvox-table-reader--source-key (parser cell)
  "Include the setting that affects CELL boundaries in the PARSER cache key."
  (list (buffer-modified-tick) (point-min) (point-max) major-mode
        (when-let* ((option (plist-get cell :source-option)))
          (and (boundp option) (symbol-value option)))
        (indirect-function parser)
        (symbol-function 'emacsvox-table-reader--source-cell)))

(defun emacsvox-table-reader--snapshot ()
  "Get current cell data, reusing an unchanged source table's logical values."
  (let* ((parser (nth 1 (or emacsvox-table-reader--adapter
                            (emacsvox-table-reader--adapter))))
         (cached (cdr emacsvox-table-reader--source-cache))
         (region (plist-get cached :region)))
    (if (and region (<= (car region) (point)) (< (point) (cdr region))
             (equal (car emacsvox-table-reader--source-cache)
                    (emacsvox-table-reader--source-key parser cached)))
        (emacsvox-table-reader--source-cell-at-point cached)
      (setq emacsvox-table-reader--source-cache nil)
      (let ((cell (funcall parser)))
        (when (plist-get cell :source-lines)
          ;; Capture after parsing: syntax/fontification may change properties.
          (setq emacsvox-table-reader--source-cache
                (cons (emacsvox-table-reader--source-key parser cell) cell))
          (add-hook 'after-change-functions
                    #'emacsvox-table-reader--forget-source-cache nil t))
        cell))))

(defun emacsvox-table-reader--cell ()
  "Return the current cell or reject navigation outside a supported table."
  (or (emacsvox-table-reader--snapshot)
      (user-error "Not in a supported table")))

(declare-function emacsvox-aural-submit "emacsvox-aural-submission")
(declare-function emacsvox-aural-submit-actions "emacsvox-aural-submission")
(declare-function emacsvox-aural-compatibility-icon "emacsvox-aural-submission")

(defun emacsvox-table-reader--submit-source
    (text module facts occasion icon &optional lane)
  "Present table TEXT for MODULE under FACTS and OCCASION with ICON on LANE.
Indicate a fold only if it survived title selection and formatting."
  (let* ((folded (text-property-not-all 0 (length text) 'emacsvox-aural--folded nil text))
         (cues (delq nil (list icon (and folded (not (eq emacsvox-folded-content-feedback 'speech))
                                         'ellipses))))
         (args (list :module module :occasion occasion :lane lane
                     :facts (if folded
                                (emacsvox-aural-merge-facts
                                 facts '(:states (folded) :visibility folded))
                              facts)
                     :compatibility-actions (mapcar #'emacsvox-aural-compatibility-icon cues))))
    (if (string-blank-p text)
        (apply #'emacsvox-aural-submit-actions args)
      (apply #'emacsvox-aural-submit text args))))

(defun emacsvox-table-reader--submit (text occasion presentation icon &optional cell)
  "Submit TEXT, OCCASION, PRESENTATION and ICON with the selected CELL's facts."
  (let ((emacsvox-table-reader--presentation-cell cell))
    (funcall (nth 2 (or emacsvox-table-reader--adapter
                        (emacsvox-table-reader--adapter)))
             (if emacsvox-table-reader--entering
                 (concat "Table reading. " text)
               text)
             occasion presentation icon)))

(defun emacsvox-table-reader--release ()
  "Release the reading context without speech or source changes."
  (setq emacsvox-table-reader-mode nil
        emacsvox-table-reader--adapter nil
        emacsvox-table-reader--last-titles nil)
  (when emacsvox-table-reader--map-override
    (setq minor-mode-overriding-map-alist
          (delq emacsvox-table-reader--map-override
                minor-mode-overriding-map-alist)
          emacsvox-table-reader--map-override nil))
  (mapc (lambda (marker) (set-marker marker nil)) emacsvox-table-reader--region)
  (setq emacsvox-table-reader--region nil
        emacsvox-table-reader--source-visit nil)
  (remove-hook 'post-command-hook #'emacsvox-table-reader--post-command t)
  (remove-hook 'after-change-functions #'emacsvox-table-reader--after-change t)
  (remove-hook 'change-major-mode-hook #'emacsvox-table-reader--release t)
  (remove-hook 'kill-buffer-hook #'emacsvox-table-reader--release t)
  (force-mode-line-update))

(defun emacsvox-table-reader--leave ()
  "Leave explicit reading and announce restoration of ordinary mode keys."
  (emacsvox-table-reader--after-change)
  (emacsvox-table-reader--submit
   "Table reading off." 'navigation 'context 'close-object))

(defun emacsvox-table-reader--after-change (&rest _)
  "End reading after a source edit; let the editing command give feedback."
  (setq emacsvox-table-reader--suspended (or emacsvox-table-reader--source-visit t))
  (emacsvox-table-reader--release))

(defvar-local emacsvox-table-reader--command-tick nil
  "Text revision before the last command in this reader's buffer.")

(defun emacsvox-table-reader--before-command ()
  "Remember the text revision before a command, without parsing tables."
  (setq emacsvox-table-reader--command-tick (buffer-chars-modified-tick)))

(defun emacsvox-table-reader--automatic-entry ()
  "Enter source tables according to their policy after deliberate navigation."
  (when (and emacsvox-table-reader--entry-enabled
             (not emacsvox-table-reader-mode)
             (or (null emacsvox-table-reader--command-tick)
                 (= emacsvox-table-reader--command-tick (buffer-chars-modified-tick)))
             (not (bound-and-true-p transient--prefix))
             (or emacsvox-table-reader--suspended
                 (eq (emacsvox-table-reader--preference 'activation) 'automatic)))
    (let* ((cell (emacsvox-table-reader--snapshot))
           (region (plist-get cell :region))
           (visit emacsvox-table-reader--suspended))
      (when (or (null cell)
                (and (consp visit) region
                     (or (<= (cdr region) (car visit)) (>= (car region) (cdr visit)))))
        (setq emacsvox-table-reader--suspended nil))
      (when (and cell (not emacsvox-table-reader--suspended)
                 (eq (emacsvox-table-reader--preference 'activation) 'automatic))
        (emacsvox-table-reader--enter cell)))))

(defun emacsvox-table-reader--enable-entry ()
  "Offer table reading in this buffer without inspecting point or speaking."
  (when-let* ((adapter (emacsvox-table-reader--adapter t))
              ((not (nth 4 adapter))))
    (setq emacsvox-table-reader--entry-enabled t)
    (add-hook 'pre-command-hook #'emacsvox-table-reader--before-command nil t)
    (add-hook 'post-command-hook #'emacsvox-table-reader--automatic-entry nil t)))

(defun emacsvox-table-reader--register (mode snapshot submit &optional map lifecycle)
  "Register SNAPSHOT and SUBMIT for MODE with optional reading MAP.
An adapter supplying LIFECYCLE handles its own entry hooks and keys."
  (setf (alist-get mode emacsvox-table-reader--adapters)
        (list snapshot submit map lifecycle))
  (unless lifecycle
    (unless (assq 'emacsvox-table-reader--entry-enabled minor-mode-map-alist)
      (push (cons 'emacsvox-table-reader--entry-enabled emacsvox-table-reader--entry-map)
            minor-mode-map-alist))
    (add-hook (intern (format "%s-hook" mode)) #'emacsvox-table-reader--enable-entry)
    ;; An integration can load after its mode hook has already run.
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p mode)
          (emacsvox-table-reader--enable-entry))))))

(defun emacsvox-table-reader--post-command ()
  "Restore ordinary keys when point leaves the table that was entered."
  (when emacsvox-table-reader-mode
    (let* ((cell (emacsvox-table-reader--snapshot))
           (region (plist-get cell :region)))
      (unless (and region emacsvox-table-reader--region
                   (= (car region) (car emacsvox-table-reader--region))
                   (= (cdr region) (cadr emacsvox-table-reader--region)))
        (emacsvox-table-reader--leave)))))

(defun emacsvox-table-reader--enter (cell &optional quiet)
  "Activate reading at CELL without modifying or aligning the source.
With QUIET, let the following movement submit the single entry announcement."
  (let* ((adapter (emacsvox-table-reader--adapter))
         (enter (plist-get (nth 4 adapter) :enter)))
    (if enter
        (funcall enter cell quiet)
      (emacsvox-table-reader--release)
      (setq emacsvox-table-reader--suspended nil)
      (goto-char (cadr (emacsvox-table-reader--destination cell 0 0)))
      (setq emacsvox-table-reader--adapter adapter
            emacsvox-table-reader-mode t
            emacsvox-table-reader--source-visit
            (when (plist-get cell :source-lines)
              (let ((region (plist-get cell :region)))
                (cons (copy-marker (car region)) (copy-marker (cdr region) t))))
            emacsvox-table-reader--region
            (list (copy-marker (car (plist-get cell :region)))
                  (copy-marker (cdr (plist-get cell :region)))))
      (when-let* ((map (nth 3 emacsvox-table-reader--adapter)))
        (setq emacsvox-table-reader--map-override
              (cons 'emacsvox-table-reader-mode map))
        (setq-local minor-mode-overriding-map-alist
                    (cons emacsvox-table-reader--map-override
                          minor-mode-overriding-map-alist)))
      (add-hook 'post-command-hook #'emacsvox-table-reader--post-command nil t)
      (add-hook 'after-change-functions #'emacsvox-table-reader--after-change nil t)
      (add-hook 'change-major-mode-hook #'emacsvox-table-reader--release nil t)
      (add-hook 'kill-buffer-hook #'emacsvox-table-reader--release nil t)
      (unless quiet
        (emacsvox-table-reader--submit
         (concat "Table reading. "
                 (when (eq (emacsvox-table-reader--preference 'entry-detail) 'full)
                   (concat (emacsvox-table-reader--dimensions-speech cell) " "))
                 (emacsvox-table-reader--format cell 'cell))
         'navigation 'cell 'open-object cell))
      (force-mode-line-update))))

(defun emacsvox-table-reader--inspect (presentation &optional occasion cell)
  "Speak PRESENTATION for CELL or point under OCCASION, normally inspection."
  (let ((cell (or cell (emacsvox-table-reader--cell))))
    (emacsvox-table-reader--submit
     (emacsvox-table-reader--format cell presentation)
     (or occasion 'inspection) presentation 'item cell)))

(defun emacsvox-table-reader-speak-cell ()
  "Speak the complete logical table cell at point."
  (interactive)
  (emacsvox-table-reader--inspect 'cell))
(defun emacsvox-table-reader-speak-row ()
  "Speak the complete logical table row at point."
  (interactive)
  (emacsvox-table-reader--inspect 'row))
(defun emacsvox-table-reader-speak-column ()
  "Speak the complete logical table column at point."
  (interactive)
  (emacsvox-table-reader--inspect 'column))
(defun emacsvox-table-reader-speak-context ()
  "Speak the current logical table coordinates."
  (interactive)
  (emacsvox-table-reader--inspect 'context))
(defun emacsvox-table-reader-speak-dimensions ()
  "Speak the current table dimensions, distinguishing headers from data."
  (interactive)
  (emacsvox-table-reader--inspect 'dimensions))

(declare-function emacsvox--observe-copy "emacsvox-advice-editing")
(declare-function emacsvox--present-copy "emacsvox-advice-editing")

(defun emacsvox-table-reader--copy (object)
  "Copy the logical table OBJECT and confirm the result once."
  (require 'emacsvox-advice-editing)
  (let* ((cell (emacsvox-table-reader--cell))
         (text (emacsvox-table-reader--copy-text cell object))
         (copy (emacsvox--observe-copy #'kill-new (list text) t 'declined)))
    (if (eq (cdr copy) 'declined)
        (emacsvox--present-copy (or emacsvox-aural-module 'core) 'declined)
      (emacsvox-table-reader--submit
       (propertize (format "Copied table %s." object)
                   emacsvox-aural-facts-property '(:kill-ring-result copy))
       'state-change object 'save-object cell))))

(defun emacsvox-table-reader-copy-cell ()
  "Copy the logical cell as plain text."
  (interactive)
  (emacsvox-table-reader--copy 'cell))
(defun emacsvox-table-reader-copy-row ()
  "Copy the logical row as tab-separated plain text."
  (interactive)
  (emacsvox-table-reader--copy 'row))
(defun emacsvox-table-reader-copy-column ()
  "Copy the logical column as newline-separated plain text."
  (interactive)
  (emacsvox-table-reader--copy 'column))

(defun emacsvox-table-reader--exit (direction)
  "Leave the table in DIRECTION and speak the adjacent prose."
  (let* ((cell (emacsvox-table-reader--cell))
         (position (emacsvox-table-reader--exit-destination
                    (plist-get cell :region) direction)))
    (if (not position)
        (emacsvox-table-reader--submit
         (format "No content %s table."
                 (if (eq direction 'forward) "after" "before"))
         'navigation 'context 'warn-user cell)
      (goto-char position)
      (emacsvox-table-reader--release)
      (emacsvox-table-reader--submit
       (format "%s table. %s"
               (if (eq direction 'forward) "After" "Before")
               (string-trim (emacsvox-aural-source-substring
                             (line-beginning-position) (line-end-position))))
       'navigation 'context 'close-object))))
(defun emacsvox-table-reader-exit-forward ()
  "Leave table reading and move to following prose."
  (interactive)
  (emacsvox-table-reader--exit 'forward))
(defun emacsvox-table-reader-exit-backward ()
  "Leave table reading and move to preceding prose."
  (interactive)
  (emacsvox-table-reader--exit 'backward))

(defun emacsvox-table-reader--move (rows columns &optional cell-only edge-action)
  "Move by logical ROWS and COLUMNS, reading rows after vertical movement.
With CELL-ONLY, read a cell instead.  EDGE-ACTION can be `stop' to keep
movement within the table, or a function to handle exits for the host."
  (let ((origin (emacsvox-table-reader--cell)))
    (pcase (emacsvox-table-reader--destination origin rows columns (eq edge-action 'stop))
      (`(exit ,direction)
       (if (or (eq edge-action 'stop)
               (eq (emacsvox-table-reader--preference 'edge-action) 'stop))
           (emacsvox-table-reader--submit
            (if (eq direction 'backward) "First row of table." "Last row of table.")
            'navigation 'context 'warn-user origin)
         (funcall (or edge-action #'emacsvox-table-reader--exit) direction)))
      (`(boundary ,text)
       (emacsvox-table-reader--submit text 'navigation 'context 'warn-user origin))
      (`(cell ,position)
       (goto-char position)
       (let ((cell (emacsvox-table-reader--cell))
             (presentation (if (or cell-only (zerop rows)) 'cell 'row)))
         (emacsvox-table-reader--submit
          (emacsvox-table-reader--format cell presentation t)
          'navigation presentation 'item cell))))))
(defun emacsvox-table-reader-next-row (&optional count)
  "Move COUNT logical rows down, retaining the column and reading the row."
  (interactive "p")
  (emacsvox-table-reader--move (or count 1) 0))
(defun emacsvox-table-reader-previous-row (&optional count)
  "Move COUNT logical rows up, retaining the column and reading the row."
  (interactive "p")
  (emacsvox-table-reader--move (- (or count 1)) 0))
(defun emacsvox-table-reader-next-row-cell (&optional count)
  "Move COUNT rows down, retaining the column and reading the cell."
  (interactive "p")
  (emacsvox-table-reader--move (or count 1) 0 t 'stop))
(defun emacsvox-table-reader-previous-row-cell (&optional count)
  "Move COUNT rows up, retaining the column and reading the cell."
  (interactive "p")
  (emacsvox-table-reader-next-row-cell (- (or count 1))))
(defun emacsvox-table-reader--plain-next-row (count)
  "Move COUNT rows down with the selected movement speech."
  (interactive "p")
  (emacsvox-table-reader--move count 0
   (eq (emacsvox-table-reader--preference 'movement-speech) 'cell)))
(defun emacsvox-table-reader--plain-previous-row (count)
  "Move COUNT rows up with the selected movement speech."
  (interactive "p")
  (emacsvox-table-reader--plain-next-row (- count)))
(defun emacsvox-table-reader-next-column (&optional count)
  "Move COUNT logical columns right and read the destination cell."
  (interactive "p")
  (emacsvox-table-reader--move 0 (or count 1)))
(defun emacsvox-table-reader-previous-column (&optional count)
  "Move COUNT logical columns left and read the destination cell."
  (interactive "p")
  (emacsvox-table-reader--move 0 (- (or count 1))))

(defun emacsvox-table-reader-select-speaking-method ()
  "Choose table titles or data order for this buffer.
Press c for column titles, r for row titles, or o for data order.
Agent Shell and Org editing feedback retain their existing preferences."
  (interactive)
  (let ((choice (read-char-choice
                 "Toggle table speech: column titles, row titles, or order? "
                 '(?c ?r ?o))))
    (if (= choice ?o)
        (setq-local emacsvox-table-reader-data-position
                    (if (eq emacsvox-table-reader-data-position 'first) 'last 'first))
      (setq-local emacsvox-table-reader-titles
                  (emacsvox-table-reader--toggle-title
                   emacsvox-table-reader-titles (if (= choice ?c) 'column 'row))))
    (emacsvox-table-reader--submit
     (emacsvox-table-reader--settings-speech
      emacsvox-table-reader-titles emacsvox-table-reader-data-position)
     'state-change 'context 'button)))

(defun emacsvox-table-reader--find (direction)
  "Find and enter the next supported table in DIRECTION without wrapping."
  (let* ((adapter (emacsvox-table-reader--adapter))
         (emacsvox-table-reader--adapter adapter)
         (current (emacsvox-table-reader--snapshot))
         (step (if (eq direction 'forward) 1 -1))
         found destination)
    (save-excursion
      (when current
        (goto-char (if (> step 0) (cdr (plist-get current :region))
                     (car (plist-get current :region)))))
      (when (or current (< step 0))
        (when (< step 0) (forward-line -1)))
      (while (and (not found) (not (if (> step 0) (eobp) (bobp))))
        (setq found (emacsvox-table-reader--snapshot))
        (if found (setq destination (car (plist-get found :positions)))
          (forward-line step)))
      (unless found
        (setq found (emacsvox-table-reader--snapshot)
              destination (car (plist-get found :positions)))))
    (if (and found destination
             (not (equal (plist-get current :region) (plist-get found :region))))
        (progn (goto-char destination)
               (emacsvox-table-reader--enter (emacsvox-table-reader--cell)))
      (emacsvox-table-reader--submit
       (format "No %s table." (if (> step 0) "next" "previous"))
       'navigation 'context 'warn-user))))

;;;###autoload
(defun emacsvox-table-reader-next-table ()
  "Find the next supported table and enter explicit reading."
  (interactive)
  (emacsvox-table-reader--find 'forward))
;;;###autoload
(defun emacsvox-table-reader-previous-table ()
  "Find the previous supported table and enter explicit reading."
  (interactive)
  (emacsvox-table-reader--find 'backward))

(defvar emacsvox-table-reader-mode-map
  (let ((map (make-sparse-keymap)) (copy (make-sparse-keymap)))
    (dolist (binding
             '(("<up>" . emacsvox-table-reader--plain-previous-row)
               ("<down>" . emacsvox-table-reader--plain-next-row)
               ("C-M-<up>" . emacsvox-table-reader-previous-row-cell)
               ("C-M-<down>" . emacsvox-table-reader-next-row-cell)
               ("C-M-<left>" . emacsvox-table-reader-previous-column)
               ("C-M-<right>" . emacsvox-table-reader-next-column)
               ("<left>" . left-char) ("<right>" . right-char)
               ("M-<up>" . emacsvox-table-reader-exit-backward)
               ("M-<down>" . emacsvox-table-reader-exit-forward)
               ("TAB" . emacsvox-table-reader-next-column)
               ("<backtab>" . emacsvox-table-reader-previous-column)
               ("RET" . emacsvox-table-reader-speak-cell)
               ("SPC" . emacsvox-table-reader-speak-cell)
               ("r" . emacsvox-table-reader-speak-row)
               ("c" . emacsvox-table-reader-speak-column)
               ("." . emacsvox-table-reader-speak-context)
               ("=" . emacsvox-table-reader-speak-dimensions)
               ("w" . emacsvox-table-reader-copy-cell)
               ("a" . emacsvox-table-settings)
               ("t" . emacsvox-table-reader-next-table)
               ("T" . emacsvox-table-reader-previous-table)
               ("q" . emacsvox-table-reader-mode)))
      (define-key map (kbd (car binding)) (cdr binding)))
    (define-key copy "k" #'emacsvox-table-reader-copy-cell)
    (define-key copy "r" #'emacsvox-table-reader-copy-row)
    (define-key copy "c" #'emacsvox-table-reader-copy-column)
    (define-key map "k" copy)
    map)
  "Keys used only during explicit table reading.
Other editing commands retain their normal meaning; editing ends reading.")

;;;###autoload
(define-minor-mode emacsvox-table-reader-mode
  "Toggle logical table reading in the current supported buffer.
Control-Meta arrows enter and read the destination cell.  Plain Up and Down
read rows by default; `emacsvox-table-reader-movement-speech' can choose cells.
Use r/c to inspect rows/columns, a for Tables settings, and q to leave in place.
Quitting or editing suspends automatic entry until you leave the table and
return, or explicitly enter again.  Source reading does not edit or align text.
Agent Shell manages its own contextual map and retains native TAB and RET.
Application lists retain their action keys.  Use M-x reading commands when
an application action occupies a short key.  Native Org editing feedback and
Markdown markup-stripping speech remain independent."
  :lighter " Table"
  :group 'emacsvox-table-reader
  (if-let* ((adapter (emacsvox-table-reader--adapter t))
            (toggle (plist-get (nth 4 adapter) :toggle)))
      (progn (setq emacsvox-table-reader-mode nil) (funcall toggle arg))
    (if (not emacsvox-table-reader-mode)
        (when emacsvox-table-reader--region (emacsvox-table-reader--leave))
      ;; A failed entry must not leave printable table keys active in prose.
      (setq emacsvox-table-reader-mode nil
            emacsvox-table-reader--adapter nil)
      (emacsvox-table-reader--enter (emacsvox-table-reader--cell)))))

(autoload 'emacsvox-table-settings "emacsvox-table-settings" nil t)


(defun emacsvox-table-reader--pipe-spans (begin end &optional markdown)
  "Return absolute cell spans between BEGIN and END on one source line.
With MARKDOWN, preserve escaped pipes and matched inline code spans.
A function as MARKDOWN can recognise other literal pipes at point.
An optional closing pipe does not add a cell."
  (save-excursion
    (goto-char begin)
    (skip-chars-forward " \t" end)
    (setq begin (point))
    (goto-char end)
    (skip-chars-backward " \t" begin)
    (setq end (point))
    (goto-char begin)
    (let ((start (if (eq (char-after) ?|) (1+ begin) begin)) spans pipes)
      (goto-char start)
      (while (< (point) end)
        (cond
         ((and markdown (eq (char-after) ?\\))
          (forward-char (min 2 (- end (point)))))
         ((and markdown (eq (char-after) ?`))
          (let* ((width (skip-chars-forward "`" end))
                 (after (point)) close)
            (while (and (not close) (re-search-forward "`+" end t))
              (when (= width (- (match-end 0) (match-beginning 0)))
                (setq close (point))))
            (goto-char (or close after))))
         ((and (eq (char-after) ?|)
               (not (and (functionp markdown) (funcall markdown))))
          (push (cons start (point)) spans)
          (push (point) pipes)
          (setq start (1+ (point)))
          (forward-char 1))
         (t (forward-char 1))))
      (unless (and pipes (= (car pipes) (1- end)))
        (push (cons start end) spans))
      (nreverse spans))))

(defun emacsvox-table-reader--source-cell-at-point (table)
  "Return a fresh cell plist at point using immutable source TABLE data."
  (let* ((row (max 0 (emacsvox-table-reader--index-at (plist-get table :source-lines) (point))))
         (spans (aref (plist-get table :source-spans) row))
         (column (max 0 (1- (cl-count-if (lambda (span) (<= (car span) (point))) spans)))))
    (emacsvox-table-reader--cell-at table row column)))

(defun emacsvox-table-reader--source-cell (region markdown clean separator)
  "Build fresh logical cell data for a pipe table in REGION.
MARKDOWN controls quoting rules; CLEAN converts each cell to logical text.
SEPARATOR recognizes a structural line.  Only a separator immediately after
one row establishes column titles.  Mid-table separators are never data."
  (let (rows positions-by-row spans-by-row lines header)
    (save-excursion
      (goto-char (car region))
      (while (< (point) (cdr region))
        (let* ((begin (line-beginning-position))
               (end (line-end-position))
               (line (buffer-substring-no-properties begin end)))
          (if (funcall separator line)
              (when (= (length rows) 1) (setq header t))
            (let* ((spans (emacsvox-table-reader--pipe-spans begin end markdown))
                   (row (mapcar
                         (lambda (span)
                           (funcall clean (string-trim
                                           (buffer-substring-no-properties
                                            (car span) (cdr span))))) spans))
                   row-positions)
              (push row rows)
              (push begin lines)
              (push spans spans-by-row)
              (dolist (span spans)
                (goto-char (car span))
                (skip-chars-forward " \t" (cdr span))
                (push (point) row-positions))
              (push (vconcat (nreverse row-positions)) positions-by-row)))
          (goto-char end)
          (forward-line 1))))
    (when rows
      (emacsvox-table-reader--source-cell-at-point
       (append (list :column-titles-p header :source-clean clean
                     :source-lines (vconcat (nreverse lines))
                     :source-spans (vconcat (nreverse spans-by-row)))
               (emacsvox-table-reader--index-rows
                region (nreverse rows) (vconcat (nreverse positions-by-row))))))))

(provide 'emacsvox-table-reader)
;;; emacsvox-table-reader.el ends here
