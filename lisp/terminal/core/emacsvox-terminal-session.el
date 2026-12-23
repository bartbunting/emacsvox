;;; emacsvox-terminal-session.el --- Terminal scope and foreground checks  -*- lexical-binding: t; -*-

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

;; Share process identity, input protection and the latest decision
;; between input, output and review without installing terminal hooks.

;;; Code:

(defvar emacsvox-terminal-autospeak)

(defconst emacsvox-terminal--adapter-operations
  '((:owns-buffer 0) (:live 0) (:cursor 0) (:cursor-end 1)
    (:following 0) (:alternate 0) (:capture 0) (:wrap 2) (:row-end 2 optional)
    (:redraw-pending 0 optional) (:protected-p 0 optional)
    (:display-end 0 optional) (:draft-start 0 optional) (:draft-end 0 optional)
    (:paste-bounds 0 optional) (:before-submit 0 optional)
    (:face-trait 1 optional))
  "Terminal operations and the number of arguments supplied by the reader.
An optional operation can still be required by a declared capability.")

(defconst emacsvox-terminal--adapter-properties
  '(:name :capabilities :plain-face :replaces-rows)
  "Adapter data read without calling an operation.")

(defconst emacsvox-terminal--capability-values
  '((:cursor-visibility reported tracked)
    (:alternate-screen reported tracked)
    (:concealment colours unavailable)
    (:protected-input explicit handler)
    (:redraw completed deferred))
  "Evidence an adapter can supply.  Any missing capability is unknown.
Reported facts come from the emulator.  Tracked visibility and grids
are known only while the adapter follows their controls.  Colours means
concealment uses matching foreground and background.  Explicit input
protection covers a designated send.  A handler can also report an
active prompt.  Deferred renderers can report an outstanding paint.")

(defvar-local emacsvox-terminal--adapter nil
  "Operations supplied by the attached terminal, or nil outside a session.
:name identifies the emulator in review.  :owns-buffer reports whether
terminal commands apply here, including after exit.  :live tests input
availability.  :cursor returns a position, :cursor-end converts that
position to the boundary after the last rendered character.  :following
tests whether the selected window tracks live input and :alternate
identifies the alternate grid.  :capture returns a data-only view.
:wrap checks a newline at a given width, or a recorded wrap for nil width.
Optional :row-end excludes renderer padding from a row between two positions.

:capabilities describes the evidence available in this terminal.
:redraw-pending and :protected-p report live exceptions before capture.
Optional :display-end limits the rendered display.  :draft-start marks
unsent input.  :draft-end excludes rows below it when the editable
region can stop before the end of the buffer.
:paste-bounds returns (BEGIN DISPLAY END) for a verifiable submission.
:replaces-rows preserves the input and output boundaries across repaints.
:before-submit lets the collector record evidence before a raw submission.
:plain-face is the default font to ignore.  :face-trait interprets a
renderer face for speech.  Captured styles keep their original names.")

(defun emacsvox-terminal--check-capabilities (adapter)
  "Reject ambiguous evidence or missing operations in ADAPTER."
  (let ((values (plist-get adapter :capabilities)) seen)
    (unless (plistp values) (error "Invalid terminal capabilities"))
    (while values
      (let* ((key (pop values)) (value (pop values))
             (spec (assq key emacsvox-terminal--capability-values)))
        (unless (and spec (not (memq key seen))
                     (or (eq value 'unknown) (memq value (cdr spec))))
          (error "Invalid terminal capability %S %S" key value))
        (push key seen)))
    (dolist (pair '((:redraw deferred :redraw-pending)
                    (:protected-input handler :protected-p)))
      (when (and (eq (plist-get (plist-get adapter :capabilities) (car pair)) (cadr pair))
                 (not (functionp (plist-get adapter (caddr pair)))))
        (error "Missing terminal operation %s" (caddr pair))))))

(defun emacsvox-terminal--check-operations (adapter)
  "Check ADAPTER's fields and callback signatures without sampling the display."
  (unless (plistp adapter) (error "Invalid terminal adapter"))
  (let ((fields adapter) seen)
    (while fields
      (let ((key (car fields)))
        (unless (or (memq key emacsvox-terminal--adapter-properties)
                    (assq key emacsvox-terminal--adapter-operations))
          (error "Unknown terminal adapter field %S" key))
        (when (memq key seen) (error "Duplicate terminal adapter field %S" key))
        (push key seen)
        (setq fields (cddr fields)))))
  (unless (and (stringp (plist-get adapter :name))
               (not (string-blank-p (plist-get adapter :name))))
    (error "Missing terminal adapter name"))
  (unless (booleanp (plist-get adapter :replaces-rows))
    (error "Invalid terminal :replaces-rows flag"))
  (unless (symbolp (plist-get adapter :plain-face))
    (error "Invalid terminal :plain-face"))
  (dolist (spec emacsvox-terminal--adapter-operations)
    (let* ((key (car spec)) (count (cadr spec)) (fn (plist-get adapter key)))
      (when (or fn (not (caddr spec)))
        (unless (functionp fn)
          (error "Invalid %s terminal operation %s" (plist-get adapter :name) key))
        (let ((arity (func-arity fn)))
          (unless (and (<= (car arity) count)
                       (or (eq (cdr arity) 'many) (<= count (cdr arity))))
            (error "%s terminal operation %s must accept %d arguments"
                   (plist-get adapter :name) key count)))))))

(defun emacsvox-terminal--attach (adapter)
  "Check ADAPTER once before attaching it to the current buffer."
  (emacsvox-terminal--check-operations adapter)
  (emacsvox-terminal--check-capabilities adapter)
  (setq-local emacsvox-terminal--adapter adapter))

(defun emacsvox-terminal--attached-p (&optional adapter)
  "Whether this buffer has a terminal adapter, specifically ADAPTER if given."
  (if adapter (eq emacsvox-terminal--adapter adapter)
    (not (null emacsvox-terminal--adapter))))

(defun emacsvox-terminal--property (key)
  "Return the attached terminal's property KEY."
  (plist-get emacsvox-terminal--adapter key))

(defun emacsvox-terminal--capability (key)
  "Return the adapter's declared evidence for KEY, or `unknown'."
  (or (plist-get (emacsvox-terminal--property :capabilities) key) 'unknown))

(defun emacsvox-terminal--call (operation &rest args)
  "Call the current terminal's OPERATION with ARGS if available."
  (when-let* ((fn (emacsvox-terminal--property operation)))
    (apply fn args)))

(defun emacsvox-terminal--name ()
  "Return the selected emulator's name for explicit review."
  (or (emacsvox-terminal--property :name) "Terminal"))

(defun emacsvox-terminal--live-p ()
  "Whether this buffer can still accept terminal input."
  (emacsvox-terminal--call :live))

(defun emacsvox-terminal--cursor ()
  "Read the rendered cursor independently of input eligibility."
  (emacsvox-terminal--call :cursor))

(defun emacsvox-terminal--draft-edge (position)
  "Return the numeric POSITION of an editable boundary in this buffer."
  (cond ((integerp position) position)
        ((and (markerp position) (eq (marker-buffer position) (current-buffer)))
         (marker-position position))))

(defun emacsvox-terminal--draft-bounds ()
  "Return the accessible (START . END) of unsent line input, or nil.
An adapter without an end operation edits through the buffer end.
An explicit end that has disappeared means the draft is unavailable."
  (when-let* ((start (emacsvox-terminal--draft-edge (emacsvox-terminal--call :draft-start)))
              (end (if (plist-get emacsvox-terminal--adapter :draft-end)
                       (emacsvox-terminal--draft-edge (emacsvox-terminal--call :draft-end))
                     (point-max)))
              ((<= (point-min) start end (point-max))))
    (cons start end)))

(defun emacsvox-terminal--draft-at-point ()
  "Return the editable bounds when point is in the draft."
  (when-let* ((bounds (emacsvox-terminal--draft-bounds))
              ((<= (car bounds) (point) (cdr bounds))))
    bounds))

(defun emacsvox-terminal--alternate-p ()
  "Whether the live terminal is displaying the alternate screen."
  (emacsvox-terminal--call :alternate))

(defvar-local emacsvox-terminal--generation 0
  "Monotonic identity for the current terminal presentation.")

(defvar-local emacsvox-terminal--update-serial 0
  "Monotonic serial number for observed terminal screen updates.")

(defvar-local emacsvox-terminal--last-decision nil
  "Latest reason, optionally paired with an interruption or local edit result.
Keep only categories.  The next input or decision retires both together.")

(defun emacsvox-terminal--remember-decision (reason &optional detail)
  "Keep REASON with its interruption or local result in DETAIL.
A nil reason clears the decision."
  (setq emacsvox-terminal--last-decision (if detail (cons reason detail) reason)))

(defun emacsvox-terminal--decision-reason ()
  "Return the fixed reason for the last meaningful decision."
  (or (car-safe emacsvox-terminal--last-decision) emacsvox-terminal--last-decision))

(defun emacsvox-terminal--decision-interruption ()
  "Return the last decision's (CAUSE . SUBJECT) symbols, if any."
  (let ((detail (cdr-safe emacsvox-terminal--last-decision)))
    (when (consp detail) detail)))

(defun emacsvox-terminal--line-result ()
  "Return the last local edit category until another decision supersedes it."
  (when (eq (car-safe emacsvox-terminal--last-decision) 'line-edit)
    (cdr emacsvox-terminal--last-decision)))

(defun emacsvox-terminal--remember-line-result (result)
  "Keep only a known line editing RESULT for review.
A nil result clears a prior local edit and leaves program decisions alone."
  (cond ((memq result '(deleted-character deleted-text history empty-history
                        completed unchanged no-match completion corfu indent miss-indent retry failed))
         (emacsvox-terminal--remember-decision 'line-edit result))
        ((emacsvox-terminal--line-result) (emacsvox-terminal--remember-decision nil))))

(defvar-local emacsvox-terminal--active-process nil
  "Confirmed child or event pipe associated with the current terminal.")

(defun emacsvox-terminal--process-result (process)
  "Return the status and exit or signal number for an Emacs child PROCESS."
  (let ((status (process-status process)))
    (cons status (when (memq status '(exit signal)) (process-exit-status process)))))

(defvar-local emacsvox-terminal--exit-follow-window nil
  "Window following the cursor before final output, or `review' if none.")

(defvar-local emacsvox-terminal--id nil
  "Process-local integer used in replaceable terminal delivery keys.")

(defvar emacsvox-terminal--next-terminal-id 0
  "Next process-local identifier for an initialized terminal buffer.")

(defvar-local emacsvox-terminal--alternate-screen-editing 'automatic
  "Policy for alternate editing, automatic, t to opt in, or nil to opt out.")

(defvar-local emacsvox-terminal--secure-input-active-p nil
  "Non-nil while the adapter reads and sends protected terminal input.")

(defun emacsvox-terminal--observation-hold ()
  "Return the live reason to wait before sampling the terminal.
Protection takes precedence even when the renderer also owes a paint."
  (cond
   ((or emacsvox-terminal--secure-input-active-p
        (emacsvox-terminal--call :protected-p)) 'protected-input)
   ((emacsvox-terminal--call :redraw-pending) 'pending-redraw)))

;; The output frontier updates this flag as it consumes terminal echo.
(defvar-local emacsvox-terminal--output-skip-row-p nil
  "Non-nil when the unfinished rendered row belongs to terminal input.
The value `protected' also excludes delayed echo from screen observation.")

(defun emacsvox-terminal--protected-row-p ()
  "Whether the terminal could still echo a protected value on this row.
The protected send can finish before the next prompt or line break."
  (eq emacsvox-terminal--output-skip-row-p 'protected))

(defun emacsvox-terminal--input-protected-p ()
  "Whether the terminal is handling protected input or could still echo it."
  (or (emacsvox-terminal--protected-row-p)
      (eq (emacsvox-terminal--observation-hold) 'protected-input)))

(defun emacsvox-terminal--input-session ()
  "Identify the buffer and process generation that received an input command."
  (cons (current-buffer) emacsvox-terminal--generation))

(defun emacsvox-terminal--current-input-p (session)
  "Whether SESSION still owns this buffer and can report ordinary input."
  (and (eq (car session) (current-buffer))
       (eql (cdr session) emacsvox-terminal--generation)
       (not (emacsvox-terminal--input-protected-p))))

(defvar-local emacsvox-terminal--alternate-screen-output 'automatic
  "Policy for alternate output, automatic, t to opt in, or nil to opt out.")

(defvaralias 'emacsvox-eat-application-profile 'emacsvox-terminal-application-profile)

(defvar-local emacsvox-terminal-application-profile 'terminal
  "Reader handling the current terminal input, `terminal', `vim' or `nano'.")

(defvar-local emacsvox-terminal--interpretation-paused nil
  "Whether automatic screen and raw input feedback are paused for this process.")

(defconst emacsvox-terminal--navigation-timeout 0.75
  "Seconds terminal navigation intent may be correlated with screen changes.")

(defconst emacsvox-terminal--completion-timeout 2.0
  "Seconds a terminal-side completion may await compatible remote output.")

(defconst emacsvox-terminal--deletion-timeout 0.75
  "Seconds a visible terminal deletion may await a rendered result.")

(defun emacsvox-terminal--delivery-key (kind)
  "Return a stable replacement key for terminal presentation KIND."
  (unless emacsvox-terminal--id
    (setq emacsvox-terminal--next-terminal-id
          (1+ emacsvox-terminal--next-terminal-id)
          emacsvox-terminal--id emacsvox-terminal--next-terminal-id))
  (list 'terminal kind emacsvox-terminal--id emacsvox-terminal--generation))

(defun emacsvox-terminal--buffer-p ()
  "Whether the current buffer owns a terminal reader session."
  (emacsvox-terminal--call :owns-buffer))

(defun emacsvox-terminal--selected-buffer-p ()
  "Return non-nil when the current terminal buffer is selected."
  (eq (current-buffer) (window-buffer (selected-window))))

(defun emacsvox-terminal--foreground-p ()
  "Return non-nil when this terminal owns detectable keyboard focus.
On displays reporting unknown focus, selected-window ownership suffices."
  (and (emacsvox-terminal--selected-buffer-p)
       (not (active-minibuffer-window))
       (or (not (display-graphic-p))
           (not (null (frame-focus-state (selected-frame)))))))

(defun emacsvox-terminal--following-live-p ()
  "Whether the selected terminal follows its live cursor or editable draft."
  (and (emacsvox-terminal--selected-buffer-p)
       (emacsvox-terminal--call :following)))

(defun emacsvox-terminal--live-foreground-p ()
  "Whether a key belongs to the focused live terminal, even with output off."
  (and (emacsvox-terminal--foreground-p) (emacsvox-terminal--following-live-p)))

(defun emacsvox-terminal--active-foreground-p ()
  "Whether to interpret a foreground redraw, including one during review."
  (and (not emacsvox-terminal--interpretation-paused) (emacsvox-terminal--foreground-p)))

(defun emacsvox-terminal--render-eligible-p ()
  "Whether foreground rendering can contribute to automatic speech.
The cursor may still be moving while the terminal is painting the grid."
  (and emacsvox-terminal-autospeak (emacsvox-terminal--active-foreground-p)))

(defun emacsvox-terminal--feedback-scope ()
  "Classify one foreground redraw, asking the adapter for its position once.
Review keeps the change.  Input permits requested key feedback at the
live cursor.  Automatic also permits new output.  Return nil when paused
or out of focus."
  (when (emacsvox-terminal--active-foreground-p)
    (cond ((not (emacsvox-terminal--following-live-p)) 'review)
          (emacsvox-terminal-autospeak 'automatic)
          (t 'input))))

(defun emacsvox-terminal--automatic-eligible-p ()
  "Return non-nil when new automatic terminal feedback is eligible."
  ;; Skip the adapter query when only automatic output is of interest.
  (and emacsvox-terminal-autospeak (eq (emacsvox-terminal--feedback-scope) 'automatic)))

(defun emacsvox-terminal--reset-display-scope (protected)
  "End any exit observation and enter or leave PROTECTED input.
A display retained across this boundary cannot establish live follow."
  (setq emacsvox-terminal--exit-follow-window nil
        emacsvox-terminal--secure-input-active-p protected))

(defun emacsvox-terminal--remember-exit-position ()
  "Remember whether the window follows live output as the process exits.
During shutdown EAT drains queued output without synchronizing window
point.  A later chunk can also move the cursor back onto a review point."
  (when (and (not emacsvox-terminal--exit-follow-window)
             (processp emacsvox-terminal--active-process)
             (memq (process-status emacsvox-terminal--active-process) '(exit signal)))
    (setq emacsvox-terminal--exit-follow-window
          (if (emacsvox-terminal--live-foreground-p)
              (selected-window)
            'review))))

(provide 'emacsvox-terminal-session)
;;; emacsvox-terminal-session.el ends here
