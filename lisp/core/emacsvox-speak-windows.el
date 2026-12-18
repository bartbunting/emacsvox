;;; emacsvox-speak-windows.el --- Window reading and buffer selection -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Spoken Output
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

;; Window reading and buffer selection.
;; The core speech facade retains activation in its established order.

;;; Code:

(require 'cl-lib)
(require 'tts-speak)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-submission)
(require 'sox-gen)

(defvar emacsvox-speak-messages)
(defvar emacsvox-last-message)
(declare-function emacsvox-speak-line "emacsvox-speak" (&optional arg))
(declare-function emacsvox-speak-region "emacsvox-speak" (start end))
(declare-function emacsvox-aural--buffer-entry-facts "emacsvox-aural-provider-workflows"
                  (buffer))
(declare-function emacsvox-icon "emacsvox-sounds" (icon))

(defun emacsvox-speak--window-position ()
  "Name the selected view within the frame, ignoring the minibuffer.
Use the actual edges even for uneven splits.  If several inner windows
share a position, distinguish them in the frame's normal window order."
  (unless (or (window-minibuffer-p) (one-window-p 'nomini))
    (pcase-let ((`(,left ,top ,right ,bottom) (window-edges (frame-root-window))))
      (cl-labels
          ((position-name (window)
             (pcase-let ((`(,x ,y ,r ,b) (window-edges window)))
               (string-join
                (delq nil (list (cond ((and (= y top) (= b bottom)) nil)
                                      ((= y top) "top") ((= b bottom) "bottom") (t "middle"))
                                (cond ((and (= x left) (= r right)) nil)
                                      ((= x left) "left") ((= r right) "right") (t "centre"))
                                "window"))
                " "))))
        (let* ((windows (window-list nil 'nomini (frame-first-window)))
               (name (position-name (selected-window))))
          (if (seq-some (lambda (w) (and (not (eq w (selected-window)))
                                         (equal name (position-name w))))
                        windows)
              (format "%s %d of %d" name (1+ (cl-position (selected-window) windows))
                      (length windows))
            name))))))

(defun emacsvox--sox-multiwindow ()
  "Cue the selected window's position in a split frame."
  ;; The root excludes the minibuffer and includes the space taken by
  ;; fringes and scroll bars.  Either child can get the odd row or column.
  (pcase-let* ((`(,x0 ,y0 ,x1 ,y1) (window-edges (frame-root-window)))
               (`(,x ,y ,r ,b) (window-edges))
               (left (= x x0)) (right (= r x1))
               (top (= y y0)) (bottom (= b y1))
               (half-width (<= (abs (- (* 2 (- r x)) (- x1 x0))) 1))
               (half-height (<= (abs (- (* 2 (- b y)) (- y1 y0))) 1)))
    (cond
     ((and top bottom left right) "")
     ((and top bottom left)
      (if half-width (sox-multiwindow nil 2 "pluck") (sox-multiwindow))
      'left-half)
     ((and top bottom right)
      (if half-width (sox-multiwindow t 2 "pluck") (sox-multiwindow 'swap))
      'right-half)
     ((and left right top)
      (sox-multiwindow nil 2)
      'top-half)
     ((and left right bottom)
      (sox-multiwindow nil 1.3)
      'bottom-half)
     ((and half-width half-height top left)
      (sox-multiwindow nil 2.5)
      'top-left)
     ((and half-width half-height top right)
      (sox-multiwindow t 2.5)
      'top-right)
     ((and half-width half-height bottom left)
      (sox-multiwindow nil 0.9)
      'bottom-left)
     ((and half-width half-height bottom right)
      (sox-multiwindow 'swap 0.9)
      'bottom-right)
     (t ""))))

;;;   Using emacs's windows usefully:

;;Return current window contents
(defsubst emacsvox-get-window-contents ()
  "Return window contents."
  (save-excursion
    (emacsvox-aural-source-substring
     (window-start (selected-window))
     (window-end (selected-window)  'update ))))

(defun emacsvox-speak-windowful ()
  "Read one windowful from the current buffer.
If the selected window displays this buffer, delete the other windows
and put the current line at the top.  Otherwise read from point using
the selected window's dimensions, leaving the display alone."
  (interactive)
  (let ((text
         (if (eq (window-buffer) (current-buffer))
             (progn
               (delete-other-windows)
               (recenter 0)
               (emacsvox-get-window-contents))
           (save-excursion
             (let ((start (point)))
               (vertical-motion (max 1 (window-body-height)))
               (emacsvox-aural-source-substring start (point)))))))
    (emacsvox-aural--submit-passage text 'scroll)))

(defun emacsvox-speak-window-information ()
  "Speaks information about current window."
  (interactive)
  (message "Current window has %s lines and %s columns with
top left %s %s "
           (window-height)
           (window-width)
           (cl-first (window-edges))
           (cl-second (window-edges))))

(defun emacsvox-speak-current-window ()
  "Speak contents of current window.
Speaks entire window irrespective of point."
  (interactive)
  (emacsvox-speak-region
   (window-start (selected-window))
   (window-end (selected-window) 'update)))

(defun emacsvox-owindow-scroll-up ()
  "Scroll up the window that command `other-window' would move to.
Speak the window contents after scrolling."
  (interactive)
  (save-selected-window
    (emacsvox-speak--select-other-window)
    (call-interactively 'scroll-up)))

(defun emacsvox-owindow-scroll-down ()
  "Scroll down the window that command `other-window' would move to.
Speak the window contents after scrolling."
  (interactive)
  (save-selected-window
    (emacsvox-speak--select-other-window)
    (call-interactively 'scroll-down)))

(defun emacsvox-speak--select-other-window ()
  "Select the next window or report that there is no other window.
Call inside `save-selected-window' to preserve focus."
  (let ((origin (selected-window)))
    (other-window 1)
    (when (eq origin (selected-window)) (user-error "No other window"))))

(defun emacsvox-speak--other-line (count)
  "Read the line COUNT lines from the other window's own point."
  (save-selected-window
    (emacsvox-speak--select-other-window)
    (let ((start (point))
          (emacsvox-aural-submission-occasion 'navigation))
      ;; Moving past an unterminated final line can return zero at EOB.
      (if (or (zerop count) (and (zerop (forward-line count)) (bolp)))
          (emacsvox-speak-line)
        (goto-char start)
        (let ((text (if (> count 0) "At bottom of other window" "At top of other window")))
          (setq emacsvox-last-message text)
          (let ((emacsvox-speak-messages nil)) (message "%s" text))
          (emacsvox-aural-submit
           text :module (or emacsvox-aural-module 'core)
           :occasion 'navigation :facts '(:events (operation-failed))
           :delivery-policy 'replaceable :replacement-key 'speaker
           :interruption-policy 'lane))))))

(defun emacsvox-owindow-next-line (count)
  "Move forward COUNT lines in the other window and speak the result."
  (interactive "p")
  (emacsvox-speak--other-line (or count 1)))

(defun emacsvox-owindow-previous-line (count)
  "Move backward COUNT lines in the other window and speak the result."
  (interactive "p")
  (emacsvox-speak--other-line (- (or count 1))))

(defun emacsvox-owindow-speak-line ()
  "Speak the current line in the other window."
  (interactive)
  (emacsvox-speak--other-line 0))

(defun emacsvox-speak-this-window ()
  "Speak current window."
  (interactive )
  (emacsvox-speak-region
   (window-start (selected-window))
   (window-end  (selected-window) 'update)))

(defun emacsvox-speak-other-window ()
  "Read the visible text in the other window."
  (interactive)
  (save-window-excursion
    (emacsvox-speak--select-other-window)
    (emacsvox-speak-current-window)))

(defun emacsvox-speak-predefined-window (&optional arg)
  "Speak one of the first 10 windows on the screen, 0 is current window.
Speaks entire window irrespective of point.  Semantics of `other'
is the same as for the Emacs builtin `other-window'."
  (interactive "P")

  (let* ((window
          (cond
           ((not (called-interactively-p 'interactive)) arg)
           (t
            (read (format "%c" last-input-event))))))
    (or (numberp window)
        (setq window  (read-number "Window   between 1 and 9:" 1)))
    (save-window-excursion
      (other-window window)
      (emacsvox-speak-region
       (window-start (selected-window))

       (window-end  (selected-window) 'update)))))

;;; Tapestry --Jump to window by name:

(defun emacsvox-describe-tapestry (&optional details)
  "Describe the current layout of visible buffers in current frame.
Use interactive prefix arg to get coordinate positions of the
displayed buffers."
  (interactive "P")

  (require 'emacsvox-aural-provider-workflows)
  (let* ((windows (window-list))
         (count (length windows))
         (description (propertize
                       (format "Displaying %d window%s " count (if (> count 1) "s" ""))
                       'personality 'voice-annotate))
         (entries
          (cl-loop
           for window in windows
           for index from 1
           for buffer = (window-buffer window)
           for name = (emacsvox-aural--feedback-buffer-name buffer)
           collect
           (propertize
            (if (not details) name
              (pcase-let ((`(,left ,top ,right ,bottom) (window-edges window)))
                (concat (propertize name 'personality 'voice-animate)
                        " with top left "
                        (propertize (format "%d %d" top left) 'personality 'voice-bolden)
                        " and bottom right "
                        (propertize (format "%d %d" bottom right) 'personality 'voice-bolden))))
            emacsvox-aural-facts-property (emacsvox-aural--buffer-entry-facts buffer)
            emacsvox-aural-object-property (list 'window index))))
         (emacsvox-aural-submission-module 'core)
         (emacsvox-aural-submission-occasion 'inspection))
    (emacsvox--sox-multiwindow)
    (tts-speak (concat description (string-join entries " ")))))

(defun emacsvox-speak--window-labels ()
  "Pair each safe label with a window, in a stable order for repeats."
  (let* ((windows (window-list nil 'nomini (frame-first-window)))
         (labels (mapcar (lambda (window)
                           (let ((label (emacsvox-aural--feedback-buffer-name
                                         (window-buffer window))))
                             (if (string-blank-p label) "hidden text" label)))
                         windows))
         choices)
    ;; Reserve even the ordinary names that already end in a number.
    (cl-loop for window in windows for name in labels do
             (let ((label name) (number 0))
               (when (> (cl-count name labels :test #'equal) 1)
                 (while (or (member label labels) (assoc label choices))
                   (setq label (format "%s %d" name (cl-incf number)))))
               (push (cons label window) choices)))
    (nreverse choices)))

(defun emacsvox-select-window-by-name (buffer-name)
  "Select the window displaying BUFFER-NAME and read its current line.
Interactive completion masks protected names and numbers duplicate
labels in window order, starting at the top left."
  ;; A window object in command history prints the original buffer name.
  ;; Give completion and the repeat command only the safe label.
  (interactive
   (let* ((choices (emacsvox-speak--window-labels))
          (answer (completing-read "Select window: " (mapcar #'car choices) nil t))
          (choice (or (assoc answer choices)
                      (and completion-ignore-case (assoc-string answer choices t)))))
     (unless choice (user-error "No window selected"))
     (unless (window-live-p (cdr choice)) (user-error "Window closed"))
     (list (car choice))))
  (let ((origin (selected-window)))
    (if (called-interactively-p 'any)
        (select-window (or (cdr (assoc buffer-name (emacsvox-speak--window-labels)))
                           (user-error "Window no longer available")))
      (pop-to-buffer buffer-name))
    (let ((emacsvox-aural-submission-module (or emacsvox-aural-module 'core))
          (emacsvox-aural-submission-occasion 'navigation)
          (emacsvox-aural-submission-facts
           (unless (eq origin (selected-window)) '(:events (focus-entered)))))
      (emacsvox-speak-line))))

;;;  Buffer Select:

;; Helpers:

(defsubst emacsvox-buffer-cycle-previous (mode)
  "Return previous  buffer in cycle order having same major mode as `mode'."
  (catch 'cl-loop
    (dolist (buf (reverse (cdr (buffer-list (selected-frame)))))
      (when (with-current-buffer buf (eq mode major-mode))
        (throw 'cl-loop buf)))))

(defsubst emacsvox-buffer-cycle-next (mode)
  "Return next buffer in cycle order having same major mode as `mode'."
  (catch 'cl-loop
    (dolist (buf (cdr (buffer-list (selected-frame))))
      (when (with-current-buffer buf (eq mode major-mode))
        (throw 'cl-loop buf)))))

(defun emacsvox-cycle-to-previous-buffer ()
  "Cycles to previous buffer having same mode."
  (interactive)
  (let ((prev (emacsvox-buffer-cycle-previous major-mode)))
    (cond
     (prev
      (funcall-interactively #'switch-to-buffer prev))
     (t (error "No previous buffer in mode %s" major-mode)))))

(defun emacsvox-cycle-to-next-buffer ()
  "Cycles to next buffer having same mode."
  (interactive)
  (let ((next (emacsvox-buffer-cycle-next major-mode))
        (current (current-buffer)))
    (cond
     (next
      (prog1 (funcall-interactively #'switch-to-buffer next)
        ;; Rotate the buffer just left to the end.  Merely switching promotes
        ;; NEXT to the front and makes repeated next commands toggle two buffers.
        ;; This rotation is the inverse of promoting the last matching buffer.
        (bury-buffer current)))
     (t (error "No next buffer in mode %s" major-mode)))))

;; Inspired by text-adjust-scale:

(defcustom emacsvox-buffer-select-help
  ""
  "String passed to speak help.
Set this to the empty string once you've learnt this command. "
  :type '(choice
          (const :tag "Speak Keys" :value "Repeat with %k")
          (const :tag "Silence" :value ""))
  :group 'emacsvox)

(defun emacsvox-buffer-select()
  "Select buffer by smart cycling.
Use option emacsvox-buffer-select-help to customize interactive feedback.
By default, this command is bound to multiple keys.
The final key of the initial  key-sequence, and  further invocations
of the keys below call the following bindings:

, previous-buffer
. next-buffer
b switch-to-buffer
f find-file
k emacsvox-kill-buffer-quietly
n emacsvox-cycle-to-next-buffer
o other-window
p emacsvox-cycle-to-previous-buffer
"
  (interactive )

  (let ((key (event-basic-type last-command-event)))
    (emacsvox-icon 'repeat-active)
    (cl-case key
      (?b (call-interactively 'switch-to-buffer))
      (?f (call-interactively 'find-file))
      (?k (call-interactively 'emacsvox-kill-buffer-quietly))
      (?p
       (call-interactively 'emacsvox-cycle-to-previous-buffer))
      (?, (call-interactively 'previous-buffer))
      (?n
       (call-interactively 'emacsvox-cycle-to-next-buffer))
      (?o (call-interactively 'other-window))
      (?. (call-interactively 'next-buffer)))
    (set-transient-map
     (let ((map (make-sparse-keymap)))
       (dolist (key '("b" "f" "k" "," "."   "p" "n" "o"))
         (define-key
          map key
          #'(lambda () (interactive) (emacsvox-buffer-select ))))
       map)
     t (lambda nil (emacsvox-icon 'repeat-end))
     emacsvox-buffer-select-help)))

(provide 'emacsvox-speak-windows)

;;; emacsvox-speak-windows.el ends here
