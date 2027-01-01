;;; emacsvox-speak-time.el --- Time and date speech -*- lexical-binding: t; -*-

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

;; Time and date speech.
;; The core speech facade retains activation in its established order.

;;; Code:

(require 'cl-lib)
(require 'tts-speak)
(require 'emacsvox-speak-messages)
(require 'emacsvox-aural-submission)

(defvar ido-case-fold)
(defvar emacsvox-last-message)
(declare-function emacsvox-speak-line "emacsvox-speak" (&optional arg))
(declare-function emacsvox-icon "emacsvox-sounds" (icon))
(declare-function calendar-cursor-to-nearest-date "cal-move" ())
(declare-function bounds-of-thing-at-point "thingatpt" (thing))

;;; Minibuffer Helpers:
;;;###autoload
(defun emacsvox-filter-after ()
  "Add after:today filter"
  (interactive)
  (insert (format " after:%s" (format-time-string "%Y/%m/%d")))
  (emacsvox-icon 'yank-object)
  (emacsvox-speak-line))

;;;###autoload
(defun emacsvox-filter-before ()
  "Add before:today filter"
  (interactive)
  (insert (format " before:%s" (format-time-string "%Y/%m/%d")))
  (emacsvox-icon 'yank-object)
  (emacsvox-speak-line))

;;;   Speak misc information e.g. time, version, current-kill  etc

(defcustom emacsvox-speak-time-format
  "%l %M%p on %A %B %_e"
  "Format string that specifies how the time should be spoken.
See the documentation for function
`format-time-string'"
  :group 'emacsvox
  :type 'string)

(defcustom emacsvox-speak-time-brief-format
  "%l %M"
  "Format for time in brief."
  :group 'emacsvox
  :type 'string)

(defvar emacsvox-speak-zoneinfo-directory
  "/usr/share/zoneinfo/"
  "Directory containing timezone data.")

(defun emacsvox-speak-time--zone-file-p (file time)
  "Return non-nil if FILE contains time zone data Emacs can use at TIME."
  ;; An unreadable or invalid zone can silently format as UTC.
  (and (not (file-remote-p file))
       (file-regular-p file)
       (condition-case nil
           (and (with-temp-buffer
                  (insert-file-contents-literally file nil 0 4)
                  (equal (buffer-string) "TZif"))
                (not (string-empty-p (format-time-string "%Z" time file))))
         (file-error nil))))

(defun emacsvox-speak-world-clock (zone &optional set)
  "Speak the current date, time and UTC offset in ZONE.
Choose a file under `emacsvox-speak-zoneinfo-directory' or supply
a time zone rule from Lisp.  When SET is (16), as with two
universal prefixes, also use ZONE as the time zone for Emacs."
  (interactive
   (list
    (let ((completion-ignore-case t)
          (ido-case-fold t)
          (read-file-name-completion-ignore-case t))
      (expand-file-name
       (read-file-name "Timezone: " emacsvox-speak-zoneinfo-directory)
       emacsvox-speak-zoneinfo-directory))
    current-prefix-arg))
  (let* ((now (current-time))
         (directory (file-name-as-directory
                     (expand-file-name emacsvox-speak-zoneinfo-directory)))
         (zone (if (not (file-name-absolute-p zone)) zone
                 (let ((file (expand-file-name zone)))
                   (unless (emacsvox-speak-time--zone-file-p file now)
                     (user-error "Select a valid time zone file"))
                   file)))
         (name (cond ((string-prefix-p directory zone) (substring zone (length directory)))
                     ((file-name-absolute-p zone) (file-name-nondirectory zone))
                     (t zone)))
         (text (concat (format-time-string emacsvox-speak-time-format now zone)
                       " in " name (format-time-string ", %Z, %z" now zone))))
    (when (equal set '(16)) (setenv "TZ" zone))
    (emacsvox-icon 'open-object)
    (tts-speak text)))

(defun emacsvox-speak-brief-time ()
  "Time in brief"
  (interactive)

  (emacsvox-icon 'tick-tick)
  (emacsvox-pip (format-time-string emacsvox-speak-time-brief-format)))

(defun emacsvox-speak-time (&optional world)
  "Speak the time on the main speech stream.
The reading is also available via \\[emacsvox-view-notifications].
With one universal prefix, choose a time zone for this reading.
With two, also set the time zone for Emacs."
  (interactive "P")

  (emacsvox-icon 'time)
  (cond
   (world (call-interactively 'emacsvox-speak-world-clock))
   (t
    (let ((time-string
           (format-time-string emacsvox-speak-time-format
                               (current-time) (getenv "TZ"))))
      (emacsvox-log-notification time-string)
      (setq emacsvox-last-message time-string)
      (tts-speak time-string)))))

(defsubst ems--seconds-to-duration (sec)
  "Return seconds formatted as time if valid, otherwise return as is."
  (let ((v (car  (read-from-string sec))))
    (cond
     ((and (numberp v) (not (cl-minusp v)))
      (format-seconds "%.2h:%.2m:%.2s%z" v))
     (t sec))))

(defsubst ems--duration-to-seconds (d)
  "Convert hh:mm:ss to seconds."
  (let*
      ((sign (string-match "^-" d))
       (v
        (mapcar
         #'car
         (mapcar
          #'read-from-string
          (split-string (if sign (substring d 1) d) ":")))))
    (* (if sign -1 1)
       (+
        (* 3600 (or  (cl-first v) 0))
        (* 60 (or  (cl-second v) 0))
        (or  (cl-third v) 0)))))

(defsubst ems--format-clock (s)
  "Seconds -> mm:ss"
  (format "%02d:%02d" (floor (/ s 60)) (% (floor s) 60)))

(defun emacsvox-speak-time--read-number (prompt)
  "Offer the full number at point as editable text with PROMPT."
  (read-minibuffer prompt
                   (when-let* ((span (bounds-of-thing-at-point 'number)))
                     (buffer-substring (car span) (cdr span)))))

(defun emacsvox-speak-time--conversion (text)
  "Display and return TEXT, reading it once for an interactive conversion."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text))
  (when (and (fboundp 'ems-interactive-p)
             (or (ems-interactive-p 'emacsvox-speak-seconds-since-epoch)
                 (ems-interactive-p 'emacsvox-speak-milliseconds-since-epoch)
                 (ems-interactive-p 'emacsvox-speak-microseconds-since-epoch)
                 (ems-interactive-p 'emacsvox-speak-date-as-seconds)))
    (emacsvox-aural-submit text :module 'core :occasion 'inspection
                           :facts '(:role field :field-kind summary)))
  text)

(defun emacsvox-speak-seconds-since-epoch (seconds)
  "Read the date and time SECONDS after the Unix epoch."
  (interactive
   (list (emacsvox-speak-time--read-number "Seconds: ")))
  (emacsvox-speak-time--conversion (format-time-string emacsvox-speak-time-format seconds)))

(defun emacsvox-speak-time--seconds (ticks frequency)
  "Convert TICKS at FREQUENCY to seconds, keeping exact fractions."
  (if (and (integerp ticks) (not (zerop (% ticks frequency))))
      (cons ticks frequency)
    (/ ticks frequency)))

(defun emacsvox-speak-microseconds-since-epoch (ms)
  "Read the date and time MS microseconds after the Unix epoch."
  (interactive
   (list (emacsvox-speak-time--read-number "Microseconds: ")))
  (emacsvox-speak-seconds-since-epoch (emacsvox-speak-time--seconds ms 1000000)))

(defun emacsvox-speak-milliseconds-since-epoch (ms)
  "Read the date and time MS milliseconds after the Unix epoch."
  (interactive
   (list (emacsvox-speak-time--read-number "Milliseconds: ")))
  (emacsvox-speak-seconds-since-epoch (emacsvox-speak-time--seconds ms 1000)))

(defun emacsvox-speak-date-as-seconds (time)
  "Return TIME in seconds since the Unix epoch and copy the value.
Enter a date and optional time.  A date alone means local midnight."
  (interactive "sTime: ")
  (let* ((result (float-time (date-to-time time)))
         (text (number-to-string result)))
    (kill-new text)
    (emacsvox-speak-time--conversion text)
    result))

;;;   speak message at time

(defun emacsvox-speak-message-at-time (time message)
  "Speak message at specified time.
Provides simple stop watch functionality.
See documentation for command run-at-time for details on time-spec."
  (interactive (list (read-from-minibuffer "Time specification:  ")
                     (read-from-minibuffer "Message: ")))
  (run-at-time
   time nil
   (lambda (text)
     (emacsvox-aural-submit-notification
      text :module 'core :delivery-policy 'ordered
      :compatibility-actions
      (list (emacsvox-aural-compatibility-icon 'alarm 'after)
            (emacsvox-aural-compatibility-icon 'reminder-chime 'after))))
   message)
  (message "Set alarm for %s" time)
  (emacsvox-icon 'button))

;;; Date prompts:

(defun emacsvox-speak-collect-date (prompt time-format-string)
  "Read a date with PROMPT and format the default with TIME-FORMAT-STRING.
Offer the nearest date in Calendar without moving point.  Elsewhere
offer today's date."
  (let* ((time (when (eq major-mode 'calendar-mode)
                 (pcase-let ((`(,month ,day ,year)
                              (save-excursion (calendar-cursor-to-nearest-date))))
                   (encode-time 0 0 0 day month year))))
         (default (format-time-string time-format-string time)))
    (read-from-minibuffer prompt default nil nil nil default)))

(defun emacsvox-speak-read-date-year/month/date ()
  "Return today as yyyy/mm/dd"
  (emacsvox-speak-collect-date "Date:"
                               "%Y/%m/%d"))

(defun emacsvox-speak-date-YearMonthDate ()
  "Return today as yyyymmdd"
  (emacsvox-speak-collect-date "Date:"
                               "%Y%m%d"))

(defun emacsvox-speak-date-month/date ()
  "Return today as mm/dd"
  (emacsvox-speak-collect-date "Date:"
                               "%m/%d"))

(defun emacsvox-speak-year-month-date ()
  "Return today as yyyy-mm-dd"
  (emacsvox-speak-collect-date "Date:"
                               "%Y-%m-%d"))

(provide 'emacsvox-speak-time)

;;; emacsvox-speak-time.el ends here
