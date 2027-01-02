;;; emacsvox-calendar.el --- Speech enable Calendar -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Calendar, Spoken Output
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
;; This module speech enables the Emacs Calendar.  Speech enabling is
;; not the same as speaking the screen: This is an excellent example
;; of the advantages of speech-enabled interaction.
;;; Code:

;;; Forward variable declarations:

(defvar calendar-latitude)
(defvar calendar-longitude)
(defvar calendar-standard-time-zone-name)
(defvar calendar-daylight-savings-starts)
(defvar calendar-daylight-savings-ends)
(defvar gmaps-my-address)
(defvar gmaps-my-location)
(declare-function gmaps--location-p "gmaps" (object))
(declare-function gmaps--location-address "gmaps" (location))
(declare-function gmaps--location-lat-lng "gmaps" (location))

;;  required modules
;;; Code:
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'calendar)
(require 'solar)
(require 'g-utils)
(require 'appt)

;;;   personalities
(voice-setup-add-map
 '(
   (calendar-today voice-bolden)
   (holiday voice-brighten-extra)
   (diary voice-bolden)
   ))

(defvar emacsvox-calendar-mark-personality 'voice-bolden
  "Personality to use when showing marked calendar entries.")

;;;   functions:
(defun emacsvox-calendar-sort-diary-entries ()
  "Sort entries in diary entries list."
  
  (when(and  (boundp 'diary-entries-list)
             diary-entries-list)
    (setq diary-entries-list
          (sort  diary-entries-list
                 #'(lambda (a b)
                     (string-lessp (cadr a) (cadr b)))))))

(defun emacsvox-calendar-entry-marked-p()
  "Check if diary entry is marked. "
  (memq 'diary
        (delq nil
              (mapcar
               #'(lambda (overlay)
                   (overlay-get overlay 'face))
               (overlays-at (point))))))

(defun emacsvox-calendar--date ()
  "Return the date at point with its diary voice."
  (let ((date (calendar-date-string (calendar-cursor-to-date t))))
    (if (emacsvox-calendar-entry-marked-p)
        (propertize date 'personality emacsvox-calendar-mark-personality)
      date)))

(defun emacsvox-calendar-speak-date()
  "Speak the date under point when called in Calendar Mode. "
  (interactive)
  (tts-with-punctuations 'some (tts-speak (emacsvox-calendar--date))))

;;;   Advice:

(defun emacsvox--advice-calendar-exchange-point-and-mark-after (&rest _)
  "Speak the date after interactively exchanging point and mark."
  (when (ems-interactive-p 'calendar-exchange-point-and-mark)
    (emacsvox-icon 'large-movement) (emacsvox-calendar-speak-date)))

(advice-add
 'calendar-exchange-point-and-mark :after
 #'emacsvox--advice-calendar-exchange-point-and-mark-after
 '((name . emacsvox)))

(defun emacsvox--advice-calendar-set-mark-after (&rest _)
  "Speak the date after interactively setting the Calendar mark."
  (when (ems-interactive-p 'calendar-set-mark)
    (emacsvox-icon 'mark-object) (emacsvox-calendar-speak-date)))

(advice-add
 'calendar-set-mark :after #'emacsvox--advice-calendar-set-mark-after
 '((name . emacsvox)))

(add-hook 'calendar-mode-hook
          'emacsvox-calendar-setup)

(cl-loop
 for target in
 '(diary-fancy-display diary-simple-display diary-list-entries)
 for function = (intern (format "emacsvox--advice-%s-around" target))
 do
 (eval
  `(progn
     (defun ,function (orig-fun &rest args)
       "Control spoken messages while displaying diary entries."
       (let ((emacsvox-speak-messages
              (and (not (ems-interactive-p ',target)) emacsvox-speak-messages)))
         (apply orig-fun args)))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(defun emacsvox--advice-diary-add-to-list-around (original date text specifier &rest args)
  "Keep speech marks when ORIGINAL lists TEXT for DATE and SPECIFIER.
The first of ARGS points to the diary entry, before its attributes
and comments are stripped for display."
  (let ((marker (car args)))
    (when (and (stringp text) (not (string-empty-p text)) (markerp marker)
               (eq (marker-buffer marker) (current-buffer))
               (<= (point-min) marker) (< marker (point)))
      (let ((start (marker-position marker)) (end (point)))
        (setq text
              (save-excursion
                (save-match-data
                  (goto-char start)
                  (let ((case-fold-search nil))
                    (if (search-forward text end t)
                        (emacsvox--protect-choice-text text (- (point) (length text)) (point))
                      ;; A generated value may no longer have the same offsets.
                      (emacsvox--text-for-insertion
                       (emacsvox--filter-kill start end (lambda () text)))))))))))
  (apply original date text specifier args))

(advice-add 'diary-add-to-list :around #'emacsvox--advice-diary-add-to-list-around
            '((name . emacsvox)))

(defun emacsvox-calendar--read-entries (entries)
  "Read the dates and matching ENTRIES returned by the simple display."
  (with-temp-buffer
    (let (last-date)
      (dolist (entry entries)
        (unless (equal last-date (car entry))
          (setq last-date (car entry))
          (insert (calendar-date-string last-date) "\n"))
        (insert (cadr entry) "\n")))
    (emacsvox-speak-buffer)))

(defun emacsvox--advice-diary-view-entries-around (original &rest args)
  "Read only the entries found by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'diary-view-entries))
      (apply original args)
    (let* ((emacsvox-speak-messages nil)
           (previous (get-buffer diary-fancy-buffer))
           (tick (and previous (buffer-chars-modified-tick previous)))
           (entries (apply original args))
           (display (get-buffer diary-fancy-buffer)))
      (tts-with-punctuations 'some
        (cond
         ((not (seq-some (lambda (entry) (not (string-empty-p (cadr entry)))) entries))
          (tts-speak "No diary entries."))
         ((and display (or (not (eq display previous))
                           (/= tick (buffer-chars-modified-tick display))))
          (with-current-buffer display (emacsvox-speak-buffer)))
         (t (emacsvox-calendar--read-entries entries))))
      entries)))

(advice-add
 'diary-view-entries :around #'emacsvox--advice-diary-view-entries-around
 '((name . emacsvox)))

(defun emacsvox-calendar--buffer ()
  "Return the buffer Calendar uses to display marks."
  (if (fboundp 'calendar-get-buffer) (calendar-get-buffer) (get-buffer calendar-buffer)))

(defun emacsvox--advice-calendar-mark-visible-date-after (date &rest _)
  "Apply the Calendar mark personality to DATE without moving point."
  (when (and (calendar-date-is-valid-p date)
             (fboundp 'emacsvox--refresh-overlay-property))
    (with-current-buffer (emacsvox-calendar--buffer)
      (save-excursion
        (calendar-cursor-to-visible-date date)
        ;; Use the same record as the face on the mark.  Unmarking can
        ;; then restore the original voice even with a custom personality.
        (emacsvox--refresh-overlay-property
         (current-buffer) (1- (point)) (1+ (point))
         'personality 'emacsvox--overlay-personality
         (lambda (_) emacsvox-calendar-mark-personality))))))

(advice-add
 'calendar-mark-visible-date :after
 #'emacsvox--advice-calendar-mark-visible-date-after
 '((name . emacsvox)))

(defun emacsvox-calendar--clear-mark-voices (&rest _)
  "Clear voices left by character marks and marks without a voiced face."
  (when (fboundp 'emacsvox--mirror-overlay-voice)
    (with-current-buffer (emacsvox-calendar--buffer)
      (emacsvox--mirror-overlay-voice (current-buffer) (point-min) (point-max)))))

(advice-add 'calendar-unmark :after #'emacsvox-calendar--clear-mark-voices
            '((name . emacsvox)))

(defvar emacsvox-calendar-mode-line-format
  '((calendar-date-string (calendar-current-date))  "Calendar")
  "Mode line format for calendar  with Emacsvox.")

(defvar emacsvox-calendar-header-line-format
  '((:eval (calendar-date-string (calendar-cursor-to-date t))))
  "Header line used by Emacsvox in calendar.")

(cl-declaim (special calendar-mode-line-format))
(setq calendar-mode-line-format
      emacsvox-calendar-mode-line-format)

(defun emacsvox--advice-calendar-after (&rest _)
  "Announce yourself."
  (when (ems-interactive-p 'calendar)
    (emacsvox-icon 'open-object)
    (when emacsvox-use-header-line
      (setq header-line-format
            '((:eval
               (calendar-date-string (calendar-cursor-to-date t))))))
    (setq calendar-mode-line-format
          emacsvox-calendar-mode-line-format)
    (tts-with-punctuations 'some (emacsvox-speak-mode-line))))

(advice-add
 'calendar :after #'emacsvox--advice-calendar-after
 '((name . emacsvox)))

(defun emacsvox-calendar--months ()
  "Return the first and last visible (MONTH . YEAR) pairs."
  (list (calendar-increment-month-cons -1)
        (calendar-increment-month-cons (- (or (bound-and-true-p calendar-total-months) 3) 2))))

(defun emacsvox-calendar--move (command icon original args)
  "Read the resulting date of COMMAND, using ICON only after movement.
Pass ARGS through to ORIGINAL.  Scrolling can change the visible
months while keeping the same date selected."
  (if (not (ems-interactive-p command))
      (apply original args)
    (let* ((event (car (last args)))
           (buffer (if (and (consp event) (symbolp (car event)) (event-start event))
                       (calendar-event-buffer event)
                     (current-buffer)))
           (start (with-current-buffer buffer (calendar-cursor-to-date)))
           (months (with-current-buffer buffer (emacsvox-calendar--months))))
      (prog1 (apply original args)
        (with-current-buffer buffer
          (let* ((now (emacsvox-calendar--months))
                 (scrolled (not (equal months now)))
                 (moved (not (equal start (calendar-cursor-to-date)))))
            (cond
             ((and scrolled (not moved))
              (tts-with-punctuations 'some
                (tts-speak
                 (concat
                  (mapconcat (lambda (pair)
                               (format "%s %d" (calendar-month-name (car pair)) (cdr pair)))
                             now " to ")
                  ". " (emacsvox-calendar--date)))))
             ((or moved (not (memq command '(calendar-show-more-months
                                             calendar-show-fewer-months))))
              (emacsvox-calendar-speak-date)))
            (when (or moved scrolled) (emacsvox-icon icon))))))))

(cl-loop
 for (target icon) in
 '((calendar-goto-date select-object)
   (calendar-goto-today select-object)
   (calendar-backward-day select-object)
   (calendar-forward-day select-object)
   (calendar-backward-week paragraph)
   (calendar-forward-week paragraph)
   (calendar-backward-month section)
   (calendar-forward-month section)
   (calendar-backward-year large-movement)
   (calendar-forward-year large-movement)
   (calendar-beginning-of-week paragraph)
   (calendar-beginning-of-month section)
   (calendar-beginning-of-year large-movement)
   (calendar-end-of-week paragraph)
   (calendar-end-of-month section)
   (calendar-end-of-year large-movement)
   (calendar-other-month section)
   (calendar-scroll-left section)
   (calendar-scroll-right section)
   (calendar-scroll-left-three-months large-movement)
   (calendar-scroll-right-three-months large-movement)
   (calendar-scroll-calendar-left large-movement)
   (calendar-scroll-calendar-right large-movement)
   (calendar-show-more-months section)
   (calendar-show-fewer-months section))
 for function = (intern (format "emacsvox--advice-%s-around" target))
 when (fboundp target) do
 (eval
  `(progn
     (defun ,function (original &rest args)
       "Speak and cue an interactive Calendar movement."
       (emacsvox-calendar--move ',target ',icon original args))
     (advice-add
      ',target :around #',function '((name . emacsvox))))))

(defun emacsvox--advice-calendar-exit-after (&rest _)
  "Cue an interactive Calendar exit and speak the resulting mode line."
  (when (ems-interactive-p 'calendar-exit)
    (emacsvox-icon 'close-object)
    (emacsvox-speak-mode-line)))

(advice-add
 'calendar-exit :after #'emacsvox--advice-calendar-exit-after
 '((name . emacsvox)))

(defvar emacsvox-calendar-user-input nil
  "Records last user input to calendar")

(defun emacsvox--advice-calendar-read-around (orig-fun &rest args)
  "Record and return the value read by ORIG-FUN."
  (let ((result (apply orig-fun args)))
    (setq emacsvox-calendar-user-input result)
    result))

(advice-add
 'calendar-read :around #'emacsvox--advice-calendar-read-around
 '((name . emacsvox)))

(defun emacsvox-calendar--confirm (text)
  "Show and speak the command result TEXT once."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text)
    (tts-speak text)))

(defun emacsvox-calendar--entry-description (command date mark)
  "Describe the new diary line for COMMAND, using DATE and MARK from Calendar."
  (pcase command
    ('diary-insert-block-entry
     (when mark
       (when (< (calendar-absolute-from-gregorian mark)
                (calendar-absolute-from-gregorian date))
         (cl-rotatef date mark))
       (format "Block diary entry from %s to %s"
               (calendar-date-string date nil t) (calendar-date-string mark nil t))))
    ('diary-insert-cyclic-entry
     ;; Calendar reads the interval with calendar-read-sexp.  The old
     ;; calendar-read cache can contain an unrelated answer.
     (save-match-data
       (save-excursion
         (when (re-search-backward "(diary-cyclic \\([0-9]+\\) " (pos-bol) t)
           (format "Insert cyclic diary entry that repeats every %s days"
                   (match-string-no-properties 1))))))
    ('diary-insert-anniversary-entry
     (format "Anniversary entry for %s" (calendar-date-string date)))
    ('diary-insert-weekly-entry
     (format "Weekly diary entry for %s" (calendar-day-name date)))
    ('diary-insert-yearly-entry
     (format "Yearly diary entry for %s %s" (calendar-month-name (car date)) (cadr date)))
    ('diary-insert-monthly-entry
     (format "Monthly diary entry for %s" (cadr date)))))

(defun emacsvox-calendar--insert-entry (command original &rest args)
  "Describe the entry COMMAND created after ORIGINAL succeeds with ARGS."
  (if (not (ems-interactive-p command)) (apply original args)
    (let* ((date (calendar-cursor-to-date))
           (mark (car calendar-mark-ring))
           (file (expand-file-name diary-file))
           (before (find-buffer-visiting file))
           (tick (and before (buffer-chars-modified-tick before))))
      (prog1 (apply original args)
        ;; The selected window can show the diary while the current
        ;; buffer is still Calendar.
        (when-let* ((diary (find-buffer-visiting file)))
          (with-current-buffer diary
            (when (if (eq before diary)
                      (/= tick (buffer-chars-modified-tick))
                    (buffer-modified-p))
              (emacsvox-icon 'open-object)
              (if-let* ((text (emacsvox-calendar--entry-description command date mark)))
                  (emacsvox-calendar--confirm text)
                (emacsvox-speak-line)))))))))

(dolist (command '(diary-insert-entry diary-insert-weekly-entry diary-insert-monthly-entry
                   diary-insert-yearly-entry diary-insert-anniversary-entry
                   diary-insert-cyclic-entry diary-insert-block-entry))
  (advice-add command :around (apply-partially #'emacsvox-calendar--insert-entry command)
              '((name . emacsvox))))

(defun emacsvox-calendar--day-count (command original &rest args)
  "Speak the day count from an interactive COMMAND once.
ORIGINAL returns the message it displayed for ARGS."
  (let* ((interactive (ems-interactive-p command))
         (emacsvox-speak-messages nil)
         (result (apply original args)))
    (when (and interactive (stringp result))
      (if (eq command 'calendar-goto-day-of-year)
          (tts-speak (concat (emacsvox-calendar--date) ". " result))
        (tts-speak result)))
    result))

(dolist (command '(calendar-count-days-region calendar-print-day-of-year
                   calendar-goto-day-of-year))
  (advice-add command :around (apply-partially #'emacsvox-calendar--day-count command)
              '((name . emacsvox))))

(defun emacsvox--advice-diary-mark-entries-around (orig-fun &rest args)
  "Run ORIG-FUN once with spoken messages silenced."
  (ems-with-messages-silenced
   (apply orig-fun args)))

(advice-add
 'diary-mark-entries :around #'emacsvox--advice-diary-mark-entries-around
 '((name . emacsvox)))

;;;  Global sunrise/sunset wizard:

(defun emacsvox-calendar-sunrise-sunset (address &optional arg)
  "Display sunrise/sunset for specified address."
  (interactive
   (list
    (read-from-minibuffer "Address: ")
    current-prefix-arg))
  (let* ((geo (gmaps-address-geocode address))
         (calendar-latitude (g-json-get 'lat geo))
         (calendar-longitude (g-json-get 'lng geo))
         (calendar-time-zone
          (solar-get-number
           "Enter difference from Coordinated Universal Time (in minutes): "))
         ;; The requested offset already specifies local time.  The
         ;; daylight saving rules at home need not apply here.
         (calendar-daylight-savings-starts nil)
         (calendar-daylight-savings-ends nil)
         (calendar-standard-time-zone-name
          (cond ((zerop calendar-time-zone) "UTC")
                ((< calendar-time-zone 0)
                 (format "UTC%dmin" calendar-time-zone))
                (t (format "UTC+%dmin" calendar-time-zone))))
         (date (if arg (calendar-read-date) (calendar-current-date)))
         (date-string (calendar-date-string date t))
         (time-string (solar-sunrise-sunset-string date 'nolocation))
         (text (format "%s: %s at %s" date-string time-string address)))
    (if (ems-interactive-p 'emacsvox-calendar-sunrise-sunset)
        (progn (emacsvox-calendar--confirm text) text)
      (message "%s" text))))

;;;   keymap

(defun emacsvox-calendar-setup()
  "Set up appropriate bindings for calendar"
  
  (save-current-buffer
    (set-buffer calendar-buffer)
    (local-unset-key emacsvox-prefix)
    (define-key calendar-mode-map (kbd "gG") 'emacsvox-google-search-before)
    (define-key calendar-mode-map (kbd "gg") 'emacsvox-google-search-after)
    (define-key calendar-mode-map "v" 'diary-view-entries)
    (define-key calendar-mode-map "\M-s" 'emacsvox-calendar-sunrise-sunset)
    (define-key calendar-mode-map  "\C-e." 'emacsvox-calendar-speak-date)
    (define-key calendar-mode-map  "\C-ee"
                'calendar-end-of-week)))

(define-key calendar-mode-map (kbd "gy") 'emacsvox-empv-yt-after)
(define-key calendar-mode-map (kbd "gY") 'emacsvox-empv-yt-before)
;;;   Appointments:

;;;  take over and speak the appointment

;; For the present, we just take over and speak the appointment.

(cl-declaim (special appt-display-duration))
(setq appt-display-duration 90)

(defun emacsvox-appt-speak-appointment (minutes-left new-time message)
  "Speak the appointment in addition to  displaying it visually."
  (emacsvox-icon 'alarm)
  (message "%s"
           (string-join
            (cl-mapcar (lambda (minutes text)
                         (concat (appt-mode-line (list minutes)) ". " text))
                       (ensure-list minutes-left) (ensure-list message))
            ". "))
  (appt-disp-window minutes-left new-time message))

(defun emacsvox-appt-delete-display ()
  "Function to delete appointment message"
  
  (when (get-buffer appt-buffer-name)
    (with-current-buffer appt-buffer-name
      (let ((inhibit-read-only t))
        (erase-buffer)
        (set-buffer-modified-p nil)))))

(cl-declaim (special appt-delete-window
                     appt-disp-window-function))

(setq appt-disp-window-function 'emacsvox-appt-speak-appointment)
(setq appt-delete-window 'emacsvox-appt-delete-display)

;;;###autoload
(defun emacsvox-appt-repeat-announcement ()
  "Speaks the most recently displayed appointment message if any."
  (interactive)
  
  (let ((buffer (get-buffer appt-buffer-name)))
    (if (and buffer (> (buffer-size buffer) 0))
        (with-current-buffer buffer (emacsvox-speak-buffer))
      (emacsvox-calendar--confirm "No appointments are currently displayed"))))

(defun emacsvox--advice-appt-add-around (original time text &rest args)
  "Confirm TIME and TEXT only if ORIGINAL adds a pending alarm with ARGS."
  (let ((interactive (ems-interactive-p 'appt-add)))
    ;; appt-add returns nil for duplicates.  Its next timer check
    ;; discards times earlier than the current minute.
    (let ((result (apply original time text args)))
      (when (and interactive result)
        (let ((now (decode-time)))
          (when (>= (appt-convert-time time)
                    (+ (* 60 (decoded-time-hour now)) (decoded-time-minute now)))
            (emacsvox-calendar--confirm (format "Set alarm %s at %s" text time)))))
      result)))

(advice-add
 'appt-add :around #'emacsvox--advice-appt-add-around
 '((name . emacsvox)))

;;;  Use GWeb if available for configuring sunrise/sunset coords

(defun emacsvox-calendar--home-coordinates ()
  "Return the coordinates already resolved for the configured home address."
  (when (and (stringp (bound-and-true-p gmaps-my-address))
             (bound-and-true-p gmaps-my-location)
             (fboundp 'gmaps--location-p)
             (gmaps--location-p gmaps-my-location)
             (equal (gmaps--location-address gmaps-my-location) gmaps-my-address))
    (let ((location (gmaps--location-lat-lng gmaps-my-location)))
      (and (numberp (g-json-get 'lat location))
           (numberp (g-json-get 'lng location))
           location))))

(defun emacsvox-calendar-setup-sunrise-sunset ()
  "Set up geo-coordinates using Google Maps reverse geocoding.
To use, configure variable gmaps-my-address via M-x customize-variable."
  (interactive)
  (if-let* ((location (emacsvox-calendar--home-coordinates)))
      (setq calendar-latitude (g-json-get 'lat location)
            calendar-longitude (g-json-get 'lng location))
    (message "First customize gmaps-my-address.")))

(defun emacsvox--advice-calendar-sunrise-sunset-around (orig-fun &rest args)
  "Read the native result of ORIG-FUN with ARGS, naming only a matching address."
  (if (not (ems-interactive-p 'calendar-sunrise-sunset))
      (apply orig-fun args)
    (let* ((home (emacsvox-calendar--home-coordinates))
           (result
            (let ((emacsvox-speak-messages nil))
              (if (and home (equal calendar-latitude (g-json-get 'lat home))
                       (equal calendar-longitude (g-json-get 'lng home)))
                  (let ((calendar-location-name gmaps-my-address))
                    (apply orig-fun args))
                (apply orig-fun args)))))
      (when (stringp result) (tts-speak result))
      result)))

(advice-add
 'calendar-sunrise-sunset :around
 #'emacsvox--advice-calendar-sunrise-sunset-around
 '((name . emacsvox)))

;;;  Holiday and lunar phase results

(defvar emacsvox--message-presenter)

(defun emacsvox-calendar--lookup (command original &rest args)
  "Read only the result of COMMAND, in a message or a new display.
ORIGINAL may leave the old display untouched when ARGS match no entries."
  (if (or (not (ems-interactive-p command))
          (and (eq command 'calendar-cursor-holidays) (mouse-event-p (cadr args))))
      (apply original args)
    (let* ((name (if (memq command '(calendar-lunar-phases lunar-phases))
                     lunar-phases-buffer holiday-buffer))
           (previous (get-buffer name))
           (tick (and previous (buffer-chars-modified-tick previous)))
           (last-message nil)
           (result
            (let ((emacsvox--message-presenter
                   (lambda (_args text) (setq last-message text) t)))
              (apply original args)))
           (display (get-buffer name)))
      (cond
       ((and display (or (not (eq previous display))
                         (/= tick (buffer-chars-modified-tick display))))
        (with-current-buffer display
          (emacsvox-icon 'open-object)
          (emacsvox-speak-buffer)))
       ((stringp result) (tts-speak result))
       ((stringp last-message) (tts-speak last-message)))
      result)))

(dolist (command '(calendar-cursor-holidays calendar-list-holidays holidays
                   calendar-lunar-phases lunar-phases))
  (advice-add command :around (apply-partially #'emacsvox-calendar--lookup command)
              '((name . emacsvox))))

(provide 'emacsvox-calendar)
;;;  emacs local variables

;;; emacsvox-calendar.el ends here
