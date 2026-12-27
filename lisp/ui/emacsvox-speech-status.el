;;; emacsvox-speech-status.el --- Inspect speech in the current buffer -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, multimedia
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

;; Check which voices spoke and which Omnivox dictionaries matched.
;; The report asks running workers before announcing itself.  It works
;; with logging off and omits speech text, dictionary entries and replacements.
;; Review local paths and device names before sharing it.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'emacsvox-aural-ui)
(require 'emacsvox-aural-inspection)

(defvar tts-speaker-process)
(defvar tts-notify-process)
(defvar tts-speech-rate)
(defvar tts-split-caps)
(defvar emacsvox-reading-language)
(defvar emacsvox-frame-speech--active)
(defvar omnivox-last-realized-routes)
(declare-function emacsvox-frame-speech--with-origin "emacsvox-frame-speech"
                  (owner function &rest args))
(declare-function tts-notify-process "tts-speak" ())
(declare-function tts--punctuation-mode-description "tts-speak" (&optional state))
(declare-function omnivox--send-control-request "omnivox-voices" (process request callback &optional timeout))

(defvar-local emacsvox-speech-status--cycle nil
  "Source rows and worker replies for one refresh of this report.")

(defun emacsvox-speech-status--label (value &optional bound)
  "Return a plain, single-line VALUE within BOUND bytes, or nil."
  (and (stringp value) (<= 1 (string-bytes value) (or bound 512))
       (not (string-match-p "[[:cntrl:]\u2028\u2029\u202a-\u202e\u2066-\u2069]" value))
       (substring-no-properties value)))

(defun emacsvox-speech-status--live-p (process)
  "Return non-nil if PROCESS can still answer for this connection."
  (and (processp process) (process-live-p process)
       (not (process-get process 'tts--speech-process-retiring))
       (not (process-get process 'omnivox-library-retired))))

(defun emacsvox-speech-status--process (role)
  "Return the existing worker for ROLE, including shared notifications."
  (if (eq role 'main) (bound-and-true-p tts-speaker-process)
    (if (fboundp 'tts-notify-process) (tts-notify-process)
      (bound-and-true-p tts-notify-process))))

(defun emacsvox-speech-status--source-rows ()
  "Describe this buffer without reading its text or filename."
  (list
   (cons "Reading policy"
         (format "%s. %s" major-mode
                 (if (fboundp 'tts--punctuation-mode-description)
                     (tts--punctuation-mode-description)
                   "Punctuation unavailable")))
   (cons "Reading language"
         (or (emacsvox-speech-status--label (bound-and-true-p emacsvox-reading-language) 64)
             "Usual voice and automatic routing"))
   (cons "Speech settings"
         (format "Rate %s. Split capitals %s"
                 (if (numberp (bound-and-true-p tts-speech-rate)) tts-speech-rate "unknown")
                 (if (bound-and-true-p tts-split-caps) "on" "off")))))

(defun emacsvox-speech-status--voice (engine voice)
  "Name the observed ENGINE and VOICE without guessing a missing identity."
  (format "%s, %s" (or (emacsvox-speech-status--label engine) "Unknown engine")
          (or (emacsvox-speech-status--label voice) "voice not reported")))

(defun emacsvox-speech-status--route (entry)
  "Explain how the resolver reached playback ENTRY."
  (let* ((selection (plist-get entry :selection))
         (failure (plist-get entry :first_failure))
         (engine (emacsvox-speech-status--label (plist-get failure :engine_id)))
         (choice
          (pcase (plist-get selection :reason)
            ("preferred" "Preferred voice")
            ("explicit_alternative" "Saved alternative")
            ("same_language_on_requested_engine" "Same language on the requested engine")
            ("preferred_engine" "Preferred engine order")
            ("global_default" "Default voice")
            ("language_tier" "Language match")
            ("fallback_engine" "Fallback engine order")
            (_ (if selection "Selection unavailable" "Direct speech"))))
         (why
          (pcase (plist-get failure :cause)
            ("engine_not_found" "engine missing")
            ("engine_unavailable" "engine unavailable")
            ("engine_failed" "synthesis failed")
            ("voice_not_found" "voice missing")
            ("voice_unavailable" "voice unavailable")
            ("text_unsupported" "voice could not read this text")
            ("no_matching_voice" "no matching voice")
            (_ (when failure "reason unavailable")))))
    (if why (format "%s. First choice %s" choice
                    (if engine (concat engine ", " why) why))
      choice)))

(defun emacsvox-speech-status--scopes (settings)
  "Describe dictionary selectors in SETTINGS, excluding all entries."
  (let ((scopes (plist-get settings :dictionaries)))
    (cond
     ((not (plist-member settings :dictionaries_enabled)) "Unavailable")
     ((not (plist-get settings :dictionaries_enabled)) "Off")
     ((not (and (proper-list-p scopes) (<= (length scopes) 64))) "Unavailable")
     ((null scopes) "None")
     (t (mapconcat
         (lambda (scope)
           (let ((app (emacsvox-speech-status--label (plist-get scope :application) 64))
                 (lang (emacsvox-speech-status--label (plist-get scope :language) 64)))
             (cond ((and app lang) (concat app " " lang))
                   (app (concat app ", all languages"))
                   (lang (concat lang ", all applications"))
                   (t "Global"))))
         scopes ". ")))))

(defun emacsvox-speech-status--punctuation (settings)
  "Describe the effective punctuation level and optional profile in SETTINGS."
  (let ((profile (emacsvox-speech-status--label (plist-get settings :profile) 32))
        (level (plist-get settings :punctuation)))
    (unless (member level '("none" "some" "most" "all"))
      (setq level "unknown"))
    (if profile (format "Punctuation %s, base %s" profile level)
      (concat "Punctuation " level))))

(defun emacsvox-speech-status--settings (settings)
  "Describe the effective punctuation and scope in SETTINGS."
  (let ((app (emacsvox-speech-status--label (plist-get settings :application) 64))
        (lang (emacsvox-speech-status--label (plist-get settings :language) 64))
        (rate (plist-get settings :rate)))
    (string-join
     (delq nil
           (list (emacsvox-speech-status--punctuation settings)
                 (and (numberp rate) (format "Rate %d" (round (* 100 rate))))
                 (if (plist-get settings :split_caps) "Split capitals on" "Split capitals off")
                 app lang))
     ". ")))

(defun emacsvox-speech-status--playback (entry &optional index)
  "Describe a playback ENTRY, using a single row for earlier INDEX."
  (let ((letter (equal (plist-get entry :kind) "letter"))
        (settings (plist-get entry :settings))
        (logical (emacsvox-speech-status--label (plist-get entry :logical_voice_id)))
        (dispatch (plist-get entry :dispatch_id)))
    (unless (and settings (member (plist-get entry :kind) '("letter" "timeline" "batch" "immediate")))
      (error "Invalid speech observation"))
    (let ((voice (emacsvox-speech-status--voice (plist-get entry :engine_id) (plist-get entry :voice_id)))
          (route (emacsvox-speech-status--route entry))
          (used (if letter "Bypassed for character review" (emacsvox-speech-status--scopes settings))))
      (if index
          (list (cons (format "Earlier speech %d" index)
                      (string-join (delq nil (list voice route
                                                   (unless letter (emacsvox-speech-status--punctuation settings))
                                                   (concat "Dictionaries used. " used)))
                                   ". ")))
        (list (cons "Last speech" voice)
              (cons "Why this voice" route)
              (cons "Last settings" (if letter "Character review bypassed prose punctuation"
                                      (emacsvox-speech-status--settings settings)))
              (cons "Dictionaries used" used)
              (cons "Speech source"
                    (string-join (delq nil (list (pcase (plist-get entry :kind)
                                                   ("letter" "Isolated letter")
                                                   ("timeline" "Structured speech")
                                                   ("immediate" "Immediate speech")
                                                   ("batch" "Queued speech"))
                                                 (and logical (concat "Named voice " logical))
                                                 (and (integerp dispatch) (format "Dispatch %d" dispatch))))
                                 ". ")))))))

(defun emacsvox-speech-status--device (device catalogue)
  "Describe DEVICE using a name from the same worker's CATALOGUE if available."
  (let* ((selection (plist-get device :selection))
         (connected (emacsvox-speech-status--label (plist-get device :connected) 1024))
         (id (or connected (emacsvox-speech-status--label (plist-get selection :id) 1024)))
         (found (and id (equal (plist-get catalogue :type) "audio_devices_v1")
                     (seq-find (lambda (row) (equal (plist-get row :id) id))
                               (plist-get catalogue :devices))))
         (name (emacsvox-speech-status--label (plist-get found :name))))
    (if (not device) "Device details unavailable"
      (concat (if (equal (plist-get selection :mode) "system_default")
                  "System default" "Selected device")
              (when id (concat ", " (or name id)))
              (unless connected ". No connection reported. Check the output device")))))

(defun emacsvox-speech-status--report (reply catalogue)
  "Extract only supported fields from REPLY and the optional device CATALOGUE."
  (let* ((current (plist-get reply :current))
         (recent (plist-get reply :recent))
         (version (emacsvox-speech-status--label (plist-get reply :server_version) 64))
         (backend (plist-get reply :audio_backend))
         (preferred (emacsvox-speech-status--label (plist-get reply :preferred_engine_id)))
         (channel (pcase (plist-get current :channel)
                    ("left" "Left channel")
                    ("right" "Right channel")
                    ("both" "Both channels"))))
    (unless (and (equal (plist-get reply :type) "speech_diagnostics_v1")
                 (memq (plist-get reply :history_incomplete) '(nil t))
                 (member backend '("pulse" "device" "null")) version current channel
                 (plist-member reply :recent) (proper-list-p recent) (<= (length recent) 4))
      (error "Incomplete speech status"))
    (append
     (when (plist-get reply :history_incomplete)
       '(("History" . "A playback start was missed. The latest entry may be older")))
     (if recent (emacsvox-speech-status--playback (car recent))
       '(("Last speech" . "No speech has started on this worker yet")))
     (list
      (cons "Output"
            (format "%s. %s" channel
                    (if (equal backend "null") "Null output consumes audio silently"
                      (concat (if (equal backend "pulse") "PulseAudio. " "")
                              (emacsvox-speech-status--device (plist-get reply :device) catalogue)))))
      (cons "Worker now" (emacsvox-speech-status--settings current))
      (cons "Eligible dictionaries" (emacsvox-speech-status--scopes current))
      (cons "Preferred engine" (or preferred "No explicit preference"))
      (cons "Running copy"
            (format "Omnivox %s. %s" version
                    (or (emacsvox-speech-status--label (plist-get reply :executable) 4096)
                        "Executable path unavailable"))))
     (cl-loop for entry in (cdr recent) for index from 1
              append (emacsvox-speech-status--playback entry index)))))

(defun emacsvox-speech-status--retained (process reason)
  "Describe existing observations on PROCESS when a live report lacks data.
REASON is a fixed local explanation.  Never copy a server error message."
  (let* ((caps (process-get process 'omnivox--control-capabilities))
         (version (emacsvox-speech-status--label (plist-get caps :server_version) 64))
         (device (process-get process 'omnivox-audio-device-status))
         (generation (process-get process 'tts--speech-process-generation))
         latest)
    (when (and (boundp 'omnivox-last-realized-routes) (hash-table-p omnivox-last-realized-routes))
      (maphash
       (lambda (_ route)
         ;; Legacy markers keep the process.  Choice receipts keep only
         ;; the name and generation, since a name can be reused.
         (when (and (if-let* ((owner (plist-get route :process)))
                        (eq owner process)
                      (and (integerp generation)
                           (eql generation (plist-get route :process-generation))
                           (equal (process-name process) (plist-get route :process-name))))
                    (plist-get route :time)
                    (or (not latest) (time-less-p (plist-get latest :time) (plist-get route :time))))
           (setq latest route)))
       omnivox-last-realized-routes))
    (append
     (list (cons "Status" reason)
           (cons "Running copy" (if version (concat "Omnivox " version ". Executable path unavailable")
                                  "Version and executable unavailable"))
           (cons "Last observed voice"
                 (if latest (emacsvox-speech-status--voice (plist-get latest :engine-id)
                                                           (plist-get latest :voice-id))
                   "No playback observation for this worker")))
     (when device (list (cons "Last known output"
                              (emacsvox-speech-status--device (plist-get device :state) nil))))
     '(("Unavailable" . "Live settings, fallback reasons and dictionary matches")))))

(defun emacsvox-speech-status--rows (group pairs)
  "Make stable spoken rows under GROUP from label and value PAIRS."
  (mapcar (lambda (pair) (list (cons group (car pair)) (vector group (car pair) (cdr pair)))) pairs))

(defun emacsvox-speech-status--group (role)
  "Return the table heading for the worker with ROLE."
  (if (eq role 'main) "Main" "Notification"))

(defun emacsvox-speech-status--render ()
  "Show completed worker rows without displacing the selected result."
  (emacsvox-aural-ui-refresh-tabulated
   (lambda ()
     (setq tabulated-list-entries
           (append (emacsvox-speech-status--rows "Buffer" (car emacsvox-speech-status--cycle))
                   (cl-loop for (role _process rows) in (cdr emacsvox-speech-status--cycle)
                            append (emacsvox-speech-status--rows
                                    (emacsvox-speech-status--group role) rows))
                   (emacsvox-speech-status--rows
                    "Help" '(("Recovery" . "Check output and volume. Use Aural Doctor for repairs")
                             ("Privacy" . "Review local paths and identifiers before sharing"))))))))

(defun emacsvox-speech-status--query (entry)
  "Query the process captured in ENTRY without starting or replacing it."
  (let* ((buffer (current-buffer)) (cycle emacsvox-speech-status--cycle)
         (source emacsvox-aural-ui-source-buffer)
         (endpoint (bound-and-true-p emacsvox-frame-speech--active))
         (role (car entry)) (process (cadr entry))
         (features (and (processp process)
                        (plist-get (process-get process 'omnivox--control-capabilities) :features))))
    (cl-labels
        ((current ()
           (and (buffer-live-p buffer)
                (eq cycle (buffer-local-value 'emacsvox-speech-status--cycle buffer))))
         (same-worker ()
           (and (buffer-live-p source)
                (eq process
                    (with-current-buffer source
                      (if (fboundp 'emacsvox-frame-speech--with-origin)
                          (emacsvox-frame-speech--with-origin
                           endpoint #'emacsvox-speech-status--process role)
                        (emacsvox-speech-status--process role))))
                (emacsvox-speech-status--live-p process)))
         (show (rows)
           (when (current)
             (with-current-buffer buffer
               (setf (nth 2 entry) rows)
               (emacsvox-speech-status--render))))
         (fallback (reason) (show (emacsvox-speech-status--retained process reason)))
         (accept (reply &optional catalogue)
           (when (current)
             (if (not (same-worker))
                 (show '(("Status" . "Worker changed or closed. Press g to check again")))
               (condition-case nil
                   (show (emacsvox-speech-status--report reply catalogue))
                 (error (fallback "Invalid speech status. Press g to retry"))))))
         (receive (owner reply)
           (when (and (current) (eq owner process))
             (cond
              ((not (same-worker)) (accept nil))
              ((equal (plist-get reply :type) "error")
               (fallback "Worker did not return speech status. Press g to retry"))
              (t
               (accept reply)
               ;; An optional name lookup must never delay the initial report
               ;; or use a standalone discovery program.
               (when (and (equal (plist-get reply :type) "speech_diagnostics_v1")
                          (plist-get reply :device) (member "audio_device_selection_v1" features))
                 (ignore-errors
                   (omnivox--send-control-request
                    process '(:type "audio_devices_v1")
                    (lambda (worker catalogue)
                      (when (eq worker process) (accept reply catalogue))) 3))))))))
      (cond
       ((not (emacsvox-speech-status--live-p process))
        (show '(("Status" . "No live worker. Use Aural Doctor to check speech"))))
       ((and (eq role 'notification) (eq process (cadr (cadr cycle))))
        (show '(("Status" . "Notifications share the main worker"))))
       ((process-get process 'omnivox-remote-managed)
        (fallback "Remote speech. Local diagnostics unavailable"))
       ((process-get process 'omnivox-emergency-output)
        (fallback "Emergency speech. Check Aural Doctor before recovery"))
       ((not (and (member "speech_diagnostics_v1" features)
                  (fboundp 'omnivox--send-control-request)))
        (fallback "Speech status unavailable on this connection. Check the worker version"))
       (t
        (condition-case nil
            (omnivox--send-control-request process '(:type "speech_diagnostics_v1") #'receive 3)
          (error (fallback "Could not request speech status. Press g to retry"))))))))

(defun emacsvox-speech-status--refresh ()
  "Capture source settings and query each current worker once."
  (let ((source emacsvox-aural-ui-source-buffer)
        (selected (and emacsvox-speech-status--cycle (tabulated-list-get-id))))
    (unless (buffer-live-p source)
      (user-error "The original buffer has closed"))
    (setq emacsvox-speech-status--cycle
          (with-current-buffer source
            (cons (emacsvox-speech-status--source-rows)
                  ;; Keep the selected row while waiting, without presenting a
                  ;; previous observation as the reply from a new worker.
                  (mapcar (lambda (role)
                            (let ((label (if (equal (car selected) (emacsvox-speech-status--group role))
                                             (cdr selected) "Status")))
                              (list role (emacsvox-speech-status--process role)
                                    (list (cons label "Waiting for worker")))))
                          '(main notification)))))
    (emacsvox-speech-status--render)
    (mapc #'emacsvox-speech-status--query (cdr emacsvox-speech-status--cycle))))

(defun emacsvox-speech-status--speak ()
  "Read the selected speech status row."
  (when-let* ((entry (tabulated-list-get-entry)))
    (emacsvox-aural-ui-speak (mapconcat #'identity entry ". "))))

(define-derived-mode emacsvox-speech-status-mode emacsvox-aural-tabulated-mode
  "Speech-Status"
  "Inspect speech settings and playback.  Use g to refresh and q to return."
  (emacsvox-aural-ui-configure-tabulated
   "speech status" #'emacsvox-speech-status--speak #'emacsvox-speech-status--refresh
   #'emacsvox-speech-status--speak)
  (setq tabulated-list-format [("Source" 14 nil) ("Setting" 23 nil) ("Value" 0 nil)])
  (tabulated-list-init-header))

;;;###autoload
(defun emacsvox-speech-status ()
  "Compare this buffer's reading settings with recent Omnivox playback.
Report each worker's executable, voice, fallback, dictionaries and output.
Use the arrow keys to browse, SPC to repeat, g to refresh and q to return.
Older workers show available observations.  No speech log is required."
  (interactive)
  (let ((source (emacsvox-aural-inspection-remember-source-buffer))
        (buffer (get-buffer-create "*Emacsvox Speech Status*")))
    (unless (buffer-live-p source) (user-error "Open speech status in the buffer you are reading"))
    (with-current-buffer buffer
      (emacsvox-speech-status-mode)
      (emacsvox-aural-inspection-attach-source source)
      (emacsvox-speech-status--refresh))
    (let ((emacsvox-aural-ui--inhibit-opening-feedback
           (or emacsvox-aural-ui--inhibit-opening-feedback
               (not (emacsvox-speech-status--live-p (bound-and-true-p tts-speaker-process))))))
      (emacsvox-aural-ui--pop-to-buffer
       buffer (lambda () (emacsvox-aural-ui-speak "Speech status. Arrows to browse, g to refresh, q to return."))))
    buffer))

(provide 'emacsvox-speech-status)
;;; emacsvox-speech-status.el ends here
