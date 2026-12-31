;;; emacsvox-aural-doctor.el --- Spoken aural diagnostics -*- lexical-binding: t; -*-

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

;; Diagnose the running aural installation and configuration without starting
;; a speech server or changing presentation state.  Safe, deterministic repairs
;; are explicit commands from the spoken report.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(require 'emacsvox-aural-ui)
(require 'emacsvox-aural-explanation)
(require 'emacsvox-aural-profile-service)
(require 'emacsvox-sounds)

(defvar emacsvox-keymap)
(defvar emacsvox-prefix)
(defvar tts-speaker-process)
(defvar tts-notify-process)
(defvar emacsvox-aural-diagnostic-log-file)
(defvar emacsvox-aural-last-diagnostic-log-error)
(defvar emacsvox-aural--diagnostic-session-id)
(defvar voice-setup-face-voice-table)

(declare-function voice-setup-face-mapping-conflicts
                  "voice-setup" ())
(declare-function emacsvox--copy-with-confirmation "emacsvox-advice-editing" (text confirmation))

(cl-defstruct
    (emacsvox-aural-doctor-finding
     (:constructor emacsvox-aural-doctor--make-finding))
  "One installation or configuration diagnostic."
  id severity check status detail repair)

(defvar-local emacsvox-aural-doctor-findings nil
  "Findings displayed in the current Aural Doctor buffer.")

(defconst emacsvox-aural-doctor--loaded-entry-points
  '((aural-home emacsvox-aural)
    (point-explanation emacsvox-explain-aural-presentation)
    (protocol-boundary tts--protocol-queue-text)
    (aural-keymap emacsvox-keymap-update))
  "Functions whose loaded files identify the active aural installation.")

(defun emacsvox-aural-doctor--finding
    (id severity check status detail &optional repair)
  "Construct a finding with ID, SEVERITY, CHECK, STATUS, DETAIL, and REPAIR."
  (emacsvox-aural-doctor--make-finding
   :id id :severity severity :check check :status status
   :detail detail :repair repair))

(defun emacsvox-aural-doctor--binding-finding
    (id keys expected description)
  "Diagnose binding KEYS against EXPECTED for DESCRIPTION under finding ID."
  (let ((actual (key-binding (kbd keys))))
    (if (eq actual expected)
        (emacsvox-aural-doctor--finding
         id 'ok description "correct"
         (format "%s runs %s" keys expected))
      (emacsvox-aural-doctor--finding
       id 'error description "incorrect"
       (format "%s runs %S; expected %S" keys actual expected)
       '(emacsvox-aural-doctor-restore-bindings)))))

(defun emacsvox-aural-doctor--source-for-loaded-file (file)
  "Return the likely source file corresponding to loaded FILE."
  (cond
   ((string-suffix-p ".elc" file)
    (concat (string-remove-suffix ".elc" file) ".el"))
   ((string-suffix-p ".el" file) file)))

(defun emacsvox-aural-doctor--loaded-file-finding (id function)
  "Diagnose the file providing FUNCTION under finding ID."
  (let ((loaded (symbol-file function 'defun)))
    (cond
     ((not loaded)
      (emacsvox-aural-doctor--finding
       id 'error (symbol-name function) "not loaded"
       "No function definition has a recorded source file"))
     (t
      (let* ((loaded (expand-file-name loaded))
             (source (emacsvox-aural-doctor--source-for-loaded-file loaded))
             (compiled (string-suffix-p ".elc" loaded))
             (stale
              (and compiled source (file-exists-p source)
                   (file-newer-than-file-p source loaded))))
        (if stale
            (emacsvox-aural-doctor--finding
             id 'warning (symbol-name function) "stale byte-code"
             (format "Loaded %s, but %s is newer" loaded source)
             (list 'emacsvox-aural-doctor-reload-source source))
          (emacsvox-aural-doctor--finding
           id 'info (symbol-name function)
           (if compiled "byte-compiled" "source")
           loaded)))))))

(defun emacsvox-aural-doctor--baseline-finding ()
  "Diagnose the fixed compatibility baseline."
  (condition-case error
      (let ((report
             (emacsvox-aural-validate-scheme 'default)))
        (if (emacsvox-aural-validation-report-valid report)
            (emacsvox-aural-doctor--finding
             'baseline 'ok "Compatibility baseline" "valid" "default")
          (emacsvox-aural-doctor--finding
           'baseline 'error "Compatibility baseline" "invalid"
           (format
            "default: %s"
            (string-join
             (emacsvox-aural-validation-report-errors report) "; ")))))
    (error
     (emacsvox-aural-doctor--finding
      'baseline 'error "Compatibility baseline" "unavailable"
      (error-message-string error)))))

(defun emacsvox-aural-doctor--fragment-finding ()
  "Diagnose the ordered enabled feature fragments."
  (condition-case error
      (progn
        (emacsvox-aural--validate-enabled-feature-fragments
         emacsvox-aural-enabled-feature-fragments)
        (emacsvox-aural-doctor--finding
         'feature-fragments 'ok "Feature fragments" "valid"
         (if emacsvox-aural-enabled-feature-fragments
             (mapconcat
              #'symbol-name emacsvox-aural-enabled-feature-fragments ", ")
           "None enabled")))
    (error
     (emacsvox-aural-doctor--finding
      'feature-fragments 'error "Feature fragments" "invalid"
      (error-message-string error)))))

(defun emacsvox-aural-doctor--profile-finding ()
  "Report saved profiles and selected-profile status."
  (let ((count (hash-table-count emacsvox-aural-profile-registry))
        (current (emacsvox-aural-current-profile-id)))
    (emacsvox-aural-doctor--finding
     'presentation-profile 'info "Presentation profile"
     (cond
      (current
       (format
        "%s %s"
        current
        (emacsvox-aural-profile-status
         current
         (emacsvox-aural-inspection-source-buffer))))
      ((zerop count) "none saved")
      (t "none selected"))
     (format "%d saved profile%s"
             count (if (= count 1) "" "s")))))

(defun emacsvox-aural-doctor--sound-finding ()
  "Diagnose the selected concrete sound pack and its resources."
  (condition-case error
      (progn
        (emacsvox-aural-refresh-discovered-resource-packs)
        (let* ((scheme-pack
                (emacsvox-aural-effective-scheme-provider 'resource-pack))
               (selected
                (and
                 (boundp 'emacsvox-sounds-current-pack)
                 emacsvox-sounds-current-pack))
               (effective
                (or
                 (and selected (emacsvox-aural-resource-pack selected)
                      selected)
                 scheme-pack))
               (report
                (and effective
                     (emacsvox-aural-validate-resource-pack effective))))
          (cond
           ((not effective)
            (emacsvox-aural-doctor--finding
             'sound-pack 'error "Sound pack" "none"
             "Neither the selected theme nor compatibility baseline provides a sound pack"
             '(emacsvox-aural-doctor-refresh-sound-packs)))
           ((emacsvox-aural-resource-report-valid report)
            (emacsvox-aural-doctor--finding
             'sound-pack 'ok "Sound pack" "valid"
             (format
              "Effective %s; selected %s; baseline %s"
              effective (or selected "none") (or scheme-pack "none"))
             '(emacsvox-aural-doctor-refresh-sound-packs)))
           (t
            (emacsvox-aural-doctor--finding
             'sound-pack 'error "Sound pack" "invalid"
             (format
              "%s; missing %S; unknown %S; missing directory %s"
              effective
              (emacsvox-aural-resource-report-missing-required report)
              (emacsvox-aural-resource-report-unknown-assets report)
              (emacsvox-aural-resource-report-missing-directory report))
             '(emacsvox-aural-doctor-refresh-sound-packs))))))
    (error
     (emacsvox-aural-doctor--finding
      'sound-pack 'error "Sound pack" "unavailable"
      (error-message-string error)
      '(emacsvox-aural-doctor-refresh-sound-packs)))))

(defun emacsvox-aural-doctor--personal-data-finding ()
  "Diagnose the data-only personal aural configuration."
  (cond
   ((not (file-exists-p emacsvox-aural-schemes-file))
    (emacsvox-aural-doctor--finding
     'personal-data 'info "Personal data" "not created"
     (abbreviate-file-name emacsvox-aural-schemes-file)))
   (t
    (condition-case error
        (progn
          (emacsvox-aural-read-user-data emacsvox-aural-schemes-file)
          (emacsvox-aural-doctor--finding
           'personal-data 'ok "Personal data" "valid"
           (abbreviate-file-name emacsvox-aural-schemes-file)
           '(emacsvox-aural-doctor-reload-personal-data)))
      (error
       (emacsvox-aural-doctor--finding
        'personal-data 'error "Personal data" "invalid"
        (error-message-string error)))))))

(defun emacsvox-aural-doctor--spatial-finding ()
  "Report spatial policy and available backend capabilities."
  (emacsvox-aural-doctor--finding
   'spatial 'info "Spatial presentation"
   (if emacsvox-aural-spatial-enabled "enabled" "disabled")
   (format
    "Output %s; speech %s; cues %s; capabilities %S"
    emacsvox-aural-spatial-output
    (if emacsvox-aural-spatial-speech-enabled "on" "off")
    (if emacsvox-aural-spatial-cue-enabled "on" "off")
    (emacsvox-aural-spatial-capabilities))))

(defun emacsvox-aural-doctor--cue-delivery-finding ()
  "Report the configured queued-cue delivery guarantees."
  (let* ((capabilities (emacsvox-sounds-queued-cue-capabilities))
         (server (plist-get capabilities :server))
         (player (plist-get capabilities :player))
         (ordering (plist-get capabilities :ordering)))
    (emacsvox-aural-doctor--finding
     'cue-delivery 'info "Queued cue delivery"
     (pcase ordering
       ('accepted-before-speech "accepted; scoped cancellation")
       ('launch-before-speech "launch ordered; not cancellable")
       (_ "unknown"))
     (pcase ordering
       ('accepted-before-speech
        (format
         (concat
          "Server %s using %s waits for native player acceptance before "
          "following speech; playback may overlap; speech stop cancels cues "
          "for this stream; cue completion is unobserved")
         server player))
       ('launch-before-speech
        (format
         (concat
          "Server %s launches %s before following speech; playback may "
          "overlap; speech stop does not cancel the cue; cue completion is "
          "unobserved")
         server player))
       (_
        (format
         "Server %s using %s declares no queued-cue lifecycle guarantees"
         (if (string-empty-p server) "unset" server)
         player))))))

(defun emacsvox-aural-doctor--speech-server-finding ()
  "Report live speech-server state without starting it."
  (let ((live (and tts-speaker-process
                   (process-live-p tts-speaker-process))))
    (emacsvox-aural-doctor--finding
     'speech-server 'info "Speech server"
     (if live "running" "not running")
     (if live
         (format "%s" (process-name tts-speaker-process))
       "Speech starts the configured server on demand"))))

(defun emacsvox-aural-doctor--worker-findings (role process)
  "Describe ROLE's PROCESS using retained observations only."
  (let* ((live (and (processp process) (process-live-p process)))
         (capabilities (and live (process-get process 'omnivox--control-capabilities)))
         (inventory (and live (process-get process 'omnivox--control-inventory)))
         (features (plist-get capabilities :features))
         (received (and inventory (process-get process 'omnivox-inventory-received-at)))
         (engines (plist-get inventory :engines))
         (runtime (plist-get inventory :engine_runtime))
         (disabled (lambda (id)
                     (plist-get (seq-find (lambda (entry) (equal id (plist-get entry :engine_id))) runtime)
                                :disabled_by_policy)))
         (unavailable (seq-filter
                       (lambda (engine)
                         (and (not (funcall disabled (plist-get engine :id)))
                              (equal (plist-get (plist-get engine :availability) :status) "unavailable"))) engines)))
    (list
     (emacsvox-aural-doctor--finding
      (intern (concat role "-worker")) 'info (concat (capitalize role) " speech worker")
      (if live "running; audio unverified" "not running")
      (if live
          (format "Process %s; PID %s; transport %s. A live process does not establish audible playback."
                  (process-name process) (or (process-id process) "not local") (process-type process))
        "No live worker observed. Speech may start it on demand."))
     (emacsvox-aural-doctor--finding
      (intern (concat role "-capabilities")) 'info (concat (capitalize role) " capabilities")
      (if capabilities "negotiated" "not observed")
      (if capabilities
          (format "Protocol %s; %s features. Playback completion: %s; engine inventory: %s; exact preview: %s."
                  (or (plist-get capabilities :protocol_version) "unspecified") (length features)
                  (if (member "tracked_playback_completion" features) "supported" "not advertised")
                  (if (member "engine_inventory" features) "supported" "not advertised")
                  (if (member "exact_voice_preview" features) "supported" "not advertised"))
        "No current Omnivox capability reply. This may be an older or different server; no probe was sent."))
     (emacsvox-aural-doctor--finding
      (intern (concat role "-engines")) (if unavailable 'warning 'info)
      (concat (capitalize role) " engine inventory")
      (cond (unavailable "unavailable engines") (inventory "last reported") (t "not observed"))
      (if inventory
          (format "Received %s. Preferred engine %s. %s. Reported availability does not establish audible output."
                  (if received (format-time-string "%Y-%m-%d %H:%M:%S" received) "at an unknown time")
                  (or (plist-get inventory :preferred_engine_id) "unspecified")
                  (if engines
                      (mapconcat
                       (lambda (engine)
                         (format "%s: %s%s%s" (plist-get engine :id)
                                 (or (plist-get (plist-get engine :availability) :status) "unknown")
                                 (if (funcall disabled (plist-get engine :id)) "; disabled by policy" "")
                                 (if-let* ((reason (plist-get (plist-get engine :availability) :reason)))
                                     (concat "; " reason) "")))
                       engines "; ")
                    "No engines reported"))
        "No inventory from this live connection. Use Speech engines for an explicit refresh or sample.")))))

(defun emacsvox-aural-doctor--configuration-finding ()
  "Compare acknowledged live startup identities without reading native files."
  (let* ((main (and (processp tts-speaker-process) (process-live-p tts-speaker-process)
                    (process-get tts-speaker-process 'omnivox-engine-activation)))
         (notify (and (processp tts-notify-process) (process-live-p tts-notify-process)
                      (process-get tts-notify-process 'omnivox-engine-activation)))
         (different (and main notify (not (equal main notify)))))
    (emacsvox-aural-doctor--finding
     'speech-configuration (if different 'warning 'info) "Speech configuration"
     (cond (different "workers differ") ((and main notify) "workers agree") (t "not fully observed"))
     (format "Main activation %s; notification activation %s. These are acknowledged startup identities, not current saved-file revisions. Save does not Apply."
             (or main "unknown") (or notify "unknown")))))

(defun emacsvox-aural-doctor--speech-log-finding ()
  "Report configured log locations without reading possibly private speech text."
  (let* ((aural (and (boundp 'emacsvox-aural-diagnostic-log-file) emacsvox-aural-diagnostic-log-file))
         (failure (and (boundp 'emacsvox-aural-last-diagnostic-log-error) emacsvox-aural-last-diagnostic-log-error))
         (state (or (getenv "XDG_STATE_HOME") (expand-file-name "~/.local/state")))
         (directory (or (getenv "OMNIVOX_LOG_DIRECTORY") (expand-file-name "emacsvox/omnivox" state))))
    (emacsvox-aural-doctor--finding
     'speech-logs (if failure 'warning 'info) "Speech diagnostic logs"
     (cond (failure "last write failed") (aural "aural logging enabled") (t "aural logging disabled"))
     (format "Emacs PID %s; session %s. Aural log %s. Bundled launcher's configured log directory: %s. Existing workers may have inherited different settings. Logs can contain speech text; this report does not read or copy them."
             (emacs-pid) (if (boundp 'emacsvox-aural--diagnostic-session-id) emacsvox-aural--diagnostic-session-id "unknown")
             (or aural "not enabled") directory))))

(defun emacsvox-aural-doctor-copy-report ()
  "Copy displayed diagnostic findings, excluding log contents and speech text."
  (interactive)
  (unless emacsvox-aural-doctor-findings (user-error "Run Aural Doctor first"))
  (require 'emacsvox-advice-editing)
  (emacsvox-aural-ui-speak
   (emacsvox--copy-with-confirmation
    (concat "Emacsvox Aural Doctor\nEmacs " emacs-version "\n\n"
            (mapconcat (lambda (finding)
                         (format "%s: %s (%s)\n%s\n"
                                 (emacsvox-aural-doctor-finding-check finding)
                                 (emacsvox-aural-doctor-finding-status finding)
                                 (emacsvox-aural-doctor-finding-severity finding)
                                 (emacsvox-aural-doctor-finding-detail finding)))
                       emacsvox-aural-doctor-findings "\n"))
    "Diagnostic report copied. Review paths and configuration details before sharing.")))

(defun emacsvox-aural-doctor--unknown-voice-finding ()
  "Report recent unresolved runtime voices without repeating warning speech."
  (let ((recent emacsvox-aural--unknown-voice-diagnostics))
    (emacsvox-aural-doctor--finding
     'unknown-voices (if recent 'warning 'ok) "Recent unresolved voices"
     (if recent (format "%d recorded" (length recent)) "none recorded")
     (if recent
         (concat "These recent requests used ordinary speech: "
                 (mapconcat (lambda (item)
                              (format "%s in %s" (plist-get item :requested)
                                      (plist-get item :palette)))
                            recent "; "))
       "No unresolved voice requests have been recorded in this session"))))

(defun emacsvox-aural-doctor--training-finding ()
  "Report whether semantic training feedback is active."
  (emacsvox-aural-doctor--finding
   'training 'info "Training feedback"
   (if emacsvox-aural-training-mode "enabled" "disabled")
   "Training adds a concise semantic explanation after presentations"))

(defun emacsvox-aural-doctor--face-presentation-finding ()
  "Report explicit visual-face presentation policy."
  (emacsvox-aural-doctor--finding
   'face-presentation 'info "Visual face presentation"
   (if emacsvox-aural-face-presentation-enabled "enabled" "disabled")
   (concat
    "This global setting controls only explicit :legacy-face presentation rules. "
    "Legacy compatibility voices and semantic presentation remain "
    "independent.")))

(defun emacsvox-aural-doctor--compatibility-voice-finding ()
  "Report legacy compatibility voice policy for the inspection source."
  (let ((source (emacsvox-aural-inspection-source-buffer)))
    (emacsvox-aural-doctor--finding
     'compatibility-voice 'info "Legacy compatibility voices"
     (if
         (emacsvox-aural-compatibility-voice-enabled-p source)
         "enabled"
       "disabled")
     (concat
      "This per-buffer aural setting controls only legacy face and "
      "personality voice mapping. Voice Lock remains its compatibility "
      "implementation; visual-face rules and semantic presentation remain "
      "independent."))))

(defun emacsvox-aural-doctor--face-mapping-conflict-description
    (diagnostic)
  "Return concise provenance text for face mapping DIAGNOSTIC."
  (format
   "%s: effective %s; declared %s"
   (plist-get diagnostic :face)
   (or (plist-get diagnostic :effective) "none")
   (mapconcat
    (lambda (record)
      (format
       "%s=%s"
       (plist-get record :origin)
       (plist-get record :voice)))
    (plist-get diagnostic :declarations)
    ", ")))

(defun emacsvox-aural-doctor--face-mapping-finding ()
  "Report conflicting legacy face-to-voice declarations."
  (if (not (fboundp 'voice-setup-face-mapping-conflicts))
      (emacsvox-aural-doctor--finding
       'face-mapping-conflicts 'info "Legacy face mappings" "unavailable"
       "The compatibility voice provider has not been loaded")
    (let ((conflicts (voice-setup-face-mapping-conflicts)))
      (if conflicts
          (emacsvox-aural-doctor--finding
           'face-mapping-conflicts 'warning "Legacy face mappings"
           (format
            "%d conflict%s"
            (length conflicts)
            (if (= (length conflicts) 1) "" "s"))
           (mapconcat
            #'emacsvox-aural-doctor--face-mapping-conflict-description
            conflicts
            "; "))
        (emacsvox-aural-doctor--finding
         'face-mapping-conflicts 'ok "Legacy face mappings" "no conflicts"
         (format
          "%d loaded face mappings have unambiguous voices"
          (if
              (and
               (boundp 'voice-setup-face-voice-table)
               (hash-table-p voice-setup-face-voice-table))
              (hash-table-count voice-setup-face-voice-table)
            0)))))))

(defun emacsvox-aural-doctor-run ()
  "Return current aural installation and configuration findings."
  (append
   (list
    (emacsvox-aural-doctor--binding-finding
     'home-binding "C-e H" 'emacsvox-aural-menu "Emacsvox settings binding")
    (emacsvox-aural-doctor--binding-finding
     'explain-binding "C-e E" 'emacsvox-aural-explain-presentation
     "Point explanation binding"))
   (mapcar
    (lambda (entry)
      (emacsvox-aural-doctor--loaded-file-finding
       (car entry) (cadr entry)))
    emacsvox-aural-doctor--loaded-entry-points)
   (list
    (emacsvox-aural-doctor--baseline-finding)
    (emacsvox-aural-doctor--fragment-finding)
    (emacsvox-aural-doctor--profile-finding)
    (emacsvox-aural-doctor--sound-finding)
    (emacsvox-aural-doctor--personal-data-finding)
    (emacsvox-aural-doctor--spatial-finding)
    (emacsvox-aural-doctor--cue-delivery-finding)
    (emacsvox-aural-doctor--face-presentation-finding)
    (emacsvox-aural-doctor--compatibility-voice-finding)
    (emacsvox-aural-doctor--face-mapping-finding)
    (emacsvox-aural-doctor--unknown-voice-finding)
    (emacsvox-aural-doctor--speech-server-finding)
    (emacsvox-aural-doctor--training-finding)
    (emacsvox-aural-doctor--configuration-finding)
    (emacsvox-aural-doctor--speech-log-finding))
   (emacsvox-aural-doctor--worker-findings "main" tts-speaker-process)
   (emacsvox-aural-doctor--worker-findings "notification" tts-notify-process)))

(defun emacsvox-aural-doctor-summary (&optional findings)
  "Return a concise spoken summary of FINDINGS or a fresh diagnostic run."
  (let* ((findings (or findings (emacsvox-aural-doctor-run)))
         (errors
          (cl-count 'error findings
                    :key #'emacsvox-aural-doctor-finding-severity))
         (warnings
          (cl-count 'warning findings
                    :key #'emacsvox-aural-doctor-finding-severity)))
    (cond
     ((> errors 0)
      (format
       "%d %s and %d %s"
       errors (if (= errors 1) "problem" "problems")
       warnings (if (= warnings 1) "warning" "warnings")))
     ((> warnings 0)
      (format
       "No problems; %d %s"
       warnings (if (= warnings 1) "warning" "warnings")))
     (t "All checks passed"))))

(defun emacsvox-aural-doctor-restore-bindings ()
  "Restore the documented settings and point-explanation bindings."
  (interactive)
  (define-key emacsvox-keymap (kbd "H") #'emacsvox-aural-menu)
  (define-key
   emacsvox-keymap (kbd "E") #'emacsvox-aural-explain-presentation)
  (global-set-key emacsvox-prefix emacsvox-keymap)
  t)

(defun emacsvox-aural-doctor-reload-source (source)
  "Reload newer aural SOURCE exactly."
  (unless (and (stringp source) (file-readable-p source))
    (user-error "Aural source is not readable: %S" source))
  (load source nil nil t)
  source)

(defun emacsvox-aural-doctor-reload-personal-data ()
  "Reload the validated personal aural data file."
  (interactive)
  (emacsvox-aural-load-user-data)
  t)

(defun emacsvox-aural-doctor-refresh-sound-packs ()
  "Refresh dynamically discovered and registered sound packs."
  (interactive)
  (emacsvox-aural-refresh-discovered-resource-packs)
  t)

(defun emacsvox-aural-doctor--finding-at-point ()
  "Return the diagnostic finding at point."
  (let ((id (tabulated-list-get-id)))
    (or
     (cl-find id emacsvox-aural-doctor-findings
              :key #'emacsvox-aural-doctor-finding-id)
     (user-error "Move to a diagnostic row first"))))

(defun emacsvox-aural-doctor--set-entries ()
  "Populate the current doctor buffer."
  (setq emacsvox-aural-doctor-findings (emacsvox-aural-doctor-run))
  (setq
   tabulated-list-entries
   (mapcar
    (lambda (finding)
      (list
       (emacsvox-aural-doctor-finding-id finding)
       (vector
        (emacsvox-aural-doctor-finding-check finding)
        (symbol-name (emacsvox-aural-doctor-finding-severity finding))
        (emacsvox-aural-doctor-finding-status finding)
        (if (emacsvox-aural-doctor-finding-repair finding) "available" "")
        (emacsvox-aural-doctor-finding-detail finding))))
    emacsvox-aural-doctor-findings)))

(defun emacsvox-aural-doctor-refresh (&optional id)
  "Rerun diagnostics, preserving row ID and the current column."
  (interactive)
  (emacsvox-aural-ui-refresh-tabulated
   #'emacsvox-aural-doctor--set-entries id 'home-binding))

(defun emacsvox-aural-doctor-speak-current ()
  "Speak the complete diagnostic finding at point."
  (interactive)
  (let* ((finding (emacsvox-aural-doctor--finding-at-point))
         (summary
          (format
           "%s. %s. %s. %s"
           (emacsvox-aural-doctor-finding-check finding)
           (emacsvox-aural-doctor-finding-severity finding)
           (emacsvox-aural-doctor-finding-status finding)
           (emacsvox-aural-doctor-finding-detail finding))))
    (if (fboundp 'tts-speak)
        (tts-speak summary)
      (message "%s" summary))
    summary))

(defun emacsvox-aural-doctor-speak-current-cell ()
  "Speak the current diagnostic column title and value."
  (interactive)
  (emacsvox-aural-ui-speak-current-cell))

(defun emacsvox-aural-doctor-next ()
  "Move to and speak the next diagnostic finding."
  (interactive)
  (emacsvox-aural-ui-move-row 1 "aural doctor"))

(defun emacsvox-aural-doctor-previous ()
  "Move to and speak the previous diagnostic finding."
  (interactive)
  (emacsvox-aural-ui-move-row -1 "aural doctor"))

(defun emacsvox-aural-doctor-next-column ()
  "Move right and speak the next diagnostic column."
  (interactive)
  (emacsvox-aural-ui-move-column 1))

(defun emacsvox-aural-doctor-previous-column ()
  "Move left and speak the previous diagnostic column."
  (interactive)
  (emacsvox-aural-ui-move-column -1))

(defun emacsvox-aural-doctor-repair-current ()
  "Run the deterministic repair offered by the finding at point."
  (interactive)
  (let* ((finding (emacsvox-aural-doctor--finding-at-point))
         (repair (emacsvox-aural-doctor-finding-repair finding)))
    (unless repair
      (user-error "This diagnostic does not have an automatic repair"))
    (apply (car repair) (cdr repair))
    (emacsvox-aural-doctor-refresh
     (emacsvox-aural-doctor-finding-id finding))
    (emacsvox-aural-doctor-speak-current)))

(defun emacsvox-aural-doctor-help ()
  "Display and speak Aural Doctor help."
  (interactive)
  (emacsvox-aural-ui-with-help-window
    (princ
     (concat
      "Emacsvox Aural Doctor\n\n"
      "The doctor checks the running installation and presentation setup.\n"
      "It does not start the speech server or change settings automatically.\n\n"
      "n or down next       p or up previous\n"
      "left/right column    . speak titled cell\n"
      "SPC speak row        r run the offered safe repair\n"
      "g rerun all checks   h settings menu\n"
      "y copy report        q quit\n")))
  (when (fboundp 'emacsvox-speak-help)
    (emacsvox-speak-help)))

(define-derived-mode emacsvox-aural-doctor-mode
    emacsvox-aural-tabulated-mode
  "Aural-Doctor"
  "Spoken diagnostics for aural presentation."
  (emacsvox-aural-ui-configure-tabulated
   "aural doctor"
   #'emacsvox-aural-doctor-speak-current
   #'emacsvox-aural-doctor-refresh)
  (setq
   tabulated-list-format
   [("Check" 28 t)
    ("Severity" 10 t)
    ("Status" 18 t)
    ("Repair" 11 t)
    ("Detail" 0 t)])
  (setq tabulated-list-padding 2)
  (add-hook
   'tabulated-list-revert-hook #'emacsvox-aural-doctor--set-entries nil t)
  (tabulated-list-init-header))

(dolist
    (binding
     '(("y" . emacsvox-aural-doctor-copy-report)
       ("r" . emacsvox-aural-doctor-repair-current)
       ("h" . emacsvox-aural-menu)
       ("?" . emacsvox-aural-doctor-help)))
  (define-key
   emacsvox-aural-doctor-mode-map
   (kbd (car binding))
   (cdr binding)))

;;;###autoload
(defun emacsvox-aural-doctor ()
  "Open the spoken Aural Doctor and announce its overall result."
  (interactive)
  (let ((source
         (emacsvox-aural-inspection-remember-source-buffer))
        (buffer (get-buffer-create "*Aural Doctor*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'emacsvox-aural-doctor-mode)
        (emacsvox-aural-doctor-mode))
      (emacsvox-aural-inspection-attach-source source)
      (emacsvox-aural-doctor-refresh))
    (emacsvox-aural-ui--pop-to-buffer
     buffer
     (and (called-interactively-p 'interactive)
          (lambda ()
            (emacsvox-aural-ui-speak
             (concat "Aural Doctor. "
                     (emacsvox-aural-doctor-summary emacsvox-aural-doctor-findings)
                     ".")))))
    buffer))

(provide 'emacsvox-aural-doctor)

;;; emacsvox-aural-doctor.el ends here
