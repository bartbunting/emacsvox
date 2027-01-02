;;; emacsvox.el --- The Complete Audio Desktop  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Version: 2026.12.0
;; Package-Requires: ((emacs "30.2") (hydra "0.5") (transient "0.13.3"))
;; Keywords: Emacsvox, Speech, Dectalk,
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

;; Emacsvox extends Emacs to be a fully functional audio desktop.
;; This is the main emacsvox module.
;; It actually does very little:
;; @itemize
;; @item  It sets up Emacs to load package-specific
;; Emacsvox modules as and when a  package is loaded.
;; @item  It implements function emacsvox which loads the rest of the
;; system.
;; @item It provides affordances for  setting up consistent behavior in
;; programming modes.
;; @end itemize
;;; Code:

;;  Required modules: 

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-profile-service)
(require 'emacsvox-aural-routing-profiles)
(require 'emacsvox-aural-semantics)
(require 'emacsvox-aural-explanation)
(require 'emacsvox-aural-tools)
(require 'emacsvox-aural-home)
(require 'emacsvox-aural-voice-workbench)
(require 'emacsvox-aural-editor)
(require 'emacsvox-aural-sound-packs)
(require 'emacsvox-aural-provider-org)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-provider-org-srs)
(require 'emacsvox-aural-provider-markdown)
(require 'emacsvox-aural-provider-notmuch)

(defvar Info-directory-list)
(defvar Info-file-list-for-emacs)
(defvar generic-extras-enable-list)
(declare-function info-initialize "info" ())

;;;   Customize groups

(defgroup emacsvox nil
  "Emacsvox: The Complete Audio Desktop."
  :link '(url-link :tag "Source"
                   "https://github.com/bartbunting/emacsvox"
                   :help-echo "Emacsvox on GitHub")
  :group 'applications)

;;;  Package Setup Helper

(defvar emacsvox--startup-tasks (make-hash-table :test #'eq)
  "Named background tasks retained for this Emacs session.
Completed and failed tasks are retained; starting Emacsvox again does not
retry partially executed work.")

(defvar emacsvox--startup-adapters (make-hash-table :test #'equal)
  "Package/adapter registrations and load outcomes for this Emacs session.")

(defun emacsvox--startup-record (label state)
  "Return an owned startup record with LABEL and initial STATE."
  (list :label label :state state :started nil :finished nil :error nil
        :thread nil))

(defun emacsvox--startup-failed (record error-data)
  "Retain ERROR-DATA in RECORD before attempting failure feedback."
  (setf (plist-get record :error) error-data
        (plist-get record :finished) (float-time)
        (plist-get record :state) 'failed)
  (let ((summary
         (format "Emacsvox startup: %s failed. Use M-x emacsvox-startup-status."
                 (plist-get record :label))))
    ;; A broken warning or speech path must not erase the original failure
    ;; or prevent the remaining optional integrations from registering.
    (condition-case nil
        (display-warning
         'emacsvox (format "%s\n%s" summary (error-message-string error-data))
         :warning)
      (error nil))
    (unless noninteractive
      (condition-case nil (tts-notify summary) (error nil)))))

(defun emacsvox--startup-run (record function)
  "Run FUNCTION once for RECORD and retain its completion or original error.
Return FUNCTION's result on success.  Errors are recorded and reported;
quitting is recorded too, but still propagates to the caller."
  (setf (plist-get record :state) 'running
        (plist-get record :started) (float-time))
  (unwind-protect
      (condition-case error-data
          (prog1 (funcall function)
            (setf (plist-get record :finished) (float-time)
                  (plist-get record :state) 'completed))
        (error (emacsvox--startup-failed record error-data) nil)
        (quit
         (emacsvox--startup-failed record error-data)
         (signal (car error-data) (cdr error-data))))
    (when (eq (plist-get record :state) 'running)
      (emacsvox--startup-failed
       record '(error "Startup work exited without completing")))))

(defsubst emacsvox-package-setup (pair)
  "Register the package and adapter in PAIR once for this Emacs session.
PAIR contains a package library name and its Emacsvox adapter feature.
Load the adapter immediately if the package is already present; otherwise
load it after the package.  Retain failures for `emacsvox-startup-status'
without aborting other registrations or automatically retrying partial loads."
  (unless (gethash pair emacsvox--startup-adapters)
    (let* ((package (cl-first pair))
           (module (cl-second pair))
           (prefer-newer load-prefer-newer)
           (record (emacsvox--startup-record
                    (format "%s (package %s)" module package) 'registered)))
      ;; Publish ownership before eval-after-load can invoke the callback.
      (puthash (copy-sequence pair) record emacsvox--startup-adapters)
      (condition-case error-data
          (eval-after-load package
            (lambda ()
              (when (eq (plist-get record :state) 'registered)
                (let ((load-prefer-newer (or prefer-newer load-prefer-newer)))
                  (emacsvox--startup-run record (lambda () (require module)))))))
        (error (emacsvox--startup-failed record error-data))))))

;; DocView
(declare-function doc-view-open-text "doc-view")

(with-eval-after-load "doc-view"
  (add-hook 'doc-view-mode-hook #'doc-view-open-text))

;; gptel speech-enabling moved to emacsvox-gptel.el

;;;  Setup package extensions
(defvar emacsvox-packages-to-prepare
  '(
    ("2048-game" emacsvox-2048)
    ("abc-mode" emacsvox-abc-mode)
    ("ace-window" emacsvox-ace-window)
    ("add-log" emacsvox-add-log)
    ("agent-shell" emacsvox-agent-shell)
    ("agent-shell-annotation" emacsvox-agent-shell-annotations)
    ("annotate" emacsvox-annotate)
    ("arc-mode" emacsvox-arc)
    ("avy" emacsvox-avy)
    ("bbdb" emacsvox-bbdb)
    ("bibtex" emacsvox-bibtex)
    ("bookmark" emacsvox-bookmark)
    ("browse-kill-ring" emacsvox-browse-kill-ring)
    ("bs" emacsvox-bs)
    ("buff-menu" emacsvox-buff-menu)
    ("calc" emacsvox-calc)
    ("calculator" emacsvox-calculator)
    ("calendar" emacsvox-calendar)
    ("calibredb" emacsvox-calibredb)
    ("cc-mode" emacsvox-c)
    ("chess" emacsvox-chess)
    ("cider" emacsvox-cider)
    ("clojure" emacsvox-clojure)
    ("cmuscheme" emacsvox-cmuscheme)
    ("combobulate" emacsvox-combobulate)
    ("comint"  emacsvox-comint)
    ("company" emacsvox-company)
    ("compile" emacsvox-compile)
    ("consult" emacsvox-consult)
    ("corfu" emacsvox-corfu)
    ("cperl-mode" emacsvox-cperl)
    ("cus-edit" emacsvox-custom)
    ("deadgrep" emacsvox-deadgrep)
    ("denote" emacsvox-denote)
    ("debug" emacsvox-debugger)
    ("desktop" emacsvox-desktop)
    ("devdocs" emacsvox-devdocs)
    ("dictionary" emacsvox-dictionary)
    ("diff-mode" emacsvox-diff-mode)
    ("dired" emacsvox-dired)
    ("doctor" emacsvox-entertain)
    ("dumb-jump" emacsvox-dumb-jump)
    ("dunnet" emacsvox-entertain)
    ("eat" emacsvox-eat)
    ("ebuku" emacsvox-ebuku)
    ("embark" emacsvox-embark)
    ("ediff" emacsvox-ediff)
    ("eglot" emacsvox-eglot)
    ("ein" emacsvox-ein)
    ("ein-notebook" emacsvox-ein)
    ("elfeed" emacsvox-elfeed)
    ("elisp-refs" emacsvox-elisp-refs)
    ("ellama" emacsvox-ellama)
    ("elpher" emacsvox-elpher)
    ("elpy" emacsvox-elpy)
    ("embark" emacsvox-embark)
    ("emms" emacsvox-emms)
    ("empv" emacsvox-empv)
    ("enriched" emacsvox-enriched)
    ("enwc" emacsvox-enwc)
    ("epa" emacsvox-epa)
    ("erc" emacsvox-erc)
    ("eshell" emacsvox-eshell)
    ("ess" emacsvox-ess)
    ("eudc" emacsvox-eudc)
    ("evil" emacsvox-evil)
    ("eww" emacsvox-eww)
    ("exwm" emacsvox-exwm)
    ("ffap" emacsvox-ffap)
    ("find-file-in-project" emacsvox-ffip)
    ("flycheck" emacsvox-flycheck)
    ("flymake" emacsvox-flymake)
    ("flyspell" emacsvox-flyspell)
    ("folding" emacsvox-folding)
    ("forge" emacsvox-forge)
    ("forms" emacsvox-forms)
    ("gdb-ui" emacsvox-gud)
    ("geiser" emacsvox-geiser)
    ("ghostel" emacsvox-ghostel)
    ("gnuplot" emacsvox-gnuplot)
    ("gnus" emacsvox-gnus)
    ("go-mode" emacsvox-go-mode)
    ("gomoku" emacsvox-gomoku)
    ("gptel" emacsvox-gptel)
    ("gud" emacsvox-gud)
    ("hangman" emacsvox-entertain)
    ("haskell-mode" emacsvox-haskell)
    ("helm" emacsvox-helm)
    ("helpful" emacsvox-helpful)
    ("hide-lines" emacsvox-hide-lines)
    ("hideshow" emacsvox-hideshow)
    ("hydra" emacsvox-hydra)
    ("ibuffer" emacsvox-ibuffer)
    ("icomplete" emacsvox-icomplete)
    ("ido" emacsvox-ido)
    ("iedit" emacsvox-iedit)
    ("info" emacsvox-info)
    ("ispell" emacsvox-ispell)
    ("ivy" emacsvox-ivy)
    ("journalctl-mode" emacsvox-journalctl)
    ("js2-mode" emacsvox-js2)
    ("kmacro" emacsvox-kmacro)
    ("lispy" emacsvox-lispy)
    ("lua-mode" emacsvox-lua)
    ("magit" emacsvox-magit)
    ("make-mode" emacsvox-make-mode)
    ("man" emacsvox-man)
    ("marginalia" emacsvox-marginalia)
    ("markdown-mode" emacsvox-markdown)
    ("message" emacsvox-message)
    ("mines" emacsvox-mines)
    ("mpuz" emacsvox-entertain)
    ("mu4e" emacsvox-mu4e)
    ("multiple-cursors" emacsvox-multiple-cursors)
    ("net-utils" emacsvox-net-utils)
    ("newsticker" emacsvox-newsticker)
    ("notmuch" emacsvox-notmuch)
    ("nov" emacsvox-nov)
    ("nxml-mode" emacsvox-nxml)
    ("org" emacsvox-org)
    ("org-srs" emacsvox-org-srs)
    ("orgalist" emacsvox-orgalist)
    ("outline" emacsvox-outline)
    ("package"emacsvox-package)
    ("perl-mode" emacsvox-perl)
    ("pipewire" emacsvox-pipewire)
    ("popup" emacsvox-popup)
    ("proced" emacsvox-proced)
    ("project" emacsvox-project)
    ("projectile" emacsvox-projectile)
    ("pydoc" emacsvox-pydoc)
    ("python" emacsvox-python)
    ("python-mode" emacsvox-py)
    ("racket-mode" emacsvox-racket)
    ("re-builder" emacsvox-re-builder)
    ("reftex" emacsvox-reftex)
    ("related" emacsvox-related)
    ("rg" emacsvox-rg)
    ("rmail" emacsvox-rmail)
    ("rpm-spec-mode" emacsvox-rpm-spec)
    ("rst" emacsvox-rst)
    ("ruby-mode" emacsvox-ruby)
    ("rust-mode" emacsvox-rust-mode)
    ("sage-shell-mode" emacsvox-sage)
    ("sdcv" emacsvox-sdcv)
    ("ses" emacsvox-ses)
    ("sgml-mode" emacsvox-sgml-mode)
    ("sh-script" emacsvox-sh-script)
    ("shr" emacsvox-shr)
    ("slime" emacsvox-slime)
    ("smartparens" emacsvox-smartparens)
    ("solitaire" emacsvox-solitaire)
    ("speedbar" emacsvox-speedbar)
    ("sql" emacsvox-sql)
    ("sudoku" emacsvox-sudoku)
    ("supercite" emacsvox-supercite)
    ("syslog" emacsvox-syslog)
    ("tab-bar" emacsvox-tab-bar)
    ("table" emacsvox-etable)
    ("tabulated-list" emacsvox-tabulated-list)
    ("tar-mode" emacsvox-tar)
    ("tcl" emacsvox-tcl)
    ("tempo" emacsvox-tempo)
    ("term" emacsvox-eterm)
    ("tetris" emacsvox-tetris)
    ("tex-site" emacsvox-auctex)
    ("texinfo" emacsvox-texinfo)
    ("todo-mode" emacsvox-todo-mode)
    ("transient" emacsvox-transient)
    ("treesit" emacsvox-treesit)
    ("typo" emacsvox-typo)
    ("vdiff" emacsvox-vdiff)
    ("vertico" emacsvox-vertico)
    ("view" emacsvox-view)
    ("vterm" emacsvox-vterm)
    ("wdired" emacsvox-wdired)
    ("which-key" emacsvox-which-key)
    ("wid-edit" emacsvox-widget)
    ("widget" emacsvox-widget)
    ("windmove" emacsvox-windmove)
    ("woman" emacsvox-woman)
    ("xkcd" emacsvox-xkcd)
    ("xref" emacsvox-xref)
    ("yaml-mode" emacsvox-yaml)
    ("yasnippet" emacsvox-yasnippet)
    )
  "Packages to  speech-enable.")
(defun emacsvox-prepare-emacs ()
  "Prepare Emacs to speech-enable packages when loaded."
  (unless (boundp 'Info-file-list-for-emacs) (require 'info))
  (cl-pushnew "emacsvox" Info-file-list-for-emacs :test #'equal)
  (setq-default line-move-visual nil)
  (setq use-dialog-box nil)
  (mapc #'emacsvox-package-setup emacsvox-packages-to-prepare)
  ;; The notification voice may still be registering on its speech lane.
  (let ((emacsvox-speak-messages nil))
    (message "emacsvox-prepare-emacs: done")))

;;;  setup programming modes

;; turn on automatic voice locking , split caps and punctuations in
;; programming  modes

;;;###autoload
(defsubst emacsvox-setup-programming-mode ()
  "Setup programming mode."
  
  (tts-apply-punctuation-mode-policy)
  (or tts-split-caps (tts-toggle-split-caps))
  (or tts-caps (tts-toggle-caps))
  (emacsvox-pronounce-refresh-pronunciations)
  (or emacsvox-audio-indentation (emacsvox-toggle-audio-indentation)))

(defun emacsvox-setup-programming-modes ()
  "Setup programming modes."
  (add-hook 'prog-mode-hook #'emacsvox-setup-programming-mode)
  (with-eval-after-load "generic-x"
    
    (mapc
     #'(lambda (hook)
         (add-hook hook #'emacsvox-setup-programming-mode ))
     generic-extras-enable-list))
  (mapc
   #'(lambda (hook)
       (add-hook hook #'emacsvox-setup-programming-mode))
   '(
     conf-unix-mode-hook html-helper-mode-hook
     markdown-mode-hook muse-mode-hook
     sgml-mode-hook xml-mode-hook nxml-mode-hook xsl-mode-hook
     TeX-mode-hook LaTeX-mode-hook bibtex-mode-hook)))

;;;  Emacsvox:

(defvar emacsvox-play-startup-icon t
  "If set to T, emacsvox plays its icon as it launches.
This cannot be set via custom; set this in your startup file before
  you load anything else.")

(defun emacsvox--play-startup-recording (file)
  "Play the optional local FILE if audio is still enabled after startup."
  (when (and emacsvox-play-startup-icon emacsvox-use-icons
             (not (omnivox-remote-enabled-p))
             (or emacsvox-play-program (process-live-p tts-speaker-process))
             (file-readable-p file) (file-regular-p file))
    (emacsvox-sounds-play-concrete-cue
     file (emacsvox-aural-sample-id 'core 'startup file))))

(defsubst emacsvox-easter-egg ()
  "Schedule the optional local startup recording on April 25."
  (let ((file (expand-file-name "ai/01-gemini.ogg" emacsvox-etc-directory)))
    (when (and emacsvox-play-startup-icon emacsvox-use-icons
               (string= (format-time-string "%m-%d") "04-25")
               (file-regular-p file)
               (not (omnivox-remote-enabled-p)))
      (run-at-time 3 nil #'emacsvox--play-startup-recording file))))

(defvar emacsvox-startup
  (format
   "  Press %s to get an   overview of emacsvox  %s. \
 I am  completely operational,  and all my circuits are functioning perfectly!"
   (substitute-command-keys
    "\\[emacsvox-describe-emacsvox]")
   emacsvox-version)
  "Emacsvox startup message.")

(defconst emacsvox-ready-message "Emacsvox is ready."
  "Stable spoken checkpoint after the recommended server becomes ready.")

(defcustom emacsvox-speak-ready-message t
  "Whether to speak `emacsvox-ready-message' after Omnivox is ready.
The announcement normally occurs after initial routing is acknowledged.  If
routing does not become ready within `emacsvox-ready-message-routing-timeout',
the capability-ready route announces the bounded fallback checkpoint."
  :type 'boolean
  :group 'emacsvox)

(defcustom emacsvox-ready-message-routing-timeout 5
  "Seconds the startup announcement waits for acknowledged Omnivox routing."
  :type 'number
  :group 'emacsvox)

(defvar emacsvox--ready-announcement-timer nil
  "Timer holding a pending routing-ready or fallback announcement.")

(defvar emacsvox--ready-announced-process nil
  "Omnivox process that most recently received the startup announcement.")

(defun emacsvox--speak-ready-message (&optional process)
  "Speak the stable readiness checkpoint for Omnivox PROCESS."
  (let ((process (or process tts-speaker-process)))
    ;; A delayed callback can outlive the worker that scheduled it.
    (when (eq process tts-speaker-process)
      (setq emacsvox--ready-announcement-timer nil))
    (when (and emacsvox-speak-ready-message
               (eq process tts-speaker-process)
               (processp process)
               (tts--speech-process-usable-p process)
               (not (eq process emacsvox--ready-announced-process)))
      (setq emacsvox--ready-announced-process process)
      (tts-speak emacsvox-ready-message))))

(defun emacsvox--omnivox-protocol-ready (process)
  "Schedule a bounded fallback checkpoint for Omnivox PROCESS."
  (when (and emacsvox-speak-ready-message
             (eq process tts-speaker-process))
    (when (timerp emacsvox--ready-announcement-timer)
      (cancel-timer emacsvox--ready-announcement-timer))
    (setq emacsvox--ready-announcement-timer
          (run-at-time
           emacsvox-ready-message-routing-timeout nil
           #'emacsvox--speak-ready-message process))))

(defun emacsvox--omnivox-routing-ready (process)
  "Schedule the routing-ready checkpoint for the main Omnivox PROCESS."
  (when (and emacsvox-speak-ready-message
             (eq process tts-speaker-process)
             (not (eq process emacsvox--ready-announced-process)))
    (when (timerp emacsvox--ready-announcement-timer)
      (cancel-timer emacsvox--ready-announcement-timer))
    ;; Avoid writing a speech transaction from inside Omnivox's process
    ;; filter while it is dispatching the registration response.
    (setq emacsvox--ready-announcement-timer
          (run-at-time
           0 nil #'emacsvox--speak-ready-message process))))

(defcustom emacsvox-pip-enable
  (executable-find "piper")
  "Load pip if Piper-TTS is available."
  :type 'boolean
  :set
  #'(lambda (sym val)
      (set-default sym val )
      (when val (require 'pip)))
  :group 'emacsvox)

(defun emacsvox--apply-startup-profile ()
  "Apply the saved presentation profile.  Return its ID on success."
  (when-let* ((profile (emacsvox-aural-current-profile-id)))
    (condition-case err
        (emacsvox-aural-apply-profile profile (current-buffer))
      (error
       (display-warning
        'emacsvox
        (format "Could not apply startup presentation profile %s: %s"
                profile (error-message-string err))
        :warning)
       nil))))

(defun emacsvox--initialize-speech-and-presentation ()
  "Restore saved voices for speech startup and select the initial sound pack."
  (let ((omnivox (tts--omnivox-program-p)) profile)
    (unless omnivox (tts-initialize))
    (unwind-protect
        (let ((emacsvox-aural-voice-runtime--defer-apply
               (or omnivox emacsvox-aural-voice-runtime--defer-apply)))
          (emacsvox-aural-load-user-data)
          (when-let* ((routing (emacsvox-aural-load-routing-profiles nil (not omnivox)))
                      (id (and omnivox (plist-get routing :active-profile))))
            (emacsvox-aural-routing--select-profile-policy id))
          (emacsvox-aural-validate-scheme-registry)
          ;; Omnivox plays its own cues once its workers start.
          (let ((emacsvox-play-program (unless omnivox emacsvox-play-program)))
            (setq profile (emacsvox--apply-startup-profile))))
      ;; Each new worker registers the complete palette in its first handshake.
      ;; Keep speech available if a saved settings file fails to load.
      (when omnivox (tts-initialize)))
    (unless profile
      (emacsvox-sounds-select-theme
       (or (emacsvox-aural-effective-scheme-provider 'resource-pack) 'chimes)))
    profile))

(defun emacsvox--startup-thread (name function)
  "Run FUNCTION in the owned background task NAME, returning its thread.
Retain active, completed, and failed tasks, so repeated startup does not
duplicate work.  Preserve the setup guard's source-loading preference."
  (let ((existing (gethash name emacsvox--startup-tasks)))
    (if existing (plist-get existing :thread)
      (let ((record (emacsvox--startup-record (symbol-name name) 'pending))
            (tasks emacsvox--startup-tasks)
            (adapters emacsvox--startup-adapters)
            (prefer-newer load-prefer-newer))
        (puthash name record tasks)
        (condition-case error-data
            (setf (plist-get record :thread)
                  (make-thread
                   (lambda ()
                     ;; Threads do not inherit the caller's dynamic bindings.
                     ;; Capture both the loading policy and the owning tables.
                     (let ((load-prefer-newer prefer-newer)
                           (emacsvox--startup-tasks tasks)
                           (emacsvox--startup-adapters adapters))
                       (emacsvox--startup-run record function)))
                   (format "Emacsvox %s" name)))
          (error (emacsvox--startup-failed record error-data) nil))))))

(defun emacsvox--startup-snapshot (table)
  "Return sorted copies of the records in TABLE for a status report."
  (let (records)
    (maphash (lambda (_ record) (push (copy-sequence record) records)) table)
    (sort records (lambda (a b) (string-lessp (plist-get a :label)
                                            (plist-get b :label))))))

(defun emacsvox--startup-count (state records)
  "Count records with STATE in RECORDS."
  (cl-count state records :key (lambda (record) (plist-get record :state))))

(defun emacsvox--startup-print-record (record)
  "Print the state, duration, and original error of RECORD."
  (let ((started (plist-get record :started))
        (finished (plist-get record :finished)))
    (princ (format "%s: %s%s\n" (plist-get record :label)
                   (plist-get record :state)
                   (if started
                       (format " (%.3f seconds%s)" (- (or finished (float-time)) started)
                               (if finished "" ", still running"))
                     "")))
    (when-let* ((error-data (plist-get record :error)))
      (princ (format "  %s\n  Original condition: %S\n"
                     (error-message-string error-data) error-data)))))

;;;###autoload
(defun emacsvox-startup-status ()
  "Report background startup progress and optional integration failures.
Interactively, speak a summary and display the full report in Help.
Programmatically, return the summary without opening a window or speaking.
This reports integration preparation, not speech-server or routing readiness.
Repeated startup does not retry failed work; correct the reported problem
and verify in a fresh Emacs session."
  (interactive)
  (let* ((tasks (emacsvox--startup-snapshot emacsvox--startup-tasks))
         (adapters (emacsvox--startup-snapshot emacsvox--startup-adapters))
         (failures (cl-remove-if-not
                    (lambda (record) (eq (plist-get record :state) 'failed))
                    (append tasks adapters)))
         (summary
          (concat
           (if tasks
               (format "Startup tasks: %d completed, %d running, %d pending, %d failed. "
                       (emacsvox--startup-count 'completed tasks)
                       (emacsvox--startup-count 'running tasks)
                       (emacsvox--startup-count 'pending tasks)
                       (emacsvox--startup-count 'failed tasks))
             "Background startup has not been scheduled. ")
           (format "Integrations: %d loaded, %d waiting for packages, %d running, %d failed."
                   (emacsvox--startup-count 'completed adapters)
                   (emacsvox--startup-count 'registered adapters)
                   (emacsvox--startup-count 'running adapters)
                   (emacsvox--startup-count 'failed adapters))
           (when failures
             (format " Failure: %s: %s. Correct the problem and test in a fresh Emacs."
                     (plist-get (car failures) :label)
                     (truncate-string-to-width
                      (error-message-string (plist-get (car failures) :error))
                      160 nil nil t))))))
    (when (called-interactively-p 'interactive)
      (let ((emacsvox-speak-messages nil)
            (inhibit-message t)
            (help-window-select t))
        (with-help-window "*Emacsvox Startup*"
          (princ (concat "Emacsvox startup status\n\n" summary "\n\nBackground tasks\n"))
          (mapc #'emacsvox--startup-print-record tasks)
          (princ "\nIntegration load failures\n")
          (dolist (record adapters)
            (when (eq (plist-get record :state) 'failed)
              (emacsvox--startup-print-record record)))
          (princ
           (concat
            "\nWaiting integrations load when their packages are opened.\n"
            "Package registration completion does not mean every adapter is loaded.\n"
            "Server protocol and routing readiness are separate checkpoints.\n\n"
            "For failures, retain the original condition and correct the named\n"
            "package, adapter, or configuration. Rebuild changed Lisp with the\n"
            "selected Emacs and verify in a fresh session. Repeating startup or\n"
            "restarting the speech server does not retry failed adapter loads.\n"
            "Failed loads can leave partial advice or hooks; no rollback is claimed.\n\n"
            "Run M-x emacsvox-startup-status again to refresh. Use\n"
            "M-x emacsvox-speak-buffer to hear this report; q closes it.\n"))))
      (tts-speak summary))
    summary))

(declare-function emacsvox-welcome--initialize "emacsvox-welcome" ())

(defun emacsvox()
  "Start the Emacsvox Audio Desktop.
Use Emacs as you normally would, emacsvox provides spoken feedback.
Emacsvox also provides commands for having parts of the current buffer,
the mode-line etc to be spoken.

Commands invoked with prefix \\[emacsvox-keymap] provide the primary Emacsvox interface.
This prefix defaults to \\`C-e'.  Set `emacsvox-prefix' before loading
Emacsvox to change it.

\\{emacsvox-keymap}

Commands invoked with prefix \\[emacsvox-tts-submap] control text-to-speech.

\\{emacsvox-tts-submap}

Emacsvox provides a set of additional keymaps to give easy access to
Emacs' extensive facilities.  All of these bindings can be customized
via custom.

Press C-; to access keybindings in `emacsvox-hyper-keymap':
\\{emacsvox-hyper-keymap}

Press C-.  to access keybindings in `emacsvox-super-keymap':
\\{emacsvox-super-keymap}

Press C-, to access keybindings in `emacsvox-alt-keymap':
\\{emacsvox-alt-keymap}

Press C-' to access keybindings in `emacsvox-multi-keymap':
\\{emacsvox-multi-keymap}

Press \\[emacsvox-v-keymap] to access keybindings in `emacsvox-v-keymap':
\\{emacsvox-v-keymap}

Press \\[emacsvox-x-keymap] to access keybindings in `emacsvox-x-keymap':
\\{emacsvox-x-keymap}

Press \\[emacsvox-y-keymap] to access keybindings in `emacsvox-y-keymap':
\\{emacsvox-y-keymap}

Press C-z to access keybindings in `emacsvox-z-keymap':
\\{emacsvox-z-keymap}

See the online documentation \\[emacsvox-open-info] for individual
commands and options."
  (setenv "EMACSVOX_DIR" emacsvox-directory)
  (add-hook                           ; silence messages when quitting
   'kill-emacs-hook
   #'(lambda nil (setq-default emacsvox-speak-messages nil))
   -10)
  (add-hook 'omnivox-ready-hook #'emacsvox--omnivox-protocol-ready)
  (add-hook
   'omnivox-initial-routing-ready-hook #'emacsvox--omnivox-routing-ready)
  (require 'emacsvox-welcome)
  (emacsvox-welcome--initialize)
  (emacsvox--initialize-speech-and-presentation)
  (emacsvox-pronounce-load-dictionaries)
  (emacsvox--startup-thread
   'core-advice (lambda () (ems--fastload "emacsvox-advice")))
  (ems--fastload "emacsvox-websearch")
  (emacsvox-setup-programming-modes)
  (emacsvox--startup-thread 'package-preparation #'emacsvox-prepare-emacs)
  (setq line-number-mode nil column-number-mode nil)
  (global-visual-line-mode -1)
  (emacsvox-reading-lines--refresh)
  (transient-mark-mode -1)
  (require 'info)
  (info-initialize)
  (cl-pushnew emacsvox-info-directory Info-directory-list)
  (when emacsvox-wpctl
    (add-to-list
     'minor-mode-alist
     '(emacsvox-speak-show-volume (:eval
                                   (ems--show-current-volume)))))
  (message emacsvox-startup)
  (when   emacsvox-play-startup-icon
    (emacsvox-icon 'emacsvox)
    (emacsvox-easter-egg)))

(provide 'emacsvox)

;;; emacsvox.el ends here
