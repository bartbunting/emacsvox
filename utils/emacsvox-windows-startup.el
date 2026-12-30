;;; emacsvox-windows-startup.el --- Native isolated startup -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later
;;; Commentary:
;; Paths and check selection are environment data from the PowerShell launcher.
;;; Code:
(let ((settings (json-parse-string
                 (decode-coding-string
                  (base64-decode-string (getenv "EMACSVOX_NATIVE_SETTINGS")) 'utf-8))))
  (setenv "EMACSVOX_DIR" (gethash "Root" settings))
  (setq user-emacs-directory (file-name-as-directory (gethash "Profile" settings))
        tts-program (gethash "Omnivox" settings))
  (setenv "TTS_PROGRAM" tts-program)
  (setenv "ESPEAK_NG_DATA" (expand-file-name "espeak-ng-data" (file-name-directory tts-program)))
  (setq emacsvox-welcome--windows-installation
        (cons tts-program (expand-file-name "lisp/emacsvox-setup.el" (gethash "Root" settings)))
        emacsvox-windows--clean (eq t (gethash "Clean" settings)))
  (setenv "EMACSVOX_NATIVE_RESULT" (let ((result (gethash "Result" settings)))
                                     (and (stringp result) result))))

;; Personal palettes and routing live outside the installed Emacs profile.
;; Redirect their stores before the corresponding defcustoms are loaded.
(when emacsvox-windows--clean
  (let ((directory (file-name-as-directory (make-temp-file "emacsvox-clean-" t))))
    (setq user-emacs-directory directory
          emacsvox-aural-schemes-file (expand-file-name "aural-schemes.el" directory)
          emacsvox-aural-routing-profiles-file (expand-file-name "aural-routing-profiles.el" directory)
          emacsvox-aural-personal-sound-packs-directory nil
          emacsvox-sound-library-directory (expand-file-name "sounds/" directory))
    (setenv "OMNIVOX_CONFIG_DIR" directory)
    ;; Leave any files the user created alone.
    (add-hook 'kill-emacs-hook (lambda () (ignore-errors (delete-directory directory))))))

;; The launcher uses -Q.  Initialise only this profile's Customize file,
;; before speech starts, and keep the installer check independent of it.
(unless (or emacsvox-windows--clean (getenv "EMACSVOX_NATIVE_RESULT"))
  (let ((file (expand-file-name "emacsvox-customizations.el" user-emacs-directory)))
    (condition-case problem
        (progn
          (when (file-exists-p file) (load file nil t t))
          ;; Customize requires a loaded init destination even with custom-file.
          (setq user-init-file file custom-file file))
      (error
       (display-warning 'emacsvox
                        (format "Cannot load %s. Saving is disabled. %s"
                                file (error-message-string problem)))))))

(defun emacsvox-windows-check ()
  "Check fresh graphical startup, both routing acknowledgements and speech."
  (let ((result (getenv "EMACSVOX_NATIVE_RESULT")))
    (condition-case problem
        (progn
          (unless (eq window-system 'w32) (error "A native Windows GUI is required"))
          (let ((deadline (+ (float-time) 45)))
            (while (and (< (float-time) deadline)
                        (not (and (process-live-p tts-speaker-process)
                                  (process-live-p tts-notify-process)
                                  (process-get tts-speaker-process omnivox--control-registration-property)
                                  (process-get tts-notify-process omnivox--control-registration-property))))
              (accept-process-output nil 0.05)))
          (dolist (lane `((,tts-speaker-process . "Native Windows foreground speech is ready.")
                          (,tts-notify-process . "Native Windows notification speech is ready.")))
            (unless (and (process-live-p (car lane))
                         (process-get (car lane) omnivox--control-inventory-property)
                         (process-get (car lane) omnivox--control-registration-property))
              (error "Native speech inventory or routing is not ready"))
            (let ((tts-speaker-process (car lane)) status
                  (deadline (+ (float-time) 30)))
              (tts--protocol-queue-text (cdr lane))
              (tts--protocol-dispatch-tracked (lambda (_ value) (setq status value)))
              (while (and (not status) (< (float-time) deadline))
                (accept-process-output nil 0.05))
              (unless (eq status 'completed) (error "Native speech failed: %s" status))))
          (with-temp-file result
            (insert "PASS: fresh Windows GUI startup, both inventories, routing and speech completion.\n"))
          (kill-emacs 0))
      (error
       (with-temp-file result (insert (error-message-string problem)))
       (kill-emacs 1)))))

(when (getenv "EMACSVOX_NATIVE_RESULT")
  ;; This dedicated check owns both spoken samples.  A routing-ready timer or
  ;; background startup message can otherwise interrupt a sample immediately
  ;; after the check observes registration during `accept-process-output'.
  (setq emacsvox-speak-ready-message nil
        emacsvox-speak-messages nil
        emacsvox-play-startup-icon nil)
  (add-hook 'emacs-startup-hook (lambda () (run-at-time 2 nil #'emacsvox-windows-check))))
(condition-case problem
    (load (expand-file-name "lisp/emacsvox-setup.el" (getenv "EMACSVOX_DIR")) nil t)
  (error
   (when (getenv "EMACSVOX_NATIVE_RESULT")
     (with-temp-file (getenv "EMACSVOX_NATIVE_RESULT") (insert (error-message-string problem)))
     (kill-emacs 1))
   (signal (car problem) (cdr problem))))
;;; emacsvox-windows-startup.el ends here
