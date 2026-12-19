;;; run-compat-tests.el --- Supported Emacs compatibility gate -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Run core startup, reading, input, voice, Org and installer contracts without
;; optional integrations.  Emacs 30 needs the pinned Transient dependency.
;; The complete integration suite remains make test.
;; CI supplies a private HOME and builds all byte-code before this source gate.

;;; Code:
(require 'ert)
(when (version< emacs-version "30.2")
  (error "Emacsvox compatibility tests require Emacs 30.2 or newer"))
(setq load-prefer-newer t
      ring-bell-function #'ignore)
;; Batch `ding' writes a terminal BEL without consulting ring-bell-function.
(fset 'ding #'ignore)
(let* ((root (expand-file-name "../" (file-name-directory load-file-name)))
       (lisp (expand-file-name "lisp/" root)))
  ;; Generated tones bypass the silent server and start SoX directly.
  (setenv "TTS_PROGRAM" (expand-file-name "servers/log-null" root))
  (setq-default emacsvox-play-program nil
                sox-gen-p nil)
  (add-to-list 'load-path lisp)
  (add-to-list 'load-path (expand-file-name "test/" root))
  (add-to-list 'load-path (expand-file-name "utils/" root))
  (load (expand-file-name "emacsvox-preamble.el" lisp) nil nil)
  (dolist (module '(emacsvox-paths-tests emacsvox-emoji-tests emacsvox-startup-tests
                    emacsvox-input-tests emacsvox-voice-tests
                    emacsvox-widget-tests emacsvox-org-tests
                    emacsvox-eww-tests emacsvox-reading-dom-tests emacsvox-epub-tests
                    emacsvox-autoload-tests emacsvox-native-bytecode-tests
                    emacsvox-launcher-tests emacsvox-wsl-install-tests
                    emacsvox-remote-install-tests))
    (require module)))
(ert-run-tests-batch-and-exit)
;;; run-compat-tests.el ends here
