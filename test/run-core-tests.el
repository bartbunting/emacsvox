;;; run-core-tests.el --- Core speech regression gate -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Run speech, voice, transport, and startup contracts without optional Emacs
;; packages.  CI uses a fresh source checkout and private HOME.  Tests capture
;; speech events; no speech server or audio device is needed.

;;; Code:

(require 'ert)

(when (version< emacs-version "30.2")
  (error "Emacsvox core tests require Emacs 30.2 or newer"))

;; Do not silently skip the Make inventory or Tcl server environment checks.
(dolist (program '("make" "git" "sh" "tclsh"))
  (unless (executable-find program)
    (error "Emacsvox core tests require %s on PATH" program)))

(setq load-prefer-newer t)
(let* ((root (expand-file-name "../" (file-name-directory load-file-name)))
       (lisp (expand-file-name "lisp/" root)))
  (add-to-list 'load-path lisp)
  (add-to-list 'load-path (expand-file-name "test/" root))
  (require 'emacsvox-test-audio)
  (emacsvox-test--silence-audio root)
  (load (expand-file-name "emacsvox-preamble.el" lisp) nil nil)
  (dolist (module '(emacsvox-text-tree-tests
                    emacsvox-tts-tests
                    tts-dispatch-handoff-tests
                    emacsvox-frame-speech-tests
                    omnivox-remote-tests
                    omnivox-parameters-tests
                    omnivox-explanation-tests
                    emacsvox-aural-voice-engine-controls-tests
                    omnivox-native-preview-tests
                    omnivox-native-runtime-tests
                    omnivox-rich-tone-tests
                    omnivox-library-apply-tests
                    omnivox-library-tests
                    omnivox-preferences-tests
                    emacsvox-speech-status-tests
                    omnivox-recovery-tests
                    omnivox-punctuation-tests
                    omnivox-punctuation-profiles-tests
                    omnivox-engine-configuration-tests
                    emacsvox-voice-tests
                    emacsvox-speak-tests
                    emacsvox-aural-transport-tests
                    emacsvox-aural-recording-tests
                    emacsvox-aural-voice-workbench-tests
                    emacsvox-startup-tests
                    emacsvox-welcome-tests
                    emacsvox-agent-shell-render-tests))
    (require module)))

(ert-run-tests-batch-and-exit)

;;; run-core-tests.el ends here
