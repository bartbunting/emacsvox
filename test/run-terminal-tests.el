;;; run-terminal-tests.el --- Compare terminal adapters  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Optional offline check.  Run each emulator alone in a fresh Emacs.
;; Use the pinned EAT and Compat trees and a supplied Ghostel installation.
;; The regular graphical integration gate covers EAT's frame tests.

;;; Code:

(require 'ert)
(require 'lisp-mnt)
(require 'package)

(defun emacsvox-terminal-test--check-load (function directory)
  "Check that FUNCTION came from DIRECTORY and report its library."
  (let ((file (symbol-file function 'defun)))
    (unless (and file (file-in-directory-p file directory))
      (error "Expected %s in %s, got %s" function directory file))
    (message "Loaded %s" file)
    file))

(defun emacsvox-terminal-test--run (root terminal deps)
  "Run TERMINAL tests in ROOT with verified packages from DEPS."
  (let* ((ghostel (equal terminal "ghostel"))
         (directory (if ghostel (expand-file-name (getenv "GHOSTEL_DIR") root)
                      (expand-file-name "eat" deps)))
         (module (and ghostel (expand-file-name (concat "ghostel-module" module-file-suffix)
                                                directory)))
         (test-dir (expand-file-name "test/" root)))
    (when (and ghostel (not (and module-file-suffix (file-readable-p module))))
      (error "Ghostel needs an installed native module in %s" directory))
    (add-to-list 'load-path test-dir)
    (require 'emacsvox-test-audio)
    (emacsvox-test--silence-audio root)
    (with-temp-buffer
      (unless (eq 0 (call-process
                     "python3" nil t nil
                     (expand-file-name "prepare-dependencies.py" test-dir)
                     "--check" "--emacs" (expand-file-name invocation-name invocation-directory)
                     "--directory" deps))
        (error "Integration dependencies failed verification\n%s" (buffer-string))))
    (setq package-user-dir deps package-directory-list nil load-prefer-newer nil)
    (setenv "EMACSVOX_EAT_TEST_LOAD" "compiled")
    (dolist (dir (list "compat" "cond-let" directory))
      (add-to-list 'load-path (expand-file-name dir deps)))
    (add-to-list 'load-path (expand-file-name "lisp/" root))
    (load (expand-file-name "lisp/emacsvox-preamble.el" root) nil nil t)
    (setq-default emacsvox-speak-messages nil)
    (advice-add 'emacsvox-sounds-play-concrete-cue :override #'ignore)
    (if ghostel
        (progn
          (setq ghostel-module-auto-install nil)
          (require 'emacsvox-ghostel-native)
          (unless (and (featurep 'ghostel-module) (module-function-p (symbol-function 'ghostel--new)))
            (error "Ghostel needs its actual native module"))
          (message "Native module %s in %s" (ghostel--module-version) module))
      (require 'emacsvox-eat-boundary-tests)
      (require 'emacsvox-eat-tests))
    (emacsvox-terminal-test--check-load (if ghostel 'ghostel-mode 'eat-mode) directory)
    (with-temp-buffer
      (insert-file-contents (expand-file-name (concat terminal ".el") directory))
      (message "Testing %s %s on Emacs %s" terminal
               (or (lm-header "package-version") (lm-version)) emacs-version))
    (let* ((compiled (emacsvox-terminal-test--check-load
                      'emacsvox-eat--observe-screen (expand-file-name "lisp/terminal/" root)))
           (graphical "^emacsvox-eat-graphical-")
           (excluded (length (ert-select-tests graphical t))))
      (unless (string-suffix-p ".elc" compiled)
        (error "Expected compiled Emacsvox terminal libraries"))
      (when (> excluded 0)
        (message "%d frame tests belong to make graphical-integration-test" excluded))
      (let ((stats (ert-run-tests-batch (list 'not graphical))))
        (when (if ghostel (or (featurep 'eat) (featurep 'emacsvox-eat))
                (or (featurep 'ghostel) (featurep 'emacsvox-ghostel)))
          (error "Unexpected second emulator in the %s run" terminal))
        (and (> (ert-stats-total stats) 0)
             (= (ert-stats-completed stats) (ert-stats-total stats))
             (zerop (ert-stats-completed-unexpected stats))
             (zerop (ert-stats-skipped stats)))))))

(let ((root (expand-file-name "../" (file-name-directory load-file-name)))
      (terminal (getenv "EMACSVOX_TEST_TERMINAL")))
  (condition-case err
      (let ((deps (expand-file-name (getenv "EMACSVOX_TEST_DEPS_DIR") root)))
        (kill-emacs (if (emacsvox-terminal-test--run root terminal deps) 0 1)))
    (error
     (message "Cannot run %s checks. %s" terminal (error-message-string err))
     (kill-emacs 2))))

;;; run-terminal-tests.el ends here
