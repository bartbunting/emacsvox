;;; emacsvox-terminal-test-paths.el --- Locate terminal test libraries  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; The suites mirror the declared terminal source directories.  The Vterm
;; experiment exists only under test.  Keep test libraries off the runtime
;; load path and let isolated readers run without the rest of Emacsvox.

;;; Code:

(require 'seq)

(defconst emacsvox-terminal-test--root
  (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name))))

(defconst emacsvox-terminal-test--lisp
  (expand-file-name "lisp/" emacsvox-terminal-test--root))

(require 'emacsvox-paths (expand-file-name "emacsvox-paths" emacsvox-terminal-test--lisp))

(defconst emacsvox-terminal-test--source-directories
  (let ((terminal (expand-file-name "terminal/" emacsvox-terminal-test--lisp)))
    (seq-filter (lambda (dir) (string-prefix-p terminal dir))
                (emacsvox-paths--source-directories emacsvox-terminal-test--lisp)))
  "Registered terminal directories in load order.")

(defun emacsvox-terminal-test--sources ()
  "Return the terminal sources inspected by the dependency checks."
  (emacsvox-paths--files emacsvox-terminal-test--lisp ".el" nil
                         emacsvox-terminal-test--source-directories))

(defun emacsvox-terminal-test--load-engine (adapter)
  "Load the shared engine and only ADAPTER in the requested test mode."
  (let* ((root emacsvox-terminal-test--root)
         (directory (expand-file-name "terminal/" emacsvox-terminal-test--lisp))
         (adapters (expand-file-name "adapters/" directory))
         (directory-for-adapter (expand-file-name (concat adapter "/") adapters))
         (compiled (equal (getenv "EMACSVOX_EAT_TEST_LOAD") "compiled")))
    ;; Use the build's dependency order, including deferred readers.  Loading
    ;; the facade alone could select stale byte-code in a source run.
    (load (expand-file-name "utils/emacsvox-native-bytecode.el" root) nil t t)
    (dolist (source (emacsvox-native-bytecode-plan root))
      (when (and (string-prefix-p directory source)
                 (or (not (string-prefix-p adapters source))
                     (string-prefix-p directory-for-adapter source)))
        (load (if compiled (concat source "c") source) nil t t)))))

(defun emacsvox-terminal-test--isolated (suite &rest arguments)
  "Load SUITE in a clean Emacs with only terminal libraries and ARGUMENTS.
Return the process status and insert its output into the current buffer."
  (let ((process-environment (copy-sequence process-environment))
        ;; The standalone runner has the test directories on its load path.
        ;; It can also run a terminal library directly, such as the catalogue.
        (path (append emacsvox-terminal-test--source-directories load-path)))
    (setenv "EMACSLOADPATH" nil)
    (setenv "TTS_PROGRAM" (expand-file-name "servers/log-null" emacsvox-terminal-test--root))
    (apply #'call-process
           (expand-file-name invocation-name invocation-directory) nil t nil
           "-Q" "--batch"
           (append (mapcan (lambda (dir) (list "-L" dir))
                           emacsvox-terminal-test--source-directories)
                   (list "--eval" "(setq load-prefer-newer t)"
                         "-l" (or (locate-library (concat suite ".el") t path)
                                  (error "Missing test suite %s" suite)))
                   arguments))))

(let ((test (expand-file-name "test/" emacsvox-terminal-test--root)))
  (dolist (source emacsvox-terminal-test--source-directories)
    (let ((dir (expand-file-name (file-relative-name source emacsvox-terminal-test--lisp)
                                 test)))
      (when (file-directory-p dir) (add-to-list 'load-path dir))))
  (add-to-list 'load-path (expand-file-name "terminal/adapters/vterm/" test)))

(provide 'emacsvox-terminal-test-paths)
;;; emacsvox-terminal-test-paths.el ends here
