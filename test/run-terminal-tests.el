;;; run-terminal-tests.el --- Compare terminal adapters  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Run each emulator alone, then each supported pair in both orders.
;; Built-in Term needs only the selected Emacs and the project files.
;; Use pinned EAT and Compat with a supplied Ghostel or Vterm installation.
;; The regular graphical integration gate covers EAT's frame tests.
;; The optional shell target starts a separate graphical process per adapter.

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

(defun emacsvox-terminal-test--load (terminal)
  "Load the suite for TERMINAL."
  (pcase terminal
    ("eat"
     (require 'emacsvox-terminal-boundary-tests)
     (require 'emacsvox-eat-tests))
    ("eterm" (require 'emacsvox-eterm-native))
    ("ghostel"
     (require 'emacsvox-ghostel-native)
     (message "Ghostel native version %s" (ghostel--module-version)))
    ((or "eat-ghostel" "ghostel-eat" "eterm-eat" "eat-eterm" "eterm-ghostel" "ghostel-eterm")
     (require 'emacsvox-terminal-coexistence)
     (emacsvox-terminal-test--prepare-pair (split-string terminal "-")))
    ("vterm"
     ;; Require the module first so Vterm cannot offer to build one.
     (require 'vterm-module)
     (require 'emacsvox-vterm-native))
    (_ (error "Unknown terminal %s" terminal))))

(defun emacsvox-terminal-test--check-package (terminal directory)
  "Verify the loaded TERMINAL against its package in DIRECTORY."
  (if (equal terminal "eterm")
      (progn
        (emacsvox-terminal-test--check-load 'term-mode directory)
        (message "Testing built-in term on Emacs %s" emacs-version))
    (unless (equal terminal "eat")
      (unless (and (featurep (intern (concat terminal "-module")))
                   (module-function-p (symbol-function (intern (concat terminal "--new")))))
        (error "%s needs its actual native module" terminal)))
    (emacsvox-terminal-test--check-load (intern (concat terminal "-mode")) directory)
    (with-temp-buffer
      (insert-file-contents (expand-file-name (concat terminal ".el") directory))
      (message "Testing %s %s on Emacs %s" terminal
               (or (lm-header "package-version") (lm-version)) emacs-version))))

(defun emacsvox-terminal-test--directory (root terminal deps)
  "Locate TERMINAL under ROOT or DEPS without building or installing it."
  (if (equal terminal "eterm")
      (file-name-directory (locate-library "term"))
    (let* ((variable (concat (upcase terminal) "_DIR"))
           (directory (if (equal terminal "eat") (expand-file-name "eat" deps)
                        (when (string-empty-p (or (getenv variable) ""))
                          (error "Set %s to the package directory containing its native module" variable))
                        (expand-file-name (getenv variable) root))))
      (unless (equal terminal "eat")
        (let ((module (expand-file-name (concat terminal "-module" module-file-suffix) directory)))
          (unless (and module-file-suffix (file-readable-p module))
            (error "%s needs an installed native module in %s" terminal directory))
          (message "Native module %s" module)))
      directory)))

(defun emacsvox-terminal-test--run (root terminal deps &optional shell-home source)
  "Run TERMINAL tests in ROOT with verified packages from DEPS.
Only a private SHELL-HOME selects the real shell suite.
SOURCE selects one adapter and permits a focused ERT regexp."
  (when (and source (or shell-home (not (member terminal '("eat" "eterm" "ghostel" "vterm")))))
    (error "Select one batch adapter with ADAPTER=eat, eterm, ghostel or vterm"))
  (let* ((test-dir (expand-file-name "test/" root))
         (pattern (and (or source shell-home) (getenv "EMACSVOX_TERMINAL_SELECTOR")))
         (pinned-transient
          (and shell-home (< emacs-major-version 31)
               (string-match-p (or pattern "") "emacsvox-terminal-pty-direct-settings")
               (expand-file-name "transient" deps)))
         (packages (mapcar (lambda (name)
                             (cons name (emacsvox-terminal-test--directory root name deps)))
                           (split-string terminal "-"))))
    (add-to-list 'load-path test-dir)
    (require 'emacsvox-test-audio)
    (emacsvox-test--silence-audio root)
    (setq load-prefer-newer source)
    ;; On Emacs 30 the settings test needs a newer Transient and the
    ;; optional Corfu popup needs Compat 31.  Other Term tests can run alone.
    (when (or (not (equal terminal "eterm")) pinned-transient
              (and shell-home (< emacs-major-version 31)
                   (not (string-empty-p (or (getenv "CORFU_DIR") "")))))
      (with-temp-buffer
        (unless (eq 0 (call-process
                       "python3" nil t nil
                       (expand-file-name "prepare-dependencies.py" test-dir)
                       "--check" "--emacs" (expand-file-name invocation-name invocation-directory)
                       "--directory" deps))
          (error "Integration dependencies failed verification\n%s" (buffer-string))))
      (setq package-user-dir deps package-directory-list nil)
      (dolist (dir '("compat" "cond-let"))
        (add-to-list 'load-path (expand-file-name dir deps)))
      (when pinned-transient
        (add-to-list 'load-path pinned-transient)
        (require 'transient)
        (emacsvox-terminal-test--check-load 'transient-setup pinned-transient))
      ;; Keep the built-in Lisp directory at its normal load-path priority.
      (dolist (entry packages)
        (unless (equal (car entry) "eterm")
          (add-to-list 'load-path (cdr entry)))))
    (setenv "EMACSVOX_EAT_TEST_LOAD" (if source "source" "compiled"))
    (when-let* ((directory (cdr (assoc "ghostel" packages))))
      (setq ghostel-module-auto-install nil ghostel-module-directory directory))
    (add-to-list 'load-path (expand-file-name "lisp/" root))
    (load (expand-file-name "lisp/emacsvox-preamble.el" root) nil nil t)
    (setq-default emacsvox-speak-messages nil)
    (advice-add 'emacsvox-sounds-play-concrete-cue :override #'ignore)
    (require 'emacsvox-terminal-test-paths)
    (when (and source (member terminal '("eterm" "vterm")))
      (emacsvox-terminal-test--load-engine terminal))
    (if (not shell-home)
        (emacsvox-terminal-test--load terminal)
      (require 'emacsvox-terminal-pty)
      (emacsvox-terminal-pty--prepare terminal))
    (emacsvox-terminal-test--check-package (caar packages) (cdar packages))
    (let* ((library (emacsvox-terminal-test--check-load
                     'emacsvox-terminal--observe-screen (expand-file-name "lisp/terminal/" root)))
           (graphical "^emacsvox-eat-graphical-")
           (suite (if shell-home "^emacsvox-terminal-pty-" (list 'not graphical)))
           (excluded (length (ert-select-tests graphical t))))
      (unless (string-suffix-p (if source ".el" ".elc") library)
        (error "Unexpected terminal library for this test mode: %s" library))
      (when (or source (equal terminal "eterm"))
        (let ((drivers (pcase terminal
                         ("eat" '(emacsvox-eat-mode-setup))
                         ("eterm" '(emacsvox-eterm-setup-keys emacsvox-eterm--setup))
                         ("ghostel" '(emacsvox-ghostel--setup))
                         ("vterm" '(emacsvox-vterm-test--capture))))
              (directory (expand-file-name
                          (format "%s/terminal/adapters/%s/"
                                  (if (equal terminal "vterm") "test" "lisp") terminal)
                          root)))
          (dolist (driver drivers)
            (unless (string-suffix-p (if source ".el" ".elc")
                                     (emacsvox-terminal-test--check-load driver directory))
              (error "Unexpected load path for %s" driver)))))
      (when (> excluded 0)
        (message "%d frame tests belong to make graphical-integration-test" excluded))
      (let ((stats (ert-run-tests-batch
                    (if (and pattern (not (string-empty-p pattern)))
                        (list 'and pattern suite)
                      suite))))
        (when (zerop (ert-stats-total stats))
          (error "No %s tests matched %S for %s" (if shell-home "shell" "batch") pattern terminal))
        ;; The second adapter starts while the first terminal is open.
        (dolist (entry (cdr packages))
          (emacsvox-terminal-test--check-package (car entry) (cdr entry)))
        (dolist (other '("eat" "eterm" "ghostel" "vterm"))
          (when (and (not (assoc other packages))
                     (or (featurep (intern other))
                         (featurep (intern (concat "emacsvox-" other)))))
            (error "Unexpected %s in the %s run" other terminal)))
        (and (= (ert-stats-completed stats) (ert-stats-total stats))
             (zerop (ert-stats-completed-unexpected stats))
             (zerop (ert-stats-skipped stats)))))))

(let ((root (expand-file-name "../" (file-name-directory load-file-name)))
      (shell-home (getenv "EMACSVOX_TEST_SHELL_HOME"))
      (terminal (getenv "EMACSVOX_TEST_TERMINAL")))
  (condition-case err
      (let ((deps (expand-file-name (getenv "EMACSVOX_TEST_DEPS_DIR") root)))
        (when shell-home
          (unless (and (display-graphic-p) (equal shell-home (getenv "HOME"))
                       (file-readable-p (expand-file-name "shell.bash" shell-home)))
            (error "Use make terminal-shell-test for an isolated graphical frame"))
          (setq native-comp-jit-compilation nil kill-emacs-query-functions nil)
          (advice-add 'message :after
                      (lambda (fmt &rest args)
                        (when fmt
                          (princ (concat (apply #'format-message fmt args) "\n")
                                 #'external-debugging-output)))))
        (kill-emacs (if (emacsvox-terminal-test--run
                         root terminal deps shell-home (equal (car command-line-args-left) "--source"))
                        0 1)))
    ((error quit)
     (princ (format "Cannot run %s checks. %s\n" terminal (error-message-string err))
            #'external-debugging-output)
     (kill-emacs 2))))

;;; run-terminal-tests.el ends here
