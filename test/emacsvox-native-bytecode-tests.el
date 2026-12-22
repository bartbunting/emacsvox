;;; emacsvox-native-bytecode-tests.el --- Native build inventory checks -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later
(require 'ert)
(require 'cl-lib)
(defconst emacsvox-native-tests-root
  (expand-file-name "../" (file-name-directory load-file-name)))
(load (expand-file-name "utils/emacsvox-native-bytecode.el" emacsvox-native-tests-root) nil t)

(defun emacsvox-native-tests--registry (root)
  (make-directory (expand-file-name "etc" root) t)
  (copy-file (expand-file-name "etc/lisp-directories" emacsvox-native-tests-root)
             (expand-file-name "etc/lisp-directories" root) t))

(defun emacsvox-native-tests--run ()
  "Exercise the native builder guard on both test platforms."
  (cl-letf (((symbol-function 'emacsvox-paths--check-native-directories)
             (if (eq system-type 'windows-nt)
                 (symbol-function 'emacsvox-paths--check-native-directories)
               #'ignore)))
    (let ((system-type 'windows-nt)) (emacsvox-native-bytecode-main))))

(ert-deftest emacsvox-build-config-inherits-make-options ()
  "Recursive configuration accepts keep-going and dry-run flags as options."
  (skip-unless (executable-find "make"))
  (with-temp-buffer
    (let ((status (call-process
                   "make" nil t nil "--no-print-directory" "-kn" "-C"
                   emacsvox-native-tests-root "config"
                   (concat "EMACS=" (expand-file-name invocation-name
                                                      invocation-directory)))))
      (ert-info ((buffer-string))
        (should (zerop status)))
      (should (string-match-p "emacsvox-auto-generate-autoloads" (buffer-string))))))

(ert-deftest emacsvox-build-dev-preview-defers-preflight ()
  "Show the build and preflight without checking unbuilt files."
  (skip-unless (executable-find "make"))
  (with-temp-buffer
    (should (zerop (call-process "make" nil t nil "--no-print-directory" "-Bn" "-C"
                                 emacsvox-native-tests-root "EMACS=false" "bytecode-dev")))
    (goto-char (point-min))
    (should (search-forward "emacsvox-bytecode-incremental" nil t))
    (should (search-forward "--question all" nil t))
    (should (search-forward "emacsvox-paths--check-bytecode" nil t))))

(ert-deftest emacsvox-native-build-matches-canonical-make-inventory ()
  (let ((native (mapcar (lambda (path) (concat (file-relative-name path (expand-file-name "lisp" emacsvox-native-tests-root)) "c"))
                        (emacsvox-native-bytecode-plan emacsvox-native-tests-root)))
        expected)
    (with-temp-buffer
      (should (zerop (call-process "make" nil t nil "--no-print-directory" "-s" "-C"
                                   (expand-file-name "lisp" emacsvox-native-tests-root)
                                   "documentation-modules")))
      (setq expected (split-string (buffer-string))))
    (should (equal (sort native #'string<) (sort expected #'string<)))))

(ert-deftest emacsvox-native-build-expands-variables-and-orders-dependencies ()
  (let ((root (make-temp-file "emacsvox-native-plan-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "lisp" root))
          (emacsvox-native-tests--registry root)
          (with-temp-file (expand-file-name "lisp/Makefile" root)
            (insert "BASE = voice.elc\nOBJECTS = app.elc $(BASE)\napp.elc: $(BASE)\n"))
          (should (equal (mapcar #'file-name-nondirectory (emacsvox-native-bytecode-plan root))
                         '("voice.el" "app.el")))
          (with-temp-file (expand-file-name "lisp/Makefile" root)
            (insert "OBJECTS = app.elc voice.elc\napp.elc: voice.elc\nvoice.elc: app.elc\n"))
          (should-error (emacsvox-native-bytecode-plan root)))
      (delete-directory root t))))
(ert-deftest emacsvox-native-build-check-rejects-missing-mismatched-and-orphaned-bytecode ()
  (let* ((root (make-temp-file "emacsvox-native-check-" t))
         (process-environment (copy-sequence process-environment))
         (source (expand-file-name "lisp/app.el" root))
         (compiled (concat source "c")))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "lisp" root))
          (emacsvox-native-tests--registry root)
          (with-temp-file (expand-file-name "lisp/Makefile" root) (insert "OBJECTS = app.elc\n"))
          (with-temp-file source (insert "; source\n"))
          (setenv "EMACSVOX_NATIVE_ROOT" (base64-encode-string (encode-coding-string root 'utf-8) t))
          (setenv "EMACSVOX_NATIVE_BYTECODE" "check")
          (should-error (emacsvox-native-tests--run))
          (with-temp-file compiled (insert ";;; in Emacs version 29.4\n"))
          (should (string-match-p "rerun the Windows installer"
                                  (error-message-string
                                   (should-error (emacsvox-native-tests--run)))))
          (with-temp-file compiled (insert ";;; in Emacs version " emacs-version "\n"))
          (should (string-match-p "1 modules" (with-output-to-string (emacsvox-native-tests--run))))
          (with-temp-file (expand-file-name "lisp/removed.elc" root) (insert "; orphan\n"))
          (should (string-match-p "rerun the Windows installer"
                                  (error-message-string
                                   (should-error (emacsvox-native-tests--run))))))
      (delete-directory root t))))

(ert-deftest emacsvox-native-check-matches-make-dependency-freshness ()
  "Native checks reject the same source and dependency staleness as Make."
  (skip-unless (executable-find "make"))
  (let* ((root (make-temp-file "emacsvox-native-edges-" t))
         (directory (expand-file-name "lisp" root))
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (make-directory directory)
          (make-directory (expand-file-name "etc" root))
          (with-temp-file (expand-file-name "etc/lisp-directories" root)
            (insert ".\nterminal/adapters/demo\n"))
          (make-directory (expand-file-name "terminal/adapters/demo" directory) t)
          (with-temp-file (expand-file-name "Makefile" directory)
            (insert "OBJECTS = terminal/adapters/demo/app.elc middle.elc base.elc\n"
                    "all: $(OBJECTS)\nterminal/adapters/demo/app.elc: middle.elc\nmiddle.elc: base.elc\n"
                    "%.elc: %.el\n\t@touch $@\n"))
          (setenv "EMACSVOX_NATIVE_ROOT"
                  (base64-encode-string (encode-coding-string root 'utf-8) t))
          (setenv "EMACSVOX_NATIVE_BYTECODE" "check")
          (dolist (case '((current (100 100 100) nil t)
                          (direct (100 120 110) nil nil)
                          (transitive (120 110 130) nil nil)
                          (missing (100 110 120) missing nil)
                          (source (100 110 120) source nil)))
            (ert-info ((format "Freshness case: %s" (car case)))
              (cl-mapc
               (lambda (name age)
                 (let* ((source (expand-file-name (concat name ".el") directory))
                        (compiled (concat source "c")))
                   (with-temp-file source (insert "; fixture source\n"))
                   (set-file-times source (seconds-to-time 1000000000))
                   (with-temp-file compiled
                     (insert ";;; in Emacs version " emacs-version "\n"))
                   (set-file-times compiled (seconds-to-time (+ 1000000000 age)))))
               '("base" "middle" "terminal/adapters/demo/app") (nth 1 case))
              (pcase (nth 2 case)
                ('missing (delete-file (expand-file-name "base.elc" directory)))
                ('source (set-file-times (expand-file-name "base.el" directory)
                                         (seconds-to-time 1000000200))))
              (let (failure)
                (condition-case error-data
                    (with-output-to-string
                      (emacsvox-native-tests--run))
                  (error (setq failure (error-message-string error-data))))
                (should (eq (not failure) (nth 3 case)))
                (when (memq (car case) '(direct transitive))
                  (should (string-match-p "dependency" failure))))
              (with-temp-buffer
                (let ((status (call-process "make" nil t nil "-C" directory
                                            "--question" "all")))
                  (should (memq status '(0 1)))
                  (should (eq (zerop status) (nth 3 case)))))
              ;; The top-level preflight must still reject stale inputs
              ;; after a forced build, even when the Emacs checks succeed.
              (with-temp-buffer
                (let ((status (call-process
                               "make" nil t nil "-B" "-C" root "-f"
                               (expand-file-name "Makefile" emacsvox-native-tests-root)
                               (concat "OMNIVOX_RELEASE_DIR=" emacsvox-native-tests-root
                                       "servers/omnivox-release")
                               "EMACS=true" "bytecode-check")))
                  (should (eq (zerop status) (nth 3 case))))))))
      (delete-directory root t))))

(ert-deftest emacsvox-build-dev-isolates-load-sensitive-modules ()
  "Keep optional packages and Help keymaps from changing compiler output."
  (skip-unless (executable-find "make"))
  (with-temp-buffer
    (should (zerop (call-process "make" nil t nil "--no-print-directory" "-Bn" "-C"
                                 (expand-file-name "lisp" emacsvox-native-tests-root)
                                 "batch-incremental" "nonterminal")))
    ;; Loading Ido in another integration changes the binding of ido-case-fold
    ;; while compiling MPlayer.  Its code must be independent of build order.
    ;; An already loaded Help map also adds bindings to its generated docstring.
    (dolist (file '("integrations/emacsvox-m-player.el" "ui/emacsvox-aural-ui.el"))
      (goto-char (point-min))
      (should (search-forward (concat "batch-byte-compile " file) nil t))
      (should (search-forward "emacsvox-bytecode-incremental" nil t)))
    ;; Neither the isolated build nor the startup check should visit
    ;; Term through its integration entry point or its dependencies.
    (dolist (path '("terminal/" "integrations/emacsvox-eterm.el"))
      (goto-char (point-min))
      (should-not (search-forward (concat "batch-byte-compile " path) nil t)))))

(ert-deftest emacsvox-build-dev-shares-startup-for-terminal-edits ()
  "Generate autoloads once and isolate the compiler for mixed changes."
  (skip-unless (executable-find "make"))
  (let* ((root (make-temp-file "emacsvox dev " t))
         (default-directory (file-name-as-directory root))
         (modules '("terminal/demo" "core/demo-menu" "integrations/demo-addon"
                    "ui/emacsvox-aural-ui"))
         (objects (concat "OBJECTS=" (mapconcat (lambda (name) (concat name ".elc")) modules " "))))
    (unwind-protect
        (progn
          (copy-file (expand-file-name "lisp/Makefile" emacsvox-native-tests-root) "Makefile")
          (dolist (name modules)
            (make-directory (file-name-directory name) t)
            (write-region "" nil (concat name ".el") nil 'silent))
          (dolist (case '((clean 4) (terminal 1) (mixed 2) (integration 3)))
            (ert-info ((format "Build case %s" (car case)))
              (pcase (car case)
                ('terminal
                 (dolist (name (cdr modules))
                   (write-region "" nil (concat name ".elc") nil 'silent)))
                ('mixed (delete-file "core/demo-menu.elc"))
                ('integration (delete-file "integrations/demo-addon.elc")))
              (with-temp-buffer
                ;; Echo the argument lists without starting real compilers.
                (should (zerop (call-process "make" nil t nil "--no-print-directory" "-s"
                                             objects "EMACS=echo" "batch-dev")))
                (goto-char (point-min))
                (should (= (cadr case) (how-many "package-initialize")))
                (should (= 1 (how-many "emacsvox-auto-generate-autoloads")))
                (should (search-forward "emacsvox-auto-generate-autoloads" nil t))
                (should (search-forward "emacsvox-loaddefs.el" nil t))
                (should (search-forward "emacsvox-bytecode-incremental" nil t))))))
      (delete-directory root t))))

(ert-deftest emacsvox-build-incremental-follows-make-dependencies ()
  "Compile only stale modules and their dependents, in dependency order."
  (require 'bytecomp)
  (let* ((root (make-temp-file "emacsvox batch " t))
         (default-directory (expand-file-name "lisp/" root))
         (files '("core/app.el" "middle.el" "base.el" "other.el"))
         (compile (symbol-function 'byte-compile-file))
         calls)
    (unwind-protect
        (progn
          (make-directory (expand-file-name "core" default-directory) t)
          (emacsvox-native-tests--registry root)
          (with-temp-file "Makefile"
            (insert "OBJECTS = core/app.elc other.elc middle.elc base.elc\n"
                    "core/app.elc: middle.elc\nmiddle.elc: base.elc\n"))
          (dolist (file files)
            (with-temp-file file (insert ";;; -*- lexical-binding: t; -*-\n(provide 'fixture)\n")))
          (cl-letf (((symbol-function 'byte-compile-file)
                     (lambda (source &rest args)
                       (push (file-relative-name source) calls)
                       (apply compile source args))))
            (emacsvox-bytecode-incremental root)
            (should (equal (reverse calls) '("base.el" "middle.el" "core/app.el" "other.el")))
            (setq calls nil)
            (emacsvox-bytecode-incremental root)
            (should-not calls)
            (set-file-times "middle.elc" (seconds-to-time 1))
            (emacsvox-bytecode-incremental root)
            (should (equal (reverse calls) '("middle.el" "core/app.el")))
            (setq calls nil)
            ;; Only a compiled prerequisite is newer, as after a separate build.
            (set-file-times "middle.el" (seconds-to-time 1))
            (set-file-times "middle.elc" (seconds-to-time 2))
            (emacsvox-bytecode-incremental root)
            (should (equal (reverse calls) '("middle.el" "core/app.el")))
            (setq calls nil)
            (delete-file "base.elc")
            (emacsvox-bytecode-incremental root)
            (should (equal (reverse calls) '("base.el" "middle.el" "core/app.el"))))
          (delete-file "base.elc")
          (cl-letf (((symbol-function 'byte-compile-file) (lambda (_) nil)))
            (should-error (emacsvox-bytecode-incremental root))))
      (delete-directory root t))))

(ert-deftest emacsvox-build-incremental-keeps-safety-checks-in-later-files ()
  "An earlier module's speed settings must not weaken another module."
  (require 'bytecomp)
  (let* ((root (make-temp-file "emacsvox-build-safety-" t))
         (default-directory (expand-file-name "lisp/" root))
         (cl--optimize-safety 1)
         (cl--optimize-speed 1)
         (byte-compile-delete-errors nil)
         (byte-optimize t))
    (unwind-protect
        (progn
          (make-directory default-directory)
          (emacsvox-native-tests--registry root)
          (with-temp-file "Makefile" (insert "OBJECTS = fast.elc pair.elc\n"))
          (with-temp-file "fast.el"
            (insert ";;; -*- lexical-binding: t; -*-\n(require 'cl-lib)\n"
                    "(cl-declaim (optimize (safety 0) (speed 3)))\n"))
          (with-temp-file "pair.el"
            (insert ";;; -*- lexical-binding: t; -*-\n(require 'cl-lib)\n"
                    "(defun emacsvox-test-pair (value)\n"
                    "  (cl-destructuring-bind (a b) value (list b a)))\n"))
          (emacsvox-bytecode-incremental root)
          (cl-letf (((symbol-function 'emacsvox-test-pair) nil))
            (load (expand-file-name "pair.elc") nil t t)
            (should (equal (emacsvox-test-pair '(1 2)) '(2 1)))
            (should-error (emacsvox-test-pair '(1)) :type 'wrong-number-of-arguments)))
      (delete-directory root t))))

(ert-deftest emacsvox-native-build-rejects-invalid-inventory-and-dependency-paths ()
  (let ((root (make-temp-file "emacsvox-native-invalid-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "lisp" root))
          (emacsvox-native-tests--registry root)
          (dolist (input '("../escape.elc" "/escape.elc" "private/app.elc"
                           "integrations/deeper/app.elc" "C:/app.elc"))
            (dolist (text (list (concat "OBJECTS = " input "\n")
                               (concat "OBJECTS = app.elc\napp.elc: " input "\n")))
              (with-temp-file (expand-file-name "lisp/Makefile" root) (insert text))
              (should-error (emacsvox-native-bytecode-plan root))))
          (with-temp-file (expand-file-name "lisp/Makefile" root)
            (insert "OBJECTS = app.elc integrations/App.elc\n"))
          (should-error (emacsvox-native-bytecode-plan root)))
      (delete-directory root t))))

(provide 'emacsvox-native-bytecode-tests)
;;; emacsvox-native-bytecode-tests.el ends here
