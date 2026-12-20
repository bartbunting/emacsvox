;;; emacsvox-autoload-tests.el --- Autoload generation tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify the Emacs 31 loaddefs generation path.

;;; Code:

(require 'cl-lib)
(require 'ert)

(load
 (expand-file-name
  "../lisp/emacsvox-autoload.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(defvar emacsvox-auto-autoloads-file)
(defvar emacsvox-lisp-directory)

(defconst emacsvox-autoload-tests--root
  (expand-file-name
   "../" (file-name-directory (or load-file-name buffer-file-name))))

(defun emacsvox-autoload-tests--layout (directory)
  (make-directory directory t)
  (make-directory (expand-file-name "../etc" directory) t)
  (copy-file (expand-file-name "etc/lisp-directories" emacsvox-autoload-tests--root)
             (expand-file-name "../etc/lisp-directories" directory) t)
  (copy-file (expand-file-name "lisp/emacsvox-paths.el" emacsvox-autoload-tests--root)
             (expand-file-name "emacsvox-paths.el" directory) t))

(ert-deftest emacsvox-autoload-generation-uses-loaddefs-gen ()
  "Autoload generation calls the supported Emacs 31 API directly."
  (let ((emacsvox-lisp-directory "/tmp/emacsvox-lisp")
        (emacsvox-auto-autoloads-file "/tmp/emacsvox-loaddefs.el")
        observed)
    (cl-letf (((symbol-function 'emacsvox-paths--check-sources) #'ignore)
              ((symbol-function 'emacsvox-paths--source-directories)
               (lambda (_) '("/tmp/emacsvox-lisp/" "/tmp/emacsvox-lisp/ui/")))
              ((symbol-function 'loaddefs-generate)
               (lambda (&rest arguments)
                 (setq observed arguments)
                 'generated))
              ((symbol-function 'locate-library)
               (lambda (&rest _)
                 (error "Legacy loaddefs probe invoked")))
              ((symbol-function 'update-directory-autoloads)
               (lambda (&rest _)
                 (error "Legacy autoload generator invoked"))))
      (should (eq (emacsvox-auto-generate-autoloads) 'generated)))
    (should
     (equal
      observed
      '(("/tmp/emacsvox-lisp/" "/tmp/emacsvox-lisp/ui/") "/tmp/emacsvox-loaddefs.el" nil nil nil t)))))

(ert-deftest emacsvox-make-config-refreshes-autoloads ()
  "Repeated configuration refreshes edited, added, and removed commands."
  (skip-unless (and (executable-find "make") (not (eq system-type 'windows-nt))))
  (let* ((tree (make-temp-file "emacsvox-autoload-refresh-" t))
         (root (expand-file-name "lisp" tree))
         (default-directory (file-name-as-directory root))
         (process-environment (copy-sequence process-environment))
         (emacs (expand-file-name invocation-name invocation-directory))
         (index (expand-file-name "emacsvox-loaddefs.el" root)))
    (unwind-protect
        (cl-labels
            ((write-module
              (file forms)
              (with-temp-file (expand-file-name file root)
                (insert ";;; Fixture -*- lexical-binding: t; -*-\n" forms)))
             (run
              (program &rest arguments)
              (with-temp-buffer
                (let ((status (apply #'call-process program nil t nil arguments)))
                  (unless (eq status 0)
                    (ert-fail (format "%s exited %s: %s"
                                      program status (buffer-string)))))))
             (configure
              ()
              (run "make" "config" (concat "EMACS=" emacs) "BATCH=-Q --batch"))
             (verify
              (form)
              ;; A fresh process must see only the newly generated index.
              (run emacs "-Q" "--batch" "-L" root "-l" "emacsvox-paths"
                   "--eval" (prin1-to-string `(emacsvox-paths--register ,root)) "-l" index
                   "--eval"
                   (prin1-to-string
                    `(progn
                       (require 'ert)
                       ,@(mapcar (lambda (check) `(should ,check))
                                 (cdr form)))))))
          (emacsvox-autoload-tests--layout root)
          (dolist (name '("MAKEFLAGS" "MAKEOVERRIDES" "MFLAGS" "MAKELEVEL" "EMACS"))
            (setenv name nil))
          (copy-file (expand-file-name "lisp/Makefile" emacsvox-autoload-tests--root)
                     (expand-file-name "Makefile" root))
          (copy-file (expand-file-name "lisp/emacsvox-autoload.el"
                                       emacsvox-autoload-tests--root)
                     (expand-file-name "emacsvox-autoload.el" root))
          (write-module "emacsvox-preamble.el"
                        "(setq emacsvox-lisp-directory default-directory)\n")
          (write-module "emacsvox-omnivox-components.el" "; Unchanged module.\n")
          (write-module "example.el"
                        (concat ";;;###autoload\n"
                                "(defun ev-fixture () \"Original.\" "
                                "(interactive) 'original)\n"))
          (configure)
          (verify '(and (commandp 'ev-fixture)
                        (autoloadp (symbol-function 'ev-fixture))
                        (equal (documentation 'ev-fixture) "Original.")
                        (eq (ev-fixture) 'original)))
          (write-module "example.el"
                        (concat ";;;###autoload\n"
                                "(defun ev-fixture (value) \"Updated.\" "
                                "(interactive \"p\") value)\n"))
          ;; Neither the old Make prerequisite nor timestamp-based rescans
          ;; can detect this replacement.  Full configuration must do so.
          (set-file-times (expand-file-name "example.el" root) '(0 1 0 0))
          (configure)
          (verify '(and (commandp 'ev-fixture)
                        (string-prefix-p "Updated." (documentation 'ev-fixture))
                        (string-search "(fn VALUE)" (documentation 'ev-fixture t))
                        (eq (ev-fixture 'updated) 'updated)))
          (write-module "added.el"
                        (concat ";;;###autoload\n"
                                "(defun ev-added () (interactive) 'added)\n"))
          (set-file-times (expand-file-name "added.el" root) '(0 1 0 0))
          (configure)
          (verify '(and (commandp 'ev-added) (eq (ev-added) 'added)))
          (write-region "terminal/adapters/demo\n" nil
                        (expand-file-name "../etc/lisp-directories" root) t 'silent)
          (make-directory (expand-file-name "terminal/adapters/demo" root) t)
          (rename-file (expand-file-name "example.el" root)
                       (expand-file-name "terminal/adapters/demo/example.el" root))
          (configure)
          (verify '(and (eq (ev-fixture 'moved) 'moved)
                        (string-match-p "/terminal/adapters/demo/example.el"
                                        (symbol-file 'ev-fixture))))
          (delete-file (expand-file-name "terminal/adapters/demo/example.el" root))
          (configure)
          (verify '(and (not (fboundp 'ev-fixture))
                        (commandp 'ev-added) (eq (ev-added) 'added)))
          (configure)
          (verify '(and (not (fboundp 'ev-fixture))
                        (commandp 'ev-added) (eq (ev-added) 'added))))
      (delete-directory tree t))))

(ert-deftest emacsvox-autoload-transient-prefix-stays-lazy ()
  "Generate a command autoload without evaluating its Transient module."
  (let* ((tree (make-temp-file "emacsvox-transient-autoload-" t))
         (root (expand-file-name "lisp" tree))
         (emacs (expand-file-name invocation-name invocation-directory))
         (index (expand-file-name "emacsvox-loaddefs.el" root))
         (generator (expand-file-name "lisp/emacsvox-autoload.el"
                                      emacsvox-autoload-tests--root)))
    (unwind-protect
        (progn
          (emacsvox-autoload-tests--layout root)
          (with-temp-file (expand-file-name "fixture-menu.el" root)
            (insert ";;; fixture-menu.el -*- lexical-binding: t; -*-\n"
                    "(error \"Autoload generation evaluated the menu module\")\n"
                    ";;;###autoload\n"
                    "(transient-define-prefix emacsvox-test-lazy-menu ()\n"
                    "  \"A lazy menu.\" [\"Finish\" (\"q\" \"Quit\" transient-quit-one)])\n"))
          ;; Separate processes keep already loaded macros from masking the bug.
          (dolist (arguments
                   (list
                    (list "--eval"
                          (prin1-to-string
                           `(setq emacsvox-lisp-directory ,root
                                  emacsvox-auto-autoloads-file ,index))
                          "-l" generator "-f" "emacsvox-auto-generate-autoloads")
                    (list "-L" root "-l" index "--eval"
                          (prin1-to-string
                           '(progn
                              (unless (and (commandp 'emacsvox-test-lazy-menu)
                                           (autoloadp (symbol-function 'emacsvox-test-lazy-menu)))
                                (error "Menu must remain an interactive autoload"))
                              (when (featurep 'transient)
                                (error "Loading the index must not load Transient")))))))
            (with-temp-buffer
              (unless (zerop (apply #'call-process emacs nil t nil
                                   "-Q" "--batch" arguments))
                (ert-fail (buffer-string))))))
      (delete-directory tree t))))

(ert-deftest emacsvox-portable-configure-generates-loaddefs ()
  "The Emacs-only first-run command works without Make or the current directory."
  (let* ((root (make-temp-file "emacsvox-configure-" t))
         (etc-directory (expand-file-name "etc" root))
         (lisp-directory (expand-file-name "lisp" root))
         (emacs (expand-file-name invocation-name invocation-directory))
         (output (generate-new-buffer " *emacsvox-configure-output*")))
    (unwind-protect
        (progn
          (make-directory etc-directory)
          (emacsvox-autoload-tests--layout lisp-directory)
          (copy-file
           (expand-file-name
            "etc/configure-emacsvox.el" emacsvox-autoload-tests--root)
           (expand-file-name "configure-emacsvox.el" etc-directory))
          (copy-file
           (expand-file-name
            "lisp/emacsvox-autoload.el" emacsvox-autoload-tests--root)
           (expand-file-name "emacsvox-autoload.el" lisp-directory))
          (with-temp-file (expand-file-name "example.el" lisp-directory)
            (insert
             (concat
              ";;; example.el --- Portable configuration fixture "
              "-*- lexical-binding: t; -*-\n")
             ";;;###autoload\n"
             "(defun emacsvox-test-configured-command () (interactive))\n"))
          (let ((default-directory temporary-file-directory))
            (let ((status
                   (call-process
                    emacs nil output nil "-Q" "--batch" "-l"
                    (expand-file-name
                     "configure-emacsvox.el" etc-directory))))
              (unless (zerop status)
                (ert-fail
                 (format
                  "Portable configuration exited %s: %s"
                  status
                  (with-current-buffer output (buffer-string)))))))
          (should
           (file-readable-p
            (expand-file-name "emacsvox-loaddefs.el" lisp-directory)))
          (with-current-buffer output
            (should (string-search "Configured Emacsvox in" (buffer-string)))))
      (kill-buffer output)
      (delete-directory root t))))

(ert-deftest emacsvox-make-recursion-preserves-selected-emacs ()
  "Configuration and compilation keep local.mk and command-line selections."
  (skip-unless (and (executable-find "make") (not (eq system-type 'windows-nt))))
  (let* ((root (make-temp-file "emacsvox-make-selection-" t))
         (default-directory (file-name-as-directory root))
         (process-environment (copy-sequence process-environment))
         (log (expand-file-name "invocations" root))
         (bin (expand-file-name "bin" root))
         (selected (expand-file-name "selected-emacs" bin))
         (override (expand-file-name "override-emacs" bin)))
    (unwind-protect
        (progn
          ;; Do not let a parent `make unit-test EMACS=...' mask local.mk.
          (dolist (name '("MAKEFLAGS" "MAKEOVERRIDES" "MFLAGS" "MAKELEVEL" "EMACS"))
            (setenv name nil))
          (make-directory bin)
          (setenv "PATH" (concat bin path-separator (getenv "PATH")))
          (dolist (entry '(("emacs" . "fallback") ("selected-emacs" . "local")
                           ("override-emacs" . "override")))
            (let ((path (expand-file-name (car entry) bin)))
              (with-temp-file path
                (insert "#!/bin/sh\nprintf '%s\\n' " (cdr entry) " >> "
                        (shell-quote-argument log) "\n"))
              (set-file-modes path #o755)))
          (copy-file (expand-file-name "Makefile" emacsvox-autoload-tests--root)
                     (expand-file-name "Makefile" root))
          (make-directory (expand-file-name "servers/omnivox-release" root) t)
          (copy-file
           (expand-file-name "servers/omnivox-release/toolchain.lock"
                             emacsvox-autoload-tests--root)
           (expand-file-name "servers/omnivox-release/toolchain.lock" root))
          (make-directory (expand-file-name "etc" root))
          (with-temp-file (expand-file-name "etc/Makefile" root)
            (insert "config:\n\t@:\n"))
          (make-directory (expand-file-name "lisp" root))
          (with-temp-file (expand-file-name "lisp/Makefile" root)
            (insert "override OBJECTS = fixture.elc\ninclude "
                    (replace-regexp-in-string
                     " " "\\ " (expand-file-name "lisp/Makefile"
                                                emacsvox-autoload-tests--root) t t)
                    "\n"))
          (dolist (name '("fixture.el" "emacsvox-omnivox-components.el"))
            (with-temp-file (expand-file-name (concat "lisp/" name) root)
              (insert "; fixture\n")))
          (with-temp-file (expand-file-name "local.mk" root)
            (insert "EMACS=" selected "\n"))
          (dolist (target '("config" "emacsvox"))
            (dolist (explicit '(nil t))
              (when (file-exists-p log) (delete-file log))
              (with-temp-buffer
                (let ((status
                       (apply #'call-process "make" nil t nil target
                              (when explicit (list (concat "EMACS=" override))))))
                  (unless (zerop status) (ert-fail (buffer-string)))))
              (with-temp-buffer
                (insert-file-contents log)
                (should (equal (split-string (buffer-string))
                               (make-list (if (equal target "config") 1 3)
                                          (if explicit "override" "local"))))))))
      (delete-directory root t))))

(provide 'emacsvox-autoload-tests)
;;; emacsvox-autoload-tests.el ends here
