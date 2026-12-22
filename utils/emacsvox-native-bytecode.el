;;; emacsvox-native-bytecode.el --- Windows and incremental byte-code builds -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later
;;; Commentary:
;; Consume the canonical lisp/Makefile module inventory and dependency rules.
;; Native Windows builds and the optional development batch share the
;; plan. The Windows installer needs neither a shell nor a Make executable.
;;; Code:
(require 'cl-lib)
(require 'subr-x)
(load (expand-file-name "../lisp/emacsvox-paths.el"
                        (file-name-directory load-file-name)) nil t t)

(defun emacsvox-native-bytecode--plan (root)
  "Return ordered :sources and their compiled :dependencies below ROOT."
  (let ((variables (make-hash-table :test #'equal))
        (dependencies (make-hash-table :test #'equal))
        (visited (make-hash-table :test #'equal))
        (directory (expand-file-name "lisp" root)) lines result modules)
    (emacsvox-paths--check-sources directory)
    (with-temp-buffer
      (insert-file-contents (expand-file-name "lisp/Makefile" root))
      (goto-char (point-min))
      (while (re-search-forward "\\\\\n" nil t) (replace-match " " t t))
      (setq lines (split-string (buffer-string) "\n")))
    (dolist (line lines)
      (when (string-match "^\\([A-Z_]+\\)[ \t]*=[ \t]*\\(.*\\)$" line)
        (puthash (match-string 1 line) (match-string 2 line) variables)))
    (cl-labels
        ((expand-value
           (value &optional seen)
           (save-match-data
             (replace-regexp-in-string
              "\\$(\\([A-Z_]+\\))"
              (lambda (reference)
                (let ((name (substring reference 2 -1)))
                  (when (member name seen) (error "Cyclic Makefile variable: %s" name))
                  (expand-value (or (gethash name variables)
                                    (error "Unknown Makefile variable: %s" name))
                                (cons name seen)))) value t t)))
         (visit
           (module)
           (push module modules)
           (pcase (gethash module visited)
             ('done nil)
             ('active (error "Cyclic module dependency: %s" module))
             (_ (puthash module 'active visited)
                (dolist (dependency (gethash module dependencies)) (visit dependency))
                (puthash module 'done visited)
                (push (expand-file-name (concat "lisp/" (string-remove-suffix "c" module)) root) result)))))
      (dolist (line lines)
        (when (string-match "^\\([^#\t][^:]*\\):[ \t]*\\(.*\\)$" line)
          (let* ((target-text (match-string 1 line))
                 (input-text (match-string 2 line))
                 (targets (split-string (expand-value target-text)))
                 (inputs (split-string (expand-value input-text))))
            (dolist (target targets)
              (when (string-suffix-p ".elc" target)
                (puthash target
                         (append (gethash target dependencies)
                                 (cl-remove-if-not (lambda (x) (string-suffix-p ".elc" x)) inputs))
                         dependencies))))))
      (dolist (module (split-string (expand-value (or (gethash "OBJECTS" variables) (error "Missing OBJECTS")))))
        (visit module)))
    (emacsvox-paths--validate-modules directory modules)
    (list :sources (nreverse result) :dependencies dependencies)))

(defun emacsvox-native-bytecode-plan (root)
  "Return the Makefile's compiled modules in dependency order below ROOT."
  (plist-get (emacsvox-native-bytecode--plan root) :sources))

(defun emacsvox-bytecode-incremental (root)
  "Compile stale modules under ROOT in the order declared by lisp/Makefile.
Run after loading the preamble and generated autoloads.  Check each
dependency after compiling it, so changes propagate to its callers."
  (require 'bytecomp)
  (let* ((directory (expand-file-name "lisp/" root))
         (plan (emacsvox-native-bytecode--plan root))
         (dependencies (plist-get plan :dependencies))
         (rebuilt (make-hash-table :test #'equal)))
    (dolist (source (plist-get plan :sources))
      (let* ((compiled (concat source "c"))
             (module (file-relative-name compiled directory)))
        (when (or (not (file-exists-p compiled))
                  (file-newer-than-file-p source compiled)
                  (cl-some (lambda (input)
                             (or (gethash input rebuilt)
                                 (file-newer-than-file-p (expand-file-name input directory)
                                                         compiled)))
                           (gethash module dependencies)))
          ;; A file can use cl-declaim to turn off runtime checks.  Confine
          ;; its Common Lisp and byte compiler settings to that file.
          (let ((cl--optimize-safety cl--optimize-safety)
                (cl--optimize-speed cl--optimize-speed)
                (byte-compile-delete-errors byte-compile-delete-errors)
                (byte-optimize byte-optimize))
            (unless (byte-compile-file source)
              (error "Compilation failed: %s" source)))
          (puthash module t rebuilt)
          (message "%s" (file-relative-name source directory)))))))

(defun emacsvox-native-bytecode-main ()
  "Build or check this native checkout, selected through environment data."
  (unless (and (eq system-type 'windows-nt) (version<= "30.2" emacs-version))
    (error "Native Windows Emacs 30.2+ required"))
  (let* ((root (decode-coding-string (base64-decode-string (getenv "EMACSVOX_NATIVE_ROOT")) 'utf-8))
         (directory (expand-file-name "lisp" root))
         (plan (emacsvox-native-bytecode--plan root))
         (sources (plist-get plan :sources))
         (load-prefer-newer t)
         (gc-cons-threshold 64000000))
    (if (equal (getenv "EMACSVOX_NATIVE_BYTECODE") "check")
        (progn
          (emacsvox-paths--check-bytecode directory)
          (dolist (source sources)
            (let ((compiled (concat source "c")))
              (unless (and (file-exists-p compiled)
                           (not (file-newer-than-file-p source compiled))
                           (with-temp-buffer
                             (insert-file-contents compiled nil 0 200)
                             (search-forward (concat ";;; in Emacs version " emacs-version "\n") nil t)))
                (error "Missing or stale native byte-code; rerun the Windows installer: %s" compiled))
              (dolist (dependency (gethash (file-relative-name compiled directory)
                                          (plist-get plan :dependencies)))
                (let ((input (expand-file-name dependency directory)))
                  (when (file-newer-than-file-p input compiled)
                    (error "Native byte-code %s is older than dependency %s; rerun the Windows installer"
                           compiled input)))))))
      (emacsvox-paths--clean-bytecode directory)
      (load (expand-file-name "emacsvox-preamble.el" directory) nil t)
      (load (expand-file-name "emacsvox-autoload.el" directory) nil t)
      (emacsvox-auto-generate-autoloads)
      (load (expand-file-name "emacsvox-loaddefs.el" directory) nil t)
      (require 'bytecomp)
      (dolist (source sources)
        (unless (byte-compile-file source) (error "Compilation failed: %s" source))))
    (princ (format "Native byte-code %s: %d modules, Emacs %s\n"
                   (or (getenv "EMACSVOX_NATIVE_BYTECODE") "build") (length sources) emacs-version))))
;;; emacsvox-native-bytecode.el ends here
