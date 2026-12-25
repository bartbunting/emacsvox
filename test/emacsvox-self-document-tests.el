;;; emacsvox-self-document-tests.el --- Generated reference tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Unit coverage for strict, portable generated-reference production.

;;; Code:

(require 'cl-lib)
(require 'ert)

(load
 (expand-file-name
  "../utils/self-document.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-self-document-preserves-paragraph-breaks ()
  "A longer module inventory must not join unrelated paragraphs."
  ;; With this many bytes before the first newline, cat -s dropped
  ;; the single blank line in the terminal review command's help.
  (dolist (length '(8 730112))
    (with-temp-buffer
      (let ((prefix (make-string length ?x)))
        (insert prefix "\n\nNext paragraph\n\n  \n\nLast paragraph\n")
        (self-document--clean-whitespace)
        (should (equal (buffer-string)
                       (concat prefix "\n\nNext paragraph\n\nLast paragraph\n")))))))

(ert-deftest emacsvox-self-document-rejects-undeclared-load-errors ()
  "An unexpected manifested-module error should abort generation."
  (let ((self-document-files '("good.elc" "bad.elc"))
        (self-document-declared-module-omissions nil)
        (self-document-module-results nil)
        loaded)
    (cl-letf (((symbol-function 'load)
               (lambda (file &optional _noerror _nomessage _must-suffix)
                 (let ((module (file-name-nondirectory file)))
                   (if (string= module "bad.elc")
                       (error "fixture failure")
                     (push module loaded))))))
      (let ((condition
             (should-error
              (self-document--load-manifest-modules) :type 'error)))
        (should
         (string-match-p
          "bad.elc: fixture failure" (error-message-string condition)))))
    (should (equal loaded '("good.elc")))
    (should
     (equal self-document-module-results
            '((:module "good.elc" :status loaded :detail nil)
              (:module "bad.elc" :status failed
               :detail "fixture failure"))))))

(ert-deftest emacsvox-self-document-skips-only-declared-omissions ()
  "Declared omissions should be deterministic and visibly recorded."
  (let ((self-document-files '("good.elc" "optional.elc"))
        (self-document-declared-module-omissions
         '(("optional.elc" . "requires a fixture")))
        (self-document-module-results nil)
        loaded)
    (cl-letf (((symbol-function 'load)
               (lambda (file &optional _noerror _nomessage _must-suffix)
                 (push (file-name-nondirectory file) loaded))))
      (self-document--load-manifest-modules))
    (should (equal loaded '("good.elc")))
    (should
     (equal self-document-module-results
            '((:module "good.elc" :status loaded :detail nil)
              (:module "optional.elc" :status omitted
               :detail "requires a fixture"))))))

(ert-deftest emacsvox-self-document-sanitizes-identity-defaults ()
  "Identity-derived option defaults should use semantic placeholders."
  (let ((rendered
         (self-document--portable-default-value
          'emacsvox-mail-spool-file "/var/mail/private-login")))
    (should (string-match-p "<system-mail-spool>/<login>" rendered))
    (should-not (string-match-p "private-login" rendered))))

(ert-deftest emacsvox-self-document-sanitizes-builder-home-defaults ()
  "Compile-time home defaults should use portable generated values."
  (let ((rendered
         (self-document--portable-default-value
          'emacsvox-bookshare-directory
          "/home/build-user/books/book-share")))
    (should (string-match-p "~/books/book-share" rendered))
    (should-not (string-match-p "build-user" rendered))))

(ert-deftest emacsvox-self-document-renders-nested-tone-defaults ()
  "Nested tone plists should round-trip through the generated reference."
  (let* ((tone '(:pitch 160 :duration 400 :volume 0.3
                :shape (:waveform triangle
                        :envelope (:attack-ms 5 :decay-ms 20
                                   :sustain-level 0.4 :release-ms 45))))
         (rendered (self-document--portable-default-value
                    'emacsvox-caps-lock-reminder-tone tone)))
    (should (equal (read rendered) tone))
    (should-not (string-match-p "\t" rendered))))

(ert-deftest emacsvox-self-document-rejects-unresolved-autoload-commands ()
  "A documented command should have a loaded function definition."
  (let ((command 'emacsvox-self-document-autoload-fixture))
    (unwind-protect
        (progn
          (autoload command "missing-emacsvox-fixture" "Fixture command." t)
          (let ((condition
                 (should-error
                  (self-document-command-p command) :type 'error)))
            (should
             (string-match-p
              "command is still autoloaded: emacsvox-self-document-autoload-fixture"
              (error-message-string condition)))))
      (fmakunbound command))))

(ert-deftest emacsvox-self-document-failure-preserves-destination ()
  "A staged generation failure should not overwrite either tracked output."
  (let ((directory (make-temp-file "emacsvox-self-document-output-" t)))
    (unwind-protect
        (let ((default-directory directory))
          (with-temp-file (expand-file-name "docs.texi" directory)
            (insert "original docs\n"))
          (with-temp-file (expand-file-name "keys.texi" directory)
            (insert "original keys\n"))
          (cl-letf (((symbol-function 'self-document--generate-all-modules)
                     (lambda () (error "fixture failure"))))
            (should-error (self-document-all-modules) :type 'error))
          (should
           (string=
            (with-temp-buffer
              (insert-file-contents (expand-file-name "docs.texi" directory))
              (buffer-string))
            "original docs\n"))
          (should
           (string=
            (with-temp-buffer
              (insert-file-contents (expand-file-name "keys.texi" directory))
              (buffer-string))
            "original keys\n")))
      (delete-directory directory t))))

(ert-deftest emacsvox-self-document-nested-manifest-retains-module-identity ()
  (let* ((root (make-temp-file "emacsvox-reference-layout-" t))
         (self-document-lisp-directory (expand-file-name "lisp" root))
         (self-document-files '("terminal/adapters/demo/fixture.elc"))
         (self-document-map (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "terminal/adapters/demo" self-document-lisp-directory) t)
          (make-directory (expand-file-name "etc" root))
          (with-temp-file (expand-file-name "etc/lisp-directories" root)
            (insert ".\nterminal/adapters/demo\n"))
          (with-temp-file (expand-file-name "terminal/adapters/demo/fixture.elc" self-document-lisp-directory)
            (insert "; fixture"))
          (cl-letf (((symbol-function 'process-lines) (lambda (&rest _) self-document-files)))
            (should (equal (self-document--manifest-files) self-document-files))
            (with-temp-file (expand-file-name "old.elc" self-document-lisp-directory)
              (insert "; old flat output"))
            (should-error (self-document--manifest-files)))
          (cl-letf (((symbol-function 'sd-get-commentary) (lambda (_) "Fixture."))
                    ((symbol-function 'self-document-map-symbol) #'ignore))
            (self-document-build-map))
          (should (gethash "fixture" self-document-map))
          (should-not (gethash "terminal/adapters/demo/fixture" self-document-map)))
      (delete-directory root t))))

(ert-deftest emacsvox-self-document-preserves-former-nodes ()
  "Keep old Info and HTML links without adding obsolete menu entries."
  (let* ((self-document-map (make-hash-table :test #'equal))
         (current (make-self-document :name "current" :commentary "Commands.")))
    (puthash "current" current self-document-map)
    (puthash "options" (make-self-document :name "options" :commentary "Choices.")
             self-document-map)
    (let ((self-document--node-aliases
           (self-document--parse-node-aliases
            "# Former names\nold current options\nearlier current\n")))
      (with-temp-buffer
        (self-document-insert-module-menu '("current" "options"))
        (self-document-module-preamble current)
        (should (search-backward "@ref{options}" nil t))
        (should (search-backward "@anchor{old}" nil t))
        (should (search-backward "@node current" nil t))
        (should-not (search-backward "old" nil t))
        (should (search-forward "@anchor{earlier}" nil t))))
    (puthash "empty" (make-self-document :name "empty") self-document-map)
    (dolist (row '("missing" "current options" "old current\nold options"
                   "old absent" "old empty" "old current absent" "bad@name current"))
      (ert-info (row) (should-error (self-document--parse-node-aliases row))))))

(ert-deftest emacsvox-self-document-info-alias-survives-normalization ()
  "Follow an old bookmark past option descriptions and their defaults."
  (skip-unless (executable-find "makeinfo"))
  (require 'info)
  (require 'emacsvox-docs-check "emacsvox-docs-check.el")
  (let* ((directory (make-temp-file "emacsvox-reference-link-" t))
         (default-directory (file-name-as-directory directory))
         (book (expand-file-name "test.info" directory))
         (self-document--node-aliases '(("old" "current"))))
    (unwind-protect
        (progn
          (with-temp-file "test.texi"
            (insert "\\input texinfo\n@settitle Links\n@node Top\n@top Links\n"
                    "@node Settings\n@chapter Settings\n")
            (dotimes (n 12)
              (let ((option (make-symbol (format "setting-%s" n))))
                (put option 'variable-documentation "First paragraph.\n\nSecond paragraph.")
                (set option n)
                (self-document-option option)))
            (self-document-module-preamble
             (make-self-document :name "current" :commentary "Commands."))
            (insert "@node Next\n@section Next\nOther commands.\n@bye\n"))
          (with-temp-buffer
            (let ((status (call-process "makeinfo" nil t nil "-o" book "test.texi")))
              (ert-info ((buffer-string)) (should (zerop status)))))
          (emacsvox-docs-check--normalize-info-file book)
          (with-temp-buffer
            (Info-mode)
            (Info-find-node book "old")
            (should (equal Info-current-node "current"))))
      (delete-directory directory t))))

(ert-deftest emacsvox-self-document-isolated-load-finds-nested-dependencies ()
  "Reference isolation retains declared directories even with preamble loaded."
  (require 'bytecomp)
  (let* ((root (make-temp-file "emacsvox-reference-dependencies-" t))
         (self-document-lisp-directory (expand-file-name "lisp/" root))
         (self-document-files nil)
         (self-document-module-results nil)
         (self-document-temporary-user-directory nil)
         (self-document-declared-module-omissions nil)
         (package-activated-list nil)
         (emacsvox-use-icons nil)
         (native-comp-jit-compilation nil)
         (modules '("emacsvox-setup.elc" "terminal/adapters/demo/ev-reference-adapter.elc"
                    "core/ev-reference-dependency.elc")))
    (unwind-protect
        (progn
          (dolist (directory '("etc" "lisp/core" "lisp/terminal/adapters/demo"))
            (make-directory (expand-file-name directory root) t))
          (with-temp-file (expand-file-name "etc/lisp-directories" root)
            (insert ".\ncore\nterminal/adapters/demo\n"))
          (dolist (entry '(("core/ev-reference-dependency.el"
                           . "(defun ev-reference-dependency () 'nested)\n(provide 'ev-reference-dependency)\n")
                          ("terminal/adapters/demo/ev-reference-adapter.el"
                           . "(require 'ev-reference-dependency)\n(provide 'ev-reference-adapter)\n")
                          ("emacsvox-setup.el" . "; Fixture bootstrap.\n")))
            (let* ((source (expand-file-name (car entry) self-document-lisp-directory))
                   (load-path (append (emacsvox-paths--source-directories
                                       self-document-lisp-directory) load-path)))
              (with-temp-file source
                (insert ";;; -*- lexical-binding: t; -*-\n" (cdr entry)))
              (should (byte-compile-file source))))
          ;; Compilation loaded the dependency.  The isolated loader must find
          ;; it again when the adapter is encountered before its dependency.
          (when (featurep 'ev-reference-dependency)
            (unload-feature 'ev-reference-dependency t))
          (cl-letf (((symbol-function 'self-document--manifest-files)
                     (lambda () modules)))
            (self-document-load-modules))
          (should (featurep 'ev-reference-adapter))
          (should (eq (ev-reference-dependency) 'nested))
          (should (equal (symbol-file 'ev-reference-dependency 'defun)
                         (expand-file-name "core/ev-reference-dependency.elc"
                                           self-document-lisp-directory))))
      (dolist (feature '(ev-reference-adapter ev-reference-dependency))
        (when (featurep feature) (unload-feature feature t)))
      (delete-directory root t))))

(provide 'emacsvox-self-document-tests)
;;; emacsvox-self-document-tests.el ends here
