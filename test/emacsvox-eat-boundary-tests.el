;;; emacsvox-eat-boundary-tests.el --- Check terminal module boundaries -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Inspect maintained source even when EAT is absent.  Check assignments
;; and call sites as well as library declarations.  Replay tests cover
;; the actual lifetime of callbacks and indirect changes to shared data.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'subr-x)

(defconst emacsvox-eat-boundary--directory
  (expand-file-name "../lisp/terminal/" (file-name-directory (or load-file-name buffer-file-name))))

(defun emacsvox-eat-boundary--forms ()
  "Read terminal reader and adapter forms paired with their library."
  (let (forms)
    (dolist (file (directory-files emacsvox-eat-boundary--directory t
                                   "\\`emacsvox-[^.]+\\.el\\'"))
      (let ((library (intern (file-name-base file))))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (condition-case nil
              (while t (push (cons library (read (current-buffer))) forms))
            (end-of-file nil)))))
    forms))

(defun emacsvox-eat-boundary--walk (form visit)
  "Call VISIT on each non-quoted list in FORM."
  (when (and (consp form) (not (eq (car form) 'quote)))
    (funcall visit form)
    (while (consp form)
      (emacsvox-eat-boundary--walk (car form) visit)
      (setq form (cdr form)))))

(defun emacsvox-eat-boundary--writes (form)
  "Return places directly assigned by FORM."
  (pcase (car form)
    ((or 'setq 'setq-local 'setf 'cl-psetf)
     (cl-loop for (place _) on (cdr form) by #'cddr collect place))
    ((or 'push 'cl-pushnew) (list (nth 2 form)))
    ((or 'pop 'cl-incf 'cl-decf 'set-marker) (list (cadr form)))))

(ert-deftest emacsvox-eat-state-has-one-writer ()
  "Report buffer state assigned by functions in multiple terminal libraries."
  (let ((forms (emacsvox-eat-boundary--forms))
        (variables (make-hash-table :test #'eq))
        (writes (make-hash-table :test #'eq)))
    (dolist (item forms)
      (when (memq (cadr item) '(defvar-local defcustom))
        (puthash (caddr item) t variables)))
    (should (gethash 'emacsvox-eat--generation variables))
    (dolist (item forms)
      (when (memq (cadr item) '(defun defmacro cl-defun defsubst))
        (emacsvox-eat-boundary--walk
         (cdddr item)
         (lambda (form)
           (dolist (place (emacsvox-eat-boundary--writes form))
             (let ((name (if (eq (car-safe place) 'plist-get) (cadr place) place)))
               (when (gethash name variables)
                 (cl-pushnew (car item) (gethash name writes)))))))))
    (should (gethash 'emacsvox-eat--screen-snapshot writes))
    (maphash (lambda (name libraries)
               (when (cdr libraries) (ert-fail (list name 'written-in libraries))))
             writes)))

(ert-deftest emacsvox-terminal-shared-code-uses-the-adapter ()
  "Keep renderer symbols and adapter identity out of shared readers.
Keep emulator operations in the corresponding adapter libraries."
  (dolist (item (emacsvox-eat-boundary--forms))
    (let* ((library (car item))
           (name (nth 2 item))
           (symbols (flatten-tree (cdr item)))
           (shared (and (symbolp name)
                        (string-prefix-p "emacsvox-terminal--" (symbol-name name)))))
      (when (and (not (eq library 'emacsvox-eat-session))
                 (memq 'emacsvox-terminal--adapter symbols))
        (ert-fail (list library name 'reads-adapter-directly)))
      (when (or shared
                (not (memq library '(emacsvox-eat emacsvox-eat-core emacsvox-eat-display
                                     emacsvox-eat-input emacsvox-eat-installation
                                     emacsvox-eat-render emacsvox-ghostel emacsvox-ghostel-input
                                     emacsvox-ghostel-display))))
        (dolist (symbol symbols)
          (when (and (symbolp symbol)
                     (or (memq symbol '(emacsvox-eat--adapter emacsvox-ghostel--adapter))
                         (string-match-p (rx bos (or "eat-" "ghostel-" "vterm-"))
                                         (symbol-name symbol)))
                     ;; These are the existing aural and diagnostic identifiers.
                     (not (memq symbol '(eat-output-decision eat-separator-content
                                         eat-separator-silent-content))))
            (ert-fail (list library name 'uses-renderer symbol))))))))

(ert-deftest emacsvox-terminal-adapters-load-independently ()
  "Load the engine and each adapter without the other adapters or packages."
  (let ((lisp (expand-file-name ".." emacsvox-eat-boundary--directory))
        (process-environment (copy-sequence process-environment)))
    (setenv "EMACSLOADPATH" nil)
    (setenv "TTS_PROGRAM" (expand-file-name "../servers/log-null" lisp))
    (dolist (entry '(emacsvox-terminal emacsvox-eat emacsvox-ghostel))
      (ert-info ((symbol-name entry))
        (with-temp-buffer
          (unless
              (zerop
               (call-process
                (expand-file-name invocation-name invocation-directory) nil t nil
                "-Q" "--batch" "-L" lisp "-l" "emacsvox-preamble" "--eval"
                (prin1-to-string
                 `(progn
                      (require ',entry)
                      (unless (and (featurep 'emacsvox-terminal)
                                   (commandp 'emacsvox-eat-review-screen)
                                   (commandp 'emacsvox-eat-toggle-autospeak))
                        (error "Shared terminal commands missing"))
                      (dolist (lib '(eat ghostel vterm emacsvox-eat emacsvox-eat-core
                                     emacsvox-ghostel emacsvox-eat-input emacsvox-eat-render
                                     emacsvox-eat-display emacsvox-eat-installation
                                     emacsvox-ghostel-display emacsvox-ghostel-input))
                        (when (and (featurep lib)
                                   (not (string-prefix-p ,(symbol-name entry)
                                                         (symbol-name lib))))
                          (error "Unexpected terminal dependency %s" lib)))))))
            (ert-fail (buffer-string))))))))

(defconst emacsvox-eat-boundary--contracts
  '((control
     (:label :reason :observe :key :result :describe)
     (:observe screen area evidence) (:key activity event action direction)
     (:result before after operation) (:resume-offset activity old row line)
     (:accepted-rows activity line) (:prompt-position activity row end)
     (:covered-rows old new activity operation)
     :reason :view-operations :field-feedback :prompt-only)
    (selective
     (:launch :resolve)
     (:launch screen input) (:after-echo origin screen)
     (:track old new action now timeout)
     (:receive action origin screen now)
     (:interpret screen event action direction count) (:resolve action screen now)
     (:recover screen) (:recover-field screen) :selective :expiry-reasons :reply-keys)
    (profile
     (:name :detect :evidence :interpret :resolve :present :cancel :reset)
     (:detect screen) (:visible screen) (:entry screen) (:opening screen)
     (:return screen prompt now caller override) (:evidence now)
     (:interpret event count screen now) (:resolve before after diff automatic now bell)
     (:quiet-plan) (:quiet-result keys result screen now)
     (:present result screen diff) (:cancel) (:reset)
     (:cursor screen) (:blank location inspection)
     (:selection screen) (:selection-row line) :profile :name :motions :input-keys
     :display-library))
  "Each family lists required properties followed by its allowed operations.
Lists give the arguments at the call site.  Keywords alone denote data.")

(defun emacsvox-eat-boundary--callbacks (readers definitions)
  "Check READERS against source DEFINITIONS and return the referenced functions.
Use the declared argument lists so this also covers unloaded profiles."
  (let (seen callbacks reasons)
    (pcase-dolist (`(,kind . ,options) readers)
      (when (or (not (symbolp kind)) (memq kind '(nil t automatic terminal)) (memq kind seen)
                (not (plistp options)))
        (error "Invalid or duplicate reader %S" kind))
      (push kind seen)
      (let* ((family (cond ((plist-get options :profile) 'profile)
                           ((plist-get options :selective) 'selective)
                           (t 'control)))
             (contract (assq family emacsvox-eat-boundary--contracts))
             (allowed (append '((:describe activity screen) :label :library :explanations)
                              (cddr contract)))
             keys)
        (dolist (key (cons :library (cadr contract)))
          (unless (plist-get options key) (error "Reader %s needs %s" kind key)))
        (dolist (key '(:library :display-library))
          (when (and (plist-member options key)
                     (not (and (symbolp (plist-get options key)) (plist-get options key))))
            (error "Invalid %s for %s" key kind)))
        (dolist (key '(:label :name))
          (when (and (plist-member options key)
                     (not (and (stringp (plist-get options key))
                               (not (string-blank-p (plist-get options key))))))
            (error "Invalid %s for %s" key kind)))
        (when (xor (plist-get options :quiet-plan) (plist-get options :quiet-result))
          (error "Reader %s needs both quiet callbacks" kind))
        (cl-loop for (key value) on options by #'cddr
                 for signature = (assq key allowed)
                 do
                 (when (or (memq key keys) (not (or signature (memq key allowed))))
                   (error "Duplicate or unknown %s property %s for %s" family key kind))
                 (push key keys)
                 (when signature
                   (unless (gethash value definitions)
                     (error "Unknown callback %s for %s %s" value kind key))
                   (let ((n (length (cdr signature))))
                     (pcase-let ((`(,minimum . ,maximum)
                                  (func-arity (gethash value definitions))))
                       (unless (and (<= minimum n) (or (eq maximum 'many) (<= n maximum)))
                         (error "Reader %s calls %s with %d arguments for %s" kind value n key))))
                   (push value callbacks)))
        (dolist (entry (plist-get options :explanations))
          (unless (and (car entry) (symbolp (car entry)) (stringp (cdr entry))
                       (not (string-blank-p (cdr entry)))
                       (not (memq (car entry) reasons)))
            (error "Invalid or duplicate explanation in %s for %S" kind entry))
          (push (car entry) reasons))
        (dolist (reason (append (when-let* ((r (plist-get options :reason))) (list r))
                                (plist-get options :expiry-reasons)))
          (unless (assq reason (plist-get options :explanations))
            (error "Missing explanation in %s for %s" kind reason)))))
    callbacks))

(defun emacsvox-eat-boundary--reader-references (forms owners routes)
  "Expose the quoted dispatch table in FORMS to the dependency check.
Use definition OWNERS to record which library coordinates each reader
in ROUTES. A control owns its observer and a selective reader its launch.
Profiles split detection, editing and presentation across libraries."
  (let ((definitions (make-hash-table :test #'eq)) table)
    (dolist (item forms)
      (pcase (cadr item)
        ('defun (puthash (caddr item) (list 'lambda (cadddr item) nil) definitions))
        ('defconst (when (eq (caddr item) 'emacsvox-eat--readers) (setq table item)))))
    (let ((readers (cadr (cadddr table))))
      (should (consp readers))
      (pcase-dolist (`(,kind . ,options) readers)
        (let* ((library (plist-get options :library))
               (entry (or (plist-get options :observe) (plist-get options :launch)
                          (plist-get options :interpret))))
          (unless (eq (gethash entry owners) library)
            (ert-fail (list kind entry 'not-defined-by library)))
          (if (plist-get options :profile)
              (unless (eq (gethash (plist-get options :detect) owners)
                          (or (plist-get options :display-library) library))
                (ert-fail (list kind 'wrong-display-library)))
            (puthash library (car table) routes))))
      (mapcar (lambda (name) (list (car table) 'function name))
              (emacsvox-eat-boundary--callbacks readers definitions)))))

(ert-deftest emacsvox-eat-invalid-reader-contracts ()
  "Catch misspellings, missing callbacks and the wrong reader convention."
  (let ((functions (make-hash-table :test #'eq))
        (reader '(sample :selective t :library sample-reader
                         :launch launch :interpret key :resolve resolve)))
    (puthash 'launch (lambda (_screen _input)) functions)
    (puthash 'key (lambda (_screen _key _action _direction _count)) functions)
    (puthash 'resolve (lambda (_action _screen _now)) functions)
    (should (emacsvox-eat-boundary--callbacks (list reader) functions))
    (dolist (bad (list (list reader reader) (list (butlast reader 2))
                       (list (cons 'terminal (cdr reader)))
                       (list (cons 'sample (plist-put (copy-sequence (cdr reader)) :library nil)))
                       (list (append reader '(:label "")))
                       (list (append reader '(:unknown t))) (list (append reader '(:track missing)))
                       (list (append reader '(:launch launch))) (list (append reader '(:key key)))))
      (should-error (emacsvox-eat-boundary--callbacks bad functions)))
    (puthash 'key (lambda (_event _count _screen)) functions)
    (should-error (emacsvox-eat-boundary--callbacks (list reader) functions))))

(ert-deftest emacsvox-eat-dependencies-are-acyclic ()
  "Reject cycles and direct calls that bypass reader coordination."
  (let ((forms (emacsvox-eat-boundary--forms))
        (observers '(emacsvox-eat-marked-prompt emacsvox-eat-paste emacsvox-eat-progress))
        (owners (make-hash-table :test #'eq))
        (routes (make-hash-table :test #'eq))
        (edges (make-hash-table :test #'eq))
        (done (make-hash-table :test #'eq)))
    (dolist (item forms)
      (puthash (car item) nil edges)
      (when (memq (cadr item) '(defun defmacro defsubst cl-defun))
        (puthash (caddr item) (car item) owners)))
    ;; Check the defining library.  Geometry helpers can also have
    ;; program-specific names but do not interpret the delivered key.
    (dolist (reader '(emacsvox-eat-tmux emacsvox-eat-gnu-screen))
      (should-not (eq (gethash reader edges 'absent) 'absent))
      (puthash reader 'emacsvox-eat-mux routes))
    (dolist (item (append (emacsvox-eat-boundary--reader-references forms owners routes) forms))
      (let ((library (car item)))
        (emacsvox-eat-boundary--walk
         (cdr item)
         (lambda (form)
           (when (and (or (memq library observers)
                          (memq library '(emacsvox-eat-lifecycle emacsvox-eat-mux
                                          emacsvox-eat-tmux emacsvox-eat-gnu-screen)))
                      (or (memq (car form) '(run-at-time run-with-timer run-with-idle-timer))
                          (and (memq (car form) '(current-time float-time)) (null (cdr form)))))
             (ert-fail (list library 'uses-live-clock (car form))))
           (when (and (memq library observers) (symbolp (car form))
                      (string-prefix-p "eat-term-" (symbol-name (car form))))
             (ert-fail (list library 'calls-live-terminal (car form))))
           (let ((target
                  (pcase (car form)
                    ('require (and (eq (car-safe (cadr form)) 'quote) (cadr (cadr form))))
                    ('autoload (and (stringp (nth 2 form)) (intern-soft (nth 2 form))))
                    ('function (gethash (cadr form) owners))
                    (_ (gethash (car form) owners)))))
             (when (and target (not (eq target library)) (not (eq (gethash target edges 'absent) 'absent)))
               (when-let* ((coordinator (gethash target routes))
                           ((not (eq library coordinator))))
                 (ert-fail (list library 'bypasses coordinator 'to-call target)))
               (cl-pushnew target (gethash library edges))))))))
    (should (memq 'emacsvox-eat-core (gethash 'emacsvox-eat edges)))
    ;; Each observer accepts buffer positions and returns evidence.
    ;; Only the collector can coordinate two observations of the same row.
    (dolist (observer observers)
      (should (memq observer (gethash 'emacsvox-terminal-render edges)))
      (dolist (target (gethash observer edges))
        (unless (memq target '(emacsvox-eat-capture emacsvox-eat-output emacsvox-terminal-snapshot))
          (ert-fail (list observer 'depends-on target)))))
    ;; Lifecycle may interpret the view but cannot use the adapter, start
    ;; a timer or consult the coordinator, even through a declared function.
    (dolist (target (gethash 'emacsvox-eat-lifecycle edges))
      (unless (memq target '(emacsvox-terminal-snapshot emacsvox-terminal-area
                             emacsvox-terminal-coverage emacsvox-eat-layout emacsvox-eat-prompt))
        (ert-fail (list 'emacsvox-eat-lifecycle 'depends-on target))))
    (cl-labels ((visit (library path)
                  (when (memq library path)
                    (ert-fail (cons 'dependency-cycle (reverse (cons library path)))))
                  (unless (gethash library done)
                    (dolist (target (gethash library edges))
                      (visit target (cons library path)))
                    (puthash library t done))))
      (maphash (lambda (library _) (visit library nil)) edges))))

(defun emacsvox-eat-boundary--standalone (name)
  "Run the NAME suite in a fresh Emacs without a terminal or speech."
  (let* ((directory emacsvox-eat-boundary--directory)
         (suite (expand-file-name (format "../../test/emacsvox-eat-%s-tests.el" name) directory))
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACSLOADPATH" nil)
    (setenv "TTS_PROGRAM" (expand-file-name "../../servers/log-null" directory))
    (with-temp-buffer
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory) nil t nil
              "-Q" "--batch" "-L" directory "--eval" "(setq load-prefer-newer t)"
              "-l" suite "--eval"
              (prin1-to-string
               `(let ((stats (ert-run-tests-batch ,(format "^emacsvox-eat-%s-" name))))
                  (dolist (feature '(eat emacsvox emacsvox-eat-activity emacsvox-eat-clock emacsvox-terminal-render
                                         emacsvox-aural tts-speak))
                    (when (featurep feature) (error "Unexpected dependency %s" feature)))
                  (unless (and (> (ert-stats-total stats) 0)
                               (= (ert-stats-total stats) (ert-stats-completed-expected stats))
                               (zerop (ert-stats-skipped stats)))
                    (error "Standalone terminal tests failed")))))))
        (unless (eq status 0) (ert-fail (buffer-string)))))))

(ert-deftest emacsvox-eat-standalone-lifecycle ()
  "Exercise transitions with no terminal, speech server or live clock."
  (emacsvox-eat-boundary--standalone "lifecycle"))

(ert-deftest emacsvox-eat-standalone-observers ()
  "Track rendered cells without the collector or a running terminal."
  (emacsvox-eat-boundary--standalone "observer"))

(defun emacsvox-eat-boundary--reader-files ()
  "Pair each registered callback with the library that defines it."
  (let ((forms (emacsvox-eat-boundary--forms))
        (owners (make-hash-table :test #'eq)))
    (dolist (item forms)
      (when (eq (cadr item) 'defun) (puthash (caddr item) (car item) owners)))
    (mapcar (lambda (ref)
              (let ((name (caddr ref))) (cons name (symbol-name (gethash name owners)))))
            (emacsvox-eat-boundary--reader-references forms owners (make-hash-table :test #'eq)))))

(ert-deftest emacsvox-eat-profile-loading-is-deferred ()
  "Recognition alone can leave the command interpreter and presentation unloaded."
  (let ((lisp (expand-file-name ".." emacsvox-eat-boundary--directory))
        (process-environment (copy-sequence process-environment)))
    (setenv "EMACSLOADPATH" nil)
    (setenv "TTS_PROGRAM" (expand-file-name "../servers/log-null" lisp))
    (with-temp-buffer
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory) nil t nil
              "-Q" "--batch" "-L" lisp "--eval" "(setq load-prefer-newer t)"
              "-l" "emacsvox-preamble" "-l" "emacsvox-eat" "--eval"
              (prin1-to-string
               `(with-temp-buffer
                  (dolist (entry ',(emacsvox-eat-boundary--reader-files))
                    (let* ((name (car entry))
                           (fn (symbol-function name))
                           (file (if (autoloadp fn) (cadr fn)
                                   (when-let* ((path (symbol-file name 'defun)))
                                     (file-name-base path)))))
                      (unless (equal file (cdr entry))
                        (error "Expected %s in %s, found %s" name (cdr entry) file))))
                  (when (or (featurep 'emacsvox-eat-vim-display) (featurep 'emacsvox-eat-nano-display))
                    (error "Eager editor detection"))
                  (unless (eq (emacsvox-eat--automatic-profile
                               '(:alternate-screen t :size (40 . 5) :cursor-type :block
                                 :cursor-row 1 :cursor-column 0
                                 :rows (" GNU nano 8.7   demo" "word" "" "^G Help" "^X Exit")))
                              'nano)
                    (error "Nano display not recognised"))
                  (when (or (featurep 'emacsvox-eat-editor) (featurep 'emacsvox-eat-nano)
                            (featurep 'emacsvox-eat-vim-display))
                    (error "Nano detection started an editor or another detector"))
                  (unless (eq (emacsvox-eat--automatic-profile
                               '(:alternate-screen t :size (40 . 3) :cursor-type :block
                                 :cursor-row 0 :cursor-column 0
                                 :rows ("word" "" "                      1,1           All")
                                 :text "word\n\n                      1,1           All"))
                              'vim)
                    (error "Editor display not recognised"))
                  (when (or (featurep 'emacsvox-eat-editor) (featurep 'emacsvox-eat-vim))
                    (error "Detection started the editor"))
                  (emacsvox-eat--set-application-profile 'nano)
                  (emacsvox-eat--profile-call :reset)
                  (unless (and (featurep 'emacsvox-eat-editor) (featurep 'emacsvox-eat-nano)
                               (not (featurep 'emacsvox-eat-vim)))
                    (error "Nano depends on the Vim interpreter"))
                  (emacsvox-eat--set-application-profile 'vim)
                  (emacsvox-eat--profile-call :reset)
                  (unless (and (featurep 'emacsvox-eat-editor) (featurep 'emacsvox-eat-vim)
                               (not (featurep 'eat)))
                    (error "Could not use the editor independently")))))))
        (unless (eq status 0) (ert-fail (buffer-string)))))))

(provide 'emacsvox-eat-boundary-tests)
;;; emacsvox-eat-boundary-tests.el ends here
