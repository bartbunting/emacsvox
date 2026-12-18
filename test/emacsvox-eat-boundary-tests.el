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

(defconst emacsvox-eat-boundary--directory
  (expand-file-name "../lisp/terminal/" (file-name-directory (or load-file-name buffer-file-name))))

(defun emacsvox-eat-boundary--forms ()
  "Read top-level EAT forms paired with the name of their library."
  (let (forms)
    (dolist (file (directory-files emacsvox-eat-boundary--directory t
                                   "\\`emacsvox-eat\\(?:-[^.]+\\)?\\.el\\'"))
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
    ((or 'pop 'cl-incf 'cl-decf) (list (cadr form)))))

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

(ert-deftest emacsvox-eat-dependencies-are-acyclic ()
  "Include calls, function references and deferred loads in the dependency graph."
  (let ((forms (emacsvox-eat-boundary--forms))
        (owners (make-hash-table :test #'eq))
        (edges (make-hash-table :test #'eq))
        (done (make-hash-table :test #'eq)))
    (dolist (item forms)
      (puthash (car item) nil edges)
      (when (memq (cadr item) '(defun defmacro defsubst cl-defun))
        (puthash (caddr item) (car item) owners)))
    (dolist (item forms)
      (let ((library (car item)))
        (emacsvox-eat-boundary--walk
         (cdr item)
         (lambda (form)
           (let ((target
                  (pcase (car form)
                    ('require (and (eq (car-safe (cadr form)) 'quote) (cadr (cadr form))))
                    ('autoload (and (stringp (nth 2 form)) (intern-soft (nth 2 form))))
                    ('function (gethash (cadr form) owners))
                    (_ (gethash (car form) owners)))))
             (when (and target (not (eq target library)) (not (eq (gethash target edges 'absent) 'absent)))
               (cl-pushnew target (gethash library edges))))))))
    (should (memq 'emacsvox-eat-core (gethash 'emacsvox-eat edges)))
    (cl-labels ((visit (library path)
                  (when (memq library path)
                    (ert-fail (cons 'dependency-cycle (reverse (cons library path)))))
                  (unless (gethash library done)
                    (dolist (target (gethash library edges))
                      (visit target (cons library path)))
                    (puthash library t done))))
      (maphash (lambda (library _) (visit library nil)) edges))))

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
               '(with-temp-buffer
                  (when (featurep 'emacsvox-eat-vim-display) (error "Eager editor detection"))
                  (unless (eq (emacsvox-eat--automatic-profile
                               '(:alternate-screen t :size (40 . 3) :cursor-type :block
                                 :cursor-row 0 :cursor-column 0
                                 :rows ("word" "" "                      1,1           All")
                                 :text "word\n\n                      1,1           All"))
                              'vim)
                    (error "Editor display not recognised"))
                  (when (or (featurep 'emacsvox-eat-editor) (featurep 'emacsvox-eat-vim))
                    (error "Detection started the editor"))
                  (emacsvox-eat--set-application-profile 'vim)
                  (emacsvox-eat--profile-call :reset)
                  (unless (and (featurep 'emacsvox-eat-editor) (featurep 'emacsvox-eat-vim)
                               (not (featurep 'eat)))
                    (error "Could not use the editor independently")))))))
        (unless (eq status 0) (ert-fail (buffer-string)))))))

(provide 'emacsvox-eat-boundary-tests)
;;; emacsvox-eat-boundary-tests.el ends here
