;;; emacsvox-narrowing-tests.el --- Narrowing advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated narrowing advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'which-func)

(defconst emacsvox-test--narrowing-direct-advice
  '((narrow-to-region :around
     emacsvox--advice-narrow-to-region-around)
    (narrow-to-page :around
     emacsvox--advice-narrow-to-page-around)
    (narrow-to-defun :around
     emacsvox--advice-narrow-to-defun-around)
    (widen :around emacsvox--advice-widen-around))
  "Narrowing commands using individually named native advice.")

(ert-deftest emacsvox-narrowing-advice-is-directly-registered ()
  "Migrated narrowing advice uses native advice directly."
  (dolist (entry emacsvox-test--narrowing-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(defun emacsvox-test--restriction-result (command &rest arguments)
  "Return the command's one spoken result with its cue and occasion."
  (let ((emacsvox-speak-messages nil) (emacsvox-use-icons nil) events)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest args)
                 (let* ((actions (plist-get args :compatibility-actions))
                        (cue (car actions)))
                   (when cue
                     (should (eq (emacsvox-aural-compatibility-action-phase cue) 'before)))
                   (push (list text (mapcar #'emacsvox-aural-compatibility-action-value actions)
                               (plist-get args :occasion)) events)))))
      (apply #'funcall-interactively command arguments))
    (should (= (length events) 1))
    (car events)))

(ert-deftest emacsvox-page-narrowing-counts-accessible-restriction ()
  "Page narrowing reports accessible lines without requiring a mark."
  (with-temp-buffer
    (insert "one\ntwo\n\f\nthree\n")
    (goto-char (point-min))
    (set-marker (mark-marker) nil)
    (should (equal (emacsvox-test--restriction-result 'narrow-to-page nil)
                   '("Narrowed to 2 lines" (mark-object) state-change)))
    (should (equal (buffer-string) "one\ntwo\n"))
    (should (equal (emacsvox-test--restriction-result 'narrow-to-region 1 2)
                   '("Narrowed to 1 line" (mark-object) state-change)))
    (should (equal (emacsvox-test--restriction-result 'narrow-to-region 2 2)
                   '("Narrowed to an empty region" (mark-object) state-change)))))

(ert-deftest emacsvox-defun-narrowing-feedback-is-target-aware ()
  "Report the selected function and distinguish a single-function buffer."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun sample-function ()\n  1)\n")
    (goto-char 10)
    (should (equal (emacsvox-test--restriction-result 'narrow-to-defun)
                   '("Whole buffer, function sample-function" nil inspection)))
    (should-not (buffer-narrowed-p))
    (goto-char (point-max))
    (insert "(defun other () 2)\n")
    (goto-char 10)
    (should (equal (emacsvox-test--restriction-result 'narrow-to-defun)
                   '("Narrowed to function sample-function" (mark-object) state-change)))
    (should (buffer-narrowed-p))))

(ert-deftest emacsvox-widen-feedback-preserves-order ()
  "Widening can leave a read-only buffer or a labelled restriction in effect."
  (with-temp-buffer
    (insert "first\nsecond\nthird\n")
    (setq buffer-read-only t)
    (with-restriction 7 14 :label 'test
      (narrow-to-region 8 9)
      (should (equal (emacsvox-test--restriction-result 'widen)
                     '("Still narrowed to 1 line" nil state-change)))
      (should (equal (buffer-string) "second\n")))
    (narrow-to-region 2 10)
    (should (equal (emacsvox-test--restriction-result 'widen)
                   '("Whole buffer accessible, read-only" (open-object) state-change)))
    (should-not (buffer-narrowed-p))
    (should buffer-read-only)
    (should (equal (emacsvox-test--restriction-result 'widen)
                   '("Whole buffer accessible, read-only" nil inspection)))
    (setq buffer-read-only nil)
    (should (equal (emacsvox-test--restriction-result 'narrow-to-region 1 (point-max))
                   '("Whole buffer accessible" nil inspection)))))

(ert-deftest emacsvox-narrowing-skips-internal-and-rejected-operations ()
  "Internal restrictions and an invalid range must not announce a result."
  (with-temp-buffer
    (insert "one\ntwo\n")
    (let (events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest args) (push args events))))
        (narrow-to-region 2 5)
        (widen)
        (should-error (funcall-interactively #'narrow-to-region 1 100)
                      :type 'args-out-of-range)
        (should-not (buffer-narrowed-p))
        (should-not events)))))

(provide 'emacsvox-narrowing-tests)
;;; emacsvox-narrowing-tests.el ends here
