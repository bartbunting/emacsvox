;;; emacsvox-terminal-replay-fixture.el --- Turn one inspection into an ERT case  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Load this file explicitly in a development session.  Arm one interaction
;; with M-x emacsvox-terminal-test-record-fixture and inspect with C-u C-e q e.
;; Leave the test in a new buffer without changing terminal focus.

;;; Code:

(require 'emacsvox-terminal-review)
(require 'pp)

(defun emacsvox-terminal-test--fixture-form (recording)
  "Return an ERT form containing just the priority checks from RECORDING."
  (let (checks)
    (dolist (event (plist-get recording :events))
      ;; Rebuild even a saved event through the recorder's allowlist.
      ;; Exclude elapsed times and observations with no replayable answer.
      (when (memq (cadr event) '(owner output reply probes))
        (let ((check (apply #'emacsvox-terminal--decision-event (cdr event))))
          (when (cadr check) (push check checks)))))
    (when checks
      `(ert-deftest emacsvox-eat-replay-recording ()
         "Check the priority decisions for one terminal interaction."
         (dolist (event ',(nreverse checks))
           (ert-info ((format "Recorded check %S" event))
             (should (equal (cadr event) (emacsvox-terminal--replay-answer event)))))))))

(defun emacsvox-terminal-test--fixture-review (recording)
  "Explain RECORDING and prepare a test only after a complete inspection."
  (let ((summary (emacsvox-terminal--explain-recording recording))
        (print-length nil)
        (print-level nil))
    (if-let* (((not (memq (plist-get recording :phase) '(full prefix))))
              ((not (assq 'failed (mapcar #'cdr (plist-get recording :events)))))
              (form (emacsvox-terminal-test--fixture-form recording))
              (source (pp-to-string form)))
        (with-current-buffer (generate-new-buffer "*Terminal replay test*")
          (buffer-disable-undo)
          (insert source)
          (goto-char (point-min))
          (special-mode)
          (set-buffer-modified-p nil)
          (format "%s. Test ready in %s" summary (buffer-name)))
      (concat summary ". No test created"))))

(defun emacsvox-terminal-test-record-fixture ()
  "Arm one priority test in a live Term, EAT or Ghostel buffer.
After the action, use C-u C-e q e to inspect it within one minute.
Review the expected decisions before copying the test into a suite."
  (interactive)
  (when emacsvox-terminal--recording
    (user-error "Inspect the current recording first with C-u C-e q e"))
  (emacsvox-terminal--submit-review
   (emacsvox-terminal--review-recording #'emacsvox-terminal-test--fixture-review)
   'output-navigation))

(provide 'emacsvox-terminal-replay-fixture)
;;; emacsvox-terminal-replay-fixture.el ends here
