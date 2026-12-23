;;; emacsvox-completion-field-tests.el --- Moving completion input  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Exercise the ordinary Emacs completion session without a terminal or popup package.

;;; Code:

(require 'ert)
(require 'emacsvox-completion-field)

(defvar ems--interactive-fn-name)
(defvar pcomplete-last)
(defvar pcomplete-begins)

(ert-deftest emacsvox-completion-field-finds-source-without-a-reader ()
  "Use the parsed argument during PComplete and the current field otherwise."
  (require 'pcomplete)
  (with-temp-buffer
    (insert "cat path/na")
    (let ((completion-in-region-mode t)
          (completion-in-region--data (list (copy-marker 10) (point-max-marker)))
          (pcomplete-last 1)
          (pcomplete-begins '(1 5))
          (ems--interactive-fn-name 'completion-at-point))
      (should (equal (apply #'buffer-substring (emacsvox-completion-field--source-bounds)) "na"))
      (with-temp-buffer
        (insert "012345678901")
        (should-not (emacsvox-completion-field--source-bounds)))
      (dolist (command '(pcomplete pcomplete-list))
        (let ((ems--interactive-fn-name command))
          (should (equal (apply #'buffer-substring (emacsvox-completion-field--source-bounds))
                         "path/na"))))
      (let ((completion-in-region-mode nil))
        (should-not (emacsvox-completion-field--source-bounds))))))

(ert-deftest emacsvox-completion-field-follows-the-word-in-moving-input ()
  "The word and the predicate must agree after output at the input boundary."
  (save-window-excursion
    (with-temp-buffer
      (insert "ev")
      (let ((start (point-min-marker))
            (table '("event" "eval"))
            (completion-auto-help t)
            (completion-cycle-threshold nil)
            (completion-in-region-mode-predicate #'always))
        (unwind-protect
            (progn
              (emacsvox-completion-field--complete
               (lambda () (completion-in-region start (point) table)) #'identity)
              (should (emacsvox-completion-field--active-p))
              (should (eq 'completion (emacsvox-completion-field--active-menu)))
              (should (eq table (emacsvox-completion-field--table)))
              (goto-char start)
              (insert "notice\n")
              (emacsvox-completion-field--follow (cons (point) (point-max)))
              (should (= start (point)))
              (should (equal (apply #'buffer-substring (emacsvox-completion-field--bounds)) "ev"))
              (emacsvox-completion-field--follow nil)
              (should-not completion-in-region-mode))
          (when completion-in-region-mode (completion-in-region-mode -1)))))))

(ert-deftest emacsvox-completion-field-selection-and-predicate-use-the-same-start ()
  "A menu can keep a number while the predicate retains the start marker."
  (with-temp-buffer
    (insert "to ev")
    (let* ((start (copy-marker 4))
           (completion-in-region-mode t)
           (completion-in-region--data (list 4 (point-max-marker))))
      (emacsvox-completion-field--track start 3)
      (goto-char (point-min))
      (insert "notice\n")
      (emacsvox-completion-field--follow (cons (point) (point-max)))
      (should (= start (car (emacsvox-completion-field--bounds)) (+ 3 (point))))
      (should (equal (apply #'buffer-substring (emacsvox-completion-field--bounds)) "ev"))
      ;; A new session at the same coordinates has its own end marker.
      (let ((completion-in-region--data (list (+ 3 (point)) (point-max-marker))))
        (should-not (emacsvox-completion-field--active-menu))
        (emacsvox-completion-field--follow (cons (point-min) (point-max)))
        (emacsvox-completion-field--close)
        (should completion-in-region-mode)
        (should (equal (apply #'buffer-substring (emacsvox-completion-field--bounds)) "ev"))))))

(ert-deftest emacsvox-completion-field-rechecks-only-the-original-buffer ()
  "Completing in a second buffer must leave its field independent."
  (with-temp-buffer
    (emacsvox-completion-field--complete
     (lambda ()
       (with-temp-buffer
         (insert "ev")
         (let ((completion-auto-help t) (completion-cycle-threshold nil)
               (completion-in-region-mode-predicate #'always))
           (unwind-protect
               (progn
                 (completion-in-region (point-min) (point) '("event" "eval"))
                 (emacsvox-completion-field--release)
                 (should completion-in-region-mode))
             (when completion-in-region-mode (completion-in-region-mode -1))))))
     (lambda (_) (ert-fail "Replaced the second buffer's predicate")))))

(provide 'emacsvox-completion-field-tests)
;;; emacsvox-completion-field-tests.el ends here
