;;; emacsvox-corfu-input-tests.el --- Corfu input without speech  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-corfu-input)
(require 'corfu)

(ert-deftest emacsvox-corfu-input-preserves-custom-popup-keys ()
  "Keep explicit popup keys and leave the user's map unchanged."
  (with-temp-buffer
    (let ((corfu-mode t) (corfu-map (make-sparse-keymap)))
      (define-key corfu-map [return] #'ignore)
      (define-key corfu-map "\t" #'corfu-complete)
      (emacsvox-completion-field--complete
       (lambda ()
         (should (eq (lookup-key corfu-map [return]) #'ignore))
         (should (eq (lookup-key corfu-map [tab]) #'corfu-complete)))
       #'identity)
      (should-not (lookup-key corfu-map [tab])))))

(ert-deftest emacsvox-corfu-input-identifies-only-its-own-menu ()
  "Corfu can be enabled while another interface has the completion keys."
  (with-temp-buffer
    (let ((corfu-mode t)
          (completion-in-region-mode t)
          (completion-in-region--data (list (point-min) (point-max-marker)))
          (minor-mode-overriding-map-alist nil))
      (emacsvox-completion-field--track (point-min) 0)
      (should (eq 'completion (emacsvox-completion-field--active-menu)))
      (emacsvox-completion-field--complete
       (lambda () (push (cons 'completion-in-region-mode corfu-map) minor-mode-overriding-map-alist))
       #'identity)
      (should (eq 'corfu (emacsvox-completion-field--active-menu)))
      (setcdr (car minor-mode-overriding-map-alist) (make-sparse-keymap))
      (should (eq 'completion (emacsvox-completion-field--active-menu))))))

(ert-deftest emacsvox-corfu-moving-field-retains-the-original-provider ()
  "Emacs must be able to recheck the same source once the lookup has ended."
  (should (advice-member-p #'emacsvox-corfu-input--capf 'corfu--capf-wrapper))
  (with-temp-buffer
    (insert "ev")
    (let ((provider (lambda () (list (point-min) (point) '("eval" "event")))))
      (corfu-mode 1)
      (unwind-protect
          (let ((result (emacsvox-completion-field--complete
                         (lambda () (corfu--capf-wrapper provider)) #'identity)))
            (should (eq (car result) provider))
            (insert "a")
            (should (equal (funcall (car result)) '(1 4 ("eval" "event")))))
        (corfu-mode -1)))))

(provide 'emacsvox-corfu-input-tests)
;;; emacsvox-corfu-input-tests.el ends here
