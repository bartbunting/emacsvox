;;; emacsvox-input-protection-tests.el --- Protection on input copies  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Check what survives when the source view or a temporary overlay goes away.

;;; Code:

(require 'ert)
(require 'emacsvox-input-protection)

(ert-deftest emacsvox-input-protection-folds-follow-the-source-view ()
  "A change of buffer must neither expose a fold nor hide visible text."
  (let* ((source (with-temp-buffer
                   (setq buffer-invisibility-spec '(fold))
                   (insert (propertize "keep" 'invisible 'other 'face 'bold) " "
                           (propertize "omit" 'invisible 'fold))
                   (emacsvox-aural-source-substring (point-min) (point-max))))
         (original (copy-sequence source))
         (buffer-invisibility-spec '(other))
         (mask (emacsvox--mask-source-folds source)))
    (should (equal "keep hidden text" (emacsvox-aural--describe-passwords mask)))
    (should (eq 'bold (get-text-property 0 'face mask)))
    (should (equal-including-properties source original))
    ;; Plain strings can carry a fold without a captured view.
    (should (equal "hidden text"
                   (emacsvox-aural--describe-passwords
                    (emacsvox--mask-source-folds (propertize "omit" 'invisible 'other)))))))

(ert-deftest emacsvox-input-protection-follows-the-copy-alone ()
  "Retain the mask after an overlay disappears and leave later input public."
  (with-temp-buffer
    (let ((mask (emacsvox-aural--mask-passwords
                 (concat "one " (propertize "two" 'secret t)))))
      (insert "one two")
      (let ((cover (make-overlay (point-min) (point-max))))
        (overlay-put cover 'secret t)
        (emacsvox--restore-inserted-masks (point-min) mask)
        (delete-overlay cover))
      (insert-and-inherit " three")
      (should (equal "one two three" (buffer-string)))
      (should (equal "one hidden password three"
                     (emacsvox-aural--describe-passwords (buffer-string)))))))

(provide 'emacsvox-input-protection-tests)
;;; emacsvox-input-protection-tests.el ends here
