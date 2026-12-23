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

(ert-deftest emacsvox-input-protection-rechecks-the-inserted-text ()
  "Retain the underlying voice and use the visibility at the destination."
  (let* ((source (concat (propertize "open" 'personality 'temporary
                                     'emacsvox--overlay-personality '(temporary . original))
                         " " (propertize "part" 'secret t)))
         (text (emacsvox--text-for-insertion source))
         (mask (emacsvox-aural--mask-passwords text)))
    (with-temp-buffer
      (insert (substring-no-properties text))
      (emacsvox--restore-inserted-voices (point-min) (point-max) text)
      (emacsvox--protect-insertion text mask (point-min) (point-max))
      (should (eq 'original (get-text-property 1 'personality)))
      (should (eq 'temporary (get-text-property 0 'personality source)))
      (should (equal "open hidden password"
                     (emacsvox-aural--describe-passwords (buffer-string))))
      (put-text-property 1 5 'invisible t)
      (should-not (emacsvox--insertion-invisible-p 1 (point-max)))
      (overlay-put (make-overlay 5 (point-max)) 'invisible t)
      (should (emacsvox--insertion-invisible-p 1 (point-max))))
    ;; A filter changed the offsets.  Only the replacement needs a full mask.
    (with-temp-buffer
      (insert "before transformed after")
      (emacsvox--protect-insertion text mask 8 19)
      (should (equal "before hidden text after"
                     (emacsvox-aural--describe-passwords (buffer-string)))))))

(ert-deftest emacsvox-input-protection-keeps-only-speech-marks-on-a-choice ()
  "Keep the same words and voice without copying a paste handler or a fold."
  (let* ((source (concat "see " (propertize "also" 'secret t 'personality 'voice-bolden
                                           'invisible t 'yank-handler '(ignore))))
         (choice (emacsvox--plain-yank-choice source)))
    (should (equal source choice))
    (should (equal "see hidden password" (emacsvox-aural--describe-passwords choice)))
    (should (eq 'voice-bolden (get-text-property 4 'personality choice)))
    (should-not (get-text-property 4 'invisible choice))
    (should-not (get-text-property 4 'yank-handler choice))
    (should (equal '(ignore) (get-text-property 4 'yank-handler source)))))

(provide 'emacsvox-input-protection-tests)
;;; emacsvox-input-protection-tests.el ends here
