;;; emacsvox-overlay-tests.el --- Overlay advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated overlay advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)

(defconst emacsvox-test--overlay-direct-advice
  '((remove-overlays :around emacsvox--advice-remove-overlays-around)
    (delete-overlay :around emacsvox--advice-relocate-overlay-around)
    (overlay-put :after emacsvox--advice-overlay-put-after)
    (move-overlay :around emacsvox--advice-relocate-overlay-around))
  "Overlay functions using individually defined native advice.")

(ert-deftest emacsvox-overlay-advice-is-directly-registered ()
  "Migrated overlay advice uses native advice directly."
  (dolist (entry emacsvox-test--overlay-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-remove-overlays-preserves-unrelated-properties ()
  "A selection criterion does not give Emacsvox ownership of a text property."
  (with-temp-buffer
    (insert "a" (propertize "private" 'invisible 'secret
                             'personality 'voice-smoothen 'owner 'label) "z")
    (setq-local buffer-invisibility-spec '(secret))
    (overlay-put (make-overlay 2 9) 'owner 'to-remove)
    (remove-overlays 1 (point-max) 'owner 'to-remove)
    (remove-overlays 1 (point-max) 'personality 'voice-bolden)
    (remove-overlays 1 (point-max) 'invisible 'fold)
    (should-not (overlays-at 2))
    (should (eq (get-text-property 2 'owner) 'label))
    (should (eq (get-text-property 2 'personality) 'voice-smoothen))
    (should (invisible-p 2))
    (should (equal "az" (emacsvox-aural--feedback-copy (ems--this-line))))))

(ert-deftest emacsvox-remove-overlays-reveals-only-the-cleared-range ()
  "Splitting a fold should release only its removed part, including its voice."
  (with-temp-buffer
    (insert "ABCDEFGHI")
    (let ((overlay (make-overlay 2 9)))
      (cl-letf (((symbol-function 'tts-get-voice-for-face)
                 (lambda (face) (and (eq face 'highlight) 'voice-bolden))))
        (overlay-put overlay 'owner 'example)
        (overlay-put overlay 'face 'highlight)
        (overlay-put overlay 'invisible t)
        (remove-overlays 6 4 'owner 'example)
        (should (equal "ADEI" (emacsvox-aural--feedback-copy (ems--this-line))))
        (dolist (position '(2 6))
          (should (get-text-property position 'invisible))
          (should (eq (get-text-property position 'personality) 'voice-bolden)))
        (should-not (get-text-property 4 'personality))
        (remove-overlays)
        (should (equal "ABCDEFGHI" (emacsvox-aural--feedback-copy (ems--this-line))))
        (should-not (text-property-not-all 1 (point-max) 'personality nil))))))

(ert-deftest emacsvox-remove-overlays-accepts-bounds-beyond-the-narrowing ()
  "Do not reject a cleanup that extends past the accessible text."
  (with-temp-buffer
    (insert "abcdef")
    (let ((overlay (make-overlay 2 7)))
      (overlay-put overlay 'invisible t)
      (narrow-to-region 2 6)
      (remove-overlays 2 7 'invisible t)
      (widen)
      (should-not (overlay-buffer overlay))
      (should-not (text-property-not-all 1 (point-max) 'invisible nil)))))

(ert-deftest emacsvox-overlay-copies-keep-only-the-protected-span ()
  "Copies should retain protection after overlays move, split or disappear."
  (dolist (ems--voiceify-overlays '(t nil))
    (with-temp-buffer
      (insert "abcdefghi")
      (put-text-property 4 5 'emacsvox-aural--password-source 'hidden)
      (set-buffer-modified-p nil)
      (let ((first (make-overlay 2 5))
            (second (make-overlay 3 6)))
        (cl-labels ((copy () (buffer-substring (point-min) (point-max)))
                    (masked () (emacsvox-aural--mask-passwords (copy))))
          (overlay-put first 'secret ?A)
          (overlay-put second 'secret t)
          (let ((saved (copy)))
            (should (equal (masked) "a****fghi"))
            (should-not (get-text-property 1 'secret saved))
            (delete-overlay first)
            (should (equal (masked) "ab***fghi"))
            (move-overlay second 5 9)
            (should (equal (masked) "abc*****i"))
            (remove-overlays 6 8 'secret t)
            (should (equal (masked) "abc**fg*i"))
            (remove-overlays)
            (should (equal (masked) "abc*efghi"))
            (should (eq (get-text-property 4 'emacsvox-aural--password-source) 'hidden))
            (should (equal (emacsvox-aural--mask-passwords saved) "a****fghi"))
            (should-not (buffer-modified-p))))))))

(ert-deftest emacsvox-overlay-secret-follows-a-move-between-buffers ()
  "Move protection to a new buffer and release it after deleting the text."
  (with-temp-buffer
    (insert "Source")
    (let ((overlay (make-overlay 1 7)))
      (overlay-put overlay 'secret t)
      (with-temp-buffer
        (insert "Target")
        (overlay-put overlay 'evaporate t)
        (move-overlay overlay 1 7 (current-buffer))
        (should (equal (emacsvox-aural--mask-passwords (buffer-string)) "******"))
        (erase-buffer)
        (insert "Public")
        (should (equal (emacsvox-aural--mask-passwords (buffer-string)) "Public"))
        (should-not (memq #'emacsvox--mirror-secret-edits after-change-functions))
        (should-not (memq #'emacsvox--watch-secret-edits after-change-major-mode-hook)))
      (should (equal (emacsvox-aural--mask-passwords (buffer-string)) "Source")))))

(ert-deftest emacsvox-overlay-secret-copy-outlives-the-original ()
  "Switching modes or clearing another overlay cannot undo copy protection."
  (with-temp-buffer
    (insert "abc")
    (let ((first (make-overlay 2 3))
          (category (make-symbol "test")))
      (put category 'secret ?*)
      (overlay-put first 'category category)
      (text-mode)
      ;; Inspecting the hook list before this edit can mask the failure.
      (goto-char 2)
      (insert "X")
      (let ((copy (buffer-substring 1 5)))
        (overlay-put first 'category nil)
        (goto-char (point-max))
        (insert copy)
        (let ((second (make-overlay 5 9)))
          (overlay-put second 'secret t)
          (delete-overlay second))
        (should (equal (emacsvox-aural--mask-passwords (buffer-string)) "aXbca**c"))))))

(ert-deftest emacsvox-overlay-copy-keeps-edits-under-the-secret ()
  "Text inserted into a protected range must be safe to copy too."
  (with-temp-buffer
    (insert "Begin End")
    (let ((overlay (make-overlay 3 8 nil nil t)))
      (overlay-put overlay 'secret t)
      (goto-char 5)
      (insert "Middle")
      (goto-char (overlay-end overlay))
      (insert "Tail")
      (should (equal (emacsvox-aural--mask-passwords
                      (buffer-substring (point-min) (point-max)))
                     (concat "Be" (make-string 15 ?*) "nd")))
      (overlay-put overlay 'secret nil)
      (should (equal (emacsvox-aural--mask-passwords
                      (buffer-substring (point-min) (point-max)))
                     "BegiMiddlen ETailnd")))))

(ert-deftest emacsvox-overlay-put-mirrors-face-and-invisibility ()
  "Overlay face and invisibility properties are mirrored into buffer text."
  (with-temp-buffer
    (insert "abcdef")
    (let ((overlay (make-overlay 2 5))
          (ems--voiceify-overlays t))
      (cl-letf (((symbol-function 'tts-get-voice-for-face)
                 (lambda (face)
                   (and (eq face 'highlight) 'voice-bolden))))
        (overlay-put overlay 'face 'highlight)
        (overlay-put overlay 'invisible t))
      (should (eq (get-text-property 2 'personality)
                  'voice-bolden))
      (should (eq (get-text-property 2 'invisible) t)))))

(ert-deftest emacsvox-delete-overlay-cleans-mirrored-properties ()
  "Deleting an overlay removes its mirrored voice and invisibility."
  (with-temp-buffer
    (insert "abcdef")
    (let ((overlay (make-overlay 2 5)))
      (cl-letf (((symbol-function 'tts-get-voice-for-face)
                 (lambda (face) (and (eq face 'highlight) 'voice-bolden))))
        (overlay-put overlay 'face 'highlight)
        (overlay-put overlay 'invisible t)
        (should (get-text-property 2 'personality))
        (should (get-text-property 2 'invisible))
        (delete-overlay overlay))
      (should-not (get-text-property 2 'personality))
      (should-not (get-text-property 2 'invisible)))))

(ert-deftest emacsvox-overlay-voice-does-not-leak-after-shortening ()
  "Deleting the last highlighted character still leaves an unvoiced boundary."
  (with-temp-buffer
    (insert "word")
    (let ((overlay (make-overlay 1 5 nil t nil)))
      (cl-letf (((symbol-function 'tts-get-voice-for-face)
                 (lambda (face)
                   (and (eq face 'highlight) 'voice-bolden))))
        (overlay-put overlay 'face 'highlight)
        (delete-char -1)
        (insert-and-inherit "ds outside")
        (should (= (overlay-end overlay) 4))
        (delete-overlay overlay))
      (should (equal (buffer-string) "words outside"))
      (should-not (text-property-not-all 1 (point-max) 'personality nil)))))

(ert-deftest emacsvox-overlay-voice-preserves-other-property-stickiness ()
  "Voice mirroring preserves existing sticky and nonsticky text properties."
  (dolist (nonsticky '(nil (face) t))
    (with-temp-buffer
      (insert (propertize "word" 'face 'italic 'test-sticky t
                          'rear-nonsticky nonsticky))
      (let ((overlay (make-overlay 1 5 nil t nil)))
        (cl-letf (((symbol-function 'tts-get-voice-for-face)
                   (lambda (face)
                     (and (eq face 'highlight) 'voice-bolden))))
          (overlay-put overlay 'face 'highlight)
          (insert-and-inherit " suffix")
          (should-not (get-text-property 5 'personality))
          (should (eq (get-text-property 5 'face)
                      (and (null nonsticky) 'italic)))
          (should (eq (get-text-property 5 'test-sticky)
                      (not (eq nonsticky t))))
          (delete-overlay overlay))))))

(ert-deftest emacsvox-move-overlay-moves-mirrored-properties ()
  "Moving an overlay transfers its mirrored properties between buffers."
  (let ((source (generate-new-buffer " *emacsvox-overlay-source*"))
        (target (generate-new-buffer " *emacsvox-overlay-target*")))
    (unwind-protect
        (with-current-buffer source
          (insert "abcdef")
          (with-current-buffer target
            (insert "uvwxyz"))
          (let ((overlay (make-overlay 2 4 source)))
            (cl-letf (((symbol-function 'tts-get-voice-for-face)
                       (lambda (face) (and (eq face 'highlight) 'voice-bolden))))
              (overlay-put overlay 'face 'highlight)
              (overlay-put overlay 'invisible t)
              (move-overlay overlay 3 6 target))
            (with-current-buffer source
              (should-not (get-text-property 2 'personality))
              (should-not (get-text-property 2 'invisible)))
            (with-current-buffer target
              (should (eq (get-text-property 3 'personality)
                          'voice-bolden))
              (should (eq (get-text-property 3 'invisible) t)))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (when (buffer-live-p target)
        (kill-buffer target)))))

(ert-deftest emacsvox-overlay-moving-honors-native-bounds-and-failure ()
  "Only a successful move should transfer a voice or hide a new range."
  (with-temp-buffer
    (insert "abcdefgh")
    (let ((overlay (make-overlay 1 4)))
      (cl-letf (((symbol-function 'tts-get-voice-for-face)
                 (lambda (face) (and (eq face 'highlight) 'voice-bolden))))
        (overlay-put overlay 'face 'highlight)
        (overlay-put overlay 'invisible t)
        (should-error (move-overlay overlay 4 'invalid) :type 'wrong-type-argument)
        (should (eq (get-text-property 2 'personality) 'voice-bolden))
        (should (get-text-property 2 'invisible))
        (narrow-to-region 4 7)
        (should (eq overlay (move-overlay overlay 13 (copy-marker 5))))
        (should (= (point-min) 4))
        (should (= (point-max) 7))
        (widen)
        (should (= (overlay-start overlay) 5))
        (should (= (overlay-end overlay) 9))
        (should (equal (emacsvox-aural--feedback-copy (ems--this-line)) "abcd"))
        (should-not (get-text-property 2 'personality))
        (should (eq (get-text-property 8 'personality) 'voice-bolden))
        (delete-overlay overlay)
        (should (equal (emacsvox-aural--feedback-copy (ems--this-line)) "abcdefgh"))
        (should-not (get-text-property 8 'personality))))))

(ert-deftest emacsvox-overlay-font-lock-face-follows-the-overlay ()
  "A font-lock voice should follow a move and disappear on deletion."
  (with-temp-buffer
    (insert "abcdefgh")
    (let ((overlay (make-overlay 1 4)))
      (cl-letf (((symbol-function 'tts-get-voice-for-face)
                 (lambda (face) (and (eq face 'highlight) 'voice-bolden))))
        (overlay-put overlay 'font-lock-face 'highlight)
        (should (eq (get-text-property 2 'personality) 'voice-bolden))
        (move-overlay overlay 5 8)
        (should-not (get-text-property 2 'personality))
        (should (eq (get-text-property 6 'personality) 'voice-bolden))
        (delete-overlay overlay)
        (should-not (get-text-property 6 'personality))))))

(ert-deftest emacsvox-overlay-fold-preserves-independent-hidden-runs ()
  "Changing an overlay must not uncover source text or a later concealment."
  (dolist (operation '(clear delete move bulk))
    (with-temp-buffer
      (insert "A" (propertize "private" 'invisible 'source) "BescC")
      (setq-local buffer-invisibility-spec '(source fold mask))
      (let ((fold (make-overlay 1 (point-max))))
        (overlay-put fold 'invisible 'fold)
        (put-text-property 10 13 'invisible 'mask)
        (pcase operation
          ('delete (delete-overlay fold))
          ('clear (overlay-put fold 'invisible nil))
          ('move (move-overlay fold 1 1))
          ('bulk (remove-overlays 1 (point-max) 'invisible 'fold)))
        (should (eq (get-text-property 2 'invisible) 'source))
        (should (eq (get-text-property 10 'invisible) 'mask))
        (should (equal (emacsvox-aural--feedback-copy (ems--this-line)) "ABC"))))))

(ert-deftest emacsvox-overlay-fold-keeps-the-remaining-legacy-mask ()
  "Removing one of two folds should not unmask a raw compatibility string."
  (with-temp-buffer
    (insert "ABCDEF")
    (let ((one (make-overlay 2 5)) (two (make-overlay 3 6)))
      (overlay-put one 'invisible t)
      (overlay-put two 'invisible t)
      (delete-overlay one)
      (should (equal "ABF" (emacsvox-aural--feedback-copy (buffer-string))))
      (delete-overlay two)
      (should (equal "ABCDEF" (emacsvox-aural--feedback-copy (buffer-string)))))))

(ert-deftest emacsvox-overlay-fold-does-not-spread-after-its-end ()
  "Text inserted outside the overlay must stay visible after unfolding."
  (with-temp-buffer
    (insert "folded")
    (let ((fold (make-overlay 1 7)))
      (overlay-put fold 'invisible t)
      (insert-and-inherit " new")
      (should (= (overlay-end fold) 7))
      (should-not (invisible-p 8))
      (delete-overlay fold)
      (should (equal "folded new" (emacsvox-aural--feedback-copy (buffer-string)))))))

(ert-deftest emacsvox-overlay-fold-preserves-an-inactive-source-category ()
  "Legacy speech should follow the active fold until it is removed."
  (with-temp-buffer
    (insert "a" (propertize "folded" 'invisible 'other) "z")
    (setq-local buffer-invisibility-spec '(fold))
    (let ((overlay (make-overlay 2 8)))
      (overlay-put overlay 'invisible 'fold)
      (should (equal "az" (emacsvox-aural--feedback-copy (buffer-string))))
      (delete-overlay overlay)
      (should (eq (get-text-property 2 'invisible) 'other))
      (should (equal "afoldedz" (emacsvox-aural--feedback-copy (buffer-string)))))))

(ert-deftest emacsvox-overlay-voice-respects-muted-words ()
  "An ordinary highlight must not revive a muted part of its label."
  (dolist (style '(direct mapped personality))
    (ert-info ((format "Mute by %s" style))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (text-mode)
          (insert "Red Reed Blue\nElse")
          (font-lock-ensure)
          (goto-char 5)
          (setq-local voice-lock-mode t
                      voice-setup-local-map (make-hash-table :test #'eq))
          (puthash 'highlight 'voice-animate voice-setup-local-map)
          (pcase style
            ('direct (put-text-property 5 9 'personality 'inaudible))
            ('mapped (put-text-property 5 9 'face 'bold))
            ('personality (put-text-property 5 9 'personality 'voice-smoothen)))
          (unless (eq style 'direct)
            (emacsvox-test--command-output 'voice-setup-toggle-silence-personality))
          (let ((overlay (make-overlay 1 (line-end-position)))
                (interprogram-cut-function nil) (interprogram-paste-function nil)
                (kill-ring nil) (last-command nil))
            (overlay-put overlay 'face 'highlight)
            (redisplay t)
            (should (eq (tts-get-style 1) 'voice-animate))
            (let ((wire (car (emacsvox-test--command-output 'emacsvox-speak-line))))
              (should (string-search "Red" wire))
              (should (string-search "Blue" wire))
              (should-not (string-search "Reed" wire)))
            (move-overlay overlay 1 4)
            (should (emacsvox-aural-voice-inaudible-p (tts-get-style 5)))
            (move-overlay overlay 1 (line-end-position))
            ;; Change the underlying voice's local setting while the
            ;; highlight is still drawn, using the same voice outside it.
            (unless (eq style 'direct)
              (save-excursion
                (if (eq style 'personality)
                    (put-text-property 15 19 'personality 'voice-smoothen)
                  (put-text-property 15 19 'face 'bold))
                (goto-char 15)
                (emacsvox-test--command-output 'voice-setup-toggle-silence-personality)
                (goto-char 5)
                (should (string-search
                         "Reed" (car (emacsvox-test--command-output 'emacsvox-speak-line))))
                (goto-char 15)
                (emacsvox-test--command-output 'voice-setup-toggle-silence-personality)))
            (let ((wire (car (emacsvox-test--command-output 'kill-word))))
              (should-not (string-search "Reed" wire))
              (should (equal (car kill-ring) "Reed")))
            (delete-overlay overlay)
            (should-not (get-text-property 1 'personality))))))))

(ert-deftest emacsvox-overlay-voice-restores-the-source-on-removal ()
  "Keep original and newly supplied voices, including changes inside a run."
  (dolist (action '(delete clear bulk move))
    (with-temp-buffer
      (insert (propertize "First" 'personality 'voice-smoothen) " More")
      (let ((overlay (make-overlay 1 (point-max))))
        (cl-letf (((symbol-function 'tts-get-voice-for-face)
                   (lambda (face) (and (eq face 'highlight) 'voice-bolden))))
          (overlay-put overlay 'face 'highlight)
          (should (eq (tts-get-style 1) 'voice-bolden))
          (put-text-property 3 4 'personality 'voice-animate)
          (pcase action
            ('delete (delete-overlay overlay))
            ('clear (overlay-put overlay 'face nil))
            ('bulk (remove-overlays 1 (point-max) 'face 'highlight))
            ('move (move-overlay overlay 1 1)))
          (should (eq (tts-get-style 1) 'voice-smoothen))
          (should (eq (tts-get-style 3) 'voice-animate))
          (should-not (tts-get-style 7)))))))

(ert-deftest emacsvox-overlay-voice-follows-effective-priority ()
  "The remaining overlay regains its voice when a stronger one goes away."
  (with-temp-buffer
    (insert "abcde")
    (let ((low (make-overlay 1 4)) (high (make-overlay 2 5)))
      (cl-letf (((symbol-function 'tts-get-voice-for-face)
                 (lambda (face) (pcase face ('bold 'voice-bolden)
                                             ('italic 'voice-smoothen)))))
        (overlay-put high 'priority 5)
        (overlay-put high 'face 'bold)
        (overlay-put low 'face 'italic)
        (should (eq (tts-get-style 1) 'voice-smoothen))
        (should (eq (tts-get-style 2) 'voice-bolden))
        (delete-overlay high)
        (should (eq (tts-get-style 2) 'voice-smoothen))
        (should-not (tts-get-style 4))
        (delete-overlay low)
        (should-not (tts-get-style 2))))))

(ert-deftest emacsvox-overlay-duplicate-folded-code-can-show-both-copies ()
  "Showing all code after duplication must expose both function bodies."
  (require 'hideshow)
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun fruit ()\n  (message \"Apricots\"))\n")
    (goto-char (point-min))
    (hs-minor-mode 1)
    (let ((emacsvox-speak-messages nil)
          (transient-mark-mode t))
      (hs-hide-block)
      (should (invisible-p (save-excursion (search-forward "Apricots") (1- (point)))))
      (goto-char (point-min))
      (push-mark (point-max) t t)
      (call-interactively #'duplicate-dwim)
      (deactivate-mark)
      (hs-show-all)
      (goto-char (point-min))
      (dotimes (_ 2)
        (search-forward "Apricots")
        (should-not (invisible-p (1- (point))))
        (should (string-search "Apricots" (car (emacsvox-test--command-output
                                               'emacsvox-speak-line))))))))

(ert-deftest emacsvox-overlay-duplicate-keeps-original-voices ()
  "A transient highlight should not follow copied text to the next line."
  (dolist (voice '(nil voice-lighten inaudible))
    (with-temp-buffer
      (setq-local voice-lock-mode t)
      (insert "Red " (propertize "Pears" 'personality voice) " Yellow\n")
      (goto-char 5)
      (let ((highlight (make-overlay 5 10)))
        (cl-letf (((symbol-function 'tts-get-voice-for-face)
                   (lambda (face) (and (eq face 'highlight) 'voice-bolden))))
          (overlay-put highlight 'face 'highlight)
          (call-interactively #'duplicate-line)
          (should (eq (get-text-property 5 'personality) 'voice-bolden))
          (delete-overlay highlight))
        (goto-char (point-max))
        (search-backward "Pears")
        (should (eq (get-text-property (point) 'personality) voice))
        (should-not (get-text-property (point) 'emacsvox--overlay-personality))
        (let ((wire (car (emacsvox-test--command-output 'emacsvox-speak-line))))
          (should (string-search "Yellow" wire))
          (should (eq (not (string-search "Pears" wire)) (eq voice 'inaudible))))))))

(ert-deftest emacsvox-overlay-paste-uses-the-original-settings ()
  "Pasting into another buffer keeps explicit settings under the highlight."
  (dolist (mode '(text-mode org-mode))
    (let ((interprogram-cut-function nil) (interprogram-paste-function nil)
          (kill-ring nil) (kill-ring-yank-pointer nil))
      (with-temp-buffer
        (insert "Green " (propertize "Red" 'personality 'voice-animate)
                " " (propertize "Pears" 'personality 'inaudible) " Apples")
        (cl-letf (((symbol-function 'tts-get-voice-for-face)
                   (lambda (face) (and (eq face 'highlight) 'voice-bolden))))
          (overlay-put (make-overlay 1 (point-max)) 'face 'highlight))
        (overlay-put (make-overlay 1 6) 'invisible t)
        (overlay-put (make-overlay 17 23) 'secret t)
        (kill-ring-save (point-min) (point-max)))
      (with-temp-buffer
        (funcall mode)
        (setq-local voice-lock-mode t)
        (let ((yank-excluded-properties nil))
          (emacsvox-test--command-output 'yank))
        (should-not (invisible-p 1))
        (should-not (get-text-property 1 'personality))
        (should (eq (get-text-property 7 'personality) 'voice-animate))
        (should (eq (get-text-property 11 'personality) 'inaudible))
        (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
          (should (string-search "Green" (car out)))
          (should (string-search "Red" (car out)))
          (should-not (string-search "Pears" (car out)))
          (should (string-search "Apples" (car out)))
          (dolist (record (cdr out))
            (should-not (string-search "Apples" (format "%s" record)))))))))

(ert-deftest emacsvox-overlay-transfer-keeps-the-underlying-properties ()
  "A fresh destination can receive text without going through the kill ring."
  (dolist (command '(copy-to-buffer append-to-buffer prepend-to-buffer insert-buffer))
    (ert-info ((symbol-name command))
      (with-temp-buffer
        (let ((source (current-buffer)))
          (insert "Red " (propertize "Pears" 'personality 'voice-animate)
                  " " (propertize "Blue" 'invisible 'independent))
          (overlay-put (make-overlay 1 (point-max)) 'invisible 'fold)
          (cl-letf (((symbol-function 'tts-get-voice-for-face)
                     (lambda (face) (and (eq face 'highlight) 'inaudible))))
            (overlay-put (make-overlay 1 10) 'face 'highlight))
          (with-temp-buffer
            (let ((destination (current-buffer)))
              (if (eq command 'insert-buffer)
                  (funcall command source)
                (with-current-buffer source
                  (funcall command destination (point-min) (point-max)))))
            (should (equal (buffer-string) "Red Pears Blue"))
            (should-not (invisible-p 1))
            (should (eq (get-text-property 11 'invisible) 'independent))
            (should-not (get-text-property 1 'personality))
            (should (eq (get-text-property 5 'personality) 'voice-animate))
            (goto-char 1)
            (let ((wire (car (emacsvox-test--command-output 'emacsvox-speak-line))))
              (should (string-search "Pears" wire))
              (should-not (string-search "Blue" wire))))
          (should (invisible-p 1))
          (should (eq (get-text-property 5 'personality) 'inaudible)))))))

(ert-deftest emacsvox-overlay-undo-cleared-fold ()
  "Undoing a deletion after clearing a fold should recover visible text."
  (with-temp-buffer
    (insert "Green Pears")
    (buffer-enable-undo)
    (let ((overlay (make-overlay 7 12)))
      (overlay-put overlay 'invisible t)
      (delete-region 7 12)
      (delete-overlay overlay)
      (undo-boundary)
      (undo 1)
      (should (equal (buffer-string) "Green Pears"))
      (should-not (invisible-p 7))
      (should (string-search "Pears" (car (emacsvox-test--command-output
                                           'emacsvox-speak-line)))))))

(provide 'emacsvox-overlay-tests)
;;; emacsvox-overlay-tests.el ends here
