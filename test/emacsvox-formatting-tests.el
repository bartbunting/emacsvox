;;; emacsvox-formatting-tests.el --- Formatting advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated formatting advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)

(defconst emacsvox-test--formatting-direct-advice
  '((center-line :around emacsvox--advice-center-line-around)
    (center-region :around emacsvox--advice-center-region-around)
    (center-paragraph :around
     emacsvox--advice-center-paragraph-around)
    (fill-paragraph :around emacsvox--advice-fill-paragraph-around)
    (lisp-fill-paragraph :around
     emacsvox--advice-lisp-fill-paragraph-around)
    (fill-region :around emacsvox--advice-fill-region-around)
    (cycle-spacing :after emacsvox--advice-cycle-spacing-after)
    (just-one-space :after emacsvox--advice-just-one-space-after))
  "Formatting commands using individually named native advice.")

(ert-deftest emacsvox-formatting-advice-is-directly-registered ()
  "Migrated formatting advice uses native advice directly."
  (dolist (entry emacsvox-test--formatting-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-formatting-confirms-actual-edits-once ()
  "Centering and filling may rewrite the same text on the second invocation."
  (pcase-dolist (`(,command ,input ,icon ,message)
                 '((center-line "fruit" "center" "Centered current line")
                   (center-paragraph "pear\napple" "center" "Centered current paragraph")
                   (fill-paragraph "pear apple mango plum" "fill-object" "Filled current paragraph")
                   (lisp-fill-paragraph ";; pear apple mango plum" "fill-object" "Filled current paragraph")))
    (with-temp-buffer
      (if (eq command 'lisp-fill-paragraph) (emacs-lisp-mode) (text-mode))
      (insert input "\n")
      (goto-char 1)
      (let* ((fill-column 13) (emacsvox-speak-messages t) (inhibit-message nil)
             (emacsvox-last-message nil)
             (before (buffer-string))
             (out (emacsvox-test--command-output command))
             (wire (car out)) (cue (string-search (concat "/" icon ".") wire)))
        (should-not (equal before (buffer-string)))
        (should cue)
        (should (= 1 (length (cadr out))))
        (when (display-graphic-p)
          (should (string-search message wire))
          (should-not (string-match "^s$" wire cue)))
        (goto-char 1)
        (let ((after (buffer-string)))
          (should-not (cadr (emacsvox-test--command-output command)))
          (should (equal after (buffer-string))))))))

(ert-deftest emacsvox-formatting-selection-uses-the-original-count ()
  "M-q and the region commands count the original lines in the selection."
  (dolist (cmd '(fill-paragraph fill-region center-region))
    (with-temp-buffer
      (text-mode)
      (insert "Pears\nApple\nBanana\n\nOrange Mango Peach Watermelon\n")
      (let ((transient-mark-mode t) (fill-column 21))
        (goto-char 1) (set-mark (point-max))
        (let ((wire (car (emacsvox-test--command-output cmd))))
          (should (string-search "5 selected lines" wire))
          (should-not (string-search "current paragraph" wire)))
        (goto-char 1) (set-mark (point-max))
        (let ((wire (car (emacsvox-test--command-output cmd))))
          (should (string-search "No change" wire))
          (should-not (string-search "/fill-object." wire))
          (should-not (string-search "/center." wire)))))))

(ert-deftest emacsvox-formatting-keeps-the-caller-and-change-hooks ()
  "Programmatic calls stay silent.  Remove observers after a formatting error."
  (with-temp-buffer
    (let ((fill-column 15)
          (before before-change-functions) (after after-change-functions)
          (fill-paragraph-function (lambda (_) (insert "test") (error "Cannot fill"))))
      (should-error (call-interactively 'fill-paragraph))
      (should (equal before before-change-functions))
      (should (equal after after-change-functions))
      (let ((ems--interactive-fn-name 'other-command))
        (cl-letf (((symbol-function 'emacsvox-speak--echo-result)
                   (lambda (&rest _) (ert-fail "Unexpected speech"))))
          (center-line)
          (should (eq ems--interactive-fn-name 'other-command)))))))

(ert-deftest emacsvox-spacing-feedback-is-target-aware ()
  "Only the matching spacing command speaks the line and then whitespace."
  (let ((ems--interactive-fn-name 'just-one-space)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events)))
              ((symbol-function 'emacsvox-speak-spaces)
               (lambda () (push 'speak-spaces events))))
      (emacsvox--advice-cycle-spacing-after)
      (emacsvox--advice-just-one-space-after))
    (should
     (equal
      (nreverse events)
      '(speak-line speak-spaces)))))

(ert-deftest emacsvox-format-region-counts-lines-before-reformatting ()
  "Shortening the selection must not leave speech counting past its end."
  (dolist (test '((fill-region ";; abc\n;; de\n;; f\n" "Filled 3 selected lines")
                  (center-region "                     a\n                     b\n"
                                 "Centered 2 selected lines")
                  (center-region "a\nb\nc\nd\n" "Centered 4 selected lines")
                  (center-region "a\n" "Centered 1 selected line")))
    (pcase-let ((`(,command ,input ,result) test))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert input)
        (set-marker (mark-marker) nil)
        (let ((fill-column 20) (emacsvox-use-icons nil) spoken)
          (cl-letf (((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'tts--speak)
                     (lambda (text) (push text spoken))))
            (funcall-interactively command (point-min) (point-max))
            (should-not (equal (buffer-string) input))
            (should (equal spoken (list result)))
            (funcall command (point-min) (point-max))
            (should (equal spoken (list result)))))))))

(ert-deftest emacsvox-format-region-does-not-confirm-empty-or-failed-edits ()
  "Empty regions and failed changes do not get the formatting cue."
  (dolist (command '(center-region fill-region))
    (with-temp-buffer
      (let ((fill-column 20) (emacsvox-use-icons nil) spoken icons)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'tts--speak)
                   (lambda (text) (push text spoken)))
                  ((symbol-function 'emacsvox-aural-compatibility-icon)
                   (lambda (icon) (push icon icons))))
          (funcall-interactively command 1 1)
          (should (equal spoken '("No change")))
          (insert "   one\ntwo\n")
          (let ((buffer-read-only t))
            (should-error (funcall-interactively command 1 (point-max))
                          :type 'buffer-read-only))
          (should (equal spoken '("No change")))
          (should-not icons))))))

(ert-deftest emacsvox-spacing-feedback-stays-in-the-current-line-and-field ()
  "Follow positive, zero and negative prefixes, tabs and the prompt boundary."
  (dolist (case '((just-one-space 1 "a\n  b" 2 "a \n  b" "1 space")
                  (just-one-space -2 "a\n b" 2 "a  b" "2 spaces")
                  (cycle-spacing nil "a\n b" 2 "a \n b" "1 space")
                  (just-one-space 0 "a  b" 2 "ab" "0 spaces")
                  (emacsvox-speak-spaces nil "a\t b" 3 "a\t b" "1 space and 1 tab")
                  (emacsvox-speak-spaces nil "a\t\t" 4 "a\t\t" "2 tabs")
                  (emacsvox-speak-spaces nil "p:   x" 5 "p:   x" "1 space")))
    (pcase-let ((`(,command ,prefix ,input ,pos ,output ,expected) case))
      (ert-info ((format "%S" case))
        (with-temp-buffer
          (insert input)
          (when (string-prefix-p "p:" input)
            (add-text-properties 1 5 '(field t front-sticky t rear-nonsticky t)))
          (goto-char pos)
          (let ((current-prefix-arg prefix) (this-command command)
                (last-command nil) (emacsvox-last-message nil) spoken)
            (cl-letf (((symbol-function 'tts-notify-process) (lambda () 'notification))
                      ((symbol-function 'tts--speak)
                       (lambda (text) (push text spoken))))
              (call-interactively command)
              (should (equal (buffer-string) output))
              (should (equal (car spoken) expected))
              (should (equal emacsvox-last-message expected)))))))))

(ert-deftest emacsvox-spacing-position-distinguishes-tabs-and-newlines ()
  "The review command names the character and its place on the current line."
  (with-temp-buffer
    (insert "a\n\t  b")
    (dolist (case '((2 "Newline") (3 "Tab 1 of 3") (5 "Space 3 of 3")
                    (6 "Not on white space")))
      (goto-char (car case))
      (should (equal (call-interactively #'emacsvox-speak-spaces-at-point)
                     (cadr case))))))

(ert-deftest emacsvox-spacing-position-graphical-answers-each-request ()
  "Read a visible or folded position once per keypress, even with messages off."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "A   B")
      (overlay-put (make-overlay 3 4) 'invisible t)
      (let ((command (key-binding (kbd "C-e C-M-SPC")))
            (inhibit-message nil)
            (emacsvox-last-message nil))
        (dolist (emacsvox-speak-messages '(t nil))
          (pcase-dolist (`(,pos ,expected) '((4 "Space 2 of 2") (3 "Hidden text")))
            (goto-char pos)
            (dotimes (_ 2)
              (let* ((out (emacsvox-test--command-output command))
                     (wire (car out))
                     (plan (caadr out)))
                (should (= pos (point)))
                (should (equal expected (current-message)))
                (should (equal expected emacsvox-last-message))
                (should (= 2 (length (split-string wire expected))))
                (should (eq emacsvox-speak-messages
                            (and (string-search "/key." wire) t)))
                (should (= 1 (length (cadr out))))
                (should (eq 'inspection
                            (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
                (when (= pos 3)
                  (should-not (string-search "Space 2" (prin1-to-string out))))))))))))

(ert-deftest emacsvox-spacing-count-stops-before-a-folded-org-body ()
  "Count and normalise spaces at a visible heading without opening its body."
  (require 'org)
  (with-temp-buffer
    (let ((org-mode-hook nil) (last-command nil)
          (emacsvox-last-message nil) (emacsvox-speak-messages nil))
      (org-mode)
      (insert "* Market   \nPineapple\n* Travel\n")
      (goto-char (point-min))
      (org-fold-hide-subtree)
      (end-of-line)
      (should (invisible-p (point)))
      (should-not (invisible-p (1- (point))))
      (let ((wire (car (emacsvox-test--command-output #'emacsvox-speak-spaces))))
        (should (string-search "q {3 spaces " wire))
        (should (equal emacsvox-last-message "3 spaces")))
      (should (equal (call-interactively #'emacsvox-speak-spaces-at-point) "Hidden text"))
      (backward-char 1)
      (let ((wire (car (emacsvox-test--command-output #'just-one-space))))
        (should (equal (buffer-substring-no-properties 1 (line-end-position)) "* Market "))
        (should (invisible-p (line-end-position)))
        (should (string-search "q {1 space " wire))
        (should-not (string-search "Pineapple" wire))))))

(ert-deftest emacsvox-spacing-position-ignores-a-fold-before-the-run ()
  "A folded label before a visible tab leaves its position readable."
  (with-temp-buffer
    (insert "Market\t  Value")
    (goto-char 7)
    (overlay-put (make-overlay 1 (point)) 'invisible t)
    (should (equal (call-interactively #'emacsvox-speak-spaces-at-point) "Tab 1 of 3"))
    (let ((wire (car (emacsvox-test--command-output #'emacsvox-speak-spaces))))
      (should (string-search "2 spaces and 1 tab" wire)))))

(ert-deftest emacsvox-spacing-review-counts-only-visible-characters ()
  "Count visible spaces and tabs, even on opposite sides of a fold."
  (dolist (kind '(overlay property))
    (with-temp-buffer
      (insert "A \t  \t B")
      (setq-local buffer-invisibility-spec '(fold))
      (dolist (start '(3 5))
        (if (eq kind 'overlay)
            (overlay-put (make-overlay start (1+ start)) 'invisible 'fold)
          (put-text-property start (1+ start) 'invisible 'fold)))
      (let ((emacsvox-speak-messages nil) (emacsvox-last-message nil))
        (pcase-dolist (`(,pos ,description)
                       '((2 "Space 1 of 4") (3 "Hidden text") (4 "Space 2 of 4")
                         (5 "Hidden text") (6 "Tab 3 of 4") (7 "Space 4 of 4")))
          (goto-char pos)
          (let ((out (emacsvox-test--command-output 'emacsvox-speak-spaces)))
            (should (string-search "3 spaces and 1 tab" (car out)))
            (should (equal emacsvox-last-message "3 spaces and 1 tab")))
          (should (equal (call-interactively #'emacsvox-speak-spaces-at-point)
                         description)))
        (should (invisible-p 3))
        (should (invisible-p 5))
        (setq-local buffer-invisibility-spec nil)
        (should (equal (call-interactively #'emacsvox-speak-spaces-at-point)
                       "Space 6 of 6"))
        (let ((out (emacsvox-test--command-output 'emacsvox-speak-spaces)))
          (should (string-search "4 spaces and 2 tabs" (car out))))
        ;; A visible tab still counts when the marked part is private in replay.
        (overlay-put (make-overlay 3 4) 'secret t)
        (let ((out (emacsvox-test--command-output 'emacsvox-speak-spaces)))
          (should (string-search "4 spaces and 2 tabs" (car out)))
          (should-not (string-search "4 spaces" (prin1-to-string (cdr out)))))
        (should (equal (call-interactively #'emacsvox-speak-spaces-at-point)
                       "Space 6 of 6"))))))

(ert-deftest emacsvox-spacing-review-conceals-protected-spacing ()
  "Space counts must not expose a password or folded range in replay."
  (dolist (property '(eww-form secret invisible))
    (with-temp-buffer
      (insert "   ")
      (goto-char 2)
      (if (eq property 'eww-form)
          (put-text-property 1 4 property '(:type "password"))
        (overlay-put (make-overlay 1 4) property t))
      (let ((emacsvox-last-message nil) spoken)
        (cl-letf (((symbol-function 'tts-notify-process) (lambda () 'notification))
                  ((symbol-function 'tts--speak) (lambda (text) (push text spoken))))
          (call-interactively #'emacsvox-speak-spaces)
          (should (equal spoken (if (eq property 'secret) '("3 spaces") '("Hidden text"))))
          (should (equal emacsvox-last-message
                         (if (eq property 'secret) "hidden text" "Hidden text")))
          (should (equal (call-interactively #'emacsvox-speak-spaces-at-point)
                         (if (eq property 'secret) "Space 2 of 3" "Hidden text"))))))))

(ert-deftest emacsvox-spacing-edit-has-no-second-password-announcement ()
  "The masked line already reports the edited field."
  (with-temp-buffer
    (insert (propertize "a  b" 'eww-form '(:type "password")))
    (goto-char 2)
    (let (spoken)
      (cl-letf (((symbol-function 'tts-notify-process) (lambda () 'notification))
                ((symbol-function 'tts--speak) (lambda (text) (push text spoken))))
        (call-interactively #'just-one-space)
        (should (equal (buffer-string) "a b"))
        (should (equal spoken '("hidden password")))))))

(provide 'emacsvox-formatting-tests)
;;; emacsvox-formatting-tests.el ends here
