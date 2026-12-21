;;; emacsvox-transpose-tests.el --- Transpose advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated transpose advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)

(ert-deftest emacsvox-transpose-advice-is-directly-registered ()
  "The four transpose commands share interactive feedback."
  (dolist (target '(transpose-chars transpose-lines transpose-words transpose-sexps))
    (should (advice-member-p #'emacsvox--advice-transpose-around target))))

(ert-deftest emacsvox-transpose-reports-the-moved-unit ()
  "Check point, text and speech together, including negative and zero counts."
  (dolist (case '((transpose-chars "abc" 2 1 nil "bac" 3 "a")
                  (transpose-chars "abc" 4 1 nil "acb" 4 "b")
                  (transpose-chars "abcd" 2 2 nil "bcad" 4 "a")
                  (transpose-chars "abcd" 3 -1 nil "bacd" 2 "b")
                  (transpose-chars "abcd" 2 0 4 "adcb" 4 "b")
                  (transpose-words "one two three" 4 1 nil "two one three" 8 "one")
                  (transpose-words "one two three" 4 2 nil "two three one" 14 "one")
                  (transpose-words "one two three" 8 -1 nil "two one three" 4 "two")
                  (transpose-words "one two three" 2 0 7 "two one three" 8 "one")
                  (transpose-words "one two three" 7 0 2 "two one three" 1 "two")
                  (transpose-lines "one\ntwo\nthree\n" 5 1 nil "two\none\nthree\n" 9 "one")
                  (transpose-lines "one\ntwo" 5 1 nil "two\none\n" 9 "one")
                  (transpose-lines "one\ntwo\nthree\n" 9 -1 nil "two\none\nthree\n" 5 "two")
                  (transpose-sexps "(one) (two)" 1 1 nil "(one) (two)" 6 "No change")
                  (transpose-sexps "(one) (two) (three)" 6 1 nil "(two) (one) (three)" 12 "(one)")
                  (transpose-sexps "(one) (two) (three)" 12 -1 nil "(two) (one) (three)" 6 "(two)")))
    (pcase-let ((`(,cmd ,input ,pos ,prefix ,mark ,output ,final ,expected) case))
      (ert-info ((format "%S" case))
        (with-temp-buffer
          (when (eq cmd 'transpose-sexps) (emacs-lisp-mode))
          (insert input)
          (goto-char pos)
          (when mark (set-mark mark))
          (let ((current-prefix-arg prefix) (this-command cmd)
                (emacsvox-use-icons nil) spoken)
            (cl-letf (((symbol-function 'tts--speak) (lambda (text) (push text spoken)))
                      ((symbol-function 'tts-letter) (lambda (text) (push text spoken))))
              (call-interactively cmd)
              (should (equal (buffer-string) output))
              (should (= (point) final))
              (should (equal spoken (list expected))))))))))

(ert-deftest emacsvox-transpose-protects-a-unit-that-leaves-an-overlay ()
  "Read words released from a fold and keep explicit protection on a move."
  (dolist (kind '(fold retained transient muted secret))
    (ert-info ((format "%s" kind))
      (with-temp-buffer
        (setq-local voice-lock-mode t)
        (insert "Orchid blue")
        (goto-char 7)
        (cl-letf (((symbol-function 'tts-get-voice-for-face)
                   (lambda (face) (and (eq face 'highlight) 'inaudible))))
          (pcase kind
            ('fold (overlay-put (make-overlay 1 4) 'invisible t))
            ('retained (put-text-property 1 7 'invisible t))
            ('transient (overlay-put (make-overlay 1 7) 'face 'highlight))
            ('muted (put-text-property 1 7 'personality 'inaudible))
            ('secret (overlay-put (make-overlay 1 4) 'secret t)))
          (let* ((result (emacsvox-test--command-output 'transpose-words))
                 (review (emacsvox-test--command-output 'emacsvox-speak-line)))
            (should (equal (buffer-string) "blue Orchid"))
            (should (eq (and (invisible-p 6) t) (eq kind 'retained)))
            (dolist (output (list result review))
              (should (eq (and (string-search "Orchid " (car output)) t)
                          (and (memq kind '(fold transient secret)) t)))
              (when (eq kind 'secret)
                (emacsvox-test--check-live-only output "Orc")))
            (when (eq kind 'retained)
              (should (string-search "Moved hidden text" (car result)))
              (dolist (copy (append (cddr result) (cddr review)))
                (should-not (string-search "Orchid" copy))))))))))

(ert-deftest emacsvox-transpose-is-quiet-on-errors-and-internal-calls ()
  "An unsuccessful or programmatic exchange must not claim a user edit."
  (with-temp-buffer
    (insert "one two")
    (goto-char 1)
    (let ((before before-change-functions) events)
      (cl-letf (((symbol-function 'emacsvox-icon) (lambda (i) (push i events)))
                ((symbol-function 'tts--speak) (lambda (text) (push text events))))
        (should-error (call-interactively #'transpose-chars))
        (should (equal before before-change-functions))
        (goto-char 4)
        (transpose-words 1)
        (should (equal (buffer-string) "two one"))
        (should-not events)))))

(ert-deftest emacsvox-transpose-presents-one-changed-event ()
  "A rule for an edit should produce one announcement and one history entry."
  (let* ((tts-speaker-process (make-pipe-process :name "test-transpose" :noquery t))
         (tts-program "log-null") (tts-quiet nil) (tts-punctuation-mode 'none)
         (emacsvox-aural-presentation-history-limit 5))
    (unwind-protect
        (dolist (case '((transpose-words 4 "one two three" "one")
                        (transpose-lines 5 "one\ntwo\nthree" "one")
                        (transpose-sexps 6 "(one) (two) (three)" "one")
                        (transpose-chars 2 "abc" "l {a}")))
          (with-temp-buffer
            (insert (nth 2 case))
            (goto-char (nth 1 case))
            (let ((emacsvox-use-icons nil)
                  (emacsvox-aural-presentation-history nil)
                  (emacsvox-aural-buffer-rules
                   '((:id changed
                      :match (:module core :occasion edit :event object-changed)
                      :render (:before ((:id label :kind speech :text "Changed"))))))
                  packets)
              (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                        ((symbol-function 'process-send-string)
                         (lambda (_process packet) (push packet packets))))
                (call-interactively (car case))
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
              (let ((wire (apply #'concat (nreverse packets))))
                (should (= (length (split-string wire "Changed")) 2))
                (should (string-match-p (regexp-quote (nth 3 case)) wire))
                (should (= (length emacsvox-aural-presentation-history) 1))))))
      (delete-process tts-speaker-process))))

(provide 'emacsvox-transpose-tests)
;;; emacsvox-transpose-tests.el ends here
