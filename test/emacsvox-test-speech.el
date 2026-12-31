;;; emacsvox-test-speech.el --- Inspect command speech -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defun emacsvox-test--command-output (command &optional prefix repeat)
  "Return protocol output, delivered plans, history and diagnostics for COMMAND.
Run it REPEAT times with PREFIX before flushing queued output."
  (let* ((speaker (make-pipe-process :name "command-test" :noquery t))
         (tts-speaker-process speaker) (tts-notify-process nil)
         (tts-program "log-null") (tts-quiet nil) (tts-stopped-hook nil)
         (tts-stop-immediately t) (tts-handle-unicode nil)
         (tts-get-voice-command (lambda (_voice) ""))
         (emacsvox-play-program nil) (emacsvox-use-icons t)
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (emacsvox-aural-presentation-history nil)
         (emacsvox-aural-diagnostic-log-file (make-temp-file "command-output"))
         (current-prefix-arg prefix) (this-command command) (real-this-command command)
         writes plans
         (emacsvox-aural-plan-presented-hook (list (lambda (plan) (push plan plans)))))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (process text) (when (eq process speaker) (push text writes)))))
          (dotimes (_ (or repeat 1)) (call-interactively command))
          (emacsvox-aural-flush-pending-deliveries speaker)
          (list (apply #'concat (nreverse writes)) (nreverse plans)
                (prin1-to-string emacsvox-aural-presentation-history)
                (with-temp-buffer
                  (insert-file-contents emacsvox-aural-diagnostic-log-file)
                  (buffer-string))))
      (delete-process speaker)
      (delete-file emacsvox-aural-diagnostic-log-file))))

(defun emacsvox-test--check-live-only (out word)
  "Check that WORD reached the speech process and stayed out of records.
OUT is the result of `emacsvox-test--command-output'.  Include the
properties on saved strings and check the published plans as well."
  (should (string-search word (car out)))
  (let ((print-level nil) (print-length nil) (print-circle t))
    (dolist (record (cdr out))
      (should-not (string-search word (prin1-to-string record))))))

(defun emacsvox-test--check-window-quit (mode)
  "Try quitting a protected window in MODE, then allow it to close.
Return the context and events of the close cue."
  (save-window-excursion
    (delete-other-windows)
    (let ((home (selected-window)) (target (split-window-right)) events)
      (with-temp-buffer
        (set-window-buffer target (current-buffer))
        (set-window-dedicated-p target t)
        ;; Emacs 30 can reuse a window with an earlier return destination.
        (set-window-parameter target 'quit-restore nil)
        (select-window target)
        (let ((major-mode mode) (quit-window-kill-buffer nil))
          (cl-letf (((symbol-function 'emacsvox-icon)
                     (lambda (icon)
                       (when (eq icon 'close-object)
                         (push (list (plist-get emacsvox-aural-submission-context :module)
                                     emacsvox-aural-submission-facts) events))))
                    ((symbol-function 'emacsvox-speak-mode-line) #'ignore))
            (set-window-parameter target 'delete-window 'ignore)
            (call-interactively #'quit-window)
            (should (eq target (selected-window)))
            (should (eq (current-buffer) (window-buffer target)))
            (should-not events)
            (set-window-parameter target 'delete-window nil)
            (call-interactively #'quit-window)
            (should-not (window-live-p target))
            (should (eq home (selected-window)))
            (should (= 1 (length events)))
            (car events)))))))

(defun emacsvox-test--isolated-copy-output (command &optional prefix)
  "Capture COMMAND with PREFIX using Emacs's ordinary copy behaviour.
SES sorts the ends of a backward region even outside spreadsheets.
Multiple Cursors reads the clipboard before each `current-kill' call
even with one cursor.  Bypass just those two hooks for this command
so loading their tests first cannot change the order or read count."
  (cl-letf (((symbol-function 'ses--advice-copy-region-as-kill) #'funcall)
            ((symbol-function 'mc--interprogram-paste-for-all-cursors) #'ignore))
    (emacsvox-test--command-output command prefix)))

(defun emacsvox-test--check-copy (module command expected &optional prefix)
  "Run COMMAND with PREFIX and check MODULE confirms only EXPECTED.
With EXPECTED nil, decline the copy and verify the refusal.
Keep a synthetic external clipboard available to detect extra reads.
Return the output for tests of the spoken text and any masks."
  (let* ((kill-ring (list "PreviousRingData")) (kill-ring-yank-pointer kill-ring)
         (last-command 'ignore) (save-interprogram-paste-before-kill nil)
         (kill-transform-function (if expected kill-transform-function #'ignore))
         (reads 0) writes
         (interprogram-paste-function (lambda () (cl-incf reads) "OutsideClipboard"))
         (interprogram-cut-function (lambda (text) (push text writes)))
         (out (emacsvox-test--command-output command prefix))
         (wire (car out)) (plans (cadr out)))
    (should (zerop reads))
    (should (equal writes (and expected (list expected))))
    (should (equal kill-ring (append writes '("PreviousRingData"))))
    (should (eq kill-ring-yank-pointer kill-ring))
    (should (= 1 (length plans)))
    (let ((facts (emacsvox-aural-concrete-plan-facts (car plans)))
          (context (emacsvox-aural-concrete-plan-context (car plans))))
      (should (eq module (plist-get context :module)))
      (should (eq (plist-get context :occasion) 'state-change))
      (if expected
          (progn
            (should (eq (plist-get facts :kill-ring-result) 'copy))
            (should (memq 'operation-completed (plist-get facts :events)))
            (should (string-search "mark-object" wire)))
        (should (eq (plist-get facts :kill-ring-result) 'copy-declined))
        (should (memq 'operation-failed (plist-get facts :events)))
        (should (string-search "q {Nothing copied " wire))
        (should-not (string-match-p "^[apt] " wire))))
    (should-not (string-match-p "delete-object\\|yank-object\\|kill 1" wire))
    (dolist (text (cons wire (cddr out)))
      (should-not (string-match-p "PreviousRingData\\|OutsideClipboard" text)))
    out))

(defun emacsvox-test--check-deletion (module command prefix result label)
  "Run COMMAND with PREFIX, checking RESULT and the one deletion by MODULE.
LABEL is the expected speech.  Use nil for no edit and 'muted for a tone alone."
  (pcase-let ((`(,wire ,plans ,history ,diagnostics)
               (emacsvox-test--command-output command prefix)))
    (should (equal (buffer-string) result))
    (if (not label)
        (progn
          (should-not plans)
          (should-not (string-match-p "^[qlt] " wire)))
      (should (= 1 (length plans)))
      (let* ((plan (car plans))
             (context (emacsvox-aural-concrete-plan-context plan))
             (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (eq module (plist-get context :module)))
        (should (eq 'edit (plist-get context :occasion)))
        (should (eq 'deletion (plist-get facts :edit-operation)))
        (should (string-match-p "^t [0-9]+" wire))
        (should-not (string-match-p "^[ap] " wire))
        (if (eq label 'muted)
            (should-not (string-match-p "^[ql] " wire))
          (should (string-search (concat "q {" label " ") wire)))
        (when (member label '("dot" "Deleted hidden text" muted))
          (should-not (string-match-p "^[ql] {.*Q" wire)))
        (when (member label '("dot" "Q" "bQ" "Deleted hidden text" muted))
          (dolist (copy (list history diagnostics))
            (should-not (string-match-p "\"b?Q\"" copy))
            (when (member label '("Q" "bQ"))
              (should (string-search "hidden password" copy)))))
        facts))))

(defun emacsvox-test--backspace-cases (mode module &optional command)
  "Check how MODULE reports signed counts, selections and protected text.
In MODE, run COMMAND or the default DEL binding."
  (dolist (case '(("abcXYZ" 4 -1 "abcYZ" "X") ("abcXYZ" 4 2 "aXYZ" "bc")
                  ("abcXYZ" 4 -2 "abcZ" "XY") ("abcXYZ" 4 0 "abcXYZ" nil)
                  ("abcXYZ" 4 nil "abc" "Deleted selection" region)
                  ("abcXYZ" 4 nil "abXYZ" "c" region-off)
                  ("ab?XYZ" 4 nil "abXYZ" "question mark")
                  ("abQxyz" 4 nil "abxyz" "Q" overlay)
                  ("abQxyz" 3 -1 "abxyz" "Q" property)
                  ("abQxyz" 4 2 "axyz" "bQ" property)
                  ("abQxyz" 4 nil "abxyz" "Deleted hidden text" fold)
                  ("abQxyz" 4 nil "abxyz" muted mute)))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (funcall mode)
        (insert (nth 0 case))
        (goto-char (nth 1 case))
        (setq-local voice-lock-mode t tts-punctuation-mode 'none)
        (let* ((kind (nth 5 case)) (transient-mark-mode t)
               (delete-active-region (not (eq kind 'region-off))))
          (pcase kind
            ((or 'region 'region-off) (push-mark (point-max) t t))
            ('property (put-text-property 3 4 'secret ?*))
            ('overlay (overlay-put (make-overlay 3 4) 'secret ?*))
            ('fold (overlay-put (make-overlay 3 4) 'invisible t))
            ('mute (put-text-property 3 4 'personality 'inaudible)))
          (let ((facts (emacsvox-test--check-deletion
                        module (or command (key-binding (kbd "DEL")))
                        (nth 2 case)
                        (nth 3 case) (nth 4 case))))
            (when facts
              (should (eq (if (eq kind 'region) 'delete-selection 'delete-character)
                          (plist-get facts :code-edit-kind))))))))))

(provide 'emacsvox-test-speech)
;;; emacsvox-test-speech.el ends here
