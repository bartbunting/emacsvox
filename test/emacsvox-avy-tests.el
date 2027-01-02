;;; emacsvox-avy-tests.el --- Avy advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'avy)
(load (expand-file-name "../lisp/integrations/emacsvox-avy.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-avy-advice-is-current-and-direct ()
  "Current Avy targets use native advice directly."
  (dolist (target emacsvox-avy--advice-targets)
    (should (commandp target))
    (should (advice-member-p 'emacsvox target)))
  (should-not (fboundp 'avy-kill-ring-save)))

(defmacro emacsvox-test--with-avy (&rest body)
  "Run BODY with visible, predictable targets and private Avy history."
  (declare (indent 0))
  `(save-window-excursion
     (delete-other-windows)
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (insert "Apple\nPears Peach\nVine\n")
       (overlay-put (make-overlay 7 12) 'secret t)
       (overlay-put (make-overlay 13 18) 'invisible t)
       (goto-char 1)
       (redisplay t)
       (let ((avy-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l)) (avy-keys-alist nil)
             (avy-style 'at-full) (avy-styles-alist nil)
             (avy-all-windows nil) (avy-action nil) (avy-action-oneshot nil)
             (avy-ring (make-ring 10)) (avy-last-candidates nil)
             (emacsvox-speak-messages nil) (last-command nil)
             (kill-ring nil) (kill-ring-yank-pointer nil)
             (interprogram-cut-function nil) (interprogram-paste-function nil)
             (resume (symbol-function 'avy-resume)))
         (unwind-protect (progn ,@body)
           (fset 'avy-resume resume))))))

(defun emacsvox-test--avy-output (cmd keys &optional prefix)
  "Run CMD with KEYS and PREFIX.  Cancel any remaining prompts."
  (let ((unread-command-events (append keys '(7 7 7 7))))
    (emacsvox-test--command-output cmd prefix)))

(ert-deftest emacsvox-avy-jump-feedback-is-target-aware ()
  "Leave cancellations and failed searches alone and speak each real jump once."
  (emacsvox-test--with-avy
    (let ((ems--interactive-fn-name 'avy-goto-char))
      (avy-goto-line 3)
      (should (eq ems--interactive-fn-name 'avy-goto-char)))
    (dolist (case '((avy-goto-line (7)) (avy-goto-line (?d)) (avy-goto-char (?z))))
      (let ((wire (car (apply #'emacsvox-test--avy-output case))))
        (should-not (string-search "/large-movement." wire))
        (should-not (string-search "Vine" wire))))
    (dolist (case '((avy-goto-line (?s) "Pears") (avy-resume (?d) "Vine")
                    (avy-prev nil "Pears") (avy-next nil "Vine")))
      (let* ((out (emacsvox-test--avy-output (car case) (cadr case)))
             (wire (car out)) (cue (string-search "/large-movement." wire)))
        (should (looking-at (nth 2 case)))
        (should (< cue (string-search (nth 2 case) wire)))
        (should-not (string-search "/large-movement." wire (1+ cue)))
        (should-not (string-match "^s$" wire cue))
        (when (looking-at "Pears")
          (emacsvox-test--check-live-only out "Pears")
          (should-not (string-search "Peach" (prin1-to-string out))))))))

(ert-deftest emacsvox-avy-jump-across-windows-at-the-same-position ()
  "A change of window is a real jump even when point is unchanged."
  (emacsvox-test--with-avy
    (let ((left (selected-window)) (right (split-window-right))
          (avy-all-windows t))
      (with-temp-buffer
        (insert "Zinnia\n")
        (goto-char 1)
        (set-window-buffer right (current-buffer))
        (select-window left)
        (redisplay t)
        (let ((wire (car (emacsvox-test--avy-output 'avy-goto-char '(?Z)))))
          (should (eq (selected-window) right))
          (should (= (point) 1))
          (should (< (string-search "/large-movement." wire) (string-search "Zinnia" wire))))
        (let ((wire (car (emacsvox-test--avy-output 'avy-pop-mark nil))))
          (should (eq (selected-window) left))
          (should (< (string-search "/large-movement." wire) (string-search "Apple" wire))))))))

(ert-deftest emacsvox-avy-copy-preserves-explicit-speech-marks ()
  "Read visible copies with the original privacy and voice settings."
  (dolist (style '(above below))
    (dolist (cmd '(avy-copy-line avy-copy-region))
      (emacsvox-test--with-avy
        (save-excursion
          (goto-char 18)
          (insert " " (propertize "Mute" 'personality 'inaudible)))
        (setq-local voice-lock-mode t)
        (redisplay t)
        (let* ((avy-line-insert-style style)
               (out (emacsvox-test--avy-output cmd '(?s ?d) (and (eq cmd 'avy-copy-line) 2)))
               (wire (car out)))
          (should (< (string-search "/task-done." wire)
                     (string-search (format "%s done" cmd) wire)))
          (should-not (string-search "/large-movement." wire))
          (goto-char 1)
          (when (eq style 'below) (forward-line))
          (should (looking-at "Pears Peach Mute\nVine"))
          (let ((read (emacsvox-test--command-output 'emacsvox-speak-line)))
            (emacsvox-test--check-live-only read "Pears")
            (should (string-search "Peach" (car read)))
            (should-not (string-search "Mute" (car read)))))))))

(ert-deftest emacsvox-avy-copy-across-windows-and-resume ()
  "Preserve marks and announce the edit on a repeat from another window."
  (emacsvox-test--with-avy
    (let ((left (selected-window)) (right (split-window-right))
          (avy-all-windows t) (avy-line-insert-style 'above))
      (with-temp-buffer
        (insert "Aster\n")
        (goto-char 1)
        (set-window-buffer left (current-buffer))
        (select-window left)
        (dolist (case '((avy-copy-line ?d) (avy-resume ?f)))
          (redisplay t)
          (let ((wire (car (emacsvox-test--avy-output (car case) (cdr case)))))
            (should (eq (selected-window) left))
            (should (window-live-p right))
            (should (string-search "avy-copy-line done" wire))
            (should-not (string-search "/large-movement." wire))
            (should (looking-at "Pears Peach"))
            (emacsvox-test--check-live-only
             (emacsvox-test--command-output 'emacsvox-speak-line) "Pears")))))))

(ert-deftest emacsvox-avy-read-only-copy-is-not-a-deletion ()
  "Do not confirm a kill when a read-only buffer permitted only a copy."
  (emacsvox-test--with-avy
    (let* ((buffer-read-only t) (kill-read-only-ok t)
           (wire (car (emacsvox-test--avy-output 'avy-kill-whole-line '(?s)))))
      (should (equal (car kill-ring) "Pears Peach\n"))
      (should (equal (buffer-string) "Apple\nPears Peach\nVine\n"))
      (should-not (string-search "/task-done." wire))
      (should-not (string-search "avy-kill-whole-line done" wire)))))

(ert-deftest emacsvox-avy-dispatch-reports-only-the-accepted-text ()
  "Keep the original mute and fold, even when a copy filter drops properties."
  (skip-unless (display-graphic-p))
  (dolist (key '(?n ?x ?X))
    (emacsvox-test--with-avy
      (save-excursion
        (goto-char 18)
        (insert " Mute")
        (overlay-put (make-overlay (- (point) 4) (point)) 'personality 'inaudible))
      (setq-local voice-lock-mode t)
      (redisplay t)
      (let* ((emacsvox-speak-messages t) (emacsvox-last-message nil)
             (inhibit-message nil) (save-interprogram-paste-before-kill nil)
             (interprogram-paste-function (lambda () "Outside"))
             (kill-transform-function #'substring-no-properties)
             writes (interprogram-cut-function (lambda (text) (push text writes)))
             (out (emacsvox-test--avy-output 'avy-goto-line (list key ?s)))
             (wire (car out)))
        (should (equal writes '("Pears Peach Mute")))
        (should-not (string-search "Pears" (emacsvox-aural--feedback-copy (car writes))))
        (should (string-search (if (eq key ?n) "Copied:" "Killed:") wire))
        (emacsvox-test--check-live-only out "Pears")
        (dolist (word '("Peach" "Mute" "/large-movement."))
          (should-not (string-search word wire)))
        (should-not (string-search "Outside" (prin1-to-string out)))))))

(ert-deftest emacsvox-avy-declined-dispatch-does-not-read-an-earlier-kill ()
  "A rejected copy or cut must not echo the request or a previous kill."
  (dolist (key '(?n ?x ?X))
    (emacsvox-test--with-avy
      (let* ((emacsvox-speak-messages t) (inhibit-message nil)
             (kill-ring (list "OldEntry")) (kill-transform-function (lambda (_) nil))
             (start (with-current-buffer (messages-buffer) (point-max)))
             (out (emacsvox-test--avy-output 'avy-goto-line (list key ?s))))
        (should (equal kill-ring '("OldEntry")))
        (dolist (word '("OldEntry" "Copied:" "Killed:" "Pears" "/large-movement."))
          (should-not (string-search word (prin1-to-string out)))
          (with-current-buffer (messages-buffer)
            (should-not (string-search word (buffer-substring-no-properties
                                             (min start (point-max)) (point-max))))))))))

(provide 'emacsvox-avy-tests)
;;; emacsvox-avy-tests.el ends here
