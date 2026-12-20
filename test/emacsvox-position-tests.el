;;; emacsvox-position-tests.el --- Point and display advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for point and display advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)

(defconst emacsvox-test--position-before-targets
  '(recenter-top-bottom recenter)
  "Display commands using generated native before advice.")

(defconst emacsvox-test--position-after-targets
  '(beginning-of-line move-beginning-of-line
    end-of-line move-end-of-line
    line-number-mode column-number-mode)
  "Point-editing commands using generated native after advice.")

(ert-deftest emacsvox-percentage-helper-is-verbosely-named ()
  "The verbosely named percentage helper remains available."
  (should (fboundp 'emacsvox-get-current-percentage-verbosely)))

(ert-deftest emacsvox-position-advice-is-directly-registered ()
  "Migrated point and display advice uses native advice directly."
  (dolist (target '(yank yank-pop yank-from-kill-ring yank-in-context))
    (should (advice-member-p #'emacsvox--advice-yank-around target)))
  (dolist (target emacsvox-test--position-before-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-before" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--position-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-recenter-feedback-is-target-aware ()
  "Only the matching interactive recenter command speaks before movement."
  (let ((ems--interactive-fn-name 'recenter)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (emacsvox--advice-recenter-top-bottom-before)
      (emacsvox--advice-recenter-before))
    (should (equal events '(speak-line)))))

(ert-deftest emacsvox-line-endpoint-feedback-preserves-order ()
  "Line endpoint movement retains its speech-before-icon ordering."
  (let ((ems--interactive-fn-name 'move-end-of-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events)))
              ((symbol-function 'emacsvox-speak-current-column)
               (lambda () (push 'speak-column events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-move-beginning-of-line-after 1)
      (emacsvox--advice-move-end-of-line-after 1))
    (should
     (equal
      (nreverse events)
      '(speak-column (icon right))))))

(ert-deftest emacsvox-yank-feedback-follows-the-result ()
  "Present one edit for the actual paste, including rotation and prefixes."
  (let* ((tts-speaker-process (make-pipe-process :name "yank-result" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-quiet nil) (tts-program "log-null")
         (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (select-active-regions nil) (select-enable-primary nil) (select-enable-clipboard nil)
         (tts-stop-immediately nil) (global-mark-ring nil)
         (send (symbol-function 'process-send-string))
         (queue (symbol-function 'tts--protocol-queue-text))
         (submit (symbol-function 'emacsvox-aural-submit)))
    (unwind-protect
        (dolist (case '((nil "one" "one") ((4) "one" "one") (2 "one" "two")
                        (rotate "one" "two") (nil "   " "Pasted 3 spaces")
                        (nil "\n" "Pasted a line break")
                        (nil "" "Nothing pasted") (empty "one" "Nothing pasted")))
          (with-temp-buffer
            (insert "before after")
            (goto-char 8)
            (let* ((action (car case)) (expected (nth 2 case))
                   (kill-ring (list (cadr case) "two")) (kill-ring-yank-pointer kill-ring)
                   (last-command nil) (this-command 'yank)
                   (current-prefix-arg (unless (symbolp action) action))
                   (changed (not (equal expected "Nothing pasted")))
                   (emacsvox-aural-presentation-history nil)
                   packets reports cues writes)
              (when (eq action 'empty)
                (setq-local yank-transform-functions (list (lambda (_) ""))))
              (ert-info ((format "%S" case))
                (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                          ((symbol-function 'process-send-string)
                           (lambda (process data)
                             (when (eq process tts-speaker-process) (push data writes))
                             (funcall send process data)))
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text &rest args)
                             (push text packets)
                             (apply queue text args)))
                          ((symbol-function 'emacsvox-aural-submit)
                           (lambda (text &rest args)
                             (setq cues (mapcar #'emacsvox-aural-compatibility-action-value
                                                (plist-get args :compatibility-actions)))
                             (car (push (apply submit text args) reports)))))
                  (call-interactively this-command)
                  (when (eq action 'rotate)
                    (setq last-command this-command this-command 'yank-pop
                          reports nil cues nil packets nil)
                    (call-interactively this-command))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (should (equal (buffer-string)
                               (concat "before " (cond ((not changed) "")
                                                       ((memq action '(rotate 2)) "two")
                                                       (t (cadr case))) "after")))
                (should (= (point) (if (consp action) 8 (- (point-max) 5))))
                (should (equal packets (list expected)))
                (when (eq action 'rotate)
                  (let ((wire (apply #'concat (reverse writes))))
                    (should (string-search "q {two" wire))
                    (should-not (string-search "q {one" wire))))
                (should (equal cues (and changed '(yank-object))))
                (should (length= reports 1))
                (let* ((report (car reports))
                       (context (emacsvox-aural-submission-context report))
                       (plan (car (emacsvox-aural-submission-plans report))))
                  (should (eq (plist-get context :module) 'core))
                  (should (eq (plist-get context :occasion) (if changed 'edit 'state-change)))
                  (should (equal (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)
                                 (and changed '(object-changed)))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-position-indicator-feedback-is-target-aware ()
  "Only the toggled position indicator cues and speaks the mode line."
  (let ((ems--interactive-fn-name 'column-number-mode)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'speak-mode-line events))))
      (emacsvox--advice-line-number-mode-after)
      (emacsvox--advice-column-number-mode-after))
    (should
     (equal
      (nreverse events)
      '((icon button) speak-mode-line)))))

(ert-deftest emacsvox-yank-rectangle-reads-only-inserted-pieces ()
  "Read a rectangle in row order, excluding existing words and padding."
  (require 'rect)
  (require 'emacsvox-test-speech)
  (let ((kill-ring nil) (kill-ring-yank-pointer nil) (last-command nil)
        (interprogram-cut-function nil) (interprogram-paste-function nil)
        (select-active-regions nil) (transient-mark-mode t)
        (emacsvox-speak-messages nil))
    (with-temp-buffer
      (insert "aLimeb\ncPeard\nePlumf")
      (goto-char 2)
      (push-mark 20 t t)
      (rectangle-mark-mode 1)
      (emacsvox-test--command-output (key-binding (kbd "M-w"))))
    (dolist (kind '(plain prefix partial folded large))
      (ert-info ((symbol-name kind))
        (with-temp-buffer
          (insert "WestEast\nWestEast\nW")
          (goto-char 5)
          (buffer-enable-undo)
          ;; Folding the original columns would also change where Emacs
          ;; inserts a rectangle.  Fold the new text as it arrives.
          (when (memq kind '(partial folded))
            (setq-local yank-excluded-properties nil
                        yank-transform-functions
                        (list (lambda (row)
                                (if (and (length= row 4)
                                         (or (eq kind 'folded) (equal row "Pear")))
                                    (propertize row 'invisible t)
                                  row)))))
          (let* ((ems--large-text-size (if (eq kind 'large) 12 13))
                 (prefix (and (eq kind 'prefix) '(4)))
                 (out (emacsvox-test--command-output (key-binding (kbd "C-y")) prefix))
                 (wire (car out)))
            (should (equal (buffer-string) "WestLimeEast\nWestPearEast\nW   Plum"))
            (should (= (if prefix (mark) (point)) (point-max)))
            (should (= (if prefix (point) (mark)) 5))
            (should (= 1 (length (cadr out))))
            (should (string-search "/yank-object." wire))
            (dolist (text (cons wire (cddr out)))
              (should-not (string-match-p "West\\|East" text)))
            (pcase kind
              ('large (should (string-search "Pasted 12 characters" wire)))
              ('folded (should (string-search "Pasted hidden text" wire)))
              (_ (should (string-search "Lime" wire))
                 (should (string-search "Plum" wire))
                 (should (< (string-search "Lime" wire) (string-search "Plum" wire)))
                 (should (eq (not (string-search "Pear" wire)) (eq kind 'partial)))))))))))

(ert-deftest emacsvox-yank-rectangle-rotation-uses-the-current-pieces ()
  "A rectangle can move point without inserting text or replace an earlier paste."
  (require 'rect)
  (require 'emacsvox-test-speech)
  (dolist (width '(0 4))
    (let* ((kill-ring (list "Other")) (kill-ring-yank-pointer kill-ring)
           (yank-undo-function nil) (yank-window-start 1) (last-command nil)
           (interprogram-cut-function nil) (interprogram-paste-function nil)
           (select-active-regions nil) (transient-mark-mode t)
           (emacsvox-speak-messages nil))
      (with-temp-buffer
        (insert "aLimeb\ncPeard\nePlumf")
        (goto-char 2)
        (push-mark (+ 16 width) t t)
        (rectangle-mark-mode 1)
        (emacsvox-test--command-output 'kill-ring-save))
      (with-temp-buffer
        (buffer-enable-undo)
        (insert "WestEast\nWestEast\nWestEast")
        (goto-char 5)
        (undo-boundary)
        (let ((wire (car (emacsvox-test--command-output 'yank))))
          (if (zerop width)
              (progn
                (should (equal (buffer-string) "WestEast\nWestEast\nWestEast"))
                (should (string-search "Nothing pasted" wire))
                (should-not (string-search "/yank-object." wire)))
            (setq last-command 'yank)
            (undo-boundary)
            (should (string-search "Other" (car (emacsvox-test--command-output 'yank-pop))))
            (should (equal (buffer-string) "WestOtherEast\nWestEast\nWestEast"))
            (undo-boundary)
            (let ((again (car (emacsvox-test--command-output 'yank-pop))))
              (should (equal (buffer-string) "WestLimeEast\nWestPearEast\nWestPlumEast"))
              (should (string-search "Lime Pear Plum" again))
              (should-not (string-match-p "Other\\|West\\|East" again)))))))))

(ert-deftest emacsvox-yank-graphical-large-paste-respects-other-windows ()
  "A large paste leaves other windows open and never reads the following row."
  (skip-unless (display-graphic-p))
  (let* ((tts-speaker-process (make-pipe-process :name "large-paste" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-quiet nil) (tts-program "log-null")
         (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (select-active-regions nil) (select-enable-primary nil) (select-enable-clipboard nil)
         (ems--large-text-size 20) (global-mark-ring nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let ((other (split-window-below)))
            (dolist (kind '(ordinary protected formerly-folded))
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (insert "opening\nunrelated trailing row\n")
                (goto-char 9)
                (let* ((item (make-string ems--large-text-size ?x))
                       (kill-ring (list item)) (kill-ring-yank-pointer kill-ring)
                       (this-command 'yank) (last-command nil) (current-prefix-arg nil)
                       (emacsvox-aural-presentation-history nil)
                       packets)
                  (when (eq kind 'protected)
                    (put-text-property 5 10 'secret t item))
                  (when (eq kind 'formerly-folded)
                    (put-text-property 5 10 emacsvox-aural-source-invisible-property t item))
                  (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                            ((symbol-function 'tts--protocol-queue-text)
                             (lambda (text &rest _) (push text packets))))
                    (call-interactively #'yank)
                    (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                  (should (window-live-p other))
                  (should (= (point) 29))
                  (should (equal (buffer-substring 9 (point)) item))
                  (should (equal packets
                                 (if (eq kind 'protected)
                                     '("Pasted text includes hidden content")
                                   '("Pasted 20 characters"))))
                  (should-not (string-search "unrelated" (format "%S" emacsvox-aural-presentation-history))))))))
      (delete-process tts-speaker-process))))

(provide 'emacsvox-position-tests)
;;; emacsvox-position-tests.el ends here
