;;; emacsvox-etable-tests.el --- Table advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated table advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-etable.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--etable-advice
  '((table--make-cell-map
     :after emacsvox--advice-table--make-cell-map-after)
    (*table--cell-delete-char
     :around emacsvox--advice-*table--cell-delete-char-around)
    (*table--cell-delete-backward-char
     :around emacsvox--advice-*table--cell-delete-backward-char-around)
    (*table--cell-self-insert-command
     :after emacsvox--advice-*table--cell-self-insert-command-after)
    (*table--cell-quoted-insert
     :after emacsvox--advice-*table--cell-quoted-insert-after)
    (*table--cell-newline
     :before emacsvox--advice-*table--cell-newline-before)
    (*table--cell-newline-and-indent
     :around emacsvox--advice-*table--cell-newline-and-indent-around)
    (*table--cell-open-line
     :after emacsvox--advice-*table--cell-open-line-after)
    (table-forward-cell :around emacsvox--advice-table-forward-cell-around)
    (table-backward-cell :around emacsvox--advice-table-backward-cell-around))
  "Native advice registrations in the table integration.")

(ert-deftest emacsvox-etable-advice-is-directly-registered ()
  "Table advice uses native advice directly."
  (dolist (entry emacsvox-test--etable-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(defun emacsvox-etable-test--delete (command offset count &optional overwrite)
  "At cell OFFSET, run COMMAND with COUNT and optional OVERWRITE.
Return the resulting row and captured feedback."
  (let ((real-last-command nil)
        (table-cache-buffer-name (generate-new-buffer-name " *etable-test*"))
        (table-cell-buffer nil) (table-cell-info-lu-coordinate nil)
        (table-update-timer nil)
        (emacsvox-speak-messages nil))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "+------------+--------+\n|Ap?le Cider |Bananas |\n+------------+--------+\n")
            (goto-char (point-min))
            (forward-line)
            (forward-char)
            (table-recognize)
            (table--finish-delayed-tasks)
            (goto-char (point-min))
            (forward-line)
            (forward-char)
            (setq-local voice-lock-mode t)
            (when overwrite (overwrite-mode 1))
            (put-text-property (+ (point) 2) (+ (point) 3) 'personality 'inaudible)
            (overlay-put (make-overlay (+ (point) 6) (+ (point) 11)) 'secret t)
            (forward-char offset)
            (let ((out (emacsvox-test--command-output command count)))
              (table--finish-delayed-tasks)
              (cons (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position)) out)))
        (when table-update-timer (cancel-timer table-update-timer))
        (when (get-buffer table-cache-buffer-name)
          (kill-buffer table-cache-buffer-name))))))

(ert-deftest emacsvox-etable-delete-count-is-the-actual-removal ()
  "Either key can remove text in either direction.  Ignore cell padding."
  (dolist (case '((*table--cell-delete-backward-char 11 5)
                  (*table--cell-delete-char 6 5)
                  (*table--cell-delete-backward-char 6 -5)
                  (*table--cell-delete-char 11 -5)))
    (let ((result (apply #'emacsvox-etable-test--delete case)))
      (should (equal (car result) "|Ap?le       |Bananas |"))
      (emacsvox-test--check-live-only (cdr result) "Cider")
      (should-not (string-search "Bananas" (cadr result))))))

(ert-deftest emacsvox-etable-repeat-keeps-each-characters-voice ()
  "Two identical letters can have different voices before redisplay."
  (let* ((command
          (lambda ()
            (interactive)
            (subst-char-in-region (point) (+ (point) 2) ?? ?p)
            (call-interactively #'*table--cell-delete-char)
            (let ((real-last-command '*table--cell-delete-char))
              (call-interactively #'*table--cell-delete-char))))
         (result (emacsvox-etable-test--delete command 1 1)))
    (should (equal (car result) "|Ale Cider   |Bananas |"))
    (should (= 1 (cl-count "l {p}" (split-string (cadr result) "\n") :test #'equal)))))

(ert-deftest emacsvox-etable-delete-char-is-quiet-programmatically ()
  "Programmatic forward deletion calls the original exactly once."
  (let ((calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
               (lambda (&rest _) (push 'edit events)))
              ((symbol-function 'emacsvox-speak-char)
               (lambda (&rest _) (push 'speak-char events))))
      (should
       (eq
        'original-result
        (emacsvox--advice-*table--cell-delete-char-around
         (lambda (&rest _)
           (cl-incf calls)
           'original-result)
         1)))
      (should (= calls 1))
      (should-not events))))

(ert-deftest emacsvox-etable-delete-honours-mutes-and-zero ()
  "A muted character gets only the normal edit cue.  Zero stays quiet."
  (dolist (case '((*table--cell-delete-backward-char 3)
                  (*table--cell-delete-char 2)))
    (let ((muted (apply #'emacsvox-etable-test--delete (append case '(1))))
          (zero (apply #'emacsvox-etable-test--delete (append case '(0)))))
      (should (equal (car muted) "|Aple Cider  |Bananas |"))
      (should (string-match-p "^t " (cadr muted)))
      (should-not (string-match-p "question mark" (cadr muted)))
      (should (equal (car zero) "|Ap?le Cider |Bananas |"))
      (should-not (string-match-p "^[tql] " (cadr zero))))))

(ert-deftest emacsvox-etable-overwrite-stops-at-cell-start ()
  "Count only the characters replaced by spaces before reaching the edge."
  (let ((result (emacsvox-etable-test--delete
                 '*table--cell-delete-backward-char 2 4 t)))
    (should (equal (car result) "|  ?le Cider |Bananas |"))
    (should (string-search "Ap" (cadr result)))))

(ert-deftest emacsvox-etable-newline-and-indent-calls-original-once-last ()
  "Indent feedback precedes one original call and preserves its result."
  (let ((ems--interactive-fn-name '*table--cell-newline-and-indent)
        (emacsvox-line-echo nil)
        events)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text)
                 (push (list 'speak (substring-no-properties text)
                             (get-text-property 0 'personality text)) events)))
              ((symbol-function 'tts--protocol-dispatch)
               (lambda () (push 'speak-now events))))
      (should
       (eq
        'original-result
        (emacsvox--advice-*table--cell-newline-and-indent-around
         (lambda ()
           (push 'original events)
           'original-result))))
      (should
       (equal
       (nreverse events)
       '((speak "indent 0" voice-annotate) original))))))

(ert-deftest emacsvox-etable-newline-presents-line-created-after-stop ()
  "Cell newline finishes work and stops before line-created feedback."
  (let ((ems--interactive-fn-name '*table--cell-newline)
        (emacsvox-line-echo nil)
        (tts-stop-immediately t)
        events)
    (cl-letf
        (((symbol-function 'table--finish-delayed-tasks)
          (lambda () (push 'finish events)))
         ((symbol-function 'tts-stop)
          (lambda () (push 'stop events)))
         ((symbol-function 'emacsvox-speak-edit-operation)
          (lambda (operation)
            (push (list 'edit operation) events))))
      (emacsvox--advice-*table--cell-newline-before))
    (should
     (equal
      (nreverse events)
      '(finish stop (edit line-created))))))

(ert-deftest emacsvox-etable-newline-line-echo-skips-edit-feedback ()
  "Cell newline with line echo speaks instead of presenting a tone."
  (let ((ems--interactive-fn-name '*table--cell-newline)
        (emacsvox-line-echo t)
        (tts-stop-immediately t)
        events)
    (cl-letf
        (((symbol-function 'table--finish-delayed-tasks)
          (lambda () (push 'finish events)))
         ((symbol-function 'tts-stop)
          (lambda () (push 'stop events)))
         ((symbol-function 'emacsvox-speak-line)
          (lambda () (push 'line events)))
         ((symbol-function 'emacsvox-speak-edit-operation)
          (lambda (&rest _) (push 'edit events))))
      (emacsvox--advice-*table--cell-newline-before))
    (should (equal (nreverse events) '(finish line)))))

(ert-deftest emacsvox-etable-open-line-uses-explicit-count ()
  "Open-line feedback uses its native COUNT argument."
  (let ((ems--interactive-fn-name '*table--cell-open-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) events))))
      (emacsvox--advice-*table--cell-open-line-after 3))
    (should
     (equal
      (nreverse events)
      '((icon open-object) "Opened 3 blank lines")))))

(defmacro emacsvox-etable-test--with-table (&rest body)
  "Run BODY at the first cell of a real editable table."
  (declare (indent 0) (debug t))
  `(let ((real-last-command nil) (last-command nil)
         (table-cache-buffer-name (generate-new-buffer-name " *etable-test*"))
         (table-cell-buffer nil) (table-cell-info-lu-coordinate nil)
         (table-update-timer nil) (emacsvox-speak-messages nil))
     (save-window-excursion
       (unwind-protect
           (with-temp-buffer
             (switch-to-buffer (current-buffer))
             (insert "+------------+--------+\n|Ap?le Cider |Pears   |\n"
                     "+------------+--------+\n|Blue        |        |\n"
                     "+------------+--------+\n")
             (goto-char 26)
             (table-recognize)
             (table--finish-delayed-tasks)
             (goto-char 26)
             (setq-local voice-lock-mode t)
             (put-text-property 28 29 'personality 'inaudible)
             (overlay-put (make-overlay 32 37) 'secret t)
             (overlay-put (make-overlay 39 44) 'secret t)
             ,@body)
         (when table-update-timer (cancel-timer table-update-timer))
         (when (get-buffer table-cache-buffer-name)
           (kill-buffer table-cache-buffer-name))))))

(ert-deftest emacsvox-etable-navigation-feedback-is-target-aware ()
  "Tab reads one destination.  No movement makes no selection sound."
  (emacsvox-etable-test--with-table
    (let* ((emacsvox-table-reader-empty-cell-phrase "empty field")
           (forward (key-binding (kbd "TAB")))
           (back (key-binding (kbd "<backtab>")))
           (out (emacsvox-test--command-output forward)))
      (should (eq forward 'table-forward-cell))
      (should (eq back 'table-backward-cell))
      (should (looking-at "Pears"))
      (emacsvox-test--check-live-only out "Pears")
      (should (= 1 (length (cadr out))))
      (should (< (string-search "s\n" (car out))
                 (string-search "/select-object." (car out))))
      (dolist (count '(0 4))
        (should (string-empty-p (car (emacsvox-test--command-output forward count)))))
      (let ((empty (emacsvox-test--command-output back -2)))
        (should (= 1 (length (cadr empty))))
        (should (string-search "empty field" (car empty))))
      (let ((first (emacsvox-test--command-output forward)))
        (emacsvox-test--check-live-only first "Cider")
        (should-not (string-search "question mark" (car first))))
      (let ((here (emacsvox-test--command-output (key-binding (kbd "C-e .")))))
        (emacsvox-test--check-live-only here "Cider")
        (should-not (string-search "/select-object." (car here)))))))

(ert-deftest emacsvox-etable-space-keeps-the-edit-position ()
  "Word echo must not move the next edit to the left of the cell border."
  (emacsvox-etable-test--with-table
    (let ((emacsvox-word-echo t) (emacsvox-character-echo nil))
      (forward-char 2)
      (execute-kbd-macro (kbd "SPC"))
      (should (= 29 (point)))
      (execute-kbd-macro (kbd "C-b x"))
      (table--finish-delayed-tasks)
      (should (equal (buffer-substring-no-properties 25 29) "|Apx")))))

(ert-deftest emacsvox-etable-space-echo-stays-in-the-cell ()
  "Read the completed word using its marks.  Never read the border above it."
  (skip-unless (display-graphic-p))
  (dolist (offset '(0 11))
    (emacsvox-etable-test--with-table
      (forward-char offset)
      (setq-local emacsvox-word-echo t emacsvox-character-echo nil)
      (let* ((last-command-event ?\s) (last-input-event ?\s)
             (out (emacsvox-test--command-output (key-binding " "))))
        (should (= (point) (+ 27 offset)))
        (if (zerop offset)
            (should-not (string-search "q {" (car out)))
          (emacsvox-test--check-live-only out "Cider"))))))

(ert-deftest emacsvox-etable-quoted-character-needs-an-insertion ()
  "Do not read a previous letter on zero or negative quoted insertion."
  (dolist (count '(-1 0 1 3))
    (emacsvox-etable-test--with-table
      (forward-char 3)
      (let* ((unread-command-events '(?z))
             (wire (car (emacsvox-test--command-output (key-binding (kbd "C-q")) count))))
        (should-not (string-search "question mark" wire))
        (if (> count 0)
            (should (= 1 (1- (length (split-string wire "l {z}")))))
          (should-not (string-search "l {" wire)))))))

(provide 'emacsvox-etable-tests)
;;; emacsvox-etable-tests.el ends here
