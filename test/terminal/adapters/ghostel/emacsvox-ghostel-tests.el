;;; emacsvox-ghostel-tests.el --- Speech from painted terminal rows  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Exercise the adapter without either terminal package or a native module.
;; Replace entire rows as the renderer does, including any anchored markers.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emacsvox-ghostel)

(defvar emacsvox-ghostel-test--cursor)
(defvar emacsvox-ghostel-test--begin)
(defvar emacsvox-ghostel-test--alternate)
(defvar emacsvox-ghostel-test--mark)
(defvar emacsvox-ghostel-test--speech)
(defvar ghostel-program-status-functions)
(defvar ghostel-program-status)
(defvar ghostel-status-inhibit-notify)
(defvar emacsvox-speak-messages)

(defmacro emacsvox-ghostel-test--terminal (&rest body)
  "Run BODY with a selected terminal, retaining submissions in order."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (let ((emacsvox-ghostel-test--cursor 1)
             (emacsvox-ghostel-test--begin 1)
             emacsvox-ghostel-test--alternate emacsvox-ghostel-test--mark
             emacsvox-ghostel-test--speech)
         (setq-local major-mode 'ghostel-mode
                     ghostel--term-cols 40 ghostel--term-rows 4
                     ghostel--cursor-pos '(0 . 0) ghostel--cursor-style 'box
                     ghostel--input-mode 'semi-char ghostel--pending-redraw nil
                     ghostel-program-status-functions nil
                     ghostel-program-status nil
                     ghostel-status-inhibit-notify nil
                     ghostel--password-mode-p nil ghostel-password-prompt-functions '(ignore)
                     ghostel-title "Lab" emacsvox-eat-autospeak t
                     emacsvox-eat-prompt-feedback 'text emacsvox-eat-verbosity 'normal)
         (cl-letf (((symbol-function 'ghostel-cursor-point)
                    (lambda () emacsvox-ghostel-test--cursor))
                   ((symbol-function 'ghostel--viewport-start)
                    (lambda () emacsvox-ghostel-test--begin))
                   ((symbol-function 'ghostel-alt-screen-p)
                    (lambda () emacsvox-ghostel-test--alternate))
                   ((symbol-function 'ghostel-status-reporting-p) (lambda () t))
                   ((symbol-function 'ghostel-last-prompt)
                    (lambda () emacsvox-ghostel-test--mark))
                   ((symbol-function 'ghostel--prompt-start)
                    (lambda (pos) (previous-single-property-change pos 'ghostel-prompt nil 1)))
                   ((symbol-function 'ghostel--prompt-end)
                    (lambda (pos) (next-single-property-change pos 'ghostel-prompt nil (point-max))))
                   ((symbol-function 'emacsvox-terminal--submit)
                    (lambda (text &rest _)
                      (setq emacsvox-ghostel-test--speech
                            (append emacsvox-ghostel-test--speech (list text))))))
           (emacsvox-ghostel--setup)
           (emacsvox-ghostel--start)
           ,@body)))))

(defun emacsvox-ghostel-test--paint (text &optional column)
  "Replace the grid with TEXT and set the live cursor at the final COLUMN."
  (erase-buffer)
  (insert text)
  ;; The rendered grid includes a terminator after the last cell.
  (save-excursion (insert "\n"))
  (when column (goto-char (+ (pos-bol) column)))
  (setq emacsvox-ghostel-test--cursor (point)
        ghostel--cursor-pos (cons (current-column)
                                  (count-lines emacsvox-ghostel-test--begin (pos-bol))))
  (emacsvox-ghostel--after-redraw (current-buffer))
  (when (timerp emacsvox-terminal--quiescence-timer)
    (cancel-timer emacsvox-terminal--quiescence-timer))
  (emacsvox-terminal--finish-quiescence
   (current-buffer) emacsvox-terminal--generation emacsvox-terminal--update-serial))

(ert-deftest emacsvox-ghostel-rendered-viewport ()
  "Review the grid, preserving wraps, real coordinates and hidden cursor state."
  (emacsvox-ghostel-test--terminal
    (insert "old\nabc" (propertize "\n" 'ghostel-wrap t) "def\n")
    (setq emacsvox-ghostel-test--begin 5 emacsvox-ghostel-test--cursor 11
          ghostel--cursor-pos '(2 . 1) ghostel--cursor-style nil
          emacsvox-ghostel-test--alternate t)
    (goto-char 1)
    (let ((view (emacsvox-terminal--capture-screen)))
      (should (equal '("abc" "def") (plist-get view :rows)))
      (should (string= "abcdef" (car (emacsvox-terminal--visible-output 5 12 12))))
      (should (eq :invisible (plist-get view :cursor-type)))
      (should (= 1 (plist-get view :cursor-row)))
      (should (= 2 (plist-get view :cursor-column)))
      (should (plist-get view :alternate-screen))
      (should-not (emacsvox-terminal--following-live-p))
      (should (= 1 (point)))
      (goto-char 11)
      (should (emacsvox-terminal--following-live-p)))))

(ert-deftest emacsvox-ghostel-rendered-face-traits ()
  "Interpret Ghostel's named faces only in the terminal that supplied them."
  (let ((face '(:faces (ghostel-italic ghostel-bold) :attributes ((:inverse-video . t)))))
    (emacsvox-ghostel-test--terminal
      (should (equal '(bold italic inverse-like) (emacsvox-terminal--style-traits face nil nil))))
    (with-temp-buffer
      (should (equal '(inverse-like) (emacsvox-terminal--style-traits face nil nil))))))

(ert-deftest emacsvox-ghostel-marked-prompt ()
  "Say a fresh identical prompt after clear once, excluding pending input."
  (emacsvox-ghostel-test--terminal
    (let ((prompt (propertize "lab$ " 'ghostel-prompt t)))
      (setq emacsvox-ghostel-test--mark (list 'first))
      (emacsvox-ghostel-test--paint prompt)
      (emacsvox-ghostel-test--paint prompt)
      (should (equal '("lab$ ") emacsvox-ghostel-test--speech))
      (emacsvox-ghostel--started (current-buffer))
      (emacsvox-ghostel--finished (current-buffer) 0)
      (setq emacsvox-ghostel-test--mark (list 'second))
      (emacsvox-ghostel-test--paint (concat prompt (propertize "next" 'ghostel-input t)))
      (should (equal '("lab$ " "lab$ ") emacsvox-ghostel-test--speech)))))

(ert-deftest emacsvox-ghostel-resize-and-clear ()
  "Ignore the empty resize frame and identical repaint, then speak clear."
  (emacsvox-ghostel-test--terminal
    (let ((prompt (propertize "lab$ " 'ghostel-prompt t)))
      (setq emacsvox-ghostel-test--mark (list 'first))
      (emacsvox-ghostel-test--paint prompt)
      (setq ghostel--term-rows 5)
      (emacsvox-ghostel-test--paint "     ")
      (should (equal "lab$ " (car (plist-get emacsvox-terminal--screen-snapshot :rows))))
      (setq emacsvox-ghostel-test--mark (list 'resize))
      (emacsvox-ghostel-test--paint prompt)
      (should (equal '("lab$ ") emacsvox-ghostel-test--speech))
      ;; A key can land between the erased row and its replacement.
      (setq ghostel--term-rows 6)
      (emacsvox-ghostel-test--paint "     ")
      (let ((last-command-event ?g))
        (emacsvox-ghostel--input #'ignore))
      (setq emacsvox-ghostel-test--mark (list 'resize-with-key))
      (emacsvox-ghostel-test--paint (concat prompt (propertize "g" 'ghostel-input t)))
      (should (equal '("lab$ ") emacsvox-ghostel-test--speech))
      (setq ghostel--term-rows 4 emacsvox-ghostel-test--mark (list 'clear))
      (emacsvox-ghostel--started (current-buffer))
      (emacsvox-ghostel--finished (current-buffer) 0)
      (emacsvox-ghostel-test--paint prompt)
      (should (equal '("lab$ " "lab$ ") emacsvox-ghostel-test--speech)))))

(ert-deftest emacsvox-ghostel-command-and-result ()
  "Exclude all marked command rows and speak completed lines before the prompt."
  (emacsvox-ghostel-test--terminal
    (setq emacsvox-ghostel-test--mark (list 'result))
    (emacsvox-ghostel--started (current-buffer))
    (emacsvox-ghostel--finished (current-buffer) 1)
    (emacsvox-ghostel-test--paint
     (concat (propertize "lab$ " 'ghostel-prompt t)
             (propertize "first\nsecond" 'ghostel-input t)
             "\nline one\nline two\n" (propertize "lab$ " 'ghostel-prompt t)))
    (should (equal '("line one\nline two" "Shell command failed" "lab$ ")
                   emacsvox-ghostel-test--speech))
    (should (eq 'failure (plist-get emacsvox-terminal--screen-snapshot :prompt-status)))))

(ert-deftest emacsvox-ghostel-command-status-needs-a-start ()
  "Read a new prompt after cancellation or empty Return without a false result."
  (emacsvox-ghostel-test--terminal
    (let ((prompt (propertize "lab$ " 'ghostel-prompt t)))
      (setq emacsvox-ghostel-test--mark (list 'first))
      (emacsvox-ghostel-test--paint prompt)
      (dolist (case '((cancel 130) (command 130 "Shell command failed")
                      (empty 130) (empty 0) (command 0 "Shell command succeeded")
                      (replaced 1)))
        (setq emacsvox-eat-verbosity 'verbose
              emacsvox-ghostel-test--speech nil
              emacsvox-ghostel-test--mark (list (car case)))
        (when (memq (car case) '(command replaced))
          (emacsvox-ghostel--started (current-buffer)))
        ;; A replacement shell can start a prompt without ending the command.
        (when (eq (car case) 'replaced)
          (setq ghostel--pending-redraw t)
          (emacsvox-ghostel--marked "A" nil)
          (setq ghostel--pending-redraw nil))
        (emacsvox-ghostel--finished (current-buffer) (cadr case))
        (emacsvox-ghostel-test--paint prompt)
        (should (equal (append (cddr case) '("lab$ ")) emacsvox-ghostel-test--speech))))))

(ert-deftest emacsvox-ghostel-trimmed-draft ()
  "Read a completed line while the cursor is on an empty draft below it."
  (emacsvox-ghostel-test--terminal
    (insert "history\nvisible\n")
    (setq ghostel--input-mode 'line
          ghostel--cursor-pos '(0 . 1)
          emacsvox-ghostel-test--cursor (point))
    (let ((view (emacsvox-terminal--capture-screen)))
      (should (equal "visible\n" (plist-get view :text)))
      (should (= (length "visible\n") (plist-get view :cursor-offset))))))

(ert-deftest emacsvox-ghostel-full-redraw ()
  "Keep completed rows across a full repaint and read real repetitions."
  (emacsvox-ghostel-test--terminal
    (let* ((prompt (propertize "lab$ " 'ghostel-prompt t))
           (run (concat prompt (propertize "greet" 'ghostel-input t) "\nalpha\n")))
      (setq-local ghostel--input-mode 'line
                  ghostel--line-input-start 1 ghostel--line-input-end 200)
      (emacsvox-ghostel-test--paint run)
      (setq emacsvox-ghostel-test--mark (list 'first))
      (emacsvox-ghostel-test--paint (concat run prompt))
      (emacsvox-ghostel-test--paint (concat run prompt))
      (emacsvox-ghostel-test--paint (concat run run))
      (emacsvox-ghostel-test--paint (concat run run "alpha\n"))
      (setq emacsvox-ghostel-test--mark (list 'second))
      (emacsvox-ghostel-test--paint (concat run run "alpha\n" prompt))
      (setq ghostel--input-mode 'semi-char)
      (emacsvox-ghostel-test--paint (concat run run "alpha\n" prompt))
      (should (equal '("alpha" "lab$ " "alpha" "alpha" "lab$ ")
                     emacsvox-ghostel-test--speech))
      ;; A replacement with different preceding rows resets the boundary.
      (emacsvox-ghostel-test--paint (concat (make-string 70 ?z) "\n"))
      (should (equal (make-string 70 ?z) (car (last emacsvox-ghostel-test--speech)))))))

(ert-deftest emacsvox-ghostel-reply-replacement ()
  "Only extend a reply past a replaced marker when its context survives."
  (dolist (row '("alpha" "other"))
    (emacsvox-ghostel-test--terminal
      (emacsvox-ghostel-test--paint "lab$ job")
      (let ((last-command-event ?\r)) (emacsvox-ghostel--input #'ignore))
      (setq emacsvox-ghostel-test--speech nil)
      (emacsvox-ghostel-test--paint "lab$ job\nalpha\n")
      (emacsvox-ghostel-test--paint "lab$ job\nalpha\n")
      (should (equal emacsvox-ghostel-test--speech '("alpha")))
      (emacsvox-ghostel-test--paint (concat "lab$ job\n" row "\nbeta\nlab$ "))
      (let ((view (car (emacsvox-terminal--result-views))))
        (should-not (plist-get view :running))
        (if (equal row "alpha")
            (progn
              (should (equal (plist-get view :rows) '("alpha" "beta")))
              (should (equal emacsvox-ghostel-test--speech '("alpha" "beta\nlab$ "))))
          (should (equal (plist-get view :rows) '("alpha" nil))))))))

(ert-deftest emacsvox-ghostel-focus-before-first-paint ()
  "Finishing the command that opened an empty terminal preserves the first prompt."
  (emacsvox-ghostel-test--terminal
    (setq emacsvox-ghostel-test--cursor nil)
    (emacsvox-terminal--check-foreground)
    (should-not (emacsvox-terminal--cursor))
    (emacsvox-ghostel-test--paint "lab$ ")
    (emacsvox-ghostel-test--paint "lab$ ")
    (should (equal emacsvox-ghostel-test--speech '("lab$ ")))))

(ert-deftest emacsvox-ghostel-first-paint-in-background ()
  "An opening prompt received in the background stays quiet on return."
  (emacsvox-ghostel-test--terminal
    (setq emacsvox-ghostel-test--cursor nil)
    (let ((source (current-buffer)))
      (save-window-excursion
        (switch-to-buffer "*scratch*")
        (with-current-buffer source
          (emacsvox-terminal--check-foreground)
          (emacsvox-ghostel-test--paint "old$ "))))
    (emacsvox-ghostel-test--paint "old$ ")
    (should-not emacsvox-ghostel-test--speech)
    (emacsvox-ghostel-test--paint "old$ \nnew$ ")
    (should (equal emacsvox-ghostel-test--speech '("new$ ")))))

(ert-deftest emacsvox-ghostel-replace-grid-after-switch ()
  "Read just the reply when the first line submission repaints every row."
  (emacsvox-ghostel-test--terminal
    (setq-local ghostel--input-mode 'line
                ghostel--line-input-start 1 ghostel--line-input-end 200)
    (emacsvox-ghostel-test--paint "lab$ ")
    (let ((source (current-buffer)))
      (save-window-excursion
        (switch-to-buffer "*scratch*")
        (with-current-buffer source
          (emacsvox-terminal--check-foreground)
          (emacsvox-ghostel-test--paint "lab$ \nbackground\nother$ "))))
    (should (equal "run" (emacsvox-ghostel--line-send #'identity "run")))
    (emacsvox-ghostel-test--paint "lab$ \nbackground\nother$ run\nfresh\n")
    (should (equal '("lab$ " "fresh") emacsvox-ghostel-test--speech))))

(ert-deftest emacsvox-ghostel-replaced-row-after-restart ()
  "An unchanged redraw is quiet, but the next session owns its first row."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--paint "first")
    (emacsvox-ghostel-test--paint "first")
    (emacsvox-ghostel-test--paint "other")
    (emacsvox-ghostel--end-bridge)
    (emacsvox-ghostel--bridge (current-buffer))
    (emacsvox-ghostel-test--paint "other")
    (should (equal '("first" "other" "other") emacsvox-ghostel-test--speech))))

(ert-deftest emacsvox-ghostel-deferred-frame ()
  "Wait for the complete text when the emulator is holding a repaint."
  (emacsvox-ghostel-test--terminal
    (setq ghostel--pending-redraw t)
    (emacsvox-ghostel-test--paint "incomplete")
    (should-not emacsvox-ghostel-test--speech)
    (setq ghostel--pending-redraw nil)
    (emacsvox-ghostel-test--paint "complete\n")
    (should (equal '("complete") emacsvox-ghostel-test--speech))))

(ert-deftest emacsvox-ghostel-password-boundary ()
  "Leave questions to Ghostel and resume with the program's first result."
  (emacsvox-ghostel-test--terminal
    (setq ghostel--password-mode-p t)
    (emacsvox-ghostel-test--paint "Password: ")
    (should (equal "Waiting for protected input to finish"
                   (emacsvox-terminal--explain-view)))
    (should-not (emacsvox-terminal--capture-screen))
    (should-not (emacsvox-terminal--capture-redraw))
    (setq ghostel--pending-redraw t)
    (should (equal "Waiting for protected input to finish"
                   (emacsvox-terminal--explain-view)))
    (setq ghostel--pending-redraw nil)
    (let ((sent 0) (last-command-event ?x))
      (emacsvox-ghostel--input (lambda () (cl-incf sent)))
      (should (= 1 sent))
      (should-not emacsvox-ghostel-test--speech))
    (setq ghostel--password-mode-p nil)
    (emacsvox-ghostel-test--paint "Password: \nWelcome\n")
    (should (equal '("Welcome") emacsvox-ghostel-test--speech))))

(ert-deftest emacsvox-ghostel-protected-row-without-a-source ()
  "Exclude the whole protected row even if no password source is installed."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--paint "lab$ ")
    (setq emacsvox-ghostel-test--speech nil
          ghostel-password-prompt-functions nil ghostel--password-mode-p t)
    (emacsvox-ghostel-test--paint "lab$ run\nPassword: ")
    (emacsvox-ghostel-test--paint "lab$ run\nPassword: DUMMY")
    (should-not emacsvox-ghostel-test--speech)
    (setq ghostel--password-mode-p nil)
    (emacsvox-ghostel-test--paint "lab$ run\nPassword: DUMMY\nWelcome\n")
    (should (equal '("Welcome") emacsvox-ghostel-test--speech))))

(ert-deftest emacsvox-ghostel-password-minibuffer ()
  "Restore the protected row on return from the password minibuffer."
  (emacsvox-ghostel-test--terminal
    (setq ghostel--password-mode-p t)
    (emacsvox-ghostel-test--paint "Password: ")
    (emacsvox-terminal--discard-automatic-feedback)
    (should-not emacsvox-terminal--output-frontier)
    (setq-local ghostel--password-mode-p nil
                ghostel--password-handled-cursor ghostel--cursor-pos)
    (save-window-excursion
      (let ((source (current-buffer)))
        (switch-to-buffer "*scratch*")
        (with-current-buffer source
          (emacsvox-ghostel--after-password)
          (should-not emacsvox-terminal--output-frontier))))
    (emacsvox-ghostel--after-password)
    (setq emacsvox-ghostel-test--mark (list 'new))
    (emacsvox-ghostel-test--paint
     (concat "Password: \nWelcome\n" (propertize "lab$ " 'ghostel-prompt t)))
    (should (equal '("Welcome" "lab$ ") emacsvox-ghostel-test--speech))))

(ert-deftest emacsvox-ghostel-repainted-paste ()
  "Two whole-row rewrites must not turn a paste into automatic output."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--paint "lab$ ")
    (setq emacsvox-ghostel-test--speech nil)
    (let ((this-command 'ghostel-yank) (text "first\nsecond"))
      (should (equal text (emacsvox-ghostel--paste #'identity text)))
      (emacsvox-ghostel-test--paint (concat "lab$ " text))
      (should (equal '("Pasted terminal input") emacsvox-ghostel-test--speech))
      (let ((last-command-event ?\r))
        (emacsvox-ghostel--input #'ignore))
      (emacsvox-ghostel-test--paint (concat "lab$ " text "\nanswer\n"))
      (should (equal '("Pasted terminal input" "answer") emacsvox-ghostel-test--speech)))))

(ert-deftest emacsvox-ghostel-paste-stays-in-its-session ()
  "A restarted terminal must not announce a paste to its predecessor."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--paint "lab$ ")
    (setq emacsvox-ghostel-test--speech nil)
    (let ((this-command 'ghostel-yank) sent)
      (should-error (emacsvox-ghostel--paste (lambda (_) (user-error "Failed send")) "sample")
                    :type 'user-error)
      (should-not emacsvox-ghostel-test--speech)
      (should (eq 'delivered
                  (emacsvox-ghostel--paste
                   (lambda (text)
                     (push text sent)
                     (emacsvox-terminal--advance-generation)
                     'delivered)
                   "sample")))
      (should (equal sent '("sample")))
      (should-not emacsvox-ghostel-test--speech))))

(ert-deftest emacsvox-ghostel-key-ownership ()
  "Deliver one event and leave keys in copy mode to the emulator."
  (emacsvox-ghostel-test--terminal
    (let ((last-command-event 'up) (sent 0))
      (should (= 1 (emacsvox-ghostel--input (lambda () (cl-incf sent)))))
      (should (eq 'up (plist-get emacsvox-terminal--recent-navigation-intent :direction)))
      (setq ghostel--input-mode 'copy last-command-event 'down)
      (should (= 2 (emacsvox-ghostel--input (lambda () (cl-incf sent)))))
      (should (eq 'up (plist-get emacsvox-terminal--recent-navigation-intent :direction))))))

(ert-deftest emacsvox-ghostel-review-names-its-source ()
  "Both live and frozen layout review identify the source emulator."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--paint "visible")
    (emacsvox-eat-describe-layout)
    (should (equal "Ghostel main screen." (car (last emacsvox-ghostel-test--speech))))
    (let ((review (emacsvox-eat-review-screen)))
      (unwind-protect
          (with-current-buffer review
            (should (string-prefix-p "*Ghostel Review" (buffer-name)))
            (should (equal "Ghostel-Review" mode-name))
            (emacsvox-eat-describe-layout)
            (should (equal "Ghostel main screen." (car (last emacsvox-ghostel-test--speech)))))
        (when (buffer-live-p review) (kill-buffer review))))))

(ert-deftest emacsvox-ghostel-before-first-grid ()
  "Keep the speech controls available while a Ghostel grid is absent."
  (with-temp-buffer
    (setq-local major-mode 'ghostel-mode)
    (emacsvox-ghostel--setup)
    (should (emacsvox-terminal--attached-p emacsvox-ghostel--adapter))
    (should (emacsvox-terminal--buffer-p))
    (should-not (emacsvox-terminal--live-p))
    (should-not (emacsvox-terminal--cursor))
    (should-not (emacsvox-terminal--alternate-p))
    (should-not (emacsvox-terminal--capture-screen))
    (should-not (emacsvox-terminal--call :paste-bounds))))

(ert-deftest emacsvox-ghostel-independent-sessions ()
  "An EAT reload preserves Ghostel, and a new bridge drops old results."
  (require 'emacsvox-eat)
  (emacsvox-ghostel-test--terminal
    (let ((generation emacsvox-terminal--generation))
      (emacsvox-eat--invalidate-all-buffer-state)
      (should (= generation emacsvox-terminal--generation))
      (emacsvox-ghostel--started (current-buffer))
      (emacsvox-ghostel--finished (current-buffer) 1)
      (emacsvox-ghostel--end-bridge)
      (should (eq (current-buffer) (emacsvox-ghostel--bridge (current-buffer))))
      (should (< generation emacsvox-terminal--generation))
      (should-not (plist-get (emacsvox-terminal--capture-screen) :prompt-status))
      (should-not emacsvox-ghostel-test--speech))))

(defun emacsvox-ghostel-test--report (state &rest attributes)
  "Pass a parsed root STATE with ATTRIBUTES to the installed observer."
  (let* ((old (cdar ghostel-program-status))
         (new (and state (append (list :state state) attributes))))
    (setq-local ghostel-program-status (and new (list (cons "" new))))
    (run-hook-with-args 'ghostel-program-status-functions "" old new)))

(defun emacsvox-ghostel-test--settle-report ()
  "Fire the real pending program callback without sleeping."
  (when-let* ((timer emacsvox-terminal--program-timer))
    (cancel-timer timer)
    (apply (timer--function timer) (timer--args timer))))

(ert-deftest emacsvox-ghostel-program-progress ()
  "Coalesce percentage changes, retaining even small ones for inspection."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--report 'working :progress 0)
    (emacsvox-ghostel-test--report 'working :progress 7)
    (emacsvox-ghostel-test--settle-report)
    (should-not emacsvox-ghostel-test--speech)
    (emacsvox-ghostel-test--report 'working :progress 14)
    (let ((first emacsvox-terminal--program-timer))
      (emacsvox-ghostel-test--report 'working :progress 27)
      (should (eq first emacsvox-terminal--program-timer)))
    (should-not emacsvox-ghostel-test--speech)
    (emacsvox-ghostel-test--settle-report)
    (emacsvox-ghostel-test--report 'working :progress 32)
    (should-not emacsvox-terminal--program-timer)
    (emacsvox-eat-speak-retained-status)
    (should (equal emacsvox-ghostel-test--speech
                   '("27 percent" "Retained terminal status: 32 percent")))
    (emacsvox-ghostel-test--report 'working :progress 45)
    (should (timerp emacsvox-terminal--program-timer))
    (emacsvox-ghostel-test--report nil)
    (should-not emacsvox-terminal--program-timer)
    (emacsvox-eat-speak-retained-status)
    (should (equal "No terminal status is retained" (car (last emacsvox-ghostel-test--speech))))))

(ert-deftest emacsvox-ghostel-program-progress-options ()
  "Use the selected interval and keep explicit review and attention independent."
  (dolist (mode '(off milestones periodic detailed))
    (emacsvox-ghostel-test--terminal
      (setq-local emacsvox-eat-progress-feedback mode
                  emacsvox-eat-progress-interval 10)
      (emacsvox-ghostel-test--report 'working :progress 40)
      (emacsvox-ghostel-test--settle-report)
      (emacsvox-ghostel-test--report 'working :progress 42)
      (if (memq mode '(off milestones))
          (should-not emacsvox-terminal--program-timer)
        (let ((interval (- (float-time (timer--time emacsvox-terminal--program-timer))
                           emacsvox-terminal--last-status-spoken-at)))
          (should (< (abs (- interval (if (eq mode 'periodic) 10 0.5))) 0.1))))
      (should (equal (emacsvox-terminal--review-status) "42 percent"))
      (emacsvox-ghostel-test--report 'blocked :kind 'permission)
      (emacsvox-ghostel-test--settle-report)
      (should (equal emacsvox-ghostel-test--speech
                     (if (eq mode 'off) '("Permission requested")
                       '("40 percent" "Permission requested")))))))

(ert-deftest emacsvox-ghostel-program-change-preferences ()
  "Cancel only percentages affected by a settings change."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--report 'working :progress 10)
    (emacsvox-ghostel-test--settle-report)
    (emacsvox-ghostel-test--report 'working :progress 20)
    (should emacsvox-terminal--program-timer)
    (emacsvox-terminal--set-progress-policy 'interval 30)
    (should emacsvox-terminal--program-timer)
    (emacsvox-terminal--set-progress-policy 'progress 'periodic)
    (should-not emacsvox-terminal--program-timer)
    (emacsvox-ghostel-test--report 'working :progress 28)
    (should emacsvox-terminal--program-timer)
    (emacsvox-terminal--set-progress-policy 'interval 2)
    (should-not emacsvox-terminal--program-timer)
    (should (equal (emacsvox-terminal--review-status) "28 percent"))
    (emacsvox-ghostel-test--report 'blocked :kind 'permission)
    (emacsvox-terminal--set-progress-policy 'progress 'off)
    (emacsvox-ghostel-test--settle-report)
    (should (equal emacsvox-ghostel-test--speech '("10 percent" "Permission requested")))))

(ert-deftest emacsvox-ghostel-program-periodic-first-reading ()
  "Do not delay the first percentage of the next command."
  (emacsvox-ghostel-test--terminal
    (setq-local emacsvox-eat-progress-feedback 'periodic emacsvox-eat-progress-interval 30)
    (emacsvox-ghostel-test--report 'working :progress 17)
    (emacsvox-ghostel-test--settle-report)
    (emacsvox-ghostel--started (current-buffer))
    (emacsvox-ghostel-test--report 'working :progress 18)
    (should (< (- (float-time (timer--time emacsvox-terminal--program-timer)) (float-time)) 0.5))
    (emacsvox-ghostel-test--settle-report)
    (should (equal emacsvox-ghostel-test--speech '("17 percent" "18 percent")))))

(ert-deftest emacsvox-ghostel-program-milestones ()
  "Avoid repeating estimates, and allow a final step smaller than ten points."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--report 'working)
    (should-not emacsvox-terminal--program-timer)
    (emacsvox-eat-speak-retained-status)
    (dolist (percent '(45 44 45 54 55 96 100 100 0 5 10))
      (emacsvox-ghostel-test--report 'working :progress percent)
      (emacsvox-ghostel-test--settle-report))
    (should (equal emacsvox-ghostel-test--speech
                   '("Retained terminal status: Working" "45 percent" "55 percent"
                     "96 percent" "100 percent" "10 percent")))))

(ert-deftest emacsvox-ghostel-program-attention ()
  "Speak fixed reasons once, retaining the application text for explicit review."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--report 'working :progress 41)
    (emacsvox-ghostel-test--report 'blocked :kind 'permission :msg "First question")
    (emacsvox-ghostel-test--settle-report)
    (emacsvox-ghostel-test--report 'blocked :kind 'permission :app "App" :title "Build"
                                  :msg (propertize "Write\nfile?" 'invisible t))
    (emacsvox-ghostel-test--settle-report)
    (should (equal emacsvox-ghostel-test--speech '("Permission requested")))
    (emacsvox-eat-speak-retained-status)
    (let ((text (cadr emacsvox-ghostel-test--speech)))
      (should (equal text "Retained terminal status: App. Build. Permission requested. Write file?"))
      (should-not (text-property-not-all 0 (length text) 'invisible nil text)))
    (setq emacsvox-ghostel-test--speech nil)
    (dolist (kind '(question auth nil))
      (emacsvox-ghostel-test--report 'blocked :kind kind)
      (emacsvox-ghostel-test--settle-report))
    (emacsvox-ghostel-test--report 'done :msg "Private")
    ;; A focused Ghostel immediately acknowledges a completed root.
    (emacsvox-ghostel-test--report 'idle)
    (emacsvox-ghostel-test--settle-report)
    (emacsvox-ghostel-test--report 'error)
    (emacsvox-ghostel-test--settle-report)
    (should (equal emacsvox-ghostel-test--speech
                   '("Waiting for an answer" "Authentication required" "Waiting for input"
                     "Task completed" "Task failed")))))

(ert-deftest emacsvox-ghostel-program-verbosity-and-cues ()
  "Keep routine updates quiet at terse detail and attach cues to the reason."
  (emacsvox-ghostel-test--terminal
    (let ((emacsvox-eat-verbosity 'terse)
          results)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text _facts _occasion &optional cue policy key)
                   (push (list text cue policy key) results))))
        (dolist (state '(working done blocked error))
          (emacsvox-ghostel-test--report state :progress 90 :kind 'auth)
          (emacsvox-ghostel-test--settle-report))
        (should (equal (mapcar #'car results) '("Task failed" "Authentication required")))
        (should (equal (mapcar #'cadr results) '(warn-user ask-short-question)))
        (should (equal (mapcar (lambda (call) (nth 2 call)) results) '(ordered replaceable)))
        (should (equal (nth 3 (cadr results)) (emacsvox-terminal--delivery-key 'status)))))))

(ert-deftest emacsvox-ghostel-program-speech-plans ()
  "Resolve the reported events through the speech rules before delivery."
  (require 'emacsvox-aural-provider-workflows)
  (with-temp-buffer
    (let ((emacsvox-eat-verbosity 'normal))
      (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore))
        (dolist (case '((working "45 percent" replaceable)
                        (blocked "Permission requested" replaceable)
                        (done "Task completed" ordered)
                        (cancelled "Task cancelled" ordered)
                        (error "Task failed" ordered)))
          (emacsvox-terminal--record-program
           "" (list :state (car case) :progress 45 :kind 'permission))
          (let ((submission (emacsvox-terminal--present-program)))
            (should (equal (emacsvox-aural-submission-content submission) (cadr case)))
            (should (eq (emacsvox-aural-submission-lane submission) 'main))
            (should (eq (emacsvox-aural-submission-delivery-policy submission) (caddr case)))))))))

(defun emacsvox-ghostel-test--event-pipe ()
  "Attach an event pipe whose lifetime the test controls."
  (setq-local ghostel--process
              (make-pipe-process :name "ghostel-test" :noquery t)))

(ert-deftest emacsvox-ghostel-process-exit-ownership ()
  "Ignore old and duplicate events, even if the next buffer has a pending result."
  (emacsvox-ghostel-test--terminal
    (let ((first (emacsvox-ghostel-test--event-pipe)))
      (delete-process first)
      (emacsvox-ghostel--exit (current-buffer) "unrecognised private text")
      (should (equal emacsvox-ghostel-test--speech '("Terminal process ended")))
      (let ((generation emacsvox-terminal--generation))
        (emacsvox-ghostel--exit (current-buffer) "finished\n")
        (should (= generation emacsvox-terminal--generation)))
      (emacsvox-ghostel--start)
      (let ((second (emacsvox-ghostel-test--event-pipe)))
        (unwind-protect
            (progn
              (emacsvox-ghostel-test--paint "")
              (emacsvox-ghostel-test--report 'done)
              (emacsvox-ghostel--exit (current-buffer) "finished\n")
              (should emacsvox-terminal--program-timer)
              (should (eq emacsvox-terminal--active-process second))
              (should (equal emacsvox-ghostel-test--speech
                             '("Terminal process ended" "Terminal process restarted"))))
          (delete-process second))
        (emacsvox-ghostel--exit (current-buffer) "exited abnormally with code 9\n")
        (should (equal (last emacsvox-ghostel-test--speech 2)
                       '("Task completed" "Terminal process exited with status 9")))))))

(ert-deftest emacsvox-ghostel-program-exit ()
  "Drain explicit results only, even when the last packet has no visible text."
  (dolist (case '((done "Task completed") (error "Task failed")
                  (cancelled "Task cancelled") (working) (blocked)))
    (emacsvox-ghostel-test--terminal
      (emacsvox-ghostel-test--report (car case) :progress 58)
      (delete-process (emacsvox-ghostel-test--event-pipe))
      (emacsvox-ghostel--exit (current-buffer) "finished")
      (should (equal emacsvox-ghostel-test--speech
                     (append (cdr case) '("Terminal process exited"))))
      (should-not emacsvox-terminal--program))))

(ert-deftest emacsvox-ghostel-program-eligibility ()
  "Respect quiet restoration, field protection, scrolling, pause and focus."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--paint "lab$ ")
    (setq emacsvox-ghostel-test--speech nil)
    (let ((ghostel-status-inhibit-notify t))
      (emacsvox-ghostel-test--report 'blocked :kind 'permission))
    (should-not emacsvox-terminal--program-timer)
    (emacsvox-ghostel-test--report 'working :progress 50)
    (emacsvox-eat-toggle-interpretation-pause)
    (should-not emacsvox-terminal--program-timer)
    (emacsvox-ghostel-test--report 'error)
    (emacsvox-eat-toggle-interpretation-pause)
    (should-not emacsvox-terminal--program-timer)
    (setq emacsvox-ghostel-test--speech nil)
    (let ((emacsvox-eat-autospeak nil))
      (emacsvox-ghostel-test--report 'done))
    (should-not emacsvox-terminal--program-timer)
    (goto-char (point-min))
    (emacsvox-ghostel-test--report 'working :progress 88)
    (should-not emacsvox-terminal--program-timer)
    (goto-char emacsvox-ghostel-test--cursor)
    (emacsvox-ghostel-test--report 'blocked :kind 'auth)
    (setq ghostel--password-mode-p t)
    (emacsvox-ghostel-test--paint "Password: ")
    (should-not emacsvox-terminal--program-timer)
    (emacsvox-ghostel-test--report 'error :msg "Private")
    (should-not emacsvox-terminal--program)
    (setq ghostel--password-mode-p nil)
    (emacsvox-ghostel-test--report 'working :progress 30)
    (let ((source (current-buffer)))
      (save-window-excursion
        (switch-to-buffer "*scratch*")
        (with-current-buffer source (emacsvox-ghostel-test--settle-report))))
    (should-not emacsvox-ghostel-test--speech)))

(ert-deftest emacsvox-ghostel-program-cancel ()
  "An explicit review, Stop, expired destination or new process ends pending speech."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--report 'blocked :kind 'question)
    (emacsvox-eat-speak-retained-status)
    (should-not emacsvox-terminal--program-timer)
    (setq emacsvox-ghostel-test--speech nil)
    (emacsvox-ghostel-test--report 'error)
    (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command))
    (should-not emacsvox-terminal--program-timer)
    (emacsvox-ghostel-test--report 'done)
    (cl-letf (((symbol-function 'emacsvox-terminal--origin-current-p) (lambda (_) nil)))
      (emacsvox-ghostel-test--settle-report))
    (emacsvox-ghostel-test--report 'working :progress 75)
    (let ((timer emacsvox-terminal--program-timer))
      (emacsvox-ghostel--start)
      (apply (timer--function timer) (timer--args timer)))
    (should-not emacsvox-terminal--program)
    (should-not emacsvox-ghostel-test--speech)))

(ert-deftest emacsvox-ghostel-program-background ()
  "Coalesce a monitored alert with a redraw without voicing its identity."
  (emacsvox-ghostel-test--terminal
    (let ((source (current-buffer)) cues)
      (cl-letf (((symbol-function 'emacsvox-icon) (lambda (icon) (push icon cues))))
        (save-window-excursion
          (switch-to-buffer "*scratch*")
          (with-current-buffer source
            (emacsvox-ghostel-test--report 'error)
            (should-not emacsvox-terminal--background-output-timer)
            (setq-local emacsvox-eat-monitor-background-output t emacsvox-eat-autospeak nil)
            (emacsvox-ghostel-test--report 'working :progress 68)
            (should-not emacsvox-terminal--background-output-timer)
            (emacsvox-ghostel-test--report 'blocked :kind 'permission :app "Private" :msg "Send?")
            (should (timerp emacsvox-terminal--background-output-timer))
            (emacsvox-ghostel-test--paint "New output")
            (let ((timer emacsvox-terminal--background-output-timer))
              (cancel-timer timer)
              (apply (timer--function timer) (timer--args timer)))
            (should (equal cues '(more)))
            (should-not emacsvox-ghostel-test--speech)))
        (emacsvox-terminal--window-selection-changed (selected-window))
        (should (equal emacsvox-ghostel-test--speech '("One unread terminal output burst")))
        (emacsvox-eat-speak-retained-status)
        (should (string-suffix-p "Private. Permission requested. Send?"
                                 (car (last emacsvox-ghostel-test--speech))))))))

(ert-deftest emacsvox-ghostel-program-frozen-review ()
  "Keep a copy of the visible task's message while the live program changes."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--paint "running")
    (emacsvox-ghostel-test--report 'blocked :kind 'question :msg "Keep changes?")
    (let* ((source (current-buffer)) (review (emacsvox-eat-review-screen)))
      (unwind-protect
          (progn
            (with-current-buffer source (emacsvox-ghostel-test--report 'done))
            (with-current-buffer review
              (emacsvox-eat-speak-retained-status)
              (should (string-suffix-p "Waiting for an answer. Keep changes?"
                                       (car (last emacsvox-ghostel-test--speech))))))
        (when (buffer-live-p review) (kill-buffer review))))))

(ert-deftest emacsvox-ghostel-program-notification ()
  "Keep desktop notifications visible without repeating the message aloud."
  (emacsvox-ghostel-test--terminal
    (let ((emacsvox-speak-messages t)
          (source (current-buffer))
          (original (lambda (title body) (list title body emacsvox-speak-messages))))
      (should (equal (emacsvox-ghostel--notify original "App" "Notice") '("App" "Notice" t)))
      (save-window-excursion
        (switch-to-buffer "*scratch*")
        (with-current-buffer source
          (should (equal (emacsvox-ghostel--notify original "App" "Private") '("App" "Private" nil)))
          (emacsvox-ghostel-test--report 'blocked :kind 'permission :msg "Allow?")))
      ;; Ghostel defers its notification.  It can arrive after switching back.
      (should (equal (emacsvox-ghostel--notify original "App" "Allow?") '("App" "Allow?" nil)))
      (should emacsvox-speak-messages))))

(ert-deftest emacsvox-ghostel-program-and-visible-question ()
  "A visible question replaces a generic wait in either arrival order."
  (dolist (first '(report display))
    (emacsvox-ghostel-test--terminal
      (let ((report (lambda ()
                      (emacsvox-ghostel-test--report
                       'blocked :kind 'permission :app "Build" :msg "Destination is shared"))))
        (when (eq first 'report) (funcall report))
        (emacsvox-ghostel-test--paint "Ready\nPublish? ")
        (when (eq first 'display) (funcall report))
        (emacsvox-ghostel-test--settle-report)
        (should (equal emacsvox-ghostel-test--speech '("Ready\nPublish? ")))
        (let ((status (emacsvox-terminal--review-status)))
          (should (string-match-p "Destination is shared" status))
          (should (string-match-p (regexp-quote "Publish?") status)))
        (emacsvox-ghostel--started (current-buffer))
        (should-not (emacsvox-terminal--program-review))))))

(ert-deftest emacsvox-ghostel-program-new-reason ()
  "A new reason for waiting releases the previous visible question."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--report 'blocked :kind 'permission :app "Build")
    (emacsvox-ghostel-test--paint "Publish? ")
    (emacsvox-ghostel-test--settle-report)
    (emacsvox-ghostel-test--report 'blocked :kind 'auth :app "Build" :msg "Sign in")
    (emacsvox-ghostel-test--settle-report)
    (should (equal emacsvox-ghostel-test--speech '("Publish? " "Authentication required")))
    (should (equal (emacsvox-terminal--review-status) "Build. Authentication required. Sign in"))))

(ert-deftest emacsvox-ghostel-program-question-expires ()
  "A result replaces a question even if the program stopped waiting itself."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel--started (current-buffer))
    (emacsvox-ghostel-test--paint "Continue? ")
    (should (equal "Continue?" (emacsvox-terminal--review-status)))
    (emacsvox-ghostel--finished (current-buffer) 1)
    (setq emacsvox-ghostel-test--mark (list 'timeout))
    (emacsvox-ghostel-test--paint
     (concat "Continue? \nTimed out\n" (propertize "lab$ " 'ghostel-prompt t)))
    (should (equal (emacsvox-terminal--review-status) "Shell command failed"))
    (should (equal emacsvox-ghostel-test--speech
                   '("Continue? " "Timed out" "Shell command failed" "lab$ ")))))

(ert-deftest emacsvox-ghostel-program-and-visible-progress ()
  "Prefer a report to its matching bare percentage and keep surrounding output."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--report 'working :progress 35)
    (emacsvox-ghostel-test--paint "Progress 35%")
    (emacsvox-ghostel-test--settle-report)
    (emacsvox-ghostel-test--paint "Progress 35%\nStep 35% finished\nContinue? ")
    (should (equal emacsvox-ghostel-test--speech
                   '("35 percent" "Step 35% finished\nContinue? ")))))

(ert-deftest emacsvox-ghostel-program-display-and-report ()
  "Read a percentage once when the report follows the visible reading."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--paint "Progress 35%")
    (emacsvox-ghostel-test--report 'working :progress 35 :app "Build")
    (emacsvox-ghostel-test--settle-report)
    (should (equal (emacsvox-terminal--review-status) "Build. 35 percent"))
    (emacsvox-ghostel-test--paint "Progress 44%")
    (emacsvox-ghostel-test--settle-report)
    (should (equal emacsvox-ghostel-test--speech '("35 percent")))
    (should (equal (emacsvox-terminal--review-status) "Build. 35 percent"))))

(ert-deftest emacsvox-ghostel-program-takes-over-progress ()
  "Keep one deadline when a program starts reporting its visible figure."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--report 'working :app "Build")
    (emacsvox-ghostel-test--paint "Downloading 35%")
    (emacsvox-ghostel-test--report 'working :app "Build" :progress 35)
    (emacsvox-ghostel-test--settle-report)
    (emacsvox-ghostel-test--report 'working :app "Build" :progress 38)
    (emacsvox-ghostel-test--settle-report)
    (emacsvox-ghostel-test--paint "Checking")
    (should (equal (emacsvox-terminal--review-status) "Build. 38 percent"))
    (should (equal emacsvox-ghostel-test--speech '("Downloading, 35 percent" "Checking")))))

(ert-deftest emacsvox-ghostel-program-visible-reading-only ()
  "Combine a working report with visible figures until the bar goes away."
  (emacsvox-ghostel-test--terminal
    (emacsvox-ghostel-test--report 'working :app "Build")
    (emacsvox-ghostel-test--paint "Progress 35%")
    (should (equal (emacsvox-terminal--review-status) "Build. 35 percent"))
    (emacsvox-ghostel-test--report 'working :app "Build" :msg "Step A")
    (should (equal (emacsvox-terminal--review-status) "Build. 35 percent. Step A"))
    (emacsvox-ghostel-test--paint "Progress 56%")
    (should emacsvox-terminal--program-timer)
    (emacsvox-ghostel-test--paint "Finishing")
    (should-not emacsvox-terminal--program-timer)
    (should (equal (emacsvox-terminal--review-status) "Build. Working. Step A"))
    (should (equal emacsvox-ghostel-test--speech '("35 percent" "Finishing")))))

(provide 'emacsvox-ghostel-tests)
;;; emacsvox-ghostel-tests.el ends here
