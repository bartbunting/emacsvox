;;; emacsvox-terminal-output-tests.el --- Speech policy for prompts, status and output  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)
(require 'emacsvox-advice)              ; Interactive line reading.

(defun emacsvox-eat-test--prompt-before-string (face)
  "Return an EAT-shaped margin annotation using public FACE."
  (let ((indicator (propertize "X" 'face (list face 'default))))
    (propertize
     " " 'display (list '(margin left-margin) indicator))))

(ert-deftest emacsvox-eat-output-uses-one-native-bounded-transaction ()
  "Terminal rows use command-output semantics, sanitization, and hard caps."
  (let ((emacsvox-terminal--maximum-output-lines 2)
        (emacsvox-terminal--maximum-output-characters 20)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (push (list content arguments) submissions))))
      (emacsvox-terminal--present-output-rows
       (list (concat "one" (string 1) "unsafe")
             "second line is deliberately long"
             "third")))
    (should (= (length submissions) 1))
    (let ((content (caar submissions))
          (arguments (cadar submissions)))
      (should (equal content
                     "one unsafe\nsecond li … output truncated\n1 additional line not spoken"))
      (should
       (equal
        arguments
        '(:facts
          (:role command-output
           :command-interaction-kind shell
           :events (command-output-received))
          :module terminal
          :occasion continuous
          :compatibility-actions nil))))))

(ert-deftest emacsvox-eat-return-interrupts-main-only ()
  "Return stops main speech and its pending work without touching notifications."
  (with-temp-buffer
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal t)
          (tts-speaker-process 'main)
          (tts-notify-process 'notifications)
          (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
          stopped)
      (dolist (owner '(main notifications))
        (puthash owner (emacsvox-aural--make-pending-delivery
                        :owner owner :sequence 1)
                 emacsvox-aural--pending-deliveries))
      (cl-letf (((symbol-function 'eat-term-live-p) #'identity)
                ((symbol-function 'emacsvox-terminal--foreground-p) (lambda () t))
                ((symbol-function 'tts--interrupt-process)
                 (lambda (owner &rest _) (push owner stopped))))
        (dolist (event '(13 10 return linefeed))
          (emacsvox--advice-eat-self-input-before 1 event))
        (should (equal stopped '(main main main main)))
        (should-not (gethash 'main emacsvox-aural--pending-deliveries))
        (should (gethash 'notifications emacsvox-aural--pending-deliveries))))))

(ert-deftest emacsvox-eat-return-does-not-stop-for-background-or-empty-input ()
  "Background input, absent terminals and zero repeats do not stop speech."
  (with-temp-buffer
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal t) foreground stopped)
      (cl-letf (((symbol-function 'eat-term-live-p) #'identity)
                ((symbol-function 'emacsvox-terminal--foreground-p)
                 (lambda () foreground))
                ((symbol-function 'tts-stop) (lambda (&rest _) (setq stopped t))))
        (emacsvox--advice-eat-self-input-before 1 13)
        (setq foreground t eat-terminal nil)
        (emacsvox--advice-eat-self-input-before 1 13)
        (setq eat-terminal t)
        (emacsvox--advice-eat-self-input-before 0 13)
        (should-not stopped)))))

(ert-deftest emacsvox-eat-line-submit-stops-only-sent-newlines ()
  "Line input interrupts when sending a newline, not when editing scrollback."
  (with-temp-buffer
    (insert "old\ndraft")
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal t) (foreground t) (stops 0))
      (cl-letf (((symbol-function 'eat-term-live-p) #'identity)
                ((symbol-function 'emacsvox-terminal--foreground-p)
                 (lambda () foreground))
                ((symbol-function 'eat-term-end) (lambda (_) 5))
                ((symbol-function 'tts-stop)
                 (lambda (&optional all) (should-not all) (cl-incf stops))))
        (emacsvox--advice-eat-line-send-input-before)
        (should (= stops 1))
        (emacsvox--advice-eat-line-send-input-before t)
        (goto-char 1)
        (emacsvox--advice-eat-line-send-input-before)
        (goto-char (point-max))
        (setq foreground nil)
        (emacsvox--advice-eat-line-send-input-before)
        (should (= stops 1))))))

(ert-deftest emacsvox-eat-ed-return-stops-before-next-line ()
  "Real ed input interrupts the preceding response in both terminal input modes."
  (skip-unless (executable-find "ed"))
  (let ((file (make-temp-file "emacsvox-eat-ed-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "First line for terminal reading.\nSecond line for terminal reading.\n"))
          (dolist (mode '(eat-line-mode eat-semi-char-mode))
            (let ((buffer (generate-new-buffer " *EAT ed submit test*"))
                  process events)
              (unwind-protect
                  (save-window-excursion
                    (switch-to-buffer buffer)
                    (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p)
                               (lambda () t))
                              ((symbol-function 'emacsvox-terminal--following-live-p)
                               (lambda () t))
                              ((symbol-function 'emacsvox-icon) #'ignore)
                              ((symbol-function 'emacsvox-speak-this-char) #'ignore)
                              ((symbol-function 'tts--interrupt-process)
                               (lambda (_owner &rest _) (push 'stop events)))
                              ((symbol-function 'emacsvox-terminal--submit)
                               (lambda (text facts occasion &rest _)
                                 (when (eq (plist-get facts :role) 'command-output)
                                   (should (eq occasion 'continuous))
                                   (push text events)))))
                      (eat-mode)
                      (setq-local eat-enable-shell-prompt-annotation nil
                                  eat-enable-auto-line-mode nil)
                      (eat-exec buffer "EAT-ed-test" (executable-find "sh") nil
                                (list "-c" "printf 'READY> '; exec \"$1\" -s \"$2\""
                                      "ed-test" (executable-find "ed") file))
                      (setq process (get-buffer-process buffer))
                      (set-process-query-on-exit-flag process nil)
                      (should (emacsvox-eat-test--wait-until
                               process (lambda () (string-suffix-p
                                                   "READY> " (emacsvox-eat-test--screen-text)))))
                      (should (emacsvox-eat-test--wait-until
                               process (lambda () (null emacsvox-terminal--quiescence-timer))))
                      (funcall mode)
                      (setq events nil)
                      (if (eq mode 'eat-line-mode)
                          (progn (goto-char (point-max)) (insert "1p")
                                 (eat-line-send-input))
                        (eat-self-input 1 ?1)
                        (eat-self-input 1 ?p)
                        (eat-self-input 1 13))
                      (unless (emacsvox-eat-test--wait-until
                               process
                               (lambda () (member "First line for terminal reading." events)))
                        (ert-fail (list mode events (emacsvox-eat-test--screen-text))))
                      (should (equal (reverse events)
                                     '(stop "First line for terminal reading.")))
                      (setq events nil)
                      (if (eq mode 'eat-line-mode)
                          (eat-line-send-input)
                        (eat-self-input 1 13))
                      (should (emacsvox-eat-test--wait-until
                               process
                               (lambda () (member "Second line for terminal reading." events))))
                      (should (equal (reverse events)
                                     '(stop "Second line for terminal reading.")))))
                (when (process-live-p process) (delete-process process))
                (when (buffer-live-p buffer) (kill-buffer buffer))))))
      (delete-file file))))

(ert-deftest emacsvox-eat-output-suppresses-empty-presentations ()
  "Whitespace-only terminal changes do not submit empty speech."
  (let (submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest arguments) (push arguments submissions))))
      (emacsvox-terminal--present-output-rows '("" "   ")))
    (should-not submissions)))

(ert-deftest emacsvox-eat-terse-suppresses-routine-output-but-retains-it ()
  "Terse terminals retain output and status without automatic speech."
  (with-temp-buffer
    (let* ((emacsvox-eat-verbosity 'terse)
           (output-diff
            '(:text-changed t :size-changed nil
              :alternate-screen-changed nil
              :old-rows ("$ command")
              :new-rows ("$ command" "result" "$ ")
              :row-change
              (:start 1 :old-end 1 :new-end 3 :old-rows nil
               :new-rows ("result" "$ "))))
           (output-snapshot '(:cursor-row 2 :alternate-screen nil))
           (status-diff
            '(:text-changed t :user-input nil :size-changed nil
              :alternate-screen-changed nil
              :row-change
              (:start 0 :old-rows ("Progress 10%")
               :new-rows ("Progress 20%"))))
           (status-snapshot '(:cursor-row 0 :alternate-screen nil))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-terminal--screen-quiesced output-diff output-snapshot)
        (emacsvox-terminal--screen-quiesced status-diff status-snapshot)
        (should-not submissions)
        (should (eq emacsvox-terminal--last-screen-diff status-diff))
        (should (equal emacsvox-terminal--last-status-text "Progress 20%"))
        (setq emacsvox-eat-verbosity 'normal)
        (emacsvox-terminal--screen-quiesced output-diff output-snapshot))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "result")))))

(ert-deftest emacsvox-eat-output-classifier-excludes-the-prompt-row ()
  "Only newly inserted complete main-screen rows before the cursor qualify."
  (let* ((diff
          '(:text-changed t :size-changed nil
            :alternate-screen-changed nil
            :old-rows ("$ command")
            :new-rows ("$ command" "one" "two" "$ ")
            :row-change
            (:start 1 :old-end 1 :new-end 4 :old-rows nil
             :new-rows ("one" "two" "$ "))))
         (snapshot '(:cursor-row 3 :alternate-screen nil)))
    (should
     (equal (emacsvox-terminal--complete-output-rows diff snapshot)
            '("one" "two")))
    (dolist (change '(:size-changed :alternate-screen-changed))
      (let ((changed (copy-tree diff)))
        (setf (plist-get changed change) t)
        (should-not
         (emacsvox-terminal--complete-output-rows changed snapshot))))
    (let ((alternate (copy-tree snapshot)))
      (setf (plist-get alternate :alternate-screen) t)
      (should-not (emacsvox-terminal--complete-output-rows diff alternate)))
    (let ((replacement (copy-tree diff)))
      (setf (plist-get replacement :old-rows) '("old status")
            (plist-get replacement :new-rows) '("new status")
            (plist-get (plist-get replacement :row-change) :start) 0
            (plist-get (plist-get replacement :row-change) :old-rows)
            '("old status")
            (plist-get (plist-get replacement :row-change) :new-rows)
            '("new status")
            (plist-get snapshot :cursor-row) 1)
      (should-not
       (emacsvox-terminal--complete-output-rows replacement snapshot)))))

(ert-deftest emacsvox-eat-output-classifier-skips-final-input-echo ()
  "A final echoed character does not hide output submitted in the same burst."
  (let* ((diff
          '(:text-changed t :user-input (1 100 200.0)
            :size-changed nil :alternate-screen-changed nil
            :old-rows ("earlier" "$ no-such-comman")
            :new-rows
            ("earlier" "$ no-such-command"
             "no-such-command: command not found" "$ ")
            :row-change
            (:start 1 :old-end 2 :new-end 4
             :old-rows ("$ no-such-comman")
             :new-rows
             ("$ no-such-command"
              "no-such-command: command not found" "$ "))))
         (snapshot '(:cursor-row 3 :alternate-screen nil)))
    (should
     (equal
      (emacsvox-terminal--complete-output-rows diff snapshot)
      '("no-such-command: command not found")))
    (setf (plist-get diff :user-input) nil)
    (should-not (emacsvox-terminal--complete-output-rows diff snapshot))
    (setf (plist-get diff :user-input) '(1 100 200.0)
          (car (plist-get (plist-get diff :row-change) :new-rows))
          "$ unrelated repaint")
    (should-not (emacsvox-terminal--complete-output-rows diff snapshot))))

(ert-deftest emacsvox-eat-output-classifier-replaces-empty-placeholder ()
  "Output replacing a trailing empty row does not replay earlier output."
  (let* ((prompt "$ ")
         (old-rows
          (list "" prompt "$ first" "first: command not found"
                "$ second" ""))
         (new-rows
          (list "" prompt "$ first" "first: command not found"
                "$ second" "second: command not found" prompt))
         (diff
          (list
           :text-changed t :user-input nil
           :size-changed nil :alternate-screen-changed nil
           :old-rows old-rows :new-rows new-rows
           :row-change
           (list :start 5 :old-end 6 :new-end 7
                 :old-rows '("")
                 :new-rows
                 (list "second: command not found" prompt))))
         (snapshot '(:cursor-row 6 :alternate-screen nil)))
    ;; The shared empty row is not evidence that the whole screen scrolled.
    (should
     (= (emacsvox-terminal--suffix-prefix-row-overlap old-rows new-rows) 1))
    (should
     (equal
      (emacsvox-terminal--complete-output-rows diff snapshot)
      '("second: command not found")))))

(ert-deftest emacsvox-terminal-output-ignores-incidental-overlap ()
  "An edit at the cursor cannot turn the unchanged prefix into new output."
  (dolist (before '(("" "" "earlier" "host$ texin" "" "")
                    ("repeated" "earlier" "host$ texin" "" "repeated")))
    (let* ((row (cl-position "host$ texin" before :test #'equal))
           (after (copy-sequence before)))
      (setf (nth row after) "host$ texindex ")
      (let ((diff (list :text-changed t :old-rows before :new-rows after
                        :row-change (emacsvox-terminal--row-change before after))))
        (should-not (emacsvox-terminal--complete-output-rows diff (list :cursor-row row))))))
  ;; A wrapped prompt can also change the row immediately above the cursor.
  (let* ((before '("" "host$ tex" "" ""))
         (after '("" "host$ texi" "ndex " ""))
         (diff (list :text-changed t :old-rows before :new-rows after
                     :row-change (emacsvox-terminal--row-change before after))))
    (should-not (emacsvox-terminal--complete-output-rows diff '(:cursor-row 2)))))

(ert-deftest emacsvox-eat-output-row-overlap-is-linear-and-scroll-aware ()
  "Row overlap recognizes the unchanged suffix shifted to the screen top."
  (should
   (= (emacsvox-terminal--suffix-prefix-row-overlap
       '("old" "same" "same" "$ command")
       '("same" "same" "$ command" "output" "$ "))
      3))
  (should
   (= (emacsvox-terminal--suffix-prefix-row-overlap
       '("a" "b") '("different" "rows"))
      0))
  (should
   (= (emacsvox-terminal--suffix-prefix-row-overlap nil '("new")) 0))
  (should
   (= (emacsvox-terminal--suffix-prefix-row-overlap '("old") nil) 0)))

(ert-deftest emacsvox-eat-output-classifier-handles-scroll-without-repetition ()
  "A shifted visible screen presents only rows following its old suffix."
  (let* ((diff
          '(:text-changed t :size-changed nil
            :alternate-screen-changed nil
            :old-rows ("history one" "history two" "$ command")
            :new-rows ("history two" "$ command" "result" "$ ")
            :row-change
            (:start 0 :old-end 3 :new-end 4
             :old-rows ("history one" "history two" "$ command")
             :new-rows ("history two" "$ command" "result" "$ "))))
         (snapshot '(:cursor-row 3 :alternate-screen nil)))
    (should
     (equal (emacsvox-terminal--complete-output-rows diff snapshot)
            '("result")))
    (let ((repaint (copy-tree diff)))
      (setf (plist-get repaint :new-rows)
            '("new heading" "new body" "$ ")
            (plist-get (plist-get repaint :row-change) :new-rows)
            '("new heading" "new body" "$ "))
      (should-not
       (emacsvox-terminal--complete-output-rows repaint snapshot)))))

(ert-deftest emacsvox-eat-status-classifier-is-conservative ()
  "Only recognizable, non-input same-row main-screen updates are status."
  (let* ((diff
          '(:text-changed t :user-input nil :size-changed nil
            :alternate-screen-changed nil
            :row-change
            (:start 0 :old-rows ("Progress 0%")
             :new-rows ("Progress 10%"))))
         (snapshot '(:cursor-row 0 :alternate-screen nil)))
    (should
     (equal (emacsvox-terminal--status-row diff snapshot) "Progress 10%"))
    (dolist (change '(:user-input :size-changed :alternate-screen-changed))
      (let ((changed (copy-tree diff)))
        (setf (plist-get changed change) t)
        (should-not (emacsvox-terminal--status-row changed snapshot))))
    (let ((alternate (copy-tree snapshot)))
      (setf (plist-get alternate :alternate-screen) t)
      (should-not (emacsvox-terminal--status-row diff alternate)))
    (let ((ordinary (copy-tree diff)))
      (setf (plist-get (plist-get ordinary :row-change) :new-rows)
            '("ordinary replacement"))
      (should-not (emacsvox-terminal--status-row ordinary snapshot)))))

(ert-deftest emacsvox-eat-prompt-status-recognizes-only-public-eat-faces ()
  "Nested margin display data maps only EAT's documented prompt faces."
  (dolist
      (case
       '((eat-shell-prompt-annotation-running . running)
         (eat-shell-prompt-annotation-success . success)
         (eat-shell-prompt-annotation-failure . failure)))
    (should
     (eq
      (emacsvox-eat--prompt-status-in-display
       (emacsvox-eat-test--prompt-before-string (car case)))
      (cdr case))))
  (should-not
   (emacsvox-eat--prompt-status-in-display
    (emacsvox-eat-test--prompt-before-string 'error)))
  (should-not
   (emacsvox-eat--prompt-status-in-display
    '((margin left-margin) "untrusted X"))))

(ert-deftest emacsvox-eat-screen-snapshot-captures-public-prompt-overlay ()
  "The latest visible EAT-faced margin overlay becomes data-only status."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          overlay)
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output eat-terminal "$ ")
            (eat-term-redisplay eat-terminal)
            (let ((beginning
                   (marker-position
                    (eat-term-display-beginning eat-terminal))))
              (setq overlay (make-overlay beginning (1+ beginning))))
            (dolist
                (case
                 '((eat-shell-prompt-annotation-running . running)
                   (eat-shell-prompt-annotation-success . success)
                   (eat-shell-prompt-annotation-failure . failure)))
              (overlay-put
               overlay 'before-string
               (emacsvox-eat-test--prompt-before-string (car case)))
              (should
               (eq (plist-get (emacsvox-terminal--capture-screen) :prompt-status)
                   (cdr case))))
            (overlay-put
             overlay 'before-string
             (emacsvox-eat-test--prompt-before-string 'error))
            (should-not
             (plist-get (emacsvox-terminal--capture-screen) :prompt-status))
            (should-not
             (emacsvox-eat--capture-prompt-status
              (marker-position (eat-term-display-beginning eat-terminal))
              (marker-position (eat-term-end eat-terminal))
              (marker-position (eat-term-display-cursor eat-terminal))
              t)))
        (when overlay (delete-overlay overlay))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-diff-classifies-prompt-status-independently ()
  "Prompt annotation changes remain distinct from text and style changes."
  (let* ((old (emacsvox-eat-test--screen "$ " 30 4))
         (new (copy-tree old)))
    (setq old (plist-put old :prompt-status 'success)
          new (plist-put new :prompt-status 'failure))
    (let ((diff (emacsvox-terminal--screen-diff old new)))
      (should (plist-get diff :prompt-status-changed))
      (should (eq (plist-get diff :old-prompt-status) 'success))
      (should (eq (plist-get diff :new-prompt-status) 'failure))
      (should (equal (plist-get diff :changes) '(prompt-status)))
      (should-not (plist-get diff :text-changed))
      (should-not (plist-get diff :style-changed)))
    (setf (plist-get old :prompt-status) 'failure)
    (should (plist-get (emacsvox-terminal--screen-diff old new) :unchanged))))

(ert-deftest emacsvox-eat-prompt-status-policy-retains-all-and-bounds-speech ()
  "Failures are automatic; success requires verbose mode and prior activity."
  (with-temp-buffer
    (let ((snapshot '(:cursor-row 0 :alternate-screen nil))
          submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-terminal--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status success :new-prompt-status failure)
         snapshot)
        (should (equal emacsvox-terminal--last-status-text "Shell command failed"))
        (should (equal (caar submissions) "Shell command failed"))
        (should
         (equal
          (plist-get (cadar submissions) :facts)
          '(:role command-interaction
            :command-interaction-kind shell
            :events (operation-failed))))
        (should (eq (plist-get (cadar submissions) :occasion) 'notification))
        (setq submissions nil)
        (emacsvox-terminal--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status failure :new-prompt-status running)
         snapshot)
        (should (equal emacsvox-terminal--last-status-text "Shell command running"))
        (should-not submissions)
        (emacsvox-terminal--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status running :new-prompt-status success)
         snapshot)
        (should (equal emacsvox-terminal--last-status-text
                       "Shell command succeeded"))
        (should-not submissions)
        (setq emacsvox-eat-verbosity 'verbose)
        (emacsvox-terminal--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status running :new-prompt-status success)
         snapshot)
        (should (equal (caar submissions) "Shell command succeeded"))
        (should
         (equal
          (plist-get (cadar submissions) :facts)
          '(:role command-interaction
            :command-interaction-kind shell
            :events (operation-completed))))
        (setq submissions nil)
        ;; Initial successful prompts do not create startup chatter.
        (emacsvox-terminal--screen-quiesced
         '(:prompt-status-changed t
           :old-prompt-status nil :new-prompt-status success)
         snapshot)
        (should-not submissions)))))

(ert-deftest emacsvox-eat-real-prompt-overlay-failure-follows-observer-path ()
  "A public EAT-faced overlay change yields one semantic failure transaction."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          overlay
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output eat-terminal "$ ")
            (eat-term-redisplay eat-terminal)
            (let ((beginning
                   (marker-position
                    (eat-term-display-beginning eat-terminal))))
              (setq overlay (make-overlay beginning (1+ beginning))))
            (overlay-put
             overlay 'before-string
             (emacsvox-eat-test--prompt-before-string
              'eat-shell-prompt-annotation-success))
            (setq emacsvox-terminal--screen-snapshot
                  (emacsvox-terminal--capture-screen))
            (overlay-put
             overlay 'before-string
             (emacsvox-eat-test--prompt-before-string
              'eat-shell-prompt-annotation-failure))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst)
            (should (equal (mapcar #'car submissions)
                           '("Shell command failed")))
            (should
             (eq (plist-get emacsvox-terminal--screen-snapshot :prompt-status)
                 'failure)))
        (when overlay (delete-overlay overlay))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-application-status-is-retained-but-not-automatic ()
  "Only styled bottom-row application status qualifies for explicit review."
  (let* ((diff
          '(:text-changed t :user-input t :size-changed nil
            :alternate-screen-changed nil
            :row-change
            (:start 1 :old-rows ("NORMAL")
             :new-rows ("-- INSERT --"))))
         (snapshot
          '(:text "alpha\n-- INSERT --"
            :rows ("alpha" "-- INSERT --")
            :styles
            ((6 18
              (:face (:attributes ((:background . "selected")))
               :traits (background-color))))
            :cursor-row 0 :alternate-screen t)))
    (should-not (emacsvox-terminal--status-row diff snapshot))
    (should
     (equal (emacsvox-terminal--application-status-row diff snapshot)
            "-- INSERT --"))
    (should
     (equal (emacsvox-terminal--retained-status-row diff snapshot)
            "-- INSERT --"))
    (let ((unstyled (copy-tree snapshot)))
      (setf (plist-get unstyled :styles) nil)
      (should-not (emacsvox-terminal--application-status-row diff unstyled)))
    (let ((cursor-status (copy-tree snapshot)))
      (setf (plist-get cursor-status :cursor-row) 1)
      (should-not
       (emacsvox-terminal--application-status-row diff cursor-status)))
    (let ((ordinary (copy-tree diff)))
      (setf (plist-get (plist-get ordinary :row-change) :new-rows)
            '("Selected"))
      (should-not (emacsvox-terminal--application-status-row ordinary snapshot)))
    (let ((resized (copy-tree diff)))
      (setf (plist-get resized :size-changed) t)
      (should-not (emacsvox-terminal--application-status-row resized snapshot)))))

(ert-deftest emacsvox-eat-status-is-rate-limited-and-replaceable ()
  "Intermediate progress is throttled while completion remains immediate."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 4)
          (emacsvox-terminal--last-status-spoken-at 0.0)
          (times '(100.0 100.5 100.6))
          submissions)
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional _) (pop times)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-terminal--present-status "Progress 10%")
        (emacsvox-terminal--present-status "Progress 20%")
        (emacsvox-terminal--present-status "Progress 100%"))
      (setq submissions (nreverse submissions))
      (should
       (equal (mapcar #'car submissions)
              '("Progress 10%" "Progress 100%")))
      (should (equal emacsvox-terminal--last-status-text "Progress 100%"))
      (let* ((oldest-arguments (cadr (car submissions)))
             (newest-arguments (cadr (car (last submissions))))
             (oldest-key
              (plist-get oldest-arguments :replacement-key))
             (newest-key
              (plist-get newest-arguments :replacement-key)))
        (should
         (eq (plist-get newest-arguments :delivery-policy) 'replaceable))
        (should (equal oldest-key newest-key))
        (should (equal (butlast newest-key 2) '(terminal status)))
        (should (= (car (last newest-key)) 4))))))

(ert-deftest emacsvox-eat-metadata-is-retained-below-verbose ()
  "Normal and terse terminals retain metadata without announcing it."
  (dolist (verbosity '(terse normal))
    (with-temp-buffer
      (let ((emacsvox-eat-verbosity verbosity)
            submissions)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest arguments) (push arguments submissions))))
          (emacsvox-terminal--screen-quiesced
           '(:title-changed t :cwd-changed t)
           '(:generation 3 :title "Router" :cwd "/srv/config/")))
        (should-not submissions)
        (should
         (equal
          (plist-get emacsvox-terminal--last-metadata-change :generation) 3))
        (should
         (equal
          (plist-get emacsvox-terminal--last-metadata-change :title) "Router"))
        (should
         (equal
          (plist-get emacsvox-terminal--last-metadata-change :cwd)
          "/srv/config/"))))))

(ert-deftest emacsvox-eat-verbose-metadata-is-semantic-and-replaceable ()
  "Verbose terminals announce one bounded title and directory transaction."
  (with-temp-buffer
    (let ((emacsvox-eat-verbosity 'verbose)
          (emacsvox-terminal--generation 4)
          submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-terminal--screen-quiesced
         '(:title-changed t :cwd-changed t)
         '(:generation 4 :title "Router" :cwd "/srv/config/")))
      (should (= (length submissions) 1))
      (let* ((submission (car submissions))
             (arguments (cadr submission))
             (key (plist-get arguments :replacement-key)))
        (should
         (equal
          (car submission)
          "Terminal title: Router\nWorking directory: /srv/config/"))
        (should
         (equal
          (plist-get arguments :facts)
          '(:role command-interaction
            :command-interaction-kind shell
            :events (state-changed))))
        (should (eq (plist-get arguments :occasion) 'state-change))
        (should (eq (plist-get arguments :delivery-policy) 'replaceable))
        (should (equal (butlast key 2) '(terminal metadata)))
        (should (= (car (last key)) 4))))))

(ert-deftest emacsvox-eat-verbose-metadata-is-rate-limited ()
  "Rapid metadata changes retain replaceable speech bandwidth."
  (with-temp-buffer
    (let ((emacsvox-eat-verbosity 'verbose)
          (emacsvox-terminal--generation 2)
          (times '(100.0 100.5 101.1))
          submissions)
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional _) (pop times)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest _)
                   (push content submissions))))
        (dolist (title '("one" "two" "three"))
          (emacsvox-terminal--present-metadata-change
           '(:title-changed t) (list :title title))))
      (should (equal (nreverse submissions)
                     '("Terminal title: one" "Terminal title: three")))
      (should (= emacsvox-terminal--last-metadata-spoken-at 101.1)))))

(ert-deftest emacsvox-eat-real-carriage-return-is-status-not-output ()
  "A real EAT carriage-return rewrite is retained as a status row."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 3)
            (eat-term-process-output eat-terminal "Progress 0%")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-terminal--capture-screen)))
              (eat-term-process-output eat-terminal "\rProgress 10%")
              (eat-term-redisplay eat-terminal)
              (let* ((new (emacsvox-terminal--capture-screen))
                     (diff (emacsvox-terminal--screen-diff old new)))
                (should-not
                 (emacsvox-terminal--complete-output-rows diff new))
                (should
                 (equal (emacsvox-terminal--status-row diff new)
                        "Progress 10%")))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-real-multiline-output-is-one-quiesced-transaction ()
  "A real terminal screen presents complete result rows and omits its prompt."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          submissions
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 40 8)
            (eat-term-process-output eat-terminal "$ command")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (eat-term-process-output
             eat-terminal "\r\none\r\ntwo\r\n$ ")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (setq pending-timer emacsvox-terminal--quiescence-timer)
            (emacsvox-terminal--finish-quiescence
             (current-buffer) emacsvox-terminal--generation
             emacsvox-terminal--update-serial)
            (should (= (length submissions) 1))
            (should (equal (caar submissions) "one\ntwo"))
            (should
             (equal
              (plist-get (cadar submissions) :facts)
              '(:role command-output
                :command-interaction-kind shell
                :events (command-output-received))))
            (should emacsvox-terminal--last-screen-diff)
            (should emacsvox-terminal--last-changed-screen))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-progress-line-syntax ()
  "Recognise a whole meter without consuming explanations or questions."
  (dolist (line '("35%" " Progress: [ 35%] " "35%|███   |" "[===... ] 35%" "Uploading 35.0%"))
    (should (= (plist-get (emacsvox-terminal--read-percentage line) :progress) 35)))
  (dolist (line '("Save 50%" "100% completed" "90% [###..] Resume? " "42% used"
                  "Progress [25%" "25%]" "Progress 50% [###.." "|#####] 27%"
                  "Progress 101%" "0.5% [###] 90%" "9% [lib]" "host$ 20%"))
    (should-not (emacsvox-terminal--read-percentage line))))

(ert-deftest emacsvox-eat-progress-fixture-coalesces-real-rewrites ()
  "Real carriage-return progress is replaceable, throttled, and final-aware."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (now 100.0)
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                    ((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list (substring-no-properties content)
                                   arguments)
                             submissions))))
            (eat-term-resize eat-terminal 24 3)
            (emacsvox-eat-test--deliver-screen eat-terminal "Progress 0%")
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\rProgress 10%")
            (setq now 100.5)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\rProgress 20%")
            (should (equal (emacsvox-terminal--review-status) "20 percent"))
            (setq now 100.6)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\rProgress 100%")
            (should emacsvox-terminal--program-timer)
            (emacsvox-terminal--finish-program)
            (setq submissions (nreverse submissions))
            (should
             (equal (mapcar #'car submissions)
                    '("10 percent" "100 percent")))
            (dolist (submission submissions)
              (should
               (eq (plist-get (cadr submission) :delivery-policy)
                   'replaceable))))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(defun emacsvox-eat-test--prompt-output
    (chunks &optional preference autospeak-off annotations)
  "Return real rendered CHUNKS' output/prompt events and retained prompt.
Each chunk settles separately.  ANNOTATIONS enables EAT's status indicators."
  (with-temp-buffer
    (let ((eat-query-before-killing-running-terminal nil)
          (eat-enable-shell-prompt-annotation annotations)
          (eat-enable-auto-line-mode nil)
          events)
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-eat-autospeak (not autospeak-off))
      (when preference (setq-local emacsvox-eat-prompt-feedback preference))
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () t))
                    ((symbol-function 'emacsvox-terminal--selected-buffer-p) (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p) (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest args) (push (cons text args) events)))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest args) (push (cons 'actions args) events))))
            (eat-term-resize eat-terminal 40 5)
            (eat-term-process-output eat-terminal "$ command")
            (eat-term-redisplay eat-terminal)
            (setq emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
            (emacsvox-terminal--clear-output-frontier)
            (emacsvox-terminal--output-input-boundary)
            (setf (eat-term-parameter eat-terminal 'ui-command-function) #'eat--handle-uic)
            (emacsvox-eat--install-prompt-observer)
            (dolist (chunk chunks)
              (emacsvox-eat-test--deliver-screen eat-terminal chunk))
            (when emacsvox-terminal--program-timer (emacsvox-terminal--finish-program))
            (list :events (nreverse events) :prompt emacsvox-terminal--last-prompt))
        (emacsvox-terminal--clear-transient-state)
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-prompt-status-reports-each-settled-command-once ()
  "Fast command results count even when the running state never settles."
  (let* ((ready "\e]51;e;J\e\\\e]51;e;B\e\\host$ \e]51;e;C\e\\")
         (start "\r\n\e]51;e;G\e\\")
         (failed (concat start "\e]51;e;H;1\e\\" ready))
         (ok (concat start "\e]51;e;H;0\e\\" ready))
         ;; An empty Return and a prompt redraw carry no fresh exit status.
         (chunks (list ready failed failed (concat "\r\n" ready)
                       "\e]51;e;C\e\\" ok ok
                       (concat start "\e]51;e;H;2\e\\") ready)))
    (dolist (level '(terse normal verbose))
      (let* ((emacsvox-eat-verbosity level)
             (events (plist-get (emacsvox-eat-test--prompt-output
                                 chunks 'silent nil t) :events)))
        (should (equal (mapcar #'car events)
                       (append '("Shell command failed" "Shell command failed")
                               (when (eq level 'verbose)
                                 '("Shell command succeeded" "Shell command succeeded"))
                               '("Shell command failed"))))))
    (should-not (plist-get (emacsvox-eat-test--prompt-output chunks 'silent) :events))
    (should-not (plist-get (emacsvox-eat-test--prompt-output chunks 'silent t t) :events))))

(ert-deftest emacsvox-eat-prompt-ready-follows-output ()
  "Read a recognised prompt by default and honour a request for a cue."
  (let ((chunks '("\r\nhello\r\n\e]51;e;B\e\\host$ \e]51;e;C\e\\")))
    (dolist (preference '(nil earcon))
      (let* ((result (emacsvox-eat-test--prompt-output chunks preference))
             (events (plist-get result :events))
             (prompt (cdr (cadr events))))
        (should (equal (mapcar #'car events)
                       (if preference '("hello" actions) '("hello" "host$ "))))
        (should (equal (plist-get result :prompt) "host$ "))
        (when preference (should (eq (plist-get prompt :lane) 'main)))
        (should (equal (plist-get (plist-get prompt :facts) :events)
                       '(command-prompt-ready)))))))

(ert-deftest emacsvox-eat-prompt-split-multiline-and-preferences ()
  "Prompt fragments never leak as output and each ready prompt presents once."
  (dolist (policy '(earcon text silent))
    (let* ((result (emacsvox-eat-test--prompt-output
                    '("\r\n\e]51;e;B\e\\first\r\n"
                      "second$ " "\e]51;e;C\e\\" "\e]51;e;C\e\\") policy))
           (events (plist-get result :events)))
      (should (equal (plist-get result :prompt) "first\nsecond$ "))
      (pcase policy
        ('earcon (should (equal (mapcar #'car events) '(actions))))
        ('text (should (equal (mapcar #'car events) '("first\nsecond$ "))))
        ('silent (should-not events))))))

(ert-deftest emacsvox-eat-prompt-no-newline-questions-remain-output ()
  "Unmarked remote questions and prompts are spoken without fabricating readiness."
  (dolist (policy '(earcon text silent))
    (dolist (text '("Password: " "Continue connecting (yes/no)? " "remote$ "))
      (let* ((result (emacsvox-eat-test--prompt-output
                      (list (concat "\r\n" text)) policy))
             (events (plist-get result :events)))
        (should (equal (mapcar #'car events) (list text)))
        (should (eq (plist-get (plist-get (cdar events) :facts) :role) 'command-output))
        (should-not (plist-get result :prompt))))))

(ert-deftest emacsvox-eat-prompt-partial-output-is-not-repeated-on-newline ()
  "A spoken unfinished row is not replayed when its newline finally arrives."
  (should (equal (mapcar #'car (plist-get
                               (emacsvox-eat-test--prompt-output
                                '("\r\nPassword: " "\r\nnext\r\n")) :events))
                 '("Password: " "next"))))

(ert-deftest emacsvox-eat-prompt-keeps-adjacent-output-and-redacts ()
  "A prompt after non-newline output neither hides that output nor leaks concealment."
  (let* ((result (emacsvox-eat-test--prompt-output
                  '("\r\nanswer\e]51;e;B\e\\host \e[8mSECRET\e[0m$ \e]51;e;C\e\\") 'text))
         (text (format "%S" result)))
    (should (equal (caar (plist-get result :events)) "answer"))
    (should-not (string-match-p "SECRET" text))
    (should (string-match-p "host" text))))

(ert-deftest emacsvox-eat-prompt-autospeak-off-retains-without-announcing ()
  "Disabling autospeak keeps an identified prompt available for explicit reading."
  (let ((result (emacsvox-eat-test--prompt-output
                 '("\r\n\e]51;e;B\e\\host$ \e]51;e;C\e\\") 'text t)))
    (should-not (plist-get result :events))
    (should (equal (plist-get result :prompt) "host$ "))))

(ert-deftest emacsvox-eat-prompt-redraw-versus-new-shell-cycle ()
  "Read the same prompt again only when a new shell cycle starts."
  (let ((result (emacsvox-eat-test--prompt-output
                 '("\r\n\e]51;e;B\e\\host$ \e]51;e;C\e\\"
                   "\r\e]51;e;B\e\\host$ \e]51;e;C\e\\"
                   "\r\e]51;e;J\e\\\e]51;e;B\e\\host$ \e]51;e;C\e\\"))))
    (should (equal (mapcar #'car (plist-get result :events)) '("host$ " "host$ ")))))

(ert-deftest emacsvox-eat-prompt-range-and-content-budgets ()
  "Oversized prompts and many prompt signals cannot grow retained state unboundedly."
  (let* ((long (make-string 3000 ?x))
         (result (emacsvox-eat-test--prompt-output
                  (list (concat "\r\n\e]51;e;B\e\\" long "\e]51;e;C\e\\")) 'text)))
    (should (< (length (plist-get result :prompt)) 1100)))
  (let* ((prompt "\e]51;e;J\e\\\e]51;e;B\e\\host$ \e]51;e;C\e\\\r\n")
         (result (emacsvox-eat-test--prompt-output
                  (list (concat "\r\n" (apply #'concat (make-list 40 prompt)))))))
    (should (equal (mapcar #'car (plist-get result :events)) '("host$ ")))))

(ert-deftest emacsvox-eat-prompt-manual-reading-and-secure-cleanup ()
  "Explicit prompt reading ignores automatic preferences and secure entry erases it."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let ((emacsvox-eat-autospeak nil)
          (emacsvox-eat-prompt-feedback 'silent)
          (emacsvox-terminal--last-prompt "host$ ")
          spoken facts)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text semantic &rest _) (setq spoken text facts semantic))))
        (emacsvox-eat-speak-prompt)
        (should (equal spoken "host$ "))
        (should (emacsvox-aural-normalize-input
                 facts '(:module eat :mode eat-mode :occasion navigation)))
        (emacsvox-terminal--clear-sensitive-screen-state)
        (should-not emacsvox-terminal--last-prompt)
        (emacsvox-eat-speak-prompt)
        (should (equal spoken "No identified terminal prompt is available"))))))

(ert-deftest emacsvox-eat-prompt-status-tail-remains-replaceable ()
  "A non-newline progress rewrite retains its complete replaceable status."
  (let* ((result (emacsvox-eat-test--prompt-output
                  '("\r\nProgress 10%" "\rProgress 100%")))
         (event (cadr (plist-get result :events))))
    (should (equal (car event) "100 percent"))
    (should (eq (plist-get (cdr event) :delivery-policy) 'replaceable))))

(ert-deftest emacsvox-eat-prompt-bash-integration-reads-prompt-after-output ()
  "Actual EAT Bash integration identifies readiness, even without margin annotations."
  (let ((buffer (generate-new-buffer " *EAT prompt integration*")) process events)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest args) (push (cons text args) events)))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest args) (push (cons 'actions args) events)))
                    ((symbol-function 'ding) #'ignore))
            (eat-mode)
            (setq-local eat-enable-shell-prompt-annotation nil
                        eat-enable-auto-line-mode nil)
            (let ((process-environment (cons "INPUTRC=/dev/null" process-environment)))
              (eat-exec buffer "EAT prompt integration" (executable-find "bash") nil
                        '("--noprofile" "--norc" "-i")))
            (setq process (get-buffer-process buffer))
            (set-process-query-on-exit-flag process nil)
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (string-match-p "bash-[^ ]+[$#] "
                                                         (emacsvox-eat-test--screen-text)))))
            (eat-term-send-string
             eat-terminal
             (concat "PS1='EATPROMPT> '; PROMPT_COMMAND=; HISTFILE=/dev/null; source "
                     (shell-quote-argument
                      (expand-file-name "integration/bash"
                                        (file-name-directory (symbol-file 'eat-term-make))))
                     "\n"))
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (equal emacsvox-terminal--last-prompt "EATPROMPT> ")) 5))
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (null emacsvox-terminal--quiescence-timer))))
            (setq events nil)
            (dolist (char (string-to-list "printf result")) (eat-self-input 1 char))
            (eat-self-input 1 'return)
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (assoc "EATPROMPT> " events))))
            (let ((ordered (nreverse events)))
              (should (equal (mapcar #'car ordered) '("result" "EATPROMPT> "))))))
      (emacsvox-eat-test--stop-process process)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-prompt-wide-text-preserves-real-newlines ()
  "Keep intentional breaks when wide glyphs precede a soft wrap."
  (let* ((first (concat "界" (make-string 38 ?a) "more"))
         (result (emacsvox-eat-test--prompt-output
                  (list (concat "\r\n\e]51;e;B\e\\" first "\r\n世")
                        "界> \e]51;e;C\e\\") 'text))
         (expected (concat first "\n世界> ")))
    (should (equal (plist-get result :prompt) expected))
    (should (equal (mapcar #'car (plist-get result :events)) (list expected)))))

(ert-deftest emacsvox-eat-prompt-empty-ready-and-soft-wraps ()
  "An empty prompt can cue readiness; soft wraps do not split spoken words."
  (should (equal (mapcar #'car (plist-get
                               (emacsvox-eat-test--prompt-output
                                '("\r\n\e]51;e;B\e\\\e]51;e;C\e\\") 'earcon) :events))
                 '(actions)))
  (let* ((prompt (make-string 110 ?x))
         (result (emacsvox-eat-test--prompt-output
                  (list (concat "\r\n\e]51;e;B\e\\" prompt "\e]51;e;C\e\\")) 'text)))
    (should (equal (plist-get result :prompt) prompt))
    (should (equal (mapcar #'car (plist-get result :events)) (list prompt)))))

(ert-deftest emacsvox-eat-prompt-output-decision-diagnostics ()
  "Real renderer decisions explain output selection and suppression without text."
  (let (records)
    (cl-letf (((symbol-function 'emacsvox-aural-diagnostic-log-event)
               (lambda (event &rest fields)
                 (when (eq event 'terminal-output-decision) (push fields records)))))
      (let ((result (emacsvox-eat-test--prompt-output
                     '("\r\nvisible \e[8mPRIVATE\e[0m\r\n"))))
        (should (plist-get result :events))
        (should (seq-some (lambda (record)
                            (and (eq (plist-get record :decision) 'presentation-selected)
                                 (eq (plist-get record :reason) 'collected-output)))
                          records)))
      (should-not
       (plist-get (emacsvox-eat-test--prompt-output '("\r\nPRIVATE\r\n") nil t)
                  :events))
      (should (seq-some (lambda (record)
                          (eq (plist-get record :reason) 'collection-ineligible))
                        records))
      (should (seq-some (lambda (record)
                          (eq (plist-get record :reason) 'autospeak-off))
                        records))
      (dolist (record records)
        (should (integerp (plist-get record :generation)))
        (should (integerp (plist-get record :update-serial)))
        (should (= (length record) 10)))
      (should-not (string-match-p "PRIVATE\\|visible" (format "%S" records))))))

(defun emacsvox-eat-test--bar-tones (submission)
  "Return tone names in the prepared SUBMISSION."
  (let (tones)
    (dolist (plan (emacsvox-aural-submission-plans submission))
      (dolist (action (append (emacsvox-aural-concrete-plan-before plan)
                             (emacsvox-aural-concrete-plan-after plan)))
        (when (eq (emacsvox-aural-concrete-action-kind action) 'tone)
          (push (emacsvox-aural-concrete-action-tone action) tones))))
    (nreverse tones)))

(ert-deftest emacsvox-eat-bars-line-reading-preserves-content ()
  "Line reading omits progress bars while preserving source and styles."
  (save-window-excursion
    (with-temp-buffer
      (eat-mode)
      (switch-to-buffer (current-buffer))
      (setq-local line-move-visual nil)
      (let* ((buffer-read-only nil)
             (suffix (propertize "390.8/390.8 kB 13.3 MB/s eta 0:00:00" 'face 'bold))
             (source (concat "Download\n     " (make-string 40 ?━) " " suffix "\n"))
             (original-submit (symbol-function 'emacsvox-aural-submit))
             submissions)
        (insert source)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest args)
                     (let ((submission (apply original-submit args)))
                       (push submission submissions)
                       submission))))
          (let ((ems--interactive-fn-name 'next-line))
            (funcall-interactively #'next-line 1 t)))
        (should (= (line-number-at-pos) 2))
        (should (= (length submissions) 1))
        (let ((content (emacsvox-aural-submission-content (car submissions))))
          (should (equal (string-trim content) suffix))
          (should (eq (get-text-property (string-match "390" content) 'face content) 'bold))
          (should-not (string-match-p "box drawings" (emacsvox-aural--prepare-emoji-text
                                                      (emacsvox-aural-submission-prepared-content
                                                       (car submissions))))))
        (should (equal (buffer-string) source))))))

(ert-deftest emacsvox-eat-bars-output-keeps-one-cue-per-rule ()
  "Automatic output retains figures and separator cues in one transaction."
  (with-temp-buffer
    (eat-mode)
    (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore))
      (let* ((emacsvox-aural-active-scheme 'default)
             (emacsvox-aural-session-rules nil)
             (emacsvox-aural-user-rules nil)
             (emacsvox-aural-buffer-rules nil)
             (submission (emacsvox-terminal--present-output-rows
                          '("╭────────╮" "━━━━━━ 50%" "╰────────╯"))))
        (should (equal (emacsvox-aural-submission-content submission)
                       "separator\n 50%\nseparator"))
        (should (equal (emacsvox-eat-test--bar-tones submission)
                       '(line-separator line-separator)))
        (should (eq (emacsvox-aural-submission-lane submission) 'main))
        (should (eq (emacsvox-aural-submission-delivery-policy submission) 'ordered)))
      (let ((submission (emacsvox-terminal--present-output-rows '("━━━━━━"))))
        (should (equal (emacsvox-eat-test--bar-tones submission) '(line-separator)))))))

(ert-deftest emacsvox-eat-bars-frozen-review-preserves-rows ()
  "Frozen row navigation cues separators without changing the review text."
  (with-temp-buffer
    (emacsvox-eat-review-mode)
    (setq-local emacsvox-terminal-review--snapshot
                '(:rows ("━━━━━━━━" "━━━━ 100%") :cursor-row 0 :styles nil))
    (emacsvox-terminal-review--render 'screen)
    (let ((original (buffer-string))
          (emacsvox-aural-active-scheme 'default))
      (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore))
        (let ((submission (emacsvox-eat-review-speak-current-line)))
          (should (equal (emacsvox-eat-test--bar-tones submission) '(line-separator))))
        (emacsvox-terminal-review--goto-row 1)
        (let ((submission (emacsvox-eat-review-speak-current-line)))
          (should (string-suffix-p "100%" (emacsvox-aural-submission-content submission)))
          (should-not (string-match-p "━" (emacsvox-aural-submission-content submission)))))
      (should (equal (buffer-string) original)))))

(ert-deftest emacsvox-eat-bars-separator-only-reaches-tts ()
  "A separator queues only its tone regardless of Voice Lock."
  (dolist (enabled '(nil t))
    (with-temp-buffer
      (eat-mode)
      (setq-local voice-lock-mode enabled)
      (let (submission runs)
        (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore))
          (setq submission (emacsvox-terminal--present-output-rows '("━━━━━━"))))
        (let ((tts-stop-immediately nil))
          (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
                    ((symbol-function 'tts--protocol-dispatch) #'ignore)
                    ((symbol-function 'emacsvox-aural-queue-concrete-runs)
                     (lambda (queued) (setq runs (append runs queued)))))
            (tts--speak-transaction (emacsvox-aural-submission-prepared-content submission))))
        (should (= (length runs) 1))
        (let ((plan (caar runs)))
          (should-not (emacsvox-aural-concrete-content-speak
                       (emacsvox-aural-concrete-plan-content plan)))
          (should (equal (mapcar #'emacsvox-aural-concrete-action-tone
                                (emacsvox-aural-concrete-plan-before plan))
                         '(line-separator))))))))

(ert-deftest emacsvox-eat-bars-mixed-output-keeps-spoken-content ()
  "Silent separator objects preserve surrounding speech with Voice Lock off."
  (with-temp-buffer
    (eat-mode)
    (setq-local voice-lock-mode nil)
    (let (submission runs)
      (cl-letf (((symbol-function 'emacsvox-aural--call-on-submission-lane) #'ignore))
        (setq submission (emacsvox-terminal--present-output-rows
                          '("━━━━━━" "━━━━━━ 50%" "separator" "━━━━━━"))))
      (let ((tts-stop-immediately nil))
        (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
                  ((symbol-function 'tts--protocol-dispatch) #'ignore)
                  ((symbol-function 'emacsvox-aural-queue-concrete-runs)
                   (lambda (queued) (setq runs (append runs queued)))))
          (tts--speak-transaction (emacsvox-aural-submission-prepared-content submission))))
      (should (equal (emacsvox-eat-test--bar-tones submission)
                     '(line-separator line-separator)))
      (let ((spoken
             (mapconcat
              (lambda (run)
                (if (emacsvox-aural-concrete-content-speak
                     (emacsvox-aural-concrete-plan-content (car run)))
                    (cadr run)
                  ""))
              runs "")))
        (should (equal (split-string spoken) '("50%" "separator")))))))

(ert-deftest emacsvox-eat-bars-separator-cue-respects-mode-scope ()
  "Eat rules use separator feedback at every punctuation level."
  (with-temp-buffer
    (eat-mode)
    (let ((buffer-read-only nil) conditions)
      (insert "━━━━━━━━")
      (dolist (tts-punctuation-mode '(all some none))
        (cl-letf (((symbol-function 'emacsvox-speak--present-line-condition)
                   (lambda (condition &rest _) (push condition conditions))))
          (emacsvox-speak-line-with-speaker (lambda (_) (ert-fail "Unexpected speech")))))
      (should (equal conditions '(separator separator separator)))
      (should (equal (emacsvox-aural-transform-source-text "━") "━"))
      (fundamental-mode)
      (let ((tts-punctuation-mode 'all))
        (should-not (emacsvox-speak--line-condition "━━━━━━━━"))
        (should (equal (emacsvox-aural-transform-source-text "━━━━━━━━") "━━━━━━━━"))))))

(ert-deftest emacsvox-eat-bars-preserve-tables-and-short-runs ()
  "Speech keeps table junctions, isolated symbols, ASCII and adjacent text."
  (dolist (row '("├─────┼─────┤" "│ data │" "━" "━━" "foo━━━bar"
                 "---" "a = b" "← →" "value ━ label" "━━━́"))
    (should (equal-including-properties (emacsvox-terminal--speech-row row) row)))
  (let* ((row (concat "A ━━━ B ═══ C " (propertize "tail" 'face 'italic)))
         (text (emacsvox-terminal--speech-row row)))
    (should (equal text "A  B  C tail"))
    (should (eq (get-text-property (string-match "tail" text) 'face text) 'italic))))

(provide 'emacsvox-terminal-output-tests)
;;; emacsvox-terminal-output-tests.el ends here
