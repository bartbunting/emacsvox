;;; emacsvox-terminal-scheduler-tests.el --- Redraws, foreground speech and graphical focus  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-terminal-burst-keeps-one-live-position ()
  "One redraw cannot be live for output and in scrollback for input."
  (with-temp-buffer
    (let ((positions '(t nil t))
          (emacsvox-eat-autospeak t)
          (screen '(:generation 1)))
      (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) #'always)
                ((symbol-function 'emacsvox-terminal--following-live-p)
                 (lambda () (pop positions)))
                ((symbol-function 'emacsvox-terminal--screen-diff)
                 (lambda (&rest _) '(:text-changed t)))
                ((symbol-function 'emacsvox-terminal--schedule-quiescence) #'ignore))
        (emacsvox-terminal--aggregate-screen screen screen nil nil nil nil)
        (should emacsvox-terminal--pending-automatic-p)
        (should emacsvox-terminal--pending-follow-live-p)
        (emacsvox-terminal--aggregate-screen screen screen nil nil nil nil)
        (should-not emacsvox-terminal--pending-automatic-p)
        (should-not emacsvox-terminal--pending-follow-live-p)
        ;; Returning to the live cursor cannot revive the interrupted burst.
        (emacsvox-terminal--aggregate-screen screen screen nil nil nil nil)
        (should-not emacsvox-terminal--pending-automatic-p)
        (should-not emacsvox-terminal--pending-follow-live-p)))))

(ert-deftest emacsvox-eat-screen-observer-coalesces-an-update-burst ()
  "Successive chunks produce one aggregate diff after quiescence."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          delivered
          final-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--screen-quiesced)
                     (lambda (diff snapshot _burst _policy)
                       (push (list diff snapshot) delivered))))
            (eat-term-resize eat-terminal 40 6)
            (eat-term-process-output eat-terminal "prompt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should-not emacsvox-terminal--quiescence-timer)
            (eat-term-process-output eat-terminal "\r\nfirst")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should (timerp emacsvox-terminal--quiescence-timer))
            (eat-term-process-output eat-terminal "\r\nsecond")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (emacsvox-terminal--finish-quiescence
             (current-buffer) emacsvox-terminal--generation
             (1- emacsvox-terminal--update-serial))
            (should-not delivered)
            (should emacsvox-terminal--pending-screen-diff)
            (setq final-timer emacsvox-terminal--quiescence-timer)
            (emacsvox-terminal--finish-quiescence
             (current-buffer) emacsvox-terminal--generation
             emacsvox-terminal--update-serial)
            (should (= (length delivered) 1))
            (let* ((diff (caar delivered))
                   (rows (plist-get diff :row-change)))
              (should (plist-get diff :text-changed))
              (should (equal (plist-get rows :new-rows)
                             '("first" "second"))))
            (should-not emacsvox-terminal--pending-screen-baseline)
            (should-not emacsvox-terminal--pending-screen-diff)
            (should-not emacsvox-terminal--quiescence-timer))
        (when (timerp final-timer) (cancel-timer final-timer))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-follow-live-uses-the-selected-window-point ()
  "Only the selected window's point determines live-follow state."
  (let ((buffer (generate-new-buffer " *emacsvox-eat-follow*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
              (unwind-protect
                  (progn
                    (eat-term-resize eat-terminal 30 4)
                    (eat-term-process-output
                     eat-terminal "one\r\ntwo\r\n$ ")
                    (eat-term-redisplay eat-terminal)
                    (let* ((review-window (selected-window))
                           (live-window (split-window-below))
                           (cursor
                            (eat-term-display-cursor eat-terminal)))
                      (set-window-buffer live-window buffer)
                      (set-window-point review-window (point-min))
                      (set-window-point live-window cursor)
                      (select-window review-window)
                      (should-not (emacsvox-terminal--following-live-p))
                      (select-window live-window)
                      (should (emacsvox-terminal--following-live-p))))
                (when (eat-term-live-p eat-terminal)
                  (eat-term-delete eat-terminal))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-scrollback-suppresses-but-retains-output ()
  "A selected scrollback review retains a change without presenting it."
  (with-temp-buffer
    (let* ((emacsvox-terminal--generation 5)
           (emacsvox-terminal--update-serial 9)
           (emacsvox-terminal--quiescence-timer t)
           (emacsvox-terminal--pending-screen-diff
            '(:text-changed t :row-change
              (:start 0 :old-rows nil :new-rows ("private output"))))
           (emacsvox-terminal--screen-snapshot
            '(:cursor-row 1 :alternate-screen nil))
           presented)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-terminal--following-live-p)
                 (lambda () nil))
                ((symbol-function 'emacsvox-terminal--screen-quiesced)
                 (lambda (&rest _) (setq presented t))))
        (emacsvox-terminal--finish-quiescence
         (current-buffer) emacsvox-terminal--generation
         emacsvox-terminal--update-serial))
      (should-not presented)
      (should (equal emacsvox-terminal--last-screen-diff
                     '(:text-changed t :row-change
                       (:start 0 :old-rows nil
                        :new-rows ("private output"))
                       :user-input nil)))
      (should (eq emacsvox-terminal--last-changed-screen
                  emacsvox-terminal--screen-snapshot))
      (should-not emacsvox-terminal--pending-screen-diff)
      (should-not emacsvox-terminal--quiescence-timer))))

(ert-deftest emacsvox-eat-scrollback-retains-the-latest-status ()
  "A suppressed progress row remains available for later review."
  (with-temp-buffer
    (let ((diff
           '(:text-changed t :user-input nil :size-changed nil
             :alternate-screen-changed nil
             :row-change
             (:start 0 :old-rows ("Progress 10%")
              :new-rows ("Progress 20%"))))
          (snapshot '(:cursor-row 0 :alternate-screen nil)))
      (emacsvox-terminal--retain-screen-change diff snapshot)
      (should (equal emacsvox-terminal--last-status-text "Progress 20%"))
      (should (eq emacsvox-terminal--last-screen-diff diff))
      (should (eq emacsvox-terminal--last-changed-screen snapshot)))))

(ert-deftest emacsvox-eat-mux-no-redraw-check-belongs-to-one-request ()
  "Deliver a cancelled timer after another request with no intervening redraw."
  (with-temp-buffer
    (let ((emacsvox-eat-autospeak t)
          (emacsvox-terminal--alternate-screen-output t)
          calls results)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_delay _repeat callback &rest args)
                   (push (cons callback args) calls)
                   (timer-create)))
                ((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 'emacsvox-terminal--settle-update)
                 (lambda (burst) (push (plist-get burst :window-origin) results))))
        (emacsvox-terminal--mux-await-result '(first))
        (emacsvox-terminal--mux-await-result '(second))
        (should (= 2 (length calls)))
        (apply (caadr calls) (cdadr calls))
        (should-not results)
        (apply (caar calls) (cdar calls))
        (should (equal results '((second))))
        (should-not emacsvox-terminal--quiescence-timer)))))

(ert-deftest emacsvox-eat-reader-follows-a-transient-progress-row ()
  "Confirm completion only for the command that displayed a progress row."
  (let* ((plan (list :operation 'open :track t :timeout 'completion
                     :before '(:kind task :direct t)))
         (reader
          (list 'task :selective t :launch (lambda (_screen _input) plan)
                :track (lambda (_old new _action _now _timeout)
                         (when (member "Running" (plist-get new :rows))
                           ;; A reader cannot change the coordinator's deadline.
                           '(:evidence (:progress-seen t :deadline 0))))
                :resolve (lambda (action screen _now)
                           (cond
                            ((not (member "Done" (plist-get screen :rows))) '(:outcome waiting))
                            ((plist-get action :progress-seen)
                             '(:outcome results :results ((line task-finished "Task finished"))))
                            (t '(:outcome quiet))))))
         (emacsvox-terminal--readers (cons reader emacsvox-terminal--readers)))
    (dolist (started '(t nil))
      (emacsvox-eat-test--replay
       40 6
       (append '("host$ job" (:wait 120) (:speech "host$ job") (:key 13))
               (when started '("\r\nRunning" (:wait 20)))
               (list (if started "\r\e[KDone" "\r\nDone")
                     '(:wait 120) (if started '(:speech "Task finished") '(:speech))
                     '(:sent "\r")))))))

(ert-deftest emacsvox-eat-expired-attachment-cannot-inherit-a-redraw ()
  "An attachment and its replacement on the same frame are distinct."
  (with-temp-buffer
    (let ((endpoint 'first) owner call results)
      (cl-letf (((symbol-function 'emacsvox-frame-speech-endpoint)
                 (lambda (&optional _frame) endpoint))
                ((symbol-function 'emacsvox-frame-speech-call)
                 (lambda (target fn &rest args)
                   (when (eq target endpoint)
                     (let ((old owner))
                       (unwind-protect
                           (progn (setq owner target) (apply fn args))
                         (setq owner old))))))
                ((symbol-function 'run-at-time)
                 (lambda (_delay _repeat callback &rest args)
                   (setq call (cons callback args))
                   (timer-create)))
                ((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 'emacsvox-terminal--settle-update)
                 (lambda (_burst) (push owner results))))
        (emacsvox-terminal--schedule-quiescence)
        (setq endpoint 'second)
        (apply (car call) (cdr call))
        (should-not results)
        (should-not emacsvox-terminal--quiescence-timer)
        (emacsvox-terminal--schedule-quiescence)
        (apply (car call) (cdr call))
        (should (equal results '(second)))
        (emacsvox-terminal--schedule-quiescence)
        (setq endpoint nil)
        (apply (car call) (cdr call))
        (should (equal results '(second)))
        (should-not emacsvox-terminal--quiescence-timer)))))

(ert-deftest emacsvox-eat-screen-observer-has-an-absolute-burst-deadline ()
  "Continuous repaint cannot postpone screen classification indefinitely."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 3)
          (emacsvox-terminal--update-serial 8)
          (emacsvox-terminal--quiescence-started-at 100.0)
          scheduled-delay
          scheduled-arguments)
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional _) 100.23))
                ((symbol-function 'run-at-time)
                 (lambda (delay repeat function &rest arguments)
                   (setq scheduled-delay delay
                         scheduled-arguments
                         (cons repeat (cons function arguments)))
                   'test-timer)))
        (emacsvox-terminal--schedule-quiescence))
      (should (< (abs (- scheduled-delay 0.02)) 0.000001))
      (should-not (car scheduled-arguments))
      (let (settled)
        (cl-letf (((symbol-function 'emacsvox-terminal--settle-update)
                   (lambda (_burst) (setq settled t))))
          (apply (cadr scheduled-arguments) (cddr scheduled-arguments))
          (should settled)
          (should-not emacsvox-terminal--quiescence-timer))))))

(ert-deftest emacsvox-eat-background-deadline-survives-a-program-alert ()
  "A late alert joins the original burst and is counted once on return."
  (with-temp-buffer
    (let ((emacsvox-eat-monitor-background-output t)
          (now 100.0)
          selected calls speech)
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                ((symbol-function 'run-at-time)
                 (lambda (delay _repeat function &rest args)
                   (push (list delay function args) calls)
                   (timer-create)))
                ((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 'emacsvox-terminal--selected-buffer-p) (lambda () selected))
                ((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text &rest _) (push text speech))))
        (emacsvox-terminal--monitor-background-output
         'text #'emacsvox-terminal--present-background-output
         (emacsvox-eat-test--screen "before" 20 3) (emacsvox-eat-test--screen "after" 20 3))
        (setq now 100.23)
        (emacsvox-terminal--program-update 1 '(:state blocked :kind permission))
        (should (= (length calls) 2))
        (should (< (abs (- (caar calls) 0.02)) 0.000001))
        (should-not emacsvox-terminal--program-timer)
        (should-not emacsvox-terminal--quiescence-timer)
        (setq selected t)
        (emacsvox-terminal--report-background-output #'emacsvox-terminal--present-background-output)
        ;; Both timer callbacks can arrive after selection has returned.
        (dolist (call calls) (apply (cadr call) (nth 2 call)))
        (emacsvox-terminal--report-background-output #'emacsvox-terminal--present-background-output)
        (should (equal speech '("One unread terminal output burst")))))))

(ert-deftest emacsvox-eat-screen-observer-is-chunk-boundary-independent ()
  "Split text and escape sequences converge on the same final screen diff."
  (cl-labels
      ((observe-chunks
        (chunks)
        (with-temp-buffer
          (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
            (unwind-protect
                (cl-letf (((symbol-function
                            'emacsvox-terminal--selected-buffer-p)
                           (lambda () t)))
                  (eat-term-resize eat-terminal 40 6)
                  (eat-term-process-output eat-terminal "prompt\r\n")
                  (eat-term-redisplay eat-terminal)
                  (emacsvox-terminal--observe-screen)
                  (dolist (chunk chunks)
                    (eat-term-process-output eat-terminal chunk)
                    (eat-term-redisplay eat-terminal)
                    (emacsvox-terminal--observe-screen))
                  (list
                   (plist-get emacsvox-terminal--screen-snapshot :text)
                   (plist-get emacsvox-terminal--screen-snapshot :rows)
                   (plist-get emacsvox-terminal--screen-snapshot :styles)
                   (plist-get emacsvox-terminal--pending-screen-diff :text-change)
                   (plist-get emacsvox-terminal--pending-screen-diff :row-change)))
              (emacsvox-terminal--cancel-quiescence)
              (when (eat-term-live-p eat-terminal)
                (eat-term-delete eat-terminal)))))))
    (let ((whole (observe-chunks '("\e[1mBold\e[0m\r\nsecond"))))
      (should (equal (nth 1 whole) '("prompt" "Bold" "second")))
      (should (nth 2 whole))
      (should (equal whole
                     (observe-chunks '("\e[1" "mBo" "ld\e[0" "m\r" "\nsec" "ond"))))))) ; codespell:ignore ond

(ert-deftest emacsvox-eat-screen-observer-discards-focus-lost-delivery ()
  "A selected update that loses focus before quiescence stays silent."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (selected-p t)
          delivered
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () selected-p))
                    ((symbol-function 'emacsvox-terminal--screen-quiesced)
                     (lambda (&rest event) (push event delivered))))
            (eat-term-process-output eat-terminal "prompt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (eat-term-process-output eat-terminal "\r\nprivate output")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (setq selected-p nil
                  pending-timer emacsvox-terminal--quiescence-timer)
            (emacsvox-terminal--finish-quiescence
             (current-buffer) emacsvox-terminal--generation
             emacsvox-terminal--update-serial)
            (should-not delivered)
            (should-not emacsvox-terminal--pending-screen-diff)
            (eat-term-process-output eat-terminal "\r\nmore private output")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should emacsvox-terminal--screen-snapshot)
            (should-not emacsvox-terminal--pending-screen-diff)
            (should-not emacsvox-terminal--quiescence-timer))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-observer-classifies-repaint-and-resize ()
  "Real unchanged, resize-only, and reflow updates remain distinguishable."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t)))
            (eat-term-resize eat-terminal 8 4)
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should-not emacsvox-terminal--pending-screen-diff)
            (should-not emacsvox-terminal--quiescence-timer)
            (eat-term-resize eat-terminal 12 4)
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should
             (equal (plist-get emacsvox-terminal--pending-screen-diff :changes)
                    '(size)))
            (emacsvox-terminal--cancel-quiescence)
            (eat-term-resize eat-terminal 8 4)
            (eat-term-process-output eat-terminal "abcdefghijk")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (emacsvox-terminal--cancel-quiescence)
            (eat-term-resize eat-terminal 12 4)
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should
             (equal (plist-get emacsvox-terminal--pending-screen-diff :changes)
                    '(text cursor size))))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-observer-classifies-alternate-transitions ()
  "Real alternate-screen entry and exit retain their semantic boundary."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t)))
            (eat-term-resize eat-terminal 20 4)
            (eat-term-process-output eat-terminal "Main")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (eat-term-process-output eat-terminal "\e[?1049hAlt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should
             (memq
              'alternate-screen
              (plist-get emacsvox-terminal--pending-screen-diff :changes)))
            (should
             (plist-get emacsvox-terminal--screen-snapshot :alternate-screen))
            (emacsvox-terminal--cancel-quiescence)
            (eat-term-process-output eat-terminal "\e[?1049l")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should
             (memq
              'alternate-screen
              (plist-get emacsvox-terminal--pending-screen-diff :changes)))
            (should-not
             (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-observer-reset-starts-a-fresh-baseline ()
  "A real EAT reset cancels pending delivery before observing its new screen."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (emacsvox-terminal--generation 2))
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-speak-line) #'ignore)
                    ((symbol-function 'emacsvox-speak-this-char) #'ignore))
            (eat-term-process-output eat-terminal "prompt")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (eat-term-process-output eat-terminal "\r\npending")
            (eat-term-redisplay eat-terminal)
            (emacsvox-terminal--observe-screen)
            (should (timerp emacsvox-terminal--quiescence-timer))
            (eat-reset)
            (should (= emacsvox-terminal--generation 3))
            (should emacsvox-terminal--screen-snapshot)
            (should
             (= (plist-get emacsvox-terminal--screen-snapshot :generation) 3))
            (should-not emacsvox-terminal--pending-screen-baseline)
            (should-not emacsvox-terminal--pending-screen-diff)
            (should-not emacsvox-terminal--quiescence-timer))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-reset-invalidates-before-terminal-update ()
  "Reset advances its generation before EAT runs the update hook."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (emacsvox-terminal--generation 3)
          (emacsvox-terminal--completion-snapshot '(1 . "~/stale"))
          observed-generation)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-eat-update-hook)
                     (lambda ()
                       (setq observed-generation
                             emacsvox-terminal--generation)))
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts-speak) #'ignore))
            (eat-reset)
            (should (= observed-generation 4))
            (should-not emacsvox-terminal--completion-snapshot))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-reload-invalidates-every-initialized-buffer ()
  "Reload invalidation advances all initialized EAT speech buffers."
  (let ((first (generate-new-buffer " *emacsvox-eat-first*"))
        (second (generate-new-buffer " *emacsvox-eat-second*"))
        (ordinary (generate-new-buffer " *emacsvox-eat-ordinary*")))
    (unwind-protect
        (progn
          (with-current-buffer first
            (emacsvox-terminal--attach emacsvox-eat--adapter)
            (setq-local emacsvox-terminal--generation 2
                        emacsvox-terminal--completion-snapshot '(1 . "first")))
          (with-current-buffer second
            (emacsvox-terminal--attach emacsvox-eat--adapter)
            (setq-local emacsvox-terminal--generation 9
                        emacsvox-terminal--completion-snapshot '(1 . "second")))
          (emacsvox-eat--invalidate-all-buffer-state)
          (with-current-buffer first
            (should (= emacsvox-terminal--generation 3))
            (should-not emacsvox-terminal--completion-snapshot))
          (with-current-buffer second
            (should (= emacsvox-terminal--generation 10))
            (should-not emacsvox-terminal--completion-snapshot))
          (with-current-buffer ordinary
            (should-not
             (local-variable-p 'emacsvox-terminal--generation))))
      (dolist (buffer (list first second ordinary))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacsvox-eat-screen-snapshot-accepts-right-margin-cursor ()
  "Output ending exactly at the right margin still has a readable snapshot."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 40 5)
            (eat-term-process-output eat-terminal (make-string 40 ?x))
            (eat-term-redisplay eat-terminal)
            (should (integerp (eat-term-display-cursor eat-terminal)))
            (let ((screen (emacsvox-terminal--capture-screen)))
              (should (equal (plist-get screen :text) (make-string 40 ?x)))
              (should (= (plist-get screen :cursor-offset) 39)))
            (eat-term-process-output eat-terminal "\r\nnext\r\n")
            (eat-term-redisplay eat-terminal)
            (should (equal (plist-get (emacsvox-terminal--capture-screen) :rows)
                           (list (make-string 40 ?x) "next" ""))))
        (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal))))))

(defun emacsvox-eat-test--focus-frame ()
  "Focus the actual Emacs X window without requiring a window manager."
  (redisplay t)
  (should (= 0 (call-process
                (executable-find "python3") nil nil nil
                (emacsvox-eat-test--helper "eat-focus-window.py")
                (frame-parameter nil 'outer-window-id)))))

(defun emacsvox-eat-test--wait-for-frame-focus (focused)
  "Process real display events until frame focus equals FOCUSED."
  (let ((deadline (+ (float-time) 3)))
    (while (and (< (float-time) deadline)
                (not (eq (frame-focus-state) focused)))
      (sit-for 0.02))
    (eq (frame-focus-state) focused)))

(ert-deftest emacsvox-eat-graphical-same-buffer-different-frame ()
  "A frame change retires a pending result even when the buffer stays selected."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-frame-speech)
  (let* ((first (selected-frame))
         (other (make-frame))
         (worker (make-pipe-process :name "EAT other frame" :noquery t))
         (terminal (generate-new-buffer " *EAT shared display*"))
         call results)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer terminal)
          (set-window-buffer (frame-selected-window other) terminal)
          (emacsvox-frame-speech-attach other worker)
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (_delay _repeat callback &rest args)
                       (setq call (cons callback args))
                       (timer-create)))
                    ((symbol-function 'cancel-timer) #'ignore)
                    ((symbol-function 'emacsvox-terminal--settle-update)
                     (lambda (_burst) (push tts-speaker-process results))))
            (emacsvox-terminal--check-origin)
            (emacsvox-terminal--schedule-quiescence)
            (with-selected-frame other
              (should (eq terminal (current-buffer)))
              (apply (car call) (cdr call))
              (should-not results)
              (should-not emacsvox-terminal--quiescence-timer)
              (emacsvox-terminal--check-origin)
              (emacsvox-terminal--schedule-quiescence)
              (apply (car call) (cdr call))
              (should (equal results (list worker)))
              ;; A stopped worker still has a frame handle until detached.
              (delete-process worker)
              (emacsvox-terminal--schedule-quiescence)
              (apply (car call) (cdr call))
              (should-not emacsvox-terminal--quiescence-timer)
              (should (equal results (list worker))))
            (should (eq first (selected-frame)))))
      (emacsvox-frame-speech-detach other)
      (when (process-live-p worker) (delete-process worker))
      (delete-frame other t)
      (kill-buffer terminal))))

(ert-deftest emacsvox-eat-graphical-output-survives-scrolling ()
  "A real graphical PTY speaks bounded scrolling output in both input modes."
  (skip-unless (display-graphic-p))
  (let ((buffer (generate-new-buffer " *EAT graphical output*"))
        process spoken)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer buffer)
          (emacsvox-eat-test--focus-frame)
          (should (emacsvox-eat-test--wait-for-frame-focus t))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                     (lambda (text &rest _) (push text spoken)))
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-speak-this-char) #'ignore))
            (eat-mode)
            ;; Keep the PTY at its initial size.  A warnings window can
            ;; otherwise scroll the reply off the peer's padded screen.
            (setq-local window-adjust-process-window-size-function #'ignore)
            ;; Fast redraws can confirm several typed characters together.
            ;; Measure the reply independently of that typing feedback.
            (setq-local emacsvox-character-echo nil
                        emacsvox-word-echo nil
                        eat-enable-shell-prompt-annotation nil
                        eat-enable-auto-line-mode nil)
            (eat-exec
             buffer "EAT-output-test" (executable-find "python3") nil
             (list (emacsvox-eat-test--helper "eat-output-peer.py")))
            (setq process (get-buffer-process buffer))
            (set-process-query-on-exit-flag process nil)
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (string-suffix-p
                                         "READY> " (emacsvox-eat-test--screen-text)))))
            (should (emacsvox-eat-test--wait-until
                     process (lambda () (null emacsvox-terminal--quiescence-timer))))
            (dolist (mode '(eat-semi-char-mode eat-line-mode))
              (dolist (command '("pad" "probe" "burst 40" "same 40" "split 20"
                                  "margin" "redraw" "token" "menu"))
                (funcall mode)
                (setq spoken nil)
                (let ((serial emacsvox-terminal--update-serial))
                  (if (eq mode 'eat-line-mode)
                      (progn (goto-char (point-max)) (insert command)
                             (eat-line-send-input))
                    (dolist (char (string-to-list command)) (eat-self-input 1 char))
                    (eat-self-input 1 13))
                  (ert-info ((format "%s waiting for %S" mode command))
                    (should (emacsvox-eat-test--wait-until
                             process
                             (lambda ()
                               (and (> emacsvox-terminal--update-serial serial)
                                    (if (member command '("menu" "token"))
                                        (string-match-p "> Token" (emacsvox-eat-test--screen-text))
                                      (string-match-p
                                       "READY> [\n ]*\\'" (emacsvox-eat-test--screen-text))))) 6))
                    (should (emacsvox-eat-test--wait-until
                             process (lambda () (null emacsvox-terminal--quiescence-timer))))))
                (let ((text (string-join (reverse spoken) "\n")))
                  (cond
                   ((member command '("redraw" "pad")) (should (string-empty-p text)))
                   ((equal command "probe") (should (string-match-p "speech probe" text)))
                   ((member command '("menu" "token"))
                    (should (equal text "How would you like to sign in? Token"))
                    ;; Line mode edits shell input; interactive menus use raw keys.
                    (eat-semi-char-mode)
                    (setq spoken nil)
                    (when (equal command "menu")
                      (eat-self-input 1 'down)
                      (should (emacsvox-eat-test--wait-until
                               process (lambda () (member "Web" spoken)))))
                    (setq spoken nil)
                    (eat-self-input 1 13)
                    (should (emacsvox-eat-test--wait-until
                             process (lambda ()
                                       (string-match-p
                                        (if (equal command "menu") "Selected Web"
                                          "Paste your authentication token:")
                                        (string-join spoken "\n")))))
                    (when (equal command "token")
                      (eat-self-input 1 3)
                      (should (emacsvox-eat-test--wait-until
                               process (lambda () (string-match-p
                                                   "READY> [\n ]*\\'"
                                                   (emacsvox-eat-test--screen-text))))))
                    (should (emacsvox-eat-test--wait-until
                             process (lambda () (null emacsvox-terminal--quiescence-timer)))))
                   ((equal command "margin")
                    (should (string-match-p
                             (make-string (car (eat-term-size eat-terminal)) ?x) text))
                    (should (string-match-p "next" text)))
                   ((equal command "split 20")
                    (should (string-match-p "row-01" text))
                    (should (string-match-p "row-20" text)))
                   (t
                    (let ((rows (if (equal command "same 40")
                                    (make-list 8 "same")
                                  (mapcar (lambda (n) (format "row-%02d" n))
                                          (number-sequence 1 8)))))
                      (should (equal text (concat (string-join rows "\n")
                                                  "\n33 additional lines not spoken"))))))
                  (when (equal command "split 20")
                    (should (string-match-p "READY>" text))))))))
      (when (and process (process-live-p process)) (delete-process process))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (emacsvox-terminal--cancel-quiescence)
          (emacsvox-terminal--clear-output-frontier))
        (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-autospeak-toggle-is-local-and-independent ()
  "Foreground control leaves verbosity, monitoring and explicit reading intact."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let ((emacsvox-eat-verbosity 'verbose)
          (emacsvox-eat-monitor-background-output t)
          spoken)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text &rest _) (push text spoken))))
        (should-not (emacsvox-eat-toggle-autospeak))
        (should-not emacsvox-eat-autospeak)
        (should (eq emacsvox-eat-verbosity 'verbose))
        (should emacsvox-eat-monitor-background-output)
        (with-temp-buffer (should emacsvox-eat-autospeak))
        (emacsvox-terminal--screen-quiesced
         '(:collected-output "unwanted" :output-observed t) '(:cursor-row 0))
        (should-not (member "unwanted" spoken))
        (emacsvox-terminal--submit-review "explicit reading")
        (should (equal (car spoken) "explicit reading"))
        (should (emacsvox-eat-toggle-autospeak 1))
        (should-not (emacsvox-eat-toggle-autospeak 0))))))

(ert-deftest emacsvox-eat-autospeak-cancels-only-local-automatic-deliveries ()
  "Cancellation preserves manual, other-terminal and notification work."
  (with-temp-buffer
    (let ((tts-speaker-process 'main)
          (tts-notify-process 'notifications)
          (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
          (emacsvox-terminal--id 123)
          (emacsvox-terminal--generation 4))
      (dolist (entry (list (list 'main (emacsvox-terminal--delivery-key 'status))
                          (list 'main (emacsvox-terminal--delivery-key 'running-output))
                          (list 'main (emacsvox-terminal--delivery-key 'metadata))
                          (list 'main (emacsvox-terminal--delivery-key 'review-navigation))
                          (list 'main '(terminal status 124 4))
                          (list 'notifications 'other-notification)))
        (puthash entry
                 (emacsvox-aural--make-pending-delivery
                  :owner (car entry) :replacement-key (cadr entry) :sequence 1)
                 emacsvox-aural--pending-deliveries))
      (cl-letf (((symbol-function 'tts-stop)
                 (lambda (&rest _) (ert-fail "Must not stop admitted speech"))))
        (emacsvox-terminal--discard-automatic-feedback))
      (should (= (hash-table-count emacsvox-aural--pending-deliveries) 3))
      (should (gethash '(main (terminal review-navigation 123 4))
                       emacsvox-aural--pending-deliveries))
      (should (gethash '(main (terminal status 124 4)) emacsvox-aural--pending-deliveries))
      (should (gethash '(notifications other-notification)
                       emacsvox-aural--pending-deliveries)))))

(ert-deftest emacsvox-eat-autospeak-dispatch-preserves-other-modes ()
  "C-e C-q changes terminal speech only when the adapter owns the buffer."
  (require 'emacsvox-comint)
  (let (called)
    (cl-letf (((symbol-function 'emacsvox-terminal--submit) #'ignore)
              ((symbol-function 'emacsvox-toggle-comint-autospeak)
               (lambda (&optional _) (interactive) (setq called 'comint)))
              ((symbol-function 'voice-setup-toggle-silence-personality)
               (lambda () (interactive) (setq called 'silence))))
      (dolist (case '((eat-mode . nil) (shell-mode . comint)
                      (vterm-mode . comint) (eshell-mode . silence)
                      (fundamental-mode . silence)))
        (with-temp-buffer
          (setq major-mode (car case) called nil)
          (setq-local emacsvox-eat-autospeak t)
          (when (eq major-mode 'eat-mode)
            (emacsvox-terminal--attach emacsvox-eat--adapter))
          (emacsvox-toggle-inaudible-or-comint-autospeak)
          (should (eq emacsvox-terminal-autospeak (not (eq major-mode 'eat-mode))))
          (should (eq called (cdr case)))))
      (with-temp-buffer
        (let ((major-mode 'eshell-mode)
              (eat-terminal (eat-term-make (current-buffer) (point-min))))
          (unwind-protect
              (progn (emacsvox-terminal--attach emacsvox-eat--adapter)
                     (setq-local emacsvox-terminal-autospeak t)
                     (emacsvox-toggle-inaudible-or-comint-autospeak)
                     (should-not emacsvox-eat-autospeak))
            (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-autospeak-discards-a-burst-across-focus-or-toggle ()
  "Focus loss and off/on cannot replay output collected before the boundary."
  (dolist (boundary '(toggle focus toggle-immediate focus-immediate))
    (with-temp-buffer
      (let ((eat-terminal (emacsvox-eat-test--make-terminal))
            (major-mode 'eat-mode)
            (foreground t)
            spoken)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p)
                       (lambda () foreground))
                      ((symbol-function 'emacsvox-terminal--following-live-p) (lambda () t))
                      ((symbol-function 'emacsvox-terminal--submit)
                       (lambda (text &rest _) (push text spoken))))
              (eat-term-process-output eat-terminal "$ command")
              (eat-term-redisplay eat-terminal)
              (setq-local emacsvox-terminal--generation 1
                          emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
              (emacsvox-terminal--output-input-boundary)
              (eat-term-process-output eat-terminal "\r\nstale\r\n")
              (eat-term-redisplay eat-terminal)
              (emacsvox-terminal--observe-screen)
              (should emacsvox-terminal--pending-automatic-p)
              (setq emacsvox-terminal--pending-prompt "stale ready prompt")
              (if (memq boundary '(toggle toggle-immediate))
                  (progn (emacsvox-eat-toggle-autospeak 0)
                         (emacsvox-eat-toggle-autospeak 1))
                (setq foreground nil)
                (emacsvox-terminal--foreground-context-changed)
                (setq foreground t))
              (setq spoken nil)
              (should-not emacsvox-terminal--pending-prompt)
              ;; New output may beat the old timer after a quick return.
              (when (memq boundary '(toggle focus))
                (emacsvox-eat-test--finish-screen-burst))
              (should-not spoken)
              (eat-term-process-output eat-terminal "fresh\r\n")
              (eat-term-redisplay eat-terminal)
              (emacsvox-terminal--observe-screen)
              (emacsvox-eat-test--finish-screen-burst)
              (ert-info ((format "Return after %s" boundary))
                (should (equal spoken '("fresh")))))
          (emacsvox-terminal--cancel-quiescence)
          (emacsvox-terminal--clear-output-frontier)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-autospeak-resumes-inside-an-unfinished-row ()
  "Recognising status or a question cannot replay an earlier silent prefix."
  (dolist (case '(("Earlier " "20%" "20%")
                  ("? Earlier " "name: " "name: ")
                  ("Earlier " "\r\e[KProgress 20%" "20 percent")
                  ("Earlier " "\rProgress 20%" "20 percent")
                  ("? Earlier " "\r\e[K? Fresh: " "Fresh:")
                  ("Earlier " "\r\nQuestion? " "Question? ")))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (eat-mode)
        (setq-local buffer-read-only nil
                    eat-terminal (eat-term-make (current-buffer) (point-min)))
        (let (speech)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                         (lambda (text &rest _) (push text speech))))
                (emacsvox-eat-test--deliver-queued-output "Ready\r\n")
                (setq speech nil)
                (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p)
                           (lambda () nil)))
                  (emacsvox-terminal--check-foreground)
                  (emacsvox-eat-test--deliver-queued-output (car case)))
                (should-not speech)
                (emacsvox-eat-test--deliver-queued-output (cadr case))
                (ert-info ((format "Resume with %S" case))
                  (should (equal speech (cddr case)))))
            (emacsvox-terminal--clear-transient-state)
            (let ((inhibit-read-only t)) (eat-term-delete eat-terminal))))))))

(ert-deftest emacsvox-eat-autospeak-keeps-delayed-input-out-of-output ()
  "A focus or mute change can occur before a command echo arrives."
  (dolist (boundary '(focus toggle))
    (dolist (hidden '(nil "echo " "echo result\r\n"))
      (with-temp-buffer
        (let ((eat-terminal (emacsvox-eat-test--make-terminal))
              (major-mode 'eat-mode)
              (foreground t)
              spoken)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p)
                         (lambda () foreground))
                        ((symbol-function 'emacsvox-terminal--following-live-p) #'always)
                        ((symbol-function 'emacsvox-terminal--submit)
                         (lambda (text &rest _) (push text spoken))))
                (eat-term-process-output eat-terminal "READY> ")
                (eat-term-redisplay eat-terminal)
                (setq-local emacsvox-terminal--generation 1
                            emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
                (emacsvox-terminal--output-input-boundary)
                (if (eq boundary 'toggle)
                    (emacsvox-eat-toggle-autospeak 0)
                  (setq foreground nil)
                  (emacsvox-terminal--check-foreground))
                (when hidden
                  (eat-term-process-output eat-terminal hidden)
                  (eat-term-redisplay eat-terminal)
                  (emacsvox-terminal--observe-screen)
                  (emacsvox-eat-test--finish-screen-burst))
                (when (eq boundary 'toggle) (emacsvox-eat-toggle-autospeak 1))
                (setq foreground t spoken nil)
                (eat-term-process-output
                 eat-terminal (substring "echo result\r\nresult\r\nREADY> " (length hidden)))
                (eat-term-redisplay eat-terminal)
                (emacsvox-terminal--observe-screen)
                (emacsvox-eat-test--finish-screen-burst)
                (ert-info ((format "%s with %S already echoed" boundary hidden))
                  (should (equal spoken '("result\nREADY> ")))))
            (emacsvox-terminal--clear-transient-state)
            (eat-term-delete eat-terminal)))))))

(defun emacsvox-eat-test--switch-in-place (other)
  "Check a selected window that alternates between the terminal and OTHER."
  (let ((terminal (current-buffer))
        (emacsvox-eat-monitor-background-output t)
        speech)
    (cl-letf (((symbol-function 'emacsvox-terminal--submit)
               (lambda (text &rest _) (push text speech)))
              ((symbol-function 'emacsvox-icon) #'ignore))
      (eat-semi-char-mode)
      (eat-term-set-parameter eat-terminal 'input-function #'ignore)
      (redisplay t)
      (setq speech nil)
      (emacsvox-eat-test--process-chunks '("\r\nold output\r\n"))
      (should emacsvox-terminal--pending-automatic-p)
      (cancel-timer emacsvox-terminal--quiescence-timer)
      (switch-to-buffer other)
      (redisplay t)
      ;; A quick return can make the old response eligible again.
      (with-current-buffer terminal
        (should-not emacsvox-terminal--pending-automatic-p))
      (switch-to-buffer terminal)
      (redisplay t)
      (emacsvox-eat-test--finish-screen-burst)
      (should-not speech)
      (switch-to-buffer other)
      (redisplay t)
      (with-current-buffer terminal
        (emacsvox-eat-test--deliver-queued-output "private background output\r\n")
        (let ((timer emacsvox-terminal--background-output-timer))
          (apply (timer--function timer) (timer--args timer))))
      (should-not speech)
      (switch-to-buffer terminal)
      (redisplay t)
      (should (equal speech '("One unread terminal output burst")))
      (goto-char (eat-term-display-cursor eat-terminal))
      (emacsvox-eat-test--deliver-queued-output "fresh\r\n")
      (should (equal speech '("fresh" "One unread terminal output burst")))
      (let ((emacsvox-eat-monitor-background-output nil))
        (switch-to-buffer other)
        (redisplay t)
        (with-current-buffer terminal
          (emacsvox-eat-test--deliver-queued-output
           "? Earlier question › - Use arrow-keys. Return to submit.\r\n"))
        (switch-to-buffer terminal)
        (goto-char (eat-term-display-cursor eat-terminal))
        (redisplay t)
        (setq speech nil)
        (emacsvox-eat-test--deliver-queued-output "❯   First\r\n    Second\r\n")
        (should (equal speech '("First"))))
      (setq-local emacsvox-eat-autospeak nil)
      (dolist (key '(left tab delete))
        (eat-self-input 1 key)
        (emacsvox-terminal--check-foreground)
        (should (or emacsvox-terminal--recent-navigation-intent
                    emacsvox-terminal--completion-timer emacsvox-terminal--deletion-timer))
        (switch-to-buffer other)
        (redisplay t)
        (with-current-buffer terminal
          (should-not emacsvox-terminal--recent-navigation-intent)
          (should-not emacsvox-terminal--completion-timer)
          (should-not emacsvox-terminal--deletion-timer))
        (switch-to-buffer terminal)
        (redisplay t))
      (setq-local emacsvox-eat-autospeak t)
      (eat-self-input 1 'tab)
      (should emacsvox-terminal--completion-timer)
      (minibuffer-with-setup-hook
          (lambda () (setq unread-command-events (list ?\r)))
        (read-from-minibuffer "Switch focus: "))
      (should-not emacsvox-terminal--completion-timer))))

(ert-deftest emacsvox-eat-graphical-foreground-and-line-draft ()
  "Real selection, external X focus and editable line input govern autospeak."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-comint)
  (let ((buffer (generate-new-buffer " *EAT focus*"))
        (other (generate-new-buffer " *EAT focus other*"))
        (foreign-output (generate-new-buffer " *EAT foreign focus*"))
        foreign spoken)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer buffer)
          (emacsvox-eat-test--focus-frame)
          (should (emacsvox-eat-test--wait-for-frame-focus t))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                     (lambda (text &rest _) (push text spoken))))
            (eat-mode)
            (setq-local eat-terminal (eat-term-make buffer (point-min))
                        buffer-read-only nil)
            (eat-term-resize eat-terminal 60 10)
            (eat-term-process-output eat-terminal "old\r\n$ ")
            (eat-term-redisplay eat-terminal)
            (goto-char (eat-term-display-cursor eat-terminal))
            (setq emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
            (emacsvox-terminal--clear-output-frontier)
            (emacsvox-eat-test--switch-in-place other)
            (dolist (mode '(eat-semi-char-mode eat-line-mode eat-emacs-mode eat-char-mode))
              (funcall mode)
              (should (eq (key-binding (kbd "C-e C-q"))
                          'emacsvox-toggle-inaudible-or-comint-autospeak)))
            (eat-line-mode)
            (goto-char (point-max))
            (insert "unsent draft")
            (should (emacsvox-terminal--automatic-eligible-p))
            (emacsvox-eat-test--deliver-queued-output "\r\nwhile editing\r\n")
            (should (member "while editing" spoken))
            (should (string-suffix-p "unsent draft" (buffer-string)))
            ;; Review disables automatic feedback even in line mode.
            (goto-char (point-min))
            (should-not (emacsvox-terminal--automatic-eligible-p))
            (emacsvox-terminal--check-foreground)
            (goto-char (point-max))
            (should (emacsvox-terminal--automatic-eligible-p))
            (minibuffer-with-setup-hook
                (lambda ()
                  (with-current-buffer buffer
                    (should-not (emacsvox-terminal--foreground-p)))
                  (setq unread-command-events (list ?\r)))
              (read-from-minibuffer "EAT focus test: "))
            (should (emacsvox-terminal--automatic-eligible-p))
            ;; Selecting another window with the same buffer still counts.
            (select-window (split-window-right))
            (set-window-buffer (selected-window) buffer)
            (goto-char (point-max))
            (should (emacsvox-terminal--automatic-eligible-p))
            (switch-to-buffer other)
            (with-current-buffer buffer
              (should-not (emacsvox-terminal--automatic-eligible-p)))
            (switch-to-buffer buffer)
            (goto-char (point-max))
            (setq spoken nil)
            (emacsvox-eat-test--process-chunks '("pending\r\n"))
            (should emacsvox-terminal--pending-automatic-p)
            ;; Keep quiescence pending until the external focus event arrives.
            (cancel-timer emacsvox-terminal--quiescence-timer)
            (setq foreign
                  (start-process
                   "EAT foreign focus" foreign-output (executable-find "python3")
                   (emacsvox-eat-test--helper "eat-focus-window.py")))
            (set-process-query-on-exit-flag foreign nil)
            (should (emacsvox-eat-test--wait-for-frame-focus nil))
            (sit-for 0.1)
            (should (emacsvox-terminal--selected-buffer-p))
            (should-not (emacsvox-terminal--foreground-p))
            (should-not emacsvox-terminal--pending-automatic-p)
            (emacsvox-eat-test--finish-screen-burst)
            (emacsvox-eat-test--deliver-queued-output "away\r\n")
            (should-not spoken)
            (delete-process foreign)
            (emacsvox-eat-test--focus-frame)
            (should (emacsvox-eat-test--wait-for-frame-focus t))
            (should (emacsvox-terminal--automatic-eligible-p))
            (emacsvox-eat-test--deliver-queued-output "back\r\n")
            (should (equal spoken '("back")))))
      (when (and foreign (process-live-p foreign)) (delete-process foreign))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (emacsvox-terminal--clear-transient-state)
          (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal))))
      (mapc #'kill-buffer (list buffer other foreign-output)))))

(provide 'emacsvox-terminal-scheduler-tests)
;;; emacsvox-terminal-scheduler-tests.el ends here
