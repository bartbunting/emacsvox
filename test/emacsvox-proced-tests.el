;;; emacsvox-proced-tests.el --- Proced advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Proced advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'proced)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-proced.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--proced-advice
  '((proced-mark :around emacsvox--advice-proced-marks-around)
    (proced-unmark :around emacsvox--advice-proced-marks-around)
    (proced-unmark-backward :around emacsvox--advice-proced-marks-around)
    (proced-toggle-marks :around emacsvox--advice-proced-marks-around)
    (proced-mark-all :around emacsvox--advice-proced-marks-around)
    (proced-unmark-all :around emacsvox--advice-proced-marks-around)
    (proced :around emacsvox--advice-proced-around)
    (proced-update :around emacsvox--advice-proced-update-around)
    (proced-sort-pcpu :after emacsvox--advice-proced-sort-pcpu-after)
    (proced-sort-start :after emacsvox--advice-proced-sort-start-after)
    (proced-sort-time :after emacsvox--advice-proced-sort-time-after)
    (proced-sort-interactive
     :after emacsvox--advice-proced-sort-interactive-after)
    (proced-sort-user :after emacsvox--advice-proced-sort-user-after)
    (proced-sort-pmem :after emacsvox--advice-proced-sort-pmem-after)
    (proced-sort-pid :after emacsvox--advice-proced-sort-pid-after))
  "Native advice registrations in the Proced integration.")

(ert-deftest emacsvox-proced-advice-is-directly-registered ()
  "Proced advice uses native advice directly."
  (dolist (entry emacsvox-test--proced-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-proced-update-preserves-result-and-feedback-order ()
  "Interactive update runs once, refreshes caches, then gives feedback."
  (let ((ems--interactive-fn-name 'proced-update)
        events)
    (cl-letf (((symbol-function 'emacsvox-proced-update-fields)
               (lambda () (push 'update-fields events)))
              ((symbol-function 'emacsvox-proced-update-process-cache)
               (lambda () (push 'update-process-cache events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda ()
                 (interactive)
                 (push 'speak-mode-line events))))
      (should
       (eq
        'original-result
        (emacsvox--advice-proced-update-around
         (lambda (&rest _)
           (push (list 'original emacsvox-speak-messages) events)
           'original-result)
         t nil)))
      (should
       (equal
        (nreverse events)
        '((original nil)
          update-fields
          update-process-cache
          (icon open-object)
          speak-mode-line))))))

(ert-deftest emacsvox-proced-update-is-quiet-programmatically ()
  "Programmatic update runs once and refreshes caches without feedback."
  (let ((calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-proced-update-fields)
               (lambda () (push 'update-fields events)))
              ((symbol-function 'emacsvox-proced-update-process-cache)
               (lambda () (push 'update-process-cache events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda ()
                 (interactive)
                 (push 'speak-mode-line events))))
      (should
       (eq
        'original-result
        (emacsvox--advice-proced-update-around
         (lambda (&rest _)
           (cl-incf calls)
           'original-result))))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '(update-fields update-process-cache))))))

(ert-deftest emacsvox-proced-sort-feedback-is-target-aware ()
  "Only the matching interactive sort command produces feedback."
  (let ((ems--interactive-fn-name 'proced-sort-pcpu)
        events)
    (cl-letf (((symbol-function 'emacsvox-proced-speak-this-field)
               (lambda () (push 'speak-field events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-proced-sort-user-after)
      (emacsvox--advice-proced-sort-pcpu-after))
    (should
     (equal
      (nreverse events)
      '(speak-field (icon task-done))))))

(defun emacsvox-proced-test--update (&optional empty)
  "Render the synthetic process list, or an EMPTY list if requested."
  ;; Emacs 30 queries system processes to decide which columns to show.
  (let ((rows (unless empty proced-process-alist)))
    (cl-letf (((symbol-function 'list-system-processes)
               (lambda () (mapcar #'car rows)))
              ((symbol-function 'process-attributes)
               (lambda (pid) (cdr (assq pid rows))))
              ((symbol-function 'proced-process-attributes)
               (lambda (&rest _) rows)))
      (proced-update empty t))))

(defun emacsvox-proced-test--listing (&optional format)
  "Build a Proced listing with synthetic attributes and optional FORMAT."
  (let ((proced-auto-update-interval nil)) (proced-mode))
  (setq-local proced-format (or format '(user pid args))
              proced-filter 'all proced-sort 'pid proced-descend nil
              proced-process-alist
              '((11 (user . "sky") (pid . 11) (comm . "fox") (args . "fox a")
                    (vsize . 100) (ttname . "tty1") (state . "R"))
                (22 (user . "sky") (pid . 22) (comm . "fox") (args . "fox b"))
                (33 (user . "sky") (pid . 33) (comm . "owl") (args . "owl"))))
  (emacsvox-proced-test--update)
  (goto-char (point-min)))

(ert-deftest emacsvox-proced-jump-selects-the-requested-row ()
  "Use the printed process order from any starting row."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (dolist (choice '(("fox b" . 22) ("owl" . 33) ("fox a" . 11)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _)
                   (should (test-completion (car choice) candidates))
                   (car choice))))
        (call-interactively (key-binding "j")))
      (should (equal (proced-pid-at-point) (cdr choice))))))

(ert-deftest emacsvox-proced-stays-on-process-at-either-boundary ()
  "Leave point on the same field when a movement cannot succeed."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (forward-char 3)
    (let ((before (point)))
      (should-error (call-interactively (key-binding "p")) :type 'user-error)
      (should (= (point) before)))
    (call-interactively (key-binding "n"))
    (should (eq (proced-pid-at-point) 22))
    (call-interactively (key-binding "n"))
    (should (eq (proced-pid-at-point) 33))
    (let ((before (point)))
      (should-error (call-interactively (key-binding "n")) :type 'user-error)
      (should (= (point) before)))
    (call-interactively (key-binding "p"))
    (should (eq (proced-pid-at-point) 22))))

(ert-deftest emacsvox-proced-listing-without-args-still-supports-jump ()
  "The displayed format need not include an Args column."
  (with-temp-buffer
    (emacsvox-proced-test--listing '(user pid comm))
    (should-not (member "fox a" emacsvox-proced-process-cache))
    (emacsvox-proced-jump-to-process "owl")
    (should (eq (proced-pid-at-point) 33))))

(ert-deftest emacsvox-proced-empty-list-has-no-jump-target ()
  "Updating an empty result succeeds and never offers a previous row."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (ert-fail "Empty list offered a choice"))))
      (emacsvox-proced-test--update t)
      (should-not emacsvox-proced-process-cache)
      (dolist (key '("j" "n" "p"))
        (should-error (call-interactively (key-binding key)) :type 'user-error)
        (should (bobp))))))

(ert-deftest emacsvox-proced-identical-commands-have-distinct-jump-targets ()
  "Two rows with the same command stay individually addressable."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (setq-local proced-process-alist
                '((10 (user . "a") (pid . 10) (args . "sleep"))
                  (20 (user . "a") (pid . 20) (args . "sleep"))))
    (emacsvox-proced-test--update)
    (let ((choices emacsvox-proced-process-cache))
      (should (= 2 (length choices)))
      (should-not (equal (car choices) (cadr choices)))
      (dolist (pid '(20 10))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt names &rest _)
                     (substring-no-properties
                      (seq-find (lambda (name)
                                  (string-match-p (number-to-string pid) name))
                                names)))))
          (call-interactively (key-binding "j")))
        (should (= (proced-pid-at-point) pid))))))

(ert-deftest emacsvox-proced-does-not-jump-to-replacement-process ()
  "A refresh during completion cannot redirect a jump to another PID."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (let ((buffer (current-buffer)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _)
                   (with-current-buffer buffer
                     (setq-local proced-process-alist
                                 '((11 (user . "sky") (pid . 11) (args . "fox a"))
                                   (44 (user . "sky") (pid . 44) (args . "owl"))))
                     (emacsvox-proced-test--update)
                     (goto-char (point-min)))
                   "owl")))
        (should-error (call-interactively (key-binding "j")) :type 'user-error)
        (should (eq (proced-pid-at-point) 11))))))

(ert-deftest emacsvox-proced-does-not-shadow-literal-command-names ()
  "A command can already contain the PID suffix used for duplicates."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (setq-local proced-process-alist
                '((10 (user . "a") (pid . 10) (args . "sleep"))
                  (20 (user . "a") (pid . 20) (args . "sleep"))
                  (30 (user . "a") (pid . 30) (args . "sleep (PID 20)"))))
    (emacsvox-proced-test--update)
    (emacsvox-proced-jump-to-process "sleep (PID 20)")
    (should (= (proced-pid-at-point) 30))))

(ert-deftest emacsvox-proced-navigation-identifies-the-process-field ()
  "Speak each process once even when its arguments are unavailable."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (setq-local proced-process-alist
                '((11 (user . "a") (pid . 11) (args . "demo"))
                  (22 (user . "b") (pid . 22) (comm . "solo"))
                  (33 (user . "c") (pid . 33))))
    (emacsvox-proced-test--update)
    (goto-char (point-min))
    (let ((emacsvox-speak-messages t)
          (inhibit-message nil)
          speech)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text speech)))
                ((symbol-function 'tts-notify) (lambda (&rest _) (ert-fail "Duplicate"))))
        (call-interactively (key-binding "n"))
        (call-interactively (key-binding "n"))
        (emacsvox-proced-jump-to-process "demo"))
      (should (equal (nreverse (copy-sequence speech))
                     '("Command: solo" "PID: 33" "Args: demo")))
      (let* ((plan (emacsvox-aural-concrete-plan-at 0 (car speech)))
             (context (emacsvox-aural-concrete-plan-context plan))
             (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (eq (plist-get context :module) 'proced))
        (should (eq (plist-get context :occasion) 'navigation))
        (should (eq (plist-get facts :role) 'field))
        (should (eq (plist-get facts :field-kind) 'args))
        (should (memq 'focus-entered (plist-get facts :events)))))))

(ert-deftest emacsvox-proced-inspection-uses-the-whole-row-and-real-attributes ()
  "Read the selected field even on the mark column and preserve its units."
  (with-temp-buffer
    (emacsvox-proced-test--listing '(user pid vsize ttname state args))
    (let ((emacsvox-speak-messages nil)
          (memory (proced-format-memory 100)))
      (should-not (get-text-property (point) 'proced-pid))
      (should (equal (call-interactively (key-binding "a")) "Args: fox a"))
      (should (equal (call-interactively (key-binding ",")) "User: sky"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (should (memq 'pid choices))
                   "pid")))
        (should (equal (call-interactively (key-binding ".")) "PID: 11")))
      (dolist (example (list (cons ?v (concat "VSize: " memory))
                             '(?T . "TTY: tty1") '(?S . "Stat: R")))
        (let ((unread-command-events (list (car example))))
          (should (equal (call-interactively (key-binding ";")) (cdr example)))))
      (goto-char (text-property-any (point-min) (line-end-position)
                                    'proced-key 'vsize))
      (should (equal (call-interactively (key-binding ","))
                     (concat "VSize: " memory))))))

(ert-deftest emacsvox-proced-field-motion-stays-on-the-row ()
  "Tab and backtab read the aligned field exactly once and stop at the ends."
  (with-temp-buffer
    (emacsvox-proced-test--listing '(user pid vsize args))
    (let ((emacsvox-speak-messages t)
          (inhibit-message nil)
          (next (key-binding (kbd "TAB")))
          (prev (key-binding (kbd "<backtab>")))
          speech)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text speech))))
        (call-interactively next)
        (let ((before (point)))
          (should-error (call-interactively prev) :type 'user-error)
          (should (= (point) before)))
        (call-interactively next)
        (should (eq 'pid (get-text-property (point) 'proced-key)))
        (call-interactively next)
        (call-interactively next)
        (let ((before (point)))
          (should-error (call-interactively next) :type 'user-error)
          (should (= (point) before)))
        (call-interactively prev))
      (let ((size (concat "VSize: " (proced-format-memory 100))))
        (should (equal (reverse speech)
                       (list "User: sky" "PID: 11" size "Args: fox a" size))))
      (let* ((plan (emacsvox-aural-concrete-plan-at 0 (car speech)))
             (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (eq (plist-get facts :field-kind) 'vsize))
        (should (memq 'focus-entered (plist-get facts :events)))
        (should (memq 'large-movement
                      (mapcar #'emacsvox-aural-concrete-action-cue
                              (emacsvox-aural-concrete-plan-before plan))))))))

(ert-deftest emacsvox-proced-missing-fields-never-borrow-other-values ()
  "Report missing data and avoid reading another row from the end marker."
  (with-temp-buffer
    (emacsvox-proced-test--listing '(user pid vsize args))
    (forward-line 1)
    (let ((emacsvox-speak-messages t)
          (inhibit-message nil)
          speech)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text speech))))
        (emacsvox-proced-speak-field 'vsize)
        (emacsvox-proced-speak-field 'vsize)
        (goto-char (point-max))
        (dolist (key '("a" "." "," "TAB" "<backtab>"))
          (should-error (call-interactively (key-binding (kbd key))) :type 'user-error)
          (should (eobp))))
      (should (equal speech '("VSize: unavailable" "VSize: unavailable")))
      (let* ((plan (emacsvox-aural-concrete-plan-at 0 (car speech)))
             (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan)
                               :occasion)
                    'inspection))
        (should (equal (plist-get facts :states) '(empty)))))))

(ert-deftest emacsvox-proced-field-motion-handles-multiword-headings ()
  "Space inside a heading does not create a second stop for the same key."
  (with-temp-buffer
    (let ((proced-grammar-alist (copy-tree proced-grammar-alist))
          (emacsvox-speak-messages nil))
      (setf (nth 1 (assq 'user proced-grammar-alist)) "User name")
      (emacsvox-proced-test--listing)
      (call-interactively (key-binding (kbd "TAB")))
      (should (equal (call-interactively (key-binding ",")) "User name: sky"))
      (call-interactively (key-binding (kbd "TAB")))
      (should (equal (call-interactively (key-binding ",")) "PID: 11")))))

(ert-deftest emacsvox-proced-marks-describe-the-rows-actually-changed ()
  "Speak a count or the affected process, including for backward operations."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (let ((emacsvox-speak-messages t) (inhibit-message nil) speech cues)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text speech)))
                ((symbol-function 'emacsvox-icon) (lambda (icon) (push icon cues))))
        (let ((current-prefix-arg 0))
          (call-interactively (key-binding "m")))
        (should-not (memq 'mark-object cues))
        (let ((current-prefix-arg 2))
          (should (= (call-interactively (key-binding "m")) (point))))
        (should (equal (mapcar #'car (proced-marked-processes)) '(11 22)))
        (let ((current-prefix-arg -1))
          (call-interactively (key-binding "u")))
        (should (equal (mapcar #'car (proced-marked-processes)) '(11)))
        (call-interactively (key-binding (kbd "DEL")))
        (call-interactively (key-binding "m"))
        (call-interactively (key-binding "t"))
        (should (equal (mapcar #'car (proced-marked-processes)) '(22 33))))
      (should (equal (reverse speech)
                     '("No marks changed" "Marked 2 processes"
                       "Unmarked fox b" "Unmarked fox a" "Marked fox a"
                       "Marked 2, unmarked 1")))
      (let* ((plan (emacsvox-aural-concrete-plan-at 0 (cadr speech)))
             (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (eq (plist-get facts :field-kind) 'mark))
        (should (equal (plist-get facts :states) '(marked)))
        (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan)
                               :occasion)
                    'state-change))
        (should (memq 'mark-object
                      (mapcar #'emacsvox-aural-concrete-action-cue
                              (emacsvox-aural-concrete-plan-before plan))))))))

(ert-deftest emacsvox-proced-region-marks-keep-the-native-count-once ()
  "A region may include fewer processes than the full listing."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (let ((emacsvox-speak-messages t) (inhibit-message nil)
          (transient-mark-mode t)
          speech)
      (push-mark (line-beginning-position 2) t t)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text speech)))
                ((symbol-function 'tts-notify)
                 (lambda (&rest _) (push 'notification speech))))
        (should (equal (call-interactively (key-binding "M")) "Marked 1 process"))
        (should (equal (mapcar #'car (proced-marked-processes)) '(11)))
        (call-interactively (key-binding "M"))
        (call-interactively (key-binding "U")))
      (should (equal (reverse speech)
                     '("Marked 1 process" "Marked 0 processes" "Unmarked 1 process")))
      (let ((plan (emacsvox-aural-concrete-plan-at 0 (cadr speech))))
        (should-not (plist-get (emacsvox-aural-concrete-plan-facts plan) :states))
        (should-not (memq 'mark-object
                          (mapcar #'emacsvox-aural-concrete-action-cue
                                  (emacsvox-aural-concrete-plan-before plan))))))))

(ert-deftest emacsvox-proced-failed-and-programmatic-marks-are-quiet ()
  "Never claim success before the underlying mark operation has finished."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (let ((emacsvox-speak-messages t) events)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text events)))
                ((symbol-function 'emacsvox-icon) (lambda (cue) (push cue events))))
        (proced-mark)
        (cl-letf (((symbol-function 'proced-insert-mark)
                   (lambda (&rest _) (user-error "Synthetic failure"))))
          (should-error (call-interactively (key-binding "m")) :type 'user-error)))
      (should-not events))))

(ert-deftest emacsvox-proced-jump-does-not-offer-omitted-rows ()
  "Omitting a process updates the jump choices before the next refresh."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (let ((current-prefix-arg 1))
      (should (= 1 (call-interactively (key-binding "o")))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _)
                 (should (equal choices '("fox b" "owl")))
                 "fox b")))
      (call-interactively (key-binding "j")))
    (should (eq (proced-pid-at-point) 22))))

(ert-deftest emacsvox-proced-row-mark-and-jump-use-current-presentation ()
  "Keep private arguments live only and leave masks in place on every route."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-proced-test--listing)
      (let* ((emacsvox-speak-messages t) (inhibit-message nil) (voice-lock-mode t)
             (args (concat "fruit " (propertize "Peach" 'secret t) " Pears "
                           (propertize "Mango" 'personality 'inaudible) " Sage "
                           (propertize "Tart" 'emacsvox-aural--password-source 'concealed-text))))
        (setq-local proced-process-alist (copy-tree proced-process-alist))
        (setf (alist-get 'args (cdr (assq 22 proced-process-alist))) args)
        (emacsvox-proced-test--update)
        (goto-char (point-min))
        ;; These changes follow the last process update.
        (save-excursion
          (search-forward "Pears")
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
          (search-forward "Sage")
          (overlay-put (make-overlay (match-beginning 0) (point)) 'invisible t))
        (let (choice)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt candidates &rest _)
                       (setq choice (cadr candidates))
                       (substring-no-properties choice))))
            (dolist (key '("n" "a" "m" "p" "j"))
              (let ((out (emacsvox-test--command-output (key-binding key))))
                (emacsvox-test--check-live-only out "Peach")
                (emacsvox-test--check-live-only out "Pears")
                (should-not (string-search "Tart" (prin1-to-string out)))
                (should-not (string-search "Mango" (car out)))
                (should-not (string-search "Sage" (car out)))
                (should (string-search "fruit" (nth 2 out)))
                (should-not (string-search "Pears" emacsvox-last-message)))))
          (should (eq (proced-pid-at-point) 22))
          (should-not (string-search "Tart" choice))
          (let ((out (emacsvox-test--command-output (lambda () (interactive) (tts-speak choice)))))
            (emacsvox-test--check-live-only out "Peach")
            (emacsvox-test--check-live-only out "Pears")
            (should-not (string-search "Mango" (car out)))
            ;; A fold in the listing does not collapse the separate choice.
            (should (string-search "Sage" (car out)))))))))

(ert-deftest emacsvox-proced-navigation-works-with-message-speech-off ()
  "Disabling incidental messages leaves explicit row and field reads usable."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (let ((emacsvox-speak-messages nil) (inhibit-message nil))
      (dolist (entry '(("n" "fox b") ("a" "fox b") ("," "sky") ("TAB" "22") ("p" "fox a")))
        (let ((out (emacsvox-test--command-output (key-binding (kbd (car entry))))))
          (should (string-search (cadr entry) (car out)))
          (should (= 1 (length (cadr out))))))
      (let ((wire (car (emacsvox-test--command-output (key-binding "m")))))
        (should (string-search "/mark-object." wire))
        (should-not (string-search "Marked" wire))))))

(ert-deftest emacsvox-proced-jump-checks-start-time-when-pid-is-reused ()
  "A new process may have the same PID and command during completion."
  (with-temp-buffer
    (emacsvox-proced-test--listing)
    (setq-local proced-process-alist (copy-tree proced-process-alist))
    (setf (alist-get 'start (cdr (assq 33 proced-process-alist))) '(10 1 0 0))
    (emacsvox-proced-test--update)
    (goto-char (point-min))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _)
                 (setq-local proced-process-alist (copy-tree proced-process-alist))
                 (setf (alist-get 'start (cdr (assq 33 proced-process-alist))) '(10 2 0 0))
                 (emacsvox-proced-test--update)
                 "owl")))
      (should-error (call-interactively (key-binding "j")) :type 'user-error)
      (should (eq (proced-pid-at-point) 11)))))

(provide 'emacsvox-proced-tests)
;;; emacsvox-proced-tests.el ends here
