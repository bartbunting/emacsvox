;;; emacsvox-ivy-tests.el --- Ivy advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'ivy)
(require 'emacsvox-advice)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-ivy.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-ivy-current-targets-exist ()
  "Every advised Ivy target exists in the installed package."
  (dolist (entry emacsvox-ivy--advice)
    (should (fboundp (car entry)))))

(ert-deftest emacsvox-ivy-advice-is-directly-registered ()
  "Ivy advice uses native advice directly."
  (dolist (entry emacsvox-ivy--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ivy-read-uses-explicit-prompt ()
  "Ivy prompt advice uses its native PROMPT argument."
  (let ((minibuffer-setup-hook nil) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push text events))))
      (emacsvox--advice-ivy-read-before "Choose: " '(a b)))
    (should (equal (nreverse events) '(open-object "Choose: ")))))

(defun emacsvox-ivy-test--read (keys &optional allow-input cue-observer)
  "Run a real Ivy session with KEYS and return its answer, speech and cues."
  (let ((global-map (copy-keymap global-map))
        (ivy-use-selectable-prompt allow-input)
        (ivy-auto-select-single-candidate nil)
        (ivy-history nil)
        (ivy-last (make-ivy-state))
        (minibuffer-setup-hook '(emacsvox-minibuffer-setup-hook))
        (minibuffer-exit-hook '(emacsvox-minibuffer-exit-hook))
        (pre-command-hook nil)
        (post-command-hook nil)
        (emacsvox-minibuffer-dictionary (make-hash-table :test #'equal))
        answer speech cues)
    (cl-letf (((symbol-function 'tts-tracked-playback-completion-p)
               (lambda (&optional _) nil))
              ((symbol-function 'tts-stop) #'ignore)
              ((symbol-function 'tts-speak) (lambda (text) (push text speech)))
              ((symbol-function 'emacsvox-icon)
               (lambda (cue)
                 (when cue-observer (funcall cue-observer cue))
                 (push cue cues)))
              ((symbol-function 'emacsvox-ivy-test--command)
               (lambda ()
                 (interactive)
                 (setq answer
                       (ivy-read "Pick: " '("red" "blue" "green")
                                 :require-match (not allow-input))))))
      (define-key global-map (kbd "C-c i") #'emacsvox-ivy-test--command)
      (save-window-excursion
        (execute-kbd-macro (vconcat (kbd "C-c i") (kbd keys)))))
    (list answer (nreverse speech) (nreverse cues))))

(ert-deftest emacsvox-ivy-accepts-the-announced-choice-without-tracking ()
  "An untracked server must not disrupt Ivy's post-command refresh."
  (pcase-let ((`(,answer ,speech ,_) (emacsvox-ivy-test--read "C-n RET")))
    (should (seq-some (lambda (text) (string-match-p "blue" text)) speech))
    (should (equal answer "blue"))))

(ert-deftest emacsvox-ivy-navigation-presents-each-selection-once ()
  "Keep the prompt, movement cue, candidate identity and index together."
  (let ((ivy-wrap nil))
    (pcase-let ((`(,answer ,speech ,cues)
                 (emacsvox-ivy-test--read "C-n C-n C-n RET")))
      (should (equal answer "green"))
      (should (equal speech '("Pick: " "1 of 3, red" "2 of 3, blue"
                              "3 of 3, green")))
      (should (= (cl-count 'open-object cues) 1))
      (let* ((text (nth 2 speech))
             (plan (emacsvox-aural-concrete-plan-at (string-match "blue" text) text))
             (context (emacsvox-aural-concrete-plan-context plan))
             (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (eq (plist-get context :module) 'ivy))
        (should (eq (plist-get context :occasion) 'navigation))
        (should (eq (plist-get facts :role) 'candidate))
        (should (memq 'focus-entered (plist-get facts :events)))
        (should (equal (plist-get facts :states) '(selected)))
        (should (= (plist-get facts :completion-index) 1))
        (should (= 1 (cl-count 'select-object
                              (emacsvox-aural-concrete-plan-before
                               (emacsvox-aural-concrete-plan-at 0 text))
                              :key #'emacsvox-aural-concrete-action-cue)))
        (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                       (emacsvox-aural-concrete-plan-object-id
                        (emacsvox-aural-concrete-plan-at 0 text))))))))

(ert-deftest emacsvox-ivy-unmatched-exit-keeps-session-open ()
  "An unmatched RET reports the rejected choice and allows correction."
  (pcase-let ((`(,answer ,speech ,cues)
               (emacsvox-ivy-test--read "z RET DEL C-n RET")))
    (should (equal answer "blue"))
    (should (= (cl-count 'close-object cues) 1))
    (should (equal (seq-filter (lambda (s) (string-match-p "No matches" s)) speech)
                   '("No matches" "No matches (match required)")))
    (let* ((plan (emacsvox-aural-concrete-plan-at 0 (caddr speech)))
           (facts (emacsvox-aural-concrete-plan-facts plan)))
      (should (= (plist-get facts :completion-index) -1))
      (should-not (plist-get facts :states)))))

(ert-deftest emacsvox-ivy-selectable-prompt-reports-raw-input ()
  "C-p at the first match can select the input instead of a candidate."
  (pcase-let ((`(,answer ,speech ,_)
               (emacsvox-ivy-test--read "r C-p RET" t)))
    (should (equal answer "r"))
    (let ((text (car (last speech))))
      (should (equal text "Input, r"))
      (let ((facts (emacsvox-aural-concrete-plan-facts
                    (emacsvox-aural-concrete-plan-at 0 text))))
        (should (= (plist-get facts :completion-index) -1))
        (should-not (plist-get facts :states))))))

(ert-deftest emacsvox-ivy-announces-replaced-candidates-before-acceptance ()
  "Ivy can replace its display without running the next command hook."
  (let ((global-map (copy-keymap global-map)))
    (cl-letf (((symbol-function 'emacsvox-ivy-test--replace)
               (lambda ()
                 (interactive)
                 (ivy-update-candidates '("violet" "amber"))
                 (ivy-done))))
      (define-key global-map (kbd "C-c u") #'emacsvox-ivy-test--replace)
      (pcase-let ((`(,answer ,speech ,_) (emacsvox-ivy-test--read "C-c u")))
        (should (equal answer "violet"))
        (should (equal (car (last speech)) "1 of 2, violet"))))))

(ert-deftest emacsvox-ivy-exit-identifies-acceptance-input-and-cancellation ()
  "Distinguish choosing a candidate, accepting input and dismissing Ivy."
  (dolist (case '(("C-n RET" accepted 1)
                  ("r C-p RET" accepted -1)
                  ("r C-M-j" accepted -1)
                  ("C-g" completion-session-closed nil)))
    (pcase-let ((`(,keys ,event ,index) case) (exits nil))
      (emacsvox-ivy-test--read
       keys t
       (lambda (cue)
         (when (eq cue 'close-object)
           (push (list emacsvox-aural-submission-context
                       emacsvox-aural-submission-facts)
                 exits))))
      (should (= (length exits) 1))
      (pcase-let ((`(,context ,facts) (car exits)))
        (should (eq (plist-get context :module) 'ivy))
        (should (eq (plist-get context :occasion) 'state-change))
        (should (eq (plist-get facts :role) 'candidate))
        (should (equal (plist-get facts :events) (list event)))
        (should (equal (plist-get facts :completion-index) index))
        (should (equal (plist-get facts :states)
                       (when (natnump index) '(selected))))))))

(defun emacsvox-ivy-test--marks (keys &optional kind choices)
  "Run KEYS with KIND of action and optional CHOICES in a real Ivy prompt."
  (let* ((global-map (copy-keymap global-map))
         (ivy-minibuffer-map (copy-keymap ivy-minibuffer-map))
         (ivy-inhibit-action (eq kind 'inhibit))
         (ivy-use-selectable-prompt (eq kind 'input)) (ivy-auto-select-single-candidate nil)
         (ivy-history nil) (ivy-last (make-ivy-state)) (ivy-marked-candidates nil)
         (minibuffer-setup-hook
          (list #'emacsvox-minibuffer-setup-hook
                (lambda ()
                  (setq-local emacsvox-use-icons (not (eq kind 'quiet)))
                  ;; Simulate a pause after each key so the next one cannot
                  ;; cancel the navigation we are checking.
                  (add-hook 'post-command-hook
                            (lambda ()
                              (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                            90 t))))
         (minibuffer-exit-hook '(emacsvox-minibuffer-exit-hook))
         (pre-command-hook nil) (post-command-hook nil)
         (emacsvox-minibuffer-dictionary (make-hash-table :test #'equal))
         (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
         (tts-speaker-process (make-pipe-process :name "ivy-marks" :noquery t))
         (tts-notify-process nil) (tts-quiet nil) (tts-program "log-null")
         (emacsvox-play-program nil) (emacsvox-speak-messages nil)
         (emacsvox-use-icons t) (tts-stop-immediately t)
         (emacsvox-aural-presentation-history nil)
         result acted plans wire
         (emacsvox-aural-plan-presented-hook
          (list (lambda (plan) (push plan plans)))))
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'process-send-string)
                   (lambda (process text)
                     (when (eq process tts-speaker-process) (push text wire))))
                  ((symbol-function 'emacsvox-ivy-test--command)
                   (lambda ()
                     (interactive)
                     (setq result
                           (ivy-read
                            "Pick: " (or choices '("red" "blue" "green"))
                            :require-match (not (eq kind 'input))
                            :action (unless (eq kind 'plain) (lambda (s) (push s acted)))
                            :multi-action (when (eq kind 'multi)
                                            (lambda (all) (push all acted))))))))
          (keymap-set global-map "C-c i" #'emacsvox-ivy-test--command)
          (keymap-set ivy-minibuffer-map "C-c m" #'ivy-mark)
          (keymap-set ivy-minibuffer-map "C-c u" #'ivy-unmark)
          (keymap-set ivy-minibuffer-map "C-c b" #'ivy-unmark-backward)
          (save-window-excursion
            (execute-kbd-macro (vconcat (kbd "C-c i") (kbd keys))))
          (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
          (list result (nreverse acted) (nreverse plans) (apply #'concat (nreverse wire))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-ivy-close-identifies-the-actual-action-targets ()
  "Distinguish the highlighted return value from the choices Ivy acts on."
  (dolist (test '(("C-c m RET" nil "blue" ("red") 0 marked)
                  ("C-c m RET" plain "blue" nil 1 selected)
                  ("C-c m RET" inhibit "blue" nil 1 selected)
                  ("C-c m C-c m RET" multi "green" (("red" "blue")) nil marked)
                  ("C-c m g RET" nil "green" ("red") nil marked)
                  ("C-c m g C-M-j" nil "g" ("red") nil marked)
                  ("M-a RET" nil ">red" ("red" "blue" "green") nil marked)
                  ("M-a M-a RET" nil "red" ("red") 0 selected)
                  ("C-c m C-g" nil nil nil nil nil)))
    (pcase-let* ((`(,keys ,kind ,value ,targets ,index ,state) test)
                 (`(,answer ,actions ,plans ,wire) (emacsvox-ivy-test--marks keys kind))
                 (exits (seq-filter
                         (lambda (plan)
                           (eq 'close-object (plist-get
                                              (emacsvox-aural-concrete-plan-context plan)
                                              :legacy-cue)))
                         plans)))
      (ert-info ((format "%s with %s" keys kind))
        (should (equal answer value))
        (should (equal actions targets))
        (should (string-match "close-object" wire))
        (should (length= exits 1))
        (let* ((plan (car exits)) (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (eq 'ivy (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
          (should (memq (if state 'accepted 'completion-session-closed)
                        (plist-get facts :events)))
          (should (equal (plist-get facts :completion-index) index))
          (should (equal (plist-get facts :states) (and state (list state)))))))))

(ert-deftest emacsvox-ivy-navigation-identifies-marked-choices ()
  "Read the candidate and mark total, including marks outside the filter."
  (dolist (test '(("M-a C-n RET" "blue" 1 t 3)
                  ("C-c m C-p RET" "red" 0 t 1)
                  ("C-c m g RET" "green" 0 nil 1)))
    (pcase-let* ((`(,keys ,name ,index ,marked ,total) test)
                 (`(,_ ,_ ,plans ,wire) (emacsvox-ivy-test--marks keys))
                 (plan (car (last (seq-filter
                                   (lambda (item)
                                     (eq (plist-get (emacsvox-aural-concrete-plan-context item)
                                                    :occasion)
                                         'navigation))
                                   plans))))
                 (facts (emacsvox-aural-concrete-plan-facts plan)))
      (ert-info (keys)
        (should (string-match (format "%d of " (1+ index)) wire))
        (should (string-match (if marked (concat "marked " name) name) wire (match-end 0)))
        (should (string-search (format "%d marked" total) wire (match-end 0)))
        (should-not (string-search "greater than" wire))
        (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                       (list 'ivy-candidate index)))
        (should (equal (plist-get facts :completion-index) index))
        (should (memq 'selected (plist-get facts :states)))
        (should (eq marked (not (null (memq 'marked (plist-get facts :states)))))))))
  ;; A candidate can start with the same text as Ivy's mark prefix.
  (let ((ivy-mark-prefix "bl"))
    (pcase-let ((`(,_ ,_ ,_ ,wire) (emacsvox-ivy-test--marks "C-c m RET")))
      (should (string-search "blue" wire))
      (should-not (string-search "marked blue" wire)))))

(ert-deftest emacsvox-ivy-mark-reports-the-change-before-the-destination ()
  "Marking names the affected choice before the newly focused choice."
  (pcase-let* ((`(,_ ,acted ,plans ,wire) (emacsvox-ivy-test--marks "C-c m RET"))
               (change (seq-find
                        (lambda (plan)
                          (memq 'operation-completed
                                (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
                        plans)))
    (should (equal acted '("red")))
    (should (string-match "/mark-object" wire))
    (let ((start (match-end 0)))
      (should-not (string-match-p "/mark-object" wire start))
      (should (string-match "Marked red" wire start))
      (should (string-match "2 of 3" wire (match-end 0)))
      (should (string-match "blue" wire (match-end 0)))
      (should (string-match "1 marked" wire (match-end 0)))
      (should-not (string-match-p "^s$" (substring wire start (match-end 0)))))
    (should (equal (emacsvox-aural-concrete-plan-object-id change) '(ivy-candidate 0)))
    (should (memq 'marked (plist-get (emacsvox-aural-concrete-plan-facts change) :states)))
    (should (eq 'state-change
                (plist-get (emacsvox-aural-concrete-plan-context change) :occasion)))))

(ert-deftest emacsvox-ivy-mark-commands-announce-only-real-changes ()
  "Handle bulk marks, unchanged rows and redraws during backward unmark."
  (pcase-let ((`(,_ ,_ ,_ ,wire) (emacsvox-ivy-test--marks "M-a M-a RET")))
    (should (string-match "/mark-object" wire))
    (should (string-match "3 marked" wire (match-end 0)))
    (should (string-match "/deselect-object" wire (match-end 0)))
    (should (string-match "0 marked" wire (match-end 0)))
    (should-not (string-search "marked red" wire)))
  ;; Red and green trade marks in the filtered list.  The total stays one.
  (pcase-let ((`(,_ ,actions ,_ ,wire) (emacsvox-ivy-test--marks "C-c m r M-a RET")))
    (should (equal actions '("green")))
    (should (string-match "/deselect-object" wire))
    (should (string-match "1 marked" wire (match-end 0))))
  (pcase-let ((`(,_ ,_ ,_ ,wire) (emacsvox-ivy-test--marks "C-c m RET" 'quiet)))
    (should-not (string-search "/mark-object" wire))
    (should (string-match "Marked red" wire))
    (should (string-match "blue" wire (match-end 0))))
  (pcase-let ((`(,_ ,_ ,_ ,wire) (emacsvox-ivy-test--marks "C-c u RET")))
    (should (string-search "blue" wire))
    (should-not (string-match-p (rx (or "/mark-object" "/deselect-object" "Unmarked")) wire)))
  (pcase-let ((`(,_ ,_ ,_ ,wire) (emacsvox-ivy-test--marks "M-a C-c u RET")))
    (should (string-match "/deselect-object" wire))
    (should (string-match "Unmarked red" wire (match-end 0)))
    (should (string-match "marked blue" wire (match-end 0)))
    (should (string-match "2 marked" wire (match-end 0))))
  (pcase-let ((`(,_ ,_ ,_ ,wire) (emacsvox-ivy-test--marks "C-c m C-c b RET")))
    (should (string-match "1 marked" wire))
    (let ((start (match-end 0)))
      (should (string-match "/deselect-object" wire start))
      (should (= 1 (cl-count "s" (split-string (substring wire start (match-end 0)) "\n")
                             :test #'equal)))
      (should (string-match "Unmarked red" wire (match-end 0)))
      (should-not (string-search "red" wire (match-end 0)))))
  (pcase-let ((`(,_ ,_ ,_ ,wire) (emacsvox-ivy-test--marks "C-n C-n C-c m RET")))
    (should (string-match "Marked green" wire))
    (should-not (string-search "green" wire (match-end 0)))))

(ert-deftest emacsvox-ivy-individual-marks-require-a-real-choice ()
  "Reject an empty result or the prompt itself and continue accepting input."
  (dolist (key '("C-c m" "C-c u" "C-c b"))
    (dolist (case '(("z" "DEL C-n" "No matches")
                    ("C-p" "C-n C-n" "Select a candidate first")))
      (pcase-let* ((`(,before ,after ,message) case)
                   (`(,answer ,acted ,plans ,wire)
                    (emacsvox-ivy-test--marks
                     (string-join (list before key after "RET") " ") 'input)))
        (ert-info ((format "%s on %s" key before))
          (should (equal answer "blue"))
          (should (equal acted '("blue")))
          (should (string-match message wire))
          (when (equal before "z") (should (string-match message wire (match-end 0))))
          (should-not (string-match-p (rx (or "/mark-object" "/deselect-object")) wire))
          (should (seq-some
                   (lambda (plan)
                     (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                       (and (memq 'operation-failed (plist-get facts :events))
                            (equal -1 (plist-get facts :completion-index)))))
                   plans)))))))

(ert-deftest emacsvox-ivy-mark-feedback-keeps-protected-names-private ()
  "The changed choice keeps its mask even when Ivy moves away immediately."
  (let* ((private (propertize "PrivateName" 'secret t))
         (out (emacsvox-ivy-test--marks "C-c m RET" nil (list private "blue")))
         (wire (nth 3 out)))
    (should (equal (cadr out) '("PrivateName")))
    (should (string-match "Marked" wire))
    (should (string-match "PrivateName" wire (match-end 0)))
    (should (string-match "blue" wire (match-end 0)))
    (should-not (string-search "PrivateName" (prin1-to-string (nth 2 out))))))

(ert-deftest emacsvox-ivy-graphical-private-buffer-name ()
  "Protect the buffer default, spoken selection, displayed list and inserted name."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let* ((was-active ivy-mode)
         (book (generate-new-buffer "ZebraPrivate: Writer"))
         (source (generate-new-buffer "Overview"))
         (other (generate-new-buffer "Public item"))
         (tts-speaker-process (make-pipe-process :name "ivy-test" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-speak-messages t) (emacsvox-use-icons nil)
         (emacsvox-aural-presentation-history-limit 80)
         (queue (symbol-function 'tts--protocol-queue-text))
         (ivy-last (make-ivy-state)) (ivy-history nil)
         (read-buffer-function nil) (ivy-auto-select-single-candidate nil)
         (ivy-height 12) (ivy-use-virtual-buffers nil))
    (unwind-protect
        (save-window-excursion
          (ivy-mode 1)
          (with-current-buffer book
            (setq-local header-line-format '((:propertize "ZebraPrivate" secret t))))
          (dolist (action '(switch review tab default marked copied copied-marks))
            (ert-info ((symbol-name action))
              (switch-to-buffer book)
              (unless (memq action '(switch marked)) (switch-to-buffer other))
              (switch-to-buffer source)
              (erase-buffer)
              (let ((emacsvox-aural-presentation-history nil)
                    (kill-ring nil) (kill-ring-yank-pointer nil)
                    (interprogram-cut-function nil) (interprogram-paste-function nil)
                    (buffer-name-history nil) (unread-command-events nil)
                    (ivy-mark-prefix "Check ")
                    (ivy-height (if (memq action '(copied copied-marks)) 2 ivy-height))
                    packets result)
                (cl-letf (((symbol-function 'process-send-string) #'ignore)
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text) (push text packets) (funcall queue text))))
                  (pcase action
                    ('default
                     (setq unread-command-events '(13 7))
                     (setq result (read-buffer "Pick: " book t)))
                    (_
                     (execute-kbd-macro
                      (kbd (pcase action
                             ('switch "C-x b RET")
                             ('review "C-x b C-e b RET")
                             ('marked "C-x b M-a C-e b C-g")
                             ('copied "C-x b M-w C-g C-e k C-y C-e b")
                             ('copied-marks "C-x b M-a M-w C-g C-e k C-y C-e b")
                             ('tab "C-x b Z TAB C-e l RET"))))
                     (setq result (buffer-name))))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (should (equal result
                               (buffer-name (pcase action
                                              ('review other)
                                              ((or 'marked 'copied 'copied-marks) source)
                                              (_ book)))))
                (when (memq action '(copied copied-marks))
                  (should (equal (buffer-string) (current-kill 0 t)))
                  (should (member (concat (when (eq action 'copied-marks) ivy-mark-prefix)
                                          (buffer-name book))
                                  (split-string (buffer-string) "\n"))))
                (let ((spoken (apply #'concat (nreverse packets))))
                  (should (string-match-p "[0-9]+ of [0-9]+" spoken))
                  (should (string-search "ZebraPrivate: Writer" spoken))
                  (when (eq action 'review) (should (string-search "Public item" spoken)))
                  (when (eq action 'marked) (should (string-search "Check " spoken))))
                (should-not (string-search "ebraPrivate"
                                           (prin1-to-string emacsvox-aural-presentation-history)))))))
      (unless was-active (ivy-mode -1))
      (delete-process tts-speaker-process)
      (mapc #'kill-buffer (list book other source)))))

(ert-deftest emacsvox-ivy-graphical-private-field ()
  "Keep a marked field private while choosing, completing, copying and reviewing."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let* ((tts-speaker-process (make-pipe-process :name "ivy-test" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-speak-messages t) (emacsvox-use-icons nil)
         (emacsvox-aural-presentation-history-limit 50)
         (queue (symbol-function 'tts--protocol-queue-text))
         (ivy-last (make-ivy-state)) (ivy-history nil)
         (kill-ring nil) (kill-ring-yank-pointer nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (ivy-auto-select-single-candidate nil)
         (completing-read-function #'ivy-completing-read))
    (unwind-protect
        (pcase-dolist
            (`(,kind ,keys ,expected)
             '((secret "C-n RET" "StartSampleFrost")
               (property "TAB C-e l RET" "StartSampleField")
               (invisible "TAB C-e b RET" "StartSampleField")
               (covered "C-n C-g" nil)
               (prefix "C-e b C-M-j" "StartSample")
               (property "M-w RET" "StartSampleField")
               (plain "TAB C-e b RET" "StartSampleField")))
          (ert-info ((format "%s %s" kind keys))
            (let ((emacsvox-aural-presentation-history nil)
                  (unread-command-events nil)
                  packets result reviewed)
              (cl-letf (((symbol-function 'process-send-string) #'ignore)
                        ((symbol-function 'tts--protocol-queue-text)
                         (lambda (text) (push text packets) (funcall queue text))))
                (setq result
                      (minibuffer-with-setup-hook
                          (lambda ()
                            (let ((start (minibuffer-prompt-end)))
                              (pcase kind
                                ('secret
                                 (overlay-put (make-overlay start (point-max) nil nil t) 'secret t))
                                ('prefix (overlay-put (make-overlay start (+ start 5)) 'secret t))
                                ('covered (overlay-put (make-overlay start (point-max) nil nil t)
                                                       'invisible t))
                                ('property
                                 (put-text-property start (point-max)
                                                    'emacsvox-aural--password-source t))
                                ('invisible (put-text-property start (point-max) 'invisible t))))
                            (add-hook 'minibuffer-exit-hook
                                      (lambda ()
                                        (setq reviewed
                                              (emacsvox-aural--feedback-copy
                                               (emacsvox-aural-source-substring
                                                (minibuffer-prompt-end) (point-max)))))
                                      nil t)
                            (setq unread-command-events (append (kbd keys) '(7))))
                        (ignore-error quit
                          (completing-read "Pick: " '("StartSampleField" "StartSampleFrost")
                                           nil nil "StartSample"))))
                (when (equal keys "M-w RET")
                  (should (equal (current-kill 0 t) "StartSampleField\nStartSampleFrost"))
                  (call-interactively #'emacsvox-speak-current-kill))
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
              (should (equal result expected))
              (let ((spoken (apply #'concat (nreverse packets)))
                    (case-fold-search nil))
                (should (string-search "1 of 2" spoken))
                (if (memq kind '(plain invisible))
                    (progn
                      (should (string-search expected spoken))
                      (should (string-search "StartSampleF" reviewed))
                      (should-not (string-search "hidden" spoken)))
                  (should (stringp reviewed))
                  (unless (eq kind 'covered) (should (string-search "StartSample" spoken)))
                  (dolist (trace (list reviewed
                                       (prin1-to-string emacsvox-aural-presentation-history)))
                    (should-not (string-match-p "Start\\|Field\\|Frost" trace))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-ivy-graphical-protected-default ()
  "Match the default across the prompt, displayed candidates, copies and exit."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let* ((tts-speaker-process (make-pipe-process :name "ivy-default" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-speak-messages t) (emacsvox-use-icons nil)
         (emacsvox-aural-presentation-history-limit 50)
         (queue (symbol-function 'tts--protocol-queue-text))
         (ivy-last (make-ivy-state)) (ivy-history nil)
         (kill-ring nil) (kill-ring-yank-pointer nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (ivy-auto-select-single-candidate nil) (ivy-mark-prefix ">")
         (completing-read-function #'ivy-completing-read)
         (value "PrivateText")
         (protected (concat (propertize "Private" 'secret t) "Text")))
    (unwind-protect
        (pcase-dolist
            (`(,source ,keys ,expected)
             '((prompt "C-e b RET" "PrivateText")
               (default "M-w RET" "PrivateText")
               (default "C-p RET" "Another")
               (initial "C-a C-k C-p C-e b RET" "Another")
               (field "C-n C-e b RET" "PrivateTextField")
               (overlay "C-n C-e b RET" "PrivateTextField")
               (default "M-a C-e b RET" ">PrivateText")
               (plain "RET" "PrivateText")))
          (ert-info ((format "%s %s" source keys))
            (let ((emacsvox-aural-presentation-history nil)
                  (unread-command-events nil)
                  packets result reviewed)
              (cl-letf (((symbol-function 'process-send-string) #'ignore)
                        ((symbol-function 'tts--protocol-queue-text)
                         (lambda (text) (push text packets) (funcall queue text))))
                (setq result
                      (minibuffer-with-setup-hook
                          (lambda ()
                            (let ((start (minibuffer-prompt-end)))
                              (pcase source
                                ('field
                                 (put-text-property start (point-max)
                                                    'emacsvox-aural--password-source t))
                                ('overlay
                                 (overlay-put (make-overlay start (point-max)) 'secret t))))
                            (add-hook 'minibuffer-exit-hook
                                      (lambda ()
                                        (setq reviewed
                                              (emacsvox-aural--feedback-copy
                                               (emacsvox-aural-source-substring
                                                (point-min) (point-max)))))
                                      nil t)
                            (setq unread-command-events (append (kbd keys) '(7))))
                        (completing-read
                         (format-prompt "Pick" (if (eq source 'prompt) protected value))
                         (if (memq source '(field overlay))
                             (list value "PrivateTextField")
                           (list "Another" value))
                         nil nil (when (memq source '(initial field overlay)) value) nil
                         (if (memq source '(prompt plain)) value protected))))
                (when (equal keys "M-w RET")
                  (should (equal (current-kill 0 t) "Another\nPrivateText"))
                  (call-interactively #'emacsvox-speak-current-kill))
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
              (should (equal result expected))
              (let ((spoken (apply #'concat (nreverse packets))))
                (should (string-search "2 of 2" spoken))
                (should (string-search "Text" spoken))
                (when (eq source 'initial)
                  (should (string-search "1 of 2, Another" spoken)))
                (when (equal expected "Another")
                  (should (string-search expected spoken)))
                (if (eq source 'plain)
                    (should (string-search expected spoken))
                  (should (string-search "Private" spoken))
                  (dolist (trace (list reviewed
                                       (prin1-to-string emacsvox-aural-presentation-history)))
                    (should-not (string-search "Private" trace))
                    (when (memq source '(field overlay))
                      (should-not (string-search "TextField" trace)))))))))
      (delete-process tts-speaker-process))))

(provide 'emacsvox-ivy-tests)
;;; emacsvox-ivy-tests.el ends here
