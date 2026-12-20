;;; emacsvox-company-tests.el --- Company advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'company)
(require 'emacsvox-test-speech)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-company.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-company-current-target-contracts ()
  "Use the current Company completion command, not its obsolete alias."
  (should (equal (help-function-arglist 'company-complete-selection t) nil))
  (should
   (equal (help-function-arglist 'company-complete-tooltip-row t) '(number)))
  (should
   (equal
    (help-function-arglist 'company-show-doc-buffer t)
    '(&optional toggle-auto-update))))

(ert-deftest emacsvox-company-advice-is-directly-registered ()
  "Company advice uses native advice directly."
  (dolist (entry emacsvox-company--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(defmacro emacsvox-company-test--with-feedback (events &rest body)
  "Run BODY in a Company buffer, recording feedback in reverse order in EVENTS."
  (declare (indent 1))
  `(with-temp-buffer
     (let ((company-frontends '(emacsvox-company-frontend))
           (company-idle-delay nil)
           (emacsvox-speak-messages t)
           (emacsvox-last-message nil)
           (,events nil))
       (company-mode 1)
       (cl-letf (((symbol-function 'emacsvox-icon)
                  (lambda (icon) (push icon ,events)))
                 ((symbol-function 'emacsvox-aural-submit)
                  (lambda (text &rest options)
                    (dolist (action (plist-get options :compatibility-actions))
                      (push (emacsvox-aural-compatibility-action-value action) ,events))
                    (push (list (plist-get options :occasion) text) ,events))))
         ,@body))))

(ert-deftest emacsvox-company-address-completion-speaks-changes-once ()
  "Filtering an unchanged address stays quiet and acceptance confirms it once."
  (emacsvox-company-test--with-feedback events
    (insert "To: jo")
    (company-begin-with '("jordan@example.invalid" "joseph@example.invalid") 2)
    (company-call-frontends 'post-command)
    (insert "r")
    (let ((this-command 'self-insert-command)) (company-post-command))
    (company-call-frontends 'post-command)
    (should (equal (reverse events) '(open-object (navigation "jordan@example.invalid"))))
    (delete-char -1)
    (let ((this-command 'delete-backward-char)) (company-post-command))
    (company-select-next)
    (company-call-frontends 'post-command)
    (call-interactively #'company-complete-selection)
    (should (equal (buffer-string) "To: joseph@example.invalid"))
    (should-not company-candidates)
    (should (equal (reverse events)
                   '(open-object (navigation "jordan@example.invalid")
                     (navigation "joseph@example.invalid")
                     close-object (state-change "joseph@example.invalid"))))))

(ert-deftest emacsvox-company-filtering-changes-the-first-match ()
  "A different candidate in the same row is announced once."
  (emacsvox-company-test--with-feedback events
    (insert "jo")
    (company-begin-with '("jordan" "joseph") 2)
    (company-call-frontends 'post-command)
    (insert "s")
    (let ((this-command 'self-insert-command)) (company-post-command))
    (company-call-frontends 'post-command)
    (company-abort)
    (should (equal (reverse events)
                   '(open-object (navigation "jordan") (navigation "joseph"))))))

(ert-deftest emacsvox-company-no-selection-and-cancel ()
  "Unselected and cancelled lists have no acceptance feedback."
  (emacsvox-company-test--with-feedback events
    (let ((company-selection-default nil))
      (dotimes (_ 2)
        (company-begin-with '("alpha" "beta"))
        (company-call-frontends 'post-command)
        (call-interactively #'company-complete-selection)
        (should-not company-selection)
        (company-set-selection 0)
        (company-call-frontends 'post-command)
        (company-abort)))
    (should (equal (buffer-string) ""))
    (should (equal (reverse events)
                   '(open-object (navigation "alpha") open-object (navigation "alpha"))))))

(ert-deftest emacsvox-company-numbered-row-confirms-the-inserted-line ()
  "A numbered selection reads the line once even if a different row had focus."
  (emacsvox-company-test--with-feedback events
    (insert "To: ")
    (company-begin-with '("alpha" "beta"))
    (let ((last-command-event ?2))
      (call-interactively #'company-complete-tooltip-row))
    (should (equal (buffer-string) "To: beta"))
    (should (equal (reverse events) '(close-object (state-change "To: beta"))))))

(ert-deftest emacsvox-company-metadata-retains-annotation ()
  "The visible echo preserves literal text and metadata without a second cue."
  (emacsvox-company-test--with-feedback events
    (let ((company-selection 0)
          (company-candidates '("50%"))
          echoed)
      (cl-letf (((symbol-function 'company-fetch-metadata) (lambda () "metadata"))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (should-not emacsvox-speak-messages)
                   (setq echoed (apply #'format fmt args)))))
        (emacsvox-company-speak-this)
        (should (equal events '((navigation "50% metadata"))))
        (let ((spoken (cadar events)))
          (should (equal-including-properties echoed spoken))
          (should-not (get-text-property 0 'personality spoken))
          (should (eq (get-text-property 4 'personality spoken) 'voice-annotate)))
        (let ((emacsvox-speak-messages nil))
          (setq echoed nil events nil)
          (emacsvox-company-speak-this)
          (should (equal echoed "50% metadata"))
          (should-not events))
        (let ((ems--message-filter "metadata"))
          (emacsvox-company-speak-this)
          (should-not events))))))

(ert-deftest emacsvox-company-reads-the-displayed-documentation-once ()
  "Company may return a buffer and position, or generate new text on each call."
  (dolist (kind '(visible private missing no-list))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert (if (eq kind 'private) (propertize "Te" 'secret ?*) "Te")) ; codespell:ignore te
        (let* ((company--electric-saved-window-configuration nil)
               (company-auto-update-doc nil)
               (company-selection 1)
               (company-candidates (unless (eq kind 'no-list) '("Team" "Test")))
               (doc (generate-new-buffer " *Company Example*"))
               (calls 0)
               (company-backend
                (lambda (what &rest args)
                  (when (eq what 'doc-buffer)
                    (cl-incf calls)
                    (should (equal (car args) "Test"))
                    (unless (eq kind 'missing)
                      (with-current-buffer doc
                        (erase-buffer)
                        (insert (format "Example %d" calls)))
                      (cons doc 4)))))
               (current-prefix-arg '(4))
               spoken)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest options)
                           (push (list text (plist-get options :module)
                                       (plist-get options :occasion)
                                       (plist-get (plist-get options :facts)
                                                  :completion-index))
                                 spoken)))
                        ((symbol-function 'tts-speak)
                         (lambda (text) (push text spoken))))
                (if (eq kind 'missing)
                    (should-error (call-interactively #'company-show-doc-buffer)
                                  :type 'user-error)
                  (call-interactively #'company-show-doc-buffer))
                (should company-auto-update-doc)
                (should (= calls (if (eq kind 'no-list) 0 1)))
                (when (memq kind '(visible private))
                  (should (get-buffer-window doc)))
                (if (eq kind 'visible)
                    (should (equal spoken '(("Example 1" company inspection 1))))
                  (should-not spoken)))
            (kill-buffer doc)))))))

(ert-deftest emacsvox-company-acceptance-retains-index-after-list-cleanup ()
  "Use the accepted index once and keep it out of the next cancelled list."
  (emacsvox-company-test--with-feedback events
    (let (reports)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args)
                   (push (list text (plist-get args :facts)) reports))))
        (company-begin-with '("jordan" "joseph"))
        (company-call-frontends 'post-command)
        (company-select-next)
        (company-call-frontends 'post-command)
        (call-interactively #'company-complete-selection)
        (should-not company-candidates)
        (should (equal (buffer-string) "joseph"))
        (insert " ")
        (company-begin-with '("alpha" "beta"))
        (company-call-frontends 'post-command)
        (company-abort))
      (should
       (equal (nreverse reports)
              '(("jordan" (:role candidate :events (focus-entered)
                          :states (selected) :completion-index 0))
                ("joseph" (:role candidate :events (focus-entered)
                          :states (selected) :completion-index 1))
                ("joseph" (:role candidate :events (accepted)
                          :states (selected) :completion-index 1))
                ("alpha" (:role candidate :events (focus-entered)
                         :states (selected) :completion-index 0))))))))

(ert-deftest emacsvox-company-keeps-hidden-completions-out-of-speech-and-messages ()
  "Company can select and accept a private value without announcing it."
  (require 'eww)
  (dolist (kind '(password secret hidden plain))
    (emacsvox-company-test--with-feedback events
      (eww-form-text
       `(input ((type . ,(if (eq kind 'password) "password" "text"))
                (value . "Mango") (size . "20"))))
      (goto-char (+ (point-min) 5))
      (when (memq kind '(secret hidden))
        (overlay-put (make-overlay (point-min) (point-max))
                     (if (eq kind 'secret) 'secret 'invisible) t))
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (&rest args) (push (apply #'format-message args) messages))))
          (company-begin-with '("MangoSample" "MangoSimple") 5)
          (company-call-frontends 'post-command)
          (company-select-next)
          (company-call-frontends 'post-command)
          (if (memq kind '(password secret))
              (should (eq emacsvox-company--last-selection 'closed))
            (should (equal (car events) '(navigation "MangoSimple")))
            (setq events nil messages nil emacsvox-last-message nil))
          (call-interactively #'company-complete-selection))
        (should (equal (buffer-substring-no-properties (point-min) (point))
                       "MangoSimple"))
        (if (eq kind 'plain)
            (should (equal (car events) '(state-change "MangoSimple")))
          (should-not
           (string-search "Mango" (prin1-to-string
                                   (list events messages emacsvox-last-message)))))))))

(ert-deftest emacsvox-company-acceptance-keeps-the-choices-mute-on-reused-input ()
  "Keep a muted choice silent even where it overlaps a voiced prefix."
  (with-temp-buffer
    (setq-local voice-lock-mode t)
    (insert (propertize "ap" 'personality 'voice-animate))
    (let ((company-frontends '(emacsvox-company-frontend))
          (company-idle-delay nil) (company-selection-default 0))
      (company-mode 1)
      (company-begin-with (list (propertize "apple" 'personality 'inaudible) "apricot") 2)
      (let ((accepted (emacsvox-test--command-output #'company-complete-selection))
            (review (emacsvox-test--command-output #'emacsvox-speak-line)))
        (should (equal (buffer-string) "apple"))
        (should-not (text-property-not-all 1 6 'personality 'inaudible))
        (dolist (result (list accepted review))
          (should-not (string-search "ap" (car result))))))))

(defun emacsvox-test--company-keys (keys choices &optional quiet)
  "Open Company on the text before point and execute KEYS against CHOICES.
With QUIET, disable message speech.  Capture the real post-command update."
  (let ((company-frontends '(company-pseudo-tooltip-frontend emacsvox-company-frontend))
        (company-idle-delay nil) (company-selection-default 0)
        (emacsvox-speak-messages (not quiet)) (emacsvox-last-message nil))
    (use-local-map (make-sparse-keymap))
    (local-set-key [f8] #'company-select-next)
    (local-set-key [f9] (lambda () (interactive) (company-begin-with choices (1- (point)))))
    (local-set-key [f6] #'emacsvox-speak-line)
    (company-mode 1)
    (unwind-protect
        (mapcar (lambda (key)
                  (emacsvox-test--command-output
                   (lambda () (interactive) (execute-kbd-macro (kbd key)))))
                (cons "<f9>" keys))
      (when company-candidates (company-abort))
      (company-mode -1))))

(ert-deftest emacsvox-company-shared-tab-reads-the-input-then-cycles ()
  "Say what the first Tab inserted.  Only the second Tab changes rows."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "a")
      (let* ((steps (emacsvox-test--company-keys '("TAB" "TAB" "RET") '("apple" "apricot")))
             (expansion (nth 1 steps)) (navigation (nth 2 steps))
             (plan (car (nth 1 expansion)))
             (facts (and plan (emacsvox-aural-concrete-plan-facts plan))))
        (should (equal "apricot" (buffer-string)))
        (should (equal 1 (length (nth 1 expansion))))
        (should (eq 'company (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
        (should (equal '(completion-input-updated) (plist-get facts :events)))
        (should-not (plist-get facts :completion-index))
        (should (string-search "/complete." (car expansion)))
        (should (string-search "ap" (car expansion)))
        (should (string-search "2 choices" (car expansion)))
        (should-not (string-match-p "apple\\|apricot" (car expansion)))
        (should (string-search "apricot" (car navigation)))
        (should-not (string-search "/complete." (car navigation)))))))

(ert-deftest emacsvox-company-single-tab-confirms-like-return ()
  "Report the sole choice when Tab accepts it, including a masked word."
  (save-window-excursion
    (dolist (key '("TAB" "RET"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "ap")
        (let* ((word (concat "ap" (propertize "ricot" 'secret t)))
               (steps (emacsvox-test--company-keys (list key) (list word)))
               (accepted (cadr steps))
               (plans (nth 1 accepted))
               (facts (emacsvox-aural-concrete-plan-facts (car plans))))
          (should (equal word (buffer-string)))
          (should (= 1 (length plans)))
          (should (equal '(accepted) (plist-get facts :events)))
          (should (eq 0 (plist-get facts :completion-index)))
          (should (string-search "/close-object." (car accepted)))
          (should (string-search "hidden password" (car accepted)))
          (should-not (string-search "ricot" (prin1-to-string accepted))))))))

(ert-deftest emacsvox-company-repeats-only-deliberate-navigation ()
  "An unchanged row is still worth reading when you try to move."
  (save-window-excursion
    (let ((company-selection-wrap-around nil))
      (dolist (quiet '(nil t))
        (dolist (single '(nil t))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "ap")
            (let* ((words (if single '("apple") '("apple" "apricot")))
                   (keys (if single '("<f8>" "<f8>" "<f6>")
                           '("<down>" "<down>" "C-p" "C-p" "<f6>")))
                   (steps (cdr (emacsvox-test--company-keys keys words quiet))))
              (should (equal (buffer-string) "ap"))
              (cl-mapc
               (lambda (step index)
                 (if quiet
                     (should-not (nth 1 step))
                   (should (equal 1 (length (nth 1 step))))
                   (should (string-search (nth index words) (car step)))
                   (let ((facts (emacsvox-aural-concrete-plan-facts (car (nth 1 step)))))
                     (should (equal '(focus-entered) (plist-get facts :events)))
                     (should (eq index (plist-get facts :completion-index))))))
               (butlast steps) (if single '(0 0) '(1 1 0 0)))
              (let ((review (car (last steps))))
                (should (string-search "ap" (car review)))
                (should-not (string-match-p "apple\\|apricot" (car review)))))))))))

(ert-deftest emacsvox-company-common-keeps-the-typed-prefix ()
  "Preserve explicit masks and voices when Tab replaces the original input."
  (save-window-excursion
    (dolist (kind '(secret overlay inaudible voice-animate))
      (ert-info ((symbol-name kind))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (setq-local voice-lock-mode t)
          (insert "Mango")
          (pcase kind
            ('secret (put-text-property 1 6 'secret t))
            ('overlay (overlay-put (make-overlay 1 6) 'secret t))
            (_ (put-text-property 1 6 'personality kind)))
          (let* ((steps (emacsvox-test--company-keys
                         '("TAB" "<f6>" "<down>" "RET" "<f6>")
                         '("MangoFruitJam" "MangoFruitPie")))
                 (reviews (list (nth 2 steps) (car (last steps)))))
            (should (equal "MangoFruitPie" (buffer-string)))
            (dolist (out reviews)
              (should (string-search "Fruit" (car out))))
            (if (memq kind '(secret overlay))
                (progn
                  (should-not (string-search "Mango" (prin1-to-string steps)))
                  (dolist (out reviews)
                    (should (string-search "hidden password" (car out)))))
              (should (eq (get-text-property 1 'personality) kind))
              (when (eq kind 'inaudible)
                (dolist (out reviews)
                  (should-not (string-search "Mango" (car out))))))))))))

(ert-deftest emacsvox-company-common-follows-all-choices-until-acceptance ()
  "Mask the shared part on Tab, then use only the accepted choice's marks."
  (save-window-excursion
    (dolist (marked '(0 1))
      (dolist (pick '(0 1))
        (ert-info ((format "Marked %s, picked %s" marked pick))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "red")
            (let* ((words (list (copy-sequence "redPearJam") (copy-sequence "redPearPie")))
                   (secret (nth marked words))
                   (keys (append '("TAB" "<f6>") (when (= pick 1) '("<down>"))
                                 '("RET" "<f6>"))))
              (put-text-property 3 7 'secret t secret)
              (let* ((steps (emacsvox-test--company-keys keys words))
                     (common (nth 2 steps)))
                (should (equal (buffer-string) (nth pick words)))
                (should (string-search "hidden password" (car common)))
                (should-not (string-search "Pear" (prin1-to-string (list (nth 1 steps) common))))
                (should (get-text-property 3 'secret secret))
                (dolist (out (last steps 2))
                  (if (= marked pick)
                      (progn
                        (should (string-search "hidden password" (car out)))
                        (should-not (string-search "Pear" (prin1-to-string out))))
                    (should (string-search (nth pick words) (car out)))))))))))))

(ert-deftest emacsvox-company-common-keeps-private-input-and-choice-separate ()
  "A provisional mask must neither expose nor replace a mark on typed text."
  (save-window-excursion
    (dolist (start '(0 3))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert (propertize "Fig" 'secret t))
        (let ((choice (copy-sequence "FigPearPie")))
          (put-text-property start 7 'secret t choice)
          (let ((steps (emacsvox-test--company-keys
                        '("TAB" "<f6>" "RET" "<f6>") (list "FigPearJam" choice))))
            (should (equal (buffer-string) "FigPearJam"))
            (should-not (string-search "Fig" (prin1-to-string steps)))
            (should-not (string-search "Pear" (prin1-to-string (nth 2 steps))))
            (should (string-search "hidden password" (car (nth 2 steps))))
            (should (string-search "hidden password PearJam" (car (car (last steps)))))))))))

(ert-deftest emacsvox-company-graphical-visibility-of-the-inserted-word ()
  "Check selection, insertion and line review against the actual Company edit."
  (skip-unless (display-graphic-p))
  (require 'org)
  (save-window-excursion
    (dolist (kind '(heading prefix field secret choice muted))
      (ert-info ((symbol-name kind))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (org-mode)
          (insert "* Fruit Mango\nBody prose\n* Next\n")
          (goto-char 1)
          (when (eq kind 'heading) (org-fold-hide-subtree))
          (end-of-line)
          (let* ((start (- (point) 5))
                 (words (list "MangoSample" (copy-sequence "MangoSimple")))
                 (company-frontends '(emacsvox-company-frontend))
                 (company-idle-delay nil) (company-selection-default 0)
                 (emacsvox-speak-messages t) (emacsvox-last-message nil))
            (pcase kind
              ('prefix (overlay-put (make-overlay start (point)) 'invisible t))
              ('field (overlay-put (make-overlay 1 (point-max)) 'invisible t))
              ('secret (overlay-put (make-overlay start (+ 3 start)) 'secret t))
              ('choice (put-text-property 5 11 'secret t (cadr words)))
              ('muted (put-text-property start (point) 'personality 'inaudible)))
            (company-mode 1)
            (let* ((preview
                    (emacsvox-test--command-output
                     (lambda ()
                       (interactive)
                       (company-begin-with words 5)
                       (company-call-frontends 'post-command)
                       (company-select-next)
                       (company-call-frontends 'post-command))))
                   (message emacsvox-last-message)
                   (accepted (emacsvox-test--command-output #'company-complete-selection))
                   (review (emacsvox-test--command-output #'emacsvox-speak-line)))
              (should (equal (buffer-substring-no-properties start (point)) "MangoSimple"))
              (if (eq kind 'secret)
                  (should-not (string-search "Mango" (format "%S" (list preview message))))
                (unless (eq kind 'choice)
                  (should (string-search "MangoSimple" (car preview)))))
              (pcase kind
                ('heading (should (invisible-p (point))))
                ('prefix (should-not (invisible-p start)))
                ('choice (should-not (string-search "Simple" (format "%S" preview)))))
              (dolist (out (list accepted review))
                (pcase kind
                  ((or 'heading 'prefix) (should (string-search "MangoSimple" (car out))))
                  ((or 'secret 'field) (should-not (string-search "Man" (format "%S" out))))
                  ('choice (should-not (string-search "Simple" (format "%S" out))))
                  ('muted (should-not (string-search "Mango" (car out)))
                          (should (string-search "Simple" (car out))))))
              (when (eq kind 'secret)
                (should (string-search "goSimple" (car review)))))))))))

(ert-deftest emacsvox-company-does-not-deliver-obsolete-previews ()
  "Accept, change or cancel a choice before its navigation timer fires."
  (dolist (case '(accept numbered abort deselect private folded changed))
    (ert-info ((symbol-name case))
      (with-temp-buffer
        (let* ((company-frontends '(emacsvox-company-frontend))
               (company-idle-delay nil)
               (emacsvox-last-message nil)
               (emacsvox-speak-messages t) (inhibit-message nil)
               (tts-speaker-process (make-pipe-process :name "company" :noquery t))
               (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
               (tts-punctuation-mode 'all)
               (emacsvox-use-icons t) (emacsvox-play-program nil)
               (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
               writes)
          (unwind-protect
              (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                        ((symbol-function 'process-send-string)
                         (lambda (_ packet) (push packet writes))))
                (company-mode 1)
                (insert "Choose ")
                (company-begin-with '("Mango" "Orange"))
                (company-call-frontends 'post-command)
                (should (= 1 (hash-table-count emacsvox-aural--pending-deliveries)))
                (setq writes nil)
                (pcase case
                  ('accept (call-interactively #'company-complete-selection))
                  ('numbered (let ((last-command-event ?2))
                               (call-interactively #'company-complete-tooltip-row)))
                  ('abort (call-interactively #'company-abort))
                  ('deselect
                   (company-set-selection nil)
                   (company-call-frontends 'post-command))
                  ((or 'private 'folded)
                   (overlay-put (make-overlay (point-min) (point))
                                (if (eq case 'private) 'secret 'invisible) t)
                   (company-call-frontends 'post-command))
                  ('changed
                   (emacsvox-aural-submit "Another line" :occasion 'navigation)
                   (call-interactively #'company-abort)))
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                (let ((text (pcase case ('accept "Mango") ('numbered "Orange") (_ ""))))
                  (should (equal (buffer-string) (concat "Choose " text))))
                (pcase case
                  ((or 'abort 'deselect 'private) (should-not writes))
                  ('folded (should (string-search "Mango" (car writes))))
                  ('changed (should (string-search "Another line" (car writes))))
                  (_ (should (= (length writes) 2))
                     (should (equal (cadr writes) "s\n"))
                     (should (string-search "close-object." (car writes)))
                     (should (string-search (if (eq case 'accept) "Mango" "Choose Orange")
                                            (car writes)))))
                (unless (memq case '(accept folded))
                  (should-not (string-search "Mango" (string-join writes)))))
            (emacsvox-aural-cancel-pending-deliveries tts-speaker-process)
            (delete-process tts-speaker-process)))))))

(provide 'emacsvox-company-tests)
;;; emacsvox-company-tests.el ends here
