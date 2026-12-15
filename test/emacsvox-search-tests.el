;;; emacsvox-search-tests.el --- Search and replacement advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated search and replace advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'menu-bar)
(require 'emacsvox-advice)

(defconst emacsvox-test--search-after-targets
  '(search-forward search-backward
    word-search-forward word-search-backward
    nonincremental-search-forward nonincremental-search-backward
    nonincremental-re-search-forward nonincremental-re-search-backward
    nonincremental-repeat-search-forward nonincremental-repeat-search-backward)
  "Non-incremental search commands using generated native after advice.")

(defconst emacsvox-test--isearch-query-targets
  '(isearch-yank-word isearch-yank-kill isearch-yank-line
    isearch-ring-advance isearch-ring-retreat)
  "Interactive commands for changing or recalling a search query.")

(defconst emacsvox-test--replace-direct-advice
  '((perform-replace :around emacsvox--advice-perform-replace-around)
    (replace-highlight :after emacsvox--advice-replace-highlight-after)
    (occur-mode-goto-occurrence :around emacsvox-occur--visit-around)
    (occur-mode-goto-occurrence-other-window :around emacsvox-occur--visit-around)
    (occur-next-error :around emacsvox-occur--visit-around)
    (occur-next :around emacsvox-occur--move-around)
    (occur-prev :around emacsvox-occur--move-around)
    (isearch-search :after emacsvox--advice-isearch-search-after)
    (isearch-delete-char :after emacsvox--advice-isearch-delete-char-after)
    (isearch-toggle-case-fold :after
     emacsvox--advice-isearch-toggle-case-fold-after)
    (isearch-toggle-regexp :after
     emacsvox--advice-isearch-toggle-regexp-after)
    (isearch-occur :filter-args emacsvox-isearch--protect-occur-regexp)
    (occur-1 :around emacsvox-occur--collect-around)
    (occur-mode-display-occurrence :around emacsvox-occur--display-around))
  "Search and replacement functions using individually defined native advice.")

(ert-deftest emacsvox-replace-advice-is-directly-registered ()
  "Migrated replacement advice uses native advice directly."
  (dolist (target emacsvox-test--search-after-targets)
    (let ((function (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--isearch-query-targets)
    (should (commandp target))
    (should (advice-member-p #'emacsvox-isearch--query-around target)))
  (dolist (entry emacsvox-test--replace-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-perform-replace-preserves-silenced-call ()
  "Replacement execution is silenced and preserves arguments and result."
  (let ((emacsvox-speak-messages t)
        (inhibit-message nil)
        observed)
    (should
     (eq
      (emacsvox--advice-perform-replace-around
       (lambda (&rest arguments)
         (setq observed
               (list arguments emacsvox-speak-messages inhibit-message))
         'replace-result)
       'first 'second)
      'replace-result))
    (should (equal observed '((first second) nil t)))
    (should emacsvox-speak-messages)
    (should-not inhibit-message)))

(ert-deftest emacsvox-replace-highlight-always-speaks-line ()
  "Replacement highlighting speaks its line for every invocation."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'speak-line events))))
      (emacsvox--advice-replace-highlight-after))
    (should (equal events '(speak-line)))))

(ert-deftest emacsvox-nonincremental-search-preserves-feedback-order ()
  "Interactive search speaks its destination before the hit icon."
  (let ((ems--interactive-fn-name 'search-forward)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'speak-line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-search-backward-after)
      (emacsvox--advice-search-forward-after)
      (emacsvox--advice-search-forward-after))
    (should
     (equal
      (nreverse events)
      '(speak-line (icon search-hit))))))

(ert-deftest emacsvox-nonincremental-commands-speak-destination-once ()
  "Real search commands announce hits, including history and nested repeats."
  (dolist (command '(nonincremental-search-forward
                     nonincremental-search-backward
                     nonincremental-re-search-forward
                     nonincremental-re-search-backward
                     nonincremental-repeat-search-forward
                     nonincremental-repeat-search-backward))
    (dolist (search-type '(string regexp))
      (dolist (input '("cov" ""))
        (with-temp-buffer
          (insert "before\nfound cov here\nafter\n")
          (goto-char (if (string-suffix-p "backward" (symbol-name command))
                         (point-max) (point-min)))
          (let ((search-ring '("cov"))
                (regexp-search-ring '("cov"))
                (menu-bar-last-search-type search-type)
                events)
            (cl-letf (((symbol-function 'emacsvox-speak-line)
                       (lambda (&rest _)
                         (push (buffer-substring-no-properties
                                (line-beginning-position) (line-end-position))
                               events)))
                      ((symbol-function 'emacsvox-icon)
                       (lambda (icon) (push icon events))))
              (if (string-prefix-p "nonincremental-repeat-" (symbol-name command))
                  (funcall-interactively command)
                (funcall-interactively command input)))
            (should (equal (nreverse events)
                           '("found cov here" search-hit)))))))))

(ert-deftest emacsvox-nonincremental-commands-silence-programmatic-and-failed-searches ()
  "Search helpers stay quiet and failed commands never announce a hit."
  (dolist (command '(nonincremental-search-forward
                     nonincremental-search-backward
                     nonincremental-re-search-forward
                     nonincremental-re-search-backward
                     nonincremental-repeat-search-forward
                     nonincremental-repeat-search-backward))
    (with-temp-buffer
      (insert "cov")
      (let ((search-ring '("cov"))
            (regexp-search-ring '("cov"))
            (menu-bar-last-search-type 'regexp)
            (backward (string-suffix-p "backward" (symbol-name command)))
            (args (unless (string-prefix-p "nonincremental-repeat-"
                                           (symbol-name command))
                    '("cov")))
            events)
        (cl-letf (((symbol-function 'emacsvox-speak-line)
                   (lambda (&rest _) (push 'speech events)))
                  ((symbol-function 'emacsvox-icon)
                   (lambda (icon) (push icon events))))
          (goto-char (if backward (point-max) (point-min)))
          (apply command args)
          (should-not events)
          (goto-char (if backward (point-min) (point-max)))
          (should-error (apply #'funcall-interactively command args)
                        :type 'search-failed)
          (should-not events))))))

(ert-deftest emacsvox-nonincremental-search-boldens-only-the-hit ()
  "Search feedback boldens the match and leaves buffer text unchanged."
  (dolist (command '(search-forward search-backward
                     word-search-forward word-search-backward
                     nonincremental-search-forward nonincremental-search-backward
                     nonincremental-re-search-forward
                     nonincremental-re-search-backward
                     nonincremental-repeat-search-forward
                     nonincremental-repeat-search-backward))
    (with-temp-buffer
      (insert "before\nfound cov here\nafter\n")
      (set-buffer-modified-p nil)
      (goto-char (if (string-suffix-p "backward" (symbol-name command))
                     (point-max) (point-min)))
      (let ((search-ring '("cov"))
            (regexp-search-ring '("c.v"))
            (menu-bar-last-search-type 'regexp)
            (voice-lock-mode t)
            (emacsvox-aural-voice-palette-registry
             (copy-hash-table emacsvox-aural-voice-palette-registry))
            (emacsvox-aural-voice-palette-override 'search-test)
            spoken)
        (emacsvox-aural-register-voice-palette-data
         '(:schema-version 3 :id search-test :summary "Search test voices"
           :parent acss-default :routing owned
           :entries ((bolden :style (:family nil :average-pitch 4
                                    :pitch-range 5 :stress 9 :richness 5)
                              :choices nil))))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (setq spoken text)))
                  ((symbol-function 'emacsvox-icon) #'ignore))
          (if (string-prefix-p "nonincremental-repeat-" (symbol-name command))
              (funcall-interactively command)
            (funcall-interactively
             command (if (string-prefix-p "nonincremental-re-"
                                          (symbol-name command))
                         "c.v" "cov"))))
        (should (equal (substring-no-properties spoken) "found cov here"))
        (dotimes (index (length spoken))
          (should (equal (get-text-property index 'personality spoken)
                         (when (<= 6 index 8) 'voice-bolden))))
        (let* ((prepared (emacsvox-aural-prepare-text spoken))
               (hit (emacsvox-aural-concrete-plan-content
                     (emacsvox-aural-concrete-plan-at 6 prepared))))
          (should (eq (emacsvox-aural-concrete-content-voice-request hit)
                      'bolden))
          (should (equal
                   (emacsvox-aural-concrete-content-voice-command hit)
                   (emacsvox-aural-compile-voice 'bolden))))
        (should-not (text-property-not-all
                     (point-min) (point-max) 'personality nil))
        (should-not (buffer-modified-p))))))

(ert-deftest emacsvox-isearch-search-distinguishes-hit-and-miss ()
  "Incremental search emits miss or highlighted-hit feedback from its state."
  (with-temp-buffer
    (insert "alpha beta")
    (goto-char 1)
    (let ((isearch-success nil)
          (isearch-error nil)
          (isearch-string "alpha")
          (emacsvox-speak-messages nil)
          (emacsvox-use-icons t)
          (isearch-other-end 6)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest args)
                   (push (list (plist-get args :facts)
                               (mapcar #'emacsvox-aural-compatibility-action-value
                                       (plist-get args :compatibility-actions)))
                         events)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'sit-for) (lambda (&rest _) t))
                ((symbol-function 'tts-speak)
                 (lambda (text)
                   (push
                    (list 'speak
                          (substring-no-properties text)
                          (get-text-property 0 'personality text))
                    events))))
        (emacsvox--advice-isearch-search-after)
        (setq isearch-success t)
        (emacsvox--advice-isearch-search-after))
      (should
       (equal
        (nreverse events)
        '(((:events (operation-failed)) (search-miss))
          (speak "alpha beta" voice-bolden))))
      (should-not (get-text-property 1 'personality)))))

(ert-deftest emacsvox-isearch-feedback-resolves-custom-bolden ()
  "Hits and search-string feedback resolve through the active voice palette."
  (let ((emacsvox-aural-voice-palette-registry
         (copy-hash-table emacsvox-aural-voice-palette-registry))
        (emacsvox-aural-voice-palette-override 'isearch-test))
    (emacsvox-aural-register-voice-palette-data
     '(:schema-version 3 :id isearch-test :summary "Isearch test voices"
       :parent acss-default :routing owned
       :entries ((bolden :personality voice-animate :choices nil))))
    (dolist (command '(isearch-search isearch-delete-char isearch-yank-kill))
      (dolist (forward '(nil t))
        (with-temp-buffer
          (insert "found cov here")
          (goto-char (if forward 10 7))
          (let ((voice-lock-mode t)
                (isearch-success t)
                (isearch-forward forward)
                (isearch-other-end (if forward 7 10))
                (isearch-string "cov")
                (ems--interactive-fn-name command)
                texts)
            (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t))
                      ((symbol-function 'emacsvox-icon) #'ignore)
                      ((symbol-function 'tts-speak)
                       (lambda (text) (push text texts)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text texts))))
              (if (eq command 'isearch-yank-kill)
                  (let ((isearch-mode t) (isearch-string "") (isearch-lazy-count nil))
                    (emacsvox-isearch--query-around (lambda () (setq isearch-string "cov"))))
                (funcall (intern (format "emacsvox--advice-%s-after" command)))))
            (should texts)
            (dolist (text texts)
              (let* ((position (if (eq command 'isearch-yank-kill)
                                   (string-match "cov\\'" text)
                                 (string-match "cov" text)))
                     (prepared (emacsvox-aural-prepare-text text))
                     (hit (emacsvox-aural-concrete-plan-content
                           (emacsvox-aural-concrete-plan-at position prepared))))
                (should (eq (emacsvox-aural-concrete-content-voice-request hit)
                            'bolden))
                (should (equal (emacsvox-aural-concrete-content-voice-command hit)
                               (emacsvox-aural-compile-voice 'bolden)))))))))))

(ert-deftest emacsvox-isearch-exit-and-quit-restore-message-preference ()
  "Real Isearch exit and abort preserve both preference value and locality."
  (let ((original-default (default-value 'emacsvox-speak-messages))
        (emacsvox-isearch--message-states nil)
        (isearch-lazy-highlight nil))
    (unwind-protect
        (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-speak) #'ignore)
                  ((symbol-function 'tts-notify) #'ignore))
          (dolist (value '(nil t))
            (set-default 'emacsvox-speak-messages value)
            (dolist (local '(nil t))
              (dolist (lazy-count '(nil t))
                (dolist (abort '(nil t))
                  (save-window-excursion
                    (with-temp-buffer
                      (switch-to-buffer (current-buffer))
                      (insert "alpha beta")
                      (goto-char (point-min))
                      (when local (setq-local emacsvox-speak-messages value))
                      (let ((isearch-lazy-count lazy-count))
                        (unwind-protect
                            (progn
                              (isearch-mode t)
                              (isearch-yank-string "alpha")
                              (should (eq emacsvox-speak-messages lazy-count))
                              (should (eq (default-value 'emacsvox-speak-messages) value))
                              (if abort
                                  (condition-case nil (isearch-abort) (quit nil))
                                (isearch-exit))
                              (should (eq emacsvox-speak-messages value))
                              (should (eq (local-variable-p 'emacsvox-speak-messages) local))
                              (should-not emacsvox-isearch--message-states))
                          (when isearch-mode (isearch-done t)))))))))))
      (set-default 'emacsvox-speak-messages original-default))))

(ert-deftest emacsvox-isearch-suspension-and-nested-search-restore-state ()
  "Suspending Isearch restores the preference until the outer search resumes."
  (let ((emacsvox-isearch--message-states nil)
        (isearch-lazy-highlight nil)
        (isearch-lazy-count t))
    (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'tts-speak) #'ignore)
              ((symbol-function 'tts-notify) #'ignore))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (setq-local emacsvox-speak-messages nil)
          (unwind-protect
              (progn
                (isearch-mode t)
                (should emacsvox-speak-messages)
                (with-isearch-suspended
                 (should-not emacsvox-speak-messages)
                 (should-not emacsvox-isearch--message-states)
                 (isearch-mode t)
                 (should emacsvox-speak-messages)
                 (isearch-done)
                 (should-not emacsvox-speak-messages))
                (should isearch-mode)
                (should emacsvox-speak-messages)
                (isearch-done)
                (should-not emacsvox-speak-messages)
                (should (local-variable-p 'emacsvox-speak-messages))
                (should-not emacsvox-isearch--message-states))
            (when isearch-mode (isearch-done t))))))))

(ert-deftest emacsvox-isearch-restores-owner-after-buffer-switch-or-death ()
  "Ending in another buffer restores only the owner and tolerates its death."
  (let ((emacsvox-isearch--message-states nil)
        (isearch-lazy-count t)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon) (lambda (icon) (push icon events)))
              ((symbol-function 'tts-speak) #'ignore))
      (with-temp-buffer
        (setq-local emacsvox-speak-messages nil)
        (let ((owner (current-buffer)))
          (emacsvox-isearch-setup)
          (with-temp-buffer
            (setq-local emacsvox-speak-messages 'other)
            (emacsvox-isearch-teardown)
            (should (eq emacsvox-speak-messages 'other)))
          (should-not emacsvox-speak-messages)
          (emacsvox-isearch-setup)
          (kill-buffer owner)
          (emacsvox-isearch-teardown)
          (emacsvox-isearch-teardown)
          (should-not emacsvox-isearch--message-states)))
      (should (equal (nreverse events)
                     '(open-object close-object open-object close-object))))))

(ert-deftest emacsvox-isearch-feedback-errors-preserve-preference ()
  "Opening and closing speech failures do not strand temporary preferences."
  (let ((emacsvox-isearch--message-states nil)
        (isearch-lazy-count t))
    (with-temp-buffer
      (setq-local emacsvox-speak-messages nil)
      (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-speak) (lambda (&rest _) (error "speech failed"))))
        (should-error (emacsvox-isearch-setup)))
      (should-not emacsvox-speak-messages)
      (should-not emacsvox-isearch--message-states)
      (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-speak) #'ignore))
        (emacsvox-isearch-setup))
      (cl-letf (((symbol-function 'emacsvox-icon) (lambda (&rest _) (error "icon failed"))))
        (should-error (emacsvox-isearch-teardown)))
      (should-not emacsvox-speak-messages)
      (should-not emacsvox-isearch--message-states))))

(ert-deftest emacsvox-isearch-toggle-feedback-reflects-state ()
  "Isearch toggle advice preserves icon and spoken state announcements."
  (let ((isearch-case-fold-search t)
        (isearch-regexp t)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (emacsvox--advice-isearch-toggle-case-fold-after)
      (emacsvox--advice-isearch-toggle-regexp-after))
    (should
     (equal
      (nreverse events)
      '((icon off)
        (speak " Case is  not significant in search")
        (icon on)
        (speak "Regexp search"))))))

(ert-deftest emacsvox-isearch-preserves-mixed-personalities ()
  "Highlight both search directions and shortened matches only in speech."
  (dolist (forward '(t nil))
    (with-temp-buffer
      (insert "one " (propertize "al" 'personality 'voice-lighten)
              (propertize "pha" 'personality 'voice-animate) " next")
      (goto-char (if forward 10 5))
      (let ((before (buffer-string)) (tick (buffer-modified-tick))
            (isearch-success t) (isearch-string "alpha")
            (isearch-other-end (if forward 5 10)) spoken)
        (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t))
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
          (dolist (feedback '(emacsvox--advice-isearch-search-after
                              emacsvox--advice-isearch-delete-char-after))
            (funcall feedback)
            (should (not (text-property-not-all 4 9 'personality 'voice-bolden spoken)))
            (should (equal-including-properties before (buffer-string)))
            (should (= tick (buffer-modified-tick)))))))))

(ert-deftest emacsvox-isearch-moving-overlay-keeps-voices-on-exit-and-quit ()
  (dolist (abort '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert (propertize "al" 'personality 'voice-lighten)
                (propertize "pha" 'personality 'voice-animate)
                " " (propertize "alpha" 'personality 'voice-bolden))
        (goto-char (point-min))
        (let ((original (buffer-string)) (isearch-lazy-highlight nil)
              (search-highlight t))
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts-speak) #'ignore)
                    ((symbol-function 'tts-notify) #'ignore))
            (unwind-protect
                (progn
                  (isearch-mode t)
                  (isearch-yank-string "alpha")
                  (isearch-repeat-forward)
                  (should (equal (point) (point-max)))
                  (if abort (condition-case nil (isearch-abort) (quit nil))
                    (isearch-exit)))
              (when isearch-mode (isearch-done t))))
          (should (equal-including-properties original (buffer-string))))))))

(ert-deftest emacsvox-isearch-graphical-protects-query-through-recall ()
  "Exercise actual yank, failed extension, undo and both search ring interfaces."
  (skip-unless (display-graphic-p))
  (let* ((tts-speaker-process (make-pipe-process :name "search-test" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (isearch-lazy-highlight nil)
         (emacsvox-isearch--message-states nil)
         (emacsvox-aural-presentation-history-limit 50)
         (isearch-invisible t) (inhibit-message nil)
         (interprogram-paste-function nil)
         (search-upper-case 'not-yanks) (case-fold-search t))
    (unwind-protect
        (save-window-excursion
          (dolist (spec '((isearch-yank-line secret t nil)
                          (isearch-yank-word-or-char secret nil t)
                          (isearch-yank-word invisible nil nil)
                          (isearch-yank-kill private-kill t t)
                          (isearch-forward-symbol-at-point secret t nil)
                          (isearch-yank-line nil nil nil)))
            (pcase-let ((`(,cmd ,kind ,isearch-lazy-count ,regexp) spec))
              (ert-info ((format "%S" spec))
                (with-temp-buffer
                  (switch-to-buffer (current-buffer))
                  (insert "first\nSamplePhrase.tmp\nlast\n")
                  (when (memq kind '(secret invisible))
                    (overlay-put (make-overlay 7 19) kind t))
                  (goto-char 7)
                  (setq-local emacsvox-speak-messages t)
                  (let ((kill-ring (list (propertize "SamplePhrase.tmp" 'secret t)))
                        (kill-ring-yank-pointer nil)
                        (search-ring nil) (regexp-search-ring nil)
                        (search-ring-update (not isearch-lazy-count))
                        (unread-command-events nil) (emacsvox-last-message nil)
                        (emacsvox-aural-presentation-history nil)
                        (emacsvox-aural-diagnostic-log-file (make-temp-file "search-log"))
                        query packets diagnostics)
                    (unwind-protect
                        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                                  ((symbol-function 'process-send-string)
                                   (lambda (_process packet) (push packet packets))))
                          (unless (eq cmd 'isearch-forward-symbol-at-point)
                            (isearch-mode (not (eq cmd 'isearch-yank-word-or-char)) regexp))
                          (let ((this-command cmd)) (call-interactively cmd))
                          (setq query isearch-string)
                          (should (string-match-p "samplephrase" query))
                          (when regexp
                            (should (string-match-p query "samplephrase.tmp")))
                          (let ((last-command-event ?x))
                            (call-interactively #'isearch-printing-char))
                          (should-not isearch-success)
                          (call-interactively #'isearch-delete-char)
                          (should (equal isearch-string query))
                          (call-interactively #'isearch-exit)
                          (goto-char 1)
                          (isearch-mode t regexp)
                          (minibuffer-with-setup-hook
                              (lambda () (setq unread-command-events (list ?\r)))
                            (call-interactively #'isearch-ring-retreat))
                          (should (equal isearch-string query))
                          (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                          (setq diagnostics
                                (with-temp-buffer
                                  (insert-file-contents emacsvox-aural-diagnostic-log-file)
                                  (buffer-string)))
                          (should (string-match-p "submission" diagnostics))
                          (should emacsvox-aural-presentation-history)
                          (if kind
                              (progn
                                (should (string-match-p "hidden" (apply #'concat packets)))
                                (dolist (output (list packets emacsvox-last-message diagnostics
                                                      emacsvox-aural-presentation-history))
                                  (let ((leak (string-match-p "samplephrase" (format "%S" output))))
                                    (should-not leak))))
                            (should (string-match-p "samplephrase" (apply #'concat packets)))))
                      (when isearch-mode (isearch-done))
                      (delete-file emacsvox-aural-diagnostic-log-file))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-isearch-graphical-protects-kill-ring-selection ()
  "Select a private kill while Isearch is suspended, then recall the query."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (regexp '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "Context SamplePhrase.tmp tail")
        (goto-char 1)
        (let* ((kill-ring (list (propertize "SamplePhrase.tmp" 'secret t)))
               (kill-ring-yank-pointer kill-ring)
               (interprogram-paste-function nil) (unread-command-events nil)
               (last-command nil) (emacsvox-last-message nil)
               (search-ring nil) (regexp-search-ring nil)
               (isearch-lazy-count t) (isearch-lazy-highlight nil)
               (search-upper-case 'not-yanks) (case-fold-search t)
               (search-ring-update t) (emacsvox-use-icons nil) output)
          (setq-local emacsvox-speak-messages t)
          (unwind-protect
              (cl-letf (((symbol-function 'tts--speak)
                         (lambda (text) (push (emacsvox-aural--feedback-copy text) output)))
                        ((symbol-function 'emacsvox--announce-message)
                         (lambda (text &rest _) (push text output))))
                (isearch-mode t regexp)
                (isearch-yank-string "context ")
                ;; The initial public query reads the ordinary visible line.
                (should (string-match-p "tail" (mapconcat #'identity output " ")))
                (setq output nil)
                (minibuffer-with-setup-hook
                    (lambda () (setq unread-command-events (append (kbd "M-p RET") nil)))
                  (call-interactively #'isearch-yank-from-kill-ring))
                (should isearch-success)
                (should (= (point) 25))
                (should (equal isearch-string
                               (if regexp "context samplephrase\\.tmp" "context samplephrase.tmp")))
                (call-interactively #'isearch-exit)
                (goto-char 1)
                (isearch-mode t regexp)
                (call-interactively #'isearch-ring-retreat)
                (should isearch-success)
                (let ((text (mapconcat #'identity output " ")))
                  (should (string-match-p "line 1, column 0" text))
                  (should (string-match-p "hidden" text))
                  (should-not (string-match-p "samplephrase" text))))
            (when isearch-mode (isearch-done))))))))

(ert-deftest emacsvox-isearch-graphical-no-hit-on-undo-or-incomplete-pattern ()
  "Compare actual Isearch state with the speech queue and the chosen cue."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (spec '((nil "alxx" "alx" "No match, alx")
                    (nil "a" "" "Empty search")
                    (nil "" "" "Empty search")
                    (t "[x" "[" "Incomplete regexp, [")))
      (pcase-let ((`(,regexp ,input ,query ,expected) spec))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "alpha first\nsecond alpha\n")
          (goto-char 1)
          (let ((isearch-lazy-count nil) (isearch-lazy-highlight nil)
                (isearch-wrap-pause 'yes) (search-ring nil) (regexp-search-ring nil)
                (emacsvox-use-icons nil) (emacsvox-last-message nil)
                (emacsvox-isearch--message-states nil) spoken cues)
            (unwind-protect
                (cl-letf (((symbol-function 'emacsvox-icon)
                           (lambda (cue) (push cue cues)))
                          ((symbol-function 'tts--speak)
                           (lambda (text)
                             (push (list text emacsvox-aural-submission-module
                                         emacsvox-aural-submission-occasion
                                         (plist-get emacsvox-aural-submission-facts :events))
                                   spoken))))
                  (isearch-mode t regexp)
                  (dolist (char (string-to-list input))
                    (let ((last-command-event char))
                      (call-interactively #'isearch-printing-char)))
                  (when regexp
                    (should isearch-error)
                    (should-not (memq 'search-hit cues))
                    (should (equal (caar spoken) "Incomplete regexp")))
                  (setq spoken nil cues nil)
                  (call-interactively #'isearch-delete-char)
                  (should (equal query isearch-string))
                  (should-not (memq 'search-hit cues))
                  (should (equal spoken
                                 (list (list expected 'core 'navigation
                                             (unless (string-empty-p query)
                                               '(operation-failed)))))))
              (when isearch-mode (isearch-done)))))))))

(ert-deftest emacsvox-isearch-graphical-only-final-result-of-a-jump ()
  "Check counts, direction changes, immediate wrapping and absent history."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (spec '((t 0 3 yes 4 "key 3")
                    (t 0 3 yes 4 "key 3" isearch-end-of-buffer)
                    (nil 5 3 yes 3 "key 2" isearch-beginning-of-buffer)
                    (t 0 8 yes 6 "No match")
                    (nil 5 3 yes 3 "key 2")
                    (nil 5 8 yes 1 "No match")
                    (t 5 1 no-ding 1 "key 0")
                    (t 0 -1 yes 1 "key 0")
                    (t 0 0 yes 1 nil)
                    (t nil 1 yes 1 "No previous search string")))
      (pcase-let ((`(,forward ,from ,count ,wrap ,line ,expected . ,commands) spec))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (dotimes (i 6) (insert (format "key %d\n" i)))
          (goto-char (point-min))
          (forward-line (or from 0))
          (unless forward (end-of-line))
          (let ((isearch-lazy-count nil) (isearch-lazy-highlight nil)
                (search-ring nil) (regexp-search-ring nil)
                (isearch-wrap-pause wrap) (emacsvox-use-icons nil)
                (emacsvox-isearch--message-states nil) spoken)
            (unwind-protect
                (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t))
                          ((symbol-function 'tts--speak)
                           (lambda (text) (push text spoken))))
                  (isearch-mode forward)
                  (when from (isearch-yank-string "key"))
                  (setq spoken nil)
                  (let ((current-prefix-arg count))
                    (call-interactively
                     (or (car commands)
                         (if forward 'isearch-repeat-forward 'isearch-repeat-backward))))
                  (ert-info ((format "Jump %S" spec))
                    (should (= line (line-number-at-pos)))
                    (should (equal spoken (when expected (list expected))))))
              (when isearch-mode (isearch-done)))))))))

(ert-deftest emacsvox-isearch-graphical-reverse-match-grows-in-place ()
  "The matched part of a line can change without moving point."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "first\nnext alpha\n")
      (let ((isearch-lazy-count nil) (isearch-lazy-highlight nil)
            (search-ring nil) (regexp-search-ring nil) (isearch-wrap-pause 'yes)
            (emacsvox-isearch--message-states nil) (emacsvox-use-icons nil) spoken)
        (unwind-protect
            (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t))
                      ((symbol-function 'tts--speak)
                       (lambda (text) (push text spoken))))
              (isearch-mode nil)
              (isearch-yank-string "al")
              (setq spoken nil)
              (let ((start (point)) (last-command-event ?p))
                (call-interactively #'isearch-printing-char)
                (should (= start (point)))
                (should (= (+ 3 start) isearch-other-end))
                (should (equal spoken '("next alpha"))))
              (setq spoken nil)
              (dolist (last-command-event '(?z ?z))
                (call-interactively #'isearch-printing-char))
              (should-not isearch-success)
              (should (equal spoken '("No match" "No match"))))
          (when isearch-mode (isearch-done)))))))

(ert-deftest emacsvox-isearch-graphical-hit-includes-the-match-and-focus ()
  "Inspect real submissions for line endings, short spans and blank hits."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (spec '((t "alpha\n" "one alpha")
                    (nil "alpha\n" "one alpha")
                    (t "alpha\nnext" "one alpha\nnext row")
                    (nil "alpha\nnext" "one alpha\nnext row")
                    (t "alpha" "one alpha")
                    (t "alpha\nnext row\n\n   \nend" "end")
                    (nil "alpha\nnext row\n\n   \nend" "one alpha")
                    (t "^$" empty)
                    (nil "^ +$" whitespace-only)))
      (pcase-let ((`(,forward ,query ,expected) spec))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "one alpha\nnext row\n\n   \nend")
          (goto-char (if forward (point-min) (point-max)))
          (let ((isearch-lazy-count nil) (isearch-lazy-highlight nil)
                (isearch-wrap-pause 'yes) (search-ring nil) (regexp-search-ring nil)
                (emacsvox-isearch--message-states nil) (emacsvox-use-icons nil)
                (submit (symbol-function 'emacsvox-aural-submit))
                (actions (symbol-function 'emacsvox-aural-submit-actions))
                (original (buffer-string)) results)
            (unwind-protect
                (progn
                  (isearch-mode forward (symbolp expected))
                  (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t))
                            ((symbol-function 'tts--speak) #'ignore)
                            ((symbol-function 'emacsvox-aural-submit)
                             (lambda (&rest args) (car (push (apply submit args) results))))
                            ((symbol-function 'emacsvox-aural-submit-actions)
                             (lambda (&rest args) (car (push (apply actions args) results)))))
                    (isearch-process-search-string query query))
                  (should isearch-success)
                  (should (equal-including-properties original (buffer-string)))
                  (should (length= results 1))
                  (let* ((result (car results))
                         (context (emacsvox-aural-submission-context result))
                         (facts (emacsvox-aural-submission-facts result))
                         (plans (emacsvox-aural-submission-plans result)))
                    (should (eq (plist-get context :module) 'core))
                    (should (eq (plist-get context :occasion) 'navigation))
                    (should (memq 'focus-entered (plist-get facts :events)))
                    (should (equal '(search-hit)
                                   (mapcar #'emacsvox-aural-compatibility-action-value
                                           (emacsvox-aural-submission-compatibility-actions result))))
                    (should plans)
                    (if (symbolp expected)
                        (should (eq (plist-get facts :line-condition) expected))
                      (should (equal (emacsvox-aural-submission-content result) expected))
                      (should (equal (delete-dups (mapcar #'emacsvox-aural-concrete-plan-object-id
                                                         plans))
                                     (list (list 'submission (emacsvox-aural-submission-id result))))))))
              (when isearch-mode (isearch-done)))))))))

(ert-deftest emacsvox-isearch-graphical-recovery-and-final-prompt ()
  "Failure, recovery and undo report only the query that remains."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (count '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "alpha first\n")
        (goto-char 1)
        (let ((isearch-lazy-count count) (isearch-lazy-highlight nil)
              (search-ring nil) (regexp-search-ring nil) (isearch-wrap-pause 'yes)
              (emacsvox-isearch--message-states nil) (emacsvox-use-icons nil)
              (emacsvox-last-message nil) (inhibit-message nil) messages spoken)
          (unwind-protect
              (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t))
                        ((symbol-function 'tts--speak)
                         (lambda (text) (push text spoken)))
                        ((symbol-function 'emacsvox--announce-message)
                         (lambda (text &rest _) (push text messages))))
                (isearch-mode t)
                (dolist (last-command-event '(?a ?l))
                  (call-interactively #'isearch-printing-char))
                (setq spoken nil messages nil)
                (let ((last-command-event ?x))
                  (call-interactively #'isearch-printing-char))
                (should-not isearch-success)
                (should (equal messages (when count '("Failing I-search: alx"))))
                (should (equal spoken (unless count '("No match"))))
                (dolist (command '(isearch-abort isearch-delete-char))
                  (setq spoken nil messages nil)
                  (call-interactively command)
                  (should isearch-mode)
                  (should isearch-success)
                  (let ((query (if (eq command 'isearch-abort) "al" "a")))
                    (should (equal isearch-string query))
                    (should (equal messages (when count (list (concat "I-search: " query)))))
                    (should (equal spoken
                                   (if count '("alpha first") (list "alpha first" query))))))
                (setq spoken nil)
                (condition-case nil (call-interactively #'isearch-abort) (quit nil))
                (should-not isearch-mode)
                (should-not (member "alpha first" spoken)))
            (when isearch-mode (isearch-done))))))))

(ert-deftest emacsvox-query-replace-graphical-protects-captured-prompt ()
  "Capture a secret from an overlay, then replay the cached question."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (answer '("n" "y" "nn"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "pass samplephrase\n")
        (overlay-put (make-overlay 6 18) 'secret t)
        (when (equal answer "nn") (insert "pass public\n"))
        (goto-char (point-min))
        (let ((query-replace-highlight t) (query-replace-lazy-highlight nil)
              (query-replace-show-replacement t) (case-fold-search nil)
              (search-invisible t) (unread-command-events (string-to-list answer))
              (emacsvox-last-message nil) (emacsvox-read-char-prompt-cache nil)
              (emacsvox-speak-messages t) (emacsvox-use-icons nil)
              (kill-ring nil) (interprogram-cut-function nil) spoken)
          (cl-letf (((symbol-function 'tts--speak)
                     (lambda (text) (push (emacsvox-aural--feedback-copy text) spoken))))
            (funcall-interactively 'query-replace-regexp "pass \\(.*\\)" "prefix-\\1")
            (should-not unread-command-events)
            (should (equal (buffer-string)
                           (pcase answer
                             ("y" "prefix-samplephrase\n")
                             ("n" "pass samplephrase\n")
                             (_ "pass samplephrase\npass public\n"))))
            ;; Emacs 31 uses read-key.  Emacs 30 uses read-event and
            ;; does not cache a prompt for this operation.
            (when (>= emacs-major-version 31)
              (if (equal answer "nn")
                  (should (string-search "prefix-public" emacsvox-read-char-prompt-cache))
                (should (string-search "hidden text" emacsvox-read-char-prompt-cache))))
            (let ((current-prefix-arg '(4)))
              (call-interactively #'emacsvox-speak-message-again))
            (should spoken)
            (dolist (text (append spoken kill-ring
                                  (list emacsvox-last-message emacsvox-read-char-prompt-cache)))
              (when text (should-not (string-search "samplephrase" text))))))))))

(ert-deftest emacsvox-query-replace-graphical-carries-private-search-to-other-hits ()
  "Review a protected word with copies both on the same line and elsewhere."
  (skip-unless (display-graphic-p))
  (let* ((tts-speaker-process (make-pipe-process :name "private-query" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (isearch-lazy-count nil) (isearch-lazy-highlight nil)
         (emacsvox-isearch--message-states nil) (query-replace-lazy-highlight nil)
         (emacsvox-aural-presentation-history-limit 50) (inhibit-message nil)
         (search-invisible t) (isearch-invisible t) (search-upper-case 'not-yanks))
    (unwind-protect
        (save-window-excursion
          (dolist (kind '(secret invisible nil))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (insert "before samplephrase one samplephrase\nnext samplephrase two\n")
              (when kind (overlay-put (make-overlay 8 20) kind t))
              (goto-char 8)
              (setq-local emacsvox-speak-messages t)
              (let ((search-ring nil) (regexp-search-ring nil)
                    (query-replace-history nil) (query-replace-defaults nil)
                    (unread-command-events nil) (emacsvox-last-message nil)
                    (emacsvox-aural-diagnostic-log-file (make-temp-file "private-query"))
                    (emacsvox-aural-presentation-history nil) packets)
                (unwind-protect
                    (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                              ((symbol-function 'process-send-string)
                               (lambda (_process packet) (push packet packets))))
                      (isearch-mode t)
                      (call-interactively #'isearch-yank-word-or-char)
                      (should (equal isearch-string "samplephrase"))
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                      (minibuffer-with-setup-hook
                          (lambda () (delete-minibuffer-contents) (insert "new")
                            (setq unread-command-events (list ?\r ?n ?n ?y)))
                        (call-interactively #'isearch-query-replace))
                      (should-not unread-command-events)
                      (should (equal (buffer-string)
                                     "before samplephrase one samplephrase\nnext new two\n"))
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                      (let ((sent (apply #'concat (nreverse packets)))
                            (log (with-temp-buffer
                                   (insert-file-contents emacsvox-aural-diagnostic-log-file)
                                   (buffer-string))))
                        (should (string-search "submission" log))
                        (should emacsvox-aural-presentation-history)
                        (if kind
                            (progn
                              (dolist (output (list sent log emacsvox-aural-presentation-history))
                                (should-not (string-match-p "samplephrase" (format "%S" output))))
                              (should (string-match-p "line 1" sent))
                              (should (string-match-p "line 2" sent)))
                          (should (string-match-p "next samplephrase two" sent)))))
                  (when isearch-mode (isearch-done))
                  (delete-file emacsvox-aural-diagnostic-log-file))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-query-replace-graphical-preview-follows-the-match ()
  "A match ending at a line boundary still belongs to the previous line."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (backward '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "draft one\nsecond line\n")
        (goto-char (if backward (point-max) (point-min)))
        (let ((query-replace-highlight t) (query-replace-lazy-highlight nil)
              (unread-command-events (list ?y)) (emacsvox-use-icons nil)
              (emacsvox-last-message nil) (emacsvox-read-char-prompt-cache nil)
              spoken)
          (cl-letf (((symbol-function 'tts--speak)
                     (lambda (text)
                       (when (eq emacsvox-aural-submission-occasion 'navigation)
                         (push (list text emacsvox-aural-submission-module
                                     (plist-get emacsvox-aural-submission-facts :events))
                               spoken)))))
            (funcall-interactively 'query-replace "one\n" "new\n" nil nil nil backward))
          (should (equal (buffer-string) "draft new\nsecond line\n"))
          (should-not unread-command-events)
          (should (equal spoken '(("draft one" core (focus-entered))))))))))

(ert-deftest emacsvox-query-replace-graphical-count-comes-from-finished-command ()
  "Compare the actual edits, including undo and skipped matches, with the report."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (spec '((query-replace "draft" "ynn" 1 done)
                    (query-replace "draft" "ynn" 1 silent)
                    (query-replace "draft" "yn" 1 skipped)
                    (query-replace "draft" "q" 0 stopped)
                    (query-replace "draft" "yq" 1 stopped)
                    (query-replace "draft" "yunnn" 0 undo)
                    (query-replace "draft" "nnn" 0 none)
                    (query-replace "missing" "" 0 none)
                    (query-replace-regexp "dr.ft" "!" 3 done)
                    (replace-string "draft" "" 3 done)
                    (replace-regexp "dr.ft" "" 3 done)
                    (query-replace "draft" "ynn" 1 program)))
      (pcase-let ((`(,command ,from ,keys ,count ,kind) spec))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (buffer-enable-undo)
          (insert "draft one\ndraft two\ndraft last\n")
          (when (eq kind 'skipped) (put-text-property 1 6 'read-only t))
          (goto-char (point-min))
          (let ((query-replace-highlight t) (query-replace-lazy-highlight nil)
                (query-replace-skip-read-only t) (emacsvox-use-icons nil)
                (emacsvox-speak-messages (not (eq kind 'silent)))
                (emacsvox-last-message nil) (emacsvox-read-char-prompt-cache nil)
                (unread-command-events (string-to-list keys))
                (submit (symbol-function 'emacsvox-aural-submit))
                (completed (memq kind '(done silent skipped))) reports icons)
            (cl-letf (((symbol-function 'emacsvox-icon)
                       (lambda (icon) (push icon icons)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (content &rest args)
                         (let ((result (apply submit content args)))
                           (when (eq (plist-get args :occasion) 'state-change)
                             (push result reports))
                           result)))
                      ((symbol-function 'tts--speak) #'ignore))
              (if (eq kind 'program)
                  (funcall command from "final")
                (funcall-interactively command from "final")))
            (ert-info ((format "%S" spec))
              (should-not unread-command-events)
              (should (= count (how-many "final" (point-min) (point-max))))
              (should-not (memq 'task-done icons))
              (if (eq kind 'program) (should-not reports)
                (should (length= reports 1))
                (let* ((report (car reports))
                       (facts (emacsvox-aural-submission-facts report))
                       (context (emacsvox-aural-submission-context report))
                       (cues (mapcar #'emacsvox-aural-compatibility-action-value
                                     (emacsvox-aural-submission-compatibility-actions report))))
                  (should (equal (emacsvox-aural-submission-content report)
                                 (format "Replaced %d occurrence%s%s" count
                                         (if (= 1 count) "" "s")
                                         (if (eq kind 'skipped) " (skipped 1 read-only)" ""))))
                  (should (eq (plist-get context :module) 'core))
                  (should (eq (plist-get context :occasion) 'state-change))
                  (should (equal (plist-get facts :events)
                                 (if completed '(operation-completed) '(activity-ended))))
                  (should (equal cues
                                 (when (and completed (memq command '(query-replace query-replace-regexp)))
                                   '(task-done)))))))))))))

(ert-deftest emacsvox-occur-graphical-copies-protection-with-matches-and-context ()
  "Keep the raw text and targets while protecting speech in the result buffer."
  (skip-unless (display-graphic-p))
  (require 'replace)
  (let* ((tts-speaker-process (make-pipe-process :name "occur-test" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null")
         (tts-quiet nil) (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
         (emacsvox-aural-presentation-history-limit 20) (next-error-highlight nil)
         (list-matching-lines-jump-to-current-line nil))
    (unwind-protect
        (save-window-excursion
          (dolist (kind '(secret invisible property password visible))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (insert "context redvalue\nentry bluevalue tail\nentry public\n")
              (setq-local buffer-invisibility-spec '(fold))
              (let ((source (current-buffer))
                    (occur-excluded-properties (if (eq kind 'property) t occur-excluded-properties))
                    (result (generate-new-buffer-name "*Test Occur*"))
                    (emacsvox-aural-presentation-history nil)
                    (emacsvox-aural-diagnostic-log-file (make-temp-file "occur-log")) packets)
                (goto-char (point-min))
                (dolist (word '("redvalue" "bluevalue"))
                  (let* ((end (search-forward word)) (start (- end (length word))))
                    (pcase kind
                      ('secret (overlay-put (make-overlay start end) 'secret t))
                      ('invisible (overlay-put (make-overlay start end) 'invisible 'fold))
                      ('property (put-text-property start end 'secret t))
                      ('password (put-text-property start end 'eww-form '(:type "password")))
                      ('visible (overlay-put (make-overlay start end) 'invisible 'other)))))
                (unwind-protect
                    (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                              ((symbol-function 'process-send-string)
                               (lambda (_process packet) (push packet packets))))
                      (occur-1 "entry" 1 (list source) result)
                      (switch-to-buffer result)
                      (goto-char 1)
                      (forward-line 1)
                      (should (looking-at-p " *:context redvalue"))
                      (emacsvox-speak-line)
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                      (call-interactively #'occur-next)
                      (should (string-suffix-p "entry bluevalue tail"
                                               (buffer-substring (pos-bol) (pos-eol))))
                      (should (eq (marker-buffer (occur-mode-find-occurrence)) source))
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                      (call-interactively #'occur-next)
                      (should (string-suffix-p "entry public"
                                               (buffer-substring (pos-bol) (pos-eol))))
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                      (let ((sent (apply #'concat (nreverse packets)))
                            (log (with-temp-buffer
                                   (insert-file-contents emacsvox-aural-diagnostic-log-file)
                                   (buffer-string))))
                        (should (string-search "public" sent))
                        (should (string-search "tail" sent))
                        (should (string-search "context" sent))
                        (should emacsvox-aural-presentation-history)
                        (should (string-search "submission" log))
                        (dolist (word '("redvalue" "bluevalue"))
                          (if (eq kind 'visible)
                              (should (string-search word sent))
                            (dolist (output (list sent log emacsvox-aural-presentation-history))
                              (should-not (string-search word (format "%S" output))))))))
                  (when (get-buffer result) (kill-buffer result))
                  (delete-file emacsvox-aural-diagnostic-log-file))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-occur-graphical-protects-collected-backreferences ()
  "Speech must preserve protection when Occur extracts just a capture."
  (skip-unless (display-graphic-p))
  (require 'replace)
  (save-window-excursion
    (dolist (kind '(secret invisible))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "entry samplephrase\nentry public\n")
        (overlay-put (make-overlay 7 19) kind t)
        (let* ((pattern "entry \\(.*\\)") (collect "key \\1")
               (result (generate-new-buffer-name "*Test collection*"))
               (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
               (source (current-buffer)) before spoken)
          (unwind-protect
              (progn
                (goto-char 1)
                (re-search-forward pattern)
                (setq before (match-substitute-replacement collect))
                (should (equal before "key samplephrase"))
                (should-not (get-text-property 4 'emacsvox-aural--password-source before))
                (occur-1 pattern collect (list source) result)
                (switch-to-buffer result)
                (should (equal (buffer-string) "key samplephrase\nkey public\n"))
                (goto-char 1)
                (cl-letf (((symbol-function 'tts--speak)
                           (lambda (text) (push (emacsvox-aural--feedback-copy text) spoken))))
                  (emacsvox-speak-line)
                  (forward-line 1)
                  (emacsvox-speak-line))
                (should (string-match-p "public" (car spoken)))
                (should (string-match-p "hidden" (cadr spoken)))
                (should-not (string-search "samplephrase" (format "%S" spoken)))
                (with-current-buffer source
                  (goto-char 1)
                  (re-search-forward pattern)
                  (should (equal-including-properties
                           (match-substitute-replacement collect) before))))
            (when (get-buffer result) (kill-buffer result))))))))

(ert-deftest emacsvox-occur-graphical-private-isearch-survives-quoting-and-revert ()
  "A public copy of a hidden query must stay out of automatic feedback."
  (skip-unless (display-graphic-p))
  (require 'replace)
  (save-window-excursion
    (dolist (spec '((t nil) (t t) (nil nil) (nil t)))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "sample.phrase\nsecond sample.phrase here\n")
        (goto-char 1)
        (when (car spec) (overlay-put (make-overlay 1 (pos-eol)) 'secret t))
        (let* ((source (current-buffer))
               (old (get-buffer "*Occur*"))
               (search-ring nil) (regexp-search-ring nil) (next-error-last-buffer nil)
               (isearch-lazy-count nil) (isearch-lazy-highlight nil)
               (list-matching-lines-jump-to-current-line nil)
               (emacsvox-isearch--message-states nil) (emacsvox-use-icons nil)
               (emacsvox-last-message nil) (emacsvox-speak-messages t)
               (inhibit-message nil) spoken)
          (when old (with-current-buffer old (rename-buffer " *old occur*" t)))
          (unwind-protect
              (cl-letf (((symbol-function 'tts--speak)
                         (lambda (text) (push (emacsvox-aural--feedback-copy text) spoken)))
                        ((symbol-function 'emacsvox--announce-message)
                         (lambda (text &rest _) (push text spoken))))
                (isearch-mode t)
                (call-interactively #'isearch-yank-line)
                (setq spoken nil)
                (let ((this-command 'isearch-occur)
                      (current-prefix-arg (when (cadr spec) '(4))))
                  (call-interactively #'isearch-occur))
                (should (get-buffer "*Occur*"))
                (switch-to-buffer "*Occur*")
                (when (derived-mode-p 'occur-mode) (revert-buffer t t))
                (goto-char 1)
                (emacsvox-speak-line)
                (if (cadr spec)
                    (progn
                      (should (equal (buffer-string) "sample.phrase\nsample.phrase\n"))
                      (forward-line 1)
                      (emacsvox-speak-line))
                  (call-interactively #'occur-next)
                  (call-interactively #'occur-next)
                  (should (string-suffix-p "second sample.phrase here"
                                           (buffer-substring (pos-bol) (pos-eol)))))
                (let ((text (mapconcat #'identity spoken " ")))
                  (should (string-search "2 matches" text))
                  (if (car spec)
                      (progn (should (string-match-p "hidden" text))
                             (should-not (string-search "sample" text)))
                    (should (string-search "sample.phrase" text)))))
            (with-current-buffer source (when isearch-mode (isearch-done)))
            (when (get-buffer "*Occur*") (kill-buffer "*Occur*"))
            (when old (with-current-buffer old (rename-buffer "*Occur*")))))))))

(ert-deftest emacsvox-occur-graphical-visit-speaks-source-with-query-protection ()
  "Visit actual markers without exposing a protected query in the source."
  (skip-unless (display-graphic-p))
  (require 'replace)
  (save-window-excursion
    (dolist (command '(occur-mode-goto-occurrence
                       occur-mode-goto-occurrence-other-window occur-next-error))
      (dolist (protected '(t nil))
        (delete-other-windows)
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "entry apple\nnone\nsecond entry pear\nmore\n")
          (goto-char 1)
          (let ((source (current-buffer))
                (output (generate-new-buffer-name "*Test Occur*"))
                (last-nonmenu-event nil) (next-error-highlight nil)
                (next-error-last-buffer nil) (list-matching-lines-jump-to-current-line nil)
                (emacsvox-use-icons nil) (emacsvox-speak-messages nil) spoken)
            (unwind-protect
                (progn
                  (occur-1 (if protected (propertize "entry" 'secret t) "entry")
                           0 (list source) output)
                  (switch-to-buffer output)
                  (goto-char 1)
                  (forward-line (if (eq command 'occur-next-error) 1 2))
                  (let ((this-command command))
                    (cl-letf (((symbol-function 'tts--speak)
                               (lambda (text)
                                 (push (list (emacsvox-aural--feedback-copy text)
                                             emacsvox-aural-submission-module
                                             emacsvox-aural-submission-occasion
                                             (plist-get emacsvox-aural-submission-facts :events))
                                       spoken))))
                      (call-interactively command)))
                  (ert-info ((format "%s, protected %S" command protected))
                    (should (eq (window-buffer) source))
                    (should (= (window-point) 25))
                    (should (equal spoken
                                   (list (list (if protected
                                                   "Hidden match, line 3, column 7"
                                                 "second entry pear")
                                               'core 'navigation '(focus-entered)))))))
              (when (get-buffer output) (kill-buffer output)))))))))

(ert-deftest emacsvox-occur-graphical-next-error-reads-destination-once ()
  "Read the selected source before a preview restores the original window."
  (skip-unless (display-graphic-p))
  (require 'replace)
  (save-window-excursion
    (dolist (case '((next-error 2) (previous-error 1) (first-error 2)
                    (next-error-no-select 2) (previous-error-no-select 1)))
      (dolist (protected '(nil t))
        (delete-other-windows)
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "entry apple\nnone\nsecond entry pear\nmore\n")
          (goto-char 13)
          (let ((source (current-buffer))
                (output (generate-new-buffer-name "*Test Occur*"))
                (this-command (car case)) (current-prefix-arg (cadr case))
                (next-error-last-buffer nil) (next-error-verbose nil)
                (next-error-highlight nil) (next-error-highlight-no-select nil)
                (list-matching-lines-jump-to-current-line nil)
                (emacsvox-use-icons nil) (emacsvox-speak-messages nil) spoken)
            (unwind-protect
                (with-temp-buffer
                  (insert "unrelated text")
                  (occur-1 (if protected (propertize "entry" 'secret t) "entry")
                           0 (list source) output)
                  (setq next-error-last-buffer (get-buffer output))
                  (with-current-buffer next-error-last-buffer
                    (goto-char (if (= current-prefix-arg 1) (point-max) (point-min))))
                  (let ((origin (if protected source (current-buffer))))
                    (switch-to-buffer origin)
                    (cl-letf (((symbol-function 'tts--speak)
                               (lambda (text)
                                 (push (list (emacsvox-aural--feedback-copy text)
                                             emacsvox-aural-submission-module
                                             emacsvox-aural-submission-occasion
                                             (plist-get emacsvox-aural-submission-facts :events))
                                       spoken))))
                      (call-interactively this-command))
                    (ert-info ((format "%S, protected %S" case protected))
                      (should (eq (window-buffer)
                                  (if (memq this-command '(next-error-no-select
                                                           previous-error-no-select))
                                      origin source)))
                      (should (seq-some (lambda (win) (= (window-point win) 25))
                                        (get-buffer-window-list source)))
                      (should (equal spoken
                                     (list (list (if protected
                                                     "Hidden match, line 3, column 7"
                                                   "second entry pear")
                                                 'core 'navigation '(focus-entered))))))))
              (when (get-buffer output) (kill-buffer output)))))))))

(ert-deftest emacsvox-occur-navigation-follows-actual-matches ()
  "Check repeated matches, counts, no movement and the final boundary."
  (require 'replace)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "entry and entry\nother entry\n")
      (let ((output (generate-new-buffer-name "*Test Occur*"))
            (next-error-last-buffer nil) (emacsvox-use-icons nil)
            (list-matching-lines-jump-to-current-line nil)
            (emacsvox-speak-messages nil) (emacsvox-show-point nil)
            (submit (symbol-function 'emacsvox-aural-submit)))
        (unwind-protect
            (progn
              (occur-1 "entry" 0 (list (current-buffer)) output)
              (switch-to-buffer output)
              (goto-char (point-min))
              (dolist (case '((occur-next 0 nil) (occur-next -1 nil)
                              (occur-next 1 " and entry")
                              (occur-next 1 "")
                              (occur-prev 1 " and entry")
                              (occur-prev -1 nil) (occur-prev 0 nil)
                              (occur-next 2 "") (occur-next 1 boundary)))
                (pcase-let ((`(,this-command ,current-prefix-arg ,expected) case)
                            (start (point)) (reports nil))
                  (ert-info ((format "%S" case))
                    (cl-letf (((symbol-function 'tts--speak) #'ignore)
                              ((symbol-function 'emacsvox-aural-submit)
                               (lambda (&rest args) (car (push (apply submit args) reports)))))
                      (if (eq expected 'boundary)
                          (should-error (call-interactively this-command) :type 'user-error)
                        (call-interactively this-command)))
                    (if (not (stringp expected))
                        (progn (should (= (point) start)) (should-not reports))
                      (should (equal (buffer-substring-no-properties (point) (pos-eol)) expected))
                      (should (length= reports 1))
                      (let* ((report (car reports))
                             (context (emacsvox-aural-submission-context report))
                             (plans (emacsvox-aural-submission-plans report)))
                        (should (eq (plist-get context :module) 'core))
                        (should (eq (plist-get context :occasion) 'navigation))
                        (should (memq 'focus-entered
                                      (plist-get (emacsvox-aural-submission-facts report) :events)))
                        (should (seq-some
                                 (lambda (plan)
                                   (memq 'point-located
                                         (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                    :events)))
                                 plans))
                        (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                                               (emacsvox-aural-submission-compatibility-actions report))
                                       '(large-movement)))))))))
          (when (get-buffer output) (kill-buffer output)))))))

(ert-deftest emacsvox-occur-graphical-previews-use-the-temporary-source-window ()
  "Each preview reads its source and keeps focus in the listing."
  (skip-unless (display-graphic-p))
  (require 'replace)
  (save-window-excursion
    (dolist (protected '(nil t))
      (delete-other-windows)
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "entry apple\nnone\nsecond entry pear\nmore\n")
        (let* ((source (current-buffer)) (output (generate-new-buffer-name "*Test Occur*"))
               (list-matching-lines-jump-to-current-line nil)
               (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
               (next-error-last-buffer nil) (next-error-highlight-no-select nil)
               (this-command 'occur-mode-display-occurrence)
               (submit (symbol-function 'emacsvox-aural-submit))
               (spoken nil) (visits nil)
               (occur-mode-find-occurrence-hook
                (list (lambda () (push (window-point) visits)))))
          (unwind-protect
              (progn
                (occur-1 (if protected (propertize "entry" 'secret t) "entry")
                         0 (list source) output)
                (switch-to-buffer output)
                (goto-char 1)
                (cl-letf (((symbol-function 'tts--speak) #'ignore)
                          ((symbol-function 'emacsvox-aural-submit)
                           (lambda (&rest args) (car (push (apply submit args) spoken)))))
                  (should-error (call-interactively this-command))
                  (should-not spoken)
                  (dolist (line '(1 2 2))
                    (goto-char 1)
                    (forward-line line)
                    (let ((start (point)))
                      (call-interactively this-command)
                      (should (eq (window-buffer) (get-buffer output)))
                      (should (= (point) start))
                      (should (= (window-point (get-buffer-window source))
                                 (if (= line 1) 1 25))))))
                (should (equal visits '(25 25 1)))
                (should (equal (mapcar #'emacsvox-aural-submission-content (reverse spoken))
                               (if protected
                                   '("Hidden match, line 1, column 0"
                                     "Hidden match, line 3, column 7"
                                     "Hidden match, line 3, column 7")
                                 '("entry apple" "second entry pear" "second entry pear"))))
                (dolist (report spoken)
                  (let ((actions (emacsvox-aural-submission-compatibility-actions report)))
                    (should (eq (emacsvox-aural-submission-lane report) 'main))
                    (should (equal (mapcar #'emacsvox-aural-compatibility-action-value actions)
                                   '(open-object)))
                    (should (eq (emacsvox-aural-compatibility-action-phase (car actions))
                                'before)))))
            (when (get-buffer output) (kill-buffer output))))))))

(ert-deftest emacsvox-occur-graphical-result-follows-count-and-opened-buffer ()
  "Repeated searches report the count even if the previous result was identical."
  (skip-unless (display-graphic-p))
  (require 'replace)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "entry apple\nentry pear\n")
      (let ((source (current-buffer)) (old (get-buffer "*Occur*"))
            (isearch-lazy-count nil) (isearch-lazy-highlight nil)
            (search-ring nil) (regexp-search-ring nil)
            (next-error-last-buffer nil) (emacsvox-last-message nil)
            (emacsvox-use-icons nil) (list-matching-lines-jump-to-current-line nil)
            (submit (symbol-function 'emacsvox-aural-submit)))
        (when old (with-current-buffer old (rename-buffer " *saved occur*" t)))
        (unwind-protect
            (dolist (case '((occur "entry" 2) (occur "entry" 2)
                            (isearch-occur "entry" 2 protected)
                            (isearch-occur "missing" 0 protected)
                            (isearch-occur "missing" 0)))
              (switch-to-buffer source)
              (goto-char (point-min))
              (pcase-let* ((`(,this-command ,word ,count ,private) case)
                           (query (if private (propertize word 'secret t) word))
                           (reports nil))
                (when (eq this-command 'isearch-occur)
                  (isearch-mode t)
                  (isearch-process-search-string query query))
                (cl-letf (((symbol-function 'tts--speak) #'ignore)
                          ((symbol-function 'emacsvox-aural-submit)
                           (lambda (&rest args) (car (push (apply submit args) reports)))))
                  (if (eq this-command 'occur)
                      (funcall-interactively this-command query 0)
                    (call-interactively this-command)))
                (ert-info ((format "%S" case))
                  (should (eq (not (get-buffer "*Occur*")) (zerop count)))
                  (should (length= reports 1))
                  (let* ((report (car reports))
                         (status (emacsvox-aural-submission-content report))
                         (actions (emacsvox-aural-submission-compatibility-actions report)))
                    (should (eq (emacsvox-aural-submission-lane report) 'main))
                    (should (string-search (if (zerop count) "no matches" "2 matches") status))
                    (should (eq (not (string-search word status)) (and private t)))
                    (should (equal (mapcar #'emacsvox-aural-compatibility-action-value actions)
                                   (if (zerop count) '(search-miss) '(open-object))))))))
          (with-current-buffer source (when isearch-mode (isearch-done)))
          (when (get-buffer "*Occur*") (kill-buffer "*Occur*"))
          (when old (with-current-buffer old (rename-buffer "*Occur*"))))))))

(ert-deftest emacsvox-isearch-graphical-query-and-hit-share-one-submission ()
  "Read a recalled or yanked query once, preserving distinct context."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (count '(nil t))
      (dolist (case '((isearch-yank-line nil "one alpha" (search-hit yank-object))
                      (isearch-yank-word nil "one alpha, one" (search-hit yank-object))
                      (isearch-yank-kill "absent" "No match, absent" (search-miss yank-object))
                      (isearch-ring-retreat "one alpha" "one alpha" (search-hit item))
                      (isearch-ring-advance "one alpha" "one alpha" (search-hit item) edit)
                      (isearch-ring-retreat nil "Search history is empty" (search-miss))
                      (isearch-ring-retreat nil "one final" (search-hit) active)
                      (isearch-yank-line nil "Nothing to yank" (search-miss) end)))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "one alpha\none final\n")
          (pcase-let* ((`(,this-command ,entry ,expected ,cues ,start) case)
                       (search-ring (when entry (list entry))) (regexp-search-ring nil)
                       (kill-ring search-ring) (kill-ring-yank-pointer nil)
                       (search-ring-update (not (eq start 'edit)))
                       (search-ring-yank-pointer nil) (interprogram-paste-function nil)
                       (isearch-lazy-count count) (isearch-lazy-highlight nil)
                       (emacsvox-last-message nil) (unread-command-events nil)
                       (submit (symbol-function 'emacsvox-aural-submit))
                       (emacsvox-use-icons nil) (reports nil) (spoken nil))
            (goto-char (if (eq start 'end) (point-max) (point-min)))
            (unwind-protect
                (cl-letf (((symbol-function 'tts--speak)
                           (lambda (text) (push text spoken))))
                  (isearch-mode t)
                  (when (eq start 'active) (isearch-yank-string "one"))
                  (setq spoken nil)
                  (cl-letf (((symbol-function 'emacsvox-aural-submit)
                             (lambda (&rest args) (car (push (apply submit args) reports)))))
                    (minibuffer-with-setup-hook
                        (lambda () (setq unread-command-events (list ?\r)))
                      (call-interactively this-command)))
                  (ert-info ((format "%S, counts %S" case count))
                    (should (length= reports 1))
                    (let* ((report (car reports))
                           (text (emacsvox-aural-submission-content report))
                           (actions (emacsvox-aural-submission-compatibility-actions report)))
                      (should (equal text expected))
                      (should (eq (emacsvox-aural-submission-lane report) 'main))
                      (should (equal (mapcar #'emacsvox-aural-compatibility-action-value actions)
                                     cues))
                      (when (cdr cues)
                        (should (eq (emacsvox-aural-compatibility-action-phase (cadr actions))
                                    'after))))
                    ;; Editing legitimately reads the initial minibuffer contents too.
                    (unless (eq start 'edit) (should (equal spoken (list expected))))))
              (when isearch-mode (isearch-done)))))))))

(provide 'emacsvox-search-tests)
;;; emacsvox-search-tests.el ends here
