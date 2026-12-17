;;; emacsvox-ispell-tests.el --- Ispell advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Ispell advice.

;;; Code:

(require 'ert)
(require 'ispell)
(defvar ispell-save-corrections-as-abbrevs)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-ispell.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--ispell-target-arglists
  '((ispell-command-loop (miss guess word start end))
    (ispell-comments-and-strings (&optional start end))
    (ispell-help nil)
    (ispell-buffer nil)
    (ispell-region (reg-start reg-end &optional recheckp shift))
    (ispell-word (&optional following quietly continue region)))
  "Current Emacs 31 Ispell targets and their native arguments.")

(defconst emacsvox-test--ispell-simple-advice
  '((ispell-command-loop
     :around emacsvox--advice-ispell-command-loop-around)
    (ispell-help :before emacsvox--advice-ispell-help-before))
  "Directly migrated simple Ispell advice.")

(defconst emacsvox-test--ispell-session-advice
  '((ispell-comments-and-strings
     :around emacsvox--advice-ispell-comments-and-strings-around)
    (ispell-buffer :around emacsvox--advice-ispell-buffer-around)
    (ispell-region :around emacsvox--advice-ispell-region-around))
  "Directly migrated Ispell session advice.")

(ert-deftest emacsvox-ispell-emacs31-target-contracts ()
  "Every advised Ispell target exists with its Emacs 31 arguments."
  (dolist (entry emacsvox-test--ispell-target-arglists)
    (pcase-let ((`(,target ,arguments) entry))
      (should (fboundp target))
      (should-not (or (get target 'obsolete)
                      (get target 'byte-obsolete-info)))
      (should (equal (help-function-arglist target t) arguments)))))

(ert-deftest emacsvox-ispell-simple-advice-is-directly-registered ()
  "Simple Ispell advice uses native advice directly."
  (dolist (entry emacsvox-test--ispell-simple-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ispell-session-advice-is-directly-registered ()
  "Ispell session advice uses native advice directly."
  (dolist (entry emacsvox-test--ispell-session-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ispell-command-loop-uses-native-arguments ()
  "Correction feedback receives choices and source bounds directly."
  (with-temp-buffer
    (insert "bad line")
    (let (spoken)
      (cl-letf (((symbol-function 'tts-set-punctuations)
                 (lambda (&rest _)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (setq spoken text))))
        (emacsvox--advice-ispell-command-loop-before
         '("good" "best") nil "bad" 1 4))
      (should
       (equal
        (substring-no-properties spoken)
        (concat
         "bad line\n"
         "Choose by key.\n"
         "0 good\n"
         "1 best\n"
         "Space keeps the spelling.")))
      (should (eq (get-text-property 0 'personality spoken) 'voice-bolden))
      (should-not (get-text-property 3 'personality spoken)))))

(ert-deftest emacsvox-ispell-checking-retains-original-voices ()
  "Keeping a spelling must keep every voice in the document."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil)
        ;; Ispell's non-graphical fallback can reinsert the word as
        ;; plain text.  Exercise its ordinary overlay on a real frame.
        (ispell-highlight-p (and (display-graphic-p) ispell-highlight-p))
        (tts-quiet t) (emacsvox-use-icons nil)
        (emacsvox-speak-messages nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert "Some mispeled text today.")
            (put-text-property 10 14 'personality 'inaudible)
            (goto-char 8)
            (set-buffer-modified-p nil)
            (let ((before (buffer-string))
                  (unread-command-events (list ?\s 7)))
              (call-interactively #'ispell-word)
              (should (= (point) 8))
              (should-not (buffer-modified-p))
              (should (equal (buffer-string) before))
              ;; An overlay can leave stickiness metadata.  Compare
              ;; the actual voice of every character.
              (dotimes (i (length before))
                (should (eq (get-text-property (1+ i) 'personality)
                            (get-text-property i 'personality before)))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(defun emacsvox-test--ispell-protected-check (command keys original expected)
  "Run COMMAND with KEYS on marked ORIGINAL and check the resulting EXPECTED."
  (unless (and (executable-find "hunspell")
               (file-exists-p "/usr/share/hunspell/en_AU.dic"))
    (ert-skip "Needs Hunspell with en_AU"))
  (unless (boundp 'tts-default-voice) (require 'plain-voices))
  (let* ((tts-speaker-process (make-pipe-process :name "spell" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages t)
         (emacsvox-aural-presentation-history-limit 40)
         (emacsvox-aural-presentation-history nil)
         (queue (symbol-function 'tts--protocol-queue-text))
         (send (symbol-function 'process-send-string))
         (ispell-program-name "hunspell") (ispell-dictionary "en_AU")
         (ispell-save-corrections-as-abbrevs nil) (ispell-quietly nil)
         (ispell-highlight-p (and (display-graphic-p) ispell-highlight-p))
         (ispell-process nil) (text-mode-hook nil) (minibuffer-history nil)
         (log-start (with-current-buffer (messages-buffer) (point-max)))
         packets)
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert "Some " original " text.")
            (put-text-property 9 10 'secret ?*)
            (goto-char 8)
            (let ((unread-command-events
                   (append (listify-key-sequence (kbd keys)) '(?x 7))))
              (cl-letf (((symbol-function 'process-send-string)
                         (lambda (process text)
                           (unless (eq process tts-speaker-process)
                             (funcall send process text))))
                        ((symbol-function 'tts--protocol-queue-text)
                         (lambda (text) (push text packets) (funcall queue text))))
                (call-interactively command)
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process)))
            (should (equal (buffer-string) (concat "Some " expected " text.")))
            (let ((case-fold-search t)
                  (speech (apply #'concat (nreverse packets))))
              (should (string-search "hidden" speech))
              (dolist (text
                       (list speech
                             (prin1-to-string emacsvox-aural-presentation-history)
                             (with-current-buffer (messages-buffer)
                               (emacsvox-aural--describe-passwords
                                (buffer-substring log-start (point-max))))))
                (should-not (string-match-p
                             (regexp-opt (list original "misspelled" "dispelled")) text))))
            (unless (equal original expected)
              ;; The new letters no longer correspond to the marked part.
              (dotimes (i (length expected))
                (should (emacsvox-aural--password-at-p (+ 6 i))))
              (should-not (emacsvox-aural--password-at-p (+ 6 (length expected))))
              (goto-char (+ 6 (length expected)))
              (insert-and-inherit "!")
              (should-not (emacsvox-aural--password-at-p (1- (point)))))))
      (when (process-live-p ispell-process) (delete-process ispell-process))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-ispell-correct-word-keeps-marked-letters-private ()
  "The native status must respect the source before reaching Messages."
  (emacsvox-test--ispell-protected-check 'ispell-word "" "xylophone" "xylophone"))

(ert-deftest emacsvox-ispell-chosen-replacement-keeps-marked-letters-private ()
  "Both word and buffer checking should protect the actual insertion."
  (dolist (command '(ispell-buffer ispell-word))
    (ert-info ((symbol-name command))
      (emacsvox-test--ispell-protected-check command "0" "mispeled" "misspelled"))))

(ert-deftest emacsvox-ispell-saved-abbreviation-keeps-marked-letters-private ()
  "Protect the confirmation without disabling deliberate abbreviation saving."
  (skip-unless (fboundp 'ispell--maybe-save-correction-abbrev))
  (dolist (command '(ispell-word ispell-buffer))
    (let ((global-abbrev-table (make-abbrev-table)) (save-abbrevs nil))
      (emacsvox-test--ispell-protected-check command "C-u 0" "mispeled" "misspelled")
      (should (equal-including-properties
               (abbrev-expansion "mispeled" global-abbrev-table) "misspelled")))))

(ert-deftest emacsvox-ispell-manual-replacement-keeps-marked-letters-private ()
  "Read a replacement prompt without disclosing its editable default."
  (skip-unless (display-graphic-p))
  (emacsvox-test--ispell-protected-check
   'ispell-word "r M-DEL t e x t RET" "mispeled" "text"))

(ert-deftest emacsvox-ispell-choices-use-source-voices-and-spelling-facts ()
  "Check the context, target and correction keys in the delivered prompt."
  (require 'emacsvox-flyspell)
  (let* ((tts-speaker-process (make-pipe-process :name "ispell" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
         (queue (symbol-function 'tts--protocol-queue-text)))
    (unwind-protect
        (dolist (case '(plain muted face nearby folded protected flagged))
          (ert-info ((symbol-name case))
            (with-temp-buffer
              (insert "Some mispeled text.")
              (goto-char 8)
              (setq-local voice-lock-mode t)
              (setq-local voice-setup-local-map (make-hash-table :test #'eq))
              (puthash 'bold 'inaudible voice-setup-local-map)
              (pcase case
                ('muted (put-text-property 6 14 'personality 'inaudible))
                ('face (put-text-property 6 14 'face 'bold))
                ('nearby (put-text-property 15 19 'face 'bold))
                ('folded (overlay-put (make-overlay 15 19) 'invisible t))
                ('protected (overlay-put (make-overlay 7 10) 'secret ?*))
                ('flagged
                 (setq-local flyspell-mode t)
                 (make-flyspell-overlay 6 14 'flyspell-incorrect 'highlight)))
              (let ((emacsvox-aural-presentation-history nil)
                    (emacsvox-aural-presentation-history-limit 10)
                    (emacsvox-use-icons (eq case 'flagged))
                    (emacsvox-flyspell-use-earcon t)
                    (tts-punctuation-mode 'none) spoken packets)
                (cl-letf (((symbol-function 'process-send-string)
                           (lambda (_ text) (push text packets)))
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text) (push text spoken) (funcall queue text))))
                  (emacsvox--advice-ispell-command-loop-before
                   '("misspelled") nil "mispeled" 6 14)
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (let* ((wire (apply #'concat (nreverse spoken)))
                       (record (emacsvox-aural-last-presentation))
                       (plans (emacsvox-aural-presentation-record-effective-plans record))
                       (context (emacsvox-aural-concrete-plan-context (car plans))))
                  (should (string-search "Some" wire))
                  (should-not (string-search "/help." (apply #'concat packets)))
                  (if (eq case 'protected)
                      (progn
                        (should-not (string-search "misspelled" wire))
                        (should (string-search "hidden text" wire))
                        (should-not (string-search "misspelled" (prin1-to-string record))))
                    (should (string-search "misspelled" wire)))
                  (if (memq case '(muted face protected))
                      (should-not (string-search "mispeled" wire))
                    (should (string-search "mispeled" wire)))
                  (if (memq case '(nearby folded))
                      (should-not (string-search "text" wire))
                    (should (string-search "text" wire)))
                  (should (eq tts-punctuation-mode 'none))
                  (should (eq (plist-get context :module) 'ispell))
                  (should (eq (plist-get context :occasion) 'notification))
                  (when (eq case 'plain)
                    (should
                     (cl-some
                      (lambda (plan)
                        (memq 'spelling-error-located
                              (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
                      plans))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-ispell-choices-leave-newline-syntax-alone ()
  "A correction prompt must leave the shared syntax table alone."
  (let* ((table (standard-syntax-table))
         (before (aref table ?\n))
         (tts-quiet t))
    (unwind-protect
        (with-temp-buffer
          (insert "bad line")
          (emacsvox--advice-ispell-command-loop-before '("good") nil "bad" 1 4)
          (should (equal before (aref table ?\n))))
      (unless (equal before (aref table ?\n))
        (set-char-table-range table ?\n before)))))

(ert-deftest emacsvox-ispell-choice-keys-match-native-command-loop ()
  "Correction labels skip keys reserved for native Ispell commands."
  (should
   (equal
    (mapcar
     #'single-key-description
     (emacsvox-ispell--choice-keys 16))
    '("0" "1" "2" "3" "4" "5" "6" "7"
      "8" "9" ":" ";" "<" "=" ">" "@"))))

(ert-deftest emacsvox-ispell-large-choice-list-remains-actionable ()
  "Large correction lists speak a bounded set with usable keys."
  (with-temp-buffer
    (insert "bad line")
    (let ((choices
           (mapcar
            (lambda (number) (format "choice-%d" number))
            (number-sequence 0 14)))
          spoken)
      (cl-letf (((symbol-function 'tts-set-punctuations)
                 (lambda (&rest _)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (setq spoken text))))
        (emacsvox--advice-ispell-command-loop-before
         choices nil "bad" 1 4))
      (setq spoken (substring-no-properties spoken))
      (should
       (string-match-p
        "15 corrections available; speaking the first 8\\." spoken))
      (should (string-match-p "Choose by key\\.\n0 choice-0" spoken))
      (should (string-match-p "7 choice-7" spoken))
      (should-not (string-match-p "choice-8" spoken))
      (should (string-suffix-p "Space keeps the spelling." spoken)))))

(ert-deftest emacsvox-ispell-command-loop-protects-correction-speech ()
  "Prompt feedback cannot interrupt the spoken correction choices."
  (with-temp-buffer
    (insert "bad line")
    (let ((emacsvox-speak-messages t)
          (tts-stop-immediately t)
          events)
      (cl-letf (((symbol-function 'tts-set-punctuations)
                 (lambda (&rest _)))
                ((symbol-function 'tts-speak)
                 (lambda (text)
                   (push
                    (list
                     'speak (substring-no-properties text)
                     tts-stop-immediately)
                    events))))
        (should
         (eq
          'selected
          (emacsvox--advice-ispell-command-loop-around
           (lambda (&rest _)
             (push
              (list
               'prompt emacsvox-speak-messages tts-stop-immediately)
              events)
             (when emacsvox-speak-messages
               (tts-speak "key"))
             'selected)
           '("good") nil "bad" 1 4))))
      (should
       (equal
        (nreverse events)
        '((speak
           "bad line\nChoose by key.\n0 good\nSpace keeps the spelling."
           t)
          (prompt nil t)))))))

(ert-deftest emacsvox-ispell-help-feedback-remains-unconditional ()
  "Ispell help continues to speak for internal invocations."
  (let ((ems--interactive-fn-name nil)
        spoken)
    (cl-letf (((symbol-function 'documentation)
               (lambda (_function) "Ispell help"))
              ((symbol-function 'tts-speak)
               (lambda (text) (setq spoken text))))
      (emacsvox--advice-ispell-help-before))
    (should (equal spoken "Ispell help"))))

(ert-deftest emacsvox-ispell-region-runs-once-with-interactive-feedback ()
  "Interactive region checking runs once, silenced, then cues completion."
  (let ((ems--interactive-fn-name 'ispell-region)
        (emacsvox-speak-messages t)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should
       (eq
        'region-result
        (emacsvox--advice-ispell-region-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push
            (list
             'call arguments inhibit-message emacsvox-speak-messages)
            events)
           'region-result)
         1 9 t 2))))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((call (1 9 t 2) t nil) (icon task-done))))))

(ert-deftest emacsvox-ispell-session-programmatic-call-is-quiet ()
  "Programmatic session checking runs once without completion feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should
       (eq
        'comments-result
        (emacsvox--advice-ispell-comments-and-strings-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push (list 'call arguments) events)
           'comments-result)
         3 12))))
    (should (= calls 1))
    (should (equal events '((call (3 12)))))))

(ert-deftest emacsvox-ispell-word-advice-is-directly-registered ()
  "Ispell word advice uses native advice directly."
  (should
   (advice-member-p
    #'emacsvox--advice-ispell-word-around
    'ispell-word)))

(ert-deftest emacsvox-ispell-word-runs-once-with-interactive-feedback ()
  "Interactive word checking runs once and preserves feedback order."
  (let ((ems--interactive-fn-name 'ispell-word)
        (emacsvox-speak-messages t)
        (calls 0)
        events)
    (cl-progv '(emacsvox-last-message) '("stale")
      (cl-letf (((symbol-function 'emacsvox-speak-message-again)
                 (lambda () (push 'speak-message events)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events))))
        (should
         (eq
          'word-result
          (emacsvox--advice-ispell-word-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push
              (list
               'call arguments inhibit-message
               emacsvox-speak-messages
               (symbol-value 'emacsvox-last-message))
              events)
             'word-result)
           t nil 'continue t)))))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((call (t nil continue t) t nil nil)
        speak-message
        (icon task-done))))))

(ert-deftest emacsvox-ispell-word-programmatic-call-is-quiet ()
  "Programmatic word checking runs once without changing message state."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        events)
    (cl-progv '(emacsvox-last-message) '("stale")
      (cl-letf (((symbol-function 'emacsvox-speak-message-again)
                 (lambda () (push 'speak-message events)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events))))
        (should
         (eq
          'word-result
          (emacsvox--advice-ispell-word-around
           (lambda (&rest arguments)
             (cl-incf calls)
             (push (list 'call arguments) events)
             'word-result)
           nil t))))
      (should
       (equal (symbol-value 'emacsvox-last-message) "stale")))
    (should (= calls 1))
    (should (equal events '((call (nil t)))))))

(provide 'emacsvox-ispell-tests)
;;; emacsvox-ispell-tests.el ends here
