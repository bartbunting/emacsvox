;;; emacsvox-ispell-tests.el --- Ispell advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Ispell advice.

;;; Code:

(require 'ert)
(require 'ispell)
(defvar ispell-save-corrections-as-abbrevs)
(defvar message-auto-save-directory)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-ispell.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--ispell-target-arglists
  '((ispell-command-loop (miss guess word start end))
    (ispell-comments-and-strings (&optional start end))
    (ispell-comment-or-string-at-point nil)
    (ispell nil)
    (ispell-continue nil)
    (ispell-complete-word (&optional interior-frag))
    (ispell-get-word (following &optional extra-otherchars))
    (ispell-help nil)
    (ispell-buffer nil)
    (ispell-message nil)
    (ispell-buffer-with-debug (&optional append))
    (ispell-region (reg-start reg-end &optional recheckp shift))
    (ispell-word (&optional following quietly continue region)))
  "Current Emacs 31 Ispell targets and their native arguments.")

(defconst emacsvox-test--ispell-simple-advice
  '((ispell-command-loop
     :around emacsvox--advice-ispell-command-loop-around)
    (ispell-complete-word :around emacsvox--advice-ispell-complete-word-around)
    (ispell-get-word :filter-return emacsvox-ispell--completion-word)
    (ispell-help :before emacsvox--advice-ispell-help-before))
  "Directly migrated simple Ispell advice.")

(defconst emacsvox-test--ispell-session-advice
  '((ispell-comments-and-strings
     :around emacsvox--advice-ispell-comments-and-strings-around)
    (ispell-comment-or-string-at-point
     :around emacsvox--advice-ispell-comment-or-string-at-point-around)
    (ispell :around emacsvox--advice-ispell-around)
    (ispell-continue :around emacsvox--advice-ispell-continue-around)
    (ispell-buffer :around emacsvox--advice-ispell-buffer-around)
    (ispell-message :around emacsvox--advice-ispell-message-around)
    (ispell-buffer-with-debug :around emacsvox--advice-ispell-buffer-with-debug-around)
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
        (ispell-highlight-p 'block)
        (tts-quiet t) (emacsvox-use-icons nil)
        (emacsvox-speak-messages nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert "Some mispeled text today.")
            (put-text-property 7 9 'secret ?*)
            (put-text-property 10 14 'personality 'inaudible)
            (goto-char 8)
            (set-buffer-modified-p nil)
            (let ((before (buffer-string))
                  (inside (copy-marker 11))
                  (tick (buffer-chars-modified-tick))
                  (unread-command-events (list ?\s 7)))
              (call-interactively #'ispell-word)
              (should (= (point) 8))
              (should (= tick (buffer-chars-modified-tick)))
              (should (= (marker-position inside) 11))
              (should (eq (get-text-property 7 'secret) ?*))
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
         (ispell-highlight-p t)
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
              (should (string-search original (downcase speech)))
              (should (string-search expected (downcase speech)))
              (dolist (text
                       (list (prin1-to-string emacsvox-aural-presentation-history)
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
        (dolist (case '(plain muted face nearby folded protected password flagged))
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
                ('password (put-text-property 6 14 'emacsvox-aural--password-source 'concealed))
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
                  (if (eq case 'password)
                      (should-not (string-search "misspelled" wire))
                    (should (string-search "misspelled" wire)))
                  (when (memq case '(protected password))
                    (should-not (string-search "misspelled" (prin1-to-string record)))
                    (should-not (string-search "mispeled" (prin1-to-string record))))
                  (if (memq case '(muted face password))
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

(ert-deftest emacsvox-ispell-checks-preserve-arguments-and-result ()
  "Keep the original bounds and return value for Lisp and interactive callers."
  (pcase-dolist
      (`(,target ,advice ,arguments)
       '((ispell emacsvox--advice-ispell-around nil)
         (ispell-message emacsvox--advice-ispell-message-around nil)
         (ispell-region emacsvox--advice-ispell-region-around (1 9 t 2))
         (ispell-word emacsvox--advice-ispell-word-around (t nil nil t))
         (ispell-comment-or-string-at-point
          emacsvox--advice-ispell-comment-or-string-at-point-around nil)
         (ispell-continue emacsvox--advice-ispell-continue-around nil)
         (ispell-buffer-with-debug emacsvox--advice-ispell-buffer-with-debug-around (t))
         (ispell-comments-and-strings emacsvox--advice-ispell-comments-and-strings-around
                                      (3 12))))
    (dolist (invoke '(t nil))
      (let ((ems--interactive-fn-name (and invoke target))
            (emacsvox-speak-messages t) (emacsvox-last-message "previous")
            (inhibit-message nil) calls feedback)
        (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                   (lambda (&rest options)
                     (push (plist-get options :module) feedback)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest _) (ert-fail "Replayed an unrelated result"))))
          (with-temp-buffer
            (insert "Some sample text.")
            (should (eq 'original-result
                        (apply advice
                               (lambda (&rest args)
                                 (when (and invoke (eq target 'ispell-comments-and-strings))
                                   (should (markerp (cadr args)))
                                   (setq args (list (car args) (marker-position (cadr args)))))
                                 (push (list args inhibit-message emacsvox-speak-messages)
                                       calls)
                                 'original-result)
                               arguments)))))
        (should (equal calls (list (list arguments invoke (not invoke)))))
        (should (equal feedback (and invoke '(ispell))))
        (unless invoke (should (equal emacsvox-last-message "previous")))))))

(defun emacsvox-test--ispell-result (command keys &optional kind check)
  "Run COMMAND with KEYS, then return words, sounds, events, resume point and results.
KIND selects the input or speech setting.
If supplied, call CHECK in the source buffer after the command."
  (unless (and (executable-find "hunspell")
               (file-exists-p "/usr/share/hunspell/en_AU.dic"))
    (ert-skip "Needs Hunspell with en_AU"))
  (unless (boundp 'tts-default-voice) (require 'plain-voices))
  (let* ((tts-speaker-process (make-pipe-process :name "check" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons t) (emacsvox-speak-messages nil)
         (ispell-program-name "hunspell") (ispell-dictionary "en_AU")
         (ispell-process nil) (ispell-quit nil)
         (ispell-region-end (if (eq kind 'elsewhere)
                                (copy-marker (point-max))
                              (make-marker)))
         (ispell-save-corrections-as-abbrevs nil) (text-mode-hook nil)
         (ispell-quietly (eq kind 'quiet))
         (current-prefix-arg (and (eq command 'ispell-word)
                                  (memq kind '(elsewhere resume)) '(4)))
         (send (symbol-function 'process-send-string))
         (queue (symbol-function 'tts--protocol-queue-text))
         packets speech plans outcomes)
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (cond
             ((eq command 'ispell-message)
              (let ((message-auto-save-directory nil)) (message-mode))
              (setq-local buffer-offer-save nil)
              (insert "To: Example <reader@example.invalid>\nSubject: mispeled\n"
                      mail-header-separator "\nSome mispeled text.\n\n"
                      "> A mistayke in a quote.\n"))
             ((memq kind '(comments selected-comments))
              (emacs-lisp-mode)
              (insert ";; mispeled\n\"mispeled\"\n")
              (when (eq kind 'selected-comments) (insert ";; mispeled\n")))
             ((memq command '(ispell-comments-and-strings ispell-comment-or-string-at-point))
              (emacs-lisp-mode) (insert ";; Some mispeled text.\n"))
             (t
              (text-mode)
              (insert (if (equal keys "") "Some xylophone text." "Some mispeled text."))))
            (setq-local voice-lock-mode t)
            (when (memq kind '(voice-animate inaudible))
              (put-text-property 6 14 'personality kind))
            (when (eq kind 'muted)
              (put-text-property 6 15 'personality 'inaudible))
            (pcase kind
              ('removed (put-text-property 6 14 'invisible t))
              ('partial (put-text-property 6 9 'invisible t))
              ('retained (overlay-put (make-overlay 6 14 nil nil t) 'invisible t)))
            (goto-char 8)
            (when (and (eq command 'ispell-continue) (not (equal keys "")))
              (set-marker ispell-region-end (point-max)))
            (when (or (eq command 'ispell-region) (memq kind '(selection selected-comments)))
              (goto-char 1)
              (push-mark (if (eq kind 'selected-comments) (pos-bol 3) (point-max)) t t)
              (setq mark-active t transient-mark-mode t))
            (ispell-set-spellchecker-params)
            (ispell-accept-buffer-local-defs)
            (message "Earlier notice")
            (let ((unread-command-events (append (listify-key-sequence (kbd keys)) '(?x 7)))
                  (emacsvox-aural-plan-presented-hook
                   (list (lambda (plan)
                           (when (eq 'ispell (plist-get
                                              (emacsvox-aural-concrete-plan-context plan)
                                              :module))
                             (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                               (push (plist-get facts :events) plans)
                               (when-let* ((result (plist-get facts :spelling-result)))
                                 (push result outcomes))))))))
              (cl-letf (((symbol-function 'process-send-string)
                         (lambda (process packet)
                           (if (eq process tts-speaker-process)
                               (push packet packets)
                             (funcall send process packet))))
                        ((symbol-function 'tts--protocol-queue-text)
                         (lambda (text) (push text speech) (funcall queue text))))
                (if (eq command 'ispell-buffer-with-debug)
                    ;; Keep Ispell's debug output in a disposable buffer.
                    (let ((source (current-buffer)))
                      (with-temp-buffer
                        (let ((log (current-buffer)))
                          (cl-letf (((symbol-function 'ispell-create-debug-buffer)
                                     (lambda (&optional _) log)))
                            (with-current-buffer source (call-interactively command)))
                          (should (> (buffer-size) 0)))))
                  (call-interactively command))
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process)))
            (when check (funcall check))
            (list (apply #'concat (nreverse speech)) (apply #'concat (nreverse packets))
                  (apply #'append plans) (marker-position ispell-region-end) outcomes)))
      (when (process-live-p ispell-process) (delete-process ispell-process))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-ispell-corrections-keep-explicit-voices-on-whole-words ()
  "Word and region checks insert and delete in opposite orders."
  (dolist (command '(ispell-word ispell-region))
    (dolist (voice '(inaudible voice-animate))
      (ert-info ((format "%s %s" command voice))
        (emacsvox-test--ispell-result
         command "0" voice
         (lambda ()
           (should (equal (buffer-string) "Some misspelled text."))
           (should-not (text-property-not-all 6 16 'personality voice))
           (should-not (get-text-property 16 'personality))))))))

(ert-deftest emacsvox-ispell-word-result-follows-the-last-choice ()
  "Check the words after the prompt as well as the final inspection."
  (pcase-dolist (`(,key ,kind ,result ,word ,spoken)
                 '(("0" nil corrected "misspelled" "misspelled")
                   ("0" quiet corrected "misspelled" "misspelled")
                   ("0" inaudible corrected "misspelled" "")
                   ("0" removed corrected "misspelled" "misspelled")
                   ("0" partial corrected "misspelled" "misspelled")
                   ("0" retained corrected "misspelled" "")
                   ("SPC" partial kept "mispeled" "Kept peled")
                   ("SPC" nil kept "mispeled" "Kept mispeled")
                   ("SPC" quiet kept "mispeled" "Kept mispeled")))
    (ert-info ((format "%S %S" key kind))
      (pcase-let ((`(,speech ,packets ,_ ,_ ,outcomes)
                   (emacsvox-test--ispell-result
                    'ispell-word key kind
                    (lambda ()
                      (when (memq kind '(removed partial retained))
                        (should (eq (and (invisible-p 6) t)
                                    (or (eq kind 'retained) (eq result 'kept)))))
                      (should (equal (buffer-string) (concat "Some " word " text.")))))))
        (should (string-search "Space keeps the spelling" speech))
        (let ((parts (split-string speech "Space keeps the spelling[.]?")))
          (should (= 2 (length parts)))
          (should (equal (string-trim (cadr parts)) spoken)))
        (should (= 2 (length (split-string packets "/task-done[.]"))))
        (should (equal outcomes (list result)))))))

(ert-deftest emacsvox-ispell-reports-the-rechecked-replacement ()
  "A second check of a typed correction still has just one result."
  (skip-unless (display-graphic-p))
  (pcase-let ((`(,speech ,packets ,_ ,_ ,outcomes)
               (emacsvox-test--ispell-result
                'ispell-word "r M-DEL t e x t RET" nil
                (lambda () (should (equal (buffer-string) "Some text text."))))))
    (should (string-suffix-p "text" (string-trim-right speech)))
    (should (= 2 (length (split-string packets "/task-done[.]"))))
    (should (equal outcomes '(corrected)))))

(ert-deftest emacsvox-ispell-word-only-reports-a-current-result ()
  "Never present the last Messages line as a result."
  (dolist (spec '(("" quiet) ("0" quiet) ("0") ("SPC") ("" muted) ("")))
    (ert-info ((format "%S" spec))
      (pcase-let ((`(,speech ,packets ,events ,_ ,outcomes)
                   (apply #'emacsvox-test--ispell-result 'ispell-word spec)))
        (when (equal (car spec) "") (should (equal outcomes '(already-correct))))
        (when (equal spec '("" quiet)) (should (string-empty-p speech)))
        (should-not (string-search "Earlier notice" speech))
        (should-not (string-search "Checking spelling of" speech))
        (if (equal spec '(""))
            (should (string-search "XYLOPHONE is correct" speech))
          (should-not (string-search "XYLOPHONE" speech)))
        (should (string-search "/task-done." packets))
        (should (memq 'operation-completed events))))))

(ert-deftest emacsvox-ispell-stop-is-not-completion ()
  "Exercise exit and suspension through all interactive entry points."
  (dolist (command '(ispell ispell-word ispell-buffer ispell-buffer-with-debug ispell-region
                     ispell-comments-and-strings ispell-comment-or-string-at-point
                     ispell-continue))
    (dolist (key '("X" "x" "C-g"))
      (ert-info ((format "%S %s" command key))
        (pcase-let ((`(,speech ,packets ,events ,can-resume ,outcomes)
                     (emacsvox-test--ispell-result command key)))
          (should-not (string-search "/task-done." packets))
          (should (eq (not (null can-resume))
                      (and (not (eq command 'ispell-word)) (not (equal key "x")))))
          (should-not (memq 'operation-completed events))
          (should (memq 'activity-ended events))
          (if can-resume
              (progn
                (should (string-search "suspended" speech))
                (should (string-search "control u meta dollar to resume" speech))
                (should (equal outcomes '(suspended))))
            (should (string-search "Exited spell-checking" speech))
            (should-not (string-search "resume" speech))
            (should (equal outcomes '(exited)))))))))

(ert-deftest emacsvox-ispell-no-session-is-not-completion ()
  "Both resume commands explain the refusal without a success sound."
  (dolist (command '(ispell-word ispell-continue))
    (pcase-let ((`(,speech ,packets ,events ,_ ,_)
                 (emacsvox-test--ispell-result command "" 'resume)))
      (should (string-search "No session to continue" speech))
      (should-not (string-search "/task-done." packets))
      (should (equal events '(operation-failed))))))

(ert-deftest emacsvox-ispell-resume-respects-the-source-title ()
  "Say which buffer to return to and respect marked words in its name."
  (with-temp-buffer
    (rename-buffer "SyntheticHidden Project" t)
    (setq-local header-line-format (propertize "SyntheticHidden" 'secret t))
    (insert "Some mispeled text.")
    (dolist (command '(ispell-word ispell-continue))
      (pcase-let ((`(,speech ,packets ,events ,end ,_)
                   (emacsvox-test--ispell-result command "" 'elsewhere)))
        (should (string-search "Must continue ispell from buffer" speech))
        (should (string-search "Project" speech))
        (should (string-search "SyntheticHidden" speech))
        (should (string-search "SyntheticHidden" packets))
        (should-not (string-search "SyntheticHidden" (emacsvox-aural--feedback-copy speech)))
        (should (= end (point-max)))
        (should (equal events '(operation-failed)))))))

(ert-deftest emacsvox-ispell-finishes-buffer-comment-and-resumed-checks ()
  "A completed check has one completion cue, including on a correction."
  (dolist (command '(ispell ispell-buffer ispell-buffer-with-debug
                     ispell-comment-or-string-at-point ispell-continue))
    (pcase-let ((`(,_ ,packets ,events ,end ,_)
                 (emacsvox-test--ispell-result
                  command "0" nil
                  (lambda () (should (string-search "misspelled" (buffer-string)))))))
      (should-not end)
      (should (string-search "/task-done." packets))
      (should (equal events '(operation-completed spelling-error-located))))))

(ert-deftest emacsvox-ispell-comment-check-follows-edited-bounds ()
  "Longer and shorter corrections still let Ispell reach the last string."
  (skip-unless (display-graphic-p))
  (dolist (kind '(comments selected-comments))
    (pcase-dolist (`(,keys ,first) '(("0 0" "misspelled") ("r M-DEL t e x t RET 0" "text")))
      (pcase-let ((`(,_ ,packets ,events ,end ,_)
                   (emacsvox-test--ispell-result
                    'ispell-comments-and-strings keys kind
                    (lambda ()
                      (should (equal (buffer-string)
                                     (concat ";; " first "\n\"misspelled\"\n"
                                             (when (eq kind 'selected-comments)
                                               ";; mispeled\n"))))))))
        (should-not end)
        (should (= 2 (cl-count 'spelling-error-located events)))
        (should (= 1 (cl-count 'operation-completed events)))
        (should (= 2 (length (split-string packets "/task-done\\."))))))))

(ert-deftest emacsvox-ispell-message-checks-report-the-whole-draft ()
  "Exiting one part need not end the check.  A skipped part stays skipped."
  (pcase-dolist (`(,keys ,text)
                 '(("0 0" nil) ("x 0" "1 section skipped")
                   ("0 x" "1 section skipped") ("x x" "2 sections skipped")))
    (ert-info ((format "Message check with %s" keys))
      (pcase-let ((`(,speech ,packets ,events ,end ,results)
                   (emacsvox-test--ispell-result
                    'ispell-message keys nil
                    (lambda ()
                      (goto-char (point-min))
                      (search-forward (if (string-prefix-p "0" keys)
                                          "Subject: misspelled" "Subject: mispeled"))
                      (search-forward (if (string-suffix-p "0" keys)
                                          "Some misspelled text." "Some mispeled text."))
                      (search-forward "> A mistayke in a quote.")))))
        (should-not end)
        (should (= 2 (cl-count 'spelling-error-located events)))
        (if text
            (progn
              (should (string-search text speech))
              (should-not (string-search "/task-done." packets))
              (should (memq 'activity-ended events))
              (should (equal results '(exited))))
          (should (= 2 (length (split-string packets "/task-done\\."))))
          (should (memq 'operation-completed events))))))
  (let ((err (should-error (emacsvox-test--ispell-result 'ispell-message "X"))))
    (should (equal "Message send aborted" (error-message-string err)))))

(ert-deftest emacsvox-ispell-dispatches-to-the-selection-once ()
  "A selection checked with M-x ispell gives one result, even on exit."
  (dolist (key '("0" "x" "X"))
    (pcase-let ((`(,speech ,packets ,events ,end ,_)
                 (emacsvox-test--ispell-result 'ispell key 'selection)))
      (if (equal key "0")
          (progn
            (should (string-search "/task-done." packets))
            (should (equal events '(operation-completed spelling-error-located))))
        (should-not (string-search "/task-done." packets))
        (should (equal events '(activity-ended spelling-error-located)))
        (should (eq (not (null end)) (equal key "X")))
        (should (string-search (if end "control u meta dollar to resume" "Exited") speech))))))

(ert-deftest emacsvox-ispell-word-advice-is-directly-registered ()
  "Ispell word advice uses native advice directly."
  (should
   (advice-member-p
    #'emacsvox--advice-ispell-word-around
    'ispell-word)))

(defun emacsvox-test--ispell-complete (word command kind key check)
  "Look up WORD with COMMAND.  Apply KIND, press KEY and run CHECK on speech."
  (unless (and (executable-find "grep") (executable-find "hunspell")
               (file-exists-p "/usr/share/hunspell/en_AU.dic"))
    (ert-skip "Needs grep and Hunspell with en_AU"))
  (require 'emacsvox-test-speech)
  (let* ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
         (ispell-process nil) (ispell-quit nil) (ispell-look-command nil)
         (ispell-pdict-modified-p nil) (ispell-save-corrections-as-abbrevs nil)
         (ispell-complete-word-dict
          (make-temp-file "fruit-words" nil ".txt" "peach\npear\npearl\npears\n"))
         (emacsvox-last-message nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq-local voice-lock-mode t emacsvox-speak-messages t)
            (insert "Some " word " here.")
            (goto-char (+ 6 (length word)))
            (pcase kind
              ('secret (put-text-property 6 (point) 'secret t))
              ('overlay (overlay-put (make-overlay 6 (point)) 'secret t))
              ('partial (put-text-property 7 9 'secret t))
              ('fold (put-text-property 6 (point) 'invisible t))
              ((or 'inaudible 'voice-animate) (put-text-property 6 (point) 'personality kind)))
            (ispell-set-spellchecker-params)
            (ispell-accept-buffer-local-defs)
            (let* ((unread-command-events (delq nil (list key ?x 7)))
                   (result (emacsvox-test--command-output command)))
              (funcall check result (emacsvox-test--command-output #'emacsvox-speak-line)))))
      (when (process-live-p ispell-process) (delete-process ispell-process))
      (delete-file ispell-complete-word-dict))))

(ert-deftest emacsvox-ispell-completion-keeps-marked-letters ()
  "Read visible marked letters and preserve their marks on completion and copy."
  (pcase-dolist (`(,word ,kind ,key ,value ,command)
                 '(("peazz" secret nil "peazz" ispell-complete-word)
                   ("eazz" overlay nil "eazz" ispell-complete-word-interior-frag)
                   ("pear" secret ?1 "pearl" ispell-complete-word)
                   ("earl" overlay ?0 "pearl" ispell-complete-word-interior-frag)))
    (ert-info ((format "%s %s" command word))
      (emacsvox-test--ispell-complete
       word command kind key
       (lambda (out review)
         (should (equal (buffer-string) (format "Some %s here." value)))
         (when (and (not key) (display-graphic-p))
           (should (string-search "No match" (car out)))
           (let* ((kill-ring nil) (kill-ring-yank-pointer nil)
                  (interprogram-cut-function nil)
                  (repeat (emacsvox-test--command-output #'emacsvox-speak-message-again)))
             (should (string-search "No match" (car repeat)))
             (emacsvox-test--check-live-only repeat word)
             (should (string-search word (car kill-ring)))
             (should-not (string-search word (emacsvox-aural--replay-copy (car kill-ring))))))
         (when (or key (display-graphic-p))
           (emacsvox-test--check-live-only out word))
         (emacsvox-test--check-live-only review word)
         (should (string-search value (car review)))
         (should (string-search "Some" (car review)))
         (should (string-search "here" (car review))))))))

(ert-deftest emacsvox-ispell-completion-leaves-visible-letters-readable ()
  "Check the visible result after completion, including partial masks and voices."
  (dolist (kind '(plain fold partial voice-animate inaudible))
    (ert-info ((symbol-name kind))
      (emacsvox-test--ispell-complete
       "pea" 'ispell-complete-word kind ?2
       (lambda (_ review)
         (should (equal (buffer-string) "Some pearl here."))
         (let ((wire (car review)))
           (pcase kind
             ('partial
              (emacsvox-test--check-live-only review "pearl")
              (should (string-search "rl" (nth 2 review))))
             ('inaudible (should-not (string-search "pearl" wire)))
             (_ (should (string-search "pearl" wire))))
           (when (memq kind '(voice-animate inaudible))
             (should-not (text-property-not-all 6 11 'personality kind))
             (should-not (get-text-property 11 'personality)))))))))

(ert-deftest emacsvox-ispell-confirms-only-an-inserted-completion ()
  "Read the actual completion after the choices, including interior fragments."
  (pcase-dolist
      (`(,command ,word ,kind ,key ,expected)
       '((ispell-complete-word "pea" plain ?1 "pear")
         (ispell-complete-word "PEA" plain ?1 "PEAR")
         (ispell-complete-word "pea" fold ?2 "pearl")
         (ispell-complete-word "pea" partial ?2 "pearl")
         (ispell-complete-word "pea" inaudible ?2 silent)
         (ispell-complete-word-interior-frag "earl" overlay ?0 "pearl")
         (ispell-complete-word "pea" plain ?\s nil)
         (ispell-complete-word "pea" plain ?x nil)
         (ispell-complete-word "peazz" plain nil nil)))
    (ert-info ((format "%s %s %s %s" command word kind key))
      (emacsvox-test--ispell-complete
       word command kind key
       (lambda (out _review)
         (let* ((parts (split-string (car out) "/complete\\."))
                (answer (cadr parts))
                (accepted
                 (cl-count-if
                  (lambda (plan)
                    (memq 'accepted (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                               :events)))
                  (nth 1 out))))
           (should (= (if expected 1 0) accepted))
           (should (= (if expected 2 1) (length parts)))
           (when expected
             (should-not (string-match-p "here\\|Some\\|Choose by key" answer))
             (if (eq expected 'silent)
                 (should-not (string-search "pearl" answer))
               (should (string-search expected answer)))
             (when (memq kind '(partial overlay))
               (emacsvox-test--check-live-only out word)))))))))

(ert-deftest emacsvox-ispell-completion-identifies-the-visible-choices ()
  "Completing a word does not establish a spelling error."
  (let ((emacsvox-ispell-max-choices 2))
    (emacsvox-test--ispell-complete
     "pea" 'ispell-complete-word 'plain ?1
     (lambda (out _review)
       (should (equal (buffer-string) "Some pear here."))
       (let ((wire (car out)) items)
         (should (string-search "peach" wire))
         (should (string-search "pear" wire))
         (should-not (string-search "pearl" wire))
         (should-not (string-search "corrections available" wire))
         (should (string-search "completions available" wire))
         (dolist (plan (nth 1 out))
           (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
             (should-not (memq 'spelling-error-located (plist-get facts :events)))
             (when (eq (plist-get facts :role) 'candidate)
               (should (eq 'ispell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                              :module)))
               (should-not (memq 'selected (plist-get facts :states)))
               (cl-pushnew (cons (plist-get facts :completion-index)
                                 (emacsvox-aural-concrete-plan-object-id plan))
                           items :test #'equal))))
         (should (equal (sort (mapcar #'car items) #'<) '(-1 0 1)))
         (should (= 3 (length (delete-dups (delq nil (mapcar #'cdr items)))))))))))

(provide 'emacsvox-ispell-tests)
;;; emacsvox-ispell-tests.el ends here
