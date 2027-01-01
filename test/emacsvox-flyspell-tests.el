;;; emacsvox-flyspell-tests.el --- Flyspell advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'package)
(package-initialize)
(require 'flyspell)
(require 'message)
(defvar vertico-mode)
(load
 (expand-file-name "../lisp/integrations/emacsvox-flyspell.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-flyspell-defaults-to-native-completion ()
  "Flyspell correction uses the active standard completion frontend by default."
  (should (eq emacsvox-flyspell-correct 'flyspell-correct))
  (should (featurep 'flyspell-correct))
  (should
   (eq flyspell-correct-interface
       #'emacsvox-flyspell-correct-completing-read)))

(ert-deftest emacsvox-flyspell-disabled-keeps-native-keys ()
  "Keep native and user bindings when optional correction is disabled."
  (let ((flyspell-mode-map (make-sparse-keymap))
        (emacsvox-flyspell-correct nil))
    (define-key flyspell-mode-map (kbd "C-;") #'flyspell-auto-correct-previous-word)
    (define-key flyspell-mode-map (kbd "C-'") #'flyspell-goto-next-error)
    (let ((original (copy-keymap flyspell-mode-map)))
      (emacsvox-flyspell--setup-correction)
      (should (equal flyspell-mode-map original)))))

(ert-deftest emacsvox-flyspell-missing-interface-keeps-native-keys ()
  "Report a missing interface before replacing a working command."
  (let ((flyspell-mode-map (make-sparse-keymap))
        (emacsvox-flyspell-correct 'emacsvox-test-missing-correction))
    (define-key flyspell-mode-map (kbd "C-;") #'flyspell-auto-correct-previous-word)
    (let ((original (copy-keymap flyspell-mode-map)))
      (should-error (emacsvox-flyspell--setup-correction) :type 'file-missing)
      (should (equal flyspell-mode-map original)))))

(ert-deftest emacsvox-flyspell-native-interface-publishes-suggestion-count ()
  "The native correction interface exposes its bounded candidate context."
  (let (observed)
    (cl-letf (((symbol-function 'flyspell-correct-completing-read)
               (lambda (candidates word)
                 (setq observed
                       (list candidates word
                             emacsvox-flyspell--suggestion-count))
                 "corrected")))
      (should
       (equal
        (emacsvox-flyspell-correct-completing-read
         '("first" "second") "incorect") ; codespell:ignore incorect
        "corrected")))
    (should
     (equal observed '(("first" "second") "incorect" 2))))) ; codespell:ignore incorect

(ert-deftest emacsvox-flyspell-advice-is-directly-registered ()
  (dolist
      (entry
       '((flyspell-buffer :around emacsvox--advice-flyspell-buffer-around)
         (flyspell-region :around emacsvox--advice-flyspell-region-around)
         (flyspell-auto-correct-word
          :around emacsvox--advice-flyspell-auto-correct-word-around)
         (flyspell-goto-next-error
          :around emacsvox--advice-flyspell-goto-next-error-around)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-flyspell-silences-icons-once ()
  (let ((calls 0))
    (should
     (eq 'result
         (emacsvox--advice-flyspell-region-around
          (lambda (&rest args)
            (setq calls (1+ calls))
            (should (equal args '(2 9)))
            (should-not emacsvox-use-icons)
            'result)
          2 9)))
    (should (= calls 1))))

(ert-deftest emacsvox-flyspell-auto-correct-cycles-at-the-native-position ()
  "Two presses must reach the second correction, even from inside the word."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-auto-correct-region nil) (flyspell-auto-correct-ring nil)
        (flyspell-auto-correct-pos nil)
        (emacsvox-use-icons t)
        (display (symbol-function 'flyspell-display-next-corrections))
        first second submissions)
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert "Some mispeled text today.")
            (flyspell-mode 1)
            (goto-char 9)
            (cl-letf (((symbol-function 'flyspell-display-next-corrections)
                       (lambda (choices)
                         (unless first
                           (setq first (car flyspell-auto-correct-ring)
                                 second (cadr flyspell-auto-correct-ring)))
                         (funcall display choices)))
                      ((symbol-function 'sit-for) (lambda (&rest _) nil))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (&rest args) (push args submissions))))
              (execute-kbd-macro (kbd "C-. C-.")))
            (should (and first second (not (equal first second))))
            (should (equal (buffer-string) (concat "Some " second " text today.")))
            (should (= (point) 9))
            (should (equal (mapcar #'car submissions) (list second first)))
            (dolist (args (mapcar #'cdr submissions))
              (should (eq 'flyspell (plist-get args :module)))
              (should (eq 'state-change (plist-get args :occasion)))
              (should (memq 'operation-completed (plist-get (plist-get args :facts) :events)))
              (should (equal '(select-object)
                             (mapcar #'emacsvox-aural-compatibility-action-value
                                     (plist-get args :compatibility-actions)))))))
      (when (process-live-p ispell-process)
        (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-auto-correct-keeps-protected-words-private ()
  "A replacement can lose the source properties and reveal suggestions later."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-auto-correct-region nil) (flyspell-auto-correct-ring nil)
        (flyspell-auto-correct-pos nil))
    (unwind-protect
        (dolist (kind '(property overlay muted both))
          (with-temp-buffer
            (text-mode)
            (insert "Some mispeled text.")
            (flyspell-mode 1)
            (goto-char 9)
            (pcase kind
              ('property (put-text-property 6 14 'secret ?*))
              ('overlay (overlay-put (make-overlay 6 14) 'secret ?*))
              ('both (put-text-property 6 14 'secret t)
                     (put-text-property 6 14 'personality 'inaudible))
              ('muted (put-text-property 6 14 'personality 'inaudible)))
            (let ((voice-lock-mode t) (emacsvox-use-icons nil)
                  (ems--interactive-fn-name 'flyspell-auto-correct-word)
                  (last-command nil) words)
              (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t))
                        ((symbol-function 'tts-notify)
                         (lambda (text &rest _) (push text words)))
                        ((symbol-function 'tts-speak)
                         (lambda (text &rest _) (push text words)))
                        ((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _) (push text words)))
                        ((symbol-function 'emacsvox-aural-submit-actions) #'ignore))
                (call-interactively #'flyspell-auto-correct-word))
              (should (consp flyspell-auto-correct-region))
              (should-not (equal (buffer-string) "Some mispeled text."))
              (let* ((end (cdr flyspell-auto-correct-region))
                     (actual (buffer-substring-no-properties 6 (+ 6 end))))
                (if (memq kind '(both muted))
                    (should-not words)
                  (should (equal (list actual) words))
                  (should-not (string-search actual (emacsvox-aural--feedback-copy (car words)))))
                (unless (eq kind 'muted)
                  (should (cl-loop for pos from 6 below (+ 6 end)
                                   always (emacsvox-aural--password-at-p pos))))))))
      (when (process-live-p ispell-process)
        (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-auto-correct-no-stale-suggestions ()
  "An empty buffer has no correction, even with an old suggestion ring."
  (let ((flyspell-auto-correct-ring '("Old" "Suggestions"))
        (ems--interactive-fn-name 'flyspell-auto-correct-word)
        (calls 0) events)
    (with-temp-buffer
      (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t))
                ((symbol-function 'tts-notify)
                 (lambda (&rest args) (push args events)))
                ((symbol-function 'emacsvox-speak-message-again)
                 (lambda (&rest _) (push 'replayed events)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push icon events)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest args) (push args events)))
                ((symbol-function 'tts-speak)
                 (lambda (&rest args) (push args events))))
        (should
         (eq 'result (emacsvox--advice-flyspell-auto-correct-word-around
                      (lambda () (cl-incf calls) 'result)))))
      (should (= calls 1))
      (should-not events))))

(defun emacsvox-test--read-spelling-prompt (use-vertico keys private &optional previous)
  "Try KEYS in a correction prompt, optionally with USE-VERTICO or PRIVATE.
With PREVIOUS, invoke the wrapper from the end of the sentence."
  (unless (and (display-graphic-p) (executable-find "hunspell")
               (file-exists-p "/usr/share/hunspell/en_AU.dic"))
    (ert-skip "Needs a graphical minibuffer and Hunspell with en_AU"))
  (when use-vertico
    (unless (require 'vertico nil t) (ert-skip "Needs Vertico"))
    (require 'emacsvox-vertico))
  (let* ((was-active (bound-and-true-p vertico-mode))
         (tts-speaker-process (make-pipe-process :name "spelling" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages t)
         (emacsvox-aural-presentation-history-limit 50)
         (emacsvox-aural-presentation-history nil)
         (queue (symbol-function 'tts--protocol-queue-text))
         (send (symbol-function 'process-send-string))
         (unread-command-events nil) (minibuffer-history nil)
         (completing-read-function #'completing-read-default)
         (ispell-program-name "hunspell") (ispell-dictionary "en_AU")
         (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
         (events (listify-key-sequence (kbd keys))) packets writes)
    (unwind-protect
        (save-window-excursion
          (when (fboundp 'vertico-mode) (vertico-mode (if use-vertico 1 -1)))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert "Some mispeled text.")
            (when private (put-text-property 8 10 'secret ?*))
            (if previous
                (progn
                  (flyspell-mode 1)
                  (flyspell-buffer)
                  (goto-char (point-max)))
              (goto-char 8))
            (cl-letf (((symbol-function 'process-send-string)
                       (lambda (process text)
                         (if (eq process tts-speaker-process)
                             (push text writes)
                           (funcall send process text))))
                      ((symbol-function 'tts--protocol-queue-text)
                       (lambda (text) (push text packets) (funcall queue text))))
              (minibuffer-with-setup-hook
                  (lambda ()
                    (if (not use-vertico)
                        (setq unread-command-events (append events '(7)))
                      (add-hook 'post-command-hook
                                (lambda ()
                                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                                  (setq unread-command-events (list (or (pop events) 7))))
                                95 t)))
                (call-interactively (if previous (key-binding (kbd "C-;"))
                                      #'flyspell-correct-at-point)))
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
            (should (equal (buffer-string)
                           (if (equal keys "RET") "Some mispeled text."
                             "Some misspelled text.")))
            (when previous (should (eobp)))
            (let* ((speech (apply #'concat (nreverse packets)))
                   (wire (apply #'concat (nreverse writes)))
                   (corrections
                    (cl-loop for record in emacsvox-aural-presentation-history
                             for plan = (emacsvox-aural-presentation-record-plan record)
                             when (and (eq (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                      :module) 'flyspell)
                                       (eq (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                      :spelling-result) 'corrected))
                             collect plan)))
              (unless (equal keys "RET")
                (let ((last (car (last (seq-filter (lambda (line) (string-prefix-p "q " line))
                                                  (split-string wire "\n"))))))
                  (should (string-search "misspelled" last))))
              (should (length= corrections (if (equal keys "RET") 0 1)))
              (should (string-search "Suggestions for" speech))
              (when private
                (should (emacsvox-aural--password-at-p 8))
                (dolist (text '("mispeled" "misspelled" "m i s s p e l l e d"))
                  (should-not
                   (string-search text (prin1-to-string emacsvox-aural-presentation-history)))))
              (should (= 2 (length (split-string speech "mispeled"))))
              (when (and use-vertico (equal keys "C-n RET"))
                (should (string-search "m i s s p e l l e d" speech))))))
      (when (fboundp 'vertico-mode) (vertico-mode (if was-active 1 -1)))
      (when (process-live-p ispell-process) (delete-process ispell-process))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-flyspell-graphical-prompt-reads-original-once ()
  "The original word is already in the question when it is the default."
  (emacsvox-test--read-spelling-prompt nil "RET" nil)
  (emacsvox-test--read-spelling-prompt t "C-n RET" nil))

(ert-deftest emacsvox-flyspell-graphical-prompt-protects-marked-word ()
  "Keep source protection through the question, suggestions and correction."
  (emacsvox-test--read-spelling-prompt nil "1" t)
  (emacsvox-test--read-spelling-prompt t "C-n RET" t))

(ert-deftest emacsvox-flyspell-correct-word-preserves-source-mask ()
  "A correct word has no suggestion prompt but still needs its source mask."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (emacsvox-speak-messages nil))
    (unwind-protect
        (dolist (private '(nil t))
          (with-temp-buffer
            (text-mode)
            (insert "Some xylophone text.")
            (when private (overlay-put (make-overlay 6 15) 'secret ?*))
            (goto-char 9)
            (let* (status live
                   (emacsvox--message-presenter
                    (lambda (args value)
                      (when (equal (car args) "%s is correct")
                        (setq live value status (emacsvox-aural--feedback-copy value)))))
                   (before (buffer-string)))
              (call-interactively #'flyspell-correct-at-point)
              (should (= (point) 9))
              (should (equal (buffer-string) before))
              (should (equal live "XYLOPHONE is correct"))
              (should (equal status (if private "hidden text is correct"
                                      "XYLOPHONE is correct"))))))
      (when (process-live-p ispell-process)
        (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-real-correction-leaves-point-at-the-command-result ()
  "Follow the actual replacement when a correction command restores point."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil))
    (unwind-protect
        (save-window-excursion
          (dolist (action '(previous wrapper forward immediate skip quit none
                            protected muted muted-face))
            (ert-info ((symbol-name action))
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (text-mode)
                (insert (if (eq action 'none)
                            "Some correct text today." "Some mispeled text today."))
                (setq-local voice-lock-mode t)
                (pcase action
                  ('protected (put-text-property 6 14 'secret ?*))
                  ('muted (put-text-property 6 14 'personality 'inaudible))
                  ('muted-face
                   (setq-local voice-setup-local-map (make-hash-table :test #'eq))
                   (puthash 'bold 'inaudible voice-setup-local-map)
                   (put-text-property 6 14 'face 'bold)))
                (flyspell-mode 1)
                (flyspell-buffer)
                (goto-char (pcase action ('forward 2) ('immediate 8) (_ 21)))
                (let* ((emacsvox-speak-messages nil) (emacsvox-use-icons nil)
                       (flyspell-correct-default-direction 'backward)
                       (flyspell-correct-abort-on-quit t)
                       (vertico-mode t)
                       (flyspell-correct-interface
                        (lambda (_candidates word)
                          (pcase action
                            ('skip (cons 'skip word))
                            ('quit (signal 'quit nil))
                            (_ "two words"))))
                       (command (pcase action
                                  ('wrapper 'flyspell-correct-wrapper)
                                  ('forward 'flyspell-correct-next)
                                  ('immediate 'flyspell-correct-at-point)
                                  (_ 'flyspell-correct-previous)))
                       (before (point))
                       (unchanged (memq action '(skip quit)))
                       (expected (copy-marker before))
                       submissions speech)
                  (cl-letf (((symbol-function 'emacsvox-aural-submit)
                             (lambda (&rest args) (push args submissions)))
                            ((symbol-function 'tts-speak)
                             (lambda (word &rest _) (push word speech))))
                    (call-interactively command))
                  (should (= (point) (if (eq action 'immediate) 9 expected)))
                  (should-not speech)
                  (cond
                   ((eq action 'none)
                    (should (= (point) before))
                    (should (= 1 (length submissions)))
                    (should (equal (caar submissions) "No more misspelled words")))
                   (unchanged
                    (should (= (point) before))
                    (should-not submissions))
                   ((memq action '(muted muted-face))
                    (should (equal (buffer-string) "Some two words text today."))
                    (should-not submissions))
                   (t
                    (should (equal (buffer-string) "Some two words text today."))
                    (should (= (length submissions) 1))
                    (pcase-let ((`(,text . ,args) (car submissions)))
                      (should (eq (plist-get args :module) 'flyspell))
                      (should (equal (plist-get (plist-get args :facts) :events)
                                     '(operation-completed)))
                      (if (eq action 'protected)
                          (progn
                            (should (equal "two words" text))
                            (should-not (string-search "two" (emacsvox-aural--feedback-copy text)))
                            (should (emacsvox-aural--password-at-p 6)))
                        (should (equal text "two words")))))))))))
      (when (process-live-p ispell-process)
        (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-quick-choices-confirm-the-insertion ()
  "A number key exits the prompt before completion can read the choice."
  (dolist (vertico '(t nil))
    (dolist (previous '(nil t))
      (ert-info ((format "Vertico %S, previous %S" vertico previous))
        (emacsvox-test--read-spelling-prompt vertico "1" nil previous)))))

(ert-deftest emacsvox-flyspell-programmatic-auto-correct-runs-once-quietly ()
  (let ((calls 0) events)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (&rest args) (push args events))))
      (should
       (eq 'result
           (emacsvox--advice-flyspell-auto-correct-word-around
            (lambda () (setq calls (1+ calls)) 'result)))))
    (should (= calls 1))
    (should-not events)))

(ert-deftest emacsvox-flyspell-unhighlight-preserves-text-and-undo ()
  "Clearing a spelling overlay restores the voice without editing the buffer."
  (dolist (read-only '(nil t))
    (dolist (prior '(nil voice-animate inaudible))
      (with-temp-buffer
        (insert "Some text.")
        (when prior (put-text-property 6 10 'personality prior))
        (let ((highlight (make-flyspell-overlay 6 10 'flyspell-incorrect 'highlight))
              (flyspell-persistent-highlight t)
              (buffer-read-only read-only)
              (buffer-undo-list nil))
          (set-buffer-modified-p nil)
          (flyspell-unhighlight-at 7)
          (should-not (overlay-buffer highlight))
          (should-not (buffer-modified-p))
          (should-not buffer-undo-list)
          (should (equal (buffer-string) "Some text."))
          (should-not (text-property-not-all 6 10 'personality prior)))))))

(ert-deftest emacsvox-flyspell-recheck-duplicate-in-read-only-text ()
  "Recheck a former duplicate after the text has been saved."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (emacsvox-use-icons nil)
        (flyspell-mark-duplications-flag t))
    (unwind-protect
        (with-temp-buffer
          (text-mode)
          (insert "This is the " (propertize "the" 'personality 'inaudible) " book.\n")
          (flyspell-mode 1)
          (goto-char 14)
          (flyspell-word)
          (should (seq-some #'flyspell-overlay-p (overlays-at 14)))
          (delete-region 9 13)
          (goto-char (point-max))
          (set-buffer-modified-p nil)
          (let ((buffer-read-only t) (buffer-undo-list nil))
            (call-interactively #'flyspell-check-previous-highlighted-word)
            (should-not (seq-some #'flyspell-overlay-p (overlays-at 10)))
            (should-not (text-property-not-all 9 12 'personality 'inaudible))
            (should-not (buffer-modified-p))
            (should-not buffer-undo-list)))
      (when (process-live-p ispell-process)
        (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-typing-past-highlight-does-not-leak-voice ()
  "Completing a highlighted word leaves no voice on its newly typed suffix."
  (with-temp-buffer
    (insert "I'm presu")
    (let ((overlay (make-flyspell-overlay
                    5 (point-max) 'flyspell-incorrect 'highlight)))
      (should (eq (get-text-property 5 'personality) 'voice-bolden))
      ;; Ordinary typing inherits text properties, while Flyspell's overlay
      ;; deliberately excludes text inserted at its end.
      (insert-and-inherit "ming all ")
      (should (= (overlay-end overlay) 10))
      (flyspell-unhighlight-at 5)
      (should (equal (buffer-string) "I'm presuming all "))
      (should-not (overlays-in (point-min) (point-max)))
      (should-not (text-property-not-all
                   (point-min) (point-max) 'personality nil)))))

(ert-deftest emacsvox-flyspell-defers-optional-correction-advice ()
  (dolist (target emacsvox-flyspell--correct-targets)
    (when (and (featurep 'flyspell-correct) (fboundp target))
      (should (advice-member-p #'emacsvox--advice-flyspell-correct-around target)))))

(ert-deftest emacsvox-flyspell-correction-targets-cover-public-workflows ()
  "Direct, directional, DWIM, and region correction paths receive feedback."
  (should
   (equal
    emacsvox-flyspell--correct-targets
    '(flyspell-correct-next
      flyspell-correct-previous
      flyspell-correct-at-point
      flyspell-correct-wrapper
      flyspell-correct-region))))

(ert-deftest emacsvox-flyspell-hunspell-en-au-detects-known-error ()
  "The configured real spell checker marks a known Australian English error."
  (skip-unless (executable-find "hunspell"))
  (skip-unless
   (or (file-exists-p "/usr/share/hunspell/en_AU.dic")
       (file-exists-p "/usr/share/myspell/en_AU.dic")))
  (let ((ispell-program-name "hunspell")
        (ispell-dictionary "en_AU")
        (ispell-process nil))
    (unwind-protect
        (with-temp-buffer
          (text-mode)
          (insert "This is mispeled text.")
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
            (flyspell-mode 1)
            (flyspell-buffer))
          (should
           (seq-some
            (lambda (overlay)
              (and
               (flyspell-overlay-p overlay)
               (equal
                (buffer-substring-no-properties
                 (overlay-start overlay) (overlay-end overlay))
                "mispeled")))
            (overlays-in (point-min) (point-max)))))
      (when (process-live-p ispell-process)
        (delete-process ispell-process)))))

(defun emacsvox-test--flyspell-output (function)
  "Return the plans in Recent Feedback and queued sound commands from FUNCTION."
  (unless (boundp 'tts-default-voice) (require 'plain-voices))
  (let* ((emacsvox-aural-presentation-history nil)
         (emacsvox-aural-presentation-history-limit 10)
         (speaker (make-pipe-process :name "spelling" :noquery t))
         (tts-speaker-process speaker) (tts-notify-process nil)
         (tts-quiet nil) (tts-program "log-null")
         (emacsvox-use-icons t) (emacsvox-speak-messages nil)
         (emacsvox-flyspell-use-earcon t)
         (sender (symbol-function 'process-send-string)) packets)
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (process data)
                     (if (eq process speaker) (push data packets)
                       (funcall sender process data)))))
          (funcall function)
          (emacsvox-aural-flush-pending-deliveries speaker)
          (list (mapcar #'emacsvox-aural-presentation-record-plan
                        (reverse emacsvox-aural-presentation-history))
                (apply #'concat (nreverse packets))))
      (delete-process speaker))))

(defun emacsvox-test--auto-correct (text position result &optional quiet-cue fold)
  "Check RESULT after correcting TEXT at POSITION with optional QUIET-CUE and FOLD."
  (unless (and (executable-find "hunspell") (file-exists-p "/usr/share/hunspell/en_AU.dic"))
    (ert-skip "Needs Hunspell with en_AU"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil)
        (emacsvox-aural-user-rules
         (when quiet-cue
           '((:id quiet-correction
              :match (:module flyspell :spelling-result corrected :legacy-cue select-object)
              :render (:before (:remove (legacy-cue))))))))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert text)
            (flyspell-mode 1)
            (goto-char position)
            (pcase fold
              ('removed (put-text-property 6 14 'invisible t))
              ('partial (put-text-property 6 9 'invisible t))
              ('retained (overlay-put (make-overlay 6 14 nil nil t) 'invisible t)))
            (let* ((this-command 'flyspell-auto-correct-word) (last-command nil)
                   (out (emacsvox-test--flyspell-output
                         (lambda () (call-interactively this-command))))
                   (plans (car out)) (wire (cadr out))
                   (words (seq-filter (lambda (line) (string-prefix-p "q " line))
                                      (split-string wire "\n")))
                   (expected (pcase result
                               ('no-word "No word")
                               ('no-suggestions "No suggestions")
                               ('already-correct "Already correct")
                               ('corrected (buffer-substring-no-properties
                                            6 (+ 6 (cdr flyspell-auto-correct-region)))))))
              (if (eq result 'corrected)
                  (progn
                    (should-not (equal text (buffer-string)))
                    (should (equal (buffer-string) (concat "Some " expected " text.")))
                    (should (= position (point))))
                (should (equal text (buffer-string))))
              (when fold
                (should (eq (and (invisible-p 6) t) (eq fold 'retained))))
              (if (eq fold 'retained)
                  (should-not words)
                (should (length= words 1))
                (should (string-search expected (car words))))
              (should (eq (and (string-search "select-object" wire) t)
                          (and (eq result 'corrected) (not quiet-cue))))
              (should (length= plans 1))
              (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
                (should (eq result (plist-get facts :spelling-result)))
                (should (equal (plist-get facts :events)
                               (if (memq result '(no-word no-suggestions))
                                   '(operation-failed)
                                 '(operation-completed))))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-auto-correct-reports-the-dictionary-result ()
  "No edit can mean that there was no word, no error or no suggestion."
  (emacsvox-test--auto-correct "" 1 'no-word)
  (emacsvox-test--auto-correct "Some correct text." 9 'already-correct)
  (emacsvox-test--auto-correct "Some zzzzpqxxxx text." 9 'no-suggestions))

(ert-deftest emacsvox-flyspell-auto-correct-queues-only-the-insertion ()
  "Pausing after correction must not announce a future suggestion or the list."
  (emacsvox-test--auto-correct "Some mispeled text." 9 'corrected)
  (emacsvox-test--auto-correct "Some mispeled text." 9 'corrected t))

(ert-deftest emacsvox-flyspell-auto-correct-follows-the-replacement-visibility ()
  "Speak the corrected word only where the result is visible."
  (dolist (fold '(removed partial retained))
    (ert-info ((symbol-name fold))
      (emacsvox-test--auto-correct "Some mispeled text." 9 'corrected nil fold))))

(ert-deftest emacsvox-flyspell-corrections-keep-explicit-voices-on-whole-words ()
  "Two corrections must not revive muted speech or copy the error highlight."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil))
    (unwind-protect
        (save-window-excursion
          (dolist (style '(inaudible voice-animate partial face plain))
            (ert-info ((symbol-name style))
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (text-mode)
                (insert "Some mispeled text.")
                (setq-local voice-lock-mode t)
                (pcase style
                  ('plain nil)
                  ('partial (put-text-property 6 9 'personality 'voice-animate))
                  ('face (put-text-property 6 14 'face 'bold))
                  (_ (put-text-property 6 14 'personality style)))
                (flyspell-mode 1)
                (flyspell-buffer)
                (goto-char 9)
                (let* ((this-command 'flyspell-auto-correct-word) (last-command nil)
                       (out (emacsvox-test--flyspell-output
                             (lambda ()
                               (call-interactively this-command)
                               (setq last-command this-command)
                               (call-interactively this-command))))
                       (end (+ 6 (cdr flyspell-auto-correct-region)))
                       (word (buffer-substring-no-properties 6 end))
                       (voice (and (memq style '(inaudible voice-animate)) style)))
                  (should (equal word (car flyspell-auto-correct-ring)))
                  (should-not (text-property-not-all 6 end 'personality voice))
                  (should-not (get-text-property end 'personality))
                  (if (eq style 'inaudible)
                      (should-not (string-match-p "^q " (cadr out)))
                    (should (string-search word (cadr out)))))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-auto-correct-back-to-the-original ()
  "Reaching the original word must not flush the preceding choice into speech."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert "Some misspelled text.")
            (flyspell-mode 1)
            (goto-char 9)
            ;; Start partway through a cycle so the test does not depend
            ;; on the dictionary's suggestion order.
            (let* ((ring (list "misspelled" "misled" "mispeled"))
                   (flyspell-auto-correct-ring (nconc ring ring))
                   (flyspell-auto-correct-region (cons 6 10))
                   (flyspell-auto-correct-pos 9)
                   (flyspell-auto-correct-word "mispeled")
                   (this-command 'flyspell-auto-correct-word)
                   (last-command this-command)
                   (voice-lock-mode t)
                   (out (emacsvox-test--flyspell-output
                         (lambda ()
                           (call-interactively this-command)
                           (call-interactively this-command))))
                   (plans (car out)) (wire (cadr out)))
              (should (equal (buffer-string) "Some mispeled text."))
              (should (= (point) 9))
              (should (seq-find #'flyspell-overlay-p (overlays-at (point))))
              (should-not (string-search "misled" wire))
              (should-not (string-search "select-object" wire))
              (should (= 2 (length (split-string wire "help\\.ogg"))))
              (should (string-search "mispeled" wire))
              (should (length= plans 1))
              (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
                (should (eq (plist-get facts :spelling-result) 'original))
                (should (memq 'spelling-error-located (plist-get facts :events)))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-previous-word-keeps-marked-suggestions-private ()
  "Check the suggestion list and later review after cycling an earlier word."
  (skip-unless (display-graphic-p))
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil))
    (unwind-protect
        (save-window-excursion
          (dolist (kind '(public partial overlay muted))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (text-mode)
              (insert "Some mispeled text today.")
              (pcase kind
                ('partial (put-text-property 9 10 'secret ?*))
                ('overlay (overlay-put (make-overlay 6 14) 'secret ?*))
                ('muted (put-text-property 6 14 'personality 'inaudible)))
              (flyspell-mode 1)
              (flyspell-buffer)
              (goto-char (point-max))
              (redisplay t)
              (let* ((voice-lock-mode t)
                     (flyspell-auto-correct-previous-pos nil)
                     (flyspell-auto-correct-region nil) (flyspell-auto-correct-ring nil)
                     (flyspell-auto-correct-pos nil)
                     (this-command 'flyspell-auto-correct-previous-word)
                     (last-command nil) (emacsvox-last-message nil)
                     (start (with-current-buffer (messages-buffer) (point-max)))
                     (output (emacsvox-test--flyspell-output
                              (lambda ()
                                (let ((emacsvox-speak-messages t))
                                  (dotimes (_ (if (eq kind 'muted) 1 2))
                                    (call-interactively this-command)
                                    (setq last-command this-command))))))
                     (actual (car flyspell-auto-correct-ring)))
                (ert-info ((format "Previous word with %s" kind))
                  (should (stringp actual))
                  (should (equal (buffer-string) (concat "Some " actual " text today.")))
                  (should (= (point) (point-max)))
                  (unless (eq kind 'muted)
                    (should (string-search "Corrections" (cadr output))))
                  (unless (eq kind 'public)
                    (dolist (word (list "mispeled" actual))
                      (should-not (string-search word (prin1-to-string (car output))))
                      (if (eq kind 'muted)
                          (should-not (string-search word (cadr output)))
                        (should (string-search word (cadr output)))
                        (with-current-buffer (messages-buffer)
                          (let ((line (buffer-substring start (point-max))))
                            (should (string-search word line))
                            (should-not (string-search word (emacsvox-aural--feedback-copy line)))))))
                    (unless (eq kind 'muted)
                      (should (cl-loop for pos from 6 below (+ 6 (length actual))
                                       always (emacsvox-aural--password-at-p pos)))
                      (should-not (emacsvox-aural--password-at-p (+ 6 (length actual)))))))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-previous-word-with-message-speech-off ()
  "Cycle an earlier word without losing the confirmation or moving point."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert "Some mispeled text today.")
            (overlay-put (make-overlay 6 14) 'secret t)
            (flyspell-mode 1)
            (flyspell-buffer)
            (goto-char (point-max))
            (let ((flyspell-auto-correct-previous-pos nil)
                  (this-command 'flyspell-auto-correct-previous-word)
                  (last-command nil))
              (dotimes (_ 2)
                (pcase-let* ((`(,plans ,wire)
                              (emacsvox-test--flyspell-output
                               (lambda () (call-interactively this-command))))
                             (actual (car flyspell-auto-correct-ring)))
                  (should (equal (buffer-string) (concat "Some " actual " text today.")))
                  (should (eobp))
                  (should (length= plans 1))
                  (should (string-search actual wire))
                  (should-not (string-search "Corrections" wire))
                  (should-not (string-search "today" wire))
                  (should-not (string-search actual (prin1-to-string plans)))
                  (setq last-command this-command))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(defun emacsvox-test--flyspell-after-command ()
  "Return the occasions of the spelling sounds after an editing command."
  (let ((emacsvox-flyspell-use-tone nil))
    (mapcar
     (lambda (plan)
       (let ((context (emacsvox-aural-concrete-plan-context plan))
             (facts (emacsvox-aural-concrete-plan-facts plan)))
         (should (eq (plist-get context :module) 'flyspell))
         (should (equal (plist-get facts :events) '(spelling-error-located)))
         (should (equal (mapcar #'emacsvox-aural-concrete-action-cue
                                (emacsvox-aural-concrete-plan-before plan))
                        '(help)))
         (plist-get context :occasion)))
     (car (emacsvox-test--flyspell-output #'flyspell-post-command-hook)))))

(ert-deftest emacsvox-flyspell-check-presents-one-spelling-event ()
  "Inspect the plan and the sound sent by a real single-word check."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil)
        (emacsvox-flyspell-tone-pitch 721) (emacsvox-flyspell-tone-duration 42)
        (emacsvox-flyspell-tone-timing 'insert) (emacsvox-flyspell-tone-volume 100)
        (emacsvox-flyspell-tone-shape '(:waveform sine)))
    (unwind-protect
        (dolist (emacsvox-flyspell-use-tone '(nil t))
          (with-temp-buffer
            (text-mode)
            (insert "Some mispeled today.")
            (goto-char 9)
            (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
              (flyspell-mode 1))
            (pcase-let* ((`(,plans ,wire)
                          (emacsvox-test--flyspell-output
                           (lambda () (call-interactively #'flyspell-word))))
                         (plan (car plans)))
              (should (seq-some #'flyspell-overlay-p (overlays-at 9)))
              (should (length= plans 1))
              (let ((context (emacsvox-aural-concrete-plan-context plan))
                    (facts (emacsvox-aural-concrete-plan-facts plan)))
                (should (eq (plist-get context :module) 'flyspell))
                (should (eq (plist-get context :occasion) 'inspection))
                (should (equal (plist-get facts :events) '(spelling-error-located)))
                (should (plist-get facts :spelling-earcon))
                (should (eq emacsvox-flyspell-use-tone (plist-get facts :spelling-tone))))
              (should (= 1 (cl-count 'help (emacsvox-aural-concrete-plan-before plan)
                                     :key #'emacsvox-aural-concrete-action-cue)))
              (should (= 1 (cl-count-if (lambda (line) (string-prefix-p "a " line))
                                        (split-string wire "\n" t))))
              (should (eq emacsvox-flyspell-use-tone
                          (and (string-match-p "^t 721 " wire) t)))
              (should-not (string-match-p "^s$\\|mispeled" wire)))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-tone-works-with-icons-off ()
  "Editing, checking and entering a misspelling play the tone once.
Scanning a buffer or a region should still mark errors quietly."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil)
        (emacsvox-flyspell-use-tone t) (emacsvox-flyspell-tone-pitch 721)
        (emacsvox-flyspell-tone-duration 42) (emacsvox-flyspell-tone-timing 'insert)
        (emacsvox-flyspell-tone-volume 100) (emacsvox-flyspell-tone-shape '(:waveform sine)))
    (unwind-protect
        (pcase-dolist
            (`(,command ,position ,occasion)
             '((self-insert-command 10 edit) (flyspell-word 8 inspection)
               (forward-char 5 navigation)
               (backward-char 14 navigation) (flyspell-buffer 8 nil)
               (flyspell-region 8 nil)))
          (ert-info ((symbol-name command))
            (with-temp-buffer
              (text-mode)
              (insert "Some mispeled today.")
              (let ((emacsvox-use-icons nil))
                (flyspell-mode 1)
                (when (eq occasion 'navigation) (flyspell-buffer)))
              (setq-local flyspell-changes nil)
              (goto-char position)
              (pcase-let*
                  ((`(,plans ,wire)
                    (emacsvox-test--flyspell-output
                     (lambda ()
                       (let ((emacsvox-use-icons nil) (this-command command)
                             (last-command-event ?x) (flyspell-delay 0)
                             (emacsvox-character-echo nil))
                         (cond
                          ((eq command 'flyspell-region)
                           (flyspell-region (point-min) (point-max)))
                          ((memq occasion '(navigation edit))
                           (emacsvox-flyspell--clear-read-errors)
                           (flyspell-pre-command-hook)
                           (call-interactively command)
                           (flyspell-post-command-hook))
                          (t (call-interactively command)))))))
                   (alerts (seq-filter
                            (lambda (plan)
                              (eq 'flyspell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                       :module)))
                            plans)))
                (should (seq-some #'flyspell-overlay-p (overlays-at 8)))
                (should-not (string-match-p "^[ap] " wire))
                (should (= (if occasion 1 0)
                           (cl-count-if (lambda (line) (string-prefix-p "t 721 42" line))
                                        (split-string wire "\n" t))))
                (if (not occasion)
                    (should-not alerts)
                  (should (length= alerts 1))
                  (should (eq occasion
                              (plist-get (emacsvox-aural-concrete-plan-context (car alerts))
                                         :occasion)))
                  (should (plist-get (emacsvox-aural-concrete-plan-facts (car alerts))
                                     :spelling-tone)))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-reply-setup-marks-errors-without-cues ()
  "Notmuch reply construction stays quiet without disabling spell checking."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (skip-unless (require 'notmuch-mua nil t))
  (let ((ispell-program-name "hunspell")
        (ispell-dictionary "en_AU")
        (ispell-process nil)
        (text-mode-hook (list (lambda () (flyspell-mode 1))))
        (message-mode-hook nil)
        (message-auto-save-directory nil)
        (message-signature nil)
        (message-directory (make-temp-file "emacsvox-spelling-mail-" t))
        (notmuch-mua-user-agent-function nil)
        (notmuch-show-process-crypto nil)
        (notmuch-message-replied-tags nil)
        (flyspell-pre-buffer nil)
        (this-command 'notmuch-show-reply)
        icons)
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'emacsvox-icon)
                     (lambda (icon) (push icon icons)))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest args)
                       (when (eq (plist-get args :module) 'flyspell)
                         (ert-fail "Unexpected spelling cue during reply setup"))))
                    ((symbol-function 'notmuch-call-notmuch-sexp)
                     (lambda (&rest _)
                       '(:reply-headers
                         (:From "Tester <test@example.invalid>"
                          :To "Qzxv Qzxq <sender@example.invalid>"
                          :Subject "Re: I start to like Emacsvox")
                         :original
                         (:headers
                          (:From "Qzxv Qzxq <sender@example.invalid>"
                           :Date "Thu, 15 Oct 2026 12:42:28 +0200")))))
                    ((symbol-function 'notmuch-mua-pop-to-buffer)
                     (lambda (&rest _) (notmuch-message-mode)))
                    ((symbol-function 'notmuch-address-setup) #'ignore)
                    ((symbol-function 'notmuch-fcc-header-setup) #'ignore)
                    ((symbol-function 'notmuch-mua-maybe-set-window-dedicated)
                     #'ignore)
                    ((symbol-function 'notmuch-show-insert-body)
                     (lambda (&rest _)
                       (insert "Hello,\nEmacsvox helps me read mail.\n"))))
            (notmuch-mua-reply "synthetic-message")
            (should flyspell-mode)
            (should flyspell-changes)
            (should-not (memq 'help icons))
            (setq icons nil)
            (let ((text (buffer-string))
                  (position (point)))
              (flyspell-post-command-hook)
              (should-not icons)
              (should-not flyspell-changes)
              (should (= (point) position))
              (should (equal (buffer-substring-no-properties
                              (point-min) (point-max))
                             (substring-no-properties text)))
              (should (seq-some #'flyspell-overlay-p
                                (overlays-in (point-min) (point-max)))))))
      (when (process-live-p ispell-process) (delete-process ispell-process))
      (delete-directory message-directory t))))

(ert-deftest emacsvox-flyspell-sent-mail-rechecks-restored-words-quietly ()
  "Sending can rewrite a draft.  Only subsequent edits should cue."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (message-mode-hook nil)
        (message-auto-save-directory nil)
        (message-send-method-alist '((mail always always))) ; In-memory delivery.
        (message-mail-alias-type nil) (message-buffer-list nil)
        (emacsvox-use-icons t) (emacsvox-flyspell-use-tone t)
        (emacsvox-flyspell-use-earcon nil))
    (unwind-protect
        (dolist (type-before-check '(nil t))
          (with-temp-buffer
            (message-mode)
            (buffer-enable-undo)
            (insert "From: Writer <writer@example.org>\n"
                    "To: Reader <reader@example.org>\nSubject: Test\n"
                    mail-header-separator "\n\nqzxq qzxv\n")
            (let ((body (save-excursion (message-goto-body) (point)))
                  (this-command 'message-send) cues)
              ;; Org Msg replaces the draft for delivery, then undoes the export.
              (setq-local message-send-hook
                          (list (lambda ()
                                  (delete-region body (point-max))
                                  (goto-char body)
                                  (insert "Prepared text.\n"))))
              (setq-local message-sent-hook (list (lambda () (undo-boundary) (undo))))
              (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                        ((symbol-function 'tts-speak) #'ignore)
                        ((symbol-function 'emacsvox-aural-submit-actions)
                         (lambda (&rest args)
                           (when (eq (plist-get args :module) 'flyspell)
                             (push (car flyspell-word) cues)))))
                (flyspell-mode 1)
                (flyspell-buffer)
                (setq buffer-undo-list nil flyspell-changes nil)
                (goto-char (point-min))
                (flyspell-pre-command-hook)
                (should (message-send))
                (should (equal (buffer-substring-no-properties body (point-max))
                               "\nqzxq qzxv\n"))
                (should flyspell-changes)
                (when type-before-check
                  (cl-letf (((symbol-function 'input-pending-p) #'always))
                    (flyspell-post-command-hook))
                  (should flyspell-changes)
                  (setq this-command 'newline)
                  (goto-char body)
                  (search-forward "qzxv")
                  (flyspell-pre-command-hook)
                  (replace-match "qzxy" t t)
                  (delete-char 1)
                  (insert "\n"))
                (flyspell-post-command-hook)
                (should-not flyspell-changes)
                (should (equal cues (when type-before-check '("qzxy"))))
                (dolist (word (list "qzxq" (if type-before-check "qzxy" "qzxv")))
                  (goto-char body)
                  (search-forward word)
                  (should (seq-some #'flyspell-overlay-p
                                    (overlays-at (1- (point))))))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-entry-keeps-character-speech ()
  "The spelling cue must not stop the letter just sent to the server."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil)
        (emacsvox-flyspell-use-tone nil) (tts-stop-immediately t))
    (unwind-protect
        (with-temp-buffer
          (text-mode)
          (insert "Some mispeled today.")
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
            (flyspell-mode 1)
            (flyspell-buffer))
          (goto-char 5)
          (setq flyspell-changes nil)
          (pcase-let* ((this-command 'forward-char)
                       (`(,plans ,wire)
                        (emacsvox-test--flyspell-output
                         (lambda ()
                           (flyspell-pre-command-hook)
                           (call-interactively this-command)
                           (flyspell-post-command-hook))))
                       (letter (string-match "^l {m}" wire))
                       (cue (string-match "^a " wire)))
            (should (= (point) 6))
            (should (and letter cue (< letter cue)))
            (should-not (string-match-p "^s$" wire letter))
            (should (eq (plist-get (emacsvox-aural-concrete-plan-context (car plans))
                                   :occasion)
                        'navigation))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-editing-keeps-spelling-cues ()
  "Cue each typing error once in ordinary text and mail drafts."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell")
        (ispell-dictionary "en_AU")
        (ispell-process nil)
        (text-mode-hook nil)
        (message-mode-hook nil)
        (message-auto-save-directory nil))
    (unwind-protect
        (dolist (mode '(text-mode message-mode))
          (with-temp-buffer
            (funcall mode)
            (when (eq mode 'message-mode)
              (insert "To: test@example.invalid\nSubject: Test\n"
                      mail-header-separator "\n\n"))
            (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
              (flyspell-mode 1))
            (should flyspell-mode)
            (let ((start (point))
                  (this-command 'newline)
                  (flyspell-incorrect-hook
                   (list #'emacsvox-flyspell--incorrect)))
              (insert "mispeled")
              (flyspell-pre-command-hook)
              (insert "\n")
              ;; Multiple edits can queue the same word more than once.
              (setq flyspell-changes (make-list 4 (cons start (point))))
              (ert-info ((format "%s initial edit" mode))
                (should (equal (emacsvox-test--flyspell-after-command) '(edit))))
              (should (seq-some #'flyspell-overlay-p
                                (overlays-in start (point))))
              ;; A later edit must still announce a misspelling.
              (goto-char start)
              (delete-region start (point-max))
              (insert "mispeledx")
              (flyspell-pre-command-hook)
              (insert "\n")
              (ert-info ((format "%s subsequent edit" mode))
                (should (equal (emacsvox-test--flyspell-after-command) '(edit)))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-repeated-changes-cue-once-per-word ()
  "Interleaved checks of two errors give one cue for each word."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell")
        (ispell-dictionary "en_AU")
        (ispell-process nil)
        (text-mode-hook nil))
    (unwind-protect
        (with-temp-buffer
          (text-mode)
          (insert "mispeled qzxq\n")
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
            (flyspell-mode 1))
          (let ((this-command 'newline)
                (flyspell-pre-point nil))
            (dotimes (_ 2)
              (setq flyspell-changes '((1 . 9) (10 . 14) (1 . 9) (10 . 14)))
              (should (equal (emacsvox-test--flyspell-after-command) '(edit edit))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-reading-owns-post-command-cue ()
  "Reading a flagged word prevents a later cue from the real automatic checker."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (message-mode-hook nil)
        (message-auto-save-directory nil))
    (unwind-protect
        (with-temp-buffer
          (message-mode)
          (insert "To: test@example.invalid\nSubject: Test\n" mail-header-separator
                  "\n\nQzxv Qzxq <sender@example.invalid> writes:\n> Hello,\n")
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
            (flyspell-mode 1)
            (flyspell-buffer))
          (goto-char (point-min))
          (search-forward "> Hello,")
          (beginning-of-line)
          (setq flyspell-changes nil)
          (let ((this-command 'previous-line))
            (flyspell-pre-command-hook)
            (forward-line -1)
            (let ((text (emacsvox-flyspell--annotate
                         (emacsvox-aural-source-substring
                          (line-beginning-position) (line-end-position)))))
              (should (get-text-property 0 emacsvox-aural-positioned-facts-property text)))
            (should-not (emacsvox-test--flyspell-after-command))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-navigation-does-not-repeat-known-error ()
  "Leaving an unchanged flagged word keeps highlighting without an edit cue."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil)
        (emacsvox-use-icons t) (emacsvox-flyspell-use-tone t)
        (emacsvox-flyspell-use-earcon nil))
    (unwind-protect
        (with-temp-buffer
          (text-mode)
          (insert "This is mispeled.\n\n")
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
            (flyspell-mode 1)
            (flyspell-buffer))
          (let ((this-command 'next-line) cues checked)
            (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest args) (push args cues))))
              ;; Invalidate Flyspell's single-word cache by checking elsewhere.
              (goto-char (point-min))
              (flyspell-word)
              (setq flyspell-changes nil)
              (goto-char 13)
              (flyspell-pre-command-hook)
              (forward-line 1)
              (emacsvox-flyspell--clear-read-errors)
              (let ((flyspell-incorrect-hook
                     (cons (lambda (start end _)
                             (push (cons start end) checked) nil)
                           flyspell-incorrect-hook)))
                (flyspell-post-command-hook))
              (should checked)
              (should-not cues)
              (should (bolp))
              (should (eolp))
              (should (seq-some #'flyspell-overlay-p (overlays-at 13)))
              ;; Reading the flagged word still carries its positioned tone.
              (let ((text (emacsvox-flyspell--annotate
                           (emacsvox-aural-source-substring 9 17))))
                (should (plist-get
                         (car (get-text-property
                               0 emacsvox-aural-positioned-facts-property text))
                         :spelling-tone)))
              ;; A new edit to that word must still produce detection feedback.
              (emacsvox-flyspell--clear-read-errors)
              (goto-char 16)
              (flyspell-pre-command-hook)
              (insert "x")
              (let ((this-command 'self-insert-command)
                    (flyspell-delay 0))
                (flyspell-post-command-hook))
              (should (= 1 (length cues)))
              (should (eq (plist-get (car cues) :occasion) 'edit))
              ;; A first detection during navigation remains useful feedback.
              (setq cues nil)
              (flyspell-delete-all-overlays)
              (goto-char (point-min))
              (flyspell-word)
              (setq flyspell-changes nil)
              (goto-char 13)
              (flyspell-pre-command-hook)
              (forward-line 1)
              (flyspell-post-command-hook)
              (should (= 1 (length cues))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(defun emacsvox-test--flyspell-navigate (prefix messages)
  "Run one Flyspell jump and check the destination and submitted plan."
  (pcase-let*
      ((`(,plans ,wire)
        (emacsvox-test--flyspell-output
         (lambda ()
           (let ((current-prefix-arg prefix)
                 (this-command 'flyspell-goto-next-error)
                 (emacsvox-speak-messages messages))
             (emacsvox-flyspell--clear-read-errors)
             (call-interactively this-command)))))
       (flag (seq-find #'flyspell-overlay-p (overlays-at (point)))))
    (should (length= plans 1))
    (let* ((plan (car plans))
           (context (emacsvox-aural-concrete-plan-context plan))
           (facts (emacsvox-aural-concrete-plan-facts plan)))
      (should (eq (plist-get context :module) 'flyspell))
      (should (eq (plist-get context :occasion) 'navigation))
      (if flag
          (progn
            (should (memq 'focus-entered (plist-get facts :events)))
            (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                           (list 'flyspell-error (overlay-start flag) (overlay-end flag))))
            (should (string-search "mispeled" wire))
            (should (string-search "help.ogg" wire))
            (should-not (string-match-p "No more\\|Restarting" wire)))
        (should (memq 'operation-failed (plist-get facts :events)))
        (should (string-search "q {No more misspelled words " wire))
        (should-not (string-match-p "^[apt] \\|Lead\\|Final\\|From the" wire))))
    wire))

(ert-deftest emacsvox-flyspell-reports-the-number-corrected-in-one-run ()
  "Check the edited words, especially when the last prompt was cancelled."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil)
        (flyspell-correct-default-direction 'backward))
    (unwind-protect
        (save-window-excursion
          (pcase-dolist
              (`(,command ,prefix ,first ,second ,expected ,spoken)
               '((flyspell-correct-wrapper (4) fix fix
                  "My misspelled word in a sentence." "2 corrections")
                 (flyspell-correct-wrapper (64) fix quit
                  "My misspelled word in a sentnce." "1 correction")
                 (flyspell-correct-previous (4) fix stop
                  "My mispeled word in a sentence." "1 correction")
                 (flyspell-correct-next 2 skip fix
                  "My mispeled word in a sentence." "1 correction")
                 (flyspell-correct-region nil fix quit
                  "My misspelled word in a sentnce." "1 correction")
                 (flyspell-correct-region nil same skip
                  "My mispeled word in a sentnce." nil)
                 (flyspell-correct-wrapper (16) fix nil
                  "My misspelled word in a sentnce." "misspelled")))
            (ert-info ((format "%s %S %S %S" command prefix first second))
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (text-mode)
                (insert "My mispeled word in a sentnce.")
                (flyspell-mode 1)
                (flyspell-buffer)
                (when (eq command 'flyspell-correct-region)
                  (push-mark (point-max) t t)
                  (setq mark-active t transient-mark-mode t))
                (goto-char (if (or (eq command 'flyspell-correct-previous)
                                   (equal prefix '(4))) (point-max) (point-min)))
                (let* ((current-prefix-arg prefix)
                       (answers (list first second))
                       (flyspell-correct-interface
                        (lambda (_choices word)
                          (pcase (pop answers)
                            ('quit (signal 'quit nil))
                            ('stop (cons 'stop word))
                            ('skip (cons 'skip word))
                            ('same word)
                            ('fix (if (equal word "mispeled") "misspelled" "sentence"))
                            (_ (ert-fail "Unexpected prompt")))))
                       (out (emacsvox-test--flyspell-output
                             (lambda () (call-interactively command))))
                       (wire (cadr out))
                       (results
                        (cl-loop for plan in (car out)
                                 when (eq (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                     :spelling-result) 'corrected)
                                 collect plan)))
                  (should (equal (buffer-string) expected))
                  (should (= (length results) (if spoken 1 0)))
                  (when spoken (should (string-search (concat "q {" spoken " ") wire)))
                  (when second
                    (should-not (string-match-p "misspelled\\|sentence" wire))))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-directional-correction-reports-empty-searches ()
  "Report an empty direction on each request, even when messages are silent."
  (dolist (case '((flyspell-correct-previous 1)
                  (flyspell-correct-next 21)
                  (flyspell-correct-wrapper 1)
                  (flyspell-correct-wrapper 21 (16))
                  (flyspell-correct-wrapper 21 (4) forward)
                  (flyspell-correct-wrapper 1 (64) forward)))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (text-mode)
        (insert "Some mispeled text today.")
        (setq-local flyspell-mode t)
        (make-flyspell-overlay 6 14 'flyspell-incorrect 'highlight)
        (goto-char (nth 1 case))
        (let ((this-command (car case))
              (current-prefix-arg (nth 2 case))
              (flyspell-correct-default-direction (or (nth 3 case) 'backward)))
          (dolist (messages '(nil t))
            (pcase-let* ((`(,plans ,wire)
                          (emacsvox-test--flyspell-output
                           (lambda ()
                             (let ((emacsvox-speak-messages messages))
                               (call-interactively this-command)))))
                         (plan (car plans)))
              (should (= (point) (nth 1 case)))
              (should (= (length plans) 1))
              (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                          'flyspell))
              (should (equal (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)
                             '(operation-failed)))
              (should (string-search "q {No more misspelled words " wire))
              (should-not (string-match-p "^[apt] \\|mispeled" wire)))))))))

(ert-deftest emacsvox-flyspell-navigation-boundaries-and-wrap ()
  "Keep the restart and line together.  A failed jump never reads the last line."
  (dolist (messages '(nil t))
    (with-temp-buffer
      (text-mode)
      (insert "Lead line.\nA mispeled word.\nFinal line.")
      (setq-local flyspell-mode t)
      (make-flyspell-overlay 14 22 'flyspell-incorrect 'highlight)
      (let ((flyspell-old-buffer-error nil) (flyspell-old-pos-error nil))
        (goto-char (point-min))
        (should-not (string-search "From the" (emacsvox-test--flyspell-navigate nil messages)))
        (should (= (point) 14))
        (emacsvox-test--flyspell-navigate nil messages)
        (should (eobp))
        (let ((wire (emacsvox-test--flyspell-navigate nil messages)))
          (should (= (point) 14))
          (should (eq messages (and (string-search "From the beginning" wire) t))))
        (emacsvox-test--flyspell-navigate '(4) messages)
        (should (bobp))
        (let ((wire (emacsvox-test--flyspell-navigate '(4) messages)))
          (should (seq-find #'flyspell-overlay-p (overlays-at (point))))
          (should (eq messages (and (string-search "From the end" wire) t))))))))

(ert-deftest emacsvox-flyspell-navigation-first-word-and-empty-buffer ()
  "The first word can be flagged even when Flyspell says it reached the edge."
  (with-temp-buffer
    (text-mode)
    (setq-local flyspell-mode t)
    (let ((flyspell-old-buffer-error nil) (flyspell-old-pos-error nil))
      (dotimes (_ 2) (emacsvox-test--flyspell-navigate nil nil))
      (insert "mispeled word.")
      (make-flyspell-overlay 1 9 'flyspell-incorrect 'highlight)
      (emacsvox-test--flyspell-navigate '(4) t)
      (should (seq-find #'flyspell-overlay-p (overlays-at (point)))))))

(ert-deftest emacsvox-flyspell-character-cues-follow-word-entry ()
  "Character movement cues the entered word, never its following space."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (emacsvox-use-icons t))
    (unwind-protect
        (with-temp-buffer
          (text-mode)
          (insert "a mispeled z\n")
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
            (flyspell-mode 1)
            (flyspell-buffer))
          (dolist (tone '(t nil))
            (let ((emacsvox-flyspell-use-tone tone)
                  (emacsvox-flyspell-use-earcon (not tone)) cues)
              (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                         (lambda (&rest args)
                           (push (list (point) (plist-get args :occasion)) cues)))
                        ((symbol-function 'emacsvox-icon)
                         (lambda (icon) (when (eq icon 'help) (push 'legacy cues))))
                        ((symbol-function 'tts-letter) #'ignore)
                        ((symbol-function 'tts-speak) #'ignore)
                        ((symbol-function 'tts-stop) #'ignore))
                (dolist (step '((2 forward-char 3 t) (3 forward-char 4 nil)
                                (10 forward-char 11 nil) (12 backward-char 11 nil)
                                (11 backward-char 10 t) (10 backward-char 9 nil)
                                (3 backward-char 2 nil) (2 right-char 3 t)
                                (12 left-char 11 nil) (11 left-char 10 t)))
                  ;; Make the checker revisit the word instead of using its cache.
                  (goto-char 12)
                  (flyspell-word)
                  (setq cues nil flyspell-changes nil)
                  (goto-char (nth 0 step))
                  (let ((this-command (nth 1 step)))
                    (emacsvox-flyspell--clear-read-errors)
                    (flyspell-pre-command-hook)
                    (call-interactively this-command)
                    (flyspell-post-command-hook))
                  (ert-info ((format "tone %S, step %S" tone step))
                    (should (= (point) (nth 2 step)))
                    (should (equal cues (when (nth 3 step)
                                        (list (list (nth 2 step) 'navigation))))))))))
          (should (equal (buffer-substring-no-properties (point-min) (point-max))
                         "a mispeled z\n")))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-cues-flagged-repetitions-once ()
  "Follow Flyspell's duplicate overlay and its exceptions when checking or moving."
  (skip-unless (executable-find "hunspell"))
  (skip-unless (file-exists-p "/usr/share/hunspell/en_AU.dic"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil)
        (flyspell-mark-duplications-exceptions '((nil "that")))
        (emacsvox-flyspell-use-tone t) (emacsvox-flyspell-tone-pitch 721)
        (emacsvox-flyspell-tone-duration 42) (emacsvox-flyspell-tone-timing 'insert)
        (emacsvox-flyspell-tone-volume 100) (emacsvox-flyspell-tone-shape '(:waveform sine)))
    (unwind-protect
        (pcase-dolist
            (`(,prefix ,word ,command ,occasion)
             '(("Try the " "the" flyspell-word inspection)
               ("Try the " "the" self-insert-command edit)
               ("Try the " "the" forward-char navigation)
               ("Try the " "the" backward-char navigation)
               ("A mispeled word is " "mispeled" right-char navigation)
               ("A mispeled word is " "mispeled" left-char navigation)
               ("Try the " "the" flyspell-buffer nil)
               ("Try that " "that" flyspell-word nil)
               ("Try the " "the" flyspell-word disabled)))
          (ert-info ((format "%s%s, %s, %s" prefix word command occasion))
            (with-temp-buffer
              (text-mode)
              (insert prefix word " today.")
              (let ((start (1+ (length prefix)))
                    (end (+ 1 (length prefix) (length word)))
                    (flyspell-mark-duplications-flag (not (eq occasion 'disabled))))
                (let ((emacsvox-use-icons nil))
                  (flyspell-mode 1)
                  (when (eq occasion 'navigation) (flyspell-buffer)))
                (setq-local flyspell-changes nil)
                (goto-char (pcase command
                             ((or 'right-char 'forward-char) (1- start))
                             ('flyspell-word (1+ start))
                             (_ end)))
                (pcase-let*
                    ((`(,plans ,wire)
                      (emacsvox-test--flyspell-output
                       (lambda ()
                         (let ((this-command command) (last-command-event ?\s)
                               (emacsvox-character-echo nil) (emacsvox-word-echo nil)
                               (flyspell-delay 0))
                           (emacsvox-flyspell--clear-read-errors)
                           (flyspell-pre-command-hook)
                           (call-interactively command)
                           (flyspell-post-command-hook)))))
                     (alerts
                      (seq-filter
                       (lambda (plan)
                         (eq (plist-get (emacsvox-aural-concrete-plan-context plan)
                                        :module) 'flyspell))
                       plans))
                     (expected (if (memq occasion '(inspection navigation edit)) 1 0)))
                  (should (eq (or (eq command 'flyspell-buffer) (= expected 1))
                              (eq (get-char-property start 'face) 'flyspell-duplicate)))
                  (should (= expected (length alerts)))
                  (dolist (pattern '("^a .*/help[.]" "^t 721 42"))
                    (should (= expected
                               (cl-count-if (lambda (line) (string-match-p pattern line))
                                            (split-string wire "\n" t)))))
                  (when alerts
                    (let ((plan (car alerts)))
                      (should (eq occasion
                                  (plist-get (emacsvox-aural-concrete-plan-context plan)
                                             :occasion)))
                      (should (equal '(spelling-error-located)
                                     (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                :events))))))))))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-wrap-includes-a-flag-at-point-min ()
  "Wrap to a flagged first word, then continue to the next one."
  (dolist (messages '(nil t))
    (dolist (second '(nil t))
      (with-temp-buffer
        (text-mode)
        (insert "mispeled first.\nAnother mispeled word.")
        (setq-local flyspell-mode t)
        (make-flyspell-overlay 1 9 'flyspell-incorrect 'highlight)
        (when second (make-flyspell-overlay 25 33 'flyspell-incorrect 'highlight))
        (let ((flyspell-old-buffer-error nil) (flyspell-old-pos-error nil))
          (goto-char (point-max))
          (emacsvox-test--flyspell-navigate nil messages)
          (should (eobp))
          (let ((wire (emacsvox-test--flyspell-navigate nil messages)))
            (should (bobp))
            (should (eq messages (and (string-search "From the beginning" wire) t))))
          (emacsvox-test--flyspell-navigate nil messages)
          (should (= (point) (if second 25 (point-max)))))))))

(defun emacsvox-test--flyspell-edit (text function)
  "Run FUNCTION on a checked TEXT with a private spelling process."
  (unless (and (executable-find "hunspell")
               (file-exists-p "/usr/share/hunspell/en_AU.dic"))
    (ert-skip "Needs Hunspell with en_AU"))
  (let ((ispell-program-name "hunspell") (ispell-dictionary "en_AU")
        (ispell-process nil) (text-mode-hook nil) (flyspell-abbrev-p nil)
        (flyspell-issue-message-flag nil) (flyspell-issue-welcome-flag nil)
        (emacsvox-speak-messages nil) (last-command nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (insert text)
            (flyspell-mode 1)
            (flyspell-buffer)
            (goto-char 9)
            (funcall function)))
      (when (process-live-p ispell-process) (delete-process ispell-process)))))

(ert-deftest emacsvox-flyspell-chooser-keeps-edits-made-while-waiting ()
  "Never replace a newer word or an identical word inserted before the target."
  (dolist (action '(move same change extend later))
    (ert-info ((symbol-name action))
      (emacsvox-test--flyspell-edit
       "Keep mispeled today."
       (lambda ()
         (let* (edited
                (flyspell-correct-interface
                 (lambda (_choices _word)
                   (save-excursion
                     (pcase action
                       ('move (goto-char 1) (insert "Blue "))
                       ('same (goto-char 6) (insert "mispeled "))
                       ('change (delete-region 6 14) (goto-char 6) (insert "rewritten"))
                       ('extend (goto-char 14) (insert "more"))
                       ('later (goto-char (point-max)) (insert " More."))))
                   (setq edited (buffer-string))
                   "misspelled")))
           (if (eq action 'later)
               (progn
                 (cl-letf (((symbol-function 'emacsvox-aural-submit) #'ignore))
                   (call-interactively #'flyspell-correct-at-point))
                 (should (equal (buffer-string) "Keep misspelled today. More.")))
             (should-error (call-interactively #'flyspell-correct-at-point) :type 'user-error)
             (should (equal (buffer-string) edited)))))))))

(ert-deftest emacsvox-flyspell-failed-insertion-restores-word-and-protection ()
  "A refused or partial replacement leaves the word and its privacy mark intact."
  (dolist (command '(flyspell-correct-at-point flyspell-auto-correct-word
                     flyspell-auto-correct-previous-word))
    (dolist (failure '(empty partial))
      (ert-info ((format "%S %S" command failure))
        (emacsvox-test--flyspell-edit
         "Keep mispeled today."
         (lambda ()
           (let* ((overlay (make-overlay 6 14))
                  (flyspell-correct-interface (lambda (_choices _word) "misspelled"))
                  (flyspell-insert-function
                   (lambda (_word)
                     (when (eq failure 'partial)
                       (insert "m")
                       (user-error "Failed insertion")))))
             (overlay-put overlay 'secret t)
             (overlay-put overlay 'evaporate t)
             (when (eq command 'flyspell-auto-correct-previous-word)
               (goto-char (point-max)))
             (should-error (call-interactively command) :type 'user-error)
             (should (equal (buffer-string) "Keep mispeled today."))
             (should (= (overlay-start overlay) 6))
             (should (= (overlay-end overlay) 14))
             (should (emacsvox-aural--password-at-p 7))
             (should-not (emacsvox-aural--password-at-p 14))
             (should (seq-find #'flyspell-overlay-p (overlays-at 7))))))))))

(ert-deftest emacsvox-flyspell-refused-second-correction-keeps-the-first ()
  "Only the failing replacement in a rapid correction is undone."
  (emacsvox-test--flyspell-edit
   "My mispeled word in a sentnce."
   (lambda ()
     (buffer-enable-undo)
     (goto-char (point-min))
     (let ((current-prefix-arg '(4))
           (flyspell-correct-interface
            (lambda (_choices word)
              (if (equal word "mispeled") "misspelled" "sentence")))
           (flyspell-insert-function (lambda (word)
                                       (unless (equal word "sentence") (insert word)))))
       (should-error (call-interactively #'flyspell-correct-next) :type 'user-error)
       (should (equal (buffer-string) "My misspelled word in a sentnce."))))))

(provide 'emacsvox-flyspell-tests)
