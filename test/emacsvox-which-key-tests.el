;;; emacsvox-which-key-tests.el --- Which-Key advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Which-Key advice.

;;; Code:

(require 'ert)
(require 'which-key)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-which-key.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--which-key-advice
  '((which-key--propertize-key :around emacsvox--advice-which-key--propertize-key-around)
    (which-key--echo :around emacsvox--advice-which-key--echo-around)
    (which-key--show-page
     :around emacsvox--advice-which-key--show-page-around)
    (which-key--hide-popup
     :after emacsvox--advice-which-key--hide-popup-after)
    (which-key-abort
     :around emacsvox--advice-which-key-abort-around)
    (which-key-undo-key
     :around emacsvox--advice-which-key-undo-key-around)
    (which-key-show-next-page-no-cycle
     :around emacsvox--advice-which-key-show-next-page-no-cycle-around)
    (which-key-show-previous-page-no-cycle
     :around emacsvox--advice-which-key-show-previous-page-no-cycle-around)
    (which-key-show-standard-help
     :around emacsvox--advice-which-key-show-standard-help-around))
  "Current Which-Key commands and their direct advice.")

(ert-deftest emacsvox-which-key-advice-is-directly-registered ()
  "Which-Key advice is attached directly to current Emacs 31 targets."
  (dolist (entry emacsvox-test--which-key-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-which-key-failed-display-leaves-replay-alone ()
  "When a page cannot fit, never announce a stale popup buffer."
  (with-temp-buffer
    (insert "Old list")
    (let ((which-key--buffer (current-buffer)) (which-key--pages-obj nil)
          (overriding-terminal-local-map nil) (pre-command-hook nil)
          (emacsvox-which-key--auto-speak t) (emacsvox-speak-messages nil)
          (emacsvox-which-key--page-cache "Last successful list") events)
      (cl-letf (((symbol-function 'emacsvox-icon) (lambda (icon) (push icon events)))
                ((symbol-function 'tts-speak) (lambda (text) (push text events))))
        (which-key--show-page)
        (should-not events)
        (emacsvox-which-key-speak)
        (should (equal events '("Last successful list")))))))

(ert-deftest emacsvox-which-key-reads-visible-page-and-replays-after-dismissal ()
  "The first page has number one and its content survives dismissal."
  (with-temp-buffer
    (insert "a  forward-word")
    (let ((which-key--buffer (current-buffer))
          (which-key--pages-obj
           (make-which-key--pages :page-nums '(1 2) :num-pages 2))
          emacsvox-which-key--page-cache spoken)
      (cl-letf (((symbol-function 'which-key--popup-showing-p)
                 (lambda () (and which-key--pages-obj t)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push text spoken))))
        (emacsvox-which-key-speak)
        (setq which-key--pages-obj nil)
        (erase-buffer)
        (emacsvox-which-key-speak))
      (should (equal (nreverse spoken)
                     '("page 1 of 2\na  forward-word" "page 1 of 2\na  forward-word"))))))

(defvar emacsvox-test--which-keys nil)
(defvar tts-default-voice)

(defmacro emacsvox-test--with-which-key (&rest body)
  "Exercise real popups without leaving a transient map or timer behind."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (let* ((which-key--buffer nil)
            (which-key-buffer-name (generate-new-buffer-name " *Which-Key test*"))
            (which-key--pages-obj nil) (which-key--paging-timer nil)
            (which-key--last-try-2-loc nil) (which-key--timer nil)
            (which-key--saved-window-configuration nil)
            (which-key-side-window-location 'bottom) (which-key-max-display-columns 1)
            (which-key-popup-type 'side-window) (which-key-side-window-max-height 4)
            (which-key-show-prefix 'echo) (which-key-persistent-popup nil)
            (which-key-idle-secondary-delay nil)
            (pre-command-hook nil) (post-command-hook nil)
            (overriding-terminal-local-map nil) (unread-command-events nil)
            (emacsvox-test--which-keys (make-sparse-keymap))
            (emacsvox-which-key--auto-speak t) (emacsvox-which-key--page-cache nil)
            (emacsvox-speak-messages nil)
            (emacsvox-use-icons t) (emacsvox-play-program nil)
            (tts-default-voice 'neutral) (tts-quiet nil) (tts-program "log-null")
            (tts-stop-immediately t) (tts-notify-process nil)
            (tts-speaker-process (make-pipe-process :name "which-key-test" :noquery t))
            (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
            (emacsvox-aural-presentation-history nil))
       (unwind-protect
           (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () "")))
             (with-temp-buffer
               (set-window-buffer (selected-window) (current-buffer))
               (setq-local voice-lock-mode t)
               ,@body))
         (when (timerp which-key--paging-timer) (cancel-timer which-key--paging-timer))
         (when (buffer-live-p which-key--buffer) (kill-buffer which-key--buffer))
         (delete-process tts-speaker-process)))))

(defun emacsvox-test--which-key-output (command &rest arguments)
  "Run COMMAND with ARGUMENTS and collect its prepared text and speech packets."
  (let ((this-command command) (real-this-command command)
        (speak (symbol-function 'tts-speak)) (read-key-fn (symbol-function 'read-key))
        spoken packets outcome)
    (cl-letf (((symbol-function 'read-key)
               (lambda (&rest args)
                 ;; Start capture after answering the C-h dispatch prompt.
                 (prog1 (apply read-key-fn args) (setq spoken nil packets nil))))
              ((symbol-function 'tts-speak)
               (lambda (text)
                 (push (if (get-text-property 0 emacsvox-aural-concrete-plan-property text)
                           text (emacsvox-aural-prepare-text text))
                       spoken)
                 (funcall speak text)))
              ((symbol-function 'process-send-string)
               (lambda (process packet)
                 (when (eq process tts-speaker-process) (push packet packets)))))
      (condition-case nil
          (if arguments (apply #'funcall-interactively command arguments)
            (call-interactively command))
        (quit (setq outcome 'quit)))
      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
      (list (nreverse spoken) (apply #'concat (nreverse packets)) outcome))))

(defun emacsvox-test--which-key-display (key command)
  "Display a single KEY for COMMAND and return speech and packets."
  (setq emacsvox-test--which-keys (make-sparse-keymap))
  (define-key emacsvox-test--which-keys (kbd key) command)
  (emacsvox-test--which-key-output 'which-key-show-keymap 'emacsvox-test--which-keys t))

(ert-deftest emacsvox-which-key-replays-the-last-displayed-bindings ()
  "An echo-area list and a quiet popup both replace an older page."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-which-key
    (emacsvox-test--which-key-display "f" #'forward-word)
    (should (which-key--popup-showing-p))
    (which-key--hide-popup)
    (let* ((which-key-popup-type 'minibuffer)
           (emacsvox-speak-messages t)
           (result (emacsvox-test--which-key-display "b" #'backward-word)))
      (should (string-search "backward-word" (current-message)))
      (should (length= (car result) 1))
      (should (string-search "backward-word" (caar result)))
      (should-not (string-search "forward-word" (cadr result)))
      (should (equal (car result) (car (emacsvox-test--which-key-output
                                        'emacsvox-which-key-speak)))))
    (setq emacsvox-which-key--auto-speak nil)
    (should-not (car (emacsvox-test--which-key-display "n" #'next-line)))
    (which-key--hide-popup)
    (let ((review (emacsvox-test--which-key-output 'emacsvox-which-key-speak)))
      (should (string-search "next-line" (cadr review)))
      (should-not (string-search "forward-word" (cadr review))))))

(ert-deftest emacsvox-which-key-review-follows-the-displayed-page ()
  "Read the current popup with its marks and keep a redacted closed page."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (emacsvox-test--with-which-key
    (emacsvox-test--which-key-display "f" #'forward-word)
    (with-current-buffer which-key--buffer
      (save-excursion
        (goto-char (point-min))
        (search-forward "forward")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)))
    (let ((out (emacsvox-test--command-output 'emacsvox-which-key-speak)))
      (emacsvox-test--check-live-only out "forward")
      (should-not (string-search "/button." (car out))))
    (should-not (string-search "forward" (prin1-to-string emacsvox-which-key--page-cache)))
    (which-key--hide-popup)
    (let ((wire (car (emacsvox-test--command-output 'emacsvox-which-key-speak))))
      (should-not (string-search "forward" wire))
      (should (string-search "word" wire)))))

(defun emacsvox-test--which-key-voice (text word)
  "Return the logical voice on WORD in prepared TEXT."
  (let ((plan (get-text-property (string-search word text)
                                 emacsvox-aural-concrete-plan-property text)))
    (emacsvox-aural-concrete-content-voice-request
     (emacsvox-aural-concrete-plan-content plan))))

(ert-deftest emacsvox-which-key-respects-voice-lock-in-the-origin-buffer ()
  "Opening, inspecting and replaying a page use the same local face settings."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-which-key
    (let ((page (caar (emacsvox-test--which-key-display "x" #'forward-word))))
      (should (eq 'bolden (emacsvox-test--which-key-voice page "x")))
      (should (eq 'monotone (emacsvox-test--which-key-voice page "forward-word"))))
    (setq-local voice-setup-local-map (make-hash-table :test #'eq))
    (puthash 'which-key-key-face 'voice-animate voice-setup-local-map)
    (should (eq 'animate (emacsvox-test--which-key-voice
                         (caar (emacsvox-test--which-key-output 'emacsvox-which-key-speak))
                         "x")))
    (which-key--hide-popup)
    (let ((voice-lock-mode nil))
      (should-not (eq 'animate (emacsvox-test--which-key-voice
                               (caar (emacsvox-test--which-key-output
                                      'emacsvox-which-key-speak))
                               "x"))))))

(ert-deftest emacsvox-which-key-names-the-keys-without-changing-the-list ()
  "A punctuation key stays identifiable with punctuation speech off."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-which-key
    (let ((tts-punctuation-mode 'none) (which-key-side-window-max-height 12)
          (which-key-show-prefix nil))
      (dolist (key '("?" "C-?" "C--" "M-;" "C-S-<left>" "<backtab>" "<deletechar>"))
        (define-key emacsvox-test--which-keys (kbd key) #'forward-char))
      (let* ((result (emacsvox-test--which-key-output
                      'which-key-show-keymap 'emacsvox-test--which-keys t))
             (page (caar result)))
        (should (with-current-buffer which-key--buffer
                  (string-search "C-?" (buffer-string))))
        (dolist (name '("control dash" "control question mark" "meta semicolon"
                        "control shift left" "back tab" "delete char"))
          (should (string-search name (cadr result)))
          (should (eq 'bolden (emacsvox-test--which-key-voice page name))))
        (should (= 3 (length (split-string page "question mark" nil))))
        (should (eq 'monotone (emacsvox-test--which-key-voice page "forward-char")))
        (which-key--hide-popup)
        (should (equal page (caar (emacsvox-test--which-key-output
                                   'emacsvox-which-key-speak))))))))

(ert-deftest emacsvox-which-key-speaks-the-full-name-of-an-abbreviated-key ()
  "Keep the special key voice on Space and the ordinary key voice on Control."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-which-key
    (let* ((which-key-special-keys '("SPC" "TAB" "RET"))
           (result (emacsvox-test--which-key-display "C-SPC" #'forward-char))
           (page (caar result)))
      (should (with-current-buffer which-key--buffer
                (string-prefix-p "C-S " (string-trim (buffer-string)))))
      (should (string-search "control space" page))
      (should (eq 'bolden (emacsvox-test--which-key-voice page "control")))
      (should (eq 'lighten (emacsvox-test--which-key-voice page "space"))))))

(defun emacsvox-test--which-key-pages ()
  "Show two pages of well-known keys.  Return their initial speech and packets."
  (dotimes (i 8)
    (define-key emacsvox-test--which-keys (char-to-string (+ i ?a))
                (if (< i 4) #'forward-word #'backward-word)))
  (emacsvox-test--which-key-output 'which-key-show-keymap 'emacsvox-test--which-keys t))

(defun emacsvox-test--which-key-check-page (result icon number description occasion)
  "Check a page on the wire and return the identity of its bindings."
  (let* ((texts (car result)) (wire (cadr result))
         (page (format "page %d of 2" number))
         (sounds (seq-filter (lambda (line) (string-match-p (rx (or ".ogg" ".wav")) line))
                             (split-string wire "\n"))))
    (should (= 1 (length texts)))
    (should (= 1 (cl-count "s" (split-string wire "\n") :test #'equal)))
    (if icon
        (progn
          (should (length= sounds 1))
          (should (string-search (format "/%s." icon) (car sounds)))
          (should (< (string-search (car sounds) wire) (string-search page wire))))
      (should-not sounds))
    (should (< (string-search page wire) (string-search description wire)))
    (should (= 2 (length (split-string wire (format "%d of 2" number) nil))))
    (let* ((text (car texts))
           (plan (get-text-property (string-search description text)
                                    emacsvox-aural-concrete-plan-property text))
           (context (emacsvox-aural-concrete-plan-context plan))
           (facts (emacsvox-aural-concrete-plan-facts plan)))
      (should (eq 'which-key (plist-get context :module)))
      (should (eq occasion (plist-get context :occasion)))
      (should (eq 'key-binding (plist-get facts :field-kind)))
      (when (eq occasion 'navigation)
        (should (memq 'focus-entered (plist-get facts :events))))
      (emacsvox-aural-concrete-plan-object-id plan))))

(ert-deftest emacsvox-which-key-setup-keeps-the-next-truncation-announcement ()
  "Only a deliberate change should speak and cache the truncation notice."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (emacsvox-test--with-which-key
    (let* ((emacsvox-speak-messages t) (emacsvox-last-message nil)
           (message-log-max nil)
           (opened (emacsvox-test--command-output 'which-key-show-top-level)))
      (should (which-key--popup-showing-p))
      (should (buffer-local-value 'truncate-lines which-key--buffer))
      (should-not (string-search "Truncate long lines" (prin1-to-string opened)))
      (should (= 1 (length (nth 1 opened))))
      (which-key--hide-popup)
      (let ((changed (emacsvox-test--command-output 'toggle-truncate-lines 1)))
        (should (string-search "Truncate long lines enabled" (car changed)))
        (should (equal "Truncate long lines enabled" emacsvox-last-message))))))

(ert-deftest emacsvox-which-key-turns-and-reviews-one-page-at-a-time ()
  "The page number and bindings must survive a direct or dispatched page turn."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-which-key
    (let* ((emacsvox-speak-messages t)
           (first (emacsvox-test--which-key-check-page
                   (emacsvox-test--which-key-pages) 'open-object 1 "forward-word" 'state-change))
           (second (emacsvox-test--which-key-check-page
                    (emacsvox-test--which-key-output 'which-key-show-next-page-cycle)
                    'scroll 2 "backward-word" 'navigation)))
      (should-not (equal first second))
      (should (equal second
                     (emacsvox-test--which-key-check-page
                      (emacsvox-test--which-key-output 'emacsvox-which-key-speak)
                      nil 2 "backward-word" 'inspection)))
      (let ((unread-command-events (list ?p)) (emacsvox-speak-messages nil))
        ;; C-h dispatch calls the paging function noninteractively.
        (should (equal first
                       (emacsvox-test--which-key-check-page
                        (emacsvox-test--which-key-output 'which-key-C-h-dispatch)
                        'scroll 1 "forward-word" 'navigation))))
      (which-key--hide-popup)
      (should (equal first
                     (emacsvox-test--which-key-check-page
                      (emacsvox-test--which-key-output 'emacsvox-which-key-speak)
                      nil 1 "forward-word" 'inspection))))))

(ert-deftest emacsvox-which-key-automatic-display-and-empty-map ()
  "A new automatic popup has one Help sound.  An empty map has no opening cue."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-which-key
    (let ((which-key--automatic-display t) (which-key-show-prefix 'top)
          (which-key-side-window-max-height 5))
      (emacsvox-test--which-key-check-page
       (emacsvox-test--which-key-pages) 'help 1 "forward-word" 'state-change))
    (which-key--hide-popup)
    (setq emacsvox-test--which-keys (make-sparse-keymap))
    (let ((result (emacsvox-test--which-key-output
                   'which-key-show-keymap 'emacsvox-test--which-keys t)))
      (should-not (string-search "/open-object." (cadr result)))
      (should-not (car result)))))

(ert-deftest emacsvox-which-key-abort-stops-the-reading-before-closing ()
  "Abort directly and through C-h.  A quit still propagates to the caller."
  (skip-unless (display-graphic-p))
  (dolist (command '(which-key-abort which-key-C-h-dispatch))
    (emacsvox-test--with-which-key
      (dolist (icons '(t nil))
        (emacsvox-test--which-key-pages)
        (should (which-key--popup-showing-p))
        (let* ((emacsvox-use-icons icons)
               (unread-command-events (and (eq command 'which-key-C-h-dispatch) (list ?a)))
               (result (emacsvox-test--which-key-output command))
               (wire (cadr result)))
          (should (eq 'quit (nth 2 result)))
          (should-not (which-key--popup-showing-p))
          (should-not (car result))
          (should (= 1 (cl-count "s" (split-string wire "\n") :test #'equal)))
          (if icons
              (progn
                (should (string-match "^s$" wire))
                (should (string-match "/close-object[.]" wire (match-end 0)))
                (should-not (string-match "/close-object[.]" wire (match-end 0))))
            (should-not (string-search "/close-object." wire))))))))

(ert-deftest emacsvox-which-key-non-wrapping-commands-use-the-current-page ()
  "Stop before the first page and show standard Help after the last page."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-which-key
    (let* ((called 0) (which-key--prefix-help-cmd-backup (lambda () (cl-incf called)))
           (next 'which-key-show-next-page-no-cycle)
           (previous 'which-key-show-previous-page-no-cycle))
      (emacsvox-test--which-key-pages)
      (let ((start (emacsvox-test--which-key-output previous)))
        (should (eq 1 (car (which-key--pages-page-nums which-key--pages-obj))))
        (should-not (string-search "/scroll." (cadr start))))
      (emacsvox-test--which-key-check-page
       (emacsvox-test--which-key-output next) 'scroll 2 "backward-word" 'navigation)
      (emacsvox-test--which-key-check-page
       (emacsvox-test--which-key-output previous) 'scroll 1 "forward-word" 'navigation)
      (emacsvox-test--which-key-output next)
      (should (zerop called))
      (let ((end (emacsvox-test--which-key-output next)))
        (should (= called 1))
        (should-not (which-key--popup-showing-p))
        (should-not (string-search "/scroll." (cadr end)))
        (should-not (string-search "backward-word" (cadr end)))))))

(defun emacsvox-test--which-key-prefix ()
  "Display a nested prefix whose parent has an identifiable sibling."
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c p a") #'forward-word)
    (define-key map (kbd "C-c n") #'backward-word)
    (use-local-map map))
  (which-key--create-buffer-and-show (kbd "C-c p")))

(ert-deftest emacsvox-which-key-undo-keeps-the-parent-bindings ()
  "A direct Undo and C-h u should not cut off the page just displayed."
  (skip-unless (display-graphic-p))
  (dolist (command '(which-key-undo-key which-key-undo which-key-C-h-dispatch))
    (dolist (auto '(t nil))
      (emacsvox-test--with-which-key
        (let ((emacsvox-which-key--auto-speak auto)
              (which-key--prior-show-keymap-args nil))
          (emacsvox-test--which-key-prefix)
          (when (eq command 'which-key-C-h-dispatch)
            (setq unread-command-events (list ?u)))
          (let* ((wire (cadr (emacsvox-test--which-key-output command)))
                 (cue (string-search "/item." wire))
                 (undo (string-search "undo" wire)))
            (should (equal (which-key--current-key-string) "C-c"))
            (should (and cue undo (< cue undo)))
            (should-not (string-search "/open-object." wire))
            (should-not (string-search "s\n" wire cue))
            (if auto
                (should (string-search "backward-word" wire undo))
              (should-not (string-search "backward-word" wire))))
          (let ((review (cadr (emacsvox-test--which-key-output 'emacsvox-which-key-speak))))
            (should (string-search "backward-word" review))
            (should-not (string-search "undo" review))))))))

(ert-deftest emacsvox-which-key-help-follows-the-displayed-page ()
  "C-h h reports the new bindings page and a missing Help command stays quiet."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-which-key
    (let ((saved (get-buffer "*Help*")) (help-window-select nil)
          (which-key--prefix-help-cmd-backup 'describe-prefix-bindings)
          (source (selected-window)))
      (when saved (with-current-buffer saved (rename-buffer " *saved Help*" t)))
      (unwind-protect
          (progn
            (emacsvox-test--which-key-prefix)
            (setq unread-command-events (list ?h))
            (let ((wire (cadr (emacsvox-test--which-key-output 'which-key-C-h-dispatch))))
              (should (string-search "/help." wire))
              (should (get-buffer-window "*Help*"))
              (should (eq source (selected-window))))
            (let ((which-key--prefix-help-cmd-backup nil))
              (should-not
               (string-search "/help." (cadr (emacsvox-test--which-key-output
                                              'which-key-show-standard-help))))))
        (when (get-buffer "*Help*") (kill-buffer "*Help*"))
        (when saved (with-current-buffer saved (rename-buffer "*Help*")))))))

(ert-deftest emacsvox-which-key-auto-speech-keeps-the-toggle-cue ()
  "Message speech must not cancel the on or off sound."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-which-key
    (let ((emacsvox-speak-messages t) (inhibit-message nil) (emacsvox-last-message nil))
      (dolist (step '(("/off." "disabled") ("/on." "enabled")))
        (let* ((wire (cadr (emacsvox-test--which-key-output
                            'emacsvox-which-key-toggle-auto-speak)))
               (cue (string-search (car step) wire)))
          (should cue)
          (should-not (string-search "s\n" wire cue))
          (should (string-search (cadr step) wire cue)))))))

(provide 'emacsvox-which-key-tests)
;;; emacsvox-which-key-tests.el ends here
