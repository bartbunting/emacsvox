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
     :after emacsvox--advice-which-key--show-page-after)
    (which-key--hide-popup
     :after emacsvox--advice-which-key--hide-popup-after)
    (which-key-abort
     :after emacsvox--advice-which-key-abort-after)
    (which-key-undo-key
     :after emacsvox--advice-which-key-undo-key-after)
    (which-key-show-standard-help
     :before emacsvox--advice-which-key-show-standard-help-before)
    (which-key-show-next-page-cycle
     :after emacsvox--advice-which-key-show-next-page-cycle-after)
    (which-key-show-previous-page-cycle
     :after emacsvox--advice-which-key-show-previous-page-cycle-after)
    (which-key-show-next-page-no-cycle
     :after emacsvox--advice-which-key-show-next-page-no-cycle-after)
    (which-key-show-previous-page-no-cycle
     :after emacsvox--advice-which-key-show-previous-page-no-cycle-after)
    (which-key-show-top-level
     :after emacsvox--advice-which-key-show-top-level-after)
    (which-key-show-major-mode
     :after emacsvox--advice-which-key-show-major-mode-after)
    (which-key-show-full-major-mode
     :after emacsvox--advice-which-key-show-full-major-mode-after)
    (which-key-show-minor-mode-keymap
     :after emacsvox--advice-which-key-show-minor-mode-keymap-after)
    (which-key-show-keymap
     :after emacsvox--advice-which-key-show-keymap-after))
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

(ert-deftest emacsvox-which-key-popup-feedback-is-target-aware ()
  "Only the matching interactive popup-closing command gives feedback."
  (let ((ems--interactive-fn-name 'which-key-abort)
        events)
    (cl-letf (((symbol-function 'tts-stop)
               (lambda (&rest arguments)
                 (push (cons 'stop arguments) events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-which-key--hide-popup-after)
      (emacsvox--advice-which-key-abort-after))
    (should
     (equal
      (nreverse events)
      '((stop all) (icon close-object))))))

(ert-deftest emacsvox-which-key-paging-feedback-is-target-aware ()
  "Only matching interactive paging announces the resulting page."
  (let ((ems--interactive-fn-name 'which-key-show-next-page-cycle)
        (which-key--pages-obj
         (make-which-key--pages :page-nums '(2 3 1) :num-pages 3))
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (emacsvox--advice-which-key-show-previous-page-cycle-after)
      (emacsvox--advice-which-key-show-next-page-cycle-after))
    (should
     (equal
      (nreverse events)
      '((icon scroll) (speak "page 2 of 3"))))))

(ert-deftest emacsvox-which-key-show-feedback-is-target-aware ()
  "Only the matching interactive display command produces an opening cue."
  (let ((ems--interactive-fn-name 'which-key-show-major-mode)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-which-key-show-top-level-after)
      (emacsvox--advice-which-key-show-major-mode-after))
    (should (equal events '(open-object)))))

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
                     '("page 1 of 2" "a  forward-word" "a  forward-word"))))))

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
        (speak (symbol-function 'tts-speak)) spoken packets)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text)
                 (push (if (get-text-property 0 emacsvox-aural-concrete-plan-property text)
                           text (emacsvox-aural-prepare-text text))
                       spoken)
                 (funcall speak text)))
              ((symbol-function 'process-send-string)
               (lambda (process packet)
                 (when (eq process tts-speaker-process) (push packet packets)))))
      (if arguments (apply #'funcall-interactively command arguments)
        (call-interactively command))
      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
      (list (nreverse spoken) (apply #'concat (nreverse packets))))))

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

(provide 'emacsvox-which-key-tests)
;;; emacsvox-which-key-tests.el ends here
