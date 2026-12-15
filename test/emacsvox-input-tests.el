;;; emacsvox-input-tests.el --- Input advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Argument handling and native-registration coverage for input prompt advice.

;;; Code:

(require 'cl-lib)
(require 'ert)

(defvar read-passwd--password-hidden)
(defvar read-passwd--hide-password)
(require 'emacsvox-advice)

(defconst emacsvox-test--input-before-targets
  '(read-key-sequence read-key-sequence-vector
    read-char read-char-exclusive)
  "Input readers migrated with generated native prompt advice.")

(defconst emacsvox-test--input-direct-advice
  '((quoted-insert :after emacsvox--advice-quoted-insert-after)
    (read-event :before emacsvox--advice-read-event-before)
    (read-multiple-choice :around
     emacsvox--advice-read-multiple-choice-around)
    (read-event :around emacsvox--advice-choice-read-around)
    (read-key :around emacsvox--advice-choice-read-around)
    (read-passwd--hide-password :after
     emacsvox--advice-read-passwd--hide-password-after)
    (read-passwd-toggle-visibility :after
     emacsvox--advice-read-passwd-toggle-visibility-after)
    (read-char-choice :before emacsvox--advice-read-char-choice-before)
    (yes-or-no-p :around emacsvox--advice-yes-or-no-p-around)
    (y-or-n-p :around emacsvox--advice-y-or-n-p-around)
    (ask-user-about-lock-help :after
     emacsvox--advice-ask-user-about-lock-help-after))
  "Input readers migrated with individually defined native advice.")

(ert-deftest emacsvox-input-advice-is-directly-registered ()
  "Migrated input advice uses native advice directly."
  (dolist (target emacsvox-test--input-before-targets)
    (let ((function (intern (format "emacsvox--advice-%s-before" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (entry emacsvox-test--input-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-input-prompts-never-use-notification-speech ()
  "Event and key prompts use main speech."
  (let ((emacsvox-speak-messages t)
        (emacsvox-last-message nil)
        (emacsvox-read-char-prompt-cache nil)
        speech)
    (cl-letf (((symbol-function 'tts-notify)
               (lambda (&rest _) (ert-fail "Prompt used notification speech")))
              ((symbol-function 'tts-speak)
               (lambda (text) (push text speech)))
              ((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'ems--log-message) #'ignore)
              ((symbol-function 'sox-tones) #'ignore)
              ((symbol-function 'tts-speak-list) #'ignore))
      (dolist (target (append '(read-event read-key) emacsvox-test--input-before-targets))
        (let ((unread-command-events (list ?x)))
          (setq speech nil)
          (ert-info ((symbol-name target))
            (let ((answer (funcall target "Continue?")))
              (should (equal (if (sequencep answer) (aref answer 0) answer) ?x)))
            (should (equal speech '("Continue?")))))))))

(ert-deftest emacsvox-reading-unit-prompt-is-spoken-once-on-main ()
  "Reading choices keep their full instructions and return the chosen extent."
  (dolist (unit '("buffer" "line" "paragraph" "page" "word" "sexp"))
    ;; Isolate each unit's echo area, then exercise repeated reading prompts.
    (let ((emacsvox-speak-messages nil)) (message nil))
    (dolist (choice '((?s . -1) (?r . 1) (?x . nil)))
      (let ((unread-command-events (list (car choice)))
            (emacsvox-speak-messages t)
            (emacsvox-last-message nil)
            (emacsvox-read-char-prompt-cache nil)
            speech notifications)
        (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-speak)
                   (lambda (text) (push text speech)))
                  ((symbol-function 'tts-notify)
                   (lambda (text &rest _) (push text notifications))))
          (should (equal (emacsvox-ask-how-to-speak unit t) (cdr choice))))
        (ert-info ((format "Reading %s with choice %c" unit (car choice)))
          (should-not notifications))
        (should
         (equal speech
                (list (format
                       "Press s to speak start of %s, r for rest of %s. Any key for entire %s "
                       unit unit unit))))
        (should (equal emacsvox-read-char-prompt-cache (car speech)))))))

(ert-deftest emacsvox-reading-unit-quick-choice-preserves-selection ()
  "A quick choice still reads its key without the full instructions."
  (let ((unread-command-events (list ?r))
        (emacsvox-speak-messages nil)
        (emacsvox-last-message nil)
        (emacsvox-read-char-prompt-cache nil))
    (should (= 1 (emacsvox-ask-how-to-speak "paragraph" nil)))
    (should-not emacsvox-read-char-prompt-cache)))

(ert-deftest emacsvox-read-event-advice-uses-explicit-prompt ()
  "Event-reading feedback uses its prompt argument directly."
  (let (speech)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text) (push text speech))))
      (emacsvox--advice-read-event-before "Press a key")
      (emacsvox--advice-read-event-before nil))
    (should (equal speech '("Press a key")))))

(defun emacsvox-test--choice-interaction (keys &optional show-help long-form)
  "Ask a real question and process KEYS, returning observations.
Pass SHOW-HELP and LONG-FORM to the native reader."
  (require 'emacsvox-keymap)
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *question source*"))
          (use-dialog-box nil)
          (kill-ring nil)
          (emacsvox-speak-messages t)
          (old-global-map (current-global-map))
          (map (copy-keymap (current-global-map)))
          (log-message (symbol-function 'ems--log-message))
          answer failure speech notifications review nested logged)
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (insert "Untouched source text")
            (use-global-map map)
            (define-key map (kbd "<f5>")
                        (lambda ()
                          (interactive)
                          (condition-case err
                              (setq answer
                                    (read-multiple-choice
                                     "Continue?" '((?y "yes" "Accept the change")
                                                   (?n "no" "Leave it unchanged"))
                                     "The complete explanation.\nSecond review line."
                                     show-help long-form))
                            ((error quit) (setq failure err)))))
            (define-key map (kbd "<f6>")
                        (lambda ()
                          (interactive)
                          (setq review (list (buffer-name) (point)
                                             (buffer-string)))))
            (define-key map (kbd "<f7>")
                        (lambda ()
                          (interactive)
                          (let ((enable-recursive-minibuffers t))
                            (push (read-string "Nested text: ") nested))))
            (define-key map (kbd "<f8>")
                        (lambda ()
                          (interactive)
                          (condition-case nil
                              (push (read-multiple-choice
                                     "Nested choice?" '((?y "yes") (?n "no"))
                                     "Inner explanation" "*Inner Question Help*")
                                    nested)
                            (quit (push 'cancelled nested)))))
            (cl-letf (((symbol-function 'tts-speak)
                       (lambda (text)
                         (push (list (substring-no-properties text)
                                     (minibuffer-depth)) speech)))
                      ((symbol-function 'tts-notify)
                       (lambda (text &rest _) (push text notifications)))
                      ((symbol-function 'ems--log-message)
                       (lambda (text)
                         (push text logged)
                         (funcall log-message text)))
                      ((symbol-function 'emacsvox-icon) #'ignore))
              (execute-kbd-macro (vconcat (kbd "<f5>") (kbd keys))))
            (should (eq (window-buffer (selected-window)) buffer))
            (should (equal (buffer-string) "Untouched source text"))
            (should-not emacsvox--choice-context)
            (should (zerop (minibuffer-depth)))
            (list :answer answer :failure failure :speech (nreverse speech)
                  :notifications notifications :review review :nested nested :logged logged))
        (use-global-map old-global-map)
        (kill-buffer buffer)))))

(ert-deftest emacsvox-choice-graphical-entry-and-repeat ()
  "Speak one full question when input is ready; repeat survives other messages."
  (skip-unless (display-graphic-p))
  (dolist (modal '(nil t))
    (let* ((read-char-choice-use-read-key modal)
           (result (emacsvox-test--choice-interaction "C-e s C-e a n"))
           (speech (plist-get result :speech)))
      (should-not (plist-get result :failure))
      (should (equal (plist-get result :answer) '(?n "no" "Leave it unchanged")))
      (should (= 2 (length speech)))
      (should (equal (car speech) (cadr speech)))
      (should (= (cadar speech)
                 (if (and (fboundp 'read-multiple-choice--from-minibuffer)
                          (not modal)) 1 0)))
      (should (string-match-p "The complete explanation" (caar speech)))
      (should (string-match-p "n: no. Leave it unchanged" (caar speech)))
      (should (equal (plist-get result :logged) (list (caar speech))))
      (should-not (plist-get result :notifications)))))

(ert-deftest emacsvox-choice-graphical-help-review-and-return ()
  "Review the named question with ordinary navigation, then answer it."
  (skip-unless (display-graphic-p))
  (dolist (modal '(nil t))
    (dolist (name '(nil "*Disabled Command*" "*Custom Question Help*"))
      (let* ((read-char-choice-use-read-key modal)
             (result (emacsvox-test--choice-interaction
                      "C-e h C-n C-e l <f6> q n" name))
             (review (plist-get result :review)))
        (should-not (plist-get result :failure))
        (should (eq (car (plist-get result :answer)) ?n))
        (should (equal (car review) (or name "*Multiple Choice Help*")))
        (should (> (cadr review) 1))
        (should (string-match-p "complete explanation" (nth 2 review)))
        (should (string-match-p "q returns to the question" (nth 2 review)))
        (when (get-buffer (car review))
          (with-current-buffer (car review)
            (should-not (eq (key-binding (kbd "q")) #'emacsvox--choice-return))))))))

(ert-deftest emacsvox-choice-graphical-cancel-from-question-and-help ()
  "C-g cancels both native reader variants, including while reviewing Help."
  (skip-unless (display-graphic-p))
  (dolist (modal '(nil t))
    (dolist (keys (append '("C-g" "C-e h C-g")
                         (when (or modal
                                   (not (fboundp 'read-multiple-choice--from-minibuffer)))
                           '("C-e C-g"))))
      (let* ((read-char-choice-use-read-key modal)
             (result (emacsvox-test--choice-interaction keys)))
        (should-not (plist-get result :answer))
        (should (memq 'quit (get (car (plist-get result :failure))
                                'error-conditions)))))))

(ert-deftest emacsvox-choice-graphical-long-answer ()
  "Long answers retain completion and accept the chosen name after review."
  (skip-unless (display-graphic-p))
  (let ((result (emacsvox-test--choice-interaction "C-e h q n o RET" nil t)))
    (should-not (plist-get result :failure))
    (should (eq (car (plist-get result :answer)) ?n))))

(ert-deftest emacsvox-choice-graphical-nested-prompts ()
  "Nested text and choice prompts restore the outer question on exit."
  (skip-unless (display-graphic-p))
  (dolist (modal '(nil t))
    (dolist (inner '("q n" "C-g"))
      (let* ((read-char-choice-use-read-key modal)
             (result (emacsvox-test--choice-interaction
                      (concat "C-e h <f7> d r a f t RET C-e h <f8> C-e h "
                              inner " C-e h C-e a q n")))
             (speech (mapcar #'car (plist-get result :speech))))
        (should-not (plist-get result :failure))
        (should (eq (car (plist-get result :answer)) ?n))
        (should (equal (plist-get result :nested)
                       (list (if (equal inner "C-g") 'cancelled '(?n "no")) "draft")))
        (should (cl-some (lambda (text) (string-prefix-p "Nested text:" text)) speech))
        (should (cl-some (lambda (text) (string-match-p "Inner explanation" text)) speech))
        (should (string-match-p "complete explanation"
                                (car (last speech (if modal 1 2)))))))))

(ert-deftest emacsvox-choice-repeat-copies-full-question ()
  "Repeat copies the current explanation even after unrelated messages."
  (let ((emacsvox--choice-context (list :depth 0 :text "Question\nFull explanation"))
        (emacsvox-last-message "Unrelated message")
        (kill-ring nil)
        spoken)
    (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text)))
              ((symbol-function 'called-interactively-p) (lambda (&rest _) t)))
      (call-interactively #'emacsvox-speak-message-again))
    (should (equal spoken "Question\nFull explanation"))
    (should (equal (car kill-ring) spoken))))

(ert-deftest emacsvox-choice-graphical-disabled-command ()
  "Review or cancel a real disabled command without enabling it."
  (skip-unless (display-graphic-p))
  (require 'diff-mode)
  (require 'novice)
  (require 'emacsvox-keymap)
  (dolist (modal '(nil t))
    (dolist (keys '("C-e a C-e h C-n C-e l q n" "C-e h C-g" "SPC"))
      (save-window-excursion
        (let ((buffer (generate-new-buffer " *disabled diff test*"))
              (disabled (get 'diff-restrict-view 'disabled))
              (read-char-choice-use-read-key modal)
              (use-dialog-box nil)
              (emacsvox-speak-messages nil)
              speech)
          (unwind-protect
              (progn
                (switch-to-buffer buffer)
                (diff-mode)
                (insert "--- a/test\n+++ b/test\n@@ -1 +1 @@\n-old\n+new\n")
                (goto-char (point-min))
                (search-forward "-old")
                (put 'diff-restrict-view 'disabled t)
                (cl-letf (((symbol-function 'tts-speak)
                           (lambda (text) (push text speech)))
                          ((symbol-function 'tts-notify) #'ignore)
                          ((symbol-function 'emacsvox-icon) #'ignore))
                  (condition-case nil
                      (execute-kbd-macro (vconcat (kbd "C-c C-n") (kbd keys)))
                    (quit nil)))
                (should (eq (get 'diff-restrict-view 'disabled) t))
                (should (eq (buffer-narrowed-p) (equal keys "SPC")))
                (should (zerop (minibuffer-depth)))
                (should-not emacsvox--choice-context)
                (should (cl-some (lambda (text)
                                   (string-match-p "Restrict the view to the current hunk" text))
                                 speech)))
            (put 'diff-restrict-view 'disabled disabled)
            (kill-buffer buffer)))))))

(ert-deftest emacsvox-read-key-advice-caches-and-speaks-prompt ()
  "Key-reader advice preserves prompt caches and spoken feedback."
  (let ((emacsvox-speak-messages t)
        (emacsvox-last-message nil)
        (emacsvox-read-char-prompt-cache nil)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (let ((unread-command-events (list ?y)))
        (should (eq (read-key "Continue?") ?y))))
    (should (equal emacsvox-last-message "Continue?"))
    (should (equal emacsvox-read-char-prompt-cache "Continue?"))
    (should
     (equal
      (nreverse events)
      '((icon char) (speak "Continue?"))))))

(ert-deftest emacsvox-read-key-advice-respects-silenced-messages ()
  "A caller can suppress key-reader speech without losing prompt state."
  (let ((emacsvox-speak-messages nil)
        (emacsvox-last-message nil)
        (emacsvox-read-char-prompt-cache nil)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (let ((unread-command-events (list ?n)))
        (should (eq (read-key "Continue?") ?n))))
    (should (equal emacsvox-last-message "Continue?"))
    (should (equal emacsvox-read-char-prompt-cache "Continue?"))
    (should-not events)))

(defun emacsvox-test--read-password (keys &optional confirm default setup)
  "Read a synthetic password using KEYS, CONFIRM and DEFAULT.
Run optional SETUP in the minibuffer.
Return the reader's result and the speech and stop events in order."
  (require 'auth-source)
  (let ((global-map (copy-keymap global-map))
        (read-passwd-map (copy-keymap read-passwd-map))
        (minibuffer-setup-hook (append (when setup (list setup))
                                       '(emacsvox-minibuffer-setup-hook)))
        (minibuffer-exit-hook nil)
        (pre-command-hook nil)
        (post-command-hook nil)
        (emacsvox-minibuffer-dictionary (make-hash-table :test #'equal))
        events result)
    ;; C-e is the Emacsvox prefix in the full test environment.
    (define-key read-passwd-map (kbd "C-a") #'move-beginning-of-line)
    (define-key read-passwd-map (kbd "C-e") #'move-end-of-line)
    (define-key read-passwd-map (kbd "C-d") #'delete-char)
    (define-key read-passwd-map [f6] #'emacsvox-speak-line)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'tts-stop)
               (lambda (&rest args) (push (cons 'stop args) events)))
              ((symbol-function 'tts-notify)
               (lambda (text &rest _) (push (list 'notify text) events)))
              ((symbol-function 'tts-letter)
               (lambda (text) (push (list 'letter text) events)))
              ((symbol-function 'tts-speak)
               (lambda (text)
                 (push (list 'speak (substring-no-properties text)) events)))
              ((symbol-function 'emacsvox-test--password-command)
               (lambda ()
                 (interactive)
                 (setq result
                       (read-passwd "Password for /sudo:root@localhost: "
                                    confirm default)))))
      (define-key global-map (kbd "C-c p")
                  #'emacsvox-test--password-command)
      (save-window-excursion
        (execute-kbd-macro (vconcat (kbd "C-c p") (kbd keys)))))
    (list result (nreverse events))))

(ert-deftest emacsvox-read-passwd-history-protects-default-on-recall ()
  "Recalling a default triggers the normal masked edit feedback only."
  (dolist (command '(next-history-element next-line-or-history-element))
    (pcase-let ((`(,result ,events)
                 (emacsvox-test--read-password
                  "<f7> RET" nil "MangoSample"
                  (lambda () (define-key read-passwd-map [f7] command)))))
      (should (equal result "MangoSample"))
      (should (member '(notify "dot") events))
      (should-not (string-match-p "MangoSample" (prin1-to-string events))))))

(ert-deftest emacsvox-read-passwd-completion-and-expansion-stay-masked ()
  "Completing or expanding hidden input must never echo the result."
  (require 'dabbrev)
  (require 'hippie-exp)
  (dolist (case '((expand-abbrev "MangoSample" "MangoSample")
                  (completion-at-point "Mango" "MangoSample")
                  (complete-symbol "Mango" "MangoSample")
                  (dabbrev-expand "MangoSample Mango" "MangoSample MangoSample")
                  (hippie-expand "MangoSample Mango" "MangoSample MangoSample")))
    (pcase-let* ((`(,command ,input ,expected) case)
                 (`(,result ,events)
                  (emacsvox-test--read-password
                   (concat (string-replace " " " SPC " input) " <f7> RET") nil nil
                   (lambda ()
                     (define-key read-passwd-map [f7] command)
                     (setq-local local-abbrev-table (make-abbrev-table)
                                 hippie-expand-try-functions-list '(try-expand-dabbrev)
                                 dabbrev-check-all-buffers nil
                                 completion-at-point-functions
                                 (list (lambda ()
                                         (list (minibuffer-prompt-end) (point)
                                               '("MangoSample")))))))))
      (should (equal result expected))
      (should-not (string-match-p "Mango" (prin1-to-string events))))))

(ert-deftest emacsvox-read-passwd-opening-and-navigation-preserve-prompt ()
  "An empty password prompt survives setup and navigation without dots."
  (pcase-let ((`(,result ,events)
               (emacsvox-test--read-password "C-a C-e RET")))
    (should (equal result ""))
    (should
     (equal (seq-take events 4)
            '((stop all) (icon open-object) (icon pwd)
              (speak "Password for /sudo:root@localhost: "))))
    ;; Ordinary navigation may read the prompt again, but masking must not
    ;; replace it with a dot or stop it after setup.
    (should
     (equal (seq-filter (lambda (event) (memq (car event) '(stop notify)))
                        events)
            '((stop all))))))

(ert-deftest emacsvox-read-passwd-edit-feedback-does-not-repeat-on-navigation ()
  "Only the password reader echoes masked edits in either direction."
  (dolist (keys '("x DEL RET" "x C-a C-e DEL RET" "x C-a C-d RET"))
    (pcase-let ((`(,result ,events) (emacsvox-test--read-password keys)))
      (should (equal result ""))
      (should-not (assq 'letter events))
      (should-not (member '(speak "*") events))
      (should-not (seq-some (lambda (event)
                              (and (eq (car event) 'speak)
                                   (string-search "x" (cadr event))))
                            events))
      (should
       (equal (seq-filter (lambda (event) (eq (car event) 'notify)) events)
              '((notify "dot") (notify "dot")))))))

(ert-deftest emacsvox-read-passwd-line-respects-visibility ()
  "Read the prompt every time and the value only while explicitly visible."
  (pcase-let ((`(,result ,events)
               (emacsvox-test--read-password
                "d e m o x <f6> TAB <f6> TAB <f6> RET")))
    (should (equal result "demox"))
    (let ((prompt "Password for /sudo:root@localhost: "))
      (should
       (equal (mapcar #'cadr (seq-filter (lambda (e) (eq (car e) 'speak)) events))
              (list prompt (concat prompt "hidden password")
                    (concat prompt "demox") (concat prompt "hidden password")))))))

(ert-deftest emacsvox-read-passwd-selection-and-search-feedback ()
  "Keep masked input out of spoken selections, search hits and messages."
  (with-temp-buffer
    (insert "demox")
    (set-mark (point-max))
    (goto-char (point-min))
    (setq-local read-passwd-mode t)
    (let ((read-passwd--password-hidden t)
          (read-passwd--hide-password t)
          (ems--interactive-fn-name 'mark-word)
          (isearch-success t)
          (isearch-forward nil)
          (isearch-string "d")
          (isearch-error nil)
          (isearch-other-end (1+ (point)))
          speech marked)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push (substring-no-properties text) speech)))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (setq marked (apply #'format fmt args))))
                ((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'sit-for) (lambda (&rest _) t)))
        (emacsvox-speak-rectangle (point) (mark))
        (should (length= speech 1))
        (should (string-search "*****" (car speech)))
        (emacsvox--advice-isearch-search-after)
        (should (length= speech 2))
        (should (equal (car speech) "hidden password"))
        (emacsvox--advice-mark-word-after))
      (should (equal marked "Word hidden password marked"))
      (should (equal (length speech) 2))
      (dolist (text speech)
        (should-not (string-search "demox" text))))))

(ert-deftest emacsvox-read-passwd-default-is-not-spoken ()
  "A default password is returned without being included in prompt speech."
  (pcase-let ((`(,result ,events)
               (emacsvox-test--read-password "RET" nil "synthetic-secret")))
    (should (equal result "synthetic-secret"))
    (should
     (equal (seq-filter (lambda (event) (memq (car event) '(speak notify)))
                        events)
            '((speak "Password for /sudo:root@localhost: "))))))

(ert-deftest emacsvox-read-passwd-confirmation-announces-each-prompt ()
  "Confirmation uses its own prompt and resets password edit tracking."
  (pcase-let ((`(,result ,events)
               (emacsvox-test--read-password "x RET x RET" t)))
    (should (equal result "x"))
    (should
     (equal (seq-filter (lambda (event) (memq (car event) '(speak notify))) events)
            '((speak "Password for /sudo:root@localhost: ")
              (notify "dot") (speak "Confirm password: ")
              (notify "dot"))))))

(ert-deftest emacsvox-read-passwd-character-feedback-respects-visibility ()
  "Password characters are masked in speech only while hidden."
  (with-temp-buffer
    (let ((last-input-event ?s)
          (this-command 'self-insert-command)
          events)
      (emacsvox--advice-read-passwd--hide-password-after)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'tts-notify)
                 (lambda (text) (push (list 'notify text) events))))
        (let ((read-passwd--password-hidden t))
          (insert "s")
          (emacsvox--advice-read-passwd--hide-password-after))
        (let ((read-passwd--password-hidden nil))
          (insert "s")
          (emacsvox--advice-read-passwd--hide-password-after)))
      (should
       (equal
        (nreverse events)
        '((notify "dot")
          (icon repeat-active)
          (notify "s")
          (icon repeat-active)))))))

(ert-deftest emacsvox-read-passwd-emacs30-visibility-and-unknown-state ()
  "Emacs 30's state keeps hidden characters masked; unknown state stays hidden."
  (cl-progv '(read-passwd--password-hidden) nil
    (makunbound 'read-passwd--password-hidden)
    (dolist (hidden '(t nil))
      (with-temp-buffer
        (let ((read-passwd--hide-password hidden)
              (this-command 'self-insert-command)
              (last-input-event ?x) spoken)
          (emacsvox--advice-read-passwd--hide-password-after)
          (cl-letf (((symbol-function 'tts-notify)
                     (lambda (text) (setq spoken text)))
                    ((symbol-function 'emacsvox-icon) #'ignore))
            (insert "x")
            (emacsvox--advice-read-passwd--hide-password-after))
          (should (equal spoken (if hidden "dot" "x"))))))
    (cl-progv '(read-passwd--hide-password) nil
      (makunbound 'read-passwd--hide-password)
      (should (emacsvox--password-hidden-p)))))

(ert-deftest emacsvox-read-passwd-toggle-announces-visibility ()
  "Interactive password visibility changes announce their resulting state."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (dolist (hidden '(t nil))
        (let ((ems--interactive-fn-name 'read-passwd-toggle-visibility)
              (read-passwd--password-hidden hidden))
          (emacsvox--advice-read-passwd-toggle-visibility-after))))
    (should (equal (nreverse events) '(off on)))))

(ert-deftest emacsvox-long-question-preserves-call-and-positive-result ()
  "A long question cues a positive answer around exactly one call."
  (let ((use-short-answers nil)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should
       (eq
        (emacsvox--advice-yes-or-no-p-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push (list 'original arguments) events)
           'accepted)
         "Continue?")
        'accepted)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((icon ask-question)
        (original ("Continue?"))
        (icon yes-answer))))))

(ert-deftest emacsvox-short-question-preserves-negative-result ()
  "A short question cues a negative answer around exactly one call."
  (let ((calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should-not
       (emacsvox--advice-y-or-n-p-around
        (lambda (&rest arguments)
          (cl-incf calls)
          (push (list 'original arguments) events)
          nil)
        "Continue?")))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((icon ask-short-question)
        (original ("Continue?"))
        (icon n-answer))))))

(ert-deftest emacsvox-input-graphical-confirmations-cue-one-question-and-answer ()
  "Play one pair of cues for the reader that actually takes the answer."
  (skip-unless (display-graphic-p))
  (let ((use-dialog-box nil) (last-nonmenu-event ?s)
        (emacsvox-use-icons nil) (emacsvox-speak-messages t))
    (dolist (reader '(yes-or-no-p y-or-n-p))
      (dolist (short '(t nil))
        (dolist (modal '(nil t))
          (dolist (yes '(t nil))
            (let* ((use-short-answers short)
                   (y-or-n-p-use-read-key modal)
                   (single (or short (eq reader 'y-or-n-p)))
                   (unread-command-events
                    (if single (list (if yes ?y ?n))
                      (append (kbd (if yes "y e s RET" "n o RET")) nil)))
                   (emacsvox-last-message nil) cues)
              (ert-info ((format "%s short %s modal %s yes %s" reader short modal yes))
                (cl-letf (((symbol-function 'emacsvox-icon)
                           (lambda (icon)
                             (when (memq icon '(ask-question ask-short-question
                                                yes-answer no-answer y-answer n-answer))
                               (push icon cues))))
                          ((symbol-function 'tts--speak) #'ignore))
                  (should (eq (funcall reader "Continue? ") yes)))
                (should (equal (nreverse cues)
                               (if single
                                   (list 'ask-short-question (if yes 'y-answer 'n-answer))
                                 (list 'ask-question (if yes 'yes-answer 'no-answer)))))))))))))

(ert-deftest emacsvox-lock-help-cue-remains-unconditional ()
  "Lock-conflict help always plays its help cue."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-ask-user-about-lock-help-after))
    (should (equal events '((icon help))))))

(ert-deftest emacsvox-read-passwd-masked-kills-remain-private-when-replayed ()
  "Preserve killed text while protecting review, paste and subsequent reading."
  (let ((kill-ring nil)
        (kill-ring-yank-pointer nil)
        (interprogram-paste-function nil)
        (interprogram-cut-function nil)
        (select-enable-clipboard nil)
        (select-enable-primary nil)
        (emacsvox-aural-presentation-history nil)
        (emacsvox-aural-presentation-history-limit 20)
        queued)
    (emacsvox-test--read-password "MangoSample M-DEL RET")
    (should (equal (car kill-ring) "MangoSample"))
    (with-temp-buffer
      (setq-local emacsvox-use-icons nil)
      (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-stop) #'ignore)
                ((symbol-function 'tts-speak)
                 (lambda (text)
                   (let ((prepared (if (emacsvox-aural-prepared-text-p text)
                                       text
                                     (emacsvox-aural-prepare-text text))))
                     (with-temp-buffer
                       (insert prepared)
                       (tts-audio-format (point-min) (point-max))))))
                ((symbol-function 'tts-voice-reset-code) (lambda () "RESET"))
                ((symbol-function 'tts--protocol-queue-code) #'ignore)
                ((symbol-function 'tts--protocol-silence) #'ignore)
                ((symbol-function 'tts--protocol-queue-text)
                 (lambda (text) (push text queued))))
        (call-interactively #'emacsvox-speak-current-kill)
        (should (string-match-p "hidden password" (apply #'concat (reverse queued))))
        (insert "Public ")
        (call-interactively #'yank)
        (should (equal (buffer-string) "Public MangoSample"))
        (goto-char (+ (point-min) 7))
        (call-interactively #'emacsvox-speak-char)
        (should (equal (car queued) "dot"))
        (call-interactively #'emacsvox-speak-line)
        (should (string-match-p "Public hidden password"
                                (apply #'concat (reverse queued))))))
    (should emacsvox-aural-presentation-history)
    (should-not (string-match-p
                 "MangoSample"
                 (prin1-to-string (list queued emacsvox-aural-presentation-history))))))

(ert-deftest emacsvox-read-passwd-failed-expansion-never-repeats-input ()
  "Emacs includes the typed text in failed expansion errors."
  (require 'dabbrev)
  (dolist (command '(dabbrev-expand dabbrev-completion))
    (let (reported cached)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest options)
                   (when (memq 'operation-failed
                               (plist-get (plist-get options :facts) :events))
                     (push text reported)))))
        (pcase-let
            ((`(,result ,events)
              (emacsvox-test--read-password
               "MangoSample <f7> RET" nil nil
               (lambda ()
                 (setq-local dabbrev-check-other-buffers nil
                             dabbrev-check-all-buffers nil)
                 (define-key read-passwd-map [f7]
                             (lambda ()
                               (interactive)
                               ;; Keyboard macros propagate errors instead of
                               ;; invoking the command loop's error handler.
                               (condition-case data
                                   (call-interactively command)
                                 (user-error
                                  (funcall command-error-function data nil command)
                                  (setq cached emacsvox-last-message)))))))))
          (should (equal result "MangoSample"))
          (should-not (string-search "Mango" (prin1-to-string events)))))
      (should (equal reported '("Command failed in hidden input")))
      (should (equal cached (car reported))))))

(ert-deftest emacsvox-input-character-echo-respects-the-inserted-character ()
  "Protect real insertions, including widget replacements and quoted input."
  (require 'wid-edit)
  (dolist (method '(self-insert-command quoted-insert insert-char))
    (dolist (kind '(secret hidden widget visible zero))
      (ert-info ((format "%s %s" method kind))
        (with-temp-buffer
          (if (eq kind 'widget)
              (progn
                (widget-create 'editable-field :secret ?* :value "Ax")
                (widget-setup))
            (insert "Ax")
            (pcase kind
              ('secret (overlay-put (make-overlay 1 3) 'secret ?*))
              ('hidden (overlay-put (make-overlay 1 3) 'invisible t))))
          (goto-char 2)
          (let ((emacsvox-character-echo t)
                (last-command-event ?z)
                (count (if (eq kind 'zero) 0 1))
                (post-self-insert-hook '(emacsvox-post-self-insert-hook))
                (emacsvox-speak-messages nil)
                speech)
            (cl-letf (((symbol-function 'tts-letter) (lambda (s) (push s speech)))
                      ((symbol-function 'tts-speak) (lambda (s) (push s speech)))
                      ((symbol-function 'tts-stop) #'ignore))
              (let ((noninteractive nil))
                (pcase method
                  ('self-insert-command (funcall-interactively method count))
                  ('quoted-insert
                   (let ((unread-command-events (list ?z)))
                     (funcall-interactively method count)))
                  ('insert-char (funcall-interactively method ?z count)))))
            (should (= (point) (+ 2 count)))
            (should (equal speech
                           (pcase kind
                             ('zero nil)
                             ('visible (if (eq method 'insert-char)
                                           '("latin small letter z") '("z")))
                             ('hidden '("Hidden text"))
                             (_ '("dot")))))))))))

(ert-deftest emacsvox-input-typing-echo-requires-a-new-character-or-word ()
  "Space must not reread an older word, the next word or a prompt."
  (dolist (case '(("blue" "" 32 nil "blue")
                  ("blue." "" 32 nil "blue")
                  ("blue" "" 32 3 "blue")
                  ("blue " "" 32 nil "space")
                  ("blue.  " "" 32 nil "space")
                  ("blue\n" "" 32 nil "space")
                  ("blue\n ." "" 32 nil "space")
                  ("" "next" 32 nil "space")
                  ("blue " "next" 32 nil "space")
                  ("zz" "" ?z 0 nil)
                  ("blue " "" 32 0 nil)
                  ("blue " "" 32 nil nil no-character)
                  ("blue" "" 32 nil "blue" no-character)
                  ("a" "" ?b nil nil display)))
    (pcase-let ((`(,left ,right ,key ,prefix ,expected . ,flags) case))
      (ert-info ((format "%S" case))
        (with-temp-buffer
          (insert left)
          (save-excursion (insert right))
          (when (memq 'display flags)
            (overlay-put (make-overlay 1 (point) nil nil t) 'display "displayed"))
          (let ((this-command 'self-insert-command) (last-command-event key)
                (current-prefix-arg prefix) (post-self-insert-hook '(emacsvox-post-self-insert-hook))
                (emacsvox-character-echo (not flags)) (emacsvox-word-echo (not (memq 'display flags)))
                output)
            (cl-letf (((symbol-function 'tts-stop) #'ignore)
                      ((symbol-function 'tts-letter) (lambda (text) (push text output)))
                      ((symbol-function 'tts-speak) (lambda (text) (push text output))))
              (let ((noninteractive nil)) (call-interactively this-command)))
            (should (= (point) (+ 1 (length left) (or prefix 1))))
            (should (equal output (and expected (list expected))))))))))

(ert-deftest emacsvox-input-graphical-typing-does-not-repeat-a-prompt ()
  "Check Space and a zero prefix through the minibuffer command loop."
  (skip-unless (display-graphic-p))
  (let ((emacsvox-use-icons nil) (emacsvox-speak-messages nil)
        (emacsvox-character-echo t) (emacsvox-word-echo t)
        (unread-command-events nil) heard)
    (cl-letf (((symbol-function 'tts-stop) #'ignore)
              ((symbol-function 'tts--speak) (lambda (text) (push text heard)))
              ((symbol-function 'tts-letter) (lambda (text) (push text heard))))
      (should (equal (minibuffer-with-setup-hook
                         (lambda () (setq unread-command-events
                                         (append (kbd "SPC C-u 0 SPC RET") nil)))
                       (read-from-minibuffer "Prompt: "))
                     " ")))
    (should (equal (nreverse heard) '("Prompt: " "space")))))

(ert-deftest emacsvox-input-secret-overlay-survives-copy-kill-and-paste ()
  "Copy in either direction and keep public text on both sides readable."
  (dolist (command '(kill-region kill-ring-save))
    (dolist (forward '(nil t))
      (let ((kill-ring nil) (kill-ring-yank-pointer nil)
            (last-command nil) (transient-mark-mode t) (select-active-regions nil)
            (interprogram-paste-function nil) (interprogram-cut-function nil)
            (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
            (emacsvox-aural-presentation-history nil) queued)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'tts--speak)
                   (lambda (text) (push (emacsvox-aural--feedback-copy text) queued))))
          (with-temp-buffer
            (insert "From SamplePhrase here")
            (overlay-put (make-overlay 6 18) 'secret t)
            (goto-char (if forward (point-max) (point-min)))
            (set-mark (if forward (point-min) (point-max)))
            (call-interactively command)
            (should (eq (zerop (buffer-size)) (eq command 'kill-region))))
          (should (equal (car kill-ring) "From SamplePhrase here"))
          (with-temp-buffer
            (call-interactively #'emacsvox-speak-current-kill)
            (call-interactively #'yank)
            (should (equal (buffer-string) "From SamplePhrase here"))
            (call-interactively #'emacsvox-speak-line)
            (should (member "From hidden password here" queued))
            (should-not (string-match-p "SamplePhrase" (format "%S" queued)))))))))

(ert-deftest emacsvox-input-secret-overlay-respects-the-kill-filter ()
  "Call a transforming filter once and avoid assuming unchanged offsets."
  (with-temp-buffer
    (insert "From SamplePhrase here")
    (overlay-put (make-overlay 6 18) 'secret t)
    (let* ((kill-ring nil) (kill-ring-yank-pointer nil)
           (last-command nil) (interprogram-cut-function nil) (calls 0)
           (filter-buffer-substring-function
            (lambda (beg end delete)
              (cl-incf calls)
              (should-not delete)
              (string-remove-prefix "From " (buffer-substring beg end)))))
      (copy-region-as-kill (point-min) (point-max))
      (should (= calls 1))
      (should (equal (car kill-ring) "SamplePhrase here"))
      (should (equal (emacsvox-aural--feedback-copy (car kill-ring)) "hidden password"))
      (should-not (get-text-property 6 'emacsvox-aural--password-source)))))

(ert-deftest emacsvox-input-graphical-older-kill-protects-recall-completion-and-paste ()
  "Exercise Meta-Y, direct paste and an edited copy from the kill ring."
  (skip-unless (display-graphic-p))
  (let* ((tts-speaker-process (make-pipe-process :name "paste-test" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (select-enable-clipboard nil) (select-active-regions nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages t)
         (completion-styles '(basic)) (completion-auto-select nil))
    (unwind-protect
        (save-window-excursion
          (dolist (spec '((yank-pop "M-p RET" secret)
                          (yank-pop "M-p RET" secret clean)
                          (yank-from-kill-ring "M-p RET" eww-form clean)
                          (yank-from-kill-ring "M-p RET" invisible)
                          (yank-from-kill-ring "S a m TAB RET" emacsvox-aural--password-source)
                          (yank-from-kill-ring "M-p M-f DEL RET" eww-form)
                          (yank-from-kill-ring "M-p RET" nil)))
            (pcase-let ((`(,cmd ,keys ,property . ,clean) spec))
              (ert-info ((format "%S" spec))
                (with-temp-buffer
                  (switch-to-buffer (current-buffer))
                  (when clean (clean-mode))
                  (let* ((item (propertize "SamplePhrase" 'face 'bold))
                         (kill-ring (list item "Another")) (kill-ring-yank-pointer kill-ring)
                         (unread-command-events nil) (this-command cmd) (last-command nil)
                         (emacsvox-aural-presentation-history nil)
                         (emacsvox-aural-presentation-history-limit 50)
                         (emacsvox-last-message nil) packets)
                    (when property
                      (put-text-property 0 (length item) property
                                         (if (eq property 'eww-form) '(:type "password") t) item))
                    (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                              ((symbol-function 'process-send-string)
                               (lambda (_process packet) (push packet packets))))
                      (minibuffer-with-setup-hook
                          (lambda () (setq unread-command-events (append (kbd keys) nil)))
                        (call-interactively cmd))
                      (should (equal (buffer-string)
                                     (if (string-match-p "DEL" keys) "SamplePhras" "SamplePhrase")))
                      (should-not (get-text-property 1 'face))
                      (should-not (get-text-property 1 'eww-form))
                      (call-interactively #'emacsvox-speak-line)
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                    (should emacsvox-aural-presentation-history)
                    (if property
                        (progn
                          (should (string-match-p "hidden" (apply #'concat packets)))
                          (should-not (string-match-p
                                       "plePhras"
                                       (format "%S" (list packets emacsvox-aural-presentation-history)))))
                      (should (string-match-p "SamplePhrase" (apply #'concat packets))))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-input-yank-retains-protection-after-removing-properties ()
  "A plain-text paste still protects passwords in speech and later review."
  (let* ((tts-speaker-process (make-pipe-process :name "clean-paste" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (select-active-regions nil) (select-enable-clipboard nil) (select-enable-primary nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
         (emacsvox-aural-presentation-history-limit 30))
    (unwind-protect
        (dolist (case '((secret) (eww-form) (emacsvox-aural--password-source)
                        (secret transform) (secret rotate) (secret redo) (nil)))
          (with-temp-buffer
            (clean-mode)
            (insert "begin ")
            (buffer-enable-undo)
            (let* ((kind (car case)) (action (cadr case))
                   (source "before samplephrase after")
                   (item (propertize source 'face 'bold))
                   (kill-ring (if (eq action 'rotate) (list "older" item) (list item "other")))
                   (kill-ring-yank-pointer kill-ring) (last-command nil)
                   (this-command 'yank) (current-prefix-arg nil)
                   (emacsvox-aural-presentation-history nil)
                   (emacsvox-aural-diagnostic-log-file (make-temp-file "clean-paste"))
                   packets diagnostics)
              (when kind
                (put-text-property 7 19 kind (if (eq kind 'eww-form) '(:type "password") t) item))
              (when (eq action 'transform)
                (setq-local yank-transform-functions
                            (list (lambda (text) (concat "prefix " (substring-no-properties text))))))
              (unwind-protect
                  (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                            ((symbol-function 'tts--protocol-queue-text)
                             (lambda (text &rest _) (push text packets))))
                    (ert-info ((format "%S" case))
                      (call-interactively #'yank)
                      (when (eq action 'rotate)
                        (setq last-command 'yank this-command 'yank-pop)
                        (call-interactively #'yank-pop))
                      (should (equal (buffer-string)
                                     (concat "begin " (when (eq action 'transform) "prefix ") source)))
                      (when (eq action 'redo)
                        (undo-boundary)
                        (call-interactively #'undo-only)
                        (should (equal (buffer-string) "begin "))
                        (call-interactively #'undo-redo)
                        (should (equal (buffer-string) (concat "begin " source))))
                      (dolist (property '(secret face eww-form))
                        (should-not (text-property-not-all (point-min) (point-max) property nil)))
                      (should (equal item source))
                      (insert " tail")
                      (goto-char 1)
                      (call-interactively #'emacsvox-speak-line)
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                      (setq diagnostics (with-temp-buffer
                                          (insert-file-contents emacsvox-aural-diagnostic-log-file)
                                          (buffer-string)))
                      (should (string-search "tail" (apply #'concat packets)))
                      (unless (eq action 'transform)
                        (should (string-search "before" (apply #'concat packets)))
                        (should (string-search "after" (apply #'concat packets))))
                      (should (string-search "submission" diagnostics))
                      (should emacsvox-aural-presentation-history)
                      (dolist (data (list packets diagnostics emacsvox-aural-presentation-history))
                        (let ((found (string-search "samplephrase" (format "%S" data))))
                          (if kind (should-not found) (should found))))))
                (delete-file emacsvox-aural-diagnostic-log-file)))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-input-copy-filters-preserve-protected-spans ()
  "A filter stripping formatting must not expose password or private fields."
  (dolist (command '(kill-ring-save kill-region))
    (dolist (property '(eww-form emacsvox-aural--password-source ordinary))
      (let ((kill-ring nil) (kill-ring-yank-pointer nil) (last-command nil)
            (global-mark-ring nil) (transient-mark-mode t) (select-active-regions nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
            (emacsvox-aural-presentation-history nil) (calls 0) queued)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'tts--speak)
                   (lambda (text) (push (emacsvox-aural--feedback-copy text) queued))))
          (with-temp-buffer
            (insert "From SamplePhrase here")
            (put-text-property 6 18 property
                               (if (eq property 'eww-form) '(:type "password") 'hidden))
            (setq-local filter-buffer-substring-function
                        (lambda (start end delete)
                          (cl-incf calls)
                          (prog1 (buffer-substring-no-properties start end)
                            (when delete (delete-region start end)))))
            (set-mark (point-max))
            (goto-char 1)
            (call-interactively command)
            (should (= calls 1))
            (should (eq (zerop (buffer-size)) (eq command 'kill-region))))
          (should (equal (car kill-ring) "From SamplePhrase here"))
          (should-not (get-text-property 6 'eww-form (car kill-ring)))
          (with-temp-buffer
            (call-interactively #'emacsvox-speak-current-kill)
            (call-interactively #'yank)
            (should (equal (buffer-string) (car kill-ring)))
            (call-interactively #'emacsvox-speak-line))
          (let ((expected (pcase property
                            ('eww-form "From hidden password here")
                            ('ordinary "From SamplePhrase here")
                            (_ "From hidden text here"))))
            (should (member (concat "kill 1 " expected) queued))
            (should (member expected queued))
            (unless (eq property 'ordinary)
              (should-not (string-search "SamplePhrase"
                                         (format "%S" (list queued emacsvox-aural-presentation-history)))))))))))

(ert-deftest emacsvox-input-kill-review-uses-visibility-from-the-source ()
  "Review a copied or killed fold after leaving its buffer and visibility settings."
  (require 'org)
  (let* ((tts-speaker-process (make-pipe-process :name "folded-kill" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (select-active-regions nil) (select-enable-clipboard nil) (select-enable-primary nil)
         (emacsvox-aural-presentation-history-limit 20))
    (unwind-protect
        (dolist (how '(org overlay property visible transformed))
          (dolist (command '(kill-ring-save kill-region))
            (let ((kill-ring nil) (kill-ring-yank-pointer nil) (last-command nil)
                  (global-mark-ring nil) (transient-mark-mode t)
                  (source "* Visible\nSamplePhrase\n* Next\n")
                  (emacsvox-aural-presentation-history nil)
                  (emacsvox-aural-diagnostic-log-file (make-temp-file "folded-copy"))
                  packets diagnostics)
              (unwind-protect
                  (ert-info ((format "%s %s" command how))
                    (with-temp-buffer
                      (when (eq how 'org) (let ((org-mode-hook nil)) (org-mode)))
                      (insert source)
                      (goto-char 1)
                      (if (eq how 'org) (org-fold-hide-subtree)
                        (setq-local buffer-invisibility-spec '(fold))
                        (if (eq how 'overlay)
                            (overlay-put (make-overlay 11 23) 'invisible 'fold)
                          (put-text-property 11 23 'invisible (if (eq how 'visible) 'other 'fold))))
                      (when (eq how 'transformed)
                        (setq-local filter-buffer-substring-function
                                    (lambda (beg end delete)
                                      (prog1 (concat "copied " (buffer-substring-no-properties beg end))
                                        (when delete (delete-region beg end))))))
                      (should (eq (not (invisible-p 11)) (eq how 'visible)))
                      (set-mark (point-max))
                      (when (eq command 'kill-region) (exchange-point-and-mark))
                      (cl-letf (((symbol-function 'tts--speak) #'ignore))
                        (call-interactively command))
                      (should (equal (buffer-string) (if (eq command 'kill-region) "" source))))
                    (should (equal (car kill-ring)
                                   (concat (when (eq how 'transformed) "copied ") source)))
                    (with-temp-buffer
                      (setq-local buffer-invisibility-spec (and (eq how 'visible) t))
                      (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                                ((symbol-function 'tts--protocol-queue-text)
                                 (lambda (text &rest _) (push text packets))))
                        (call-interactively #'emacsvox-speak-current-kill)
                        (emacsvox-aural-flush-pending-deliveries tts-speaker-process)))
                    (setq diagnostics (with-temp-buffer
                                        (insert-file-contents emacsvox-aural-diagnostic-log-file)
                                        (buffer-string)))
                    (unless (eq how 'visible)
                      (should (string-search "hidden text" (apply #'concat packets))))
                    (should (string-search "kill 1" (apply #'concat packets)))
                    (unless (eq how 'transformed)
                      (should (string-search "Visible" (apply #'concat packets)))
                      (should (string-search "Next" (apply #'concat packets))))
                    (should emacsvox-aural-presentation-history)
                    (dolist (output (list packets diagnostics emacsvox-aural-presentation-history))
                      (let ((found (string-search "SamplePhrase" (format "%S" output))))
                        (if (eq how 'visible) (should found) (should-not found)))))
                (delete-file emacsvox-aural-diagnostic-log-file)))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-input-graphical-folded-kill-chooser-protects-review ()
  "Keep the source fold private when recalling or completing an earlier kill."
  (skip-unless (display-graphic-p))
  (require 'org)
  (let* ((tts-speaker-process (make-pipe-process :name "private-kill" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages t)
         (completion-styles '(basic)) (completion-auto-select nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (select-active-regions nil) (select-enable-clipboard nil) (select-enable-primary nil)
         (emacsvox-aural-presentation-history-limit 40))
    (unwind-protect
        (save-window-excursion
          (dolist (keys '("M-p RET" "V i s TAB RET"))
            (let ((kill-ring nil) (kill-ring-yank-pointer nil) (last-command nil)
                  (unread-command-events nil)
                  (source "Visible SamplePhrase end")
                  (emacsvox-aural-presentation-history nil)
                  (emacsvox-aural-diagnostic-log-file (make-temp-file "fold-choice"))
                  packets diagnostics)
              (unwind-protect
                  (ert-info (keys)
                    (with-temp-buffer
                      (let ((org-mode-hook nil)) (org-mode))
                      (insert source)
                      (setq-local buffer-invisibility-spec '(fold))
                      (overlay-put (make-overlay 9 21) 'invisible 'fold)
                      (copy-region-as-kill 1 (point-max)))
                    (with-temp-buffer
                      (switch-to-buffer (current-buffer))
                      (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                                ((symbol-function 'tts--protocol-queue-text)
                                 (lambda (text &rest _) (push text packets))))
                        (minibuffer-with-setup-hook
                            (lambda () (setq unread-command-events (append (kbd keys) nil)))
                          (should (equal (read-from-kill-ring "Choose: ") source)))
                        (emacsvox-aural-flush-pending-deliveries tts-speaker-process)))
                    (setq diagnostics (with-temp-buffer
                                        (insert-file-contents emacsvox-aural-diagnostic-log-file)
                                        (buffer-string)))
                    (should (string-search "ible" (apply #'concat packets)))
                    (should (string-search "end" (apply #'concat packets)))
                    (should emacsvox-aural-presentation-history)
                    (dolist (output (list packets diagnostics emacsvox-aural-presentation-history))
                      (should-not (string-search "SamplePhrase" (format "%S" output)))))
                (delete-file emacsvox-aural-diagnostic-log-file)))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-input-graphical-paste-reports-folds-before-destination-review ()
  "Omit folded text on automatic paste and respect the destination on later reading."
  (skip-unless (display-graphic-p))
  (require 'org)
  (let* ((tts-speaker-process (make-pipe-process :name "fold-paste" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (select-active-regions nil) (select-enable-clipboard nil) (select-enable-primary nil)
         (emacsvox-aural-presentation-history-limit 40))
    (unwind-protect
        (save-window-excursion
          (dolist (case '((yank) (yank (4)) (yank nil clean)
                          (yank nil transform) (yank-pop) (yank-from-kill-ring)
                          (yank-from-kill-ring (4) clean) (yank-in-context)))
            (pcase-let ((`(,this-command ,current-prefix-arg ,kind) case)
                        (last-command nil) (kill-ring nil) (kill-ring-yank-pointer nil)
                        (unread-command-events nil) (global-mark-ring nil)
                        (emacsvox-aural-presentation-history nil)
                        (source "* Visible\nSamplePhrase\n* Next")
                        (packets nil))
              (ert-info ((format "%S" case))
                (with-temp-buffer
                  (let ((org-mode-hook nil)) (org-mode))
                  (insert source)
                  (goto-char 1)
                  (org-fold-hide-subtree)
                  (copy-region-as-kill 1 (point-max)))
                (with-temp-buffer
                  (switch-to-buffer (current-buffer))
                  (when (eq kind 'clean) (clean-mode))
                  (when (eq kind 'transform)
                    (setq-local yank-transform-functions
                                (list (lambda (text) (concat "new " text)))))
                  (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                            ((symbol-function 'tts--protocol-queue-text)
                             (lambda (text &rest _) (push text packets))))
                    (if (memq this-command '(yank-from-kill-ring yank-pop))
                        (minibuffer-with-setup-hook
                            (lambda () (setq unread-command-events (append (kbd "M-p RET") nil)))
                          (call-interactively this-command))
                      (call-interactively this-command))
                    (should (equal (buffer-string) (concat (when (eq kind 'transform) "new ") source)))
                    (should (= (point) (if current-prefix-arg 1 (point-max))))
                    (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                    (should (string-search "hidden" (apply #'concat packets)))
                    (unless (eq kind 'transform)
                      (should (string-search "Visible" (apply #'concat packets)))
                      (should (string-search "Next" (apply #'concat packets))))
                    (should-not (string-search "SamplePhrase"
                                               (format "%S" (list packets emacsvox-aural-presentation-history))))
                    (setq packets nil)
                    (goto-char 1)
                    (forward-line 1)
                    (call-interactively #'emacsvox-speak-line)
                    (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                    (should (string-search "SamplePhrase" (apply #'concat packets)))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-read-passwd-folded-paste-keeps-single-prompt-echo ()
  "The password reader owns the whole paste even with a folded prefix."
  (let* ((item (copy-sequence "Folded NextValue"))
         (interprogram-paste-function nil) (interprogram-cut-function nil)
         (kill-ring (list item)) (kill-ring-yank-pointer kill-ring))
    (put-text-property 0 6 emacsvox-aural-source-invisible-property t item)
    (pcase-let ((`(,result ,events)
                 (emacsvox-test--read-password
                  "<f7> RET" nil nil
                  (lambda () (local-set-key [f7] #'yank)))))
      (should (equal result item))
      (should-not (string-match-p "Folded\\|NextValue\\|hidden text" (prin1-to-string events)))
      (should (= (cl-count '(notify "dot") events :test #'equal) 1)))))

(ert-deftest emacsvox-input-key-prompt-replay-keeps-source-visibility ()
  "A key prompt replayed elsewhere must respect its original folds and masks."
  (let* ((tts-speaker-process (make-pipe-process :name "key-repeat" :noquery t))
         (tts-notify-process tts-speaker-process) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-aural-presentation-history-limit 25)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (select-active-regions nil) (select-enable-primary nil) (select-enable-clipboard nil))
    (unwind-protect
        (dolist (reader '(read-key read-key-sequence read-key-sequence-vector
                          read-char read-char-exclusive))
          (dolist (hidden '(t nil))
            (let ((prompt (concat "Start " (propertize "Optional" 'invisible 'fold)
                                  " and " (propertize "PrivateValue" 'secret t) " end"))
                  (unread-command-events (list ?x))
                  (emacsvox-last-message nil) (emacsvox-read-char-prompt-cache nil)
                  (emacsvox-aural-presentation-history nil)
                  (kill-ring nil) (kill-ring-yank-pointer nil) (current-prefix-arg '(4))
                  packets)
              (ert-info ((format "%s hidden %s" reader hidden))
                (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text &rest _) (push text packets))))
                  (with-temp-buffer
                    (setq-local buffer-invisibility-spec (and hidden '(fold)))
                    (let ((emacsvox-speak-messages nil)) (funcall reader prompt)))
                  (with-temp-buffer
                    (setq-local buffer-invisibility-spec (unless hidden t))
                    (call-interactively #'emacsvox-speak-message-again)
                    (emacsvox-aural-flush-pending-deliveries tts-speaker-process)))
                (should (equal prompt "Start Optional and PrivateValue end"))
                (should (eq (get-text-property 6 'invisible prompt) 'fold))
                (should packets)
                (should emacsvox-aural-presentation-history)
                ;; Interactive replay also copies the text in a graphical session.
                (when (display-graphic-p)
                  (should (equal (car kill-ring) emacsvox-read-char-prompt-cache)))
                (dolist (data (list packets emacsvox-aural-presentation-history
                                    emacsvox-read-char-prompt-cache emacsvox-last-message))
                  (let ((printed (format "%S" data)))
                    (should (string-search "Start" printed))
                    (should (string-search "hidden password" printed))
                    (should-not (string-search "PrivateValue" printed))
                    (should (eq hidden (not (string-search "Optional" printed))))))))))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-input-graphical-answer-does-not-repeat-the-prompt ()
  "Repeat a real question.  Keep the full echo for replay."
  (skip-unless (display-graphic-p))
  (let* ((tts-speaker-process (make-pipe-process :name "ask-main" :noquery t))
         (tts-notify-process (make-pipe-process :name "ask-answer" :noquery t))
         (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages t)
         (emacsvox-last-message nil) (emacsvox-read-char-prompt-cache nil)
         (use-dialog-box nil) (last-nonmenu-event ?s)
         (prompt (concat "Continue " (propertize "PrivateValue" 'secret t) " now?")))
    (unwind-protect
        (dolist (modal '(nil t))
          (dolist (answer '(?y ?n ?n))
            (let ((y-or-n-p-use-read-key modal)
                  (unread-command-events (list answer))
                  (emacsvox-aural-presentation-history nil)
                  (emacsvox-aural-presentation-history-limit 15)
                  main notify)
              (ert-info ((format "Modal %s, answer %c" modal answer))
                (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text)
                             (if (eq tts-speaker-process tts-notify-process)
                                 (push text notify) (push text main)))))
                  (should (eq (y-or-n-p prompt) (= answer ?y)))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                  (emacsvox-aural-flush-pending-deliveries tts-notify-process))
                (should (string-match-p "Continue" (apply #'concat (reverse main))))
                (should (equal notify (list (char-to-string answer))))
                (should (string-match-p "Continue" emacsvox-last-message))
                (should (string-suffix-p (char-to-string answer) emacsvox-last-message))
                (should-not (string-match-p
                             "PrivateValue"
                             (format "%S" (list main notify emacsvox-last-message
                                                emacsvox-aural-presentation-history))))))))
      (delete-process tts-notify-process)
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-input-graphical-question-passes-through-other-messages ()
  "Only own the native answer echo.  Leave other presenters in place."
  (skip-unless (display-graphic-p))
  (let* ((y-or-n-p-use-read-key nil) (last-nonmenu-event ?s)
         (use-dialog-box nil) (unread-command-events (list ?n))
         (emacsvox-use-icons nil) (emacsvox-speak-messages t)
         (emacsvox-last-message nil) other answers
         (emacsvox--message-presenter
          (lambda (_args result)
            (push result other)
            (equal result "Unrelated y"))))
    (cl-letf (((symbol-function 'tts--speak) #'ignore)
              ((symbol-function 'emacsvox--announce-message)
               (lambda (text &rest _)
                 (setq emacsvox-last-message text)
                 (push text answers))))
      (minibuffer-with-setup-hook (lambda () (message "%s%c" "Background " ?n))
        (should-not (y-or-n-p "Continue? ")))
      (message "%s%c" "Unrelated " ?y))
    (should (member "Background n" other))
    (should (member "Unrelated y" other))
    (should (equal answers '("n" "Background n")))))

(provide 'emacsvox-input-tests)
;;; emacsvox-input-tests.el ends here
