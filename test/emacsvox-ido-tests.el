;;; emacsvox-ido-tests.el --- IDO advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated IDO advice.

;;; Code:

(require 'cl-lib)
(require 'ert)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-ido.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--ido-after-targets
  '(ido-exhibit ido-exit-minibuffer
    ido-mode
    ido-everywhere
    ido-toggle-case
    ido-toggle-regexp
    ido-toggle-prefix
    ido-complete)
  "IDO commands using direct native after advice.")

(defconst emacsvox-test--ido-before-targets
  '(ido-fallback-command)
  "IDO commands using direct native before advice.")

(ert-deftest emacsvox-ido-advice-is-directly-registered ()
  "Migrated IDO advice uses native advice directly."
  (should (advice-member-p #'emacsvox-ido--visit-buffer 'ido-visit-buffer))
  (should (advice-member-p #'emacsvox-ido--kill-at-head 'ido-kill-buffer-at-head))
  (should (advice-member-p #'emacsvox-ido--kill-buffer 'ido-kill-buffer))
  (should (advice-member-p #'emacsvox-ido--bury-at-head 'ido-bury-buffer-at-head))
  (should (advice-member-p #'emacsvox-ido--visit-file 'ido-file-internal))
  (dolist (target emacsvox-test--ido-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--ido-before-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-before" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ido-feedback-is-target-aware ()
  "An unrelated interactive command must not claim an internal buffer visit."
  (let ((ems--interactive-fn-name 'find-file-other-window)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak--destination)
               (lambda (&rest arguments) (push arguments events))))
      (save-window-excursion
        (ido-visit-buffer (window-buffer) 'selected-window)
        (should-not events)
        (setq ems--interactive-fn-name 'ido-find-file-other-window)
        (ido-visit-buffer (window-buffer) 'selected-window))
      (should (equal events '((open-object all)))))))

(ert-deftest emacsvox-ido-exhibit-reports-current-choices ()
  "Routine Ido refreshes give choices without repeating the directory."
  (let ((ido-matches '("one" "two" "three"))
        (ido-max-prospects 2)
        (ido-current-directory "/tmp/work/")
        (emacsvox-ido-cache "/tmp/old/")
        events)
    (cl-letf (((symbol-function 'emacsvox-aural-source-substring)
               (lambda (&rest _) "tw"))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-aural-submit-notification)
               (lambda (text &rest _) (push (list 'notify text) events))))
      (emacsvox--advice-ido-exhibit-after))
    (should
     (equal
      (nreverse events)
      '((icon ellipses)
        (notify "tw 3 choices"))))))

(ert-deftest emacsvox-ido-toggle-feedback-is-target-aware ()
  "Only the matching IDO toggle produces feedback."
  (let ((ems--interactive-fn-name 'ido-toggle-regexp)
        (ido-enable-prefix nil)
        (ido-enable-regexp t)
        events)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (text &rest args)
                 (push (list text (plist-get (plist-get args :facts) :field-kind)) events))))
      (emacsvox--advice-ido-toggle-prefix-after)
      (emacsvox--advice-ido-toggle-regexp-after))
    (should (equal events '(("Regexp on" regexp))))))

(ert-deftest emacsvox-ido-fallback-feedback-is-target-aware ()
  "An interactive IDO fallback produces close and open cues in order."
  (let ((ems--interactive-fn-name 'ido-fallback-command)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-ido-fallback-command-before))
    (should (equal (nreverse events) '(close-object open-object)))))

(ert-deftest emacsvox-ido-graphical-buffer-privacy ()
  "Keep title masks on prospects, shared substrings, input and history."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (require 'emacsvox-keymap)
  (let* ((origin (generate-new-buffer "Ido source"))
         (first (generate-new-buffer "ZebraPrivate: Reader"))
         (second (generate-new-buffer "ZebraPrivate: Writer"))
         (single (generate-new-buffer "YarrowSecret: Draft"))
         (tts-speaker-process (make-pipe-process :name "ido-test" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-speak-messages t) (emacsvox-use-icons nil)
         (emacsvox-aural-presentation-history-limit 80)
         (queue (symbol-function 'tts--protocol-queue-text))
         (emacsvox-notifications-buffer (generate-new-buffer " *Ido notices*"))
         (ido-mode 'buffer) (ido-use-virtual-buffers nil)
         (minibuffer-setup-hook (cons #'ido-minibuffer-setup minibuffer-setup-hook))
         (ido-enable-flex-matching nil)
         ;; An unrelated match can turn shared insertion into a Help display.
         (ido-ignore-buffers
          (list (lambda (name)
                  (not (memq (get-buffer name) (list first second single origin))))))
         (ido-max-prospects 4)
         (ido-confirm-unique-completion t)
         (ido-buffer-history nil))
    (unwind-protect
        (save-window-excursion
          (dolist (buffer (list first second single))
            (with-current-buffer buffer
              (setq-local header-line-format
                          (list (list :propertize (car (split-string (buffer-name) ":"))
                                      'secret t)))))
          (dolist (keys '("RET" "Z C-s RET" "Z TAB C-e l C-g" "b r a TAB C-e l C-g"
                          "M-p C-e l RET" "Y TAB C-e l RET" "C-g" "Z TAB C-g"))
            (ert-info (keys)
              (when (equal keys "Z TAB C-g")
                ;; The only visible match is public.  The shared insertion
                ;; still includes protected text from the next match.
                (setq ido-max-prospects 1)
                (with-current-buffer second
                  (rename-buffer "ZebraPrivate: Public" t)
                  (setq-local header-line-format nil)))
              (dolist (buffer (list first second single origin))
                (switch-to-buffer buffer))
              (let ((emacsvox-aural-presentation-history nil)
                    (unread-command-events (append (kbd keys) '(7)))
                    (ido-buffer-history (list (buffer-name first)))
                    packets exit)
                (with-current-buffer emacsvox-notifications-buffer
                  (let ((inhibit-read-only t)) (erase-buffer)))
                (cl-letf (((symbol-function 'process-send-string) #'ignore)
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text) (push text packets) (funcall queue text))))
                  (condition-case nil
                      (minibuffer-with-setup-hook
                          (lambda ()
                            (add-hook 'minibuffer-exit-hook
                                      (lambda ()
                                        (setq exit (emacsvox-aural--feedback-copy
                                                    (emacsvox-aural-source-substring
                                                     (point-min) (point-max)))))
                                      nil t))
                        (call-interactively #'ido-switch-buffer))
                    (quit (should (string-suffix-p "C-g" keys))))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (should (eq (current-buffer)
                            (cond ((string-suffix-p "C-g" keys) origin)
                                  ((member keys '("M-p C-e l RET" "Z C-s RET")) first)
                                  (t single))))
                (let ((spoken (apply #'concat (nreverse packets))))
                  (should (string-search "Draft" spoken))
                  (if (equal keys "Z TAB C-g")
                      (progn
                        (should (string-search "ZebraPrivate: Public" spoken))
                        (should (string-search "hidden password" exit))
                        (should-not (string-search "ZebraPrivate" exit)))
                    (should (string-search "Reader" spoken))
                    (should (string-search "Writer" spoken))
                    (should (string-search "ZebraPrivate" spoken))
                    (dolist (trace (list exit
                                         (prin1-to-string emacsvox-aural-presentation-history)
                                         (with-current-buffer emacsvox-notifications-buffer
                                           (buffer-string))))
                      (should-not (string-match-p "raPrivate\\|arrowSecret" trace)))))))))
      (delete-process tts-speaker-process)
      (mapc #'kill-buffer (list origin first second single emacsvox-notifications-buffer)))))

(defvar emacsvox-ido-test--send #'ignore
  "Receive the actual process writes made by the test speaker.")

(defun emacsvox-ido-test--choose (keys &optional limit confirm reader)
  "Read a choice with KEYS, returning the result, packets, plans and cues.
Use LIMIT for the number of visible matches.  CONFIRM keeps a unique match open.
Call READER to use a custom prompt instead of the three sample choices."
  (unless (display-graphic-p) (ert-skip "Ido needs a graphical minibuffer"))
  (require 'emacsvox-advice)
  (require 'emacsvox-keymap)
  (let* ((tts-speaker-process (make-pipe-process :name "ido-choices" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-speak-messages t) (emacsvox-use-icons t)
         (ido-enable-flex-matching nil) (ido-use-faces t)
         (ido-max-prospects (or limit 4)) (ido-confirm-unique-completion confirm)
         (minibuffer-setup-hook minibuffer-setup-hook)
         (choose-completion-string-functions choose-completion-string-functions)
         (minibuffer-history nil)
         (unread-command-events (append (kbd keys) '(7 7)))
         (queue (symbol-function 'tts--protocol-queue-text))
         (finish (symbol-function 'emacsvox-aural--finish-concrete-plan))
         result packets plans cues)
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string) emacsvox-ido-test--send)
                  ((symbol-function 'emacsvox-icon)
                   (lambda (icon &rest _) (push icon cues)))
                  ((symbol-function 'tts--protocol-queue-text)
                   (lambda (text)
                     (push (cons this-command (substring-no-properties text)) packets)
                     (funcall queue text)))
                  ((symbol-function 'emacsvox-aural--finish-concrete-plan)
                   (lambda (plan text &rest args)
                     (push (list this-command (and text (substring-no-properties text))
                                 (emacsvox-aural-concrete-plan-context plan)
                                 (emacsvox-aural-concrete-plan-facts plan)
                                 (emacsvox-aural-concrete-plan-object-id plan))
                           plans)
                     (apply finish plan text args))))
          (setq result
                (condition-case nil
                    (with-timeout (5 (ert-fail (format "Ido did not return after %s" keys)))
                      (if reader (funcall reader)
                        (ido-completing-read "Pick: " '("alpha" "alpine" "beta"))))
                  (quit 'cancelled)))
          (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
          (list result (nreverse packets) (nreverse plans) (nreverse cues)))
      (delete-process tts-speaker-process))))

(defun emacsvox-ido-test--files (keys &optional width)
  "Run KEYS in a real file prompt limited to WIDTH and collect server writes."
  (unless (display-graphic-p) (ert-skip "Ido needs a graphical minibuffer"))
  (let* ((base (make-temp-file "ido-test-" t))
         (default-directory (expand-file-name "Readable/Work/" base))
         (ido-mode 'both) (ido-use-virtual-buffers nil)
         (ido-use-filename-at-point nil) (ido-use-url-at-point nil)
         (ido-file-history nil) (file-name-history nil) (ido-work-file-list nil)
         (ido-work-directory-list nil) (ido-enable-last-directory-history nil)
         (ido-max-file-prompt-width width) (ido-ignore-files '("Zinc"))
         (ido-auto-merge-work-directories-length -1) (ido-case-fold t)
         (ido-enable-regexp nil) (ido-enable-prefix nil)
         (use-file-dialog nil) (use-dialog-box nil)
         (minibuffer-setup-hook (cons #'ido-minibuffer-setup minibuffer-setup-hook))
         (this-command 'ido-find-file)
         sent
         (emacsvox-ido-test--send
          (lambda (_ packet) (push (cons this-command packet) sent))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "Folder") t)
          (dolist (name '("Zebra.txt" "Zinc.txt" "Folder/Inside.txt"))
            (with-temp-file (expand-file-name name) (insert "Sample")))
          (append (emacsvox-ido-test--choose
                   keys 8 nil (lambda () (call-interactively 'ido-find-file)))
                  (list (nreverse sent))))
      (delete-directory base t))))

(ert-deftest emacsvox-ido-graphical-directory-feedback ()
  "Read the path at entry, on change and on review, even in a short prompt."
  (dolist (width '(nil 9))
    (ert-info ((format "width %s" width))
      (pcase-let* ((`(,result ,packets ,plans ,_ ,sent)
                    (emacsvox-ido-test--files "f o RET i n C-e l C-g" width))
                   (all (mapconcat #'cdr packets ""))
                   (path "Readable/Work/")
                   (review (mapconcat #'cdr
                                      (seq-filter (lambda (p) (eq (car p) 'emacsvox-speak-line))
                                                  packets) "")))
        (should (eq result 'cancelled))
        (should (= 3 (1- (length (split-string all path)))))
        (should (string-search "Readable/Work/Folder/in" review))
        (should-not (string-match-p "choices?: In" all))
        (should (seq-some (lambda (plan)
                            (and (eq (plist-get (nth 2 plan) :module) 'ido)
                                 (eq (plist-get (nth 3 plan) :field-kind) 'directory)
                                 (string-search path (or (nth 1 plan) ""))))
                          plans))
        (dolist (cmd '(ido-find-file ido-exit-minibuffer))
          (let* ((writes (seq-filter (lambda (p) (eq (car p) cmd)) sent))
                 (after (seq-drop-while (lambda (p) (not (string-search path (cdr p)))) writes)))
            (should after)
            (should-not (rassoc "s\n" after))
            (when (eq cmd 'ido-exit-minibuffer)
              (should (string-search "item.ogg" (cdar after))))))))))

(ert-deftest emacsvox-ido-graphical-shortened-directory-protection ()
  "Expanding the prompt must respect protected and folded ellipses."
  (dolist (kind '(secret invisible personality))
    (ert-info ((symbol-name kind))
      (let* ((ido-minibuffer-setup-hook
              (cons (lambda ()
                      (when-let* ((at (string-search "..." (minibuffer-prompt))))
                        (let ((inhibit-read-only t))
                          (put-text-property (1+ at) (+ 4 at) kind
                                             (if (eq kind 'personality) 'inaudible t)))))
                    ido-minibuffer-setup-hook))
             (emacsvox-aural-presentation-history nil)
             (out (emacsvox-ido-test--files "z C-e l C-g" 9))
             (speech (mapconcat #'cdr (nth 1 out) "")))
        (should (eq (car out) 'cancelled))
        (should (string-search "/Work/z" speech))
        (should-not (string-search "Readable" speech))
        (unless (eq kind 'personality)
          (should-not (string-search "Readable"
                                     (prin1-to-string emacsvox-aural-presentation-history))))))))

(ert-deftest emacsvox-ido-graphical-setting-before-results ()
  "Each sound belongs to its setting and survives the refreshed choices."
  (pcase-dolist (`(,keys ,label ,command ,next)
                 '(("z C-c C-c C-g" "Case sensitive" ido-toggle-case "No match")
                   ("z M-l M-l C-g" "Literal" ido-toggle-literal "Zebra.txt")
                   ("b C-p C-p C-g" "Prefix" ido-toggle-prefix "No match")
                   ("z . C-t C-t C-g" "Regexp" ido-toggle-regexp "Zebra.txt")
                   (". i C-t C-t C-g" "Regexp" ido-toggle-regexp "Zinc.txt")))
    (ert-info (keys)
      (pcase-let* ((`(,result ,_ ,plans ,_ ,sent) (emacsvox-ido-test--files keys))
                   (writes (mapcar #'cdr (seq-filter (lambda (p) (eq (car p) command)) sent)))
                   (spoken (mapconcat #'identity writes ""))
                   (on (concat label " on"))
                   (off (concat label " off"))
                   (first (string-search on spoken))
                   (choices (string-search next spoken)))
        (should (eq result 'cancelled))
        (should first)
        (should choices)
        (should (string-search off spoken))
        (should (< first choices (string-search off spoken)))
        (should-not (string-search "s\n" (substring spoken first choices)))
        (dolist (state '("on" "off"))
          (let* ((word (concat label " " state))
                 (matches (seq-filter (lambda (p) (string-search word p)) writes))
                 (plan (seq-find (lambda (p) (equal word (cadr p))) plans)))
            (should (= 1 (length matches)))
            (should (string-search (concat "/" state ".ogg") (car matches)))
            (should (eq (plist-get (nth 2 plan) :module) 'ido))
            (should (eq (plist-get (nth 2 plan) :occasion) 'state-change))
            (should (memq 'state-changed (plist-get (nth 3 plan) :events)))))))))

(ert-deftest emacsvox-ido-graphical-setting-refresh-keeps-the-prompt ()
  "Keep prompt sounds for real entry, directory changes and cancellation."
  (pcase-dolist (`(,keys ,count ,confirmation)
                 '(("z M-l M-l C-g" 1 "Literal off")
                   ("C-a C-a C-g" 1 "File filter on")
                   (". i C-t C-t C-g" 1 "Regexp off")
                   ("C-a f o RET C-a C-g" 2 "File filter on")))
    (ert-info (keys)
      (pcase-let ((`(,result ,packets ,_ ,cues ,_) (emacsvox-ido-test--files keys)))
        (should (eq result 'cancelled))
        (should (rassoc confirmation packets))
        (should (= count (cl-count 'open-object cues)))
        (should (= count (cl-count 'close-object cues)))))))

(ert-deftest emacsvox-ido-graphical-no-match ()
  "Announce a newly empty list and each explicit retry exactly once."
  ;; Directory readers turn off the no-match message.
  (let ((ido-report-no-match nil))
    (should-not (rassoc "No match" (nth 1 (emacsvox-ido-test--choose "z TAB SPC C-g")))))
  (pcase-dolist
      (`(,keys ,answer ,count)
       '(("z z z C-g" cancelled 1)
         ("z DEL z C-g" cancelled 2)
         ("z z TAB TAB C-g" cancelled 3)
         ("z z SPC SPC C-g" cancelled 3)
         ("z DEL b RET" "beta" 1)))
    (ert-info (keys)
      (pcase-let ((`(,actual ,packets ,plans ,_) (emacsvox-ido-test--choose keys)))
        (should (equal actual answer))
        (should (= count (cl-count "No match" packets :key #'cdr :test #'equal)))
        (let ((matches (seq-filter (lambda (plan) (equal (nth 1 plan) "No match")) plans)))
          (should (= count (length matches)))
          (pcase-dolist (`(,_ ,_ ,context ,facts ,_) matches)
            (should (eq (plist-get context :module) 'ido))
            (should (eq (plist-get context :occasion) 'state-change))
            (should (eq (plist-get facts :role) 'candidate))
            (should (memq 'operation-failed (plist-get facts :events)))
            (should (= -1 (plist-get facts :completion-index)))
            (should-not (memq 'selected (plist-get facts :states)))))))))

(ert-deftest emacsvox-ido-graphical-tab-input ()
  "Announce what Tab or Space completed once, without accepting a candidate."
  (pcase-dolist (`(,keys ,confirm ,answer ,feedback)
                 '(("a l TAB RET" nil "alpha" "alp, 2 choices")
                   ("a l SPC RET" nil "alpha" "alp, 2 choices")
                   ("l TAB C-s RET" nil "alpine" "lp, 2 choices")
                   ("b SPC RET" t "beta" "beta, 1 choice")
                   ("b TAB RET" t "beta" "beta, 1 choice")))
    (ert-info (keys)
      (pcase-let* ((`(,actual ,packets ,plans ,_)
                    (emacsvox-ido-test--choose keys nil confirm))
                   (command (if (string-search "SPC" keys) 'ido-complete-space 'ido-complete)))
        (should (equal actual answer))
        (should (equal (mapconcat #'cdr
                                  (seq-filter (lambda (e) (eq (car e) command))
                                              packets))
                       feedback))
        (let ((changes (seq-filter (lambda (p) (eq (car p) command)) plans)))
          (should changes)
          (pcase-dolist (`(,_ ,_ ,context ,facts ,_) changes)
            (should (eq (plist-get context :module) 'ido))
            (should (eq (plist-get context :occasion) 'state-change))
            (should (eq (plist-get facts :role) 'candidate))
            (should (equal (plist-get facts :events) '(completion-input-updated)))
            (should (= (plist-get facts :completion-index) -1))
            (should-not (memq 'selected (plist-get facts :states)))))))))

(ert-deftest emacsvox-ido-graphical-literal-space ()
  "When Ido inserts a literal space, keep its ordinary list of choices."
  (pcase-let* ((`(,answer ,packets ,plans ,_)
                (emacsvox-ido-test--choose
                 "r e d SPC b RET" nil nil
                 (lambda () (ido-completing-read "Pick: " '("red apple" "red berry")))))
               (feedback (mapconcat #'cdr
                                    (seq-filter (lambda (e) (eq (car e) 'ido-complete-space))
                                                packets))))
    (should (equal answer "red berry"))
    (should (string-search "red apple" feedback))
    (should (string-search "red berry" feedback))
    (dolist (plan plans)
      (when (eq (car plan) 'ido-complete-space)
        (should-not (memq 'completion-input-updated (plist-get (nth 3 plan) :events)))))))

(ert-deftest emacsvox-ido-graphical-private-field ()
  "Protect Ido matches, completed input, review and the secondary list."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (pcase-dolist
      (`(,kind ,keys ,expected)
       '((secret "C-s RET" "StartSampleFrost")
         (property "TAB C-e l RET" "StartSampleField")
         (property "SPC C-e l RET" "StartSampleField")
         (invisible "TAB C-e b RET" "StartSampleField")
         (invisible "SPC C-e b RET" "StartSampleField")
         (covered "TAB C-e l RET" "StartSampleField")
         (suffix "C-a C-s RET" "StartSampleFrost")
         (secret "? RET" "StartSampleField")
         (suffix "<home> ? RET" "StartSampleField")
         (plain "TAB C-e b RET" "StartSampleField")))
    (ert-info ((format "%s %s" kind keys))
      (let ((emacsvox-aural-presentation-history nil)
            (emacsvox-aural-presentation-history-limit 40)
            (emacsvox-notifications-buffer (generate-new-buffer " *Ido notifications*"))
            (case-fold-search nil)
            reviewed help)
        (unwind-protect
            (let* ((read
                    (lambda ()
                      (minibuffer-with-setup-hook
                          (lambda ()
                            (let ((start (minibuffer-prompt-end)))
                              (pcase kind
                                ('secret (overlay-put (make-overlay start (point-max)) 'secret t))
                                ('suffix (overlay-put (make-overlay (+ start 5) (point-max)) 'secret t))
                                ('invisible (put-text-property start (point-max) 'invisible t))
                                ('covered (overlay-put (make-overlay start (point-max) nil nil t)
                                                       'invisible t))
                                ('property (put-text-property start (point-max)
                                                              'emacsvox-aural--password-source t))))
                            (add-hook 'minibuffer-exit-hook
                                      (lambda ()
                                        (setq reviewed (emacsvox-aural--feedback-copy
                                                        (emacsvox-aural-source-substring
                                                         (point-min) (point-max))))
                                        (when-let* ((buffer (get-buffer ido-completion-buffer)))
                                          (with-current-buffer buffer
                                            (setq help (emacsvox-aural--replay-copy
                                                        (emacsvox-aural-source-substring
                                                         (point-min) (point-max)))))))
                                      nil t))
                        (ido-completing-read "Pick: " '("StartSampleField" "StartSampleFrost")
                                             nil nil "StartSample"))))
                   (out (emacsvox-ido-test--choose keys nil t read))
                   (trace (format "%S" (list reviewed help
                                             emacsvox-aural-presentation-history
                                             (with-current-buffer emacsvox-notifications-buffer
                                               (buffer-string))))))
              (should (equal (car out) expected))
              (should reviewed)
              (when (string-search "?" keys)
                (should (string-search "Field" help))
                (should (string-search "Frost" help))
                (should-not (string-search "Sample" (prin1-to-string help))))
              (unless (eq kind 'covered)
                (should (string-match-p "Sample\\|Field\\|Frost" (mapconcat #'cdr (cadr out) ""))))
              (if (memq kind '(plain invisible))
                  (let ((spoken (mapconcat #'cdr (cadr out) "")))
                    (should (string-search "StartSampleFrost" spoken))
                    (should (string-search "StartSampleF" reviewed))
                    (should-not (string-search "hidden" spoken)))
                (should-not (string-match-p "Sample" trace))))
          (kill-buffer emacsvox-notifications-buffer))))))

(ert-deftest emacsvox-ido-graphical-return-feedback ()
  "Distinguish a request for confirmation from a rejected or accepted answer."
  (pcase-dolist
      (`(,require-match ,keys ,answer ,confirm ,reject)
       '((confirm "z RET RET" "z" 1 0)
         (confirm-after-completion "z RET RET" "z" 1 0)
         (confirm "z RET z RET RET" "zz" 2 0)
         (confirm "z RET DEL b RET" "beta" 1 0)
         (t "z RET RET C-g" cancelled 0 2)
         (t "z RET DEL b RET" "beta" 0 1)
         (confirm "b RET" "beta" 0 0)
         (nil "z RET" "z" 0 0)))
    (ert-info ((format "%s %s" require-match keys))
      (pcase-let ((`(,actual ,packets ,plans ,_)
                   (emacsvox-ido-test--choose
                    keys nil nil
                    (lambda ()
                      (ido-completing-read "Pick: " '("alpha" "beta") nil require-match)))))
        (should (equal actual answer))
        (pcase-dolist (`(,label ,count ,role ,occasion)
                       `(("Press Return again to confirm" ,confirm confirmation-request notification)
                         ("Match required" ,reject candidate state-change)))
          (should (= count (cl-count label packets :key #'cdr :test #'equal)))
          (let ((matches (seq-filter (lambda (p) (equal label (nth 1 p))) plans)))
            (should (= count (length matches)))
            (pcase-dolist (`(,command ,_ ,context ,facts ,_) matches)
              (should (eq command 'ido-exit-minibuffer))
              (should (eq (plist-get context :module) 'ido))
              (should (eq (plist-get context :occasion) occasion))
              (should (eq (plist-get facts :role) role))
              (should-not (memq 'accepted (plist-get facts :events)))
              (when (eq role 'candidate)
                (should (memq 'operation-failed (plist-get facts :events)))
                (should (= (plist-get facts :completion-index) -1))))))))))

(ert-deftest emacsvox-ido-graphical-shared-choice ()
  "Protect shared input and keep the public alternative readable."
  (skip-unless (display-graphic-p))
  (dolist (order '(public-first private-first))
    (pcase-dolist
        (`(,keys ,field ,expected)
         '(("P TAB C-e l RET" "Private" nil)
           ("v TAB C-e l RET" "vate" nil)
           ("P TAB C-a C-e l RET" "Private" nil)
           ("M-p C-a C-e l RET" "PrivateText" "PrivateText")
           ("P TAB L TAB C-e l RET" "PrivateLink" "PrivateLink")
           ("P TAB T TAB C-e l RET" "PrivateText" "PrivateText")
           ("P TAB <home> C-k A n TAB C-e l RET" "Another" "Another")
           ("P TAB T TAB <home> C-k A n TAB C-e l RET" "Another" "Another")
           ("M-p <home> C-k A n TAB C-e l RET" "Another" "Another")))
      (ert-info ((format "%s %s" order keys))
        (let* ((emacsvox-aural-presentation-history nil)
               (private (propertize "PrivateText" 'secret t))
               (names (if (eq order 'private-first)
                          (list private "PrivateLink" "Another")
                        (list "PrivateLink" private "Another")))
               (result (emacsvox-ido-test--choose
                        keys 1 t
                        (lambda ()
                          (let ((minibuffer-history (list "PrivateText")))
                            (ido-completing-read "Pick: " names nil nil nil
                                                 'minibuffer-history)))))
               (packets (nth 1 result))
               (review (mapconcat #'cdr (seq-filter
                                          (lambda (entry)
                                            (eq (car entry) 'emacsvox-speak-line))
                                          packets))))
          (should (equal (car result) (or expected (car names))))
          (should (string-prefix-p (concat "Pick: " field) review))
          (should-not (string-search "PrivateText" (prin1-to-string emacsvox-aural-presentation-history)))
          (unless expected
            (let ((tab (mapconcat #'cdr (seq-filter
                                         (lambda (entry) (eq (car entry) 'ido-complete))
                                         packets))))
              (should (equal (concat field ", 2 choices") tab))))))))
  ;; Tab completes a full public name which also begins a private default.
  (let* ((emacsvox-aural-presentation-history nil)
         (private (propertize "PrivateText" 'secret t))
         (out (emacsvox-ido-test--choose
               "P TAB C-e l RET" 1 t
               (lambda ()
                 (ido-completing-read "Pick: " '("Private" "PrivateText")
                                      nil nil nil nil private))))
         (packets (nth 1 out)))
    (should (equal (car out) "Private"))
    (should-not (string-search "PrivateText" (prin1-to-string emacsvox-aural-presentation-history)))
    (should (string-search "Pick: Private" (mapconcat #'cdr packets)))))

(ert-deftest emacsvox-ido-graphical-incomplete-regexp ()
  "Read Ido's regexp error without presenting it as a choice."
  (let ((ido-enable-regexp nil))
    (pcase-let* ((`(,answer ,packets ,plans ,_)
                  (emacsvox-ido-test--choose "C-t [ TAB RET a ] C-s RET"))
                 (spoken (mapconcat #'cdr packets))
                 (errors (seq-filter (lambda (plan)
                                       (memq 'operation-failed (plist-get (nth 3 plan) :events)))
                                     plans)))
      (should (equal answer "alpine"))
      (should (string-search "Unmatched" spoken))
      (should-not (string-search "1 choice" spoken))
      (should (string-search "3 choices" spoken))
      (dolist (command '(ido-complete ido-exit-minibuffer))
        (should (assq command errors)))
      (pcase-dolist (`(,_ ,_ ,context ,facts ,_) errors)
        (should (eq (plist-get context :module) 'ido))
        (should (eq (plist-get context :occasion) 'state-change))
        (should (= (plist-get facts :completion-index) -1))
        (should-not (memq 'selected (plist-get facts :states)))))))

(ert-deftest emacsvox-ido-graphical-prospect-limit ()
  "Only cue a shortened list, including after rotating the first choice."
  (pcase-dolist (`(,limit ,expected) '((0 0) (2 2) (3 0)))
    (ert-info ((format "Limit %d" limit))
      (pcase-let ((`(,answer ,packets ,_ ,cues)
                   (emacsvox-ido-test--choose "C-s RET" limit)))
        (should (equal answer "alpine"))
        (should (string-search "beta" (mapconcat #'cdr packets)))
        (should (= expected (cl-count 'ellipses cues)))))))

(ert-deftest emacsvox-ido-graphical-candidate-focus ()
  "Keep each displayed position distinct and select only Ido's first match."
  (dolist (faces '(t nil))
    (ert-info ((format "Faces %s" faces))
      (let* ((names (list "alpha" "alpine" "beta"))
             (out (emacsvox-ido-test--choose
                   "C-s RET" 0 nil
                   (lambda ()
                     (let ((ido-use-faces faces))
                       (ido-completing-read "Pick: " names)))))
             (plans (seq-filter (lambda (p) (eq (car p) 'ido-next-match)) (nth 2 out)))
             (choices (seq-filter (lambda (p) (eq (plist-get (nth 3 p) :role) 'candidate))
                                  plans)))
        (should (equal (car out) "alpine"))
        (should (equal (mapcar #'cadr choices) '("alpine" "beta" "alpha")))
        (should (= 3 (length (delete-dups (mapcar (lambda (p) (nth 4 p)) choices)))))
        (cl-loop for (_ _ context facts _) in choices for index from 0 do
                 (should (eq (plist-get context :module) 'ido))
                 (should (eq (plist-get context :occasion) 'navigation))
                 (should (= index (plist-get facts :completion-index)))
                 (should (eq (zerop index) (and (memq 'selected (plist-get facts :states)) t)))
                 (should (eq (zerop index)
                             (and (memq 'focus-entered (plist-get facts :events)) t))))
        (should (string-search "3 choices" (mapconcat #'cadr plans)))
        (dolist (name names)
          (should-not (text-properties-at 0 name)))))
    ;; An exact match can be the input itself, with no separate preview.
    (let* ((out (emacsvox-ido-test--choose
                 "b e t a C-s RET" nil nil
                 (lambda ()
                   (let ((ido-use-faces faces))
                     (ido-completing-read "Pick: " '("alpha" "beta"))))))
           (choice (seq-find (lambda (p) (and (eq (car p) 'ido-next-match)
                                              (equal (cadr p) "beta")))
                             (nth 2 out))))
      (should (equal (car out) "beta"))
      (should (memq 'selected (plist-get (nth 3 choice) :states)))
      (should (= (plist-get (nth 3 choice) :completion-index) 0)))))

(ert-deftest emacsvox-ido-graphical-input-review ()
  "Do not replay the list over line or column feedback."
  (pcase-dolist
      (`(,keys ,review ,expected)
       '(("a C-e l RET" "Pick: a" "alpha")
         ("a l TAB C-e l RET" "Pick: alp" "alpha")
         ("z DEL a l C-e l RET" "Pick: al" "alpha")
         ("a <end> RET" nil "alpha")))
    (ert-info (keys)
      (pcase-let* ((`(,answer ,packets ,plans ,cues) (emacsvox-ido-test--choose keys 1))
                   (command (if review 'emacsvox-speak-line 'move-end-of-line))
                   (spoken (mapconcat #'cdr (seq-filter
                                             (lambda (p) (eq (car p) command)) packets))))
        (should (equal answer expected))
        (should (string-search (or review "Column") spoken))
        (should-not (seq-some (lambda (p) (and (eq (car p) command)
                                              (eq (plist-get (nth 2 p) :module) 'ido)))
                              plans))
        (should-not (string-search "choices" spoken))
        (when (equal keys "a C-e l RET")
          (should (= 2 (cl-count 'ellipses cues)))))))
  (pcase-let ((`(,answer ,packets ,_ ,_) (emacsvox-ido-test--choose "b C-s C-r RET")))
    (should (equal answer "beta"))
    (dolist (command '(ido-next-match ido-prev-match))
      (let ((spoken (mapconcat #'cdr (seq-filter (lambda (p) (eq (car p) command)) packets))))
        (should (string-search "beta" spoken))
        (should (string-search "1 choice" spoken))))))

(ert-deftest emacsvox-ido-graphical-display-result ()
  "Announce the displayed window once and respect a suppressed display."
  (skip-unless (display-graphic-p))
  (let ((origin (generate-new-buffer "Display origin"))
        (target (generate-new-buffer "Zvq Private Note"))
        (ido-mode 'buffer) (ido-use-virtual-buffers nil)
        (ido-buffer-history nil) (buffer-name-history nil)
        (minibuffer-setup-hook (cons #'ido-minibuffer-setup minibuffer-setup-hook)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer origin)
          (with-current-buffer target
            (setq-local header-line-format (propertize "Zvq Private" 'secret t)
                        buffer-read-only t))
          (dolist (action '(show prefix frame blocked fallback))
            (ert-info ((symbol-name action))
              (delete-other-windows)
              (let* ((emacsvox-aural-presentation-history nil)
                     (display-buffer-alist
                      (list (cons (regexp-quote (buffer-name target))
                                  (if (eq action 'blocked)
                                      '((display-buffer-no-window) (allow-no-window . t))
                                    '(display-buffer-pop-up-window)))))
                     (out (emacsvox-ido-test--choose
                           (if (eq action 'fallback) "C-x C-b Z v q TAB RET" "z v q RET")
                           nil nil
                           (lambda ()
                             (let ((current-prefix-arg (when (eq action 'prefix) '(4))))
                               (call-interactively
                                (if (eq action 'frame)
                                    #'ido-display-buffer-other-frame
                                  #'ido-display-buffer))))))
                     (window (car out))
                     (spoken (mapconcat #'cdr (nth 1 out)))
                     (plan (car (last (nth 2 out))))
                     (context (nth 2 plan)) (facts (nth 3 plan)))
                (should (eq (current-buffer) origin))
                (should (eq (plist-get context :module) (if (eq action 'fallback) 'core 'ido)))
                (should (eq (plist-get context :occasion) 'state-change))
                (should-not (string-search "Display origin top" spoken))
                (should-not (string-search "Zvq Private" (prin1-to-string emacsvox-aural-presentation-history)))
                (if (eq action 'blocked)
                    (progn
                      (should-not window)
                      (should-not (get-buffer-window target))
                      (should (string-search "No window opened" spoken))
                      (should (equal (plist-get facts :events) '(operation-failed))))
                  (should (eq (window-buffer window) target))
                  (should (string-match "Displayed Zvq Private Note" spoken))
                  (should-not (string-search "Displayed" spoken (match-end 0)))
                  (should (eq (plist-get facts :role) 'buffer-entry))
                  (should (memq 'read-only (plist-get facts :states)))
                  (should (equal (plist-get facts :events) '(operation-completed))))))))
      (kill-buffer origin)
      (kill-buffer target))))

(defun emacsvox-ido-test--buffer-command (target keys &optional command)
  "Run COMMAND with KEYS in an Ido prompt offering TARGET."
  (let ((origin (generate-new-buffer "Ido origin"))
        (ido-mode 'buffer) (ido-use-virtual-buffers nil)
        (ido-create-new-buffer 'never)
        (ido-buffer-history nil) (buffer-name-history nil)
        (confirm-nonexistent-file-or-buffer nil)
        (minibuffer-setup-hook (cons #'ido-minibuffer-setup minibuffer-setup-hook)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer target)
          (switch-to-buffer origin)
          (emacsvox-ido-test--choose
           keys nil t (lambda () (call-interactively (or command #'ido-switch-buffer)))))
      (when (buffer-live-p origin) (kill-buffer origin)))))

(ert-deftest emacsvox-ido-graphical-ignore-filter ()
  "Control a only announces a filter when it changes the next list."
  (skip-unless (display-graphic-p))
  (dolist (kind '(file buffer))
    (let* ((target (generate-new-buffer "Zinc buffer"))
           (ido-ignore-buffers '("Zinc" "\\` " "\\`\\*"))
           (reader (if (eq kind 'file) #'emacsvox-ido-test--files
                     (apply-partially #'emacsvox-ido-test--buffer-command target)))
           (label (if (eq kind 'file) "File filter" "Buffer filter")))
      (unwind-protect
          (progn
            (let ((motion (funcall reader "z e C-b C-a C-g")))
              (should (eq (car motion) 'cancelled))
              (should-not (string-match-p "filter\\|ignoring"
                                          (mapconcat #'cdr (nth 1 motion) ""))))
            (pcase-let* ((`(,result ,packets ,plans . ,_) (funcall reader "C-a C-a C-g"))
                         (speech (mapconcat #'cdr packets ""))
                         (off (string-search (concat label " off") speech))
                         (on (string-search (concat label " on") speech))
                         (changes (seq-filter
                                   (lambda (plan)
                                     (and (eq (plist-get (nth 2 plan) :module) 'ido)
                                          (memq 'state-changed (plist-get (nth 3 plan) :events))))
                                   plans)))
              (should (eq result 'cancelled))
              (should off)
              (should on)
              (let* ((updates (seq-filter (lambda (p) (eq (car p) 'ido-toggle-ignore))
                                          packets))
                     (text (mapconcat #'cdr updates "")))
                (should (string-prefix-p (concat label " off") text)))
              (should (< off (string-search "Zinc" speech) on))
              (should-not (string-search "Zinc" speech on))
              (should (equal (mapcar #'cadr changes)
                             (list (concat label " off") (concat label " on"))))))
        (kill-buffer target))))
  ;; The second toggle briefly empties the list.  Ido rebuilds it with
  ;; the ignored file as the only match before returning control.
  (let* ((out (emacsvox-ido-test--files "C-a z i C-a C-g"))
         (speech (mapconcat #'cdr (nth 1 out) ""))
         (enabled (string-search "File filter on" speech)))
    (should enabled)
    (should (string-search "Zinc.txt" speech enabled))
    (should-not (string-search "File filter on" speech (1+ enabled))))
  ;; Ido can use the same key to show a large directory without toggling.
  (let* ((ido-big-directories '("Readable/Work/"))
         (out (emacsvox-ido-test--files "C-a C-g"))
         (speech (mapconcat #'cdr (nth 1 out) "")))
    (should (string-search "Zebra.txt" speech))
    (should-not (string-search "filter" speech))
    (should-not (seq-some (lambda (p)
                            (and (eq (car p) 'ido-find-file)
                                 (string-search "Zebra.txt" (cdr p))))
                          (nth 1 out)))))

(ert-deftest emacsvox-ido-graphical-kill-at-head ()
  "Control k can edit the input, fail twice or really kill the first choice."
  (skip-unless (display-graphic-p))
  (let ((target (generate-new-buffer "Zvq Sample"))
        (kill-ring '("Unchanged")))
    (unwind-protect
        (progn
          (let* ((sent "")
                 (emacsvox-ido-test--send
                  (lambda (_process data)
                    (when (eq this-command 'ido-kill-buffer-at-head)
                      (setq sent (concat sent data)))))
                 (out (emacsvox-ido-test--buffer-command target "z v q C-b C-b C-k C-g"))
                 (plan (assq 'ido-kill-buffer-at-head (nth 2 out))))
            (should (eq (car out) 'cancelled))
            (should (buffer-live-p target))
            (should (equal kill-ring '("Unchanged")))
            (should (member '(ido-kill-buffer-at-head . "vq") (nth 1 out)))
            ;; A refreshed list must not cancel the pending deletion.
            (should (string-match "q {vq *}" sent))
            (let ((tail (substring sent (match-end 0))))
              (should-not (string-search "\ns\n" tail))
              (should (string-search "Zvq Sample" tail)))
            (should (eq (plist-get (nth 2 plan) :module) 'ido))
            (should (eq (plist-get (nth 2 plan) :occasion) 'edit))
            (should (eq (plist-get (nth 3 plan) :edit-operation) 'deletion))
            ;; Only cancelling the prompt closes anything.
            (should (= 1 (cl-count 'close-object (nth 3 out)))))
          (with-current-buffer target
            (setq-local header-line-format (propertize "Zvq" 'secret t)
                        kill-buffer-query-functions (list #'ignore)))
          (let* ((emacsvox-aural-presentation-history nil)
                 (out (emacsvox-ido-test--buffer-command target "z v TAB <home> C-k C-g")))
            (should (buffer-live-p target))
            (should (string-search "Zvq" (mapconcat #'cdr (nth 1 out))))
            (should-not (string-search "Zvq" (prin1-to-string emacsvox-aural-presentation-history)))
            (should (equal (cdr (assq 'ido-kill-buffer-at-head (nth 1 out))) "Zvq Sample")))
          (let* ((out (emacsvox-ido-test--buffer-command target "z v C-k C-k C-g"))
                 (plan (assq 'ido-kill-buffer-at-head (nth 2 out))))
            (should (buffer-live-p target))
            (should (= 1 (cl-count 'close-object (nth 3 out))))
            (should (= 2 (cl-count '(ido-kill-buffer-at-head . "Buffer still open")
                                   (nth 1 out) :test #'equal)))
            (should (eq (plist-get (nth 2 plan) :module) 'ido))
            (should (equal (plist-get (nth 3 plan) :events) '(operation-failed))))
          (with-current-buffer target (setq-local kill-buffer-query-functions nil))
          (let ((out (emacsvox-ido-test--buffer-command target "z v C-k C-g")))
            (should-not (buffer-live-p target))
            (should-not (rassoc "Buffer still open" (nth 1 out)))
            (should (eq (car out) 'cancelled))))
      (when (buffer-live-p target)
        (with-current-buffer target (setq-local kill-buffer-query-functions nil))
        (kill-buffer target)))))

(ert-deftest emacsvox-ido-graphical-kill-buffer ()
  "Distinguish a refusal, a missing name, a normal kill and a fallback."
  (skip-unless (display-graphic-p))
  (dolist (action '(refused missing closed fallback))
    (ert-info ((symbol-name action))
      (let ((target (generate-new-buffer "Zvq Target")))
        (unwind-protect
            (progn
              (when (eq action 'refused)
                (with-current-buffer target
                  (setq-local kill-buffer-query-functions (list #'ignore)
                              buffer-read-only t)))
              (let* ((keys (pcase action
                             ('missing "q q q RET")
                             ('fallback "C-x C-b Z v q TAB RET")
                             (_ "z v RET")))
                     (out (emacsvox-ido-test--buffer-command target keys #'ido-kill-buffer))
                     (spoken (mapconcat #'cdr (nth 1 out)))
                     (plan (car (last (nth 2 out))))
                     (facts (nth 3 plan)))
                (if (memq action '(closed fallback))
                    (progn
                      (should (car out))
                      (should-not (buffer-live-p target))
                      (should (string-match "Ido origin top" spoken))
                      (should-not (string-search "Ido origin top" spoken (match-end 0)))
                      (should (eq (plist-get (nth 2 plan) :module)
                                  (if (eq action 'fallback) 'core 'ido))))
                  (should (buffer-live-p target))
                  (should-not (string-search "Ido origin top" spoken))
                  (should (= 1 (cl-count 'close-object (nth 3 out))))
                  (if (eq action 'refused)
                      (progn
                        (should-not (car out))
                        (should (string-search "Buffer still open" spoken))
                        (should (memq 'read-only (plist-get facts :states)))
                        (should (equal (plist-get facts :events) '(operation-failed))))
                    (should (string-search "No buffer matching" spoken))
                    (should-not (string-search "Buffer still open" spoken))))))
          (when (buffer-live-p target)
            (with-current-buffer target (setq-local kill-buffer-query-functions nil))
            (kill-buffer target)))))))

(ert-deftest emacsvox-ido-graphical-empty-buffer-actions ()
  "Retry an empty list, edit the filter, then choose a real buffer."
  (skip-unless (display-graphic-p))
  (let ((target (generate-new-buffer "Zvq Retry")))
    (unwind-protect
        (let* ((out (emacsvox-ido-test--buffer-command
                     target "x q x C-k C-S-b <home> C-k z v RET"))
               (events (mapcar #'car
                               (cl-remove-if-not (lambda (item) (equal (cdr item) "No match"))
                                                 (nth 1 out)))))
          (should (eq (car out) target))
          (should (buffer-live-p target))
          (should (equal events '(self-insert-command ido-kill-buffer-at-head
                                  ido-bury-buffer-at-head)))
          (should (member '(ido-kill-buffer-at-head . "xqx") (nth 1 out)))
          (should-not (string-search "Wrong type" (mapconcat #'cdr (nth 1 out))))
          (should (= 1 (cl-count 'close-object (nth 3 out))))
          (dolist (command '(ido-kill-buffer-at-head ido-bury-buffer-at-head))
            (let ((facts (nth 3 (assq command (nth 2 out)))))
              (should (equal (plist-get facts :events) '(operation-failed)))
              (should (eq (plist-get facts :completion-index) -1)))))
      (when (buffer-live-p target) (kill-buffer target)))))

(ert-deftest emacsvox-ido-graphical-regexp-is-not-a-buffer ()
  "An error with the same name as a live buffer must never select it."
  (skip-unless (display-graphic-p))
  (let ((name (condition-case err (string-match "[" "a") (invalid-regexp (cadr err))))
        (ido-enable-regexp nil))
    (skip-when (get-buffer name))
    (dolist (key '("C-k" "C-S-b"))
      (let ((target (generate-new-buffer name)))
        (unwind-protect
            (let* ((out (emacsvox-ido-test--buffer-command
                         target (concat "C-t [ " key " " key " C-g")))
                   (command (if (equal key "C-k") 'ido-kill-buffer-at-head
                              'ido-bury-buffer-at-head))
                   (errors (seq-filter
                            (lambda (plan)
                              (and (eq (car plan) command)
                                   (string-search "Unmatched" (cadr plan))))
                            (nth 2 out))))
              (should (eq (car out) 'cancelled))
              (should (buffer-live-p target))
              (should (= 2 (length errors)))
              (dolist (plan errors)
                (should (eq (plist-get (nth 3 plan) :role) 'candidate))
                (should (equal (plist-get (nth 3 plan) :events) '(operation-failed))))
              (should (= 2 (cl-count-if
                            (lambda (packet)
                              (and (eq (car packet) command)
                                   (string-search "Unmatched" (cdr packet))))
                            (nth 1 out))))
              ;; A successful kill or bury would restart the prompt.
              (should (= 1 (cl-count 'close-object (nth 3 out)))))
          (when (buffer-live-p target) (kill-buffer target)))))))

(defvar recentf-mode)
(defvar recentf-list)
(defvar bookmark-alist)

(ert-deftest emacsvox-ido-graphical-remove-virtual ()
  "Only confirm an entry actually removed from recent files."
  (skip-unless (display-graphic-p))
  (require 'recentf)
  (require 'bookmark)
  (let ((file (expand-file-name "ZvqRecent.txt" temporary-file-directory))
        (other (expand-file-name "Another.txt" temporary-file-directory))
        (ido-mode 'buffer) (ido-use-virtual-buffers t)
        (ido-buffer-history nil) (buffer-name-history nil)
        (minibuffer-setup-hook (cons #'ido-minibuffer-setup minibuffer-setup-hook))
        (recentf-mode t))
    (dolist (action '(head direct))
      (dolist (source '(only first bookmark))
        (ert-info ((format "%s %s" action source))
          (let* ((bookmark-alist (and (eq source 'bookmark)
                                      (list (list "Entry" (cons 'filename file)))))
                 (recentf-list (pcase source
                                 ('only (list file))
                                 ('first (list file other))
                                 ('bookmark (list other))))
                 (sent "")
                 (emacsvox-ido-test--send
                  (lambda (_process data) (setq sent (concat sent data))))
                 (out (emacsvox-ido-test--choose
                       (if (eq action 'head) "z v q C-k C-g" "z v q RET")
                       nil nil
                       (lambda ()
                         (call-interactively
                          (if (eq action 'head) #'ido-switch-buffer #'ido-kill-buffer)))))
                 (label "Removed from recent files")
                 (plan (seq-find (lambda (p) (equal (cadr p) label)) (nth 2 out))))
            (should (string-search "ZvqRecent" (mapconcat #'cdr (nth 1 out))))
            (should (equal recentf-list (unless (eq source 'only) (list other))))
            (should-not (get-file-buffer file))
            (should (= (cl-count 'close-object (nth 3 out)) 1))
            (if (eq source 'bookmark)
                (progn
                  (should-not plan)
                  (should (equal (bookmark-get-filename "Entry") file)))
              (should (string-match label sent))
              (should-not (string-search label sent (match-end 0)))
              (should (eq (plist-get (nth 2 plan) :module) 'ido))
              (should (equal (plist-get (nth 3 plan) :events) '(operation-completed))))))))))

(ert-deftest emacsvox-ido-graphical-switch-result ()
  "Identify the selected buffer once, including a custom or empty header."
  (skip-unless (display-graphic-p))
  (let ((target (generate-new-buffer "Zvq Switch")))
    (unwind-protect
        (dolist (action '(header blank other same display missing fallback))
          (ert-info ((symbol-name action))
            (with-current-buffer target
              (setq-local header-line-format
                          (pcase action ('header "Overview") ('blank ""))))
            (let* ((ido-default-buffer-method
                    (if (eq action 'display) 'display 'selected-window))
                   (keys (pcase action
                           ('fallback "C-x C-b Z v q TAB RET")
                           ('missing "x q x RET")
                           ('same "I d o SPC o RET")
                           (_ "z v q RET")))
                   (out (emacsvox-ido-test--buffer-command
                         target keys
                         (and (eq action 'other) #'ido-switch-buffer-other-window)))
                   (spoken (mapconcat #'cdr (nth 1 out)))
                   (plan (car (last (nth 2 out))))
                   (status (plist-get (nth 2 plan) :module)))
              (cond
               ((eq action 'missing)
                (should (string-search "No buffer matching" spoken))
                (should-not (string-search "Ido origin top" spoken)))
               ((eq action 'same)
                (should (string-search "Ido origin top" spoken)))
               ((eq action 'display)
                (should (string-search "Displayed Zvq Switch" spoken))
                (should-not (string-search "Ido origin top" spoken)))
               (t
                (should (eq (car out) target))
                (should (eq status (if (eq action 'fallback) 'core 'ido)))
                (pcase action
                  ('header (should (string-search "Zvq Switch Overview" spoken)))
                  ('blank (should (equal (cadr plan) "Zvq Switch")))
                  (_
                   (should (string-match "Zvq Switch top" spoken))
                   (should-not (string-search "Zvq Switch top" spoken (match-end 0))))))))))
      (kill-buffer target))))

(ert-deftest emacsvox-ido-graphical-file-result ()
  "Check the chosen file, including native fallback and a change of prompt."
  (skip-unless (display-graphic-p))
  (let* ((directory (make-temp-file "ido-visit-" t))
         (file (expand-file-name "ZvqFile.txt" directory))
         (ido-mode 'both) (ido-use-virtual-buffers nil)
         (ido-use-filename-at-point nil) (ido-use-url-at-point nil)
         (ido-file-history nil) (file-name-history nil) (ido-work-file-list nil)
         (ido-work-directory-list nil) (ido-enable-last-directory-history nil)
         (ido-create-new-buffer 'never) (confirm-nonexistent-file-or-buffer nil)
         (use-file-dialog nil) (use-dialog-box nil)
         (minibuffer-setup-hook (cons #'ido-minibuffer-setup minibuffer-setup-hook)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "File contents"))
          (dolist (action '(open readonly display blocked fallback fallback-readonly missing
                            alternate alternate-split alternate-fallback))
            (ert-info ((symbol-name action))
              (let ((origin (generate-new-buffer "File origin"))
                    (previous (generate-new-buffer "File to replace")))
                (unwind-protect
                    (save-window-excursion
                      (delete-other-windows)
                      (switch-to-buffer origin)
                      (when (memq action '(alternate-split alternate-fallback))
                        (set-window-buffer (split-window-below) previous)
                        (with-current-buffer previous
                          (setq-local default-directory (file-name-as-directory directory))))
                      (setq-local default-directory (file-name-as-directory directory))
                      (let* ((ido-default-file-method
                              (if (memq action '(display blocked)) 'display 'selected-window))
                             (display-buffer-alist
                              (when (eq action 'blocked)
                                '(("ZvqFile" (display-buffer-no-window) (allow-no-window . t)))))
                             (keys (pcase action
                                     ((or 'fallback 'fallback-readonly) "C-x C-f Z v q TAB RET")
                                     ('alternate-fallback "Z v q TAB RET")
                                     ('missing "C-x C-b x q x RET")
                                     (_ "z v q RET")))
                             (readonly (memq action '(readonly fallback-readonly)))
                             (ido-mode (unless (eq action 'alternate-fallback) ido-mode))
                             (command
                              (cond
                               ((memq action '(alternate alternate-split alternate-fallback))
                                #'ido-find-alternate-file-other-window)
                               (readonly #'ido-find-file-read-only)
                               (t #'ido-find-file)))
                             (out (emacsvox-ido-test--choose
                                   keys nil nil
                                   (lambda () (call-interactively command))))
                             (spoken (mapconcat #'cdr (nth 1 out)))
                             (module (plist-get (nth 2 (car (last (nth 2 out)))) :module)))
                        (should-not (string-search "File origin top" spoken))
                        (pcase action
                          ('missing
                           (should (eq (current-buffer) origin))
                           (should-not (get-file-buffer file))
                           (should (string-search "No buffer matching" spoken)))
                          ('blocked
                           (should-not (car out))
                           (should (string-search "No window opened" spoken)))
                          ('display
                           (should (eq (current-buffer) origin))
                           (should (eq (window-buffer (car out)) (get-file-buffer file)))
                           (should (string-search "Displayed ZvqFile.txt" spoken)))
                          ((or 'alternate-split 'alternate-fallback)
                           (should (eq (current-buffer) origin))
                           (should-not (buffer-live-p previous))
                           (should (eq (window-buffer (next-window)) (get-file-buffer file)))
                           (should (eq module 'ido))
                           (should (string-search "Displayed ZvqFile.txt" spoken)))
                          (_
                           (should (eq (current-buffer) (get-file-buffer file)))
                           (should (eq (not buffer-read-only) (not readonly)))
                           (should (eq module (if (eq action 'fallback) 'core 'ido)))
                           (should (string-match "ZvqFile.txt top" spoken))
                           (should-not (string-search "ZvqFile.txt top" spoken (match-end 0)))))))
                  (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
                  (when (buffer-live-p previous) (kill-buffer previous))
                  (when (buffer-live-p origin) (kill-buffer origin)))))))
      (delete-directory directory t))))

(defvar ffap-url-fetcher)

(ert-deftest emacsvox-ido-graphical-file-at-url ()
  "A URL handler can leave the original buffer selected or open another one."
  (skip-unless (display-graphic-p))
  (require 'ffap)
  (let ((origin (generate-new-buffer "Original page"))
        (target (generate-new-buffer "Zvq Reader"))
        (ido-mode 'both) (ido-use-url-at-point t) (ido-use-filename-at-point nil)
        (use-dialog-box nil) (use-file-dialog nil)
        (url "https://example.invalid/page"))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer origin)
          (insert url)
          (goto-char 10)
          (dolist (method '(external display switch))
            (ert-info ((symbol-name method))
              (delete-other-windows)
              (let* (requested
                     (ffap-url-fetcher
                      (lambda (address)
                        (setq requested address)
                        (pcase method
                          ('external (message "Handed to browser") t)
                          ('display (display-buffer target))
                          ('switch (switch-to-buffer target) nil))))
                     (out (emacsvox-ido-test--choose
                           "RET" nil nil (lambda () (call-interactively #'ido-find-file))))
                     (spoken (mapconcat #'cdr (nth 1 out))))
                (should (equal requested url))
                (should-not (string-search "Original page" spoken))
                (pcase method
                  ('external
                   (should (eq (current-buffer) origin))
                   (should (string-search "Handed to browser" spoken))
                   (should (= 1 (cl-count 'open-object (nth 3 out)))))
                  ('display
                   (should (eq (current-buffer) origin))
                   (should (eq target (window-buffer (car out))))
                   (should (string-search "Displayed Zvq Reader" spoken)))
                  ('switch
                   (should (eq (current-buffer) target))
                   (should (string-search "Zvq Reader top" spoken))))))))
      (kill-buffer origin)
      (kill-buffer target))))

(provide 'emacsvox-ido-tests)
;;; emacsvox-ido-tests.el ends here
