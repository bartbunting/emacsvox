;;; emacsvox-racket-tests.el --- Racket advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(mapc #'require '(racket-mode racket-collection racket-profile
                  racket-xp))
(load (expand-file-name "../lisp/integrations/emacsvox-racket.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-racket-advice-is-current-and-direct ()
  "Current Racket targets use native advice directly."
  (dolist (entry emacsvox-racket--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-racket-source-follows-the-destination ()
  "Speak real definition, use and tail moves, including a protected use."
  ;; Racket looks up the event position in the selected window.
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (racket-mode)
      (insert "Apple\nBanana\nPears\nBerry\n")
      (put-text-property 1 6 'racket-xp-def '(local "Apple" ((14 19) (20 25))))
      (put-text-property 7 13 'racket-xp-def '(local "Banana" nil))
      (put-text-property 1 2 'racket-xp-tail-target (list (copy-marker 14) (copy-marker 20)))
      (dolist (pos '(14 20))
        (put-text-property pos (+ pos 5) 'racket-xp-use '(1 6))
        (put-text-property pos (1+ pos) 'racket-xp-tail-position (copy-marker 1)))
      (overlay-put (make-overlay 14 19) 'secret t)
      (goto-char 1)
      (dolist (step '((racket-xp-next-use 14 "Pears")
                      (racket-xp-previous-use 20 "Berry")
                      (racket-xp-tail-up 1 "Apple")
                      (racket-xp-tail-down 14 "Pears")
                      (racket-xp-tail-next-sibling 20 "Berry")
                      (racket-xp-tail-previous-sibling 14 "Pears")
                      (racket-xp-tail-up 1 "Apple")
                      (racket-xp-next-definition 7 "Banana")
                      (racket-xp-next-definition 7 nil)
                      (racket-xp-next-use 7 nil)))
        (ert-info ((format "%S" step))
          (pcase-let* ((`(,cmd ,pos ,word) step)
                       (out (emacsvox-test--command-output cmd)))
            (should (= (point) pos))
            (if word
                (progn
                  (should (= (length (cadr out)) 1))
                  (should (string-search "/large-movement." (car out)))
                  (should (string-search word (car out)))
                  (when (= pos 14) (emacsvox-test--check-live-only out word)))
              (should-not (cadr out)))))))))

(ert-deftest emacsvox-racket-delimiters-follow-typing-echo ()
  "Echo the chosen delimiter and lambda without reading the whole line."
  (with-temp-buffer
    (racket-mode)
    (racket-smart-open-bracket-mode 1)
    (let ((post-self-insert-hook '(emacsvox-post-self-insert-hook))
          (electric-pair-mode nil) (emacsvox-word-echo nil))
      (dolist (case '(("[" ?\() ("]" ?\)) ("C-M-y" ?λ)))
        (let* ((keys (kbd (car case))) (cmd (key-binding keys))
               (last-command-event (aref keys 0)) (last-input-event last-command-event))
          (dolist (emacsvox-character-echo '(nil t))
            (erase-buffer)
            (insert "(Apple ")
            (let ((out (emacsvox-test--command-output cmd)))
              (should (eq (char-before) (cadr case)))
              (should-not (string-search "Apple" (car out)))
              (should-not (string-search "large-movement" (car out)))
              (should (= (length (cadr out))
                         (if (and (not noninteractive) emacsvox-character-echo) 1 0))))))))))

(ert-deftest emacsvox-racket-indent-reads-only-a-changed-line ()
  "Repeat indentation after reaching the expected column."
  (with-temp-buffer
    (racket-mode)
    (insert "(define (foo x)\n(+ x 5))")
    (goto-char 17)
    (let ((out (emacsvox-test--command-output #'racket-indent-line)))
      (should (= (current-column) 2))
      (should (string-search "x 5" (car out)))
      (should-not (string-search "large-movement" (car out))))
    (should-not (cadr (emacsvox-test--command-output #'racket-indent-line)))))

(ert-deftest emacsvox-racket-module-picker-reads-the-selected-path ()
  "Moving the selection leaves point on the input and reads only the selected row."
  (with-temp-buffer
    (let ((racket--orp/active t) (racket--orp/matches nil) (racket--orp/match-index 0))
      (insert "search")
      (should-not (cadr (emacsvox-test--command-output #'racket--orp/next)))
      (setq racket--orp/matches (list "Apple" (propertize "Pears" 'secret t) "Cherry"))
      (racket--orp/draw-matches)
      (dolist (step '((racket--orp/next 1 "Pears")
                      (racket--orp/prev 0 "Apple")
                      (racket--orp/prev 2 "Cherry")))
        (let ((out (emacsvox-test--command-output (car step))))
          (should (= (point) 7))
          (should (= racket--orp/match-index (cadr step)))
          (should (= 1 (length (cadr out))))
          (should (string-search (nth 2 step) (car out)))
          (should (string-search "/select-object." (car out)))
          (should-not (string-search "search" (car out)))
          (when (= 1 (cadr step)) (emacsvox-test--check-live-only out "Pears"))))
      (setq racket--orp/active nil)
      (should-not (cadr (emacsvox-test--command-output #'racket--orp/prev))))))

(ert-deftest emacsvox-racket-graphical-module-picker-exit ()
  "Keep a marked path live only, and distinguish acceptance from cancellation."
  (skip-unless (display-graphic-p))
  (let* ((file (make-temp-file "Pears" nil ".txt" "Module\n"))
         (minibuffer-setup-hook (copy-sequence minibuffer-setup-hook))
         (racket--orp/tq nil) (racket--orp/matches nil) (racket--orp/input "")
         (racket--orp/active nil) (racket--orp/match-index 0))
    (unwind-protect
        (dolist (accept '(nil t))
          (save-window-excursion
            (let ((unread-command-events nil) started
                  (events (list ?\C-n (if accept ?\r ?\C-g))))
              (cl-letf (((symbol-function 'racket--orp/begin) #'ignore))
                (minibuffer-with-setup-hook
                    (lambda ()
                      (add-hook
                       'post-command-hook
                       (lambda ()
                         (unless started
                           (setq started t racket--orp/input "px")
                           (insert (propertize "px" 'secret t))
                           (racket--orp/rx-matches (current-buffer) (concat "Alpha\n" file)))
                         (unless unread-command-events
                           (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                           (setq unread-command-events (list (or (pop events) ?\C-g)))))
                       95 t))
                  (let ((out (emacsvox-test--command-output #'racket-open-require-path)))
                    (should-not events)
                    (emacsvox-test--check-live-only out "Pears")
                    (should (eq accept (equal buffer-file-name file)))
                    (should (eq accept
                                (cl-some
                                 (lambda (plan)
                                   (equal '(accepted)
                                          (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                     :events)))
                                 (cadr out))))))))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(defun emacsvox-test--racket-reply (callback value)
  "Deliver a successful Racket response VALUE to CALLBACK and capture feedback."
  (emacsvox-test--command-output
   (lambda () (interactive) (funcall callback (list 'ok value)))))

(ert-deftest emacsvox-racket-refresh-waits-for-the-current-profile ()
  "Ignore old, superseded and background rows.  Visit only a source button."
  (let* ((file (make-temp-file "racket" nil ".txt" "Apple entry\nBerry code\n"))
         (old (list (list 2 1 "Previous" file 1 5)))
         (new (list (list 4 2 "Updated" file 13 18)))
         callbacks)
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (racket-profile-mode)
            (cl-letf (((symbol-function 'racket-back-end-name) (lambda (&rest _) "Test"))
                      ((symbol-function 'racket--cmd/async-raw)
                       (lambda (_id _command callback) (push callback callbacks)))
                      ((symbol-function 'racket--repl-session-id) (lambda () 1))
                      ((symbol-function 'racket-project-root) (lambda (_) default-directory))
                      ((symbol-function 'racket-file-name-back-to-front) #'identity))
              (setq racket--profile-project-root default-directory racket--profile-results old)
              (racket--profile-draw)
              (goto-char 1)
              (dotimes (_ 2)
                (should-not (cadr (emacsvox-test--command-output #'racket-profile-refresh))))
              (should-not (cadr (emacsvox-test--racket-reply (cadr callbacks) old)))
              (let ((out (emacsvox-test--racket-reply (car callbacks) new)))
                (should (equal racket--profile-results new))
                (should (string-search "Updated" (car out)))
                (should-not (string-search "Previous" (car out))))
              (should-not (cadr (emacsvox-test--command-output #'racket-profile-refresh)))
              (save-window-excursion
                (with-temp-buffer
                  (switch-to-buffer (current-buffer))
                  (should-not (cadr (emacsvox-test--racket-reply (car callbacks) new)))))
              (goto-char (point-max))
              (should-not (cadr (emacsvox-test--command-output #'racket-profile-visit)))
              (goto-char 1)
              (let ((out (emacsvox-test--command-output #'racket-profile-visit)))
                (should (= 13 (point)))
                (should (equal file buffer-file-name))
                (should (string-search "Berry code" (car out)))
                (should (= 1 (length (cadr out))))))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest emacsvox-racket-describe-follows-the-page-and-its-header ()
  "Wait for a reply, follow an immediate page, and respect the selected window."
  (let* ((backend (make-temp-name "Lookup"))
         (title (format "*Racket Describe <%s>*" backend))
         (dom '(div () (p () "Unrelated heading.")
                    (p () (racket-anchor ((name . "Pears?"))) "Pears? returns fruit.")
                    (p () "A visible ^ sign.")))
         callback)
    (unwind-protect
        (cl-letf (((symbol-function 'racket-back-end-name) (lambda (&rest _) backend))
                  ((symbol-function 'racket--cmd/async-raw)
                   (lambda (_id _command fn) (setq callback fn)))
                  ((symbol-function 'racket--cmd/await) (lambda (&rest _) '("Racket")))
                  ((symbol-function 'racket--repl-session-id) (lambda () 1))
                  ((symbol-function 'racket-how-front-to-back) #'identity)
                  ((symbol-function 'racket--scribble-path->shr-dom)
                   (lambda (_) (copy-tree dom))))
          (dolist (kind '(delayed repl immediate hidden missing muted))
            (ert-info ((format "%S" kind))
              (save-window-excursion
                (with-temp-buffer
                  (switch-to-buffer (current-buffer))
                  (racket-mode)
                  (insert "(Pears? Apple)")
                  (goto-char 4)
                  (if (eq kind 'muted)
                      (put-text-property 2 8 'personality 'inaudible)
                    (overlay-put (make-overlay 2 8) 'secret t))
                  (when (eq kind 'immediate)
                    (put-text-property 2 8 'racket-xp-doc '("Garden" "Pears?" nil)))
                  (setq callback nil)
                  (let* ((voice-lock-mode t)
                         (cmd (if (eq kind 'repl) #'racket-repl-describe #'racket-xp-describe))
                         (request (emacsvox-test--command-output cmd))
                         (buffer (get-buffer title)))
                    (should (buffer-live-p buffer))
                    (should (eq buffer (window-buffer)))
                    (unless (eq kind 'immediate)
                      (should callback)
                      (should-not (cadr request))
                      (when (eq kind 'delayed)
                        (with-current-buffer buffer
                          (emacsvox-test--check-live-only
                           (emacsvox-test--command-output #'emacsvox-speak-header-line) "Pears"))))
                    (when (eq kind 'hidden) (switch-to-buffer (current-buffer)))
                    (let* ((out (if callback
                                    (emacsvox-test--racket-reply
                                     callback (unless (eq kind 'missing) (list 'shr-dom dom)))
                                  request))
                           (wire (car out)))
                      (unless (eq kind 'hidden)
                        (should (string-search "/help." wire))
                        (should-not (string-search "Unrelated heading" wire))
                        (should-not (string-search "^Pears" wire))
                        (if (eq kind 'missing)
                            (should (string-search "No documentation" wire))
                          (should (string-search "returns fruit" wire))
                          (should (string-search "visible ^" wire))))
                      (cond
                       ((eq kind 'muted) (should-not (string-search "Pears" wire)))
                       ((eq kind 'hidden) (should-not (cadr out)))
                       (t (emacsvox-test--check-live-only out "Pears")))
                      (with-current-buffer buffer
                        (unless (eq kind 'muted)
                          (save-excursion
                            (goto-char 1)
                            (search-forward "Pears?")
                            (should (emacsvox-aural--marked-at-p (1- (point)))))
                          (when (and (display-graphic-p) (not (eq kind 'hidden)))
                            (emacsvox-test--check-live-only
                             (emacsvox-test--command-output #'emacsvox-speak-header-line)
                             "Pears")))))))))))
      (when-let* ((buffer (get-buffer title))) (kill-buffer buffer)))))

(ert-deftest emacsvox-racket-legacy-describe-uses-emacs-help ()
  "Follow the Help command used by the old Racket entry point."
  (save-window-excursion
    (let ((prior (get-buffer "*Help*")))
      (unwind-protect
          (progn
            (when prior (with-current-buffer prior (rename-buffer " *saved Help*" t)))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (racket-mode)
              (let ((out (emacsvox-test--command-output #'racket-describe)))
                (should (eq (window-buffer) (get-buffer "*Help*")))
                (should (string-search "/help." (car out)))
                (should (string-search "racket-describe" (car out))))))
        (when-let* ((buffer (get-buffer "*Help*"))) (kill-buffer buffer))
        (when (buffer-live-p prior) (with-current-buffer prior (rename-buffer "*Help*")))))))

(ert-deftest emacsvox-racket-help-navigation-follows-rebuilt-pages ()
  "Recognize a new page at the same position and protect a revisited name."
  (let* ((backend (make-temp-name "Pages"))
         (title (format "*Racket Describe <%s>*" backend)))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (racket-mode)
            (insert "(Pears? Apple)")
            (goto-char 4)
            (overlay-put (make-overlay 2 8) 'secret t)
            (put-text-property 2 8 'racket-xp-doc '("garden" "Pears?" nil))
            (cl-letf (((symbol-function 'racket-back-end-name) (lambda (&rest _) backend))
                      ((symbol-function 'racket--scribble-path->shr-dom)
                       (lambda (path)
                         (pcase path
                           ("garden"
                            '(div () (racket-nav ((next . "trees"))) (p () "First page")
                                  (p () (racket-anchor ((name . "Pears?"))) "Pears? example")))
                           ("trees" '(div () (racket-nav ((next . "missing") (prev . "garden")))
                                          (p () "Apple trees")))
                           (_ (error "Missing page"))))))
              (emacsvox-test--command-output #'racket-xp-describe)
              (with-current-buffer title
                (dolist (step '((racket-describe-nav-next "Apple trees")
                                (racket-describe-back "Pears?")
                                (racket-describe-forward "Apple trees")
                                (racket-describe-nav-prev "First page")
                                (racket-describe-nav-next "Apple trees")
                                (racket-describe-nav-next nil)))
                  (let ((out (emacsvox-test--command-output (car step))))
                    (if (not (cadr step))
                        (should-not (cadr out))
                      (should (= (length (cadr out)) 1))
                      (should (string-search (cadr step) (car out)))
                      (when (eq (car step) 'racket-describe-back)
                        (emacsvox-test--check-live-only out "Pears")))))))))
      (when-let* ((buffer (get-buffer title))) (kill-buffer buffer)))))

(provide 'emacsvox-racket-tests)
;;; emacsvox-racket-tests.el ends here
