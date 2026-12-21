;;; emacsvox-deadgrep-tests.el --- Deadgrep advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(require 'package)
(package-initialize)
(require 'deadgrep)
(load (expand-file-name "../lisp/integrations/emacsvox-deadgrep.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-deadgrep-advice-is-current-and-direct ()
  "Current Deadgrep targets use native advice directly."
  (should (advice-member-p #'emacsvox--advice-deadgrep-toggle-file-results-around
                           'deadgrep-toggle-file-results))
  (dolist (target emacsvox-deadgrep--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-%s" target
                           (if (eq target 'deadgrep) "after" "around")))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defun emacsvox-deadgrep-test--heading (output folded)
  "Check the single heading in OUTPUT against FOLDED and return its identity."
  (should (= 1 (length (cadr output))))
  (should (string-search (if folded "/off." "/on.") (car output)))
  (let* ((plan (caadr output))
         (context (emacsvox-aural-concrete-plan-context plan))
         (facts (emacsvox-aural-concrete-plan-facts plan)))
    (should (eq 'deadgrep (plist-get context :module)))
    (should (eq 'state-change (plist-get context :occasion)))
    (should (eq 'heading (plist-get facts :role)))
    (should (memq 'visibility-changed (plist-get facts :events)))
    (should (eq (if folded 'folded 'expanded) (plist-get facts :visibility)))
    (should (eq folded (and (memq 'folded (plist-get facts :states)) t)))
    (should (emacsvox-aural-concrete-plan-object-id plan))))

(ert-deftest emacsvox-deadgrep-tab-follows-the-visible-results ()
  "Exercise Tab with real Deadgrep rows, including a fold with no text property."
  (require 'emacsvox-test-speech)
  (require 'emacsvox-speak)
  (dolist (mode '(normal overlay-only disabled))
    (ert-info ((symbol-name mode))
      (with-temp-buffer
        (deadgrep-mode)
        (when (eq mode 'disabled) (setq-local buffer-invisibility-spec nil))
        (let ((ems--voiceify-overlays (not (eq mode 'overlay-only)))
              (emacsvox-speak-messages nil)
              (command (key-binding (kbd "TAB"))) heading)
          (should (eq command 'deadgrep-toggle-file-results))
          (deadgrep--insert-output
           "\e[0m\e[35mFruit.txt\e[0m:\e[0m\e[32m1\e[0m:\e[0m\e[1m\e[31mLemon\e[0m tart\n" t)
          (goto-char (point-min))
          (dolist (step '(hide show result end))
            (ert-info ((symbol-name step))
              (pcase step ('result (forward-line)) ('end (goto-char (point-max))))
              (let* ((out (emacsvox-test--command-output command))
                     (wire (car out))
                     (changed (and (memq step '(hide show)) (not (eq mode 'disabled)))))
                (when (memq step '(hide show))
                  (should (string-search "Fruit.txt" wire))
                  (should (eq (and (invisible-p (pos-bol 2)) t)
                              (and changed (eq step 'hide)))))
                (when (eq step 'result) (should (string-search "Lemon" wire)))
                (if (not changed)
                    (should-not (string-match-p (rx "/" (or "on" "off") ".") wire))
                  (let ((object (emacsvox-deadgrep-test--heading out (eq step 'hide))))
                    (if heading (should (equal heading object))
                      (setq heading object))))))))))))

(defun emacsvox-deadgrep-test--results ()
  "Insert two real file headings, with two matches on the same row."
  (deadgrep-mode)
  (let ((inhibit-read-only t)) (insert "Search settings\n"))
  (deadgrep--insert-output
   (concat "\e[0m\e[35mFruit.txt\e[0m:\e[0m\e[32m1\e[0m:"
           "\e[0m\e[1m\e[31mLemon\e[0m tart and \e[0m\e[1m\e[31mLemon\e[0m pie\n"
           "\e[0m\e[35mFarm.txt\e[0m:\e[0m\e[32m2\e[0m:"
           "\e[0m\e[1m\e[31mLemon\e[0m trees\n") t)
  (goto-char (point-min)))

(ert-deftest emacsvox-deadgrep-movement-is-target-aware ()
  "Moving through the results from Lisp should not interrupt speech."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-deadgrep-test--results)
    (should-not (cadr (emacsvox-test--command-output
                       (lambda () (interactive) (deadgrep-forward-match)))))
    (should (looking-at "Lemon"))))

(ert-deftest emacsvox-deadgrep-movement-follows-point ()
  "Distinguish matches on a single line, files, folds and failed steps."
  (require 'emacsvox-test-speech)
  (require 'emacsvox-speak)
  (with-temp-buffer
    (emacsvox-deadgrep-test--results)
    (let (first second heading)
      (cl-labels
          ((step (command word &optional state)
             (let* ((out (emacsvox-test--command-output command))
                    (wire (car out))
                    (plan (car (last (cadr out))))
                    (facts (emacsvox-aural-concrete-plan-facts plan))
                    (context (emacsvox-aural-concrete-plan-context plan)))
               (should (string-search word wire))
               (should (string-search "/large-movement." wire))
               (should-not (string-match-p "^s$" wire (string-search "/large-movement." wire)))
               (should (eq 'deadgrep (plist-get context :module)))
               (should (eq 'navigation (plist-get context :occasion)))
               (should (memq 'focus-entered (plist-get facts :events)))
               (when state
                 (should (eq 'heading (plist-get facts :role)))
                 (should (eq state (plist-get facts :visibility))))
               (should (emacsvox-aural-concrete-plan-object-id plan)))))
        (setq heading (step 'deadgrep-forward-filename "Fruit.txt" 'expanded)
              first (step 'deadgrep-forward-match "tart")
              second (step 'deadgrep-forward-match "tart"))
        (should-not (equal first second))
        (should (equal first (step 'deadgrep-backward-match "tart")))
        (step 'deadgrep-forward-filename "Farm.txt" 'expanded)
        (should (equal heading (step 'deadgrep-backward-filename "Fruit.txt" 'expanded)))
        (should (equal heading (emacsvox-deadgrep-test--heading
                               (emacsvox-test--command-output #'deadgrep-toggle-file-results) t)))
        (step 'deadgrep-forward-filename "Farm.txt" 'expanded)
        (should (equal heading (step 'deadgrep-backward-filename "Fruit.txt" 'folded)))
        (let ((hidden (emacsvox-test--command-output #'deadgrep-forward-match)))
          (should (invisible-p (point)))
          (should (string-search "/large-movement." (car hidden)))
          (should-not (string-search "tart" (car hidden))))
        (goto-char (point-max))
        (step 'deadgrep-backward "trees")
        (let ((end (point)))
          (should-not (cadr (emacsvox-test--command-output #'deadgrep-forward)))
          (should (= end (point)))
          (should-error (emacsvox-test--command-output #'deadgrep-forward-filename)
                        :type 'end-of-buffer))))))

(ert-deftest emacsvox-deadgrep-graphical-step-skips-folded-matches ()
  "Let the real command loop take point out of the folded result."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-deadgrep-test--results)
      (deadgrep-forward-filename)
      (deadgrep-toggle-file-results)
      (redisplay t)
      (let* ((out
              (emacsvox-test--command-output
               (lambda ()
                 (interactive)
                 ;; Point adjustment runs even later than post-command-hook.
                 (let ((unread-command-events (list ?n))
                       (timer (run-at-time 0.2 nil #'exit-recursive-edit)))
                   (unwind-protect (recursive-edit) (cancel-timer timer))))))
             (wire (car out)))
        (should-not (invisible-p (point)))
        (should (looking-at "Farm.txt"))
        (should (string-search "Farm.txt" wire))
        (should (string-search "/large-movement." wire))
        (should (= 1 (length (cadr out))))
        (dolist (part (list wire (nth 2 out) (nth 3 out)))
          (should-not (string-search "Lemon" part)))))))

(ert-deftest emacsvox-deadgrep-graphical-visit-needs-an-open-file ()
  "Try both visit keys beside the results and on a real match."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (ert-with-temp-directory dir
    (let* ((default-directory (file-name-as-directory dir))
           (file (expand-file-name "Fruit.txt"))
           (find-file-hook nil))
      (with-temp-file file (insert "Lemon tart and Lemon pie\n"))
      (unwind-protect
          (save-window-excursion
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (emacsvox-deadgrep-test--results)
              (let ((results (current-buffer)))
                (dolist (key '("RET" "o"))
                  (pop-to-buffer results)
                  (goto-char 1)
                  (let ((command (key-binding (kbd key))))
                    (should (memq command emacsvox-deadgrep--visit-targets))
                    (dolist (pos (list (point-min) (point-max)))
                      (goto-char pos)
                      (let* ((emacsvox-speak-messages nil)
                             (wire (car (emacsvox-test--command-output command))))
                        (should (eq results (window-buffer)))
                        (should (string-search "No result here" wire))
                        (should-not (string-match-p "/open-object\\|/select-object" wire))))
                    (goto-char 1)
                    (deadgrep-forward-match)
                    (let ((out (emacsvox-test--command-output command)))
                      (should (equal file (buffer-file-name (window-buffer))))
                      (should (string-search "tart" (car out)))
                      (should (= 1 (length (cadr out))))
                      (should-not (string-search "/select-object." (car out)))
                      (should (cl-every
                               (lambda (plan)
                                 (eq 'deadgrep
                                     (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                :module)))
                               (cadr out)))
                      (should (string-search "/open-object." (car out)))))))))
        (when-let* ((opened (find-buffer-visiting file))) (kill-buffer opened))))))

(provide 'emacsvox-deadgrep-tests)
;;; emacsvox-deadgrep-tests.el ends here
