;;; emacsvox-embark-tests.el --- Embark advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'package)
(package-initialize)
(require 'embark)
;; The variable exporter temporarily rebinds a widget writer.  Ensure
;; it can restore the definition after the first Customize export.
(require 'wid-edit)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-embark.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-embark-advice-is-current-and-direct ()
  "Current Embark targets use native advice directly."
  (dolist (entry emacsvox-embark--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-embark-feedback-is-target-aware ()
  "Only the matching interactive Embark command produces feedback."
  (let ((ems--interactive-fn-name 'embark-become)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events))))
      (emacsvox--advice-embark-act-after)
      (emacsvox--advice-embark-become-after))
    (should
     (equal (nreverse events)
            '((icon select-object) mode-line)))))

(defun emacsvox-test--embark-prompt (command category choices input &optional setup)
  "Run COMMAND in a real CATEGORY prompt offering CHOICES for INPUT.
Call SETUP after inserting the initial input.  Run Embark's deferred
actions before capturing the final speech queue."
  (let ((unread-command-events '(f9 7))
        (select-active-regions nil)
        (minibuffer-history nil)
        (emacsvox-speak-messages nil))
    (emacsvox-test--command-output
     (lambda ()
       (interactive)
       (setq this-command 'emacsvox-test--embark-prompt)
       (condition-case nil
           (minibuffer-with-setup-hook
               (lambda ()
                 (use-local-map (copy-keymap (current-local-map)))
                 (local-set-key [f9] command)
                 (setq-local emacsvox-use-icons t)
                 (insert input)
                 (when setup (funcall setup)))
             (completing-read "Pick: "
                              (lambda (str pred action)
                                (if (eq action 'metadata)
                                    (list 'metadata (cons 'category category))
                                  (complete-with-action action choices str pred)))
                              nil t))
         (quit nil))
       (run-hooks 'post-command-hook)))))

(defun emacsvox-test--embark-result (output buffer export)
  "Check the single announcement in OUTPUT for BUFFER and EXPORT."
  (let* ((wire (car output))
         (plans (cl-remove-if-not
                 (lambda (plan)
                   (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                       'embark))
                 (cadr output)))
         (start (or (string-search "/close-object." wire) 0))
         (result (substring wire start))
         (cue (if export "/task-done." "/open-object.")))
    (should (= 1 (length plans)))
    (should (equal (buffer-name buffer)
                   (plist-get (emacsvox-aural-concrete-plan-context (car plans))
                              :source-buffer-name)))
    (should (string-search (if export "Exported to" "Collected into") result))
    (should-not (string-search (if export "Collected into" "Exported to") result))
    (should (= 2 (length (split-string result (regexp-quote cue)))))))

(ert-deftest emacsvox-embark-graphical-prompt-results ()
  "Announce the result after closing the prompt, including the Collect fallback."
  (skip-unless (display-graphic-p))
  (dolist (action '(embark-collect embark-export))
    (save-window-excursion
      (let* ((out (emacsvox-test--embark-prompt
                   action 'fruit '("Pear" "Peach") "Pe"))
             (result (current-buffer)))
        (should (eq major-mode 'embark-collect-mode))
        (unwind-protect
            (progn
              (emacsvox-test--embark-result out result nil)
              (should (string-search "Embark Collect" (car out))))
          (kill-buffer result)))))
  (save-window-excursion
    (let* ((out (emacsvox-test--embark-prompt
                 'embark-export 'command '("fill-region" "fill-paragraph") "fill-"))
           (result (current-buffer)))
      (should (string-prefix-p "*Embark Export:" (buffer-name)))
      (unwind-protect
          (progn
            (emacsvox-test--embark-result out result t)
            (should (string-search "Embark Export" (car out))))
        (kill-buffer result)))))

(ert-deftest emacsvox-embark-graphical-collect-from-another-list ()
  "Report the newly displayed buffer even if focus stays in the first list."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (emacsvox-test--embark-prompt 'embark-collect 'fruit '("Pear" "Peach") "Pe")
    (should (eq major-mode 'embark-collect-mode))
    (let ((source (current-buffer)) (prior (buffer-list)) result)
      (unwind-protect
          (let ((out (emacsvox-test--command-output 'embark-collect)))
            (setq result (cl-find-if
                          (lambda (b)
                            (and (not (memq b prior)) (get-buffer-window b)
                                 (eq (buffer-local-value 'major-mode b) 'embark-collect-mode)))
                          (buffer-list)))
            (should result)
            (should (eq (current-buffer) source))
            (emacsvox-test--embark-result out result nil))
        (when result (kill-buffer result))
        (kill-buffer source)))))

(ert-deftest emacsvox-embark-graphical-result-titles-preserve-marked-input ()
  "Keep the prompt's explicit masks in Collect and Export source names."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let (results)
      (unwind-protect
          (dolist (action '(embark-collect embark-collect embark-export))
            (let* ((collect (eq action 'embark-collect))
                   (field (if collect "Oranges" "fill"))
                   (choices (if collect '("Red Oranges juice" "Red Oranges marmalade")
                              '("fill-column" "fill-prefix")))
                   (input (if collect (concat "Red " (propertize field 'secret t))
                            field))
                   (output
                    (emacsvox-test--embark-prompt
                     action (if collect 'fruit 'variable) choices input
                     (unless collect
                       (lambda ()
                         (overlay-put (make-overlay (minibuffer-prompt-end) (point))
                                      'secret t))))))
              (should (string-prefix-p (if collect "*Embark Collect:" "*Embark Export:")
                                       (buffer-name)))
              (push (current-buffer) results)
              (should (string-search field (buffer-name)))
              (let ((title (emacsvox-aural--feedback-buffer-name))
                    (review (emacsvox-test--command-output 'emacsvox-speak-mode-line)))
                (should (string-search "hidden password" title))
                (when collect (should (string-search "Red" title)))
                (should (string-search field (car review)))
                (dolist (out (list review output))
                  ;; A live plan has a buffer reference.  Check its source
                  ;; label and the actual serialised output.
                  (dolist (plan (nth 1 out))
                    (should-not (string-search
                                 field (or (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                      :source-buffer-name) ""))))
                  (dolist (part (cddr out))
                    (should-not (string-search field part)))))))
        (mapc #'kill-buffer results)))))

(ert-deftest emacsvox-embark-graphical-collected-buffer-labels-retain-masks ()
  "Keep the actual buffer as the target and mask just its marked word."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "Public Oranges.md" t)
      (setq-local header-line-format (list (propertize "Oranges" 'secret t)))
      (let ((target (current-buffer)))
        (emacsvox-test--embark-prompt
         'embark-collect 'buffer (list (buffer-name target)) "Public ")
        (should (eq major-mode 'embark-collect-mode))
        (unwind-protect
            (progn
              (goto-char (point-min))
              (search-forward "Oranges")
              (should (eq target (get-buffer (tabulated-list-get-id))))
              (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
                ;; A change of voice can split a name between two queue requests.
                (should (string-match-p "Public[ ]*\\(?:.\\|\n\\)*O\\(?:.\\|\n\\)*ranges\\.md" (car out)))
                (dolist (part (cdr out))
                  (let ((record (prin1-to-string part)))
                    (should-not (string-search "ranges" record))
                    (should-not (string-search "Public O" record))))))
          (kill-buffer (current-buffer)))))))

(ert-deftest emacsvox-embark-graphical-visible-title-follows-the-result ()
  "A fold in the input does not hide an ordinary visible collection name."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (emacsvox-test--embark-prompt
     'embark-collect 'fruit '("Pears" "Peaches") (propertize "Pea" 'invisible t))
    (should (eq major-mode 'embark-collect-mode))
    (unwind-protect
        (let ((out (emacsvox-test--command-output 'emacsvox-speak-mode-line)))
          (should (string-search "Pea" (car out)))
          (should-not (string-search "hidden" (car out))))
      (kill-buffer (current-buffer)))))

(provide 'emacsvox-embark-tests)
;;; emacsvox-embark-tests.el ends here
