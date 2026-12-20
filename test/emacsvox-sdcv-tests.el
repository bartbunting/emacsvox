;;; emacsvox-sdcv-tests.el --- SDCV advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'package)
(package-initialize)
(require 'sdcv)
(cl-letf (((symbol-function 'shell-command-to-string)
           (lambda (&rest _) "[]")))
  (load (expand-file-name "../lisp/integrations/emacsvox-sdcv.el"
                          (file-name-directory
                           (or load-file-name buffer-file-name)))
        nil nil))

(ert-deftest emacsvox-sdcv-advice-is-current-and-direct ()
  "Current SDCV targets use native advice directly."
  (dolist (entry emacsvox-sdcv--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (should
   (advice-member-p
    #'emacsvox--advice-sdcv-quit-around
    'sdcv-quit)))

(defun emacsvox-test--sdcv-with-result (test)
  "Run TEST with an isolated SDCV result buffer and no audio."
  (require 'emacsvox-test-speech)
  (let* ((sdcv-buffer-name (generate-new-buffer-name "*SDCV test*"))
         (sdcv-current-translate-object nil)
         (sdcv-previous-window-configuration nil)
         (sdcv-word-pronounce nil)
         (sdcv-popup-function #'ignore)
         (sdcv-dictionary-complete-list nil)
         (sdcv-dictionary-simple-list nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "Pear")
            (goto-char 1)
            (funcall test)))
      (when-let* ((result (get-buffer sdcv-buffer-name)))
        (when-let* ((proc (get-buffer-process result))) (delete-process proc))
        (kill-buffer result)))))

(ert-deftest emacsvox-sdcv-graphical-query-belongs-to-its-own-lookup ()
  "Finish a search after a different popup and read the real result."
  (skip-unless (and (display-graphic-p) (executable-find "sh")))
  (dolist (kind '(word selection overlay fold))
    (ert-info ((symbol-name kind))
      (emacsvox-test--sdcv-with-result
       (lambda ()
         (pcase kind
           ('overlay (overlay-put (make-overlay 1 5) 'secret t))
           ('fold (put-text-property 1 5 'invisible t))
           (_ (put-text-property 1 5 'secret t)))
         (when (memq kind '(selection overlay))
           (set-mark 5)
           (activate-mark))
         (let ((start (symbol-function 'start-process))
               (emacsvox-last-message nil) (emacsvox-speak-messages t)
               (inhibit-message nil) proc query search review)
           (cl-letf (((symbol-function 'start-process)
                      (lambda (name buffer program &rest args)
                        (should (equal program "sdcv"))
                        (setq query (car (last args))
                              proc (funcall start name buffer "sh" "-c"
                                            "printf 'Found 1 item\\n-->Fruit\\n-->Pear\\n\\nPearly green\\n'"))))
                     ((symbol-function 'shell-command-to-string)
                      (lambda (_) "Found 1 item\n-->Other\n-->Plum\n")))
             (with-current-buffer (get-buffer-create sdcv-buffer-name)
               (sdcv-mode)
               (setq-local emacsvox-speak-messages t))
             (setq search
                   (emacsvox-test--command-output
                    (lambda ()
                      (interactive)
                      (call-interactively #'sdcv-search-pointer)
                      (should (processp proc))
                      (sdcv-search-simple "Plum")
                      (with-timeout (5 (ert-fail "Lookup timed out"))
                        ;; A process can exit before its sentinel has run.
                        (while (not (with-current-buffer sdcv-buffer-name buffer-read-only))
                          (accept-process-output nil 0.05)))))))
           (should (equal query "Pear"))
           (should (equal (buffer-name (window-buffer)) sdcv-buffer-name))
           (set-buffer (window-buffer))
           (goto-char (point-min))
           (forward-line)
           (should (looking-at "-->Pear"))
           (setq review (emacsvox-test--command-output #'emacsvox-speak-line))
           (should-not (string-search "Plum" (car search)))
           (dolist (out (list search review))
             (if (eq kind 'fold)
                 (should (string-search "Pear" (car out)))
               (should (string-search "hidden password" (car out)))
               (dolist (part (list (car out) (nth 2 out) (nth 3 out)))
                 (should-not (string-search "Pear" part)))))
           (forward-line 2)
           (should (string-search
                    "Pearly green"
                    (car (emacsvox-test--command-output #'emacsvox-speak-line))))))))))

(ert-deftest emacsvox-sdcv-popup-preserves-marked-spans ()
  "A visible result keeps just the masks and explicit voices of the query."
  (emacsvox-test--sdcv-with-result
   (lambda ()
     (goto-char (point-max))
     (insert " " (propertize "Orchard" 'personality 'inaudible)
             " " (propertize "Guide" 'personality 'voice-animate))
     (overlay-put (make-overlay 1 5) 'secret t)
     (set-mark 1)
     (activate-mark)
     (let* (result
            (sdcv-popup-function (lambda (s) (setq result s))))
       (cl-letf (((symbol-function 'shell-command-to-string)
                  (lambda (_) "Found one\n-->Fruit\n-->Pear Orchard Guide\n")))
         (emacsvox-test--command-output #'sdcv-search-pointer+))
       (should (equal result "-->Fruit\n-->Pear Orchard Guide\n"))
       (with-temp-buffer
         (insert result)
         (goto-char 1)
         (forward-line)
         (setq-local voice-lock-mode t)
         (should (eq 'voice-animate (get-text-property (string-match "Guide" result)
                                                        'personality result)))
         (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
           (should (string-search "Guide" (car out)))
           (should (string-search "hidden password" (car out)))
           (should-not (string-search "Orchard" (car out)))
           (dolist (part (list (car out) (nth 2 out) (nth 3 out)))
             (should-not (string-search "Pear" part)))))))))

(ert-deftest emacsvox-sdcv-quit-feedback-is-target-aware ()
  "Leave SDCV from Lisp without announcing a separate close."
  (emacsvox-test--sdcv-with-result
   (lambda ()
     (let ((draft (current-buffer)))
       (sdcv-goto-sdcv)
       (should (eq (current-buffer) (get-buffer sdcv-buffer-name)))
       (let ((out (emacsvox-test--command-output
                   (lambda () (interactive) (sdcv-quit)))))
         (should (eq draft (window-buffer)))
         (should-not (string-search "/close-object." (car out))))))))

(ert-deftest emacsvox-sdcv-graphical-quit-restores-the-draft ()
  "Quit SDCV with its real binding and check the selected window and speech."
  (skip-unless (display-graphic-p))
  (emacsvox-test--sdcv-with-result
   (lambda ()
     (rename-buffer "Fruit draft" t)
     (setq-local header-line-format "Today")
     (let ((draft (current-buffer)))
       (sdcv-goto-sdcv)
       (should (eq (current-buffer) (get-buffer sdcv-buffer-name)))
       (let* ((out (emacsvox-test--command-output (key-binding (kbd "q"))))
              (wire (car out)))
         (should (eq draft (window-buffer)))
         (should (string-search "/close-object." wire))
         (should-not (string-match-p "^s$" wire (string-search "/close-object." wire)))
         (should (string-search "Fruit draft" wire))
         (should (string-search "Today" wire))
         (should (cl-every
                  (lambda (plan)
                    (eq 'sdcv (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
                  (cadr out))))))))

(ert-deftest emacsvox-sdcv-graphical-movement-checks-where-point-landed ()
  "Read each new heading and line once, respecting the ends of the results."
  (skip-unless (display-graphic-p))
  (emacsvox-test--sdcv-with-result
   (lambda ()
     (sdcv-goto-sdcv)
     (setq-local emacsvox-speak-messages t)
     (let ((inhibit-read-only t))
       (insert "-->Fruit\n-->Pear\nYellow\n-->Orchard\n-->Pear\nGreen"))
     (goto-char 2)
     (redisplay t)
     (dolist (case '(("p" nil "first dictionary")
                     ("n" "Orchard" "large-movement")
                     ("n" nil "last dictionary")
                     ("j" "Pear" "select-object")
                     ("j" "Green" "select-object")
                     ("j" nil nil)
                     ("k" "Pear" "select-object")
                     ("p" "Orchard" "large-movement")
                     ("p" "Fruit" "large-movement")
                     ("k" nil nil)))
       (pcase-let* ((`(,key ,word ,detail) case)
                    (out (emacsvox-test--command-output (key-binding (kbd key))))
                    (wire (car out)))
         (ert-info ((format "After %s at %d in %S" key (point) case))
           (if word
               (let* ((plan (car (last (cadr out))))
                      (facts (emacsvox-aural-concrete-plan-facts plan)))
                 (should (string-search (concat "/" detail ".") wire))
                 (should (string-search word wire))
                 (should-not (string-search word wire (1+ (string-search word wire))))
                 (should (eq 'sdcv (plist-get (emacsvox-aural-concrete-plan-context plan)
                                             :module)))
                 (should (memq 'focus-entered (plist-get facts :events)))
                 (when (equal detail "large-movement")
                   (should (eq 'heading (plist-get facts :role)))
                   (should (equal (list 'sdcv-dictionary (pos-bol))
                                  (emacsvox-aural-concrete-plan-object-id plan)))))
             (should-not (string-search "/large-movement." wire))
             (should-not (string-search "/select-object." wire))
             (when detail (should (string-search detail wire))))))))))

(ert-deftest emacsvox-sdcv-graphical-move-within-wrapped-text ()
  "Moving to another screen row of the same definition is a real step."
  (skip-unless (display-graphic-p))
  (emacsvox-test--sdcv-with-result
   (lambda ()
     (sdcv-goto-sdcv)
     (setq-local truncate-lines nil line-move-visual t)
     (let ((inhibit-read-only t))
       (dotimes (_ (window-body-width)) (insert "Apples ")))
     (goto-char 1)
     (redisplay t)
     (let ((wire (car (emacsvox-test--command-output (key-binding (kbd "j"))))))
       (should (> (point) 1))
       (should (= (pos-bol) 1))
       (should (string-search "/select-object." wire))
       (should (string-search "Apples" wire))))))

(provide 'emacsvox-sdcv-tests)
;;; emacsvox-sdcv-tests.el ends here
