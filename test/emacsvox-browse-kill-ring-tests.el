;;; emacsvox-browse-kill-ring-tests.el --- Browse Kill Ring advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'browse-kill-ring)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-browse-kill-ring.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-browse-kill-ring-current-targets-exist ()
  "Every advised target exists in the installed package."
  (dolist (entry emacsvox-browse-kill-ring--advice)
    (should (fboundp (car entry)))))

(ert-deftest emacsvox-browse-kill-ring-advice-is-directly-registered ()
  "Browse Kill Ring advice uses native advice directly."
  (dolist (entry emacsvox-browse-kill-ring--advice)
    (pcase-let ((`(,target ,function . ,_) entry))
      (should (advice-member-p function target)))))

(defmacro emacsvox-test--with-kill-ring-browser (items &rest body)
  "Display ITEMS in a temporary kill ring browser and run BODY."
  (declare (indent 1))
  `(progn
     (skip-unless (not (get-buffer "*Kill Ring*")))
     (save-window-excursion
       (with-temp-buffer
         (switch-to-buffer (current-buffer))
         (let* ((kill-ring ,items) (kill-ring-yank-pointer kill-ring)
                (select-active-regions nil) (interprogram-cut-function nil)
                (interprogram-paste-function nil) (last-command nil)
                (browse-kill-ring-highlight-inserted-item nil)
                (browse-kill-ring-show-preview t)
                (browse-kill-ring-display-duplicates t)
                (emacsvox-speak-messages nil))
           (unwind-protect (progn ,@body)
             (when (get-buffer "*Kill Ring*") (kill-buffer "*Kill Ring*"))))))))

(ert-deftest emacsvox-browse-kill-ring-plain-review-retains-explicit-voices ()
  "Plain display and insertion keep speech marks and leave source folds behind."
  (dolist (style '(separated one-line))
    (let ((browse-kill-ring-depropertize t)
          (browse-kill-ring-display-style style))
      (emacsvox-test--with-kill-ring-browser
          (list (concat (propertize "Red" 'personality 'voice-animate)
                        " " (propertize "Plums" 'personality 'inaudible)
                        " " (propertize "Ripe" 'invisible t 'face 'bold)))
        (setq-local voice-lock-mode t)
        (browse-kill-ring)
        (setq-local voice-lock-mode t)
        (dolist (cmd (list 'emacsvox-speak-line (key-binding (kbd "RET"))
                           'emacsvox-speak-line))
          (let ((wire (car (emacsvox-test--command-output cmd))))
            (should (string-search "Ripe" wire))
            (should-not (string-search "Plums" wire))))
        (should (equal (buffer-string) "Red Plums Ripe"))
        (should (eq 'voice-animate (get-text-property 1 'personality)))
        (should-not (get-text-property 11 'invisible))
        (should-not (get-text-property 11 'face))))))

(ert-deftest emacsvox-browse-kill-ring-plain-text-keeps-only-the-marked-word-private ()
  "Check both duplicate entries, browser review, insertion and review of the draft."
  (dolist (style '(separated one-line))
    (let* ((browse-kill-ring-depropertize t)
           (browse-kill-ring-display-style style)
           (text (concat (propertize "Blue " 'face 'bold 'invisible t)
                         (propertize "Pear" 'emacsvox-aural--password-source t)
                         " Jam")))
      (emacsvox-test--with-kill-ring-browser
          (list (substring-no-properties text) text)
        (let ((destination (current-buffer)))
          (browse-kill-ring)
          (should (string-search "Pear" (car (emacsvox-test--command-output
                                              'emacsvox-speak-line))))
          (dolist (command (list (key-binding "n") 'emacsvox-speak-line
                                 (key-binding (kbd "RET")) 'emacsvox-speak-line))
            (ert-info ((format "%s %s" style command))
              (pcase-let ((`(,wire ,_ ,history ,diagnostics)
                           (emacsvox-test--command-output command)))
                (should (string-search "Blue" wire))
                (should (string-search "hidden password" wire))
                (should (string-search "Jam" wire))
                (dolist (result (list wire history diagnostics))
                  (should-not (string-search "Pear" result))))))
          (should (eq (current-buffer) destination))
          (should (equal text (buffer-string)))
          (should-not (get-text-property 1 'face))
          (should-not (get-text-property 1 'invisible))
          (should (eq (nth 1 kill-ring) text))
          (should (get-text-property 0 'invisible text)))))))

(ert-deftest emacsvox-browse-kill-ring-return-reads-only-the-paste ()
  "A paste can span lines and finish with point outside the insertion."
  (dolist (action '(save-and-restore bury-buffer kill-and-delete-window))
    (dolist (limit '(9 10))
      (ert-info ((format "%s %d" action limit))
        (emacsvox-test--with-kill-ring-browser (list "Blue\nPear")
          (let ((browse-kill-ring-quit-action action)
                (ems--large-text-size limit)
                (destination (current-buffer))
                (yank-transform-functions (list #'upcase)))
            (insert "WestEast")
            (goto-char 5)
            (set-marker (mark-marker) 2)
            (browse-kill-ring)
            (pcase-let* ((`(,wire ,plans ,history ,diagnostics)
                          (emacsvox-test--command-output (key-binding (kbd "RET"))))
                         (paste (cl-find-if
                                 (lambda (plan)
                                   (memq 'object-changed
                                         (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                    :events)))
                                 plans)))
              (with-current-buffer destination
                (should (equal (buffer-string) "WestBLUE\nPEAREast"))
                (should (= 2 (mark t))))
              (should (string-search "/yank-object." wire))
              (should (string-search "/close-object." wire))
              (dolist (result (list wire history diagnostics))
                (should-not (string-match-p "West\\|East" result)))
              (if (= limit 9)
                  (should (string-search "Pasted 9 characters" wire))
                (should (string-search "BLUE" wire))
                (should (string-search "PEAR" wire)))
              (should paste)
              (should (eq 'browse-kill-ring
                          (plist-get (emacsvox-aural-concrete-plan-context paste) :module))))))))))

(ert-deftest emacsvox-browse-kill-ring-insert-stays-in-list ()
  "The two paste keys use the destination's actual insertion and size."
  (dolist (key '("y" "i"))
    (dolist (limit '(9 10))
      (emacsvox-test--with-kill-ring-browser '("Blue\nPear")
        (let ((destination (current-buffer))
              (yank-transform-functions (list #'upcase))
              (ems--large-text-size limit))
          (insert "WestEast")
          (goto-char 5)
          (set-marker (mark-marker) 2)
          (browse-kill-ring)
          (let* ((browser (current-buffer)) (start (point))
                 (out (emacsvox-test--command-output (key-binding key)))
                 (wire (car out)))
            (should (eq browser (current-buffer)))
            (should (= (point) start))
            (should (string-search "/yank-object." wire))
            (should-not (string-search "/close-object." wire))
            (should (= 1 (length (cadr out))))
            (should-not (string-match-p "West\\|East" (prin1-to-string out)))
            (if (= limit 9)
                (should (string-search "Pasted 9 characters" wire))
              (should (string-search "BLUE" wire))
              (should (string-search "PEAR" wire)))
            (with-current-buffer destination
              (should (= (mark t) 2))
              (should (equal "WestBLUE\nPEAREast" (buffer-string))))))))))

(ert-deftest emacsvox-browse-kill-ring-reads-one-entry-with-its-marks ()
  "Read both lines or a size, keeping the visible layout and real escapes."
  (dolist (style '(one-line separated))
    (let ((browse-kill-ring-display-style style) (browse-kill-ring-depropertize t))
      (emacsvox-test--with-kill-ring-browser
          (list "First" (concat "Blue\n" (propertize "Oranges" 'secret t)
                                " " (propertize "Plums" 'personality 'inaudible)
                                " Jam\\nFresh") "Very long entry")
        (browse-kill-ring)
        (setq-local voice-lock-mode t)
        (let* ((out (emacsvox-test--command-output (key-binding "n")))
               (wire (car out)))
          ;; One presentation can contain several voice runs.
          (should (= 1 (length (read (nth 2 out)))))
          (should (= 2 (length (split-string wire "/select-object\\."))))
          (should (string-search "Blue" wire))
          (should (string-search "Jam" wire))
          (should (string-search "Fresh" wire))
          (should (string-search "hidden password" wire))
          (should-not (string-search "Oranges" (prin1-to-string out)))
          (should-not (string-match-p "Plums\\|Very long entry" wire))
          (should (= 2 (length (split-string wire "backslash"))))
          (should (eq (eq style 'one-line) (and (looking-at "Blue\\\\n") t))))
        (let* ((ems--large-text-size 15)
               (wire (car (emacsvox-test--command-output (key-binding "n")))))
          (should (string-search "15 characters" wire))
          (should-not (string-search "Very long" wire)))))))

(ert-deftest emacsvox-browse-kill-ring-navigation-identifies-actual-moves ()
  "Check duplicate entries and the first, last and empty boundaries."
  (emacsvox-test--with-kill-ring-browser '("Blue" "Blue")
    (browse-kill-ring)
    (dolist (key '("p" "n" "n" "p" "p" "p"))
      (let* ((from (browse-kill-ring-target-overlay-at (point) t))
             (out (emacsvox-test--command-output (key-binding key)))
             (to (browse-kill-ring-target-overlay-at (point) t))
             (wire (car out)) (plans (cadr out)))
        (if (and to (not (eq from to)))
            (let ((plan (car plans)))
              (should (string-search "Blue" wire))
              (should (string-search "/select-object." wire))
              (should (= 1 (length plans)))
              (should (eq 'browse-kill-ring
                          (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
              (should (memq 'focus-entered
                            (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
              (should (equal (list 'browse-kill-ring 'position (overlay-start to))
                             (emacsvox-aural-concrete-plan-object-id plan))))
          (should-not (string-search "/select-object." wire))
          (should (string-search (if (equal key "p") "First entry" "Last entry") wire))
          (should-not (string-search "Blue" wire))))))
  (emacsvox-test--with-kill-ring-browser nil
    (browse-kill-ring)
    (dolist (key '("n" "p"))
      (let ((wire (car (emacsvox-test--command-output (key-binding key)))))
        (should-not (string-search "/select-object." wire))
        (should (string-search "No entries" wire))))))

(ert-deftest emacsvox-browse-kill-ring-graphical-search-does-not-replay-a-failed-match ()
  "Leave a failed search to the browser's own message."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-kill-ring-browser '("Apple" "Blue\nJam" "Green")
    (browse-kill-ring)
    (dolist (step '(("s" "b" "Blue") ("s" "x" nil) ("r" "a" "Apple") ("r" "x" nil)))
      (pcase-let* ((`(,key ,letter ,expected) step)
                   (emacsvox-speak-messages t)
                   (emacsvox-last-message nil)
                   (regexp-history nil)
                   (unread-command-events (append (kbd (concat letter " RET")) '(7 7)))
                   (wire (car (emacsvox-test--command-output (key-binding key)))))
        (if expected
            (progn
              (should (string-search expected wire))
              (when (equal expected "Blue") (should (string-search "Jam" wire)))
              (should (string-search "/select-object." wire)))
          (should (string-search "No more" wire))
          (should-not (string-match-p "Apple\\|Blue\\|Green\\|/select-object\\." wire)))))))

(ert-deftest emacsvox-browse-kill-ring-honours-display-limit-and-prefix ()
  "Read the displayed portion only and follow negative navigation counts."
  (let ((browse-kill-ring-maximum-display-length 8))
    (emacsvox-test--with-kill-ring-browser '("Green" "Blue Omitted")
      (browse-kill-ring)
      (let ((out (emacsvox-test--command-output 'browse-kill-ring-previous -1)))
        (should (string-search "Blue" (car out)))
        (should-not (string-search "Omitted" (prin1-to-string out))))
      (let ((wire (car (emacsvox-test--command-output 'browse-kill-ring-previous -1))))
        (should (string-search "Last entry" wire))
        (should-not (string-search "/select-object." wire)))
      (should (string-search "Green"
                             (car (emacsvox-test--command-output
                                   'browse-kill-ring-forward -2))))
      (should (string-search "First entry"
                             (car (emacsvox-test--command-output
                                   'browse-kill-ring-forward -1)))))))

(provide 'emacsvox-browse-kill-ring-tests)
;;; emacsvox-browse-kill-ring-tests.el ends here
