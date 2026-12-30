;;; emacsvox-xref-tests.el --- Xref advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Xref advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-xref.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--xref-after-advice
  '((xref-pop-marker-stack emacsvox--advice-xref-pop-marker-stack-after)
    (pop-tag-mark emacsvox--advice-pop-tag-mark-after)
    (xref-go-back emacsvox--advice-xref-go-back-after))
  "Native after-advice registrations in the Xref integration.")

(ert-deftest emacsvox-xref-advice-is-directly-registered ()
  "Xref advice uses current targets and uses native advice directly."
  (dolist (entry emacsvox-test--xref-after-advice)
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist (target '(xref-next-line xref-prev-line xref-show-location-at-point
                    xref-goto-xref xref-find-definitions xref-find-apropos
                    xref-find-references xref-find-definitions-other-frame
                    xref-find-definitions-other-window xref--show-location))
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-xref-follows-the-selected-window ()
  "Use the results window for a list and the source for a jump."
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer (generate-new-buffer-name "FruitTarget"))
      (insert "Orchard.\nA " (propertize "Pear" 'secret t) " tree.\nA Plum tree.\n")
      (let* ((target (current-buffer))
             (items (list (xref-make "A Pear tree." (xref-make-buffer-location target 12))
                          (xref-make "A Plum tree." (xref-make-buffer-location target 25))))
             (xref-buffer-name (generate-new-buffer-name "*xref-test*"))
             (xref--history (xref--make-xref-history))
             (xref-history-storage #'xref-global-history)
             (xref-show-xrefs-function #'xref--show-xref-buffer)
             (xref-show-definitions-function #'xref-show-definitions-buffer)
             (xref-prompt-for-identifier nil)
             (emacsvox-speak-messages nil))
        (unwind-protect
            (with-temp-buffer
              (let ((source (current-buffer)))
                (insert "Original line.")
                (setq-local xref-backend-functions (list (lambda () 'fruit)))
                (cl-letf (((symbol-function 'xref-backend-identifier-at-point)
                           (lambda (_) "tree"))
                          ((symbol-function 'xref-backend-references)
                           (lambda (_ _id) items))
                          ((symbol-function 'xref-backend-definitions)
                           (lambda (_ _id) items)))
                  (dolist (action '(nil move show t))
                    (dolist (command '(xref-find-references xref-find-definitions
                                       xref-find-definitions-other-window))
                      (switch-to-buffer source)
                      (delete-other-windows)
                      (let* ((xref-auto-jump-to-first-definition action)
                             (xref-auto-jump-to-first-xref action)
                             (out (emacsvox-test--command-output command)))
                        (should-not (string-search "Original line" (car out)))
                        (if action
                            (emacsvox-test--check-live-only out "Pear")
                          (should (string-search "FruitTarget" (car out))))
                        (should (eq (window-buffer)
                                    (if (eq action t) target (get-buffer xref-buffer-name)))))))
                  (switch-to-buffer source)
                  (delete-other-windows)
                  (let ((xref-auto-jump-to-first-xref nil))
                    (emacsvox-test--command-output #'xref-find-references))
                  (select-window (get-buffer-window xref-buffer-name))
                  (emacsvox-test--check-live-only
                   (emacsvox-test--command-output #'xref-next-line) "Pear")
                  (should (string-search "Plum" (car (emacsvox-test--command-output #'xref-next-line))))
                  (should-not (nth 1 (emacsvox-test--command-output #'xref-next-line)))
                  (emacsvox-test--check-live-only
                   (emacsvox-test--command-output #'xref-prev-line) "Pear")
                  (emacsvox-test--check-live-only
                   (emacsvox-test--command-output #'xref-goto-xref) "Pear")
                  (should (eq (window-buffer) target))
                  (setq items (list (xref-make "Missing" (xref-make-bogus-location "Unavailable"))))
                  (dolist (action '(show t))
                    (switch-to-buffer source)
                    (delete-other-windows)
                    (let* ((xref-auto-jump-to-first-xref action)
                           (out (emacsvox-test--command-output #'xref-find-references)))
                      (should (eq (window-buffer) (get-buffer xref-buffer-name)))
                      (should-not (string-search "Missing" (car out)))
                      (should-not (nth 1 out)))))))
          (when-let* ((buf (get-buffer xref-buffer-name))) (kill-buffer buf)))))))

(ert-deftest emacsvox-xref-failed-locations-do-not-claim-a-visit ()
  "Neither a header nor a failed location should sound like a jump."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (xref--xref-buffer-mode)
      (let ((inhibit-read-only t)
            (item (xref-make "Missing" (xref-make-bogus-location "Definition unavailable"))))
        (xref--insert-xrefs (list (list "Fruit" item))))
      (goto-char (point-min))
      (let ((emacsvox-speak-messages t)
            (emacsvox-last-message nil)
            (next-error-last-buffer nil))
        (dolist (command '(xref-show-location-at-point xref-next-line
                           xref-show-location-at-point xref-goto-xref))
          (let ((out (emacsvox-test--command-output command)))
            (should-not (string-match-p "Missing\\|Displayed cross-reference" (car out)))
            (when (eq command 'xref-next-line)
              (should (xref--item-at-point))
              ;; Batch messages have no echo area to read.
              (unless noninteractive
                (should (string-search "Definition unavailable" (car out)))))
            (dolist (plan (nth 1 out))
              (dolist (act (emacsvox-aural-concrete-plan-before plan))
                (should-not (memq (emacsvox-aural-concrete-action-cue act)
                                  '(select-object large-movement)))))))))))

(ert-deftest emacsvox-xref-next-error-requires-a-destination ()
  "A failed jump or preview must not announce the window left selected."
  (require 'emacsvox-compile)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (insert "A " (propertize "Pear" 'secret t) " tree.\n")
      (let ((found (xref-make "First match" (xref-make-buffer-location (current-buffer) 1)))
            (missing (xref-make "Missing" (xref-make-bogus-location "Unavailable")))
            (next-error-verbose nil)
            (next-error-highlight nil)
            (next-error-highlight-no-select nil)
            (emacsvox-speak-messages nil))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (xref--xref-buffer-mode)
          (let ((inhibit-read-only t))
            (xref--insert-xrefs (list (list "Fruit" found missing))))
          (goto-char (point-min))
          (let ((next-error-last-buffer (current-buffer)))
            (emacsvox-test--check-live-only
             (emacsvox-test--command-output #'next-error-no-select) "Pear")
            (should (eq (xref--item-at-point) found))
            (should-not (nth 1 (emacsvox-test--command-output #'next-error-no-select)))
            (should (eq (xref--item-at-point) missing))
            (forward-line -1)
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (insert "Unrelated text.")
              (let ((out (emacsvox-test--command-output #'next-error)))
                (should-not (string-search "Unrelated" (car out)))
                (should-not (nth 1 out)))
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output #'previous-error) "Pear"))))))))

(ert-deftest emacsvox-xref-checks-approximate-locations ()
  "Check absolute positions when a file or line has been shortened."
  (require 'emacsvox-compile)
  (let* ((file (make-temp-file "xref-fruit" nil ".el" "One apple.\nTwo pears."))
         (target (find-file-noselect file))
         (valid (xref-make-file-location file 2 5))
         (xref--history (xref--make-xref-history))
         (xref-history-storage #'xref-global-history)
         (xref-show-definitions-function #'xref-show-definitions-buffer)
         (xref-prompt-for-identifier nil)
         (next-error-verbose nil) (next-error-highlight-no-select nil)
         (emacsvox-speak-messages nil))
    (with-current-buffer target
      (narrow-to-region 14 (point-max)))
    (unwind-protect
        (dolist (location (list valid (xref-make-file-location file 1 15)
                                (xref-make-file-location file 5 0)
                                (xref-make-buffer-location target 200)))
          (dolist (cmd '(xref-show-location-at-point xref-goto-xref
                         next-error-no-select xref-find-definitions))
            (save-window-excursion
              (delete-other-windows)
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (xref--xref-buffer-mode)
                (let ((item (xref-make "Stale result" location))
                      (next-error-last-buffer (current-buffer)))
                  (let ((inhibit-read-only t))
                    (xref--insert-xrefs (list (list "Fruit" item))))
                  (goto-char (point-min))
                  (unless (eq cmd 'next-error-no-select) (forward-line 1))
                  (setq-local xref-backend-functions (list (lambda () 'fruit)))
                  (cl-letf (((symbol-function 'xref-backend-identifier-at-point) (lambda (_) "tree"))
                            ((symbol-function 'xref-backend-definitions) (lambda (&rest _) (list item))))
                    (let ((out (emacsvox-test--command-output cmd)))
                      (should (get-buffer-window target))
                      (if (eq location valid)
                          (progn
                            (should (string-search "pears" (car out)))
                            (should (with-current-buffer target (buffer-narrowed-p))))
                        (should-not (cadr out))))))))))
      (kill-buffer target)
      (delete-file file))))

(ert-deftest emacsvox-xref-alias-feedback-is-not-duplicated ()
  "Only the invoked Xref alias consumes its interactive target."
  (let ((ems--interactive-fn-name 'pop-tag-mark)
        events)
    (cl-letf (((symbol-function 'emacsvox-xref--read-destination)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-xref-go-back-after)
      (emacsvox--advice-pop-tag-mark-after))
    (should (equal events '(large-movement)))))

(ert-deftest emacsvox-xref-display-feedback-preserves-order ()
  "Read the preview before the cue and keep focus in the results."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (insert "Original.\nA " (propertize "Pear" 'secret t) " tree.\n")
      (let ((item (xref-make "First match" (xref-make-buffer-location (current-buffer) 13)))
            (emacsvox-speak-messages nil) (emacsvox-show-point nil))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (xref--xref-buffer-mode)
          (let ((inhibit-read-only t))
            (xref--insert-xrefs (list (list "Fruit" item))))
          (goto-char (point-min))
          (forward-line 1)
          (let* ((window (selected-window))
                 (out (emacsvox-test--command-output #'xref-show-location-at-point)))
            (should (eq window (selected-window)))
            (should (eq item (xref--item-at-point)))
            (emacsvox-test--check-live-only out "Pear")
            (should (< (string-search "Pear" (car out)) (string-search "/select-object." (car out))))
            (should-not (string-match-p "Original\\|First match" (car out)))
            (should (= 1 (length (cadr out))))))))))

(ert-deftest emacsvox-xref-list-moves-and-history ()
  "Read changed rows, then follow the actual visit in both directions."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (insert "A " (propertize "Pear" 'secret t) " tree.\nA Plum tree.\n")
      (let* ((target (current-buffer))
             (first (xref-make "First match" (xref-make-buffer-location target 3)))
             (second (xref-make "Second match" (xref-make-buffer-location target 16)))
             (xref--history (xref--make-xref-history))
             (xref-history-storage #'xref-global-history)
             (emacsvox-show-point nil) (emacsvox-speak-messages nil))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (xref--xref-buffer-mode)
          (let ((inhibit-read-only t))
            (xref--insert-xrefs (list (list "North" first) (list "South" second))))
          (goto-char (point-min))
          (pcase-dolist (`(,command ,text)
                         '((xref-next-line-no-show "First match")
                           (xref-next-line-no-show "Second match")
                           (xref-next-line-no-show nil)
                           (xref-prev-line-no-show "First match")
                           (xref-prev-line-no-show nil)
                           (xref-next-group "Second match")
                           (xref-next-group nil)
                           (xref-prev-group "First match")))
            (let ((out (emacsvox-test--command-output command)))
              (should-not (string-match-p "Pear\\|Plum" (car out)))
              (if text
                  (progn
                    (should (= 2 (length (split-string (car out) text))))
                    (should (= 2 (length (split-string (car out) "/large-movement")))))
                (should-not (cadr out)))))
          (xref-push-marker-stack)
          (dolist (command '(xref-quit-and-goto-xref xref-go-forward))
            (let ((out (emacsvox-test--command-output command)))
              (should (eq (window-buffer) target))
              (emacsvox-test--check-live-only out "Pear")
              (should (= 1 (length (cadr out))))
              (should (string-search "/large-movement." (car out))))
            (let ((out (emacsvox-test--command-output #'xref-go-back)))
              (should (eq first (xref--item-at-point)))
              (should (string-search "First match" (car out)))
              (should (= 1 (length (cadr out))))))
          (xref-push-marker-stack (with-current-buffer target (point-marker)))
          (let ((out (emacsvox-test--command-output #'xref-quit-and-pop-marker-stack)))
            (should (eq (window-buffer) target))
            (emacsvox-test--check-live-only out "Pear")
            (should (= 1 (length (cadr out))))))))))

(ert-deftest emacsvox-xref-definitions-select-source ()
  "Read a sole definition in another window or frame."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (insert "A " (propertize "Pear" 'secret t) " tree.\n")
      (let* ((target (current-buffer))
             (item (xref-make "Result" (xref-make-buffer-location target 3)))
             (xref--history (xref--make-xref-history))
             (xref-history-storage #'xref-global-history)
             (xref-show-definitions-function #'xref-show-definitions-buffer)
             (xref-prompt-for-identifier nil)
             (emacsvox-speak-messages nil) (emacsvox-show-point nil))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "Original.")
          (setq-local xref-backend-functions (list (lambda () 'fruit)))
          (cl-letf (((symbol-function 'xref-backend-identifier-at-point) (lambda (_) "tree"))
                    ((symbol-function 'xref-backend-definitions) (lambda (&rest _) (list item))))
            (dolist (command (cons 'xref-find-definitions-other-window
                                   (when (display-graphic-p) '(xref-find-definitions-other-frame))))
              (let ((start (selected-window))
                    (frames (frame-list)))
                (unwind-protect
                    (let ((out (emacsvox-test--command-output command)))
                      (should (eq target (window-buffer)))
                      (should-not (eq start (selected-window)))
                      (when (eq command 'xref-find-definitions-other-frame)
                        (should-not (eq (window-frame start) (selected-frame))))
                      (emacsvox-test--check-live-only out "Pear")
                      (should (string-search "/select-object." (car out)))
                      (should (= 1 (length (cadr out)))))
                  (select-window start)
                  (dolist (frame (seq-difference (frame-list) frames)) (delete-frame frame))
                  (delete-other-windows))))))))))

(ert-deftest emacsvox-xref-file-results-keep-verified-marks ()
  "Protect both parts of a result line in a modified, narrowed source."
  (with-temp-buffer
    (let* ((file (expand-file-name (generate-new-buffer-name "xref-sample") temporary-file-directory))
           (first (xref-make "A Pears and " (xref-make-file-location file 2 2)))
           (second (xref-make "Apples tree." (xref-make-file-location file 2 12)))
           (different (xref-make "Public fruit." (xref-make-file-location file 3 0))))
      (insert "Start\nA Pears and Apples tree.\n" (propertize "Changed text." 'secret t) "\n")
      (goto-char (point-min))
      (search-forward "Pears")
      (let ((ov (make-overlay (- (point) 5) (point))))
        (overlay-put ov 'secret t)
        (overlay-put ov 'invisible t))
      (search-forward "Apples")
      (put-text-property (- (point) 6) (point) 'personality 'voice-animate)
      (search-forward "tree")
      (put-text-property (- (point) 4) (point) 'personality 'inaudible)
      (narrow-to-region 1 6)
      (goto-char 3)
      (let ((buffer-file-name file))
        (with-temp-buffer
          (xref--xref-buffer-mode)
          (setq-local voice-lock-mode t)
          (let ((inhibit-read-only t))
            (xref--insert-xrefs (list (list "Sample" first second different))))
          (goto-char (point-min))
          (forward-line 1)
          (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
            (emacsvox-test--check-live-only out "Pears")
            (should (string-search "Apples" (car out)))
            (should-not (string-search "tree" (car out))))
          (search-forward "Apples")
          (should (eq 'voice-animate (get-text-property (1- (point)) 'personality)))
          (forward-line 1)
          (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
            (should (string-search "Public fruit" (car out)))
            (should (string-search "Public fruit" (nth 2 out))))))
      (should (= (point-max) 6))
      (should (= (point) 3))
      (should (buffer-modified-p)))))

(ert-deftest emacsvox-xref-refresh-protects-each-repeated-summary ()
  "Keep marks on each verified copy even beside a stale summary."
  (with-temp-buffer
    (insert "Start\nApple Pear Apple Plum\n")
    (let* ((buffer-file-name (expand-file-name "fruit.c" temporary-file-directory))
           (line "Apple Pear Apple Plum")
           (items (list (xref-make-match line (xref-make-file-location buffer-file-name 2 0) 5)
                        (xref-make-match line (xref-make-file-location buffer-file-name 2 11) 5)
                        (xref-make "Apple Lime Apple Kiwi"
                                   (xref-make-file-location buffer-file-name 2 17))))
           (source (current-buffer)))
      (with-temp-buffer
        (xref--xref-buffer-mode)
        (setq-local voice-lock-mode t)
        (setq xref--fetcher (lambda () items))
        (let ((inhibit-read-only t))
          (xref--insert-xrefs (list (cons "Fruit" items))))
        (with-current-buffer source
          (goto-char (point-min))
          (search-forward "Pear")
          (overlay-put (make-overlay (- (point) 4) (point)) 'secret t)
          (search-forward "Plum")
          (put-text-property (- (point) 4) (point) 'personality 'inaudible)
          (narrow-to-region 1 6))
        (goto-char (point-min))
        (revert-buffer nil t)
        (goto-char (point-min))
        (forward-line 1)
        (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
          (emacsvox-test--check-live-only out "Pear")
          (should (= 3 (length (split-string (car out) "Pear"))))
          (should-not (string-search "Plum" (car out)))
          (should (string-search "Lime Apple Kiwi" (nth 2 out)))))
      (should (= (point-max) 6)))))

(ert-deftest emacsvox-xref-buffer-results-keep-marked-words-out-of-records ()
  "Recover marks for a plain summary when its buffer location still agrees."
  (with-temp-buffer
    (insert "A " (propertize "Pear" 'secret t) " "
            (propertize "tree" 'personality 'voice-animate) ".")
    (let ((item (xref-make (concat "A Pear " (propertize "tree" 'personality 'inaudible) ".")
                           (xref-make-buffer-location (current-buffer) 3))))
      (with-temp-buffer
        (xref--xref-buffer-mode)
        (let ((inhibit-read-only t))
          (xref--insert-xrefs (list (list "Fruit" item))))
        (goto-char (point-min))
        (forward-line 1)
        (setq-local voice-lock-mode t)
        (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
          (emacsvox-test--check-live-only out "Pear")
          (should-not (string-search "tree" (car out))))))))

(provide 'emacsvox-xref-tests)
;;; emacsvox-xref-tests.el ends here
