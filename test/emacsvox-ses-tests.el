;;; emacsvox-ses-tests.el --- SES advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-test-speech)
(require 'ses)
(load
 (expand-file-name "../lisp/integrations/emacsvox-ses.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-ses-advice-is-directly-registered ()
  (dolist (target '(ses-forward-or-insert ses-recalculate-cell ses-jump))
    (let ((function
           (intern (format "emacsvox--advice-%s-%s" target
                           (if (eq target 'ses-recalculate-cell) 'around 'after)))))
      (should (commandp target))
      (should (advice-member-p function target)))))

(defun emacsvox-ses-test--sheet ()
  "Prepare a small print area for command checks."
  (switch-to-buffer (current-buffer))
  (let ((ses-initial-size '(3 . 3))) (ses-mode))
  (ses-cell-set-formula 0 0 11)
  (ses-cell-set-formula 0 1 (propertize "Pears" 'secret t))
  (ses-cell-set-formula 0 2 (propertize "Lime" 'personality 'inaudible))
  (ses-command-hook)
  (setq-local voice-lock-mode t)
  (ses-goto-print 0 0)
  (ses-set-curcell))

(ert-deftest emacsvox-ses-printed-cells-keep-their-own-speech-marks ()
  "Line reading follows marked and muted values after a print or reload."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-ses-test--sheet)
      (let ((saved (save-restriction (widen) (buffer-substring-no-properties
                                              (point-min) (point-max)))))
        (dotimes (reload 2)
          (when (= reload 1)
            (ses-cleanup)
            (erase-buffer)
            (insert saved)
            (set-buffer-modified-p nil)
            (ses-mode)
            (setq-local voice-lock-mode t)
            (should-not (buffer-modified-p)))
          (ses-goto-print 0 0)
          (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
            (emacsvox-test--check-live-only out "Pears")
            (should (string-search "11" (car out)))
            (should-not (string-search "Lime" (car out))))
          (should (equal saved (save-restriction
                                 (widen) (buffer-substring-no-properties
                                          (point-min) (point-max))))))))))

(ert-deftest emacsvox-ses-cell-summary-respects-printed-overlays ()
  "Keep a visible marked word out of records and a muted one out of speech."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-ses-test--sheet)
      (ses-cell-set-formula 0 0 "FigJam")
      (ses-command-hook)
      (ses-goto-print 0 0)
      (save-excursion
        (search-forward "FigJam")
        (overlay-put (make-overlay (- (point) 6) (- (point) 3)) 'secret t)
        (overlay-put (make-overlay (- (point) 3) (point)) 'personality 'inaudible))
      (let ((out (emacsvox-test--command-output #'emacsvox-ses-summarize-current-cell)))
        (emacsvox-test--check-live-only out "Fig")
        (should-not (string-search "Jam" (car out)))))))

(ert-deftest emacsvox-ses-tab-reads-the-cell-after-redisplay ()
  "Read the cell selected by SES, once.  A zero count makes no move."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-ses-test--sheet)
      (let* ((emacsvox-speak-messages nil)
             (tab (lambda () (interactive) (execute-kbd-macro (kbd "TAB"))))
             (out (emacsvox-test--command-output tab)))
        (should (eq (emacsvox-ses-current-cell-symbol) 'B1))
        (should (string-search "B1" (car out)))
        (should-not (string-search "A1" (car out)))
        (should (string-search "large-movement" (car out)))
        (emacsvox-test--check-live-only out "Pears")
        (let ((wire (car (emacsvox-test--command-output tab))))
          (should (eq (emacsvox-ses-current-cell-symbol) 'C1))
          (should (string-search "C1" wire))
          (should-not (string-search "Lime" wire)))
        (let ((wire (car (emacsvox-test--command-output #'ses-forward-or-insert 0))))
          (should-not (string-search "large-movement" wire))
          (should-not (string-search "C1" wire)))))))

(ert-deftest emacsvox-ses-recalculation-reports-the-result ()
  "Use the completion cue on success and retain a repeated formula error."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-ses-test--sheet)
      (let* ((emacsvox-speak-messages nil)
             (out (car (emacsvox-test--command-output #'ses-recalculate-cell))))
        (should (string-search "task-done" out))
        (should (string-search "11" out))
        (ses-cell-set-formula 0 0 '(/ 1 0))
        (dotimes (_ 2)
          (let ((wire (car (emacsvox-test--command-output #'ses-recalculate-cell))))
            (should (string-search "Arithmetic error" wire))
            (should-not (string-search "task-done" wire))))))))

(ert-deftest emacsvox-ses-invalid-cell-is-not-a-vector-index ()
  "Give the usual missing cell explanation for a name outside the sheet."
  (with-temp-buffer
    (let ((ses-initial-size '(2 . 2))) (ses-mode))
    (should (equal (emacsvox-ses-summarize-cell 'Z599) "No cell here"))))

(ert-deftest emacsvox-ses-moves-and-speaks-native-cell-coordinates ()
  (with-temp-buffer
    (let ((ses-initial-size '(3 . 3))) (ses-mode))
    (ses-goto-print 0 1)
    (let (spoken)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text spoken))))
        (dolist (step '((emacsvox-ses-forward-row-and-summarize B2)
                        (emacsvox-ses-backward-row-and-summarize B1)
                        (emacsvox-ses-forward-column-and-summarize C1)
                        (emacsvox-ses-backward-column-and-summarize B1)))
          (call-interactively (car step))
          (should (eq (emacsvox-ses-current-cell-symbol) (cadr step)))
          (should (string-prefix-p (format "%s:" (cadr step)) (car spoken))))
        (dolist (edge '((0 0 emacsvox-ses-backward-row-and-summarize)
                        (0 0 emacsvox-ses-backward-column-and-summarize)
                        (2 2 emacsvox-ses-forward-row-and-summarize)
                        (2 2 emacsvox-ses-forward-column-and-summarize)))
          (ses-goto-print (car edge) (cadr edge))
          (let ((before (point)))
            (should-error (funcall (nth 2 edge)) :type 'user-error)
            (should (= before (point)))))
        (should (= (length spoken) 4))))))

(ert-deftest emacsvox-ses-recalculation-checks-the-whole-selection ()
  "Check the range in both directions and a failing dependent cell."
  (save-window-excursion
    (with-temp-buffer
      (let ((ses-initial-size '(2 . 3)) (transient-mark-mode t)
            (emacsvox-speak-messages nil))
        (switch-to-buffer (current-buffer))
        (ses-mode)
        (ses-cell-set-formula 0 0 '(/ 1 0))
        (ses-cell-set-formula 0 1 6)
        (ses-command-hook)
        (dolist (command '(ses-recalculate-cell ses-recalculate-all))
          (dolist (reverse '(nil t))
            (ses-goto-print 0 0)
            (push-mark (point) t t)
            (ses-goto-print 0 2)
            (when reverse (exchange-point-and-mark))
            (setq deactivate-mark nil)
            (should (equal (ses--curcell) '(A1 . B1)))
            (let ((out (emacsvox-test--command-output command)))
              (should (= 1 (length (cadr out))))
              (should (string-search "A1" (car out)))
              (should (string-search "Arithmetic error" (car out)))
              (should-not (string-search "task-done" (car out))))))
        (deactivate-mark)
        (ses-cell-set-formula 0 0 0)
        (ses-cell-set-formula 0 1 '(/ 6 A1))
        (ses-command-hook)
        (let ((wire (car (emacsvox-test--command-output #'ses-recalculate-all))))
          (should (string-search "B1" wire))
          (should (string-search "Arithmetic error" wire))
          (should-not (string-search "task-done" wire)))
        (ses-cell-set-formula 0 0 2)
        (ses-command-hook)
        (let ((out (emacsvox-test--command-output #'ses-recalculate-all)))
          (should (= 1 (length (cadr out))))
          (should (string-search "task-done" (car out)))
          (should (string-search "A1 to C2" (car out)))
          (should (= (ses-cell-value 0 1) 3)))))))

(ert-deftest emacsvox-ses-recalculation-protects-results-and-repeats ()
  "Keep marks through a printed value, a printer error and repeat with copy."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (let ((ses-initial-size '(2 . 3)) (ses-initial-default-printer "%s")
            (select-enable-clipboard nil) (select-enable-primary nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (kill-ring nil) (kill-ring-yank-pointer nil)
            (last-command nil) (inhibit-message nil) (message-log-max 1000))
        (switch-to-buffer (current-buffer))
        (ses-mode)
        (setq-local voice-lock-mode t)
        (ses-cell-set-formula 0 1 6)
        (dolist (value (list (propertize "Pears" 'secret t)
                             (concat "Red " (propertize "Pears" 'secret t) " and apples")
                             (propertize "Mute" 'personality 'inaudible)
                             42))
          (ses-cell-set-formula 0 0 value)
          (ses-command-hook)
          (message nil)
          (dolist (emacsvox-speak-messages '(nil t))
            (ses-goto-print 0 0)
            (ses-set-curcell)
            (let* ((out (emacsvox-test--command-output #'ses-recalculate-cell))
                   (again (emacsvox-test--command-output #'emacsvox-speak-message-again))
                   (copy (emacsvox-aural--feedback-copy (car kill-ring))))
              (should (= 1 (length (cadr out))))
              (cond
               ((equal value 42) (should (equal copy "42")))
               ((equal value "Mute")
                (should-not (string-search "Mute" (car out)))
                (should-not (string-search "Mute" (car again))))
               (t
                (emacsvox-test--check-live-only out "Pears")
                (emacsvox-test--check-live-only again "Pears")
                (should-not (string-search "Pears" copy))
                (if (equal value "Pears")
                    (should (string-search "task-done" (car out)))
                  (should (string-search "Too wide" (car out)))
                  (should-not (string-search "task-done" (car out)))))))))))))

(ert-deftest emacsvox-ses-spanning-cells-and-empty-values ()
  "Cross a spanning field and read its owner when entering from above."
  (save-window-excursion
    (with-temp-buffer
      (let ((emacsvox-table-reader-empty-cell-phrase "No value")
            (emacsvox-speak-messages nil))
        (emacsvox-ses-test--sheet)
        (ses-cell-set-formula 2 0 (concat (propertize "Peach" 'secret t) " Cobbler"))
        (ses-cell-set-formula 2 2 57)
        (ses-command-hook)
        (ses-goto-print 2 0)
        (should (eq '*skip* (ses-cell-value 2 1)))
        (let ((out (emacsvox-test--command-output
                    #'emacsvox-ses-forward-column-and-summarize)))
          (should (eq (emacsvox-ses-current-cell-symbol) 'C3))
          (should (string-search "C3" (car out)))
          (should (string-search "57" (car out)))
          (should-not (string-search "Peach" (car out))))
        (dolist (move '(emacsvox-ses-backward-column-and-summarize
                        emacsvox-ses-forward-row-and-summarize))
          (when (eq move 'emacsvox-ses-forward-row-and-summarize)
            (ses-goto-print 1 1)
            (should (string-search "No value" (car (emacsvox-test--command-output
                                                   #'emacsvox-ses-summarize-current-cell)))))
          (let ((out (emacsvox-test--command-output move)))
            (should (eq (emacsvox-ses-current-cell-symbol) 'A3))
            (should (string-search "A3" (car out)))
            (emacsvox-test--check-live-only out "Peach")))
        (let (spoken)
          (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
            (emacsvox-ses-summarize-cell 'B3)
            (should (equal spoken "B3: covered by A3"))))))))

(ert-deftest emacsvox-ses-navigation-reads-the-destination-once ()
  "Read the cell reached by a physical key, keeping marked values protected."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-ses-test--sheet)
      (let ((emacsvox-speak-messages t)
            (emacsvox-table-reader-empty-cell-phrase "No value"))
        (pcase-dolist (`(,key ,row ,column ,target ,expected)
                       '(("<right>" 0 0 B1 "Pears") ("C-f" 0 0 B1 "Pears")
                         ("<left>" 0 2 B1 "Pears") ("C-b" 0 2 B1 "Pears")
                         ("<backtab>" 0 2 B1 "Pears")
                         ("<up>" 1 1 B1 "Pears") ("<down>" 0 1 B2 "No value")
                         ("<home>" 0 1 A1 "11") ("<end>" 0 1 (C1 A2) "right")))
          (ses-goto-print row column)
          (redisplay t)
          (let* ((out (emacsvox-test--command-output
                       (lambda () (interactive) (execute-kbd-macro (kbd key)))))
                 (wire (car out))
                 ;; End can cross the newline on Emacs 30.
                 (actual (emacsvox-ses-current-cell-symbol)))
            (should (memq actual (ensure-list target)))
            (should (= 1 (length (cadr out))))
            (should (string-search (symbol-name actual) wire))
            (should-not (string-search "Lime" wire))
            (if (eq target 'B1)
                (emacsvox-test--check-live-only out "Pears")
              (should (string-search expected wire)))))
        (let ((out (emacsvox-test--command-output
                    (lambda () (interactive) (execute-kbd-macro (kbd "C-u 0 <left>"))))))
          (should-not (cadr out)))))))

(ert-deftest emacsvox-ses-mark-announces-the-selected-range ()
  "Name the first and last cell in the selected row or column."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-ses-test--sheet)
      (let ((transient-mark-mode t) (emacsvox-speak-messages t))
        (pcase-dolist (`(,command ,region ,text)
                       '((ses-mark-row (A2 . C2) "A2 to C2")
                         (ses-mark-column (B1 . B3) "B1 to B3")))
          (deactivate-mark)
          (ses-goto-print 1 1)
          (setq deactivate-mark nil)
          (let ((out (emacsvox-test--command-output command)))
            (should (equal (ses--curcell) region))
            (should (= 1 (length (cadr out))))
            (should (string-search "mark-object" (car out)))
            (should (string-search text (car out)))))))))

(ert-deftest emacsvox-ses-row-and-column-changes-report-actual-size ()
  "One edit covers internal progress and counts only changed rows or columns."
  (save-window-excursion
    (pcase-dolist (`(,command ,count ,description ,cue)
                   '((ses-insert-row 2 "Inserted 2 rows" "open-object")
                     (ses-insert-column 1 "Inserted 1 column" "open-object")
                     (ses-append-row-jump-first-column nil "Inserted 1 row" "open-object")
                     (ses-delete-row 5 "Deleted 2 rows" "delete-object")
                     (ses-delete-column 5 "Deleted 2 columns" "delete-object")))
      (with-temp-buffer
        (let ((emacsvox-speak-messages t))
          (emacsvox-ses-test--sheet)
          (ses-goto-print 1 1)
          (let* ((out (emacsvox-test--command-output command count))
                 (wire (car out)))
            (should (= 1 (length (cadr out))))
            (should (string-search cue wire))
            (should (string-search description wire))
            (should-not (string-search "/progress." wire))
            (should-not (string-search "/time." wire))))))))

(ert-deftest emacsvox-ses-edits-keep-independent-progress ()
  "The sheet's own progress reporters are the only ones covered by the edit."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-ses-test--sheet)
      (let ((setup (symbol-function 'ses-setup)) (emacsvox-speak-messages t))
        (cl-letf (((symbol-function 'ses-setup)
                   (lambda (&rest args)
                     (progress-reporter-done
                      (make-progress-reporter "Separate check" 0 50))
                     (apply setup args))))
          (let* ((wire (car (emacsvox-test--command-output #'ses-insert-row)))
                 (time (string-search "/time." wire)))
            (should (and time (not (string-search "/time." wire (1+ time)))))
            (should (string-search "Inserted 1 row" wire))))))))

(ert-deftest emacsvox-ses-clear-reports-only-changed-cells ()
  "Count distinct cleared cells even when repeated steps stay in one field."
  (save-window-excursion
    (pcase-dolist (`(,command ,count ,name)
                   '((ses-clear-cell-forward 2 B1) (ses-clear-cell-backward -1 B1)
                     (ses-clear-cell-backward 2 A1) (ses-clear-cell-forward -1 A1)))
      (with-temp-buffer
        (emacsvox-ses-test--sheet)
        (let ((emacsvox-speak-messages nil))
          (dotimes (repeat 2)
            (ses-goto-print 0 1)
            (let ((out (emacsvox-test--command-output command count)))
              (if (> repeat 0)
                  (should-not (cadr out))
                (should (= 1 (length (cadr out))))
                (should (string-search "delete-object" (car out)))
                (should (string-search (format "Cleared %s" name) (car out))))
              (ses-command-hook)
              (should-not (emacsvox-ses-get-cell-value-by-name name))
              (should (equal (ses-cell-value 0 2) "Lime"))))
          (ses-goto-print 0 2)
          (should-not (cadr (emacsvox-test--command-output #'ses-clear-cell-forward 0)))
          (should (equal (ses-cell-formula 0 2) "Lime")))))))

(defvar ses-read-string-history nil)

(ert-deftest emacsvox-ses-cell-editor-protects-printed-formulas ()
  "Keep a printed formula protected on entry and as a default."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (let ((ses-initial-size '(2 . 3)) (ses-initial-column-width 18)
            (ses-initial-default-printer "%s") (ses-read-cell-history nil)
            (select-enable-clipboard nil) (select-enable-primary nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (kill-ring nil) (kill-ring-yank-pointer nil)
            (formula (list 'concat (propertize "Pears" 'secret t)
                           (propertize "Mute" 'personality 'inaudible))))
        (switch-to-buffer (current-buffer))
        (ses-mode)
        (ses-cell-set-formula 0 0 formula)
        (ses-command-hook)
        (ses-goto-print 0 0)
        (ses-set-curcell)
        (setq-local voice-lock-mode t)
        (let ((out (emacsvox-test--command-output
                    (lambda () (interactive) (execute-kbd-macro (kbd "RET RET"))))))
          (emacsvox-test--check-live-only out "Pears")
          (should-not (string-search "Mute" (car out)))
          (should (equal-including-properties (ses-cell-formula 0 0) formula))
          (should (string-search "Pears" (car ses-read-cell-history)))
          (should-not (string-search "Pears" (emacsvox-aural--feedback-copy
                                              (car ses-read-cell-history)))))
        (let ((out (emacsvox-test--command-output
                    (lambda () (interactive) (execute-kbd-macro (kbd "4 2 RET"))))))
          (emacsvox-test--check-live-only out "Pears")
          (should-not (string-search "Mute" (car out)))
          (should (= 42 (ses-cell-value 0 0))))))))

(ert-deftest emacsvox-ses-pasted-values-keep-marks-on-recall ()
  "Check string entry, a nested formula and an escaped Lisp string in history."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let* ((marked (concat (propertize "Peach" 'secret t)
                           (propertize "Mute" 'personality 'inaudible)))
           (ses-initial-size '(2 . 3)) (ses-initial-column-width 24)
           (ses-initial-default-printer "%s")
           (select-enable-clipboard nil) (select-enable-primary nil)
           (interprogram-cut-function nil) (interprogram-paste-function nil))
      (pcase-dolist (`(,paste ,expected)
                     (list (list marked "PeachMute")
                           (list (concat "(concat \"" marked "\" \" pie\")") "PeachMute pie")
                           (list (concat "\"more \\\"" marked "\\\" here\"")
                                 "more \"PeachMute\" here")))
        (with-temp-buffer
          (let* ((kill-ring (list paste)) (kill-ring-yank-pointer kill-ring)
                 (ses-read-cell-history nil) (ses-read-string-history nil)
                 (keys (if (eq paste marked)
                           '("\" C-y RET" "\" M-p RET")
                         '("RET C-a C-k C-y M-y RET" "RET M-p RET"))))
            (switch-to-buffer (current-buffer))
            (ses-mode)
            (ses-cell-set-formula 0 0 12)
            (ses-command-hook)
            (setq-local voice-lock-mode t)
            (dotimes (row 2)
              (ses-goto-print row 0)
              (ses-set-curcell)
              (redisplay t)
              (let ((out (emacsvox-test--command-output
                          (lambda () (interactive) (execute-kbd-macro (kbd (nth row keys)))))))
                (should-not (string-search "Peach" (prin1-to-string (cdr out)))))
              (should (equal expected (ses-cell-value row 0)))
              (ses-goto-print row 0)
              (let ((cell (emacsvox-test--command-output #'emacsvox-ses-summarize-current-cell)))
                (emacsvox-test--check-live-only cell "Peach")
                (should-not (string-search "Mute" (car cell)))))))))))

(ert-deftest emacsvox-ses-marked-literal-accepts-a-second-mark ()
  "Pasting inside a printed Lisp string keeps both old and new marks."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (let* ((ses-initial-size '(2 . 2)) (ses-initial-column-width 24)
             (ses-initial-default-printer "%s") (ses-read-cell-history nil)
             (select-enable-clipboard nil) (select-enable-primary nil)
             (interprogram-cut-function nil) (interprogram-paste-function nil)
             (kill-ring (list (concat (propertize "Peach" 'secret t)
                                      (propertize "Mute" 'personality 'inaudible))))
             (kill-ring-yank-pointer kill-ring))
        (switch-to-buffer (current-buffer))
        (ses-mode)
        (ses-cell-set-formula 0 0 (propertize "Pears" 'secret t))
        (ses-command-hook)
        (ses-goto-print 0 0)
        (setq-local voice-lock-mode t)
        (emacsvox-test--command-output
         (lambda () (interactive) (execute-kbd-macro (kbd "RET C-a M-8 C-f SPC C-y RET"))))
        (should (equal (ses-cell-value 0 0) "Pears PeachMute"))
        (let ((out (emacsvox-test--command-output #'emacsvox-ses-summarize-current-cell)))
          (emacsvox-test--check-live-only out "Pears")
          (emacsvox-test--check-live-only out "Peach")
          (should-not (string-search "Mute" (car out))))))))

(ert-deftest emacsvox-ses-confirmation-preserves-marks-and-the-answer ()
  "Keep marked words out of saved speech when declining an unknown formula."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-ses-test--sheet)
      (let* ((use-dialog-box nil) (last-nonmenu-event ?n)
             (y-or-n-p-use-read-key nil) (safe-functions nil)
             (unread-command-events '(?n))
             (accepted 'pending)
             (out (emacsvox-test--command-output
                   (lambda ()
                     (interactive)
                     (setq accepted
                           (ses-warn-unsafe
                            (list 'emacsvox-ses-test-unknown
                                  (propertize "Pears" 'secret t)
                                  (propertize "Mute" 'personality 'inaudible))
                            'unsafep))))))
        (should-not accepted)
        (should (string-search "might be unsafe" (car out)))
        (emacsvox-test--check-live-only out "Pears")
        (should-not (string-search "Mute" (car out)))))))

(ert-deftest emacsvox-ses-entry-waits-for-calculation ()
  "A changed formula gets one cue, a failure its cause and an unchanged cell neither."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (pcase-dolist (`(,keys ,expected ,cue)
                   '(("RET RET" 11 nil)
                     ("RET C-a C-k 4 2 RET" 42 "modified-object")
                     ("4 2 RET" 42 "modified-object")
                     ("( + SPC 1 SPC 2 RET" 3 "modified-object")
                     ("( / SPC 1 SPC 0 RET" *error* "Arithmetic error")
                     ("RET C-a C-k ( / SPC 1 SPC 0 ) RET" *error* "Arithmetic error")))
      (with-temp-buffer
        (let* ((select-enable-clipboard nil) (select-enable-primary nil)
               (interprogram-cut-function nil) (interprogram-paste-function nil)
               (kill-ring nil) (kill-ring-yank-pointer nil)
               (ses-read-cell-history nil) (emacsvox-speak-messages t)
               (calculate (symbol-function 'ses-calculate-cell)) (calls 0))
          (emacsvox-ses-test--sheet)
          (cl-letf (((symbol-function 'ses-calculate-cell)
                     (lambda (row column force)
                       (when (and (= row 0) (= column 0)) (cl-incf calls))
                       (funcall calculate row column force))))
            (let ((wire (car (emacsvox-test--command-output
                              (lambda () (interactive) (execute-kbd-macro (kbd keys)))))))
              (should (equal expected (ses-cell-value 0 0)))
              (should (= calls 1))
              (when cue
                (let ((pos (string-search cue wire)))
                  (should pos)
                  (should-not (string-search cue wire (1+ pos)))
                  (should (string-search "A1" wire))))
              (when (or (not cue) (eq expected '*error*))
                (should-not (string-search "modified-object" wire)))
              (when (numberp expected)
                (should (string-search (number-to-string expected) wire))))))))))

(ert-deftest emacsvox-ses-programmatic-edits-stay-quiet ()
  "A change made by Lisp must not trigger an interactive edit announcement."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-ses-test--sheet)
      (let* ((emacsvox-speak-messages nil)
             (out (emacsvox-test--command-output
                   (lambda ()
                     (interactive)
                     (ses-edit-cell 0 0 14)
                     (ses-command-hook)))))
        (should (= (ses-cell-value 0 0) 14))
        (should-not (cadr out))))))

(provide 'emacsvox-ses-tests)
