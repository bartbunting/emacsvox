;;; emacsvox-ein-tests.el --- EIN advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
;; No server runs in these tests.  Keep EIN's shutdown hook from loading
;; Jupyter and probing the system for kernels when the test process exits.
(let ((kill-emacs-hook kill-emacs-hook))
  (dolist (feature
           '(ein ein-cell ein-classes ein-notebook ein-notebooklist
                 ein-pytools ein-traceback ein-worksheet))
    (require feature)))
(load (expand-file-name "../lisp/integrations/emacsvox-ein.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-ein-advice-is-current-and-direct ()
  "Current EIN targets use native advice directly."
  (dolist (entry emacsvox-ein--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-ein--removed-targets)
    (should-not (fboundp target))))

(defun emacsvox-ein-test--worksheet (check)
  "Run CHECK in a rendered local worksheet with no kernel connection."
  (let* ((events (ein:events-new))
         (spec (make-ein:$kernelspec :name "python3" :language "python"))
         (kernel (ein:kernel-new "local" "fruit.ipynb" spec "/" events))
         (sheet (ein:worksheet-new 4 (lambda () "fruit.ipynb") kernel events))
         (book (make-ein:$notebook
                :url-or-port "local" :notebook-path "fruit.ipynb"
                :worksheets (list sheet) :kernel kernel :nbformat 4
                :events events :kernelspec spec :notebook-name "fruit.ipynb"))
         (ein:kill-ring nil) (ein:kill-ring-yank-pointer nil)
         (emacsvox-speak-messages nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (ein:worksheet-class-bind-events events)
            (ein:notebook--worksheet-render book sheet)
            (switch-to-buffer (ein:worksheet-buffer sheet))
            (let* ((first (ein:worksheet-get-current-cell))
                   (second (ein:worksheet-insert-cell-below sheet 'markdown first t))
                   (third (ein:worksheet-insert-cell-below sheet 'code second t)))
              (ein:cell-set-text first "Apple = 1")
              (ein:cell-set-text second "Select Pears")
              (ein:cell-set-text third "Orange = 2")
              (ein:cell-goto second)
              (search-forward "Pears")
              (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
              (ein:cell-goto first)
              (funcall check sheet)))
        (when-let* ((buffer (ein:worksheet-buffer sheet)))
          (with-current-buffer buffer
            (set-buffer-modified-p nil)
            (let ((kill-buffer-query-functions nil))
              (kill-buffer buffer))))))))

(defun emacsvox-ein-test--key (keys &optional prefix)
  "Run the notebook command bound to KEYS with PREFIX and collect its speech."
  (let ((emacsvox-speak-messages t) (emacsvox-last-message nil) (inhibit-message nil))
    (emacsvox-test--command-output (lookup-key ein:notebook-mode-map (kbd keys)) prefix)))

(ert-deftest emacsvox-ein-cell-navigation-reports-real-moves-once ()
  "Preserve boundary messages and speak the cell selected by the key."
  (emacsvox-ein-test--worksheet
   (lambda (sheet)
     (dolist (key '("C-c C-p" "C-c <up>" "C-c C-m"))
       (let ((out (emacsvox-ein-test--key key)))
         (if noninteractive (should-not (cadr out))
           (should (string-search "No previous" (car out)))
           (should (= 1 (length (cadr out)))))))
     (let ((out (emacsvox-ein-test--key "C-c C-n")))
       (emacsvox-test--check-live-only out "Pears")
       (should (= (length (cadr out)) 1))
       (should (= 2 (length (split-string (car out) "^s$")))))
     (let ((out (emacsvox-ein-test--key "C-c <down>")))
       (should (string-search "Moved cell down" (car out)))
       (should (= (length (cadr out)) 1))
       (should (eq (ein:worksheet-get-current-cell)
                   (car (last (ein:worksheet-get-cells sheet))))))
     (dolist (key '("C-c C-n" "C-c <down>"))
       (let ((out (emacsvox-ein-test--key key)))
         (if noninteractive (should-not (cadr out))
           (should (string-search "No next" (car out)))
           (should (= 1 (length (cadr out)))))))
     (emacsvox-test--check-live-only (emacsvox-ein-test--key "C-c .") "Pears"))))

(ert-deftest emacsvox-ein-structural-keys-report-one-change ()
  "Exercise the key wrappers and their delegated worksheet commands together."
  (emacsvox-ein-test--worksheet
   (lambda (sheet)
     (pcase-dolist (`(,key ,size ,result)
                    '(("C-c C-b" 4 "empty code cell") ("C-c C-a" 5 "empty code cell")
                      ("C-c C-t" 5 "markdown cell") ("C-c C-u" 5 "raw cell")
                      ("C-c C-m" 4 "Apple") ("C-c C-k" 3 "empty code cell")))
       (let ((out (emacsvox-ein-test--key key)))
         (should (= (ein:worksheet-ncells sheet) size))
         (should (= 1 (length (cadr out))))
         (should (string-search result (car out))))))))

(ert-deftest emacsvox-ein-feedback-is-target-aware ()
  "Only interactive list moves that reach a new row read it."
  (with-temp-buffer
    (insert "First\nSecond")
    (goto-char 1)
    (let ((ems--interactive-fn-name 'ein:notebooklist-next-item))
      (ein:notebooklist-prev-item)
      (should (eq ems--interactive-fn-name 'ein:notebooklist-next-item)))
    (should-not (cadr (emacsvox-test--command-output 'ein:notebooklist-prev-item)))
    (let ((out (emacsvox-test--command-output 'ein:notebooklist-next-item)))
      (should (string-search "Second" (car out)))
      (should (= 1 (length (cadr out)))))
    (should-not (cadr (emacsvox-test--command-output 'ein:notebooklist-next-item)))))

(ert-deftest emacsvox-ein-traceback-reads-preview-or-selected-source ()
  "Read the source line in its own window, even on a repeated preview."
  (save-window-excursion
    (let* ((file (make-temp-file "ein-source" nil ".py" "def fruit():\n    return Pears\n"))
           (source (find-file-noselect file))
           (trace (ein:tb-new (generate-new-buffer-name "*Test traceback*")
                              (make-ein:$notebook :url-or-port 0)))
           (emacsvox-speak-messages nil))
      (unwind-protect
          (progn
            (with-current-buffer source
              (overlay-put (make-overlay 25 30) 'secret t))
            (ein:tb-popup trace (list (concat "\e[32m" file "\e[0m in fruit\n---> 2 Failed here\n")
                                      "Second frame\n"))
            (goto-char 1)
            (should-not (cadr (emacsvox-test--command-output 'ein:tb-prev-item)))
            (should (string-search "Second frame"
                                   (car (emacsvox-test--command-output 'ein:tb-next-item))))
            (goto-char 1)
            (dolist (prefix '(nil nil (4)))
              (let ((out (emacsvox-test--command-output
                          'ein:tb-jump-to-source-at-point-command prefix)))
                (should (eq (window-buffer) (if prefix source (ein:tb-get-buffer trace))))
                (should (= 14 (window-point (get-buffer-window source))))
                (emacsvox-test--check-live-only out "Pears")
                (should-not (string-search "ein-source" (car out)))
                (should (= 1 (length (cadr out)))))))
        (kill-buffer (ein:tb-get-buffer trace))
        (kill-buffer source)
        (delete-file file)))))

(ert-deftest emacsvox-ein-python-jump-leaves-speech-to-xref ()
  "Read one Xref destination and allow its last cue to play."
  (require 'emacsvox-xref)
  (save-window-excursion
    (with-temp-buffer
      (insert "A Pear tree.")
      (let* ((target (current-buffer))
             (item (xref-make "tree" (xref-make-buffer-location target 3)))
             (xref--history (xref--make-xref-history))
             (xref-history-storage #'xref-global-history)
             (xref-show-definitions-function #'xref-show-definitions-buffer)
             (emacsvox-speak-messages nil))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "Origin")
          (setq-local xref-backend-functions (list (lambda () 'fruit)))
          (cl-letf (((symbol-function 'xref--read-identifier) (lambda (_) "tree"))
                    ((symbol-function 'xref-backend-definitions) (lambda (&rest _) (list item))))
            (let ((out (emacsvox-test--command-output 'ein:pytools-jump-to-source-command '(4))))
              (should (eq (window-buffer) target))
              (should (< (string-search "tree" (car out)) (string-search "/select-object." (car out))))
              (should (= 1 (length (cadr out)))))
            (let ((out (emacsvox-test--command-output 'ein:pytools-jump-back-command)))
              (should (< (string-search "Origin" (car out)) (string-search "/large-movement." (car out))))
              (should (= 1 (length (cadr out)))))))))))

(ert-deftest emacsvox-ein-current-cell-uses-complete-input-bounds ()
  "Speaking a cell copies its complete input, not the suffix after point."
  (with-temp-buffer
    (insert "before\ncell body\nafter")
    (goto-char 13)
    (let ((cell 'cell)
          submission)
      (cl-letf
          (((symbol-function 'ein:worksheet-get-current-cell)
            (lambda (&rest _) cell))
           ((symbol-function 'ein:cell-input-pos-min)
            (lambda (_) 8))
           ((symbol-function 'ein:cell-input-pos-max)
            (lambda (_) 17))
           ((symbol-function 'ein:cell-type)
            (lambda (&rest _) "code"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox-ein-speak-current-cell))
      (should (equal (car submission) "cell body"))
      (should
       (equal
        (plist-get (cdr submission) :facts)
        '(:role notebook-cell :notebook-cell-kind code)))
      (should (eq (plist-get (cdr submission) :module) 'ein))
      (should (eq (plist-get (cdr submission) :occasion) 'inspection)))))

(ert-deftest emacsvox-ein-empty-cell-has-an-audible-label ()
  "An empty cell remains identifiable by type."
  (with-temp-buffer
    (let ((cell 'cell)
          submission)
      (cl-letf
          (((symbol-function 'ein:worksheet-get-current-cell)
            (lambda (&rest _) cell))
           ((symbol-function 'ein:cell-input-pos-min)
            (lambda (_) 1))
           ((symbol-function 'ein:cell-input-pos-max)
            (lambda (_) 1))
           ((symbol-function 'ein:cell-type)
            (lambda (&rest _) "markdown"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox-ein-speak-current-cell))
      (should (equal (car submission) "empty markdown cell"))
      (should
       (eq
        (plist-get (plist-get (cdr submission) :facts) :notebook-cell-kind)
        'markdown)))))

(ert-deftest emacsvox-ein-yank-cell-feedback-is-one-native-submission ()
  "Yanking a cell submits its content and structural change together."
  (let ((ems--interactive-fn-name 'ein:worksheet-yank-cell)
        submissions)
    (cl-letf
        (((symbol-function 'emacsvox-ein--submit-cell)
          (lambda (&rest arguments)
            (push arguments submissions))))
      (emacsvox--advice-ein:worksheet-yank-cell-after))
    (should
     (equal
      submissions
      '((yanked edit (object-changed)))))))

(ert-deftest emacsvox-ein-execution-follows-real-cell-submissions ()
  "Only a successful code request reports activity, once per command."
  (emacsvox-ein-test--worksheet
   (lambda (_sheet)
     (let ((start (point)) codes)
       (cl-letf (((symbol-function 'ein:kernel-live-p) (lambda (_) t))
                 ((symbol-function 'ein:websocket-send-shell-channel)
                  (lambda (_ msg)
                    (push (plist-get (plist-get msg :content) :code) codes))))
         (let ((out (emacsvox-ein-test--key "C-c C-c")))
           (should (equal codes '("Apple = 1")))
           (should (= (point) start))
           (should (= 1 (length (cadr out))))
           (should (string-search "Cell execution started" (car out)))
           (should-not (string-search "results" (car out))))
         (setq codes nil)
         (let ((out (emacsvox-test--command-output 'ein:worksheet-execute-all-cells)))
           (should (equal codes '("Orange = 2" "Apple = 1")))
           (should (= 1 (length (cadr out))))
           (should (string-search "Notebook execution started" (car out))))
         (setq codes nil)
         (emacsvox-ein-test--key "C-c C-n")
         (should-not (cadr (emacsvox-ein-test--key "C-c C-c")))
         (let ((out (emacsvox-ein-test--key "M-RET")))
           (should (string-search "Orange" (car out)))
           (should-not (string-search "execution" (car out))))
         (should-not codes)
         (cl-letf (((symbol-function 'ein:websocket-send-shell-channel)
                    (lambda (&rest _) (error "Connection lost"))))
           (let* ((debug-on-error nil)
                  (wire (car (emacsvox-ein-test--key "C-c C-c"))))
             (unless noninteractive (should (string-search "Connection lost" wire)))
             (should-not (string-search "execution started" wire)))))))))

(ert-deftest emacsvox-ein-reconnect-announces-only-the-first-request ()
  "Keep pending and cancelled work quiet, even if a callback runs later."
  (emacsvox-ein-test--worksheet
   (lambda (_sheet)
     (let (ready callbacks requests reports)
       (cl-letf (((symbol-function 'ein:kernel-live-p) (lambda (_) ready))
                 ((symbol-function 'ein:kernel-reconnect-session)
                  (lambda (kernel callback) (push (cons kernel callback) callbacks)))
                 ((symbol-function 'ein:websocket-send-shell-channel)
                  (lambda (_ msg) (push msg requests)))
                 ((symbol-function 'emacsvox-ein--submit-message)
                  (lambda (text facts) (push (cons text facts) reports))))
         (call-interactively 'ein:worksheet-execute-all-cells)
         (should (= 2 (length callbacks)))
         (should-not requests)
         (should-not reports)
         (setq ready t)
         (pcase-dolist (`(,kernel . ,callback) callbacks)
           (funcall callback kernel))
         (should (= 2 (length requests)))
         (should (equal reports
                        '(("Notebook execution started" :role code-operation
                           :events (operation-started)
                           :code-operation-kind ein:worksheet-execute-all-cells)))))))))

(ert-deftest emacsvox-ein-visible-output-changes ()
  "An output command can redraw the area without changing any results."
  (emacsvox-ein-test--worksheet
   (lambda (sheet)
     (dolist (key '("C-c C-e" "C-c C-l" "C-c C-S-l"))
       (should-not (cadr (emacsvox-ein-test--key key))))
     (dolist (cell (ein:worksheet-get-cells sheet))
       (when (ein:codecell-p cell)
         (ein:cell-append-output cell '(:output_type "stream" :stream "stdout" :text "Apple\n"))
         (ein:cell-set-input-prompt cell 3)))
     (pcase-dolist (`(,key ,prefix ,text)
                    '(("C-c C-e" nil "Hid cell output")
                      ("C-c C-e" nil "Showing cell output")
                      ("C-c C-v" (4) "Hid all cell output")
                      ("C-c C-v" (4) nil)
                      ("C-c C-v" nil "Showing all cell output")
                      ("C-c C-v" nil nil)
                      ("C-c C-l" (4) "Cleared cell output")
                      ("C-c C-l" nil nil)
                      ("C-c C-S-l" nil "Cleared all cell output")
                      ("C-c C-S-l" nil nil)))
       (let ((out (emacsvox-ein-test--key key prefix)))
         (if text
             (progn
               (should (string-search text (car out)))
               (should (= (length (cadr out)) 1)))
           (should-not (cadr out)))))
     (ein:cell-goto (cadr (ein:worksheet-get-cells sheet)))
     (let* ((debug-on-error nil)
            (out (emacsvox-ein-test--key "C-c C-l")))
       (should-not (string-search "Cleared" (car out)))
       (unless noninteractive (should (string-search "No cell" (car out))))))))

(ert-deftest emacsvox-ein-close-checks-that-the-notebook-closed ()
  "A failed save can return normally while leaving the notebook open."
  (emacsvox-ein-test--worksheet
   (lambda (_sheet)
     (let ((source (current-buffer))
           (ein:notebook--opened-map (make-hash-table :test 'equal))
           proceed)
       (cl-letf (((symbol-function 'ein:notebook-ask-save)
                  (lambda (_book callback)
                    (when proceed (funcall callback) t))))
         (should-not (cadr (emacsvox-ein-test--key "C-c C-#")))
         (should (buffer-live-p source))
         (setq proceed t)
         (let ((out (emacsvox-ein-test--key "C-c C-#")))
           (should-not (buffer-live-p source))
           (should (string-search "Notebook closed" (car out)))
           (should (= 1 (length (cadr out))))))))))

(ert-deftest emacsvox-ein-save-reports-started-operation ()
  "Notebook saves use in-progress semantics."
  (let ((ems--interactive-fn-name 'ein:notebook-save-notebook-command)
        submission)
    (cl-letf
        (((symbol-function 'emacsvox-ein--submit-message)
          (lambda (&rest arguments)
            (setq submission arguments))))
      (emacsvox--advice-ein:notebook-save-notebook-command-after))
    (should
     (equal
      submission
      '("Saving notebook"
        (:role code-operation :events (operation-started)
         :code-operation-kind ein:notebook-save-notebook-command))))))

(ert-deftest emacsvox-ein-cell-type-adapter-uses-native-policy ()
  "The retained tone adapter submits cell meaning without invoking SoX."
  (let (submission)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest arguments)
            (setq submission arguments))))
      (emacsvox-ein-sox-gen "raw"))
    (should
     (equal
      submission
      '(:facts (:role notebook-cell :notebook-cell-kind raw)
        :module ein :occasion inspection)))))

(ert-deftest emacsvox-ein-policy-covers-cell-and-operation-feedback ()
  "EIN semantics resolve to first-class tones and lifecycle cues."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (emacsvox-aural-enabled-feature-fragments nil)
        (emacsvox-aural--current-rules-cache
         (make-hash-table :test #'equal)))
    (dolist
        (case
         '(((:role notebook-cell :events (focus-entered)
             :notebook-cell-kind code)
            navigation notebook-cell-code large-movement)
           ((:role notebook-cell :events (visibility-changed)
             :visibility folded)
            state-change nil close-object)
           ((:role code-operation :events (operation-started)
             :code-operation-kind execute-cell)
            state-change nil progress)))
      (pcase-let* ((`(,facts ,occasion ,tone ,cue) case)
                   (plan
                    (emacsvox-aural-resolve-active
                     facts
                     (list
                      :module 'ein :mode 'fundamental-mode
                      :mode-lineage '(fundamental-mode)
                      :occasion occasion)))
                   (actions
                    (emacsvox-aural-render-plan-before plan)))
        (when tone
          (should
           (memq tone (mapcar #'emacsvox-aural-action-tone actions))))
        (should
         (memq cue (mapcar #'emacsvox-aural-action-cue actions)))))))

(ert-deftest emacsvox-ein-face-map-covers-current-interface ()
  "Every EIN face mapped to a voice exists in the installed package."
  (dolist (entry emacsvox-ein--face-voice-map)
    (should (facep (car entry)))))

(ert-deftest emacsvox-ein-modes-enable-native-context ()
  "Notebook mode owns context while enabled and restores Python on disable."
  (with-temp-buffer
    (emacsvox-ein-enable-aural-context)
    (should (eq emacsvox-aural-module 'ein)))
  (with-temp-buffer
    (python-mode)
    (let ((ein:notebook-mode t))
      (emacsvox-ein--update-notebook-aural-context)
      (should (eq emacsvox-aural-module 'ein)))
    (let ((ein:notebook-mode nil))
      (emacsvox-ein--update-notebook-aural-context)
      (should (eq emacsvox-aural-module 'python)))))

(provide 'emacsvox-ein-tests)
;;; emacsvox-ein-tests.el ends here
