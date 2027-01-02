;;; emacsvox-table-ui-tests.el --- Table browser tests -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:
(require 'cl-lib)
(require 'ert)
(let ((file (expand-file-name
             (if (equal (getenv "EMACSVOX_TABLE_UI_TEST_LOAD") "compiled")
                 "../lisp/core/tables/emacsvox-table-ui.elc" "../lisp/core/tables/emacsvox-table-ui.el")
             (file-name-directory (or load-file-name buffer-file-name)))))
  (load file nil nil t)
  (should (equal (file-truename file)
                 (file-truename (symbol-file 'emacsvox-table-ui--move 'defun)))))

(ert-deftest emacsvox-table-ui-csv-keeps-logical-fields ()
  "CSV quoting does not split cells or create rows from embedded newlines."
  (dolist (ending '("\n" "\r\n" ""))
    (with-temp-buffer
      (insert "Name,Note,Empty\r\nAlice,\"Hello, \"\"world\"\"\",\r\n"
              "Bob,\"First line\n\nSecond line\",\"\"" ending)
      (goto-char 4)
      (set-buffer-modified-p nil)
      (let ((text (buffer-string)) table
            (point (point)))
        (cl-letf (((symbol-function 'emacsvox-table-prepare-table-buffer)
                   (lambda (value buffer) (setq table value) (kill-buffer buffer)))
                  ((symbol-function 'emacsvox-icon) #'ignore))
          (emacsvox-table-view-csv-buffer))
        (should (equal (emacsvox-table-elements table)
                       [["Name" "Note" "Empty"]
                        ["Alice" "Hello, \"world\"" ""]
                        ["Bob" "First line\n\nSecond line" ""]]))
        (should (equal text (buffer-string)))
        (should (= point (point)))
        (should-not (buffer-modified-p))))))

(ert-deftest emacsvox-table-ui-csv-distinguishes-empty-fields-and-blank-records ()
  "Blank records are skipped; empty fields and quoted whitespace are data."
  (with-temp-buffer
    (insert "\n \t\r\n,,\n\"\",\" \"\n last ,field,\n")
    (should (equal (emacsvox-table-ui--csv-records)
                   [["" "" ""] ["" " "] [" last " "field" ""]]))))

(ert-deftest emacsvox-table-ui-csv-view-retains-multiline-cell-positions ()
  "The real browser navigates multiline CSV fields as single logical cells."
  (save-window-excursion
    (let ((source (generate-new-buffer " *csv-source-test*")) view)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-speak-mode-line) #'ignore)
                    ((symbol-function 'emacsvox-aural-submit) #'ignore)
                    ((symbol-function 'message) #'ignore))
            (with-current-buffer source
              (insert "Name,Note\nAlice,\"First\nSecond\"\nBob,Last\n")
              (set-buffer-modified-p nil))
            (emacsvox-table-view-csv-buffer source)
            (setq view (current-buffer))
            (should (derived-mode-p 'emacsvox-table-mode))
            (should buffer-read-only)
            (emacsvox-table-goto-cell emacsvox-table 1 1)
            (emacsvox-table-synchronize-display)
            (should (looking-at "First\nSecond"))
            (should (= 1 (get-text-property (point) 'row)))
            (emacsvox-table-next-row)
            (should (looking-at "Last"))
            (should (= 2 (get-text-property (point) 'row)))
            (should-not (with-current-buffer source (buffer-modified-p))))
        (when (buffer-live-p view) (kill-buffer view))
        (when (buffer-live-p source) (kill-buffer source))))))

(ert-deftest emacsvox-table-ui-csv-keeps-speech-marks-on-decoded-fields ()
  "Keep explicit voices and marks, using the visibility of the CSV view."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let ((source (generate-new-buffer " *csv-speech*")) view
          (kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil))
      (unwind-protect
          (progn
            (with-current-buffer source
              (insert "Key,Name\r\nRed,\""
                      (propertize "Apple" 'personality 'voice-animate)
                      ", \"" (propertize "\"" 'secret t) "Berries\"\"\n"
                      (propertize "Plum" 'personality 'inaudible) " "
                      (propertize "Oranges" 'invisible t) "\"\r\n")
              (search-backward "Berries")
              (overlay-put (make-overlay (point) (match-end 0)) 'secret t))
            (cl-letf (((symbol-function 'emacsvox-aural-submit) #'ignore))
              (emacsvox-table-view-csv-buffer source))
            (setq view (current-buffer))
            (emacsvox-table-goto-cell emacsvox-table 1 1)
            (emacsvox-table-synchronize-display)
            (let* ((voice-lock-mode t)
                   (out (emacsvox-test--command-output
                         'emacsvox-table-reader-speak-cell)))
              (emacsvox-test--check-live-only out "Berries")
              (should (string-search "Oranges" (car out)))
              (should-not (string-search "Plum" (car out))))
            (emacsvox-test--command-output 'emacsvox-table-reader-copy-cell)
            (let ((text (car kill-ring)))
              (should (equal text "Apple, \"Berries\"\nPlum Oranges"))
              (should (eq (get-text-property 0 'personality text) 'voice-animate))
              (should (get-text-property 7 'emacsvox-aural--password-source text))
              (should (eq (get-text-property (string-search "Plum" text)
                                             'personality text)
                          'inaudible))))
        (when (buffer-live-p view) (kill-buffer view))
        (when (buffer-live-p source) (kill-buffer source))))))

(ert-deftest emacsvox-table-ui-csv-rejects-empty-and-malformed-input ()
  "Invalid input reports a user error before creating or replacing a view."
  (dolist (text '("" " \n\t\r\n" "a,\"unfinished" "a,\"closed\"extra\n"
                  "a,unquoted\"quote\n"))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (let ((point (point)) displayed)
        (cl-letf (((symbol-function 'emacsvox-table-prepare-table-buffer)
                   (lambda (&rest _) (setq displayed t))))
          (should-error (emacsvox-table-view-csv-buffer) :type 'user-error))
        (should-not displayed)
        (should (equal text (buffer-string)))
        (should (= point (point)))))))

(ert-deftest emacsvox-table-ui-csv-preserves-unrelated-scratch ()
  "Browsing CSV never borrows or kills a user's named scratch buffer."
  (let* ((existing (get-buffer "*csv-scratch*"))
         (scratch (or existing (get-buffer-create "*csv-scratch*")))
         (before (with-current-buffer scratch (buffer-string))))
    (unwind-protect
        (with-temp-buffer
          (insert "Name,Value\nAlice,one\n")
          (cl-letf (((symbol-function 'emacsvox-table-prepare-table-buffer)
                     (lambda (_ buffer) (kill-buffer buffer)))
                    ((symbol-function 'emacsvox-icon) #'ignore))
            (emacsvox-table-view-csv-buffer))
          (should (buffer-live-p scratch))
          (should (equal before (with-current-buffer scratch (buffer-string)))))
      (unless existing
        (when (buffer-live-p scratch) (kill-buffer scratch))))))

(ert-deftest emacsvox-table-ui-csv-file-preserves-open-unsaved-source ()
  "Opening a CSV view preserves an already visited file and its unsaved edits."
  (let ((file (make-temp-file "emacsvox-csv-" nil ".txt" "Name,Value\nAlice,old\n"))
        source table)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (with-current-buffer source
            (goto-char (point-max)) (insert "Bob,new\n"))
          (cl-letf (((symbol-function 'emacsvox-table-prepare-table-buffer)
                     (lambda (value buffer) (setq table value) (kill-buffer buffer)))
                    ((symbol-function 'emacsvox-icon) #'ignore))
            (emacsvox-table-find-csv-file file))
          (should (buffer-live-p source))
          (should (with-current-buffer source (buffer-modified-p)))
          (should (equal (emacsvox-table-elements table)
                         [["Name" "Value"] ["Alice" "old"] ["Bob" "new"]]))
          (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                         "Name,Value\nAlice,old\n")))
      (when (buffer-live-p source)
        (with-current-buffer source (set-buffer-modified-p nil))
        (kill-buffer source))
      (delete-file file))))

(defmacro emacsvox-table-ui-test--with-view (data &rest body)
  "Browse DATA and run BODY with native submissions captured in `spoken'."
  (declare (indent 1) (debug t))
  `(save-window-excursion
     (let ((view (generate-new-buffer " *table-browser-test*"))
           (emacsvox-table-reader-titles '(column))
           (emacsvox-table-reader-data-position 'first)
           (kill-ring nil) (kill-ring-yank-pointer nil) spoken)
       (unwind-protect
           (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                     ((symbol-function 'emacsvox-speak-mode-line) #'ignore)
                     ((symbol-function 'message) #'ignore)
                     ((symbol-function 'emacsvox-aural-submit)
                      (lambda (text &rest args) (push (cons text args) spoken))))
             (emacsvox-table-prepare-table-buffer
              (emacsvox-table-make-table ,data) view)
             ,@body)
         (when (buffer-live-p view) (kill-buffer view))))))

(defmacro emacsvox-table-ui-test--with-marked-cell (&rest body)
  "Run BODY at a cell with a voice, a mute, a marked overlay and a fold."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (require 'emacsvox-test-speech)
     (let ((view (generate-new-buffer " *table-display-test*"))
           (emacsvox-folded-content-feedback 'automatic)
           (emacsvox-table-reader-titles '(column))
           (kill-ring nil) (kill-ring-yank-pointer nil)
           (interprogram-cut-function nil) (interprogram-paste-function nil))
       (unwind-protect
           (progn
             (cl-letf (((symbol-function 'emacsvox-aural-submit) #'ignore))
               (emacsvox-table-prepare-table-buffer
                (emacsvox-table-make-table
                 [["Key" "Name"] ["Red" "Apple Berries\nPlum Oranges"]])
                view)
               (execute-kbd-macro (kbd "<down> TAB")))
             (should (looking-at "Apple"))
             (with-silent-modifications
               (save-excursion
                 (search-forward "Apple")
                 (put-text-property (match-beginning 0) (point)
                                    'personality 'voice-animate)
                 (search-forward "Berries")
                 (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
                 (search-forward "Plum")
                 (put-text-property (match-beginning 0) (point)
                                    'personality 'inaudible)
                 (search-forward "Oranges")
                 (overlay-put (make-overlay (match-beginning 0) (point)) 'invisible t)))
             ,@body)
         (when (buffer-live-p view) (kill-buffer view))))))

(ert-deftest emacsvox-table-ui-reads-the-current-display-properties ()
  "Use live folds, explicit voices and redaction in a displayed table."
  (emacsvox-table-ui-test--with-marked-cell
    (dolist (cmd '(emacsvox-table-reader-speak-cell
                   emacsvox-table-reader-speak-row
                   emacsvox-table-reader-speak-column))
      (let ((out (emacsvox-test--command-output cmd)))
        (emacsvox-test--check-live-only out "Berries")
        (should (string-search "Apple" (car out)))
        (should-not (string-match-p "Plum\\|Oranges" (car out)))
        (should (= 2 (length (split-string (car out) "/ellipses\\." nil))))))
    (dolist (cmd '(emacsvox-table-speak-row-header-and-element
                   emacsvox-table-speak-both-headers-and-element))
      (let ((out (emacsvox-test--command-output cmd)))
        (emacsvox-test--check-live-only out "Berries")
        (should-not (string-match-p "Plum\\|Oranges" (car out)))))
    (emacsvox-test--command-output 'emacsvox-table-reader-copy-cell)
    (let ((value (car kill-ring)))
      (should (equal value "Apple Berries\nPlum Oranges"))
      (should (eq (get-text-property 0 'personality value) 'voice-animate))
      (should (eq (get-text-property 14 'personality value) 'inaudible))
      (should (get-text-property 6 'emacsvox-aural--password-source value)))
    (save-restriction
      (narrow-to-region (point) (+ (point) 5))
      (let ((wire (car (emacsvox-test--command-output
                        'emacsvox-table-reader-speak-cell))))
        (should (string-search "Apple" wire))
        (should-not (string-match-p "Berries\\|Name" wire)))
      (emacsvox-test--command-output 'emacsvox-table-reader-copy-cell)
      (should (equal (car kill-ring) "Apple Berries\nPlum Oranges"))
      (should (buffer-narrowed-p)))
    (overlay-put (make-overlay (point) (1- (point-max))) 'invisible t)
    (let* ((emacsvox-folded-content-feedback 'speech)
           (wire (car (emacsvox-test--command-output
                       'emacsvox-table-reader-speak-cell))))
      (should (string-search "Hidden text" wire))
      (should-not (string-search "/ellipses." wire)))))

(ert-deftest emacsvox-table-ui-echo-reviews-preserve-visible-marks ()
  "The echo area shows the value even if its original had a folded span."
  (skip-unless (display-graphic-p))
  (emacsvox-table-ui-test--with-marked-cell
    (setq emacsvox-table-speak-row-filter '(1)
          emacsvox-table-speak-column-filter '(1))
    (dolist (cmd '(emacsvox-table-speak-current-element
                   emacsvox-table-speak-column-header-and-element
                   emacsvox-table-speak-row-filtered
                   emacsvox-table-speak-column-filtered))
      (let* ((emacsvox-speak-messages t)
             (emacsvox-last-message nil)
             (out (emacsvox-test--command-output cmd)))
        (emacsvox-test--check-live-only out "Berries")
        (should (string-search "Oranges" (car out)))
        (should-not (string-search "Plum" (car out)))))))

(ert-deftest emacsvox-table-ui-shared-navigation-and-boundaries ()
  "Real keys read logical rows/cells once, including multiline and blank data."
  (emacsvox-table-ui-test--with-view
      [["Name" "Note"] ["Alice" "First\nSecond"] ["Bob" ""]]
    (let ((text (buffer-string)))
      (dolist (step '(("<down>" "Alice, Name. First\nSecond, Note." 1 0)
                       ("C-M-<right>" "First\nSecond, Note." 1 1)
                       ("C-M-<down>" "Bob, Name. blank, Note." 2 1)
                       ("<down>" "Bottom of table." 2 1)
                       ("C-M-<right>" "Right edge of table." 2 1)
                       ("C-M-<up>" "Alice, Name. First\nSecond, Note." 1 1)
                       ("C-M-<left>" "Alice, Name." 1 0)
                       ("<up>" "Header row. Name. Note." 0 0)
                       ("<up>" "Top of table." 0 0)
                       ("C-u 9 C-M-<down>" "Bob, Name. blank, Note." 2 0)
                       ("C-M-<down>" "Bottom of table." 2 0)
                       ("C-u 9 C-M-<up>" "Header row. Name. Note." 0 0)
                       ("C-M-<up>" "Top of table." 0 0)))
        (setq spoken nil)
        (execute-kbd-macro (kbd (car step)))
        (should (= 1 (length spoken)))
        (should (equal (caar spoken) (nth 1 step)))
        (should (= (emacsvox-table-current-row emacsvox-table) (nth 2 step)))
        (should (= (emacsvox-table-current-column emacsvox-table) (nth 3 step)))
        (should (eq (plist-get (cdar spoken) :lane) 'main))
        (should (eq (plist-get (cdar spoken) :occasion) 'navigation)))
      (should (equal text (buffer-string))))))

(ert-deftest emacsvox-table-ui-blank-column-and-cell ()
  "Read a blank heading and value as one word with the blank-cell cue."
  (emacsvox-table-ui-test--with-view [["Name" ""] ["Alice" ""]]
    (emacsvox-table-goto-cell emacsvox-table 1 1)
    (setq spoken nil)
    (call-interactively #'emacsvox-table-speak-column-header-and-element)
    (should (equal (mapcar #'car spoken) '("blank")))
    (should (eq (plist-get (cdar spoken) :lane) 'main))
    (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                           (plist-get (cdar spoken) :compatibility-actions))
                   '(table-blank)))))

(ert-deftest emacsvox-table-ui-character-motion-keeps-model-current ()
  "Character movement across delimiters and embedded newlines tracks the cell."
  (emacsvox-table-ui-test--with-view [["Name" "Note"] ["Alice" "First\nSecond"]]
    (execute-kbd-macro (kbd "<down>"))
    (execute-kbd-macro (kbd "C-u 6 <right>"))
    (should (looking-at "First"))
    (should (= 1 (emacsvox-table-current-column emacsvox-table)))
    (execute-kbd-macro (kbd "C-u 6 C-f"))
    (should (looking-at "Second"))
    (should (= 1 (emacsvox-table-current-row emacsvox-table)))
    (execute-kbd-macro (kbd "w"))
    (should (equal (car kill-ring) "First\nSecond"))
    (goto-char (point-max))
    (execute-kbd-macro (kbd "w"))
    (should (equal (car kill-ring) "First\nSecond"))
    (goto-char (point-min))
    (execute-kbd-macro (kbd "TAB"))
    (should (looking-at "Note"))
    (execute-kbd-macro (kbd "<backtab>"))
    (should (looking-at "Name"))))

(ert-deftest emacsvox-table-ui-inspection-copy-and-preferences ()
  "Shared inspection, copying, and local title preferences use complete data."
  (emacsvox-table-ui-test--with-view
      [["Name" "Note"] ["Alice" "First\nSecond"] ["Bob" ""]]
    (emacsvox-table-ui-next-row)
    (emacsvox-table-ui-next-column)
    (dolist (step '(("r" "Alice, Name. First\nSecond, Note.")
                     ("c" "Note. First\nSecond. blank.")
                     ("." "Data row 1 of 2, column 2 of 2.")
                     ("=" "Table, 2 data rows, 2 columns.")
                     ("RET" "First\nSecond, Note.")))
      (setq spoken nil)
      (execute-kbd-macro (kbd (car step)))
      (should (= 1 (length spoken)))
      (should (equal (caar spoken) (cadr step))))
    (dolist (step '(("k k" "First\nSecond")
                     ("k r" "Alice\tFirst\nSecond")
                     ("k c" "Note\nFirst\nSecond\n")))
      (execute-kbd-macro (kbd (car step)))
      (should (equal (car kill-ring) (cadr step))))
    (let ((emacsvox-table-clipboard nil))
      (execute-kbd-macro "K")
      (should (eq emacsvox-table-clipboard emacsvox-table)))
    (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?o)))
      (execute-kbd-macro "a"))
    (execute-kbd-macro (kbd "SPC"))
    (should (equal (caar spoken) "Note, First\nSecond."))
    (should (local-variable-p 'emacsvox-table-reader-data-position))
    (with-temp-buffer
      (should (eq emacsvox-table-reader-data-position 'first)))))

(ert-deftest emacsvox-table-ui-old-local-bindings-removed-prefix-preserved ()
  "The browser replaces its old controls without changing speech-prefix keys."
  (emacsvox-table-ui-test--with-view [["Name" "Note"] ["Alice" "Text"]]
    (dolist (key '("b" "n" "p" "A" "B" "E" "T"))
      (should-not (lookup-key emacsvox-table-mode-map (kbd key))))
    (should (eq (key-binding (kbd "C-f")) 'forward-char))
    (should (eq (key-binding (kbd "<left>")) 'left-char))
    (should (eq (lookup-key emacsvox-table-submap "r")
                'emacsvox-table-speak-row-header-and-element))
    (should (eq (lookup-key emacsvox-table-submap "k")
                'emacsvox-table-copy-to-clipboard))
    (should (eq (key-binding "q") 'quit-window))
    (should-not emacsvox-table-reader-mode)))

(ert-deftest emacsvox-table-ui-element-copies-preserve-values ()
  "Preserve surrounding spaces, marked text and numeric registers."
  (emacsvox-table-ui-test--with-view [["Key" "Count"] [" Red Pear " 112]]
    (let ((interprogram-cut-function nil) (interprogram-paste-function nil)
          (register-alist nil))
      (emacsvox-table-ui-next-row)
      (save-excursion
        (search-forward "Pear")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
      (emacsvox-table-copy-current-element-to-register ?r)
      (emacsvox-table-copy-current-element-to-kill-ring)
      (dolist (text (list (get-register ?r) (car kill-ring)))
        (should (equal text " Red Pear "))
        (should (get-text-property 5 'emacsvox-aural--password-source text)))
      (emacsvox-table-ui-next-column)
      (emacsvox-table-copy-current-element-to-register ?n)
      (should (equal (get-register ?n) 112))
      (call-interactively #'emacsvox-table-copy-current-element-to-kill-ring)
      (should (equal (car kill-ring) "112"))
      (emacsvox-table-ui-previous-column)
      (let ((noninteractive nil)
            (kill-transform-function (lambda (_) nil)))
        (setq spoken nil)
        (call-interactively #'emacsvox-table-copy-current-element-to-kill-ring)
        (should (equal (car kill-ring) "112"))
        (should (equal (mapcar #'car spoken) '("Nothing copied")))
        (should-not (plist-get (cdar spoken) :compatibility-actions))))))

(ert-deftest emacsvox-table-ui-percent-values-are-literal ()
  "Direct and filtered reviews display percent signs without formatting."
  (emacsvox-table-ui-test--with-view
      [["Name" "Rate"] ["Apple" "10% gain, 50%%"]]
    (emacsvox-table-ui-next-row)
    (emacsvox-table-ui-next-column)
    (setq emacsvox-table-speak-row-filter '(1)
          emacsvox-table-speak-column-filter '(1))
    (cl-letf (((symbol-function 'message) #'format))
      (dolist (command '(emacsvox-table-speak-row-filtered
                         emacsvox-table-speak-column-filtered
                         emacsvox-table-speak-current-element
                         emacsvox-table-speak-column-header-and-element))
        (should (string-search "10% gain, 50%%" (call-interactively command)))))))

(ert-deftest emacsvox-table-ui-sorting-and-pasting-keep-marks ()
  "Keep live marks with their own cells in a new table or pasted text."
  (emacsvox-table-ui-test--with-view
      (vector ["Name" "Value"]
              (vector "Red" (concat "Apple Berries" (propertize "!" 'invisible t)))
              ["Blue" "Apple Berries!"])
    (let ((emacsvox-table-clipboard nil)
          (sorted (generate-new-buffer " *table-order*")))
      (unwind-protect
          (progn
            (emacsvox-table-ui-next-row)
            (save-excursion
              (search-forward "Apple")
              (with-silent-modifications
                (put-text-property (match-beginning 0) (point) 'personality 'inaudible))
              (search-forward "Berries")
              (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
            (emacsvox-table-copy-to-clipboard)
            (with-temp-buffer
              (emacsvox-table-paste-from-clipboard)
              (goto-char (point-min))
              (search-forward "Apple")
              (should (eq (get-text-property (match-beginning 0) 'personality)
                          'inaudible))
              (search-forward "Berries")
              (should (get-text-property (match-beginning 0)
                                         'emacsvox-aural--password-source))
              (search-forward "Berries")
              (should-not (get-text-property (match-beginning 0)
                                             'emacsvox-aural--password-source)))
            (cl-letf (((symbol-function 'emacsvox-table-ui--display)
                       (lambda (table &rest _)
                         (emacsvox-table-prepare-table-buffer table sorted))))
              (emacsvox-table-sort-on-current-column))
            (let ((first (emacsvox-table-this-element emacsvox-table 1 1))
                  (last (emacsvox-table-this-element emacsvox-table 2 1)))
              (should (equal first last))
              (should (get-text-property 13 'invisible last))
              (should-not (get-text-property 6 'emacsvox-aural--password-source first))
              (should (get-text-property 6 'emacsvox-aural--password-source last))
              (should (eq (get-text-property 0 'personality last) 'inaudible))))
        (when (buffer-live-p sorted) (kill-buffer sorted))))))

(ert-deftest emacsvox-table-ui-search-filters-and-sort-after-motion ()
  "Retained tools use the current cell after character motion and re-rendering."
  (emacsvox-table-ui-test--with-view
      [["Name" "Number"] ["Bob" "2"] ["Alice" "1"]]
    (execute-kbd-macro (kbd "<down> C-u 4 <right>"))
    (should (= 1 (emacsvox-table-current-column emacsvox-table)))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "1")))
      (execute-kbd-macro "C"))
    (should (= 2 (emacsvox-table-current-row emacsvox-table)))
    (should (looking-at "1"))
    (let (filtered)
      (setq emacsvox-table-speak-row-filter '(0 "value" 1)
            emacsvox-table-speak-column-filter '(1 2))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq filtered (apply #'format fmt args)))))
        (execute-kbd-macro "f")
        (should (string-match-p "Alice.*value.*1" filtered))
        (execute-kbd-macro "g")
        (should (string-match-p "2.*1" filtered))))
    (setq-local emacsvox-table-reader-data-position 'last)
    (let ((sorted (generate-new-buffer " *sorted-table-test*")))
      (unwind-protect
          (cl-letf (((symbol-function 'get-buffer-create) (lambda (_) sorted)))
            (execute-kbd-macro "#")
            (should (eq (current-buffer) sorted))
            (should (looking-at "1"))
            (should (equal (plist-get (emacsvox-table-ui--snapshot) :row-title)
                           "Alice"))
            (execute-kbd-macro (kbd "<down>"))
            (should (equal (caar spoken) "Name, Bob. Number, 2."))
            (should (equal emacsvox-table-speak-row-filter '(0 "value" 1)))
            (should (equal emacsvox-table-speak-column-filter '(1 2))))
        (when (buffer-live-p sorted) (kill-buffer sorted))))))

(ert-deftest emacsvox-table-ui-native-plans ()
  "Browser submissions resolve with native policy and a foreground lane."
  (emacsvox-table-ui-test--with-view [["Name" "Note"] ["Alice" ""]]
    (execute-kbd-macro (kbd "<down> TAB SPC r c . = k r a c"))
    (dolist (submission spoken)
      (let* ((args (cdr submission))
             (facts (plist-get args :facts))
             (context (list :module 'table-ui :occasion (plist-get args :occasion)
                            :mode major-mode
                            :mode-lineage (list major-mode)))
             (plan (emacsvox-aural-resolve-active facts context)))
        (should (eq (plist-get args :module) 'table-ui))
        (should (emacsvox-aural-content-style-speak
                 (emacsvox-aural-render-plan-content plan)))
        (should (emacsvox-aural-compile-plan plan facts context))))))

(ert-deftest emacsvox-table-ui-graphical-multiline-navigation ()
  "A displayed wrapped multiline cell remains one logical cell and row."
  (skip-unless (display-graphic-p))
  (emacsvox-table-ui-test--with-view
      (vector ["Name" "Note"]
              (vector "Alice" (concat (make-string 200 ?x) "\nSecond line"))
              ["Bob" "Last"])
    (setq truncate-lines nil)
    (execute-kbd-macro (kbd "<down> TAB"))
    (set-window-hscroll nil 0)
    (redisplay t)
    (let ((start (point)))
      (vertical-motion 1)
      (should (> (point) start))
      (should (< (point) (+ start 200)))
      (execute-kbd-macro (kbd "w"))
      (should (equal (car kill-ring) (concat (make-string 200 ?x) "\nSecond line")))
      (execute-kbd-macro (kbd "<down>"))
      (should (looking-at "Last"))
      (should (equal (caar spoken) "Bob, Name. Last, Note."))
      (execute-kbd-macro (kbd "<up>"))
      (should (= start (point))))))

(ert-deftest emacsvox-table-ui-tab-file-preserves-open-source-and-point ()
  (let* ((file (make-temp-file "emacsvox-table-" nil ".tab" "[[\"saved\"]]"))
         (view-name (format "*%s*" (file-name-nondirectory file)))
         (source (find-file-noselect file)))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer source
            (erase-buffer)
            (insert "[[\"edited\"]]")
            (narrow-to-region 3 (point-max)))
          (let ((position (with-current-buffer source (point))))
            (emacsvox-table-find-file file)
            (should (equal (emacsvox-table-current-element emacsvox-table) "edited"))
            (with-current-buffer source
              (should (and (= position (point)) (buffer-narrowed-p) (buffer-modified-p)))
              (set-buffer-modified-p nil)))
          (kill-buffer source)
          (emacsvox-table-find-file file)
          (should (equal (emacsvox-table-current-element emacsvox-table) "saved"))
          (should-not (find-buffer-visiting file))
          (kill-buffer (get-buffer view-name))
          (with-temp-file file (insert "[["))
          (should-error (emacsvox-table-find-file file))
          (should-not (get-buffer view-name))
          (should-not (find-buffer-visiting file)))
      (when (buffer-live-p source)
        (with-current-buffer source (set-buffer-modified-p nil))
        (kill-buffer source))
      (when (get-buffer view-name) (kill-buffer view-name))
      (delete-file file))))

(ert-deftest emacsvox-table-ui-jump-rejects-invalid-coordinates-in-place ()
  (emacsvox-table-ui-test--with-view [["Name" "Age"] ["Alice" "42"]]
    (funcall (key-binding "j") 1 1)
    (let ((position (point)) (feedback spoken))
      (dolist (target '((-1 0) (0 -1) (2 0) (0 2) (1.5 0)))
        (should-error (apply (key-binding "j") target) :type 'user-error)
        (should (and (= position (point)) (eq feedback spoken)
                     (= 1 (emacsvox-table-current-row emacsvox-table))
                     (= 1 (emacsvox-table-current-column emacsvox-table))))))))

(ert-deftest emacsvox-table-ui-sort-includes-first-headerless-row-and-blank-cells ()
  (emacsvox-table-ui-test--with-view [["Zulu" "3"] ["Alpha" ""] ["Beta" "1"]]
    (setf (emacsvox-table-column-header emacsvox-table) nil)
    (let ((view (generate-new-buffer " *headerless-sort*")))
      (unwind-protect
          (cl-letf (((symbol-function 'get-buffer-create) (lambda (_) view)))
            (execute-kbd-macro "#")
            (should (looking-at "Alpha"))
            (should-not (plist-get (emacsvox-table-ui--snapshot) :column-titles-p))
            (should (equal '(("Alpha" "") ("Beta" "1") ("Zulu" "3"))
                           (plist-get (emacsvox-table-ui--snapshot) :rows)))
            (execute-kbd-macro (kbd "TAB #"))
            (should (= 3 (emacsvox-table-num-rows emacsvox-table)))
            (should (member '("Alpha" "") (plist-get (emacsvox-table-ui--snapshot) :rows))))
        (when (buffer-live-p view) (kill-buffer view))))))

(ert-deftest emacsvox-table-ui-settings-respect-open-buffers ()
  "Grid and table filter saves leave edited buffers and files intact."
  (require 'emacsvox-gridtext)
  (require 'emacsvox-test-speech)
  (dolist (case '((emacsvox-gridtext-table
                   emacsvox-gridtext-save emacsvox-gridtext-load)
                  (emacsvox-table-ui-filter-table
                   emacsvox-table-ui-filter-save emacsvox-table-ui-filter-load)))
    (pcase-let* ((`(,variable ,save ,restore) case)
                 (settings (make-hash-table :test 'equal))
                 (file (make-temp-file "grid-" nil ".txt" ";; Original\n"))
                 (editor (find-file-noselect file))
                 (key "Red \"apples\""))
      (unwind-protect
          (cl-progv (list variable) (list settings)
            (puthash key '(4 9) settings)
            (with-current-buffer editor (insert ";; Draft\n"))
            (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) file)))
              (let ((emacsvox-speak-messages t)
                    (emacsvox-last-message nil))
                (let ((wire (car (emacsvox-test--command-output save))))
                  (when (display-graphic-p)
                    (should (string-search "has unsaved edits" wire))
                    (should-not (string-search "Draft" wire))))))
            (should (buffer-live-p editor))
            (with-temp-buffer
              (insert-file-contents file)
              (should (equal (buffer-string) ";; Original\n")))
            (with-current-buffer editor
              (should (buffer-modified-p))
              (should (equal (buffer-string) ";; Draft\n;; Original\n"))
              (save-buffer))
            (funcall save file)
            (should (buffer-live-p editor))
            (should-not (buffer-modified-p editor))
            (with-temp-buffer
              (insert-file-contents file)
              (should (eq t (alist-get 'lexical-binding
                                       (hack-local-variables-prop-line)))))
            (clrhash settings)
            (puthash "Other" '(6) settings)
            (funcall restore file)
            (should (equal (gethash key settings) '(4 9)))
            (should (equal (gethash "Other" settings) '(6))))
        (when (buffer-live-p editor)
          (with-current-buffer editor (set-buffer-modified-p nil))
          (kill-buffer editor))
        (delete-file file)))))

(ert-deftest emacsvox-table-ui-refreshes-only-untouched-results ()
  "Leave drafts, edited results and partially visible tables intact."
  (save-window-excursion
    (with-temp-buffer
      (let* ((source (current-buffer))
             (name (format "*%s-table*" (buffer-name)))
             (draft (generate-new-buffer name))
             (tables (list draft)))
        (insert "Name,Fruit\nTree,Apple\n")
        (with-current-buffer draft (insert "Draft"))
        (unwind-protect
            (cl-labels ((open-view ()
                          (switch-to-buffer source)
                          (emacsvox-table-view-csv-buffer)
                          (should (eq major-mode 'emacsvox-table-mode))
                          (cl-pushnew (current-buffer) tables)
                          (current-buffer)))
              (should (equal (buffer-name draft) name))
              (should-not (eq (open-view) draft))
              (with-current-buffer draft
                (should (buffer-modified-p))
                (should (equal "Draft" (buffer-string)))
                (rename-buffer (generate-new-buffer-name " *table-draft*")))
              (let ((first (open-view)))
                (with-current-buffer source
                  (goto-char (point-max))
                  (insert "Orchard,Pear\n"))
                (should (eq first (open-view)))
                (should (string-search "Pear" (buffer-string)))
                (narrow-to-region 1 5)
                (should-not (eq first (open-view)))
                (with-current-buffer first
                  (should (buffer-narrowed-p))
                  (widen)
                  (let ((inhibit-read-only t))
                    (goto-char 1)
                    (insert "Edit"))
                  (set-buffer-modified-p nil))
                (should-not (eq first (open-view)))
                (with-current-buffer first
                  (should (string-prefix-p "Edit" (buffer-string))))))
          (mapc #'kill-buffer tables))))))

(ert-deftest emacsvox-table-ui-gridtext-startup ()
  "Check the three prefix commands before loading the implementation."
  (require 'emacsvox-optional-module-test-utils)
  (emacsvox-optional-module-test-load
   "emacsvox-loaddefs.el" '(require 'emacsvox-preamble)
   '(progn
      (dolist (pair '(("C-e # a" . emacsvox-gridtext-apply)
                      ("C-e # s" . emacsvox-gridtext-save)
                      ("C-e # l" . emacsvox-gridtext-load)))
        (let ((binding (key-binding (kbd (car pair)))))
          (unless (and (eq binding (cdr pair)) (commandp binding))
            (error "Missing Gridtext binding %s" (car pair)))))
      (when (featurep 'emacsvox-gridtext) (error "Gridtext loaded before its first command")))))

(ert-deftest emacsvox-table-ui-gridtext-short-rows ()
  "Keep the tail of a short row and honour separators in either direction."
  (require 'emacsvox-gridtext)
  (with-temp-buffer
    (insert "Omit\nTan|Pears |Red\nTan|Fig\nZ\nA  |\n\nΩβγ|End")
    (let ((start 6) (end (point))
          (rows [["Tan" "Pears " "Red"] ["Tan" "Fig" ""] ["Z" "" ""]
                 ["A  " "" ""] ["" "" ""] ["Ωβγ" "End" ""]]))
      (goto-char 2)
      (set-buffer-modified-p nil)
      (should (equal rows (emacsvox-gridtext-vector-region start end '(4 11))))
      (should (equal rows (emacsvox-gridtext-vector-region end start '(4 11))))
      (should (equal [["Tan|Fig"]] (emacsvox-gridtext-vector-region 21 28 nil)))
      (should (equal [["" "" "n"]] (emacsvox-gridtext-vector-region 6 9 '(1 2))))
      (dolist (grid '(3 (4 . 11) (4 4) (0) (11 4) ((1 3) (5 7))))
        (should-error (emacsvox-gridtext-vector-region start end grid) :type 'user-error))
      (should-error (emacsvox-gridtext-apply start start '(4)) :type 'user-error)
      (should (= (point) 2))
      (should-not (buffer-narrowed-p))
      (should-not (buffer-modified-p)))))

(ert-deftest emacsvox-table-ui-gridtext-browses-and-remembers-short-rows ()
  "Remember the accepted grid and use the marked heading when changing rows."
  (require 'emacsvox-gridtext)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let ((source (generate-new-buffer " *grid-source*"))
          (file (make-temp-file "gridtext-" nil ".el"))
          (transient-mark-mode t) view key)
      (unwind-protect
          (cl-progv '(emacsvox-gridtext-table) (list (make-hash-table :test 'equal))
            (switch-to-buffer source)
            (setq key (emacsvox-gridtext-generate-key))
            (insert "Tan|Pears |Red\nTan|Fig\nZ")
            (push-mark 1 t t)
            (overlay-put (make-overlay 5 10) 'secret t)
            (cl-letf (((symbol-function 'read-minibuffer)
                       (lambda (&rest _) '(4 11))))
              (emacsvox-test--command-output 'emacsvox-gridtext-apply))
            (should (derived-mode-p 'emacsvox-table-mode))
            (setq view (current-buffer))
            (should (equal (emacsvox-table-elements emacsvox-table)
                           [["Tan" "Pears " "Red"] ["Tan" "Fig" ""] ["Z" "" ""]]))
            (emacsvox-test--check-live-only
             (emacsvox-test--command-output (key-binding (kbd "TAB"))) "Pears")
            (let ((out (emacsvox-test--command-output (key-binding (kbd "<down>")))))
              (should (looking-at "Fig"))
              (should (string-search "Fig" (car out)))
              (emacsvox-test--check-live-only out "Pears"))
            (emacsvox-gridtext-save file)
            (clrhash (symbol-value 'emacsvox-gridtext-table))
            (emacsvox-gridtext-load file)
            (should (equal (emacsvox-gridtext-get key) '(4 11)))
            (with-current-buffer source
              (should (equal (buffer-string) "Tan|Pears |Red\nTan|Fig\nZ"))))
        (when (buffer-live-p view) (kill-buffer view))
        (when (buffer-live-p source) (kill-buffer source))
        (delete-file file)))))

(ert-deftest emacsvox-table-ui-filters-check-coordinates-before-reading ()
  "A bad filter must never include the row in an error."
  (emacsvox-table-ui-test--with-view [["Name" "Fruit"] ["Red" "Pears"]]
    (emacsvox-table-goto 1 1)
    (dolist (handler '(emacsvox-table-handle-row-filter-token
                       emacsvox-table-handle-column-filter-token))
      (dolist (token '(2 -1 0.5 bad (0 . 1) (2 0) (0 2) (upcase 3) (upcase 0 2)))
        (let ((err (should-error (funcall handler token) :type 'user-error)))
          (should-not (string-search "Pears" (prin1-to-string err)))))
      (should (equal (string-trim (funcall handler '(0 1))) "Fruit"))
      (should (equal (string-trim (funcall handler '(upcase 1 0))) "RED")))
    (should (= 1 (emacsvox-table-current-row emacsvox-table)))
    (should (= 1 (emacsvox-table-current-column emacsvox-table)))))

(ert-deftest emacsvox-table-ui-formatters-keep-marked-and-muted-words ()
  "Keep the same protection when a formatter returns plain text."
  (skip-unless (display-graphic-p))
  (emacsvox-table-ui-test--with-marked-cell
    (dolist (cmd '(emacsvox-table-speak-row-filtered emacsvox-table-speak-column-filtered))
      (dolist (formatter '(substring-no-properties upcase))
        (let* ((emacsvox-speak-messages t)
               (emacsvox-last-message nil)
               (emacsvox-table-speak-row-filter (list (list formatter 1)))
               (emacsvox-table-speak-column-filter (list (list formatter 1 1)))
               (out (emacsvox-test--command-output cmd)))
          (emacsvox-test--check-live-only out (funcall formatter "Berries"))
          (should (string-search (funcall formatter "Oranges") (car out)))
          (should (string-search (funcall formatter "Oranges") (prin1-to-string (cdr out))))
          (should-not (string-search (funcall formatter "Plum") (car out))))))))

(ert-deftest emacsvox-table-ui-filters-round-trip-independently ()
  "Recall quoted labels for both directions and keep a working filter on error."
  (emacsvox-table-ui-test--with-view [["Name" "Fruit"] ["Red" "Pears"]]
    (let ((emacsvox-table-ui-filter-table (make-hash-table :test 'equal))
          (file (make-temp-file "table-filter-" nil ".el"))
          (minibuffer-default '("Original"))
          (row '(0 "Fruit \"name\"" 1))
          (column '(1 "Kind" (0 0))))
      (unwind-protect
          (progn
            (emacsvox-table-goto 1 1)
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) (prin1-to-string row))))
              (emacsvox-table-speak-row-filtered))
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) (prin1-to-string column))))
              (emacsvox-table-speak-column-filtered))
            (dolist (bad '("(0 . 1)" "(1" "(1) extra" "(2)" "1"))
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) bad)))
                (should-error (emacsvox-table-speak-row-filtered t) :type 'user-error)
                (should-error (emacsvox-table-speak-column-filtered t) :type 'user-error))
              (should (equal emacsvox-table-speak-row-filter row))
              (should (equal emacsvox-table-speak-column-filter column)))
            (emacsvox-table-ui-filter-save file)
            (clrhash emacsvox-table-ui-filter-table)
            (setq emacsvox-table-speak-row-filter nil
                  emacsvox-table-speak-column-filter nil)
            (emacsvox-table-ui-filter-load file)
            (cl-letf (((symbol-function 'read-string)
                       (lambda (_prompt default) default)))
              (emacsvox-table-speak-row-filtered)
              (emacsvox-table-speak-column-filtered))
            (should (equal emacsvox-table-speak-row-filter row))
            (should (equal emacsvox-table-speak-column-filter column))
            (should (equal minibuffer-default '("Original"))))
        (delete-file file)))))

(ert-deftest emacsvox-table-ui-filter-labels-keep-their-own-marks ()
  "Read marked labels live on first entry and on recall."
  (skip-unless (display-graphic-p))
  (emacsvox-table-ui-test--with-marked-cell
    (let* ((emacsvox-table-ui-filter-table (make-hash-table :test 'equal))
           (kill-ring (list (concat "\"Title\" \"Title\" \"Hi \\\""
                                    (propertize "Peach" 'secret t)
                                    "\\\" " (propertize "Mute" 'personality 'inaudible)
                                    "\" 1)")))
           (kill-ring-yank-pointer kill-ring)
           (minibuffer-history nil)
           (emacsvox-speak-messages t))
      (dolist (cmd '(emacsvox-table-speak-row-filtered emacsvox-table-speak-column-filtered))
        (dolist (events '((25 13) nil (13)))
          (let* ((emacsvox-last-message nil)
                 (unread-command-events events)
                 (out (emacsvox-test--command-output cmd (when (equal events '(13)) '(4)))))
            (emacsvox-test--check-live-only out "Peach")
            (emacsvox-test--check-live-only out "Berries")
            (should (string-search "Hi" (car out)))
            (should-not (string-search "Mute" (car out)))
            (should-not (string-search "Peach" (emacsvox-aural--feedback-copy
                                                 (car minibuffer-history))))))))))

(ert-deftest emacsvox-table-ui-duplicate-labels-keep-separate-marks-on-disk ()
  "Preserve which copy has a mark, even after a comment or a repeat."
  (emacsvox-table-ui-test--with-view [["Name" "Fruit"] ["Red" "Pears"]]
    (let* ((emacsvox-table-ui-filter-table (make-hash-table :test 'equal))
           (file (make-temp-file "table-filter-" nil ".el"))
           (input (concat "(; \"Title\"\n\"Title\" \""
                          (propertize "Title" 'secret t) "\" \""
                          (propertize "Title" 'personality 'inaudible) "\" 1)")))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) input)))
              (emacsvox-table-speak-column-filtered))
            (emacsvox-table-ui-filter-save file)
            (clrhash emacsvox-table-ui-filter-table)
            (setq emacsvox-table-speak-column-filter nil)
            (emacsvox-table-ui-filter-load file)
            (cl-letf (((symbol-function 'read-string) (lambda (_prompt default) default)))
              (emacsvox-table-speak-column-filtered))
            (pcase-let ((`(,a ,b ,c 1) emacsvox-table-speak-column-filter))
              (should (equal (emacsvox-aural--feedback-copy a) "Title"))
              (should-not (string-search "Title" (emacsvox-aural--feedback-copy b)))
              (should (equal (emacsvox-aural--feedback-copy c) "Title"))
              (should (eq 'inaudible (get-text-property 0 'personality c)))))
        (delete-file file)))))

(ert-deftest emacsvox-table-ui-sort-reports-the-first-result-once ()
  "Keep equal keys in order and read the final cell, including its heading."
  (emacsvox-table-ui-test--with-view
      [["Name" "Count"] ["Pears" "56"] ["Kiwi" "6"] ["Nuts" "6"]]
    (emacsvox-table-goto 1 1)
    (let ((source (current-buffer)) sorted)
      (unwind-protect
          (progn
            (setq spoken nil)
            (execute-kbd-macro "#")
            (should-not (eq source (current-buffer)))
            (setq sorted (current-buffer))
            (should (looking-at "6"))
            (should (equal (mapcar #'car emacsvox-table-ui--rows)
                           '("Name" "Kiwi" "Nuts" "Pears")))
            (should (equal (mapcar #'car spoken) '("6, Count."))))
        (when (buffer-live-p sorted) (kill-buffer sorted))))))

(ert-deftest emacsvox-table-ui-entry-reports-the-table-and-protects-its-title ()
  "Read the destination once and retain marks when a view needs a suffix."
  (require 'emacsvox-gridtext)
  (require 'emacsvox-test-speech)
  (dolist (command '(emacsvox-table-view-csv-buffer emacsvox-gridtext-apply))
    (save-window-excursion
      (let* ((source (generate-new-buffer "Red Peach Blue"))
             (csv (eq command 'emacsvox-table-view-csv-buffer))
             (name (format (if csv "*%s-table*" "*%s-grid*") (buffer-name source)))
             (draft (generate-new-buffer name))
             (emacsvox-speak-messages t) (transient-mark-mode t)
             view out next)
        (unwind-protect
            (cl-progv '(emacsvox-gridtext-table) (list (make-hash-table :test 'equal))
              (switch-to-buffer source)
              (setq header-line-format
                    (concat "Red " (propertize "Peach" 'secret t) " Blue Old details"))
              (should-not (string-search "Peach" (emacsvox-aural--feedback-buffer-name)))
              (insert "Name,Count\nPears,56\nKiwi,6\n")
              (push-mark 1 t t)
              (overlay-put (make-overlay 12 17) 'secret t)
              (cl-letf (((symbol-function 'read-minibuffer) (lambda (&rest _) '(5))))
                (setq out (emacsvox-test--command-output command)))
              (should (derived-mode-p 'emacsvox-table-mode))
              (setq view (current-buffer))
              (should-not (eq view draft))
              (should (string-prefix-p name (buffer-name)))
              (should-not (string-search "Peach" (emacsvox-aural--feedback-buffer-name)))
              (should-not (string-search "Old details" (car out)))
              (should (string-search (if csv "-table" "-grid") (car out)))
              (should (string-search "/open-object." (car out)))
              (should-not (string-search "/select-object." (car out)))
              (setq next (emacsvox-test--command-output 'emacsvox-table-ui-next-row)))
          ;; Live buffer references print their current names until they close.
          (dolist (buffer (list draft view source))
            (when (buffer-live-p buffer) (kill-buffer buffer))))
        (emacsvox-test--check-live-only out "Peach")
        (should-not (string-search "Peach" (prin1-to-string (cdr next))))
        (when csv (emacsvox-test--check-live-only next "Pears"))))))

(ert-deftest emacsvox-table-ui-url-checks-status-and-decodes-the-body ()
  "Keep a failed reply out of the browser and show successful UTF-8 data once."
  (require 'emacsvox-test-speech)
  (require 'url)
  (save-window-excursion
    (let ((response (generate-new-buffer " *table-response*"))
          (draft (generate-new-buffer "CSV Data Table"))
          (status '(:error (error http 404)))
          (start (window-buffer)) view)
      (unwind-protect
          (cl-letf (((symbol-function 'url-retrieve)
                     (lambda (_url callback args &rest _)
                       (with-current-buffer response (apply callback status args)))))
            (with-current-buffer draft (insert "Unsaved"))
            (with-current-buffer response
              (set-buffer-multibyte nil)
              (insert "Content-Type: text/csv\r\n\r\n"
                      (encode-coding-string "Name,Count\r\nPêche,32\r\n" 'utf-8-unix))
              (goto-char 2) (set-buffer-modified-p nil))
            (emacsvox-table-view-csv-url "data:text/csv,")
            (should (eq start (window-buffer)))
            (setq status nil)
            (emacsvox-table-view-csv-url "data:text/csv," '(4))
            (should (eq (buffer-local-value 'major-mode (window-buffer)) 'emacsvox-table-mode))
            (setq view (window-buffer))
            (should-not (eq draft view))
            (should (string-prefix-p "CSV Data Table" (buffer-name view)))
            (with-current-buffer view
              (should (equal (emacsvox-table-elements emacsvox-table)
                             [["Name" "Count"] ["Pêche" "32"]])))
            (should (equal "Unsaved" (with-current-buffer draft (buffer-string))))
            (with-current-buffer response
              (should (= 2 (point)))
              (should-not (buffer-modified-p))))
        (dolist (buffer (list response draft view))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(provide 'emacsvox-table-ui-tests)
;;; emacsvox-table-ui-tests.el ends here
