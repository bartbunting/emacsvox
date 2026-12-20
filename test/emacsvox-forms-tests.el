;;; emacsvox-forms-tests.el --- Forms advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Forms advice.

;;; Code:

(require 'cl-lib)
(require 'ert)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-forms.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--forms-advice
  '((forms-search-forward emacsvox--advice-forms-search-forward-after)
    (forms-search-backward emacsvox--advice-forms-search-backward-after)
    (forms-next-record emacsvox--advice-forms-next-record-after)
    (forms-prev-record emacsvox--advice-forms-prev-record-after)
    (forms-first-record emacsvox--advice-forms-first-record-after)
    (forms-last-record emacsvox--advice-forms-last-record-after)
    (forms-jump-record emacsvox--advice-forms-jump-record-after)
    (forms-exit emacsvox--advice-forms-exit-after)
    (forms-next-field emacsvox--advice-forms-next-field-after)
    (forms-prev-field emacsvox--advice-forms-prev-field-after)
    (forms-delete-record emacsvox--advice-forms-delete-record-around)
    (forms-insert-record emacsvox--advice-forms-insert-record-after)
    (forms-save-buffer emacsvox--advice-forms-save-buffer-around))
  "Native advice registrations in the Forms integration.")

(ert-deftest emacsvox-forms-advice-is-directly-registered ()
  "Forms advice uses current targets and uses native advice directly."
  (dolist (entry emacsvox-test--forms-advice)
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should-not
   (advice-member-p 'ems--forms-next-field-around 'forms-next-field)))

(ert-deftest emacsvox-forms-search-feedback-is-target-aware ()
  "Only the matching Forms search cues and speaks the line."
  (let ((ems--interactive-fn-name 'forms-search-forward)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (emacsvox--advice-forms-search-backward-after)
      (emacsvox--advice-forms-search-forward-after))
    (should
     (equal
      (nreverse events)
      '((icon search-hit) speak-line)))))

(require 'emacsvox-test-speech)

(cl-defmacro emacsvox-test--with-forms
    ((&key format-list no-properties read-only records) &rest body)
  "Open a temporary Forms control and data file and run BODY."
  (declare (indent 1))
  (let ((control (make-symbol "control")) (data (make-symbol "data"))
        (form (make-symbol "form")) (file (make-symbol "file")))
    `(save-window-excursion
       (let* ((,control (make-temp-file "fruit-control" nil ".ctl"))
              (,data (make-temp-file
                      "fruit-data" nil ".tsv"
                      (or ,records "Pear\tRed\tGarden\nApple\tGreen\tMarket\nPeach\t\tNorth\n")))
              (make-backup-files nil)
              ,form ,file)
         (unwind-protect
             (progn
               (with-temp-file ,control
                 (prin1 (list 'setq 'forms-file ,data 'forms-number-of-fields 3
                              'forms-read-only ,read-only
                              'forms-use-text-properties (not ,no-properties)
                              'forms-format-list
                              (list 'quote
                                    (or ,format-list
                                        '("Fruit: " 1 "\nColour: " 2 "\nPlace: " 3 "\n"))))
                        (current-buffer)))
               (forms-find-file ,control)
               (setq ,form (current-buffer) ,file forms--file-buffer)
               ,@body)
           (dolist (buffer (list ,form ,file))
             (when (buffer-live-p buffer)
               (with-current-buffer buffer (set-buffer-modified-p nil))
               (kill-buffer buffer)))
           (delete-file ,control)
           (delete-file ,data))))))

(ert-deftest emacsvox-forms-deletion-needs-a-record-change ()
  "Decline once, agree once and delete another record by prefix."
  (skip-unless (display-graphic-p))
  (emacsvox-test--with-forms ()
    (let ((use-dialog-box nil) (last-nonmenu-event ?n))
      (dolist (answer '(?n ?y))
        (let* ((unread-command-events (list answer 7 7))
               (out (emacsvox-test--command-output (key-binding (kbd "C-c C-k")))))
          (should (string-search "Really delete" (car out)))
          (should (eq (not (string-search "/delete-object." (car out))) (= answer ?n)))
          (should (= forms--total-records (if (= answer ?n) 3 2))))))
    (let ((out (emacsvox-test--command-output 'forms-delete-record '(4))))
      (should (= 1 forms--total-records))
      (should (string-prefix-p "Peach" (with-current-buffer forms--file-buffer
                                         (buffer-string))))
      (should (string-search "/delete-object." (car out)))
      (should (eq 'forms (plist-get (emacsvox-aural-concrete-plan-context
                                     (car (last (cadr out)))) :module)))
      (should-not (string-search "Really delete" (car out))))))

(ert-deftest emacsvox-forms-insertion-identifies-the-change ()
  "Insert a record in Forms and inspect the opening cue."
  (emacsvox-test--with-forms ()
    (pcase-let* ((`(,wire (,plan) . ,_)
                  (emacsvox-test--command-output 'forms-insert-record))
                 (context (emacsvox-aural-concrete-plan-context plan)))
      (should (= 4 forms--total-records))
      (should (string-search "/open-object." wire))
      (should (eq 'forms (plist-get context :module)))
      (should (equal '(operation-completed)
                     (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))))

(ert-deftest emacsvox-forms-save-confirms-only-writes ()
  "Save an unchanged form, a real edit and then the same data again."
  (emacsvox-test--with-forms ()
    (let ((command (key-binding (kbd "C-x C-s"))))
      (should (eq command 'forms-save-buffer))
      (should-not (string-search "/save-object."
                                 (car (emacsvox-test--command-output command))))
      (goto-char (aref forms--markers 0))
      (insert "Green ")
      (let ((out (emacsvox-test--command-output command))
            (path forms-file))
        (should (string-prefix-p "Green Pear\t" (with-temp-buffer
                                                  (insert-file-contents path)
                                                  (buffer-string))))
        (should (= 1 (cl-count-if
                      (lambda (line) (string-search "/save-object." line))
                      (split-string (car out) "\n")))))
      (should-not (string-search "/save-object."
                                 (car (emacsvox-test--command-output command)))))))

(ert-deftest emacsvox-forms-read-the-whole-field-at-point ()
  "Tab to a value, review inside it and keep its explicit voices."
  (emacsvox-test--with-forms (:records "Apple\tBlue Oranges Jam\tMarket\n")
    (setq-local voice-lock-mode t emacsvox-forms-rw-voice 'voice-smoothen)
    (save-excursion
      (search-forward "Blue")
      (put-text-property (match-beginning 0) (point) 'personality 'voice-animate)
      (search-forward "Oranges")
      (put-text-property (match-beginning 0) (point) 'personality 'inaudible))
    (dolist (key '("TAB" "C-c ,"))
      (when (equal key "C-c ,") (forward-char 2))
      (pcase-let* ((`(,wire (,plan) ,history ,diagnostics)
                    (emacsvox-test--command-output (key-binding (kbd key))))
                   (context (emacsvox-aural-concrete-plan-context plan))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should (string-search "Colour" wire))
        (should (string-search "Blue" wire))
        (should (string-search "Jam" wire))
        (should-not (string-search "Oranges" wire))
        (should-not (string-search "Market" wire))
        (should (eq 'forms (plist-get context :module)))
        (should (eq (if (equal key "TAB") 'navigation 'inspection)
                    (plist-get context :occasion)))
        (should (eq 'field (plist-get facts :role)))
        (should (equal '(forms record 1 field 2)
                       (emacsvox-aural-concrete-plan-object-id plan)))
        (let* ((runs (emacsvox-aural-presentation-record-runs (car (read history))))
               (voices
                (mapcar (lambda (run)
                          (cons (string-trim (cadr run))
                                (emacsvox-aural-concrete-content-voice-request
                                 (emacsvox-aural-concrete-plan-content (car run)))))
                        runs)))
          (should (eq 'annotate (cdr (assoc "Colour:" voices))))
          (should (eq 'animate (cdr (assoc "Blue" voices))))
          (should (eq 'inaudible (cdr (assoc "Oranges" voices))))
          (should (eq 'smoothen (cdr (assoc "Jam" voices)))))
        (should (string-search "Colour" diagnostics))
        (should (eq (not (string-search "/large-movement." wire))
                    (equal key "C-c ,")))))
    (should (looking-at "ue Oranges Jam"))))

(ert-deftest emacsvox-forms-record-jumps-read-the-first-field ()
  "Jump by number, move in both directions and inspect a blank field."
  (dolist (plain '(nil t))
    (emacsvox-test--with-forms (:no-properties plain)
      (pcase-dolist (`(,key ,prefix ,value ,number)
                     '(("C-c >" nil "Peach" 3) ("C-c <" nil "Pear" 1)
                       ("C-c C-l" 2 "Apple" 2) ("C-c C-p" nil "Pear" 1)
                       ("C-c C-n" 2 "Peach" 3)))
        (pcase-let ((`(,wire (,plan) . ,_)
                     (emacsvox-test--command-output (key-binding (kbd key)) prefix)))
          (should (= number forms--current-record))
          (should (looking-at value))
          (should (string-search "/select-object." wire))
          (should (string-search "Fruit" wire))
          (should (string-search value wire))
          (should (equal (list 'forms 'record number 'field 1)
                         (emacsvox-aural-concrete-plan-object-id plan)))))
      (pcase-let ((`(,wire (,plan) . ,_)
                   (emacsvox-test--command-output (key-binding (kbd "TAB")))))
        (should (string-search "Colour" wire))
        (should-not (string-search "Place" wire))
        (should-not (string-search "North" wire))
        (should (memq 'empty (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                        :states)))))))

(ert-deftest emacsvox-forms-use-displayed-field-order ()
  "Start with an unlabelled field, then read the dynamic label before the next."
  (emacsvox-test--with-forms
      (:format-list '(3 " " (identity "Fruit: ") 1 " / " 2) :read-only t)
    (should (looking-at "Garden"))
    (let ((wire (car (emacsvox-test--command-output 'emacsvox-forms-speak-field))))
      (should (string-search "Garden" wire))
      (should-not (string-search "Pear" wire)))
    (let ((wire (car (emacsvox-test--command-output 'forms-next-field))))
      (should (string-search "Fruit" wire))
      (should (string-search "Pear" wire))
      (should-not (string-search "Red" wire)))
    (let ((wire (car (emacsvox-test--command-output 'forms-prev-field))))
      (should (string-search "Garden" wire))
      (should-not (string-search "Pear" wire)))))

(ert-deftest emacsvox-forms-empty-file-opens-with-its-instructions ()
  "Keep the instructions visible without trying to select a missing field."
  (emacsvox-test--with-forms (:records "")
    (should (= 0 forms--total-records))
    (should (string-search "No records available" (buffer-string)))
    (should-not (string-search "/select-object."
                               (car (emacsvox-test--command-output
                                     'emacsvox-forms-summarize-current-record))))))

(ert-deftest emacsvox-forms-custom-summary-runs-once-at-first-value ()
  "Use an installed summarizer on a jump and leave programmatic moves quiet."
  (emacsvox-test--with-forms ()
    (let* (visits
           (emacsvox-forms-current-record-summarizer
            (lambda () (push (thing-at-point 'word t) visits))))
      (forms-next-record 1)
      (should-not visits)
      (let ((wire (car (emacsvox-test--command-output 'forms-last-record))))
        (should (string-search "/select-object." wire))
        (should-not (string-search "q {Peach" wire))
        (should (equal '("Peach") visits))))))

(ert-deftest emacsvox-forms-field-review-protects-only-marked-words ()
  "Review an edited value with a voice, a marked word and a separate fold."
  (emacsvox-test--with-forms (:records "Apple\tBlue Oranges Jam\tMarket\n")
    (setq-local voice-lock-mode t)
    (let ((emacsvox-forms-rw-voice 'voice-smoothen))
      (goto-char (aref forms--markers 1))
      (insert "New ")
      (search-forward "Oranges")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (let ((fold (make-overlay (+ (point) 1) (+ (point) 4))))
        (overlay-put fold 'invisible t)
        (pcase-let ((`(,wire ,_ ,history ,log)
                     (emacsvox-test--command-output 'emacsvox-forms-speak-field)))
          (should (string-search "New Blue" wire))
          (should (string-search "hidden password" wire))
          (should-not (string-search "Jam" wire))
          (dolist (output (list wire history log))
            (should-not (string-search "Oranges" output)))
          (should (string-search "voice-smoothen" history)))
        (delete-overlay fold)
        (should (string-search "Jam" (car (emacsvox-test--command-output
                                          'emacsvox-forms-speak-field))))))))

(ert-deftest emacsvox-forms-empty-unlabelled-value-does-not-read-its-neighbour ()
  "Review an empty value at the start of a record without consuming the next one."
  (emacsvox-test--with-forms (:format-list '(2 " " 1 " " 3))
    (let ((wire (car (emacsvox-test--command-output 'forms-last-record))))
      (should (string-search "/select-object." wire))
      (should-not (string-search "Peach" wire)))
    (should-not (string-search "Peach" (car (emacsvox-test--command-output
                                             'emacsvox-forms-speak-field))))))

(ert-deftest emacsvox-forms-opening-asks-for-the-data-file-once ()
  "Run the control file in the form, keeping the caller's settings."
  (save-window-excursion
    (let* ((control (make-temp-file "choose-control" nil ".ctl"))
           (first (make-temp-file "early" nil ".tsv" "Early\n"))
           (second (make-temp-file "late" nil ".tsv" "Late\n"))
           (caller (current-buffer))
           (forms-file "other records")
           (forms-number-of-fields 2)
           (forms-format-list '(1 " / " 2))
           (asked 0)
           form)
      (unwind-protect
          (progn
            (with-temp-file control
              (insert "(setq forms-file (read-file-name \"Data file: \")\n"
                      "      forms-number-of-fields 1 forms-format-list '(1))\n"))
            (cl-letf (((symbol-function 'read-file-name)
                       (lambda (&rest _)
                         (if (= 1 (cl-incf asked)) first second))))
              (emacsvox-forms-find-file control)
              (setq form (current-buffer)))
            (should (= asked 1))
            (should (equal first forms-file))
            (should (looking-at "Early"))
            (with-current-buffer caller
              (should (equal forms-file "other records"))
              (should (= forms-number-of-fields 2))))
        (dolist (buffer (list form (find-buffer-visiting first) (find-buffer-visiting second)))
          (when (buffer-live-p buffer) (kill-buffer buffer)))
        (dolist (path (list first second control)) (delete-file path))))))

(provide 'emacsvox-forms-tests)
;;; emacsvox-forms-tests.el ends here
