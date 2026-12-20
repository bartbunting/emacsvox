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

(ert-deftest emacsvox-forms-record-movement-preserves-feedback-order ()
  "Record movement cues, moves to the field, and then summarizes."
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 3 4 'read-only t)
    (goto-char 1)
    (let ((ems--interactive-fn-name 'forms-next-record)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'emacsvox-forms-summarize-current-record)
                 (lambda () (push (list 'summary (point)) events))))
        (emacsvox--advice-forms-prev-record-after)
        (emacsvox--advice-forms-next-record-after))
      (should
       (equal
        (nreverse events)
        '((icon select-object) (summary 3)))))))

(ert-deftest emacsvox-forms-next-field-runs-original-once ()
  "The migrated field advice preserves one original call and its result."
  (let ((ems--interactive-fn-name 'forms-next-field)
        (calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-test--forms-field-target)
               (lambda ()
                 (cl-incf calls)
                 'original-result))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-forms-speak-field)
               (lambda () (push 'speak-field events))))
      (advice-add
       'emacsvox-test--forms-field-target :after
       #'emacsvox--advice-forms-next-field-after)
      (unwind-protect
          (should
           (eq (emacsvox-test--forms-field-target) 'original-result))
        (advice-remove
         'emacsvox-test--forms-field-target
         #'emacsvox--advice-forms-next-field-after)))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      '((icon large-movement) speak-field)))))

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

(provide 'emacsvox-forms-tests)
;;; emacsvox-forms-tests.el ends here
