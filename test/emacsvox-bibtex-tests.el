;;; emacsvox-bibtex-tests.el --- BibTeX advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated BibTeX advice.

;;; Code:

(require 'ert)
(require 'bibtex)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-bibtex.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--bibtex-after-targets
  '(bibtex-remove-OPT-or-ALT
    bibtex-empty-field
    bibtex-yank
    bibtex-yank-pop
    bibtex-clean-entry
    bibtex-Unpublished
    bibtex-String
    bibtex-TechReport
    bibtex-Preamble
    bibtex-Proceedings
    bibtex-PhdThesis
    bibtex-Misc
    bibtex-MastersThesis
    bibtex-Manual
    bibtex-InProceedings
    bibtex-InCollection
    bibtex-InBook
    bibtex-Book
    bibtex-Article)
  "Current Emacs 31 BibTeX targets using direct after advice.")

(ert-deftest emacsvox-bibtex-advice-is-directly-registered ()
  "BibTeX advice is attached once to each current Emacs 31 target."
  (dolist (target emacsvox-test--bibtex-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target)))
          (registrations 0))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))
      (advice-mapc
       (lambda (advice _properties)
         (when (eq advice function)
           (setq registrations (1+ registrations))))
       target)
      (should (= registrations 1)))))

(ert-deftest emacsvox-bibtex-obsolete-targets-remain-absent ()
  "Loading BibTeX support does not recreate superseded command names."
  (dolist
      (target
       '(end-of-bibtex-entry
         beginning-of-bibtex-entry
         bibtex-remove-OPT
         bibtex-kill-optional-field
         bibtex-string
         bibtex-preamble))
    (should-not (fboundp target))
    (should-not
     (fboundp
      (intern (format "emacsvox--advice-%s-after" target))))))

(ert-deftest emacsvox-bibtex-moves-read-the-field-and-its-help-once ()
  "The field destination and any Help share one reading, including on Tab."
  (require 'emacsvox-test-speech)
  (dolist (messages '(nil t))
    (dolist (prefix '(nil (4)))
      (with-temp-buffer
        (emacsvox-bibtex-test--records)
        (let ((bibtex-help-message t) (emacsvox-speak-messages messages)
              (emacsvox-last-message nil))
          (let* ((out (emacsvox-test--command-output 'bibtex-next-field prefix))
                 (plan (car (nth 1 out)))
                 (context (emacsvox-aural-concrete-plan-context plan))
                 (facts (emacsvox-aural-concrete-plan-facts plan)))
            (should (if prefix (looking-at "2026") (looking-back "2026" (pos-bol))))
            (should (string-search "2026" (car out)))
            (should (string-search "/large-movement." (car out)))
            (should (= 1 (length (nth 1 out))))
            (should (eq (plist-get context :module) 'bibtex))
            (should (eq (plist-get facts :role) 'field))
            (should (emacsvox-aural-concrete-plan-object-id plan))
            (if (and messages (display-graphic-p))
                (should (string-search "Year of publication" (car out)))
              (should-not (string-search "Year of publication" (car out))))
            (let ((tab (emacsvox-test--command-output 'bibtex-find-text
                                                      (unless prefix '(4)))))
              (should (string-search "/button." (car tab)))
              (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                             (emacsvox-aural-concrete-plan-object-id
                              (car (nth 1 tab)))))))
          (let ((end (emacsvox-test--command-output 'bibtex-end-of-entry)))
            (should (string-search "/large-movement." (car end)))
            (should-not
             (string-search "/large-movement."
                            (car (emacsvox-test--command-output 'bibtex-end-of-entry)))))
          (should (string-search "market"
                                 (car (progn (search-forward "Orange")
                                             (emacsvox-test--command-output
                                              'bibtex-beginning-of-entry))))))))))

(ert-deftest emacsvox-bibtex-failed-move-keeps-the-native-explanation ()
  "Do not cancel the echo area with a movement sound and an unrelated line."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (bibtex-mode)
    (insert "Preface\n\n@Misc{orchard,\n  title = {Apple}\n}\n")
    (goto-char 3)
    (dolist (messages '(t t nil))
      (let* ((emacsvox-speak-messages messages)
             (out (emacsvox-test--command-output 'bibtex-end-of-entry)))
        (should (= (point) 3))
        (should-not (string-search "Preface" (car out)))
        (should-not (string-search "/large-movement." (car out)))
        (if messages
            (should (string-search "Not on a known BibTeX entry" (car out)))
          (should-not (nth 1 out)))))))

(ert-deftest emacsvox-bibtex-editing-feedback-is-target-aware ()
  "BibTeX field deletion and cleanup retain distinct feedback."
  (let ((ems--interactive-fn-name 'bibtex-empty-field)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message (apply #'format format-string arguments))
                  events))))
      (emacsvox--advice-bibtex-clean-entry-after)
      (emacsvox--advice-bibtex-empty-field-after))
    (should
     (equal
      (nreverse events)
      '((icon delete-object) line)))))

(ert-deftest emacsvox-bibtex-entry-feedback-is-target-aware ()
  "Only the matching BibTeX entry command announces creation."
  (let ((ems--interactive-fn-name 'bibtex-InProceedings)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (emacsvox--advice-bibtex-Article-after)
      (emacsvox--advice-bibtex-InProceedings-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) line)))))

(defun emacsvox-bibtex-test--records ()
  "Insert two entries with one private word and one fold."
  (bibtex-mode)
  (setq-local voice-lock-mode t emacsvox-speak-messages nil
              bibtex-field-kill-ring nil bibtex-entry-kill-ring nil
              bibtex-field-kill-ring-yank-pointer nil
              bibtex-entry-kill-ring-yank-pointer nil
              bibtex-last-kill-command nil)
  (insert "@Misc{orchard,\n  title = {"
          (propertize "Apple" 'personality 'voice-animate)
          " Pear " (propertize "Jam" 'personality 'inaudible)
          "},\n  year = {2026}\n}\n\n"
          "@Misc{market,\n  title = {Orange},\n  year = {2025}\n}\n")
  (goto-char (point-min))
  (search-forward "Apple")
  (overlay-put (make-overlay (- (point) 5) (point)) 'invisible t)
  (overlay-put (make-overlay (1+ (point)) (+ 5 (point))) 'secret t))

(defun emacsvox-bibtex-test--review-copy ()
  "The visible destination keeps the deliberate marks on each word."
  (goto-char (point-max))
  (search-backward "Apple Pear Jam")
  (should-not (invisible-p (point)))
  (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
    (should (string-search "Apple" (car out)))
    (should (string-search "hidden password" (car out)))
    (should-not (string-search "Jam" (car out)))
    (dolist (part (cons (car out) (cddr out)))
      (should-not (string-search "Pear" part)))
    (should (eq 'voice-animate (get-text-property (point) 'personality)))))

(defun emacsvox-bibtex-test--paste (out)
  "Check one reading of the inserted title in OUT."
  (should (string-search "/yank-object." (car out)))
  (should (string-search "title" (car out)))
  (should (string-search "Apple" (car out)))
  (should (string-search "hidden password" (car out)))
  (should-not (string-match-p "Orange\\|Jam\\|OtherClipboard" (car out)))
  (dolist (part (cons (car out) (cddr out)))
    (should-not (string-search "Pear" part)))
  (should (= 1 (length (nth 1 out)))))

(ert-deftest emacsvox-bibtex-history-names-and-empty-entries ()
  "Keep private parts of the name out of speech and skip empty transfers."
  (require 'emacsvox-test-speech)
  (dolist (command '(bibtex-copy-entry-as-kill bibtex-kill-entry
                     bibtex-copy-field-as-kill bibtex-kill-field))
    (with-temp-buffer
      (emacsvox-bibtex-test--records)
      (let ((name (if (memq command '(bibtex-copy-field-as-kill bibtex-kill-field))
                      "title" "orchard")))
        (save-excursion
          (goto-char (point-min))
          (search-forward name)
          (overlay-put (make-overlay (match-beginning 0) (- (point) 2)) 'secret t))
        (let ((out (emacsvox-test--command-output command)))
          (should (string-search "hidden password" (car out)))
          (dolist (part (cons (car out) (cddr out)))
            (should-not (string-search name part)))))))
  (with-temp-buffer
    (bibtex-mode)
    (setq-local bibtex-entry-kill-ring nil bibtex-entry-kill-ring-yank-pointer nil
                bibtex-last-kill-command nil)
    (dolist (command '(bibtex-kill-entry bibtex-copy-entry-as-kill))
      (should-not (nth 1 (emacsvox-test--command-output command))))))

(ert-deftest emacsvox-bibtex-repeated-paste-follows-the-selected-field ()
  "Read only the pasted field and apply the usual size limit."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-bibtex-test--records)
    (emacsvox-test--command-output 'bibtex-copy-field-as-kill)
    (search-forward "2026")
    (emacsvox-test--command-output 'bibtex-copy-field-as-kill)
    (search-forward "Orange")
    (let* ((ems--large-text-size 8)
           (out (emacsvox-test--command-output 'bibtex-yank)))
      (should (string-search (format "Pasted %d characters" (- (point) (mark))) (car out)))
      (should-not (string-search "2026" (car out))))
    (let ((last-command 'bibtex-yank))
      (emacsvox-bibtex-test--paste (emacsvox-test--command-output 'bibtex-yank-pop))
      (should (string-search "Apple" (buffer-substring (mark) (point)))))))

(ert-deftest emacsvox-bibtex-yank-keeps-only-deliberate-marks ()
  "Check both BibTeX rings and both ways of copying without deleting."
  (require 'emacsvox-test-speech)
  (dolist (args '((bibtex-kill-field) (bibtex-kill-field (4))
                  (bibtex-kill-entry) (bibtex-kill-entry (4))
                  (bibtex-copy-field-as-kill) (bibtex-copy-entry-as-kill)))
    (with-temp-buffer
      (emacsvox-bibtex-test--records)
      (let* ((kill-ring '("OtherClipboard"))
             (field (memq (car args) '(bibtex-kill-field bibtex-copy-field-as-kill)))
             (cut (member args '((bibtex-kill-field) (bibtex-kill-entry))))
             (out (apply #'emacsvox-test--command-output args))
             (action (if cut "Cut" "Copied")))
        (should (string-search (concat action (if field " field title" " entry orchard"))
                               (car out)))
        (should (string-search (if cut "/delete-object." "/mark-object.") (car out)))
        (should-not (string-search "Apple" (car out)))
        (should (= 1 (length (nth 1 out))))
        (should (eq (if cut 'cut 'copy)
                    (plist-get (emacsvox-aural-concrete-plan-facts (car (nth 1 out)))
                               :kill-ring-result)))
        (goto-char (point-min))
        (search-forward "Orange")
        (emacsvox-bibtex-test--paste (emacsvox-test--command-output 'bibtex-yank))
        (should (equal kill-ring '("OtherClipboard")))
        (emacsvox-bibtex-test--review-copy)))))

(ert-deftest emacsvox-bibtex-pop-keeps-the-source-fields-marks ()
  "Copy the title directly from another entry in each direction."
  (require 'emacsvox-test-speech)
  (dolist (command '(bibtex-pop-previous bibtex-pop-next))
    (with-temp-buffer
      (emacsvox-bibtex-test--records)
      (when (eq command 'bibtex-pop-next)
        (goto-char (point-min))
        (insert "@Misc{other,\n  title = {Orange}\n}\n\n")
        (goto-char (point-min)))
      (search-forward "Orange")
      (let ((out (emacsvox-test--command-output command)))
        (emacsvox-bibtex-test--paste out)
        (should-not (string-search "From" (car out))))
      (should (save-excursion (beginning-of-line) (search-forward "Apple" (pos-eol) t)))
      (save-restriction
        (narrow-to-region (pos-bol) (pos-eol))
        (emacsvox-bibtex-test--review-copy)))))

(defun emacsvox-bibtex-test--summary-readings (&optional prefix)
  "Copy with PREFIX and review the saved text in a separate command.
Batch Emacs has no echo area.  Also check the original message in a frame."
  (let* ((interprogram-paste-function nil) (emacsvox-last-message nil)
         (out (emacsvox-test--command-output 'bibtex-copy-summary-as-kill prefix))
         (review (emacsvox-test--command-output 'emacsvox-speak-current-kill)))
    (if noninteractive (list review) (list out review))))

(ert-deftest emacsvox-bibtex-summary-retains-marks-through-formatting ()
  "Abbreviated titles, names and the year keep their own speech marks."
  (require 'emacsvox-test-speech)
  (dolist (item '(("Apricot" "Apric") ("North" "North") ("1997" "1997")))
    (with-temp-buffer
      (bibtex-mode)
      (setq-local voice-lock-mode t emacsvox-speak-messages t)
      (insert "@Misc{orchard,\n  title = {Apple } # \"Pear Apricot Jam\",\n"
              "  author = {Chris North},\n  year = {1997}\n}\n")
      (goto-char 1)
      (search-forward "Jam")
      (put-text-property (- (point) 3) (point) 'personality 'inaudible)
      (goto-char 1)
      (search-forward "Pear")
      (put-text-property (- (point) 4) (point) 'personality 'voice-animate)
      (goto-char 1)
      (search-forward (car item))
      (overlay-put (make-overlay (- (point) (length (car item))) (point)) 'secret t)
      (let* ((kill-ring nil) (kill-ring-yank-pointer nil)
             (interprogram-cut-function nil) (kill-transform-function nil)
             (readings (emacsvox-bibtex-test--summary-readings))
             (text (car kill-ring)))
        (should (string-search "North 1997: Apple Pear Apric Jam" text))
        (should (eq (get-text-property (string-search "Pear" text) 'personality text)
                    'voice-animate))
        (dolist (out readings)
          (should (string-search "Apple" (car out)))
          (should (string-search "hidden password" (car out)))
          (should-not (string-search "Jam" (car out)))
          (dolist (part (cons (car out) (cddr out)))
            (should-not (string-search (cadr item) part))))))))

(ert-deftest emacsvox-bibtex-copy-url-retains-the-chosen-address ()
  "The prefix copy puts the usable URL on the ring with a partial mask."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (bibtex-mode)
    (setq-local emacsvox-speak-messages t)
    (insert "@Misc{market,\n  title = {South},\n"
            "  url = {https://example.invalid/South/Cider}\n}\n")
    (search-backward "South")
    (overlay-put (make-overlay (point) (+ 5 (point))) 'secret t)
    (let* ((kill-ring nil) (kill-ring-yank-pointer nil)
           (kill-transform-function nil) (interprogram-cut-function nil)
           (readings (emacsvox-bibtex-test--summary-readings '(4))))
      (should (equal "https://example.invalid/South/Cider" (car kill-ring)))
      (dolist (out readings)
        (should (string-search "hidden password" (car out)))
        (should (string-search "Cider" (car out)))
        (should-not (string-search "South" (car out))))
      (should (get-text-property 24 'emacsvox-aural--password-source (car kill-ring))))))

(ert-deftest emacsvox-bibtex-read-only-cut-keeps-the-saved-entry-protected ()
  "BibTeX can save the entry before a deletion fails."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-bibtex-test--records)
    (save-excursion
      (search-forward "Orange")
      (emacsvox-test--command-output 'bibtex-copy-entry-as-kill))
    (let ((buffer-read-only t)
          (before (buffer-string)))
      (should-error (emacsvox-test--command-output 'bibtex-kill-entry)
                    :type 'buffer-read-only)
      (should (equal before (buffer-string))))
    (search-forward "Orange")
    (emacsvox-test--command-output 'bibtex-yank)
    (should (string-search "orchard" (buffer-substring (mark) (point))))
    (emacsvox-bibtex-test--review-copy)))

(ert-deftest emacsvox-bibtex-protects-field-source-url-and-cross-reference ()
  "Use BibTeX's real From, Browse and completion messages in a frame."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (dolist (case '((bibtex-url "South" "Cider")
                  (bibtex-pop-previous "orchard" "From")
                  (completion-at-point "Pear" "Apple")))
    (with-temp-buffer
      (bibtex-mode)
      (setq-local emacsvox-speak-messages t)
      (insert "@Misc{orchard,\n  title = {Apple Pear Jam},\n"
              "  author = {Chris North},\n  year = {2026},\n  url = {https://example.invalid/South/Cider}\n}\n\n"
              "@Misc{market,\n  title = {Orange},\n  crossref = {orchard}\n}\n")
      (goto-char (point-min))
      (search-forward (nth 1 case))
      (overlay-put (make-overlay (- (point) (length (nth 1 case))) (point))
                   'secret t)
      (pcase (car case)
        ('bibtex-pop-previous (search-forward "Orange"))
        ('completion-at-point (search-forward "orchard")))
      (let ((blink-matching-delay 0) (emacsvox-last-message nil) address
            (completion-styles '(basic)) (completion-cycle-threshold nil)
            (last-command nil) (bibtex-files nil))
        (cl-letf (((symbol-function 'browse-url)
                   (lambda (url &rest _) (setq address url))))
          (let ((out (emacsvox-test--command-output (car case))))
            (when (eq (car case) 'bibtex-url)
              (should (equal address "https://example.invalid/South/Cider")))
            (when (eq (car case) 'bibtex-pop-previous)
              (should (string-search "title = {Apple Pear Jam}" (thing-at-point 'line)))
              (should (string-search "/yank-object." (car out)))
              (should (string-search "Apple" (car out)))
              (should (= 1 (length (nth 1 out)))))
            (should (string-search (nth 2 case) (car out)))
            (should (string-search "hidden password" (car out)))
            (dolist (part (cons (car out) (cddr out)))
              (should-not (string-search (nth 1 case) part)))))))))

(provide 'emacsvox-bibtex-tests)
;;; emacsvox-bibtex-tests.el ends here
