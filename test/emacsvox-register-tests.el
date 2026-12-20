;;; emacsvox-register-tests.el --- Register advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated register advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'register)

(defconst emacsvox-test--register-direct-advice
  '((copy-to-register :around
     emacsvox--advice-copy-to-register-around)
    (point-to-register :after
     emacsvox--advice-point-to-register-after)
    (view-register :around
     emacsvox--advice-view-register-around)
    (jump-to-register :after
     emacsvox--advice-jump-to-register-after)
    (insert-register :around
     emacsvox--advice-yank-around)
    (window-configuration-to-register :after
     emacsvox--advice-window-configuration-to-register-after)
    (frameset-to-register :after
     emacsvox--advice-frameset-to-register-after)
    (frame-configuration-to-register :after
     emacsvox--advice-frame-configuration-to-register-after))
  "Register commands using individually named native advice.")

(ert-deftest emacsvox-register-advice-is-directly-registered ()
  "Migrated register advice uses native advice directly."
  (dolist (entry emacsvox-test--register-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-window-configuration-register-uses-explicit-register ()
  "Window configuration feedback reports its native register argument."
  (let ((ems--interactive-fn-name 'window-configuration-to-register)
        messages)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (apply #'format format-string arguments)
                  messages))))
      (emacsvox--advice-window-configuration-to-register-after ?w))
    (should
     (equal messages
            '("Copied window configuration to register w")))))

(ert-deftest emacsvox-frame-register-feedback-is-target-aware ()
  "Only the matching frame configuration command announces its register."
  (let ((ems--interactive-fn-name 'frameset-to-register)
        messages)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (apply #'format format-string arguments)
                  messages))))
      (emacsvox--advice-frame-configuration-to-register-after ?f)
      (emacsvox--advice-frameset-to-register-after ?s))
    (should
     (equal messages
            '("Copied frame  configuration to register s")))))

(ert-deftest emacsvox-point-to-register-feedback-reflects-prefix ()
  "A prefix reports frame storage instead of speaking the current line."
  (let ((ems--interactive-fn-name 'point-to-register)
        (current-prefix-arg '(4))
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events)))
              ((symbol-function 'message)
               (lambda (text) (push (list 'message text) events))))
      (emacsvox--advice-point-to-register-after))
    (should
     (equal
      (nreverse events)
      '((icon mark-object)
        (message "Stored current frame configuration"))))))

(defmacro emacsvox-test--with-register-output (&rest body)
  "Keep the register list and the output buffer private during BODY."
  (declare (indent 0))
  `(let ((previous (get-buffer "*Output*"))
         (register-alist nil)
         (register-preview-delay nil)
         (register--read-with-preview-function #'register-read-with-preview-traditional)
         (emacsvox-speak-messages nil))
     (save-window-excursion
       (when previous
         (with-current-buffer previous (rename-buffer " *saved register output*" t)))
       (unwind-protect (progn ,@body)
         (when-let* ((output (get-buffer "*Output*"))) (kill-buffer output))
         (when previous (with-current-buffer previous (rename-buffer "*Output*")))))))

(defun emacsvox-test--register-command (command key &optional prefix)
  "Run COMMAND with PREFIX and KEY as the answer to its register prompt."
  (require 'emacsvox-test-speech)
  (let ((unread-command-events (list key)))
    (emacsvox-test--command-output command prefix)))

(ert-deftest emacsvox-copy-to-register-confirms-the-actual-edit ()
  "Use the original selection even if the cut leaves different lines or no text."
  (emacsvox-test--with-register-output
    (pcase-dolist (`(,text ,tail ,prefix ,cut ,expected)
                   '(("one\ntwo\nthree\n" "" nil nil "Copied 3 lines")
                     ("Pear\nLime\n" "" (4) t "Cut 2 lines")
                     ("Pear\nLime\n" "Remaining text" (4) t "Cut 2 lines")
                     ("Peach" "" (4) t "Cut 5 characters")
                     ("x" "" 0 t "Cut 1 character")
                     ("Red" "" (4) nil "Copied 3 characters")))
      (ert-info ((format "%S with %S" text prefix))
        (with-temp-buffer
          (let ((select-active-regions nil) (kill-ring '("Previous"))
                (emacsvox-last-message nil))
            (insert text tail)
            (goto-char (1+ (length text)))
            (push-mark (point-min) t t)
            (when (and prefix (not cut))
              ;; A mode can supply the selection without removing it.
              (setq-local region-extract-function
                          (lambda (_method) (buffer-substring (mark) (point)))))
            (let* ((command (key-binding (kbd "C-x r s")))
                   (out (emacsvox-test--register-command command ?r prefix))
                   (plan (caadr out))
                   (facts (emacsvox-aural-concrete-plan-facts plan))
                   (context (emacsvox-aural-concrete-plan-context plan))
                   (report (concat expected " to register r")))
              (should (equal (buffer-string) (if cut tail (concat text tail))))
              (should (equal (get-register ?r) text))
              (should (equal kill-ring '("Previous")))
              (should (string-search report (car out)))
              (should (equal emacsvox-last-message report))
              (should (= 1 (length (cadr out))))
              (should (eq (plist-get context :module) 'register))
              (should (eq (plist-get context :occasion) (if cut 'edit 'state-change)))
              (should (equal (plist-get facts :events)
                             (if cut '(object-changed) '(operation-completed))))
              (should-not (plist-get facts :kill-ring-result))
              (should (eq (plist-get facts :edit-operation) (and cut 'deletion)))
              (should (eq cut (and (string-match-p "^t [0-9]" (car out)) t))))))))))

(ert-deftest emacsvox-register-cut-keeps-masks-through-review ()
  "Name a punctuation register and retain the speech mask after deleting its source."
  (emacsvox-test--with-register-output
    (with-temp-buffer
      (insert "Pear and Plum")
      (overlay-put (make-overlay 1 5) 'secret ?*)
      (push-mark (point-min) t t)
      (let ((out (emacsvox-test--register-command 'copy-to-register ?\; '(4))))
        (should (zerop (buffer-size)))
        (should (equal (get-register ?\;) "Pear and Plum"))
        (should (string-search "Cut 13 characters to register semicolon" (car out)))
        (should-not (string-search "Pear" (prin1-to-string out)))))
    (let ((out (emacsvox-test--register-command 'view-register ?\;)))
      (should (string-search "hidden password and Plum" (car out)))
      (should-not (string-search "Pear" (prin1-to-string out))))))

(ert-deftest emacsvox-register-cut-refusal-keeps-the-original-error ()
  "A read-only selection leaves the register alone without confirming a cut."
  (emacsvox-test--with-register-output
    (with-temp-buffer
      (insert "Pear")
      (push-mark (point-min) t t)
      (set-register ?r "Previous")
      (let ((emacsvox-last-message nil) (buffer-read-only t))
        (should-error (emacsvox-test--register-command 'copy-to-register ?r '(4))
                      :type 'buffer-read-only)
        (should (equal (buffer-string) "Pear"))
        (should (equal (get-register ?r) "Previous"))
        (should-not (string-search "to register r" (or emacsvox-last-message "")))))))

(ert-deftest emacsvox-register-description-follows-the-displayed-copy ()
  "An ordinary fold stays in the source.  Speech masks survive printing."
  (require 'emacsvox-speak)
  (emacsvox-test--with-register-output
    (with-temp-buffer
      (insert "Fruit Lime Mango Pie")
      (overlay-put (make-overlay 7 11) 'invisible t)
      (overlay-put (make-overlay 12 17) 'secret ?*)
      (set-mark (point-min))
      (activate-mark)
      (emacsvox-test--register-command 'copy-to-register ?a)
      (should (invisible-p 7)))
    (let ((saved (copy-sequence (get-register ?a))))
      (should (equal saved "Fruit Lime Mango Pie"))
      (dolist (yank-excluded-properties (list yank-excluded-properties t))
        (let ((out (emacsvox-test--register-command 'view-register ?a)))
          (should (string-search "Fruit Lime" (car out)))
          (should (string-search "Pie" (car out)))
          (should-not (string-search "Mango" (prin1-to-string out)))
          (with-current-buffer "*Output*"
            (goto-char (point-min))
            (search-forward "Fruit Lime")
            (let ((review (emacsvox-test--command-output 'emacsvox-speak-line)))
              (should (string-search "hidden password" (car review)))
              (should-not (string-search "Mango" (prin1-to-string review)))))))
      (should (equal-including-properties (get-register ?a) saved))
      (with-temp-buffer
        (let ((out (emacsvox-test--register-command 'insert-register ?a)))
          (should (equal (buffer-string) saved))
          (should-not (string-search "Mango" (prin1-to-string out))))))))

(ert-deftest emacsvox-register-description-covers-rectangles-and-short-previews ()
  "Read the printed excerpt of text and rectangular registers with their marks."
  (require 'emacsvox-test-speech)
  (require 'emacsvox-speak)
  (emacsvox-test--with-register-output
    (let ((text (concat "  " (propertize "Red" 'personality 'inaudible) " "
                        (propertize "Pear" 'secret t) " Fresh from the orchard")))
      (set-register ?t text)
      (set-register ?r (list text "Other row" text))
      (set-register ?n 117)
      (set-register ?p (concat (propertize "Plum" 'personality 'voice-animate)
                               "\n" (propertize "Plum" 'secret t)))
      (let ((sample (register-describe-oneline ?p)))
        (should (string-search "Plum" (emacsvox-aural--feedback-copy sample)))
        (should (eq 'voice-animate
                    (get-text-property (string-search "Plum" sample) 'personality sample))))
      (dolist (key '(?t ?r))
        (let ((sample (register-describe-oneline key)))
          (should (string-search "Fresh" sample))
          (should-not (string-search "Pear" (emacsvox-aural--feedback-copy sample)))
          (should (eq 'inaudible
                      (get-text-property (string-search "Red" sample) 'personality sample)))))
      (list-registers)
      (with-current-buffer "*Output*"
        (let ((visible (emacsvox-aural--feedback-copy (buffer-string))))
          (should (string-search "117" visible))
          (should (string-search "Fresh" visible))
          (should-not (string-search "Pear" visible))))
      (let ((out (emacsvox-test--register-command 'view-register ?r)))
        (should (string-search "Other row" (car out)))
        (should-not (string-search "Pear" (prin1-to-string out)))
        (should-not (string-search "Red" (car out)))))))

(ert-deftest emacsvox-register-filters-preserve-masks-without-carrying-folds ()
  "Plain text copies keep secrets and leave the original fold at the source."
  (require 'emacsvox-speak)
  (emacsvox-test--with-register-output
    (dolist (command '(copy-to-register append-to-register prepend-to-register))
      (ert-info ((symbol-name command))
        (let ((calls 0) (register-separator nil) (register-alist nil))
          (set-register ?p "Old ")
          (with-temp-buffer
            (insert "Fruit Lime Mango Pie")
            (overlay-put (make-overlay 7 11) 'invisible t)
            (put-text-property 12 17 'secret t)
            (setq-local filter-buffer-substring-function
                        (lambda (start end _delete)
                          (cl-incf calls)
                          (buffer-substring-no-properties start end)))
            (set-mark (point-min))
            (activate-mark)
            (emacsvox-test--register-command command ?p))
          (should (= 1 calls))
          (should (equal (get-register ?p)
                         (pcase command
                           ('copy-to-register "Fruit Lime Mango Pie")
                           ('append-to-register "Old Fruit Lime Mango Pie")
                           ('prepend-to-register "Fruit Lime Mango PieOld "))))
          (with-temp-buffer
            (let ((out (emacsvox-test--register-command 'insert-register ?p)))
              (should (equal (buffer-string) (get-register ?p)))
              (should (string-search "Fruit Lime" (car out)))
              (should-not (string-search "Mango" (prin1-to-string out)))))
          (let ((out (emacsvox-test--register-command 'view-register ?p)))
            (should (string-search "Fruit Lime" (car out)))
            (should-not (string-search "Mango" (prin1-to-string out)))))))))

(ert-deftest emacsvox-view-register-never-replays-stale-output ()
  "An empty register has no output buffer to read or announce as open."
  (emacsvox-test--with-register-output
    (should (string-search "Register b is empty"
                           (car (emacsvox-test--register-command 'view-register ?b))))
    (set-register ?a "Grapes")
    (let ((out (emacsvox-test--register-command 'view-register ?a)))
      (should (string-search "Grapes" (car out)))
      (should (string-search "/open-object." (car out)))
      (should (= 1 (length (cadr out))))
      (let ((context (emacsvox-aural-concrete-plan-context (caadr out))))
        (should (eq 'register (plist-get context :module)))
        (should (eq 'inspection (plist-get context :occasion)))))
    (dolist (emacsvox-speak-messages '(nil t))
      (dotimes (_ 2)
        (let* ((out (emacsvox-test--register-command 'view-register ?b))
               (wire (car out))
               (report "Register b is empty"))
          (should (= 2 (length (split-string wire report nil))))
          (should (equal emacsvox-last-message report))
          (should-not (string-search "Grapes" (prin1-to-string out)))
          (should-not (string-search "/open-object." wire))
          (should (string-search ":module register" (nth 2 out))))))))

(ert-deftest emacsvox-register-insertion-reads-the-result-in-either-direction ()
  "Check the actual text and point after `C-x r i' with and without a prefix."
  (emacsvox-test--with-register-output
    (let ((command (key-binding (kbd "C-x r i")))
          (kill-ring '("Previous")) (select-active-regions nil))
      (dolist (prefix '(nil (4)))
        (pcase-dolist (`(,value ,inserted ,expected)
                       '(("Lime\nPeach\n" "Lime\nPeach\n" "Lime.*Peach")
                         ("Lime\nPeach" "Lime\nPeach" "Lime.*Peach")
                         ("Pears" "Pears" "Pears")
                         (137 "137" "137")
                         ("" "" "Nothing pasted")))
          (ert-info ((format "%S with %S" value prefix))
            (with-temp-buffer
              (insert "WestEast")
              (goto-char 5)
              (set-register ?r value)
              (let* ((emacsvox-speak-messages (not prefix))
                     (out (emacsvox-test--register-command command ?r prefix))
                     (wire (car out))
                     ;; The register prompt can also have its own plans.
                     (plan (car (last (cadr out))))
                     (context (emacsvox-aural-concrete-plan-context plan)))
                (should (equal (buffer-string) (concat "West" inserted "East")))
                (should (= 5 (if prefix (point) (mark))))
                (should (= (+ 5 (length inserted)) (if prefix (mark) (point))))
                (should (equal kill-ring '("Previous")))
                (should (equal (get-register ?r) value))
                (should (= 1 (cl-count 'register (cadr out)
                                       :key (lambda (p)
                                              (plist-get (emacsvox-aural-concrete-plan-context p)
                                                         :module)))))
                (should (eq 'register (plist-get context :module)))
                (should (string-match-p expected (string-replace "\n" " " wire)))
                (dolist (text (cons wire (cddr out)))
                  (should-not (string-match-p "West\\|East\\|Previous" text)))
                (if (string-empty-p inserted)
                    (should-not (string-search "/yank-object." wire))
                  (should (eq 'edit (plist-get context :occasion)))
                  (should (equal '(object-changed)
                                 (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
                  (should (= 2 (length (split-string wire "/yank-object\\.")))))))))))))

(ert-deftest emacsvox-register-insertion-respects-row-bounds-and-the-paste-limit ()
  "Read the inserted pieces of a rectangle, skipping padding and existing text."
  (require 'rect)
  (emacsvox-test--with-register-output
    (dolist (prefix '(nil (4)))
      (dolist (kind '(small large secret transformed))
        (ert-info ((format "%s with %S" kind prefix))
          (with-temp-buffer
            (insert "WestEast\nWestEast\nW")
            (goto-char 5)
            (set-register ?r (list "Lime" (if (eq kind 'secret)
                                             (propertize "Pear" 'secret t)
                                           "Pear")
                                   "Plum"))
            (let* ((ems--large-text-size (if (eq kind 'large) 12 13))
                   (yank-excluded-properties t)
                   (yank-transform-functions (and (eq kind 'transformed) '(upcase)))
                   (out (emacsvox-test--register-command (key-binding (kbd "C-x r i"))
                                                        ?r prefix))
                   (wire (car out))
                   (case-fold-search nil))
              (should (equal (buffer-string)
                             (if (eq kind 'transformed) "WestLIMEEast\nWestPEAREast\nW   PLUM"
                               "WestLimeEast\nWestPearEast\nW   Plum")))
              (should (= (if prefix (point) (mark)) 5))
              (should (= (if prefix (mark) (point)) (point-max)))
              (should (= 1 (length (cadr out))))
              (should (string-search "/yank-object." wire))
              (dolist (text (cons wire (cddr out)))
                (should-not (string-match-p "West\\|East" text))
                (when (eq kind 'secret) (should-not (string-search "Pear" text))))
              (should
               (string-match-p
                (pcase kind
                  ('large "Pasted 12 characters")
                  ('secret "Lime.*dot.*Plum")
                  ('transformed "LIME.*PEAR.*PLUM")
                  (_ "Lime.*Pear.*Plum"))
                (string-replace "\n" " " wire))))))))))

(ert-deftest emacsvox-register-jump-enables-show-point ()
  "A jump to a marker reads the destination with point highlighting."
  (emacsvox-test--with-register-output
    (with-temp-buffer
      (insert "Lime Peach")
      (set-register ?r (copy-marker 6))
      (let (where)
        (cl-letf (((symbol-function 'emacsvox-speak-line)
                   (lambda (&rest _) (push (list (point) emacsvox-show-point) where))))
          (emacsvox-test--register-command 'jump-to-register ?r))
        (should (equal where '((6 t))))))))

(provide 'emacsvox-register-tests)
;;; emacsvox-register-tests.el ends here
