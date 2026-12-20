;;; emacsvox-register-tests.el --- Register advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated register advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'register)

(defconst emacsvox-test--register-direct-advice
  '((copy-to-register :after
     emacsvox--advice-copy-to-register-after)
    (point-to-register :after
     emacsvox--advice-point-to-register-after)
    (view-register :after
     emacsvox--advice-view-register-after)
    (jump-to-register :after
     emacsvox--advice-jump-to-register-after)
    (insert-register :after
     emacsvox--advice-insert-register-after)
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

(ert-deftest emacsvox-copy-to-register-uses-explicit-range ()
  "An interactive multi-line copy reports its native range and register."
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((ems--interactive-fn-name 'copy-to-register)
          notifications)
      (cl-letf (((symbol-function 'tts-notify)
                 (lambda (text &rest _)
                   (push text notifications))))
        (emacsvox--advice-copy-to-register-after
         ?r (point-min) (point-max)))
      (should
       (equal notifications
              '("Copied 3 lines to register r"))))))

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

(defun emacsvox-test--register-command (command key)
  "Run COMMAND with KEY as the answer to its register prompt."
  (require 'emacsvox-test-speech)
  (let ((unread-command-events (list key)))
    (emacsvox-test--command-output command)))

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
    (should-not (cadr (emacsvox-test--register-command 'view-register ?b)))
    (set-register ?a "Grapes")
    (let ((out (emacsvox-test--register-command 'view-register ?a)))
      (should (string-search "Grapes" (car out)))
      (should (string-search "/open-object." (car out)))
      (should (= 1 (length (cadr out))))
      (let ((context (emacsvox-aural-concrete-plan-context (caadr out))))
        (should (eq 'register (plist-get context :module)))
        (should (eq 'inspection (plist-get context :occasion)))))
    (let ((out (emacsvox-test--register-command 'view-register ?b)))
      (should-not (string-search "Grapes" (prin1-to-string out)))
      (should-not (string-search "/open-object." (car out))))))

(ert-deftest emacsvox-register-movement-enables-show-point ()
  "Register insertion and jumping speak with point highlighting enabled."
  (let ((ems--interactive-fn-name 'insert-register)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda ()
                 (push (list 'speak-line emacsvox-show-point) events))))
      (emacsvox--advice-jump-to-register-after)
      (emacsvox--advice-insert-register-after))
    (should
     (equal
      (nreverse events)
      '((icon yank-object) (speak-line t))))))

(provide 'emacsvox-register-tests)
;;; emacsvox-register-tests.el ends here
