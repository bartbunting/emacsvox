;;; emacsvox-speedbar-tests.el --- Speedbar advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Speedbar advice.

;;; Code:

(require 'ert)
(require 'speedbar)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-speedbar.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--speedbar-advice
  '((dframe-close-frame :around
                        emacsvox--advice-dframe-close-frame-around)
    (speedbar-next :around emacsvox--advice-speedbar-next-around)
    (speedbar-prev :around emacsvox--advice-speedbar-prev-around)
    (speedbar-do-function-pointer :around emacsvox-speedbar--activate)
    (speedbar-tag-find :after emacsvox--advice-speedbar-tag-find-after)
    (speedbar-find-file :after emacsvox--advice-speedbar-find-file-after)
    (speedbar-expand-line :around emacsvox--advice-speedbar-expand-line-around)
    (speedbar-contract-line :around
                            emacsvox--advice-speedbar-contract-line-around)
    (speedbar-up-directory :around
                           emacsvox--advice-speedbar-up-directory-around)
    (speedbar-restricted-next :around
                              emacsvox--advice-speedbar-restricted-next-around)
    (speedbar-restricted-prev :around
                              emacsvox--advice-speedbar-restricted-prev-around)
    (speedbar-make-button :after
                          emacsvox--advice-speedbar-make-button-after))
  "Current Emacs 31 Speedbar targets and their direct native advice.")

(ert-deftest emacsvox-speedbar-advice-is-directly-registered ()
  "Speedbar advice is attached directly to current Emacs 31 targets."
  (dolist (entry emacsvox-test--speedbar-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should-not (fboundp 'speedbar-close-frame)))

(ert-deftest emacsvox-speedbar-navigation-calls-original-once ()
  "Speedbar movement speaks after exactly one original call."
  (with-temp-buffer
    (insert "One\nTwo\nThree\nFour")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'speedbar-next)
          events)
      (cl-letf (((symbol-function 'emacsvox-speedbar--read-row)
                 (lambda (icon) (push (list icon (line-number-at-pos)) events))))
        (should
         (eq 'result
             (emacsvox--advice-speedbar-next-around
              (lambda (arg)
                (push (list 'original arg emacsvox-speak-messages) events)
                (forward-line arg)
                'result)
              3))))
      (should (equal (nreverse events) '((original 3 nil) (select-object 4)))))))

(ert-deftest emacsvox-speedbar-programmatic-navigation-runs-once ()
  "Programmatic Speedbar movement is quiet and calls the original once."
  (let ((calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-speedbar--read-row)
               (lambda (icon) (push icon events))))
      (should
       (eq
        'result
        (emacsvox--advice-speedbar-prev-around
         (lambda (arg)
           (setq calls (1+ calls))
           (should (= arg 2))
           'result)
         2))))
    (should (= calls 1))
    (should-not events)))

(ert-deftest emacsvox-speedbar-up-directory-calls-original-once ()
  "Directory movement preserves one original call and feedback order."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'speedbar-up-directory)
          events)
      (cl-letf (((symbol-function 'emacsvox-speedbar--read-row)
                 (lambda (icon) (push icon events))))
        (should
         (eq 'result
             (emacsvox--advice-speedbar-up-directory-around
              (lambda ()
                (push 'original events)
                (setq default-directory (expand-file-name "Garden/"))
                'result)))))
      (should (equal (nreverse events) '(original large-movement))))))

(ert-deftest emacsvox-speedbar-close-uses-current-dframe-command ()
  "Current Dframe close feedback is limited to a Speedbar invocation."
  (save-window-excursion
    (with-temp-buffer
      (let ((return (current-buffer)) events)
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (speedbar-mode)
          (cl-letf (((symbol-function 'emacsvox-speak--destination)
                     (lambda (icon &optional _) (push (list icon (window-buffer)) events))))
            (let ((dframe-controlled nil))
              (call-interactively #'dframe-close-frame)
              (should-not events))
            (let ((dframe-controlled (lambda (_arg) (switch-to-buffer return))))
              (call-interactively #'dframe-close-frame))
            (should (equal events (list (list 'close-object return))))))))))

(ert-deftest emacsvox-speedbar-expansion-cues-follow-the-result ()
  "Native expansion and keyboard clicks cue a changed indicator once."
  (with-temp-buffer
    (speedbar-mode)
    (let ((speedbar-use-images nil)
          (inhibit-read-only t)
          (voice-lock-mode t))
      (speedbar-make-tag-line
       'angle ?+
       (lambda (text &rest _)
         (speedbar-change-expand-button-char (if (string-search "+" text) ?- ?+)))
       nil (concat (propertize "Pear" 'secret t) " "
                   (propertize "Plum" 'personality 'inaudible))
       nil nil 'speedbar-directory-face 0)
      (goto-char (point-min))
      (pcase-dolist (`(,command ,cue)
                     '((speedbar-expand-line "open-object")
                       (speedbar-expand-line nil)
                       (speedbar-contract-line "close-object")
                       (speedbar-contract-line nil)
                       (speedbar-toggle-line-expansion "open-object")
                       (speedbar-toggle-line-expansion "close-object")
                       (speedbar-expand-line-descendants "open-object")
                       (speedbar-contract-line-descendants "close-object")
                       (speedbar-flush-expand-line "open-object")
                       (speedbar-toggle-line-expansion "close-object")
                       (emacsvox-speedbar-click "open-object")
                       (emacsvox-speedbar-click "close-object")))
        (let* ((out (emacsvox-test--command-output command))
               (wire (car out)))
          (emacsvox-test--check-live-only out "Pear")
          (should-not (string-search "Plum" wire))
          (dolist (sound '("open-object" "close-object"))
            (let ((pos (string-search sound wire)))
              (if (equal cue sound)
                  (should (and pos (< pos (string-search "Pear" wire))))
                (should-not pos)))))))))

(ert-deftest emacsvox-speedbar-return-without-target ()
  "Return on a heading or the empty final row does not visit anything."
  (with-temp-buffer
    (speedbar-mode)
    (let ((inhibit-read-only t) (emacsvox-speak-messages nil))
      (insert "Heading\n")
      (dolist (position (list (point-min) (point-max)))
        (goto-char position)
        (should-not (cadr (emacsvox-test--command-output #'speedbar-edit-line)))
        (should (= (point) position)))
      (should-not (cadr (emacsvox-test--command-output #'speedbar-toggle-line-expansion))))))

(ert-deftest emacsvox-speedbar-return-names-the-buffer ()
  "A buffer button can select a destination without opening a file."
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer (generate-new-buffer-name "Orchard"))
      (let ((dest (current-buffer)))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (speedbar-mode)
          (let ((speedbar-use-images nil) (inhibit-read-only t))
            (speedbar-make-tag-line
             'statictag ?> nil nil (buffer-name dest)
             (lambda (&rest _) (switch-to-buffer dest) t)
             nil 'speedbar-buffer-face 1))
          (goto-char (point-min))
          (let ((wire (car (emacsvox-test--command-output #'speedbar-edit-line))))
            (should (eq dest (window-buffer)))
            (should (= 2 (length (split-string wire "Orchard"))))
            (should (= 2 (length (split-string wire "/large-movement"))))))))))

(ert-deftest emacsvox-speedbar-return-reads-directory-button ()
  "Retain the selected label when entering a directory redraws the list."
  (with-temp-buffer
    (speedbar-mode)
    (let ((speedbar-use-images nil) (inhibit-read-only t)
          (voice-lock-mode t))
      (speedbar-make-tag-line
       'angle ?+ #'ignore nil (propertize "Orchard" 'secret t)
       (lambda (&rest _)
         (setq default-directory (expand-file-name "Orchard/"))
         (erase-buffer)
         (insert "Parent/...\n /Orchard/\n")
         (goto-char (point-min)))
       nil 'speedbar-directory-face 0)
      (goto-char (point-min))
      (let ((out (emacsvox-test--command-output #'speedbar-edit-line)))
        (should (string-suffix-p "Orchard/" default-directory))
        (emacsvox-test--check-live-only out "Orchard")
        (should-not (string-search "Parent" (car out)))
        (should (= 2 (length (split-string (car out) "/large-movement"))))))))

(ert-deftest emacsvox-speedbar-click-keeps-tag-position-and-reading ()
  "A tag handler owns its destination even at the very end of a buffer."
  (save-window-excursion
    (with-temp-buffer
      (insert "Final line")
      (let ((dest (current-buffer)))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (speedbar-mode)
          (let ((inhibit-read-only t))
            (insert "Heading\n")
            (speedbar-make-tag-line
             'statictag ?> nil nil "Tag"
             (lambda (&rest _)
               (switch-to-buffer dest)
               (goto-char (point-max))
               (emacsvox-speak-line))
             nil 'speedbar-tag-face 1))
          (goto-char 1)
          (let ((emacsvox-speak-messages nil))
            (emacsvox-test--command-output #'emacsvox-speedbar-click)
            (should (eq (window-buffer) (current-buffer)))
            (should (= (point) 1)))
          (forward-line 1)
          (let ((wire (car (emacsvox-test--command-output #'emacsvox-speedbar-click))))
            (should (eq dest (window-buffer)))
            (should (= (window-point) (with-current-buffer dest (point-max))))
            (should (= 1 (cl-count-if (lambda (line) (string-search "Final" line))
                                      (split-string wire "\n"))))))))))

(ert-deftest emacsvox-speedbar-button-uses-native-arguments ()
  "Button voiceification uses the explicit START, END, and FACE arguments."
  (with-temp-buffer
    (insert "button" (propertize "label" 'personality 'voice-animate))
    (let ((emacsvox-speedbar-file-personality 'file-voice))
      (emacsvox--advice-speedbar-make-button-after
       (point-min) (point-max) 'speedbar-file-face nil nil nil)
      (should (eq 'voice-animate (get-text-property 8 'personality)))
      (should
       (eq
        (get-text-property (point-min) 'personality)
        'file-voice)))))

(ert-deftest emacsvox-speedbar-reads-native-depth-and-expansion ()
  (with-temp-buffer
    (speedbar-mode)
    (let ((inhibit-read-only t))
      (speedbar-make-tag-line 'bracket ?- nil nil "Root" nil nil 'speedbar-directory-face 0)
      (speedbar-make-tag-line 'bracket ?+ nil nil "Child" nil nil 'speedbar-file-face 1))
    (goto-char (point-min))
    (let (spoken)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text)))
                ((symbol-function 'emacsvox-aural--submit-passage)
                 (lambda (text &optional _icon) (setq spoken text))))
        (emacsvox-speedbar-speak-line)
        (should (string-match-p (regexp-quote "[-] Root") spoken))
        (should-not (string-match-p "0:" spoken))
        (let ((ems--interactive-fn-name 'speedbar-next))
          (funcall-interactively #'speedbar-next 1))
        (should (equal (string-trim spoken) "Level 1. [+] Child"))))))

(provide 'emacsvox-speedbar-tests)
;;; emacsvox-speedbar-tests.el ends here
