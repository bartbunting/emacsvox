;;; emacsvox-evil-tests.el --- Evil advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'evil)
(require 'hippie-exp)
(require 'dabbrev)
(load (expand-file-name "../lisp/integrations/emacsvox-evil.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-evil-prefix-recovery-keeps-displaced-command ()
  "Evil keeps its displaced command reachable without corrupting speech keys."
  (dolist (prefix '("C-e" "C-c e" "<f12> <f11>"))
    (let ((emacsvox-prefix (kbd prefix))
          (emacsvox-keymap (copy-keymap emacsvox-keymap))
          (map (make-sparse-keymap)))
      (cl-letf (((symbol-function 'emacsvox-keymap) emacsvox-keymap))
        (define-key map emacsvox-prefix 'evil-scroll-line-down)
        (dotimes (_ 2) (emacsvox-evil-fix-emacsvox-prefix map))
        (should (eq (lookup-key map emacsvox-prefix) 'emacsvox-keymap))
        (should (eq (lookup-key map (vconcat emacsvox-prefix "e"))
                    'evil-scroll-line-down))
        (should (eq (lookup-key emacsvox-keymap (kbd "C-c"))
                    'emacsvox-selective-display))
        (unless (equal prefix "C-c e")
          (should (eq (lookup-key map (vconcat emacsvox-prefix emacsvox-prefix))
                      'evil-scroll-line-down)))))))

(ert-deftest emacsvox-evil-prefix-recovery-ignores-incomplete-sequences ()
  "A shorter mode command is not a displaced command at the full prefix."
  (let ((emacsvox-prefix (kbd "C-c e"))
        (map (make-sparse-keymap)))
    (define-key map (kbd "C-c") 'ignore)
    (emacsvox-evil-fix-emacsvox-prefix map)
    (should (eq (lookup-key map (kbd "C-c")) 'ignore))))

(ert-deftest emacsvox-evil-advice-is-current-and-direct ()
  "Current Evil targets use native advice directly."
  (dolist (entry emacsvox-evil--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-evil-feedback-is-target-aware ()
  "Only the matching interactive Evil movement command speaks."
  (let ((ems--interactive-fn-name 'evil-next-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-evil-previous-line-after)
      (emacsvox--advice-evil-next-line-after))
    (should (equal events '(line)))))

(defun emacsvox-evil-test--delete (keys &optional kind)
  "Run KEYS in an Evil buffer of KIND and return its text and delete reports."
  (require 'eww)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (pcase kind
        ('password
         (eww-form-text
          '(input ((type . "password") (value . "aZebraSample") (size . "12")))))
        ('empty nil)
        (_ (insert "aZebra Sample\nNext\n")))
      (evil-local-mode 1)
      (evil-normal-state)
      (goto-char (if (eq kind 'empty) 1 3))
      (when (eq kind 'hidden)
        (overlay-put (make-overlay 1 7) 'invisible t))
      (let ((buffer-read-only (eq kind 'readonly))
            (interprogram-cut-function nil) (select-enable-clipboard nil)
            (select-enable-primary nil) kill-ring kill-ring-yank-pointer
            (emacsvox-delayed-phonetic-mode nil)
            (emacsvox-speak-messages nil)
            speech)
        (cl-letf (((symbol-function 'tts-notify) #'ignore)
                  ((symbol-function 'emacsvox-icon)
                   (lambda (icon) (when (eq icon 'delete-object) (push icon speech))))
                  ((symbol-function 'tts-letter)
                   (lambda (text) (push text speech)))
                  ((symbol-function 'tts-speak)
                   (lambda (text) (push text speech)))
                  ((symbol-function 'emacsvox-speak-edit-operation)
                   (lambda (op)
                     (push (list emacsvox-aural-submission-module op) speech)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest options)
                     (push (list text
                                 (or (plist-get options :module)
                                     emacsvox-aural-submission-module)
                                 (plist-get options :occasion)
                                 (plist-get (plist-get options :facts) :edit-operation))
                           speech))))
          (if buffer-read-only
              (should-error (execute-kbd-macro (kbd keys)) :type 'buffer-read-only)
            (execute-kbd-macro (kbd keys))))
        (cons (buffer-substring-no-properties (point-min) (point-max))
              (nreverse speech))))))

(ert-deftest emacsvox-evil-deletion-reports-only-what-was-removed ()
  "Preserve single character order and report the full counted range."
  (dolist (case '(("x" "aZbra Sample\nNext\n" "e" (evil deletion))
                  ("X" "aebra Sample\nNext\n" "Z" (evil deletion))
                  ("2 x" "aZra Sample\nNext\n" ("eb" evil edit deletion))
                  ("2 X" "ebra Sample\nNext\n" ("aZ" evil edit deletion))
                  ("d w" "aZSample\nNext\n" ("ebra " evil edit deletion))
                  ("d d" "Next\n" ("aZebra Sample\n" evil edit deletion))
                  ("D" "aZ\nNext\n" ("ebra Sample" evil edit deletion))
                  ("v l d" "aZra Sample\nNext\n" "b" ("eb" evil edit deletion))))
    (ert-info ((car case))
      (should (equal (emacsvox-evil-test--delete (car case)) (cdr case))))))

(ert-deftest emacsvox-evil-deletion-does-not-confirm-a-failed-edit ()
  "An empty range or read-only failure cannot announce a deletion."
  (dolist (keys '("x" "X" "2 x" "d w" "d d" "D"))
    (ert-info (keys)
      (should (equal (emacsvox-evil-test--delete keys 'readonly)
                     '("aZebra Sample\nNext\n")))))
  (should (equal (emacsvox-evil-test--delete "x" 'empty) '("" "End of buffer")))
  (dolist (keys '("D" "d w" "d d"))
    (ert-info (keys)
      (should (equal (emacsvox-evil-test--delete keys 'empty) '(""))))))

(ert-deftest emacsvox-evil-deletion-protects-hidden-and-masked-characters ()
  "No part of a protected selection should reach the character reader."
  (dolist (keys '("x" "X" "2 x" "2 X"))
    (ert-info (keys)
      (should (equal (cdr (emacsvox-evil-test--delete keys 'password))
                     '("dot" (evil deletion))))
      (should (equal (cdr (emacsvox-evil-test--delete keys 'hidden))
                     '(("Deleted hidden text" evil edit deletion)))))))

(ert-deftest emacsvox-evil-block-deletion-keeps-rows-separate ()
  "Two disjoint rows should not sound like a single word."
  (let ((result (emacsvox-evil-test--delete "C-v j l d")))
    (should (equal (car result) "aZra Sample\nNe\n"))
    (should (equal (car (last result)) '("eb\nxt" evil edit deletion)))))

(ert-deftest emacsvox-evil-completion-calls-original-once ()
  "Native Evil completion advice preserves result and invocation count."
  (with-temp-buffer
    (insert "hel")
    (goto-char (point-max))
    (let ((ems--interactive-fn-name 'evil-complete-next)
          (calls 0)
          spoken)
      (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (setq spoken text))))
        (should
         (eq 'result
             (emacsvox--advice-evil-complete-next-around
              (lambda (&rest _)
                (cl-incf calls)
                (insert "p")
                'result))))
      (should (= calls 1))
      (should (equal spoken "help"))))))

(ert-deftest emacsvox-evil-silences-temporary-state-changes ()
  "Commands such as character Help can visit Emacs state and return."
  (with-temp-buffer
    (evil-local-mode 1)
    (evil-normal-state)
    (let (events)
      (cl-letf (((symbol-function 'tts-notify)
                 (lambda (text &rest _) (push text events)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push icon events))))
        (evil-with-state emacs (should (eq evil-state 'emacs)))
        (should (eq evil-state 'normal))
        (should-not events)
        (call-interactively #'evil-emacs-state)
        (should (eq evil-state 'emacs))
        (should (equal events '("Changing state from normal to emacs"
                                select-object)))))))

(ert-deftest emacsvox-evil-character-motion-protects-passwords ()
  "Use the masked character reader on both sides of point."
  (require 'eww)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eww-form-text '(input ((type . "password") (value . "Zebra"))))
      (evil-local-mode 1)
      (evil-normal-state)
      (goto-char 2)
      (let ((emacsvox-delayed-phonetic-mode nil) speech)
        (cl-letf (((symbol-function 'tts-letter)
                   (lambda (text) (push text speech)))
                  ((symbol-function 'tts-speak)
                   (lambda (text)
                     (push (list text emacsvox-aural-submission-module
                                 emacsvox-aural-submission-occasion)
                           speech))))
          (execute-kbd-macro (kbd "l h")))
        (should (= (point) 2))
        (should (equal speech '(("dot" evil navigation) ("dot" evil navigation))))))))

(ert-deftest emacsvox-evil-graphical-character-motion-crosses-hidden-text ()
  "Wait for point adjustment and keep the Evil context on a deferred review."
  (skip-unless (display-graphic-p))
  (dolist (case '(("l" 1 7 "Q") ("h" 7 1 "a")))
    (pcase-let ((`(,keys ,start ,end ,expected) case))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "aZebraQ")
          (evil-local-mode 1)
          (evil-normal-state)
          (overlay-put (make-overlay 2 7) 'invisible t)
          (goto-char start)
          (redisplay t)
          (let ((emacsvox-delayed-phonetic-mode nil) speech)
            (cl-letf (((symbol-function 'tts-letter)
                       (lambda (text)
                         (push (list text emacsvox-aural-submission-module) speech)))
                      ((symbol-function 'tts-speak)
                       (lambda (text) (push text speech))))
              (execute-kbd-macro (kbd keys))
              (sleep-for 0.02))
            (should (= (point) end))
            (should (equal speech (list (list expected 'evil))))))))))

(ert-deftest emacsvox-evil-operator-does-not-read-a-temporary-destination ()
  "The motion used to yank a word or character does not move the cursor."
  (dolist (keys '("y w" "y l"))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "Zebra Sample")
        (evil-local-mode 1)
        (evil-normal-state)
        (goto-char 1)
        (let ((interprogram-cut-function nil) (select-enable-clipboard nil)
              (select-enable-primary nil) kill-ring kill-ring-yank-pointer reports)
          (cl-letf (((symbol-function 'emacsvox-speak-word)
                     (lambda (&rest _) (push 'word reports)))
                    ((symbol-function 'emacsvox-speak-char)
                     (lambda (&rest _) (push 'char reports)))
                    ((symbol-function 'emacsvox-speak-this-char)
                     (lambda (&rest _) (push 'character reports)))
                    ((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts-notify) #'ignore))
            (execute-kbd-macro (kbd keys)))
          (should (= (point) 1))
          (should (equal (car kill-ring) (if (equal keys "y w") "Zebra " "Z")))
          (should-not reports))))))

(ert-deftest emacsvox-evil-expansion-protects-fields-and-reports-the-replacement ()
  "Use Evil's word and line commands with the native expansion functions."
  (require 'eww)
  (dolist (command '(evil-complete-next evil-complete-previous
                     evil-complete-next-line evil-complete-previous-line))
    (dolist (kind '(plain password hidden))
      (ert-info ((format "%s %s" command kind))
        (with-temp-buffer
          (eww-form-text
           `(input ((type . ,(if (eq kind 'password) "password" "text"))
                    (value . "Mango") (size . "24"))))
          (when (eq kind 'hidden)
            (overlay-put (make-overlay (point-min) (point-max)) 'invisible t))
          (goto-char (point-max))
          (insert "\nMangoSample")
          (goto-char (+ (point-min) 5))
          (let* ((this-command command) last-command
                 (evil-complete-all-buffers nil)
                 (dabbrev-check-all-buffers nil) (dabbrev-check-other-buffers nil)
                 (evil-complete-next-line-func
                  (lambda (arg)
                    (let ((hippie-expand-try-functions-list '(try-expand-line)))
                      (hippie-expand arg))))
                 (evil-complete-previous-line-func evil-complete-next-line-func)
                 (he-num -1) (he-string-beg (make-marker)) (he-string-end (make-marker))
                 speech)
            (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                      ((symbol-function 'tts-speak)
                       (lambda (text) (push text speech)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest options)
                         (push (list text (plist-get options :module)
                                     (plist-get options :facts)) speech))))
              (call-interactively command))
            (should (equal (buffer-substring-no-properties (point-min) (point))
                           "MangoSample"))
            (if (eq kind 'plain)
                (should (equal speech '(("MangoSample" evil
                                         (:role candidate :events (completion-input-updated))))))
              (should-not (string-search "Mango" (prin1-to-string speech))))))))))

(defun emacsvox-evil-test--paste (keys &optional exclude-all)
  "Paste with KEYS into a draft and check every copy by reading the line.
EXCLUDE-ALL asks the ordinary paste handler to strip text properties."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (text-mode)
      (evil-local-mode 1)
      (evil-normal-state)
      (insert "Top Oranges " (propertize "Plums" 'personality 'inaudible)
              " " (propertize "Gold" 'personality 'voice-animate) "\nApple Pie\n")
      (if exclude-all (overlay-put (make-overlay 5 12) 'secret t)
        (put-text-property 5 12 'secret t))
      (goto-char 1)
      (let ((interprogram-cut-function nil) (interprogram-paste-function nil)
            (select-enable-clipboard nil) (select-enable-primary nil)
            (select-active-regions nil) (yank-excluded-properties
                                         (if exclude-all t yank-excluded-properties))
            (voice-lock-mode t) (emacsvox-speak-messages nil)
            (kill-ring nil) (kill-ring-yank-pointer nil) (register-alist nil))
        (emacsvox-test--command-output
         (lambda () (interactive)
           (execute-kbd-macro (kbd "y $"))
           (when (string-prefix-p "\"" keys)
             (evil-set-register ?a (car kill-ring))
             (kill-new "Other"))
           (goto-char 1)
           (forward-line 1)
           (forward-char 2)
           (execute-kbd-macro (kbd keys))))
        (let* ((word "Top Oranges Plums Gold")
               (part (if (string-prefix-p "2" keys) (concat word word) word)))
          (should (equal (buffer-substring-no-properties (pos-bol) (pos-eol))
                         (cond ((string-prefix-p "v" keys) (concat "Ap" part "e Pie"))
                               ((string-suffix-p "P" keys) (concat "Ap" part "ple Pie"))
                               (t (concat "App" part "le Pie")))))
          (let ((review (emacsvox-test--command-output 'emacsvox-speak-line)))
            (should-not (string-search "Oranges" (prin1-to-string review)))
            (should-not (string-search "Plums" (car review)))
            (should (string-search "Top" (car review)))
            (should (string-search "Pie" (car review)))
            (should (= (length (split-string (car review) "hidden password"))
                       (if (string-prefix-p "2" keys) 3 2)))))
        (goto-char (pos-bol))
        (while (search-forward "Gold" (pos-eol) t)
          (should (eq (get-text-property (1- (point)) 'personality) 'voice-animate))
          (should-not (get-text-property (point) 'personality)))))))

(ert-deftest emacsvox-evil-character-paste-keeps-speech-marks ()
  "Retain marks across the normal, repeated, Visual and register paste paths."
  (dolist (keys '("p" "P" "2 p" "v l p" "\" a p"))
    (ert-info (keys)
      (emacsvox-evil-test--paste keys)
      (emacsvox-evil-test--paste keys t))))

(ert-deftest emacsvox-evil-paste-imports-clipboard-once ()
  "A paste uses the clipboard value Evil read, even when it matches an older kill."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (evil-local-mode 1)
      (evil-normal-state)
      (let* ((calls 0)
             (kill-ring (list "Oranges"))
             (kill-ring-yank-pointer kill-ring)
             (interprogram-cut-function nil)
             (select-active-regions nil)
             (interprogram-paste-function
              (lambda ()
                (cl-incf calls)
                (propertize "Oranges" 'secret t))))
        (emacsvox-test--command-output 'evil-paste-before 2)
        (should (= calls 1))
        (should (equal (buffer-string) "OrangesOranges"))
        (should-not (string-search
                     "Oranges" (prin1-to-string
                                (emacsvox-test--command-output 'emacsvox-speak-line))))
        (let ((interprogram-paste-function nil)
              (kill-ring-yank-pointer (list "Oranges")))
          (setq kill-ring kill-ring-yank-pointer)
          (goto-char (point-max))
          (emacsvox-test--command-output 'evil-paste-before)
          (should-not (get-text-property (1- (point-max)) 'emacsvox-aural--password-source)))))))

(provide 'emacsvox-evil-tests)
;;; emacsvox-evil-tests.el ends here
