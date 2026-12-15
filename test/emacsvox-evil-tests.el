;;; emacsvox-evil-tests.el --- Evil advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'evil)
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

(ert-deftest emacsvox-evil-delete-uses-native-arguments ()
  "Evil deletion feedback uses its explicit BEG and END arguments."
  (let ((ems--interactive-fn-name 'evil-delete)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-region)
               (lambda (beg end) (push (list beg end) events))))
      (emacsvox--advice-evil-delete-before 3 8))
    (should (equal (nreverse events) '(delete-object (3 8))))))

(ert-deftest emacsvox-evil-character-deletion-preserves-feedback-order ()
  "Evil character deletion speaks the character before edit feedback."
  (with-temp-buffer
    (insert "xy")
    (let (events)
      (cl-letf
          (((symbol-function 'emacsvox-speak-char)
            (lambda (delete-p)
              (push (list 'character delete-p) events)))
           ((symbol-function 'emacsvox-speak-this-char)
            (lambda (character)
              (push (list 'this-character character) events)))
           ((symbol-function 'emacsvox-speak-edit-operation)
            (lambda (operation)
              (push (list 'edit operation) events))))
        (goto-char (point-min))
        (let ((ems--interactive-fn-name 'evil-delete-char))
          (emacsvox--advice-evil-delete-char-before))
        (goto-char (point-max))
        (let ((ems--interactive-fn-name 'evil-delete-backward-char))
          (emacsvox--advice-evil-delete-backward-char-before)))
      (should
       (equal
        (nreverse events)
        '((character t)
          (edit deletion)
          (this-character 121)
          (edit deletion)))))))

(ert-deftest emacsvox-evil-character-deletion-is-target-aware ()
  "Only the matching Evil character-deletion advice gives feedback."
  (with-temp-buffer
    (insert "xy")
    (goto-char (point-max))
    (let ((ems--interactive-fn-name 'evil-delete-char)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-speak-char)
            (lambda (&rest _) (push 'character events)))
           ((symbol-function 'emacsvox-speak-this-char)
            (lambda (&rest _) (push 'this-character events)))
           ((symbol-function 'emacsvox-speak-edit-operation)
            (lambda (&rest _) (push 'edit events))))
        (emacsvox--advice-evil-delete-backward-char-before)
        (emacsvox--advice-evil-delete-char-before))
      (should (equal (nreverse events) '(character edit))))))

(ert-deftest emacsvox-evil-completion-calls-original-once ()
  "Native Evil completion advice preserves result and invocation count."
  (with-temp-buffer
    (insert "hel")
    (goto-char (point-max))
    (let ((ems--interactive-fn-name 'evil-complete-next)
          (calls 0)
          spoken)
      (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-speak)
                 (lambda (text) (setq spoken text))))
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

(provide 'emacsvox-evil-tests)
;;; emacsvox-evil-tests.el ends here
