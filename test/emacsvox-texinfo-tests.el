;;; emacsvox-texinfo-tests.el --- Texinfo advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-test-speech)
(require 'texinfo)
(load
 (expand-file-name "../lisp/integrations/emacsvox-texinfo.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-texinfo-advice-is-directly-registered ()
  "Each insertion and movement has native advice on the real command."
  (dolist (target (append emacsvox-texinfo--movements
                          (apply #'append (mapcar #'cdr emacsvox-texinfo--insertions))))
    (should (commandp target))
    (should (advice-member-p 'emacsvox target)))
  (should (advice-member-p #'emacsvox--advice-texinfo-show-structure-after
                           'texinfo-show-structure))
  (should-not (fboundp 'TeXinfo-insert-environment)))

(ert-deftest emacsvox-texinfo-directives-and-blank-lines ()
  "Keep the inserted directive, the edit cue and the destination together."
  (pcase-dolist
      (`(,target ,source ,word ,cue)
       '((texinfo-insert-@item "@itemize\n" "@item" "item")
         (texinfo-insert-@item "@table @code\n" "@item" "item")
         (texinfo-insert-@end "@example\nBody\n" "@end example" "close-object")
         (texinfo-insert-@end "No environment\n" "@end" "select-object")
         (texinfo-insert-@example "   " "@example" "open-object")
         (texinfo-insert-@quotation "" "@quotation" "open-object")
         (texinfo-insert-@node "" "@node" "open-object")
         (texinfo-insert-@table "" "@table" "open-object")
         (texinfo-insert-@noindent "" "@noindent" "select-object")))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (texinfo-mode)
        (insert source)
        (let* ((out (emacsvox-test--command-output target))
               (plans (cadr out)) (plan (car plans)))
          (should (string-search word (buffer-string)))
          (should (= (length plans) 1))
          (should (string-search (concat "/" cue ".") (car out)))
          (should (= 2 (length (split-string (car out) (regexp-quote word)))))
          (should (eq 'edit (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
          (should (eq target
                      (plist-get (emacsvox-aural-concrete-plan-facts plan) :code-edit-kind)))
          (when (and (bolp) (eolp)) (should (string-match-p "^t " (car out))))))))
  (with-temp-buffer
    (texinfo-mode)
    (let ((out (emacsvox-test--command-output
                (lambda () (interactive) (texinfo-insert-@item)))))
      (should (string-search "@item" (buffer-string)))
      (should-not (string-search "/item." (car out))))))

(ert-deftest emacsvox-texinfo-inline-directives-and-prefixes ()
  "Check actual wrappers, reference spelling and marked text inside a region."
  (let ((transient-mark-mode t) (emacsvox-speak-messages nil)
        (select-enable-primary nil) (select-enable-clipboard nil))
    (dolist (command '(texinfo-insert-braces texinfo-insert-@code texinfo-insert-@dfn
                       texinfo-insert-@email texinfo-insert-@emph texinfo-insert-@file
                       texinfo-insert-@kbd texinfo-insert-@samp texinfo-insert-@strong
                       texinfo-insert-@var texinfo-insert-@uref texinfo-insert-@url
                       texinfo-insert-dwim-@ref))
      (dolist (prefix '(nil 1))
        (with-temp-buffer
          (texinfo-mode)
          (setq-local voice-lock-mode t)
          (insert "RedPearsMute")
          (overlay-put (make-overlay 4 9) 'secret t)
          (put-text-property 9 13 'personality 'inaudible)
          (goto-char 1)
          (unless prefix (push-mark (point-max) t t))
          (let* ((out (emacsvox-test--command-output command prefix))
                 (word (pcase command
                         ('texinfo-insert-braces "")
                         ('texinfo-insert-@url "@uref")
                         ('texinfo-insert-dwim-@ref "@xref")
                         (_ (string-remove-prefix "texinfo-insert-" (symbol-name command))))))
            (should (equal (buffer-string) (concat word "{RedPearsMute}")))
            (emacsvox-test--check-live-only out "Pears")
            (should-not (string-search "Mute" (car out)))
            (should (string-search "/select-object." (car out)))
            (unless (string-empty-p word) (should (string-search word (car out))))))))))

(ert-deftest emacsvox-texinfo-graphical-block-prompt ()
  "Check both directives, the default and history after a protected paste."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (texinfo-mode)
      (setq-local voice-lock-mode t)
      (let ((texinfo-block-default "example")
            (interprogram-paste-function nil) (interprogram-cut-function nil)
            (select-enable-primary nil) (select-enable-clipboard nil)
            (emacsvox-speak-messages nil) (emacsvox-delayed-phonetic-mode nil)
            kill-ring kill-ring-yank-pointer minibuffer-history)
        (kill-new (concat "Red" (propertize "Pears" 'secret t)
                          (propertize "Mute" 'personality 'inaudible)))
        (insert "Before\nAfter")
        (goto-char 8)
        (dolist (events '((?\C-y 13) (13)))
          (let* ((unread-command-events events)
                 (out (emacsvox-test--command-output 'texinfo-insert-block)))
            (emacsvox-test--check-live-only out "Pears")
            (should-not (string-search "Mute" (car out)))
            (should (string-search "@RedPears" (car out)))
            (should (and (bolp) (eolp)))
            (dolist (value (list texinfo-block-default (car minibuffer-history)))
              (should (equal value "RedPearsMute"))
              (should-not (string-search "Pears" (emacsvox-aural--feedback-copy value)))))
          (goto-char (point-max)))
        (goto-char (point-min))
        (dotimes (_ 4)
          (search-forward "RedPearsMute")
          (should (emacsvox-aural--marked-at-p (- (point) 5)))
          (should (emacsvox-speak--muted-character-p (1- (point)))))))))

(ert-deftest emacsvox-texinfo-environment-movement ()
  "Read only the destination of each actual move, including a nested call."
  (with-temp-buffer
    (texinfo-mode)
    (setq-local voice-lock-mode t)
    (insert "@example RedPearsMute\nFirst\n@end example\n@table @code\nBody\n@end table\n")
    (goto-char (point-min))
    (search-forward "Pears")
    (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
    (put-text-property (point) (+ (point) 4) 'personality 'inaudible)
    (pcase-dolist (`(,command ,line ,word)
                   '((texinfo-next-environment-end 3 "example")
                     (texinfo-next-environment-start 4 "table")
                     (texinfo-to-environment-bounds 6 "table")
                     (texinfo-previous-environment-start 4 "table")
                     (texinfo-previous-environment-end 3 "example")
                     (texinfo-to-environment-bounds 1 "Pears")))
      (let ((out (emacsvox-test--command-output command)))
        (should (= (line-number-at-pos) line))
        (should (= 1 (length (cadr out))))
        (should (string-search "/large-movement." (car out)))
        (should (string-search word (car out)))
        (when (= line 1)
          (emacsvox-test--check-live-only out "Pears")
          (should-not (string-search "Mute" (car out))))))
    (should-not (cadr (emacsvox-test--command-output 'texinfo-previous-environment-start)))
    (should-not (cadr (emacsvox-test--command-output
                       (lambda () (interactive) (texinfo-next-environment-end)))))))

(ert-deftest emacsvox-texinfo-structure-and-return ()
  "Check the actual Occur row and source marker, with and without nodes."
  (save-window-excursion
    (let ((emacsvox-speak-messages nil))
      (unwind-protect
          (dolist (prefix '(nil (4) empty))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (texinfo-mode)
              (insert (if (eq prefix 'empty) "Plain text"
                        "@node Vegetables\n@chapter RedPears\nBody\n"))
              (unless (eq prefix 'empty)
                (search-backward "Pears")
                (overlay-put (make-overlay (point) (+ (point) 5)) 'secret t)
                (goto-char (point-max)))
              (let ((source (current-buffer))
                    (out (emacsvox-test--command-output
                          'texinfo-show-structure (and (listp prefix) prefix))))
                (if (eq prefix 'empty)
                    (should-not (string-search "/open-object." (car out)))
                  (should (derived-mode-p 'occur-mode))
                  (should (= (line-number-at-pos) (if prefix 3 2)))
                  (should (string-search "2:" (car out)))
                  (emacsvox-test--check-live-only out "Pears")
                  (emacsvox-test--command-output 'occur-mode-goto-occurrence)
                  (should (eq source (current-buffer)))
                  (should (looking-at-p "@chapter"))))))
        (when-let* ((buffer (get-buffer "*Occur*"))) (kill-buffer buffer))))))

(ert-deftest emacsvox-texinfo-graphical-quotation-echo ()
  "Echo automatic pairs or delegated literal quotes once after insertion."
  (skip-unless (display-graphic-p))
  (pcase-dolist
      (`(,initial ,prefix ,expected ,spoken)
       '((" " nil " ``" "Opening quote")
         ("Text" nil "Text''" "Closing quote")
         ("@example\n" nil "@example\n\"" "quotes")
         ("Text\"" 0 "Text\"" nil)
         (" " 2 " \"\"" "quotes")))
    (dolist (echo '(nil t))
      (with-temp-buffer
        (texinfo-mode)
        (insert initial)
        (overlay-put (make-overlay 1 (point) nil nil t) 'secret t)
        (let* ((emacsvox-character-echo echo) (emacsvox-word-echo nil)
               (last-command-event ?\") (last-input-event ?\")
               (out (emacsvox-test--command-output (key-binding "\"") prefix)))
          (should (equal (buffer-string) expected))
          (if (and echo spoken)
              (progn (emacsvox-test--check-live-only out spoken)
                     (should (= 1 (length (cadr out)))))
            (should-not (string-match-p "^[ql] " (car out)))))))))

(ert-deftest emacsvox-texinfo-graphical-replace-quote ()
  "A literal quote keeps marks from either half of the replaced pair."
  (skip-unless (display-graphic-p))
  (dolist (position '(1 2))
    (dolist (mute '(nil t))
      (with-temp-buffer
        (texinfo-mode)
        (setq-local voice-lock-mode t)
        (insert "``")
        (if mute (put-text-property position (1+ position) 'personality 'inaudible)
          (overlay-put (make-overlay position (1+ position)) 'secret t))
        (let* ((emacsvox-character-echo t) (emacsvox-word-echo nil)
               (last-command-event ?\") (last-input-event ?\")
               (out (emacsvox-test--command-output 'texinfo-insert-quote)))
          (should (equal (buffer-string) "\""))
          (if mute (should-not (string-match-p "^[ql] " (car out)))
            (emacsvox-test--check-live-only out "quotes"))
          (insert-and-inherit "x")
          (should-not (emacsvox-aural--marked-at-p 2))
          (should-not (emacsvox-speak--muted-character-p 2)))))))

(provide 'emacsvox-texinfo-tests)
