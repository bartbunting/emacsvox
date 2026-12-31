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
  (dolist
      (entry
       '((texinfo-insert-@end
          :after emacsvox--advice-texinfo-insert-@end-after)
         (texinfo-insert-block
          :after emacsvox--advice-texinfo-insert-block-after)
         (texinfo-insert-@item
          :after emacsvox--advice-texinfo-insert-@item-after)
         (texinfo-insert-@node
          :after emacsvox--advice-texinfo-insert-@node-after)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (should-not (fboundp 'TeXinfo-insert-environment)))

(ert-deftest emacsvox-texinfo-feedback-is-target-aware ()
  (let ((ems--interactive-fn-name 'texinfo-insert-@item) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-texinfo-insert-@end-after)
      (emacsvox--advice-texinfo-insert-block-after)
      (emacsvox--advice-texinfo-insert-@item-after)
      (emacsvox--advice-texinfo-insert-@node-after))
    (should (equal (nreverse events) '(item line)))))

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

(provide 'emacsvox-texinfo-tests)
