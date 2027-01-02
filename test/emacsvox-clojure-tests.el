;;; emacsvox-clojure-tests.el --- Clojure Mode advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'clojure-mode)
(load (expand-file-name "../lisp/integrations/emacsvox-clojure.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-clojure-advice-is-current-and-direct ()
  "Current Clojure Mode targets use native advice directly."
  (dolist (entry emacsvox-clojure--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (should-not (fboundp 'clojure-view-grimoire)))

(ert-deftest emacsvox-clojure-feedback-is-target-aware ()
  "Only the matching interactive Clojure command speaks."
  (let ((ems--interactive-fn-name 'clojure-cycle-when)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-clojure-cycle-not-after)
      (emacsvox--advice-clojure-cycle-when-after))
    (should (equal (nreverse events) '(button line)))))

(ert-deftest emacsvox-clojure-conversion-leaves-point-at-the-collection ()
  "Speak only the resulting collection and preserve Clojure Mode's position."
  (dolist (conversion '((clojure-convert-collection-to-vector "[" "]")
                        (clojure-convert-collection-to-map "{" "}")
                        (clojure-convert-collection-to-list "(" ")")
                        (clojure-convert-collection-to-quoted-list "'(" ")")
                        (clojure-convert-collection-to-set "#{" "}")))
    (with-temp-buffer
      (clojure-mode)
      (insert "(outer ")
      (let ((start (point)))
        (insert "(Apple " (propertize "Pears" 'secret t)
                "\n " (propertize "Muted" 'personality 'inaudible)
                " " (propertize "Folded" 'invisible t) " Lime Plum) Extra)")
        (setq-local voice-lock-mode t)
        (goto-char (+ start 3))
        (let ((out (emacsvox-test--command-output (car conversion))))
          (should (= start (point)))
          (should (equal (buffer-string)
                         (concat "(outer " (nth 1 conversion) "Apple Pears\n Muted Folded Lime Plum"
                                 (nth 2 conversion) " Extra)")))
          (emacsvox-test--check-live-only out "Pears")
          (should (string-search "Plum" (car out)))
          (dolist (word '("outer" "Muted" "Folded" "Extra"))
            (should-not (string-search word (car out)))))))))

(ert-deftest emacsvox-clojure-logical-motion-follows-point ()
  "Read one destination on a logical move, preserving counts and boundaries."
  (with-temp-buffer
    (clojure-mode)
    (insert "(apple)\n(pear " (propertize "Pears" 'secret t) ")")
    (goto-char 1)
    (should-not (nth 1 (emacsvox-test--command-output #'clojure-backward-logical-sexp)))
    (let ((out (emacsvox-test--command-output #'clojure-forward-logical-sexp 2)))
      (should (eobp))
      (emacsvox-test--check-live-only out "Pears")
      (should (< (string-search "/large-movement." (car out)) (string-search "Pears" (car out))))
      (should (= 1 (length (nth 1 out)))))
    (should-not (nth 1 (emacsvox-test--command-output #'clojure-forward-logical-sexp)))
    (let ((out (emacsvox-test--command-output #'clojure-backward-logical-sexp 2)))
      (should (bobp))
      (should (string-search "apple" (car out)))
      (should (= 1 (length (nth 1 out)))))))

(provide 'emacsvox-clojure-tests)
;;; emacsvox-clojure-tests.el ends here
