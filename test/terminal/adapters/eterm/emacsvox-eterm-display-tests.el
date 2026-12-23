;;; emacsvox-eterm-display-tests.el --- Inspect Emacs Term rendering  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-eterm-display)
(require 'emacsvox-eterm-pointer)

;; The standalone suite uses the renderer without activating speech.
(emacsvox-eterm--install-display)

(defun emacsvox-eterm-test--with-display (test)
  "Run TEST with Term's real filter and no speech integration."
  (with-temp-buffer
    (term-mode)
    (let ((process (make-pipe-process :name "term-display" :buffer (current-buffer)
                                      :noquery t :coding 'no-conversion))
          (term-scroll-snap-to-bottom nil))
      (unwind-protect
          (progn
            (set-marker (process-mark process) (point))
            (term-char-mode)
            (term-reset-size 5 20)
            (emacsvox-terminal--attach emacsvox-eterm--adapter)
            (emacsvox-eterm--reset-display)
            (funcall test
                     (lambda (chunk)
                       (emacsvox-eterm--observe-controls chunk)
                       (term-emulate-terminal process chunk)
                       (emacsvox-terminal--capture-screen))))
        (delete-process process)))))

(ert-deftest emacsvox-eterm-pointer-stays-on-the-live-screen ()
  "Review the first and last rows without crossing into scrollback."
  (emacsvox-eterm-test--with-display
   (lambda (render)
     (funcall render "history\r\nfirst\r\n2\r\n3\r\n4\r\nlast")
     (should (> term-home-marker (point-min)))
     (emacsvox-eterm--init-pointer)
     (let ((cursor (emacsvox-eterm--cursor)))
       (should-not (emacsvox-eterm--step-pointer 'line -20))
       (should (= emacsvox-eterm-pointer term-home-marker))
       (dolist (unit '(line char word))
         (should (eq :first (emacsvox-eterm--step-pointer unit -1)))
         (should (= emacsvox-eterm-pointer term-home-marker)))
       (should-not (emacsvox-eterm--find-text "history" -1))
       (should (emacsvox-eterm--find-text "last" 1))
       (dolist (unit '(line char word))
         (should (eq :last (emacsvox-eterm--step-pointer unit 1)))
         (should (= emacsvox-eterm-pointer (point-max))))
       (should (= cursor (point) (emacsvox-eterm--cursor)))))))

(ert-deftest emacsvox-eterm-display-tracks-visibility-and-grid ()
  "Accept the native grid switch and wait out unsupported switches."
  (emacsvox-eterm-test--with-display
   (lambda (render)
     (should (emacsvox-terminal--visible-cursor-p (funcall render "host$ ")))
     (funcall render "\e[?2")
     (let ((menu (funcall render "5l\e7\e[47h\e[Hmenu")))
       (should (eq 'alternate (emacsvox-terminal--screen-kind menu)))
       (should (eq :invisible (plist-get menu :cursor-type)))
       (should (equal "menu" (plist-get menu :text))))
     (should (emacsvox-terminal--visible-cursor-p (funcall render "\e[?25h")))
     (should (eq 'main (emacsvox-terminal--screen-kind (funcall render "\e[47l\e8"))))
     (let ((other (funcall render "\e[?1049h")))
       (if (term-using-alternate-sub-buffer)
           (should (eq 'alternate (emacsvox-terminal--screen-kind other)))
         (should (eq 'screen-unknown (plist-get other :review-only)))))
     (should (eq 'main (emacsvox-terminal--screen-kind (funcall render "\e[?1049l"))))
     (emacsvox-eterm--reset-display t)
     (should (eq :unknown (plist-get (funcall render "a") :cursor-type)))
     (should (eq 'cursor-unknown (plist-get (funcall render "\e[47h") :review-only)))
     (should-not (plist-get (funcall render "\e[?25l") :review-only)))))

(ert-deftest emacsvox-eterm-display-conceals-across-writes ()
  "Conceal text before retaining it, including text in a later chunk."
  (emacsvox-eterm-test--with-display
   (lambda (render)
     (funcall render "a\e[8msam")
     (let ((view (funcall render "ple\e[0m b")))
       (should (equal "a       b" (plist-get view :text)))
       (should-not (string-search "sample" (prin1-to-string view)))
       (should (emacsvox-terminal--snapshot-range-concealed-p view 1 7))
       (should-not (emacsvox-terminal--snapshot-range-concealed-p view 7 9))))))

(ert-deftest emacsvox-eterm-display-uses-cursor-and-omits-draft ()
  "Keep the program cursor while reviewing, excluding local input."
  (emacsvox-eterm-test--with-display
   (lambda (render)
     (funcall render "old\r\none\r\ntwo\r\nthree\r\nfour\r\nhost$ ")
     (goto-char (point-min))
     (let ((view (emacsvox-terminal--capture-screen)))
       (should (= 4 (plist-get view :cursor-row)))
       (should (= 6 (plist-get view :cursor-column)))
       (should (equal '("one" "two" "three" "four" "host$ ") (plist-get view :rows)))
       (should (bobp)))
     (goto-char (point-max))
     (term-line-mode)
     (insert "unsent")
     (let ((view (funcall render "notice\r\nhost$ ")))
       (should (string-suffix-p "notice\nhost$ " (plist-get view :text)))
       (should-not (string-search "unsent" (prin1-to-string view)))
       (should (string-suffix-p "unsent" (buffer-string)))))))

(ert-deftest emacsvox-eterm-display-soft-wrap ()
  "Read a wrapped row without joining the next hard line."
  (emacsvox-eterm-test--with-display
   (lambda (render)
     (let ((view (funcall render "12345678901234567890word\r\nline")))
       (should (equal '("12345678901234567890" "word" "line") (plist-get view :rows)))
       (should (emacsvox-terminal--output-wrap-p 21 20))
       (should-not (emacsvox-terminal--output-wrap-p 26 20))))))

(ert-deftest emacsvox-eterm-display-wrap-at-write-boundary ()
  "Join pending wraps and preserve real spaces and explicit line breaks."
  (emacsvox-eterm-test--with-display
   (lambda (render)
     (let* ((row (make-string 20 ?a))
            (full (funcall render row)))
       (should (plist-get full :cursor-past-margin))
       (should (= (point-max) (emacsvox-terminal--rendered-cursor-end
                               (emacsvox-eterm--cursor))))
       (funcall render "\e[1mtail  \r\n")
       (funcall render (concat row "\r\nend"))
       (let ((text (car (emacsvox-terminal--visible-output (point-min) (point-max) 100))))
         (should (equal text (concat row "tail  \n" row "\nend"))))))))

(provide 'emacsvox-eterm-display-tests)
;;; emacsvox-eterm-display-tests.el ends here
