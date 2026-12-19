;;; eat-display.el --- Check EAT display and parser fixes  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Run in a disposable Emacs with an external timeout.  Older EAT
;; versions can hang with quitting inhibited in the wide character test.
;; These checks use the public EAT interface without loading Emacsvox.

;;; Code:

(require 'eat)
(require 'ert)

(defun eat-display-test--run (width height &rest actions)
  "Render ACTIONS at WIDTH and HEIGHT and return text, cursor offset and style.
A string is a separate output chunk.  A pair of dimensions resizes EAT."
  (with-temp-buffer
    (let ((term (eat-term-make (current-buffer) (point-min))) style)
      (unwind-protect
          (progn
            (setf (eat-term-parameter term 'set-cursor-function)
                  (lambda (_terminal value) (setq style value)))
            (eat-term-resize term width height)
            (dolist (action actions)
              (if (stringp action)
                  (eat-term-process-output term action)
                (apply #'eat-term-resize term action))
              (eat-term-redisplay term))
            (let ((start (eat-term-display-beginning term)))
              (list (buffer-substring start (eat-term-end term))
                    (- (eat-term-display-cursor term) start) style)))
        (eat-term-delete term)))))

(ert-deftest eat-display-test-graphics ()
  "A border and the confirmation that follows it survive the same update."
  (let ((result (eat-display-test--run 40 6 "\e(0lqqk\e(B saved")))
    (should (equal (car result) "┌──┐ saved"))
    (should (= (cadr result) 10))))

(ert-deftest eat-display-test-resize ()
  "A width or height change preserves the insertion point on a short screen."
  (let ((text "\e[?1049hfirst\r\nsecond\e[1;2H"))
    (dolist (size '((31 6) (40 4) (31 4)))
      (let ((result (eat-display-test--run 40 6 text size "X")))
        (should (equal (car result) "fXrst\nsecond"))
        (should (= (cadr result) 2))))
    (should (equal (car (eat-display-test--run 40 6 text "\e[1;18H" '(6 4) "X"))
                   "firstX\nsecond"))))

(ert-deftest eat-display-test-split-cursor ()
  "A cursor instruction survives every split, including after the space."
  (let ((output "\e[6 qsaved"))
    (dotimes (cut (1+ (length output)))
      (ert-info ((format "Split at byte %d" cut))
        (should (equal (eat-display-test--run 40 6
                                              (substring output 0 cut)
                                              (substring output cut))
                       '("saved" 5 :bar)))))
    (should (equal (apply #'eat-display-test--run 40 6
                          (mapcar #'char-to-string (string-to-list output)))
                   '("saved" 5 :bar)))))

(ert-deftest eat-display-test-conceal ()
  "Concealment takes precedence over inverse video until explicitly reset."
  (dolist (prefix '("" "\e[31m" "\e[44m" "\e[38;2;1;2;3m" "\e[48;2;4;5;6m"))
    (let ((text (car (eat-display-test--run
                      40 6 prefix "\e[7mA\e[8mB" "\e[28mC\e[0m"
                      prefix "\e[8;7mD\e[27mE\e[28mF\e[0m" "\e[7;8mG\e[0mH"))))
      (should (equal text "ABCDEFGH"))
      (dotimes (i (length text))
        (let* ((face (get-text-property i 'face text))
               (fg (or (plist-get face :foreground) (face-foreground 'default nil t)))
               (bg (or (plist-get face :background) (face-background 'default nil t))))
          (ert-info ((format "Cell %c with colours %S" (aref text i) prefix))
            (if (memq (aref text i) '(?B ?D ?E ?G))
                (should (equal fg bg))
              (should-not (equal fg bg)))))))))

(ert-deftest eat-display-test-wide-margin ()
  "A double-width glyph wraps or yields to the next character without hanging."
  :tags '(eat-may-stall)
  ;; EAT pads a wide glyph with an invisible space.
  (dolist (chunks '(("1234567漢Z") ("1234567" "漢" "Z")))
    (let ((result (apply #'eat-display-test--run 8 5 chunks)))
      (should (equal (car result) "1234567\n 漢Z"))
      (should (= (cadr result) 11))))
  (should (equal (car (eat-display-test--run 8 5 "123456" "漢" "Z"))
                 "123456 漢\nZ"))
  (should (equal (car (eat-display-test--run 8 5 "\e[?7l1234567漢Z"))
                 "1234567Z"))
  (let ((byte (string-to-multibyte "\342")))
    (should (equal (car (eat-display-test--run 8 5 "123456" byte "Z"))
                   (concat "123456\n   " byte "Z")))))

(provide 'eat-display)
;;; eat-display.el ends here
