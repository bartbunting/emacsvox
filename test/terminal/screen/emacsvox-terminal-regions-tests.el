;;; emacsvox-terminal-regions-tests.el --- Read and monitor terminal cells  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-regions)

(ert-deftest emacsvox-terminal-region-definitions-are-local ()
  "A second terminal has independent definitions and monitoring."
  (with-temp-buffer
    (let ((one (emacsvox-terminal--record-region 1 '(4 . 1) '(2 . 2))))
      (should (equal one [(2 . 1) (4 . 2) nil nil]))
      (emacsvox-terminal--set-region-watch 'focus 1)
      (should-error (emacsvox-terminal--set-region-watch 'focus 2) :type 'user-error)
      (with-temp-buffer
        (should-not (emacsvox-terminal--monitoring-regions-p))
        (should-error (emacsvox-terminal--region 1) :type 'user-error)
        (emacsvox-terminal--record-region 1 '(0 . 0) '(0 . 0)))
      (should (equal one (emacsvox-terminal--region 1)))
      (should (eql 1 emacsvox-terminal--focus-region))
      (emacsvox-terminal--set-region-watch 'focus 0)
      (should-not (emacsvox-terminal--monitoring-regions-p))
      (dolist (id '(-1 20 2.1 nil))
        (should-error (emacsvox-terminal--record-region id '(0 . 0) '(1 . 1))
                      :type 'user-error))
      (should-error (emacsvox-terminal--record-region 1 '(-1 . 0) '(1 . 1))
                    :type 'user-error)
      (should (equal one (emacsvox-terminal--region 1))))))

(ert-deftest emacsvox-terminal-region-crops-cells-and-clips-at-edges ()
  "Never include a neighbouring cell when a wide glyph spans a boundary."
  (let ((screen (list :size '(6 . 4)
                      :rows (list (propertize "a界éxy" 'help-echo "private")
                                  "b \001c" "" "23456789" "below"))))
    (cl-flet ((crop (left right &optional stretch-right stretch-left)
                (emacsvox-terminal--region-rows
                 (emacsvox-terminal--rectangle
                  (cons right 5) (cons left 0) stretch-right stretch-left)
                 screen)))
      (should (equal (crop 1 3) '("界é" "  c" "" "345")))
      (should-not (text-properties-at 0 (car (crop 1 3))))
      (should (equal (crop 2 4) '(" éx" " c" "" "456")))
      (should (equal (crop 1 1 nil t) '("a" "b" "" "23")))
      (should (equal (crop 3 3 t) '("éxy" "c" "" "567")))
      (should (equal (crop 3 3 t t) '("a界éxy" "b  c" "" "234567")))
      (should-not (crop 6 8))
      (setf (plist-get screen :size) '(4 . 2))
      (should (equal (crop 2 4 t) '(" é" " c")))
      (setf (plist-get screen :rows) '("test"))
      (should (equal (crop 1 2) '("es" ""))))))

(ert-deftest emacsvox-terminal-region-filter-and-focus-select-different-cells ()
  "Monitor changes away from the cursor and read only the chosen text."
  (with-temp-buffer
    (emacsvox-terminal--record-region 1 '(2 . 1) '(4 . 2))
    (emacsvox-terminal--record-region 2 '(0 . 3) '(0 . 4) t)
    (let* ((old '(:generation 2 :size (14 . 5) :cursor-row 0
                  :rows ("input" "A 111 x" "B 222" "value" "stable")))
           (new (copy-sequence old)))
      (emacsvox-terminal--set-region-watch 'filter 1)
      (setf (plist-get new :rows) '("typing" "A 111 y" "B 222" "new" "stable"))
      (should-not (emacsvox-terminal--region-changes old new))
      (setf (plist-get new :rows) '("typing" "A 111 y" "B 333 more" "new" "stable"))
      (should (equal '("333") (emacsvox-terminal--region-changes old new)))
      (emacsvox-terminal--set-region-watch 'focus 2)
      (should (equal '("new" "stable") (emacsvox-terminal--region-changes old new)))
      (setf (plist-get new :rows) '("typing" "A 111" "B 333" "value" "stable"))
      (should (equal '("value" "stable") (emacsvox-terminal--region-changes old new)))
      (emacsvox-terminal--set-region-watch 'filter nil)
      (should-not (emacsvox-terminal--region-changes old new))
      (setf (plist-get new :rows) '("typing" "A 111" "B 333" "new" "stable"))
      (should (equal '("new" "stable") (emacsvox-terminal--region-changes old new)))
      (dolist (change '((:generation 3) (:size (12 . 5)) (:alternate-screen t)))
        (should-not (emacsvox-terminal--region-changes old (append change new)))))))

(provide 'emacsvox-terminal-regions-tests)
;;; emacsvox-terminal-regions-tests.el ends here
