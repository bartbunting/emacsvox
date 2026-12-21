;;; emacsvox-terminal-mux-tests.el --- Registered multiplexer routing  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-mux-addresses-a-registered-reader ()
  "Route keys, a visible control and a confirmed response through a third reader."
  (let* ((path '(((sample "1") (0 0 6 40) (0 0 6 40))))
         (notice (list :tool 'sample :origin path :kind 'notice))
         (screen (list :mux-control notice))
         (emacsvox-terminal--multiplexers
          (cons
           (list 'sample :prefix ?\C-f :name "Sample"
                 :reasons '((position . sample-position) (request . sample-request))
                 :binding (lambda (key) (when (eq key ?n) '(?n next "Next")))
                 :prepare (lambda (_request _screen _outer now) (list :started now))
                 :view (lambda (_old _before views request now)
                         (if (eq (plist-get request :command) 'next)
                             (list :active (list :mux-control (list :tool 'sample :seen now)))
                           views))
                 :feedback (lambda (origin view _outer _unchanged request _serial)
                             (when (and (equal origin path) (equal (plist-get request :started) 5)
                                        (equal (plist-get (plist-get view :mux-control) :seen) 6))
                               '(sample-position "Window 2" select-object window)))
                 :describe (lambda (control) (format "Seen %s" (plist-get control :seen))))
           emacsvox-terminal--multiplexers))
         (prefix (plist-get (emacsvox-terminal--mux-key ?\C-f nil 1 screen nil 4) :prefix))
         (request (plist-get (emacsvox-terminal--mux-key ?n prefix 1 screen nil 5) :request))
         (views (emacsvox-terminal--mux-view screen nil (list :active screen) request 6))
         (active (plist-get views :active))
         (reply (emacsvox-terminal--mux-feedback path active nil nil request 7)))
    (should (equal prefix (cons 1 path)))
    (should (equal (emacsvox-terminal--mux-key ?n prefix 2 screen nil 5) '(:consumed t)))
    (should-not (emacsvox-terminal--mux-key ?n nil 1 screen nil 5))
    (should (equal reply '(sample-position "Window 2" select-object window)))
    (should (equal (emacsvox-terminal--mux-describe (plist-get active :mux-control)) "Seen 6"))
    (should (equal (emacsvox-terminal--mux-explanation (car reply))
                   "Sample position selected for speech"))
    (should (emacsvox-terminal--mux-position-p (car reply)))
    (should-not (emacsvox-terminal--mux-opening-hint request 'tmux-request))
    (should-not (emacsvox-terminal--mux-review-placement (plist-get active :mux-control)))))

(ert-deftest emacsvox-eat-mux-unknown-owner-keeps-its-view ()
  "A request owned by another reader must never fall through to a passive one."
  (let* ((emacsvox-terminal--multiplexers
          (list (list 'other :passive t
                      :view (lambda (&rest _) '(:active (:claimed t))))))
         (views '(:active (:generation 2))))
    (should (eq views (emacsvox-terminal--mux-read-level nil nil views '(:tool unknown) 3)))
    (should (eq views (emacsvox-terminal--mux-read-level '(:mux-control (:tool unknown)) nil views nil 3)))
    (should (equal (emacsvox-terminal--mux-read-level nil nil views nil 3)
                   '(:active (:claimed t))))))

(provide 'emacsvox-terminal-mux-tests)
;;; emacsvox-terminal-mux-tests.el ends here
