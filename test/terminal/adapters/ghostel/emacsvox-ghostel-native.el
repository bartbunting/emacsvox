;;; emacsvox-ghostel-native.el --- Check the real Ghostel display  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Run this standalone test in a fresh batch Emacs with the Emacsvox
;; preamble, Ghostel and its native module on the load path.  Only the
;; exit checks start processes.  Capture speech before it reaches audio.

;;; Code:

(require 'ert)
(require 'cl-lib)
(defvar ghostel-module-auto-install)
(let ((ghostel-module-auto-install nil))
  (require 'ghostel)
  (unless (fboundp 'ghostel--new)
    (error "The native Ghostel tests require an installed, compatible module")))

(defconst emacsvox-ghostel-test--calls
  '((ghostel--line-mode-teardown 0 . 1)
    (ghostel--osc133-marker 2 . 2)
    (ghostel--paste-text 1 . 1)
    (ghostel--prompt-end 1 . 1)
    (ghostel--prompt-password 0 . 0)
    (ghostel--prompt-start 1 . 1)
    (ghostel--redraw-now 1 . 2)
    (ghostel--self-insert 0 . 0)
    (ghostel--send-encoded 2 . 3)
    (ghostel--send-event 0 . 0)
    (ghostel--send-string 1 . 1)
    (ghostel--viewport-start 0 . 0))
  "Private functions with the minimum and maximum arguments reviewed.")

(defconst emacsvox-ghostel-test--state
  '(ghostel--cursor-pos ghostel--cursor-style ghostel--input-mode
    ghostel--line-input-start ghostel--line-input-end ghostel--osc-title
    ghostel--password-handled-cursor ghostel--password-mode-p
    ghostel--password-prompt-active ghostel--pending-redraw ghostel--process
    ghostel--redraw-timer ghostel--term-cols ghostel--term-rows ghostel-status--title)
  "Private state that must still belong to an individual terminal.")

;; Inspect the real definitions before installing Emacsvox advice.  Advice
;; can have a wider signature and can even be added to an absent function.
(defconst emacsvox-ghostel-test--originals
  (mapcar (lambda (entry)
            (let ((name (car entry)))
              (cons name (and (fboundp name) (func-arity name)))))
          emacsvox-ghostel-test--calls))

(defun emacsvox-ghostel-test--private-symbols ()
  "Return Ghostel internals referenced by the adapter libraries."
  (let (names)
    (dolist (library '("emacsvox-ghostel" "emacsvox-ghostel-display" "emacsvox-ghostel-input"))
      (with-temp-buffer
        (insert-file-contents (locate-library (concat library ".el") t))
        (goto-char (point-min))
        (condition-case nil
            (while t
              (dolist (name (flatten-tree (read (current-buffer))))
                (when (and (symbolp name)
                           (string-match-p (rx bos "ghostel" (* "-" (+ alnum)) "--")
                                           (symbol-name name)))
                  (cl-pushnew name names))))
          (end-of-file nil))))
    (sort names #'string<)))

(ert-deftest emacsvox-ghostel-native-adapter-contract ()
  "Flag unreviewed private dependencies and incompatible package upgrades."
  (dolist (entry emacsvox-ghostel-test--calls)
    (should (equal entry (assq (car entry) emacsvox-ghostel-test--originals))))
  (dolist (name emacsvox-ghostel-test--state)
    (should (boundp name))
    (should (local-variable-if-set-p name)))
  (should (equal (emacsvox-ghostel-test--private-symbols)
                 (sort (append (mapcar #'car emacsvox-ghostel-test--calls)
                               (copy-sequence emacsvox-ghostel-test--state))
                       #'string<))))

(when (equal (getenv "EMACSVOX_EAT_TEST_LOAD") "source")
  (require 'emacsvox-terminal-test-paths)
  (emacsvox-terminal-test--load-engine "ghostel"))
(require 'emacsvox-ghostel)
(require 'emacsvox-terminal-scenarios)

(ert-deftest emacsvox-ghostel-native-before-grid ()
  "The public cursor and grid queries are safe before the first paint."
  (with-temp-buffer
    (ghostel-mode)
    (should (emacsvox-terminal--attached-p emacsvox-ghostel--adapter))
    (should-not (emacsvox-terminal--cursor))
    (should-not (emacsvox-terminal--following-live-p))
    (should-not (emacsvox-terminal--alternate-p))
    (should-not (emacsvox-terminal--capture-screen))
    (should (equal "No terminal screen snapshot is available"
                   (emacsvox-terminal--explain-view)))))

(defun emacsvox-ghostel-test--paint-grid (text)
  "Write TEXT to the native grid and request an ordinary paint."
  (ghostel-write-output (encode-coding-string text 'utf-8))
  ;; Forcing a paint would bypass synchronized output.
  (ghostel--redraw-now (current-buffer)))

(defun emacsvox-ghostel-test--password (dummy)
  "Simulate the PTY echo flag and supply DUMMY to Ghostel's password handler."
  (let ((ghostel-password-prompt-functions (list (lambda (_row) dummy))))
    (cl-letf (((symbol-function 'ghostel--password-prompt-detected-p) #'always))
      (ghostel--redraw-now (current-buffer) t)
      (unwind-protect
          (ghostel--prompt-password)
        (ghostel--cancel-password-confirm-timer)))))

(defun emacsvox-ghostel-test--replay (width height steps)
  "Replay STEPS on a WIDTH by HEIGHT native grid without starting a shell."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let (sent)
        (ghostel-make-terminal (current-buffer) :size (cons width height)
                               :send (lambda (bytes) (push (copy-sequence bytes) sent)))
        (unwind-protect
            (emacsvox-terminal-test--replay
             steps #'emacsvox-ghostel-test--paint-grid
             (lambda (key) (execute-kbd-macro (vector key)))
             #'ghostel--paste-text
             (lambda () (prog1 (apply #'concat (reverse sent)) (setq sent nil)))
             (lambda (cols rows) (ghostel-set-size (cons cols rows)))
             #'emacsvox-ghostel-test--password)
          (ghostel-end-terminal)))))
  (should-not (or (featurep 'eat) (featurep 'emacsvox-eat)
                  (featurep 'emacsvox-eat-display))))

(ert-deftest emacsvox-ghostel-native-inline-completion-on-padded-screen ()
  "Read the word completed by shell Tab between blank terminal rows."
  (emacsvox-ghostel-test--replay
   80 12
   '("\r\nprevious\r\nhost$ texin" (:wait 120) (:speech "previous\nhost$ texin")
     (:key ?\t) "dex " (:wait 120) (:speech "texindex")
     (:wait 1200) (:speech) (:sent "\t"))))

(ert-deftest emacsvox-ghostel-native-line-mode-completion ()
  "Read one completed draft field without sending it to the shell."
  (require 'emacsvox-advice-completion)
  (require 'emacsvox-speak-completion)
  (let* ((advice #'emacsvox--advice-completion-at-point-around)
         (installed (advice-member-p advice 'completion-at-point)))
    (unwind-protect
        (progn
          (unless installed (advice-add 'completion-at-point :around advice))
          (emacsvox-ghostel-test--replay
           48 6
           (list "work$ " '(:wait 100) '(:speech "work$ ")
                 (lambda ()
                   (execute-kbd-macro (kbd "C-c C-l"))
                   (setq-local ghostel-line-mode-use-bash-completion nil
                               ghostel-line-mode-completion-at-point-functions
                               (list (lambda () (list (- (point) 5) (point) '("texindex")))))
                   (insert "echo ")
                   (dolist (action '(programmatic protected tab))
                     (insert "texin")
                     (let ((ghostel--password-mode-p (eq action 'protected)) spoken)
                       (cl-letf (((symbol-function 'emacsvox-aural-submit)
                                  (lambda (text &rest args)
                                    (when (eq (plist-get args :module) 'completion)
                                      (push text spoken)))))
                         (if (eq action 'programmatic)
                             (ghostel-line-mode-complete-at-point)
                           (execute-kbd-macro (kbd "TAB"))))
                       (should (equal (ghostel--line-mode-input-text) "echo texindex"))
                       (should (equal spoken (and (eq action 'tab) '("texindex")))))
                     (delete-char -8)))
                 '(:wait 150) '(:speech) '(:sent ""))))
      (unless installed (advice-remove 'completion-at-point advice)))))

(ert-deftest emacsvox-ghostel-native-line-mode-rechecks-only-the-draft ()
  "A completion interface can ask about the field after Tab returns."
  (emacsvox-ghostel-test--replay
   48 6
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda ()
           (execute-kbd-macro (kbd "C-c C-l"))
           (insert "texi")
           (let ((ghostel-line-mode-use-bash-completion nil) seen check)
             (setq-local ghostel-line-mode-completion-at-point-functions
                         (list (lambda ()
                                 (push (buffer-substring-no-properties (point-min) (point-max)) seen)
                                 (list (point-min) (point) '("texindex" "texinfo"))))
                         completion-in-region-function
                         (lambda (&rest _) (setq check completion-in-region-mode-predicate) nil))
             (execute-kbd-macro (kbd "TAB"))
             (insert "n")
             (should (funcall check))
             (let ((emacsvox-terminal--generation (1+ emacsvox-terminal--generation)))
               (should-not (funcall check)))
             (let ((ghostel--password-mode-p t))
               (should-not (funcall check)))
             (let ((emacsvox-terminal--output-skip-row-p 'protected))
               (should-not (funcall check)))
             (should (equal seen '("texin" "texi")))
             (goto-char (point-min))
             (should-not (funcall check))))
         '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-line-mode-repaint ()
  "A status rewrite in line mode must not replay the start of scrollback."
  (emacsvox-ghostel-test--replay
   48 4
   (list "old one\r\nold two\r\nold three\r\nold four\r\nold five\r\n"
         '(:wait 100) '(:speech "old one\nold two\nold three\nold four\nold five")
         (lambda ()
           (execute-kbd-macro (kbd "C-c C-l"))
           (should (eq ghostel--input-mode 'line)))
         "ready\r\nphase one" '(:wait 100) '(:speech "ready\nphase one")
         "\r\e[Kphase two" '(:wait 100) '(:speech "phase two")
         "\r\e[Kdone\r\nnext\r\n" '(:wait 100) '(:speech "done\nnext")
         "next\r\n" '(:wait 100) '(:speech "next")
         '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-line-mode-clear-grid ()
  "A clear can leave scrollback behind while replacing every visible row."
  (emacsvox-ghostel-test--replay
   48 4
   (list "history\r\nmore history\r\none\r\ntwo\r\nthree\r\nfour"
         '(:wait 100) '(:speech "history\nmore history\none\ntwo\nthree\nfour")
         (lambda () (execute-kbd-macro (kbd "C-c C-l")) (insert "draft"))
         "\e[2J\e[Hnew top" '(:wait 100) '(:speech "new top")
         "\r\e[Kshort" '(:wait 100) '(:speech "short")
         "\e[H\e[2J\e[3Jfresh output has a different beginning"
         '(:wait 100) '(:speech "fresh output has a different beginning")
         (lambda () (should (equal (ghostel--line-mode-input-text) "draft")))
         '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-line-mode-resume ()
  "Review padded rows during output and rejoin the draft on a blank row."
  (dolist (draft '("" "local draft"))
    (emacsvox-ghostel-test--replay
     48 4
     (list "first\r\nsecond\r\nthird\r\nfourth\r\nfifth\r\n"
           '(:wait 100) '(:speech "first\nsecond\nthird\nfourth\nfifth")
           (lambda ()
             (execute-kbd-macro (kbd "C-c C-l"))
             (insert draft)
             (execute-kbd-macro (kbd "C-p C-p")))
           "sixth                      \r\nseventh                \r\n"
           '(:wait 100) '(:speech)
           (lambda () (execute-kbd-macro (kbd "M->")))
           "waiting" '(:wait 100) '(:speech "waiting")
           "\r\e[Kdone\r\n" '(:wait 100) '(:speech "done")
           (lambda ()
             (should (equal (ghostel--line-mode-input-text) draft))
             (should-not (string-match-p
                          "local draft" (plist-get (emacsvox-terminal--retained-display) :text))))
           '(:sent "")))))

(ert-deftest emacsvox-ghostel-native-line-mode-status-below-draft ()
  "Keep status rows below an editable prompt available for review."
  (emacsvox-ghostel-test--replay
   48 5
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda () (execute-kbd-macro (kbd "C-c C-l")) (insert "local draft"))
         "\e[5;1Hstatus ready\e[1;7H" '(:wait 100) '(:speech)
         (lambda ()
           (let ((rows (plist-get (emacsvox-terminal--retained-display) :rows)))
             (should (equal (nth 4 rows) "status ready")))
           (should (equal (ghostel--line-mode-input-text) "local draft")))
         '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-history-above-status ()
  "Read only the recalled input and keep protected input silent."
  (emacsvox-ghostel-test--replay
   48 5
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda ()
           (execute-kbd-macro (kbd "C-c C-l"))
           (setq-local ghostel--line-mode-history '("echo earlier" "echo older"))
           (insert "draft"))
         "\e[5;1Hstatus ready\e[1;7H" '(:wait 100) '(:speech)
         (lambda () (execute-kbd-macro (kbd "M-p")))
         '(:speech "echo earlier")
         (lambda ()
           (let ((emacsvox-terminal--secure-input-active-p t))
             (execute-kbd-macro (kbd "M-p"))))
         '(:speech)
         (lambda () (execute-kbd-macro (kbd "M-n M-n")))
         '(:speech "echo earlier" "draft") '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-semi-char-feedback ()
  "Announce an explicit return to semi-character mode and preserve the draft."
  (emacsvox-ghostel-test--replay
   48 6
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda ()
           (execute-kbd-macro (kbd "C-c C-l"))
           (should (eq ghostel--input-mode 'line))
           (insert "draft")
           (execute-kbd-macro (kbd "C-c C-j"))
           (should (eq ghostel--input-mode 'semi-char)))
         '(:speech "Semi-character input mode") '(:icons button)
         '(:sent "draft")
         (lambda () (ghostel-char-mode) (ghostel-semi-char-mode))
         '(:wait 100) '(:speech) '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-line-mode-control-d ()
  "Read the character removed from a draft and leave empty input to Ghostel."
  (emacsvox-ghostel-test--replay
   48 6
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda ()
           (execute-kbd-macro (kbd "C-c C-l"))
           (insert "aλb")
           (backward-char 2))
         '(:key 4) '(:speech deletion ?λ) '(:sent "")
         (lambda () (should (equal (ghostel--line-mode-input-text) "ab")))
         '(:key 4) '(:speech deletion ?b) '(:sent "")
         (lambda () (backward-char))
         '(:key 4) '(:speech deletion ?a) '(:sent "")
         '(:key 4) '(:wait 100) '(:speech) '(:sent "\C-d"))))

(ert-deftest emacsvox-ghostel-native-control-d-privacy ()
  "Keep internal edits and deletions in protected input silent."
  (emacsvox-ghostel-test--replay
   48 6
   (list "work$ " '(:wait 100) '(:speech "work$ ")
         (lambda ()
           (execute-kbd-macro (kbd "C-c C-l"))
           (insert "xy")
           (backward-char 2)
           (ghostel-line-mode-delete-char-or-eof)
           (let ((ghostel--password-mode-p t))
             (execute-kbd-macro (kbd "C-d")))
           (should (equal (ghostel--line-mode-input-text) "")))
         '(:wait 100) '(:speech) '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-semi-char-control-d ()
  "In semi-character mode, wait for the terminal to confirm a deletion."
  (emacsvox-ghostel-test--replay
   48 6
   (list "work$ book\e[3D" '(:wait 100) '(:speech "work$ b")
         '(:key 4) '(:sent "\C-d") '(:speech)
         "\e[P" '(:wait 140) '(:speech deletion ?o))))

(ert-deftest emacsvox-ghostel-native-pager-height-change ()
  "Resume page and line speech after Ghostel briefly keeps the bottom rows."
  (emacsvox-terminal-test--command
   #'emacsvox-ghostel-test--replay "less notes"
   (lambda (status)
     (list (concat (unless status "\r\n\e[?1049h")
                   "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\nfive\r\nsix\r\nnotes")
           '(:wait 100) '(:speech "one\ntwo\nthree\nfour\nfive\nsix")
           (list :resize 48 (if status 6 5)) "\rnotes" '(:wait 30)
           "\e[Hone\e[K\r\ntwo\e[K\r\nthree\e[K\r\nfour\e[K\r\n:\e[K"
           '(:wait 100) '(:speech)
           (list :resize 48 (if status 8 7)) '(:wait 30)
           (concat (when status (concat "\e[8;1H" status))
                   "\e[5;1Hfive\e[K\r\nsix\e[K\r\n:\e[K")
           '(:wait 100) '(:speech)
           '(:key ?\s) "\e[Ha\e[K\r\nb\e[K\r\nc\e[K\r\nd\e[K\r\ne\e[K\r\nf\e[K\r\n:"
           '(:wait 100) '(:speech "a\nb\nc\nd\ne\nf")
           '(:key ?\r) "\e[Hb\r\nc\r\nd\r\ne\r\nf\r\ng\r\n:"
           '(:wait 100) '(:speech "g") '(:sent " \r")))))

(ert-deftest emacsvox-ghostel-native-pager-resize-needs-original-start ()
  "A retained colon and a different document cannot restore navigation."
  (emacsvox-terminal-test--command
   #'emacsvox-ghostel-test--replay "less notes"
   (lambda (status)
     (list (concat (unless status "\r\n\e[?1049h")
                   "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\nfive\r\nsix\r\n:")
           '(:wait 100) '(:speech "one\ntwo\nthree\nfour\nfive\nsix")
           (list :resize 48 (if status 6 5)) '(:wait 30)
           "\e[Hone\e[K\r\nother\e[K\r\nthree\e[K\r\nfour\e[K\r\n:"
           '(:wait 100) '(:speech)
           '(:key ?\s) "\e[Ha\e[K\r\nb\e[K\r\nc\e[K\r\nd\e[K\r\n:"
           '(:wait 100) '(:speech) '(:sent " ")))))

(ert-deftest emacsvox-ghostel-native-no-password-source ()
  "A confirmed question without a minibuffer gets one content-free cue."
  (dolist (automatic '(t nil))
    (let ((ghostel-password-prompt-functions nil))
      (emacsvox-ghostel-test--replay
       48 7
       (list "lab$ " '(:wait 150) '(:speech "lab$ ")
             (lambda ()
               (setq-local emacsvox-eat-autospeak automatic)
               (cl-letf (((symbol-function 'ghostel--password-prompt-detected-p) #'always))
                 (unwind-protect
                     (progn
                       (emacsvox-ghostel-test--paint-grid "\r\nPassword: ")
                       (ghostel--prompt-password))
                   (ghostel--cancel-password-confirm-timer))))
             '(:wait 200)
             (if automatic '(:speech "Protected input requested") '(:speech))
             (if automatic '(:icons ask-short-question) '(:icons))
             "\r\nWelcome\r\n" '(:wait 200)
             (if automatic '(:speech "Welcome") '(:speech)) '(:sent ""))))))

(ert-deftest emacsvox-ghostel-native-first-held-frame ()
  "An empty comparison baseline cannot stand in for a completed screen."
  (emacsvox-ghostel-test--replay
   48 7
   (list "\e[?2026hfirst$ " '(:wait 200) '(:speech)
         #'emacsvox-eat-explain-speech '(:speech "Waiting for the first complete screen")
         #'emacsvox-eat-speak-current-row '(:speech "No terminal screen snapshot is available")
         #'emacsvox-eat-speak-active-area '(:speech "No terminal screen snapshot is available")
         #'emacsvox-eat-describe-layout '(:speech "No terminal screen snapshot is available")
         #'emacsvox-eat-speak-visible-screen '(:speech "No terminal screen snapshot is available")
         (lambda () (should-not (emacsvox-eat-review-screen)))
         '(:speech "No terminal screen snapshot is available")
         "\e[?2026l" '(:wait 200) '(:speech "first$ ") '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-first-held-frame-alternate ()
  "Keep the opening announcement when the first paint starts in tmux."
  (emacsvox-ghostel-test--replay
   48 8
   (list "\e[?2026h\e[?1049hhost$ \e[8;1H[0] 0:shell*\e[K\e[1;7H" '(:wait 200) '(:speech)
         #'emacsvox-eat-explain-speech '(:speech "Waiting for the first complete screen")
         "\e[?2026l" '(:wait 350) '(:speech "Terminal application screen entered")
         '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-speech-during-held-frame ()
  "An earlier timer cannot announce a prompt the next paint replaces."
  (emacsvox-ghostel-test--replay
   48 7
   (list "old$ " '(:wait 10) "\e[?2026h\r\e[Knew$ " '(:wait 1100) '(:speech)
         #'emacsvox-eat-explain-speech
         '(:speech "Waiting for redraw. Review uses the last complete screen")
         #'emacsvox-eat-speak-current-row '(:speech "Current terminal row 1 of 7: old$ ")
         (lambda ()
           (should ghostel--pending-redraw)
           (should-not (emacsvox-terminal--capture-screen))
           (should-not (emacsvox-terminal--capture-redraw))
           (should-not emacsvox-terminal--quiescence-timer))
         "\e[?2026l" '(:wait 1200) '(:speech "new$ ") '(:sent ""))))

(ert-deftest emacsvox-ghostel-native-control-during-held-frame ()
  "A multiplexer control still has a complete outer display for review."
  (emacsvox-ghostel-test--replay
   48 8
   (append
    (emacsvox-terminal-test--enter 'tmux)
    (list "\e[?1049hhost$ \e[8;1H[0] 0:shell*\e[K\e[1;7H" '(:wait 110)
          '(:speech "Terminal application screen entered")
          '(:key ?\C-b) '(:key ?x)
          (format "\e[8;1H\e[30;43m%-48s\e[m\e[8;20H" "kill-pane 0? (y/n)")
          '(:wait 110) '(:speech "Kill pane 0? Lowercase y for yes, n for no.")
          "\e[?2026h\e[8;1H\e[K" '(:wait 110) '(:speech)
          #'emacsvox-eat-speak-current-row
          (list :speech (format "Current terminal row 8 of 8: %-48s" "kill-pane 0? (y/n)"))
          #'emacsvox-eat-explain-speech
          '(:speech "Waiting for redraw. Review uses the last complete screen")
          "\e[?2026l" '(:sent "\C-bx")))))

(ert-deftest emacsvox-ghostel-native-input-during-held-frame ()
  "Return reaches the program once without exposing an incomplete redraw."
  (emacsvox-ghostel-test--replay
   48 7
   '("lab$ " (:wait 120) (:speech "lab$ ")
     (:away "\e[?2026h\r\nincomplete\r\nother$ ")
     (:key ?\r) (:sent "\r") (:wait 120) (:speech)
     (lambda ()
       (should ghostel--pending-redraw)
       (should-not (string-search "incomplete" (buffer-string))))
     "\e[?2026l" (:wait 200) (:speech)
     (:key ?\r) (:sent "\r") "\r\nfresh\r\n" (:wait 200) (:speech "fresh"))))

(ert-deftest emacsvox-ghostel-native-quoted-input ()
  "Observe each key once through the encoder, UTF-8 and raw fallback paths."
  (let ((deliver (symbol-function 'emacsvox-terminal--deliver-input)) events)
    (cl-letf (((symbol-function 'emacsvox-terminal--deliver-input)
               (lambda (count event send)
                 (push event events)
                 (funcall deliver count event send))))
      (emacsvox-ghostel-test--replay
       48 7
       (list "lab$ " '(:wait 120) '(:speech "lab$ ")
             (lambda ()
               (execute-kbd-macro (kbd "C-q C-e"))
               (execute-kbd-macro (vector ?\C-q ?λ))
               (cl-letf (((symbol-function 'ghostel--encode-key) #'ignore))
                 (execute-kbd-macro (kbd "C-q C-x")))
               (execute-kbd-macro (kbd "x")))
             (list :sent (encode-coding-string "\C-eλ\C-xx" 'utf-8)))))
    (should (equal (nreverse events) '(?\C-e ?λ ?\C-x ?x)))))

(ert-deftest emacsvox-ghostel-native-quoted-editor-exit ()
  "Follow Nano back to the shell and into Vim without changing windows."
  (emacsvox-terminal-test--shell
   #'emacsvox-ghostel-test--replay
   (lambda (status)
     (list "nano demo.txt" '(:wait 100) '(:key ?\r)
           (concat "\e[2J\e[H GNU nano 8.7   demo.txt\e[2;1HAlpha beta"
                   "\e[6;1H^G Help  ^O Write Out\e[7;1H^X Exit  ^R Read File"
                   "\e[8;1H" status "\e[2;1H")
           '(:wait 120) '(:speech "Nano. demo.txt. Alpha beta")
           (lambda () (execute-kbd-macro (kbd "C-q C-x")))
           '(:sent "\r\C-x")
           (concat "\e[2J\e[Hhost$ nano demo.txt\r\nhost$ \e[8;1H" status "\e[2;7H")
           '(:wait 120) '(:speech "Terminal profile")
           "vim demo.txt" '(:wait 100) '(:key ?\r)
           (concat "\e[2J\e[Hone\e[2;1Htwo\e[7;31H1,1           All"
                   "\e[8;1H" status "\e[H")
           '(:wait 120) '(:speech "Vim")
           '(:key ?j) "\e[7;31H2,1\e[2;1H" '(:wait 120) '(:speech "two")
           '(:sent "\rj")))
   '(tmux screen)))

(defun emacsvox-ghostel-test--render (text)
  "Render TEXT through the real bridge, then settle any speech burst."
  (emacsvox-ghostel-test--paint-grid text)
  ;; Dispatch Ghostel's deferred shell notifications after the paint.
  (accept-process-output nil 0.01)
  (when (timerp emacsvox-terminal--quiescence-timer)
    (cancel-timer emacsvox-terminal--quiescence-timer)
    (emacsvox-terminal--finish-quiescence
     (current-buffer) emacsvox-terminal--generation emacsvox-terminal--update-serial)))

(ert-deftest emacsvox-ghostel-native-bridge ()
  "Follow real shell marks, keys, synchronized frames and grid changes."
  (should (fboundp 'ghostel--new))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((prompt "\e]133;A\aLab$ \e]133;B\a")
            (emacsvox-eat-autospeak t)
            (emacsvox-eat-prompt-feedback 'text)
            (emacsvox-eat-verbosity 'normal)
            sent speech)
        (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                   (lambda (text &rest _) (push text speech))))
          (ghostel-make-terminal (current-buffer) :size '(54 . 8)
                                 :send (lambda (bytes) (push bytes sent)))
          (emacsvox-ghostel-test--render prompt)
          (should (equal speech '("Lab$ ")))
          (setq sent nil speech nil)
          (execute-kbd-macro (kbd "x"))
          (emacsvox-ghostel-test--render "x")
          (execute-kbd-macro (kbd "C-q C-e RET"))
          (should (equal (apply #'concat (reverse sent)) "x\C-e\r"))
          (setq speech nil sent nil)
          (emacsvox-ghostel-test--render "\e[?2026h\r\n\e]133;C\apartial")
          (should-not speech)
          (emacsvox-ghostel-test--render
           (concat " result\r\n\e]133;D;0\a" prompt "\e[?2026l"))
          (should (equal (reverse speech) '("partial result" "Lab$ ")))
          (setq speech nil)
          (emacsvox-ghostel-test--render
           (concat "clear\r\n\e]133;C\a\e[2J\e[H\e]133;D;0\a" prompt))
          (should (equal speech '("Lab$ ")))
          (setq speech nil)
          (emacsvox-ghostel-test--render
           (concat "false\r\n\e]133;C\a\e]133;D;1\a" prompt))
          (should (equal (reverse speech) '("Shell command failed" "Lab$ ")))
          ;; Bash repeats the status on empty Return, without a start mark.
          (setq speech nil)
          (emacsvox-ghostel-test--render (concat "\r\n\e]133;D;1\a" prompt))
          (should (equal speech '("Lab$ ")))
          (emacsvox-ghostel-test--render "\e[?1049h\e[2J\e[H\e[?25lTitle\r\nRow")
          (should (plist-get emacsvox-terminal--screen-snapshot :alternate-screen))
          (should (eq :invisible (plist-get emacsvox-terminal--screen-snapshot :cursor-type)))
          (execute-kbd-macro (kbd "C-e q l"))
          (should (string-suffix-p "Row" (car speech)))
          (should-not sent)
          (ghostel-set-size '(48 . 10))
          (should (equal '(48 . 10) (plist-get emacsvox-terminal--screen-snapshot :size)))
          (ghostel-end-terminal)
          (setq speech nil)
          (ghostel-make-terminal (current-buffer) :size '(40 . 8) :send #'ignore)
          (emacsvox-ghostel-test--render "new session\r\n\e]133;A\anew$ \e]133;B\a")
          (should (equal (reverse speech) '("new session" "new$ ")))
          (ghostel-line-mode)
          (setq speech nil)
          (emacsvox-ghostel-test--render
           (concat "again\r\n\e]133;C\aline\r\nline\r\n\e]133;D;0\a" prompt))
          (ghostel-force-redraw)
          (ghostel-semi-char-mode)
          (emacsvox-ghostel-test--render "")
          (should (equal (reverse speech) '("line\nline" "Lab$ ")))
          (ghostel-end-terminal)
          (should-not (or (featurep 'eat) (featurep 'emacsvox-eat))))))))

(emacsvox-terminal-test--define-suite emacsvox-ghostel-native #'emacsvox-ghostel-test--replay)

(defun emacsvox-ghostel-test--enter-line (provider)
  "Enter line mode with PROVIDER as the first completion source."
  (execute-kbd-macro (kbd "C-c C-l"))
  (setq-local ghostel-line-mode-use-bash-completion nil
              ghostel-line-mode-completion-at-point-functions (list provider)))

(ert-deftest emacsvox-ghostel-native-line-reset ()
  (emacsvox-terminal-test--line-reset #'emacsvox-ghostel-test--replay #'emacsvox-ghostel-test--enter-line))

(ert-deftest emacsvox-ghostel-native-process-exits ()
  "Check the child status on both the Emacs PTY and Ghostel's event pipe."
  (skip-unless (and (executable-find "sh") (executable-find "stty")))
  (dolist (native '(nil t))
    (ert-info ((format "Native PTY %S" native))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let ((ghostel-kill-buffer-on-exit nil)
                (ghostel-use-native-pty native))
            (emacsvox-terminal-test--check-exits
             (lambda (script)
               (let ((proc (ghostel-exec (current-buffer) (executable-find "sh")
                                         (list "-c" script))))
                 (should (eq (process-type proc) (if native 'pipe 'real)))
                 proc)))))))))

(defun emacsvox-ghostel-test--wait-for-report ()
  "Let Ghostel's paint and the report callback finish, even across a GC."
  (let ((deadline (+ (float-time) 3)))
    ;; The native module defers callbacks until it leaves the parser.
    (accept-process-output nil .01)
    (while (and (or ghostel--redraw-timer emacsvox-terminal--program-timer
                    emacsvox-terminal--quiescence-timer)
                (< (float-time) deadline))
      (accept-process-output nil .02))
    (should-not emacsvox-terminal--program-timer)
    (should-not emacsvox-terminal--quiescence-timer)))

(ert-deftest emacsvox-ghostel-native-program-status ()
  "Follow both protocols without a repaint or a duplicate on acknowledgement."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((emacsvox-eat-autospeak t)
            (emacsvox-eat-verbosity 'normal)
            (ghostel-status-auto-acknowledge 'seen)
            (ghostel-notification-functions nil)
            speech)
        (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                   (lambda (text &rest _) (push text speech))))
          (ghostel-make-terminal (current-buffer) :size '(54 . 8) :send #'ignore)
          (ghostel-write-output "\e]9;4;1;46\e\\")
          (emacsvox-ghostel-test--wait-for-report)
          (should (equal speech '("46 percent")))
          (ghostel-write-output "\e]9;4;4;46\e\\")
          (emacsvox-ghostel-test--wait-for-report)
          (should (equal (car speech) "Progress paused"))
          (ghostel-write-output "\e]9;4;0;\e\\")
          (ghostel-write-output "\e]7501;state=working:progress=78\e\\")
          (ghostel-write-output
           (concat "\e]7501;state=blocked:kind=permission:app=Demo:msg="
                   (base64-encode-string "Publish?" t) "\e\\"))
          (ghostel-write-output "\e]9;4;1;94\e\\")
          (emacsvox-ghostel-test--wait-for-report)
          (should (equal (reverse speech) '("46 percent" "Progress paused" "Permission requested")))
          (execute-kbd-macro (kbd "C-e q t"))
          (should (equal (car speech) "Retained terminal status: Demo. Permission requested. Publish?"))
          (setq speech nil)
          (ghostel-write-output "\e]7501;state=done:app=Demo\e\\")
          (emacsvox-ghostel-test--wait-for-report)
          (should (equal speech '("Task completed")))
          (ghostel-write-output "\e]7501;state=clear\e\\")
          (ghostel-write-output "\e]9;4;1;69\e\\")
          (accept-process-output nil .01)
          (should (timerp emacsvox-terminal--program-timer))
          (ghostel-end-terminal)
          (should-not emacsvox-terminal--program-timer)
          (should-not emacsvox-terminal--program)
          (should (equal speech '("Task completed"))))))))

(ert-deftest emacsvox-ghostel-native-program-question ()
  "A report and a visible question in the same write share one cue."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((emacsvox-eat-autospeak t)
            (emacsvox-eat-verbosity 'normal)
            (ghostel-notification-functions nil)
            speech)
        (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                   (lambda (text _facts _occasion &optional cue &rest _)
                     (push (list text cue) speech))))
          (ghostel-make-terminal (current-buffer) :size '(54 . 8) :send #'ignore)
          (ghostel-write-output
           (concat "\e]7501;state=blocked:kind=permission:app=Demo:msg="
                   (base64-encode-string "Confirm destination" t) "\e\\"
                   "Publish? "))
          (emacsvox-ghostel-test--wait-for-report)
          (should (equal speech '(("Publish? " ask-question))))
          (should (equal (emacsvox-terminal--review-status)
                         "Demo. Permission requested. Confirm destination. Publish?"))
          (ghostel-end-terminal))))))

(ert-deftest emacsvox-ghostel-native-program-tasks ()
  "Keep a child request available across progress updates from its parent."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((emacsvox-eat-autospeak t)
            (emacsvox-eat-verbosity 'normal)
            (ghostel-notification-functions nil)
            speech)
        (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                   (lambda (text &rest _) (push text speech))))
          (ghostel-make-terminal (current-buffer) :size '(54 . 8) :send #'ignore)
          (ghostel-set-program-status '(("" :state working :app "Build" :progress 35)) t)
          (emacsvox-ghostel-test--wait-for-report)
          (should-not speech)
          (ghostel-write-output
           (concat "\e]7501;state=blocked:id=step:kind=question:msg="
                   (base64-encode-string "Continue?" t) "\e\\"))
          (ghostel-write-output "\e]7501;state=working:progress=67:app=Build\e\\")
          (emacsvox-ghostel-test--wait-for-report)
          (should (equal speech '("Waiting for an answer")))
          (execute-kbd-macro (kbd "C-e q t"))
          (should (equal (car speech) "Retained terminal status: Build. Waiting for an answer. Continue?"))
          (setq speech nil)
          (ghostel-write-output "\e]7501;state=error:id=step\e\\")
          (emacsvox-ghostel-test--wait-for-report)
          (should (equal speech '("Task failed")))
          (ghostel-end-terminal))))))

(ert-deftest emacsvox-ghostel-native-program-and-shell ()
  "Use one result when the program and a marked shell return agree."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((prompt "\e]133;A\aLab$ \e]133;B\a")
            (emacsvox-eat-autospeak t)
            (emacsvox-eat-prompt-feedback 'text)
            (ghostel-notification-functions nil)
            speech)
        (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                   (lambda (text &rest _) (push text speech))))
          (ghostel-make-terminal (current-buffer) :size '(54 . 8) :send #'ignore)
          (emacsvox-ghostel-test--render prompt)
          ;; Batch Emacs may not report focus.  Exercise both the automatic
          ;; acknowledgement and a terminal retaining its own final record.
          (dolist (acknowledge '(seen nil))
            (let ((ghostel-status-auto-acknowledge acknowledge)
                  (emacsvox-eat-verbosity (if acknowledge 'normal 'verbose)))
              (cl-letf (((symbol-function 'ghostel-buffer-focused-p) (lambda (_) t)))
                (dolist (pair '(("error" 1 "Task failed") ("done" 0 "Task completed")))
                  (setq speech nil)
                  (emacsvox-ghostel-test--render
                   (concat "run\r\n\e]133;C\a"
                           (format "\e]7501;state=%s\e\\\e]133;D;%d\a" (car pair) (cadr pair))
                           prompt))
                  (emacsvox-ghostel-test--wait-for-report)
                  (should (equal (reverse speech) (list (caddr pair) "Lab$ ")))
                  (execute-kbd-macro (kbd "C-e q t"))
                  (should (equal (car speech) (concat "Retained terminal status: " (caddr pair))))))))
          (ghostel-end-terminal))))))

(provide 'emacsvox-ghostel-native)
;;; emacsvox-ghostel-native.el ends here
