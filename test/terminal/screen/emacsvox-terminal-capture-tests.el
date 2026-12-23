;;; emacsvox-terminal-capture-tests.el --- Terminal snapshots, concealment and focus  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-capabilities-distinguish-absent-from-hidden ()
  "Keep visible rows while declining guesses about the cursor and grid."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-process-output eat-terminal "visible\e[?25l")
            (eat-term-redisplay eat-terminal)
            (let ((first (emacsvox-terminal--capture-screen)))
              (should (eq (plist-get first :cursor-type) :invisible))
              (should (eq (emacsvox-terminal--screen-kind first) 'main))
              (emacsvox-terminal--attach
               (plist-put (copy-sequence emacsvox-eat--adapter) :capabilities
                          '(:redraw completed :protected-input explicit)))
              (let ((second (emacsvox-terminal--capture-screen)))
                (should (eq (emacsvox-terminal--screen-kind second) 'unknown))
                (should (eq (plist-get second :cursor-type) :unknown))
                (should (equal (plist-get second :rows) '("visible")))
                (should (eq (emacsvox-terminal--screen-kind first) 'main))
                (should (eq (plist-get first :cursor-type) :invisible)))))
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-invalid-capabilities-leave-the-adapter-intact ()
  "Reject ambiguous declarations before replacing a working adapter."
  (with-temp-buffer
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (dolist (bad '((:alernate-screen reported) (:alternate-screen maybe)
                   (:cursor-visibility reported :cursor-visibility unknown)
                   (:concealment) (:redraw deferred) (:protected-input handler)))
      (ert-info ((prin1-to-string bad))
        (should-error (emacsvox-terminal--attach
                       (plist-put (copy-sequence emacsvox-eat--adapter) :capabilities bad)))
        (should (emacsvox-terminal--attached-p emacsvox-eat--adapter))))))

(ert-deftest emacsvox-eat-adapter-rejects-invalid-operations ()
  "Catch a bad callback before a key or redraw can reach it."
  (with-temp-buffer
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (dolist (bad '((:name "  ") (:cursor identity) (:wrap point)
                   (:paste-bounds t) (:face-trait point) (:before-submit identity)
                   (:draft-end identity)
                   (:protected-p missing-callback) (:redraw-pending identity)
                   (:replaces-rows sometimes) (:plain-face "plain") (:captuer ignore)))
      (ert-info ((prin1-to-string bad))
        (should-error (emacsvox-terminal--attach
                       (apply #'plist-put (copy-sequence emacsvox-eat--adapter) bad)))
        (should (emacsvox-terminal--attached-p emacsvox-eat--adapter))))
    (dolist (extra '((:cursor point) (:capabilities nil) (:display-end)))
      (should-error (emacsvox-terminal--attach (append emacsvox-eat--adapter extra)))
      (should (emacsvox-terminal--attached-p emacsvox-eat--adapter)))))

(ert-deftest emacsvox-terminal-draft-bounds-reject-lost-edges ()
  "A lost end must never expand an editable field into the display below."
  (let ((foreign (point-marker)))
    (with-temp-buffer
      (insert "work$ ")
      (let ((start (point-marker)) end)
        (insert "echo")
        (setq end (point-marker))
        (insert "\nstatus")
        (emacsvox-terminal--attach
         (append (plist-put (copy-sequence emacsvox-eat--adapter) :draft-start (lambda () start))
                 (list :draft-end (lambda () end))))
        (should-not (emacsvox-terminal--draft-at-point))
        (goto-char end)
        (should (equal (emacsvox-terminal--draft-at-point) '(7 . 11)))
        (dolist (limit (list nil (make-marker) foreign 2 (1+ (point-max))))
          (setq end limit)
          (should-not (emacsvox-terminal--draft-bounds)))))))

(ert-deftest emacsvox-eat-adapter-validates-without-sampling ()
  "Allow optional or rest arguments without running the callbacks at attach."
  (with-temp-buffer
    (let ((adapter (copy-sequence emacsvox-eat--adapter)) sampled)
      (setq adapter (plist-put adapter :wrap (lambda (_pos &optional _width) (setq sampled t)))
            adapter (plist-put adapter :capture (lambda (&rest _) (setq sampled t)))
            adapter (plist-put adapter :protected-p nil))
      (emacsvox-terminal--attach adapter)
      (should (emacsvox-terminal--attached-p adapter))
      (should-not sampled))))

(ert-deftest emacsvox-eat-screen-snapshot-uses-public-visible-state ()
  "A screen snapshot captures visible text, cursor, style, and metadata."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (emacsvox-terminal--generation 6))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 20 4)
            (eat-term-process-output
             eat-terminal
             "\e]2;Audit title\a\e[1mBold\e[0m \e[4mUnder\e[0m")
            (eat-term-redisplay eat-terminal)
            (let* ((snapshot (emacsvox-terminal--capture-screen))
                   (styles (plist-get snapshot :styles))
                   (style-data (mapcar #'caddr styles)))
              (should (= (plist-get snapshot :generation) 6))
              (should (= (plist-get snapshot :style-version) 1))
              (should (integerp (plist-get snapshot :display-beginning)))
              (should (integerp (plist-get snapshot :display-end)))
              (should (equal (plist-get snapshot :text) "Bold Under"))
              (should (equal (plist-get snapshot :rows) '("Bold Under")))
              (should (equal (plist-get snapshot :size) '(20 . 4)))
              (should (equal (plist-get snapshot :title) "Audit title"))
              (should-not (plist-get snapshot :alternate-screen))
              (should (= (plist-get snapshot :cursor-row) 0))
              (should (= (plist-get snapshot :cursor-column) 10))
              (should (= (plist-get snapshot :cursor-offset) 10))
              (should
               (seq-some
                (lambda (style)
                  (memq
                   'eat-term-bold
                   (plist-get (plist-get style :face) :faces)))
                style-data))
              (should
               (seq-some
                (lambda (style)
                  (alist-get
                   :underline
                   (plist-get
                    (plist-get style :face) :attributes)))
                style-data))
              (should
               (equal (emacsvox-eat-test--traits-for-text snapshot "Bold")
                      '(bold)))
              (should
               (equal (emacsvox-eat-test--traits-for-text snapshot "Under")
                      '(underline))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-style-traits-normalize-rendered-properties ()
  "Named and anonymous rendered faces produce stable semantic traits."
  (cl-letf ((emacsvox-terminal--adapter emacsvox-eat--adapter)
            ((symbol-function 'face-foreground)
             (lambda (&rest _) "default-fg"))
            ((symbol-function 'face-background)
             (lambda (&rest _) "default-bg")))
    (should
     (equal
      (emacsvox-terminal--style-traits
       '(:faces (eat-term-bold eat-term-faint eat-term-italic
                 eat-term-slow-blink eat-term-font-2)
         :attributes
         ((:underline :style wave) (:strike-through . t)
          (:foreground . "default-bg") (:background . "default-fg")
          (:overline . t) (:box . line)))
       '(:faces (highlight)) t)
      '(bold faint italic underline blink crossed-out inverse-like
        foreground-color background-color alternate-font overline boxed
        mouse-highlight interactive)))
    (should
     (equal
      (emacsvox-terminal--style-traits
       '(:attributes ((:foreground . "same") (:background . "same")))
       nil nil)
      '(concealed foreground-color background-color)))))

(ert-deftest emacsvox-eat-style-traits-need-a-matching-adapter ()
  "An incidental EAT face does not supply emphasis in an unattached buffer."
  (with-temp-buffer
    (let ((face '(:faces (eat-term-bold eat-term-faint eat-term-font-2 italic))))
      (should (equal '(italic) (emacsvox-terminal--style-traits face nil nil)))
      (emacsvox-terminal--attach emacsvox-eat--adapter)
      (should (equal '(bold faint italic alternate-font)
                     (emacsvox-terminal--style-traits face nil nil))))))

(ert-deftest emacsvox-eat-concealed-redaction-preserves-screen-coordinates ()
  "Concealed cells are blanked without changing offsets or row boundaries."
  (let* ((text "shown\nsecret\nend")
         (styles '((6 12 (:traits (concealed foreground-color)))))
         (redacted (emacsvox-terminal--redact-concealed-text text styles)))
    (should (equal redacted "shown\n      \nend"))
    (should (= (length redacted) (length text)))
    (should (= (aref redacted 5) ?\n))
    (should (= (aref redacted 12) ?\n))
    (should-not (string-match-p "secret" redacted))
    (should (equal text "shown\nsecret\nend"))))

(ert-deftest emacsvox-eat-mask-concealed-text-in-ordinary-reading ()
  "Reading and spelling protect hidden cells even after they scroll away."
  (with-temp-buffer
    (eat-mode)
    (setq-local eat-terminal (eat-term-make (current-buffer) (point-min))
                buffer-read-only nil)
    (let ((emacsvox-speak-last-spoken-word-position nil)
          (emacsvox-show-point nil)
          speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech)))
                    ((symbol-function 'tts-speak)
                     (lambda (text &rest _) (push text speech)))
                    ((symbol-function 'tts-letter)
                     (lambda (text) (push text speech))))
            (eat-term-resize eat-terminal 40 3)
            (eat-term-process-output
             eat-terminal "\e[1mshown\e[0m \e[8mMASK\e[0m and \e[41;8mHIDDEN\e[0m tail")
            (eat-term-redisplay eat-terminal)
            (goto-char (point-min))
            (search-forward "MASK")
            (let ((at (match-beginning 0)))
              (goto-char at)
              (emacsvox-speak-char)
              (emacsvox-speak-char t)
              (forward-char 1)
              (emacsvox-speak-preceding-char)
              (should (equal speech '("dot" "dot" "dot")))
              (eat-term-process-output eat-terminal "\r\n2\r\n3\r\n4\r\n")
              (eat-term-redisplay eat-terminal)
              (should (< at (eat-term-display-beginning eat-terminal)))
              (goto-char at)
              (let ((original (buffer-string)))
                (setq speech nil)
                (emacsvox-speak-line)
                (should (equal (car speech) "shown      and        tail"))
                (should (get-text-property 0 'face (car speech)))
                (emacsvox-speak-line 1)
                (emacsvox-speak-word)
                (should (equal (car speech) "    "))
                (emacsvox-speak-spell-current-word)
                (should (string-blank-p (car speech)))
                (should-not (string-match-p "MASK\\|HIDDEN\\|M A S K"
                                            (format "%S" speech)))
                (should (equal-including-properties original (buffer-string)))
                (let ((source (current-buffer)))
                  (with-temp-buffer
                    (should (equal (emacsvox-aural-source-substring at (+ at 4) source)
                                   "    "))))))
            (goto-char (point-min))
            (emacsvox-speak-char t)
            (should (equal (car speech) "s")))
        (emacsvox-terminal--clear-transient-state)
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-mask-embedded-scrollback-after-exit ()
  "An embedded terminal's concealed text stays protected after deletion."
  (with-temp-buffer
    (setq major-mode 'eshell-mode)
    (let ((eat-terminal (eat-term-make (current-buffer) (point-min))))
      (unwind-protect
          (progn
            (emacsvox-eat--setup-buffer-state)
            (eat-term-process-output eat-terminal "\e[8mhidden\e[0m visible")
            (eat-term-redisplay eat-terminal))
        (eat-term-delete eat-terminal)
        (setq eat-terminal nil))
      (should (emacsvox-aural--password-at-p (point-min)))
      (should (equal "       visible"
                     (emacsvox-aural-source-substring (point-min) (point-max)))))))

(ert-deftest emacsvox-eat-mask-leaves-ordinary-buffers-alone ()
  "A matching colour pair in another mode retains ordinary reading behaviour."
  (with-temp-buffer
    (insert (propertize "visible" 'face '(:foreground "red" :background "red")))
    (should-not (emacsvox-aural--password-at-p (point-min)))
    (should (equal "visible" (emacsvox-aural-source-substring (point-min) (point-max))))))

(ert-deftest emacsvox-eat-conceals-equivalent-terminal-colours ()
  "Matching displayed colours protect text in snapshots and ordinary speech."
  (with-temp-buffer
    (eat-mode)
    (setq-local eat-terminal (eat-term-make (current-buffer) (point-min))
                buffer-read-only nil)
    (unwind-protect
        (cl-letf (((symbol-function 'face-foreground) (lambda (&rest _) "black"))
                  ((symbol-function 'face-background) (lambda (&rest _) "white")))
          (eat-term-resize eat-terminal 40 3)
          (eat-term-process-output
           eat-terminal
           (concat "a\e[38;2;255;255;255mX\e[0mb\e[48;2;0;0;0mY\e[0mc"
                   "\e[30;48;2;0;0;0mZ\e[0md\e[38;2;0;0;255mOK\e[0m"))
          (eat-term-redisplay eat-terminal)
          (should (equal (buffer-string) "aXbYcZdOK"))
          (should (equal (plist-get (emacsvox-terminal--capture-screen) :text)
                         "a b c dOK"))
          (should (equal (emacsvox-aural-source-substring (point-min) (point-max))
                         "a b c dOK"))
          (should (emacsvox-aural--password-at-p (1+ (point-min))))
          (should-not (emacsvox-aural--password-at-p (1- (point-max)))))
      (emacsvox-terminal--clear-transient-state)
      (eat-term-delete eat-terminal))))

(ert-deftest emacsvox-eat-real-concealed-output-is-never-retained-or-spoken ()
  "A real EAT conceal sequence cannot disclose its underlying characters."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (secret "terminal-secret-sentinel")
          submissions)
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 50 5)
            (eat-term-process-output eat-terminal "$ ")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-terminal--capture-screen)))
              (eat-term-process-output
               eat-terminal
               (concat "\r\nvisible \e[8m" secret "\e[0m\r\n$ "))
              (eat-term-redisplay eat-terminal)
              (should (string-match-p secret (buffer-string)))
              (let* ((new (emacsvox-terminal--capture-screen))
                     (diff (emacsvox-terminal--screen-diff old new)))
                (should-not (string-match-p secret (format "%S" new)))
                (cl-letf (((symbol-function 'emacsvox-aural-submit)
                           (lambda (content &rest arguments)
                             (push (list content arguments) submissions))))
                  (emacsvox-terminal--screen-quiesced diff new))
                (should (= (length submissions) 1))
                (should (string-match-p "visible" (caar submissions)))
                (should-not
                 (string-match-p
                  secret
                  (format
                   "%S"
                   (list submissions emacsvox-terminal--last-screen-diff
                         emacsvox-terminal--last-changed-screen)))))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-real-inverse-move-is-a-likely-highlight ()
  "A real EAT SGR inverse transfer is classified from public snapshots."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output
             eat-terminal
             "\e[?1049h\e[2J\e[H\e[7mOne\e[0m\r\nTwo")
            (eat-term-redisplay eat-terminal)
            (let ((old (emacsvox-terminal--capture-screen)))
              (eat-term-process-output
               eat-terminal
               "\e[1;1H\e[0mOne\e[2;1H\e[7mTwo\e[0m")
              (eat-term-redisplay eat-terminal)
              (let* ((new (emacsvox-terminal--capture-screen))
                     (diff (emacsvox-terminal--screen-diff old new))
                     (focus
                      (emacsvox-terminal--likely-focus-change
                       old new diff
                       '(:generation 0 :direction down))))
                (should-not (plist-get diff :text-changed))
                (should (plist-get diff :style-changed))
                (should (eq (plist-get focus :kind) 'highlight))
                (should (equal (plist-get focus :text) "Two"))
                (should (eq (plist-get focus :confidence) 'high)))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-real-navigation-speaks-one-replaceable-highlight ()
  "A real input/update/quiescence path presents one inferred highlight."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          submissions
          pending-timer)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-term-resize eat-terminal 30 4)
            (eat-term-process-output
             eat-terminal
             "\e[?1049h\e[2J\e[H\e[7mOne\e[0m\r\nTwo")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat-update-hook)
            (should-not submissions)
            (emacsvox--advice-eat-self-input-before 1 'down)
            (eat-term-process-output
             eat-terminal
             "\e[1;1H\e[0mOne\e[2;1H\e[7mTwo\e[0m")
            (eat-term-redisplay eat-terminal)
            (emacsvox-eat-update-hook)
            (setq pending-timer emacsvox-terminal--quiescence-timer)
            (emacsvox-terminal--finish-quiescence
             (current-buffer) emacsvox-terminal--generation
             emacsvox-terminal--update-serial)
            (should (= (length submissions) 1))
            (should (equal (caar submissions) "Highlight: Two"))
            (should
             (eq
              (plist-get (cadar submissions) :delivery-policy)
              'replaceable))
            (should
             (equal (plist-get emacsvox-terminal--last-likely-focus :text)
                    "Two")))
        (when (timerp pending-timer) (cancel-timer pending-timer))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-menu-fixture-tracks-selection-with-fixed-cursor ()
  "A whiptail-shaped style transfer speaks one selected row."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list (substring-no-properties content)
                                   arguments)
                             submissions))))
            (eat-term-resize eat-terminal 24 5)
            (emacsvox-eat-test--deliver-screen eat-terminal "shell$ ")
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             (concat
              "\e[?1049h\e[2J\e[H\e[7mMenu\e[0m"
              "\e[2;1H\e[7mOne\e[0m\e[3;1HTwo"
              "\e[4;1HChoose\e[?25l"))
            (setq submissions nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             "\e[2;1H\e[0mOne\e[3;1H\e[7mTwo\e[0m\e[4;7H"
             'down)
            (should
             (equal (mapcar #'car submissions) '("Highlight: Two")))
            (should
             (equal (plist-get emacsvox-terminal--last-likely-focus :text)
                    "Two"))
            (should
             (eq (plist-get emacsvox-terminal--last-likely-focus :confidence)
                 'high)))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-real-sgr-styles-have-normalized-traits ()
  "Every recoverable EAT SGR category has a data-only semantic trait."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 120 4)
            (eat-term-process-output
             eat-terminal
             (concat
              "plain "
              "\e[1mbold\e[0m \e[2mfaint\e[0m "
              "\e[3mitalic\e[0m \e[4munder\e[0m "
              "\e[5mblink\e[0m \e[6mfast\e[0m "
              "\e[7minverse\e[0m \e[8mconceal\e[0m "
              "\e[9mcross\e[0m \e[31mred\e[0m "
              "\e[44mbluebg\e[0m \e[11mfont1\e[0m"))
            (eat-term-redisplay eat-terminal)
            (let ((snapshot (emacsvox-terminal--capture-screen)))
              (dolist
                  (case
                   '(("bold" bold)
                     ("faint" faint)
                     ("italic" italic)
                     ("under" underline)
                     ("blink" blink)
                     ("fast" blink)
                     ("inverse" inverse-like foreground-color
                      background-color)
                     ("cross" crossed-out)
                     ("red" foreground-color)
                     ("bluebg" background-color)
                     ("font1" alternate-font)))
                (should
                 (equal
                  (emacsvox-eat-test--traits-for-text snapshot (car case))
                  (cdr case))))
              (should
               (seq-some
                (lambda (run)
                  (memq 'concealed (plist-get (caddr run) :traits)))
                (plist-get snapshot :styles)))
              (should-not
               (seq-some
                (lambda (run)
                  (memq 'eat-term-font-0
                        (plist-get
                         (plist-get (caddr run) :face) :faces)))
                (plist-get snapshot :styles)))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-metadata-is-control-free-and-bounded ()
  "Untrusted terminal metadata loses controls, properties, and excess text."
  (let* ((short
          (propertize
           (concat "  Router" (string 7) "CLI" (string 10) "  ")
           'face 'bold))
         (clean (emacsvox-terminal--sanitize-metadata-value short))
         (long
          (emacsvox-terminal--sanitize-metadata-value
           (concat (make-string 300 ?x) (string 7)))))
    (should (equal clean "Router CLI"))
    (should-not (text-properties-at 0 clean))
    (should-not (string-match-p "[[:cntrl:]]" clean))
    (should (string-suffix-p "…" long))
    (should (<= (length long)
                (1+ emacsvox-terminal--maximum-metadata-characters)))
    (should-not (string-match-p "[[:cntrl:]]" long))))

(ert-deftest emacsvox-eat-real-title-snapshot-is-bounded ()
  "A long OSC title is bounded in the public EAT screen snapshot."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-process-output
             eat-terminal
             (concat "\e]2;" (make-string 300 ?x) "\a"))
            (eat-term-redisplay eat-terminal)
            (let ((title
                   (plist-get (emacsvox-terminal--capture-screen) :title)))
              (should (string-suffix-p "…" title))
              (should (= (length title)
                         (1+ emacsvox-terminal--maximum-metadata-characters)))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-snapshot-excludes-scrollback ()
  "A screen snapshot begins at EAT's public visible-display boundary."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 12 2)
            (eat-term-process-output
             eat-terminal "old-one\r\nold-two\r\nvisible")
            (eat-term-redisplay eat-terminal)
            (let ((snapshot (emacsvox-terminal--capture-screen)))
              (should-not
               (string-match-p "old-one" (plist-get snapshot :text)))
              (should
               (string-match-p "visible" (plist-get snapshot :text)))
              (should
               (=
                (plist-get snapshot :display-beginning)
                (marker-position
                 (eat-term-display-beginning eat-terminal))))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-snapshot-tracks-alternate-display ()
  "A screen snapshot records alternate-screen state without private data."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
      (unwind-protect
          (progn
            (eat-term-resize eat-terminal 20 4)
            (eat-term-process-output eat-terminal "Main")
            (eat-term-process-output eat-terminal "\e[?1049hAlt")
            (eat-term-redisplay eat-terminal)
            (let ((snapshot (emacsvox-terminal--capture-screen)))
              (should (plist-get snapshot :alternate-screen))
              (should (equal (plist-get snapshot :text) "Alt")))
            (eat-term-process-output eat-terminal "\e[?1049l")
            (eat-term-redisplay eat-terminal)
            (let ((snapshot (emacsvox-terminal--capture-screen)))
              (should-not (plist-get snapshot :alternate-screen))
              (should (equal (plist-get snapshot :text) "Main"))))
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-screen-diff-classifies-unchanged-and-cursor-only ()
  "Screen diffs keep cursor motion separate from content changes."
  (let* ((old '(:generation 3 :text "one\ntwo" :rows ("one" "two")
                :styles nil :cursor-row 0 :cursor-column 1
                :cursor-type box :size (20 . 4) :alternate-screen nil
                :title "shell" :cwd "/tmp/"))
         (unchanged (emacsvox-terminal--screen-diff old (copy-tree old)))
         (new (copy-tree old)))
    (should (plist-get unchanged :comparable))
    (should (plist-get unchanged :unchanged))
    (should-not (plist-get unchanged :changes))
    (setf (plist-get new :cursor-row) 1
          (plist-get new :cursor-column) 2)
    (let ((diff (emacsvox-terminal--screen-diff old new)))
      (should (equal (plist-get diff :changes) '(cursor)))
      (should (plist-get diff :cursor-moved))
      (should-not (plist-get diff :text-changed))
      (should-not (plist-get diff :style-changed)))))

(ert-deftest emacsvox-eat-screen-diff-extracts-inserted-rows ()
  "Screen diffs retain inserted completion or help rows in display order."
  (let* ((old '(:generation 1 :text "$ git pu" :rows ("$ git pu")
                :styles nil :cursor-row 0 :cursor-column 8
                :cursor-type box :size (80 . 24) :alternate-screen nil
                :title nil :cwd "/tmp/"))
         (new (copy-tree old)))
    (setf (plist-get new :text) "pull  push\n$ git pu"
          (plist-get new :rows) '("pull  push" "$ git pu")
          (plist-get new :cursor-row) 1)
    (let* ((diff (emacsvox-terminal--screen-diff old new))
           (rows (plist-get diff :row-change)))
      (should (equal (plist-get diff :changes) '(text cursor)))
      (should (equal (plist-get diff :text-change)
                     '(:start 0 :old-end 0 :new-end 11)))
      (should (= (plist-get rows :start) 0))
      (should (= (plist-get rows :old-end) 0))
      (should (= (plist-get rows :new-end) 1))
      (should-not (plist-get rows :old-rows))
      (should (equal (plist-get rows :new-rows) '("pull  push"))))))

(ert-deftest emacsvox-eat-screen-diff-finds-same-length-and-style-changes ()
  "Screen diffs detect carriage-return-like and style-only replacement."
  (let* ((plain '(:generation 1 :text "progress 10%" :rows ("progress 10%")
                  :styles nil :cursor-row 0 :cursor-column 12
                  :cursor-type box :size (20 . 2) :alternate-screen nil
                  :title nil :cwd "/tmp/"))
         (progress (copy-tree plain))
         (highlight (copy-tree plain)))
    (setf (plist-get progress :text) "progress 20%"
          (plist-get progress :rows) '("progress 20%")
          (plist-get highlight :styles)
          '((0 8 (:face (:faces (eat-term-bold))))))
    (let ((diff (emacsvox-terminal--screen-diff plain progress)))
      (should (equal (plist-get diff :changes) '(text)))
      (should (equal (plist-get diff :text-change)
                     '(:start 9 :old-end 10 :new-end 10))))
    (let ((diff (emacsvox-terminal--screen-diff plain highlight)))
      (should (equal (plist-get diff :changes) '(style)))
      (should-not (plist-get diff :text-changed))
      (should (plist-get diff :style-changed))
      (should (equal (plist-get diff :style-change)
                     '(:start 0 :old-end 8 :new-end 8))))))

(ert-deftest emacsvox-eat-screen-diff-classifies-metadata-independently ()
  "Resize, alternate display, title, CWD, and cursor type stay semantic."
  (let* ((old '(:generation 4 :text "prompt" :rows ("prompt")
                :styles nil :cursor-row 0 :cursor-column 6
                :cursor-type box :size (80 . 24) :alternate-screen nil
                :title "local" :cwd "/tmp/"))
         (new (copy-tree old)))
    (setf (plist-get new :cursor-type) 'bar
          (plist-get new :size) '(100 . 30)
          (plist-get new :alternate-screen) t
          (plist-get new :title) "editor"
          (plist-get new :cwd) "/tmp/project/")
    (let ((diff (emacsvox-terminal--screen-diff old new)))
      (should
       (equal
        (plist-get diff :changes)
        '(cursor-type size alternate-screen title cwd)))
      (should-not (plist-get diff :text-changed))
      (should-not (plist-get diff :cursor-moved)))))

(ert-deftest emacsvox-eat-screen-diff-refuses-cross-generation-comparison ()
  "Initial and replacement generations do not manufacture content diffs."
  (let* ((old '(:generation 4 :text "old secret" :rows ("old secret")
                :styles nil :cursor-row 0 :cursor-column 10
                :cursor-type box :size (80 . 24) :alternate-screen nil))
         (new '(:generation 5 :text "new prompt" :rows ("new prompt")
                :styles nil :cursor-row 0 :cursor-column 10
                :cursor-type box :size (80 . 24) :alternate-screen nil))
         (initial (emacsvox-terminal--screen-diff nil new))
         (replacement (emacsvox-terminal--screen-diff old new)))
    (should (equal (plist-get initial :changes) '(initial)))
    (should (plist-get initial :initial))
    (should-not (plist-get initial :comparable))
    (should (equal (plist-get replacement :changes) '(generation)))
    (should (plist-get replacement :generation-changed))
    (should-not (plist-get replacement :text-changed))
    (should-not (plist-get replacement :row-change))))

(ert-deftest emacsvox-eat-focus-classifier-finds-one-paired-style-move ()
  "A compact inverse region moved by navigation is a likely highlight."
  (let* ((text "Header\nOne\nTwo\nFooter")
         (selected
          '(:face
            (:attributes
             ((:foreground . "default-bg")
              (:background . "default-fg")))
            :traits
            (inverse-like foreground-color background-color)))
         (old
          (list :generation 3 :text text
                :rows '("Header" "One" "Two" "Footer")
                :styles (list (list 0 6 selected) (list 7 10 selected))
                :cursor-row 1 :cursor-column 1 :cursor-type nil
                :size '(40 . 4) :alternate-screen t))
         (new
          (list :generation 3 :text text
                :rows '("Header" "One" "Two" "Footer")
                :styles (list (list 0 6 selected) (list 11 14 selected))
                :cursor-row 2 :cursor-column 1 :cursor-type nil
                :size '(40 . 4) :alternate-screen t))
         (diff (emacsvox-terminal--screen-diff old new))
         (navigation '(:generation 3 :direction down))
         (focus
          (emacsvox-terminal--likely-focus-change old new diff navigation)))
    (should (equal (plist-get focus :kind) 'highlight))
    (should (equal (plist-get focus :text) "Two"))
    (should (= (plist-get focus :row-start) 2))
    (should (memq 'inverse-like (plist-get focus :traits)))
    (should (eq (plist-get focus :confidence) 'high))
    (should (>= (plist-get focus :score) 8))))

(ert-deftest emacsvox-eat-focus-classifier-scans-dense-highlights-once ()
  "Find the moved label in a dense display with linear comparison cost."
  (let* ((selected '(:traits (inverse-like)))
         (grid (apply #'concat (make-list 30 "x ")))
         (text (concat "One\n" grid "\nTwo\n" grid "\n" grid "\n" grid))
         (static (cl-loop for i below (length text)
                          when (eq (aref text i) ?x)
                          collect (list i (1+ i) selected)))
         (old (list :generation 1 :text text :rows (split-string text "\n")
                    :styles (cons (list 0 3 selected) static)
                    :cursor-row 0 :cursor-column 0 :size '(60 . 6)))
         (new (copy-sequence old))
         (start (string-match "Two" text))
         (compare (symbol-function 'emacsvox-terminal--same-highlight-region-p))
         (comparisons 0))
    (setf (plist-get new :styles)
          (append (seq-take static 30) (list (list start (+ start 3) selected))
                  (nthcdr 30 static))
          (plist-get new :cursor-row) 2)
    (cl-letf (((symbol-function 'emacsvox-terminal--same-highlight-region-p)
               (lambda (a b) (cl-incf comparisons) (funcall compare a b))))
      (let ((focus (emacsvox-terminal--likely-focus-change
                    old new (emacsvox-terminal--screen-diff old new)
                    '(:generation 1 :direction down))))
        (should (equal (plist-get focus :text) "Two"))
        (should (eq (plist-get focus :confidence) 'high))
        (should (<= comparisons (* 2 (1+ (length static)))))))))

(ert-deftest emacsvox-eat-focus-classifier-rejects-weak-style-evidence ()
  "Static headers, theme repaint, resize, and wrong direction fail closed."
  (let* ((text "Header\nOne\nTwo")
         (selected
          '(:face (:attributes ((:background . "selected")))
            :traits (background-color)))
         (rethemed
          '(:face (:attributes ((:background . "other-theme")))
            :traits (background-color)))
         (underline '(:face (:attributes ((:underline . t)))
                      :traits (underline)))
         (old
          (list :generation 1 :text text :rows '("Header" "One" "Two")
                :styles (list (list 0 6 selected))
                :cursor-row 0 :cursor-column 0
                :size '(30 . 3) :alternate-screen t))
         (static-new (copy-tree old))
         (theme-new (copy-tree old)))
    (setf (plist-get static-new :styles)
          (list (list 0 6 selected) (list 11 14 underline))
          (plist-get theme-new :styles) (list (list 0 6 rethemed)))
    (should-not
     (emacsvox-terminal--likely-focus-change
      old static-new (emacsvox-terminal--screen-diff old static-new)
      '(:generation 1 :direction down)))
    (should-not
     (emacsvox-terminal--likely-focus-change
      old theme-new (emacsvox-terminal--screen-diff old theme-new)
      '(:generation 1 :direction down)))
    (let* ((moved (copy-tree old))
           (moved-styles (list (list 7 10 selected))))
      (setf (plist-get moved :styles) moved-styles
            (plist-get moved :cursor-row) 1)
      (let ((diff (emacsvox-terminal--screen-diff old moved)))
        (should-not
         (emacsvox-terminal--likely-focus-change
          old moved diff '(:generation 1 :direction up)))
        (setf (plist-get diff :size-changed) t)
        (should-not
         (emacsvox-terminal--likely-focus-change
          old moved diff '(:generation 1 :direction down)))))))

(ert-deftest emacsvox-eat-focus-classifier-rejects-multiple-style-moves ()
  "Multiple simultaneous highlight transfers are not assigned one focus."
  (let* ((text "A\nB\nC\nD")
         (selected
          '(:face (:attributes ((:background . "selected")))
            :traits (background-color)))
         (old
          (list :generation 2 :text text :rows '("A" "B" "C" "D")
                :styles (list (list 0 1 selected) (list 4 5 selected))
                :cursor-row 0 :cursor-column 0
                :size '(20 . 4) :alternate-screen t))
         (new (copy-tree old)))
    (setf (plist-get new :styles)
          (list (list 2 3 selected) (list 6 7 selected))
          (plist-get new :cursor-row) 1)
    (should-not
     (emacsvox-terminal--likely-focus-change
      old new (emacsvox-terminal--screen-diff old new)
      '(:generation 2 :direction down)))))

(ert-deftest emacsvox-eat-focus-classifier-uses-alternate-screen-cursor-row ()
  "Correlated vertical cursor motion can identify an unchanged TUI row."
  (let* ((old
          '(:generation 7 :text "One\nTwo" :rows ("One" "Two")
            :styles nil :cursor-row 0 :cursor-column 0
            :size (20 . 2) :alternate-screen t))
         (new (copy-tree old)))
    (setf (plist-get new :cursor-row) 1)
    (let* ((diff (emacsvox-terminal--screen-diff old new))
           (focus
            (emacsvox-terminal--likely-focus-change
             old new diff '(:generation 7 :direction down))))
      (should (eq (plist-get focus :kind) 'cursor-row))
      (should (equal (plist-get focus :text) "Two"))
      (should (eq (plist-get focus :confidence) 'medium)))
    (setf (plist-get new :alternate-screen) nil)
    (should-not
     (emacsvox-terminal--likely-focus-change
      old new (emacsvox-terminal--screen-diff old new)
      '(:generation 7 :direction down)))))

(ert-deftest emacsvox-eat-high-confidence-focus-is-native-and-replaceable ()
  "A high-confidence highlight is retained and submitted only once."
  (with-temp-buffer
    (let* ((emacsvox-terminal--generation 6)
           (focus
            '(:kind highlight :text "Two" :confidence high :score 11
              :identity (highlight 6 2 0 selected "Two")))
           (diff (list :style-changed t :likely-focus focus))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox-terminal--screen-quiesced diff '(:generation 6))
        (emacsvox-terminal--screen-quiesced diff '(:generation 6)))
      (should (= (length submissions) 1))
      (should (eq emacsvox-terminal--last-likely-focus focus))
      (should
       (equal
        emacsvox-terminal--last-focus-presentation-identity
        (plist-get focus :identity)))
      (let* ((submission (car submissions))
             (arguments (cadr submission))
             (facts (plist-get arguments :facts))
             (key (plist-get arguments :replacement-key)))
        (should (equal (car submission) "Highlight: Two"))
        (should
         (equal
          facts
          '(:role command-output
            :command-interaction-kind shell
            :events (focus-entered)
            :command-operation output-navigation)))
        (should
         (emacsvox-aural-normalize-input
          facts '(:module terminal :occasion navigation)))
        (should (eq (plist-get arguments :occasion) 'navigation))
        (should (eq (plist-get arguments :delivery-policy) 'replaceable))
        (should (equal (butlast key 2) '(terminal focus)))
        (should (= (car (last key)) 6))))))

(ert-deftest emacsvox-eat-medium-highlight-is-retained-but-not-automatic ()
  "Uncertain style focus remains reviewable without automatic speech."
  (with-temp-buffer
    (let* ((focus
            '(:kind highlight :text "Possible" :confidence medium :score 8
              :identity (highlight 0 1 0 selected "Possible")))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-terminal--screen-quiesced
         (list :style-changed t :likely-focus focus)
         '(:generation 0)))
      (should-not submissions)
      (should (eq emacsvox-terminal--last-likely-focus focus))
      (should-not emacsvox-terminal--last-focus-presentation-identity))))

(ert-deftest emacsvox-eat-alternate-cursor-row-is-automatic-navigation ()
  "A correlated alternate-screen cursor row is spoken despite medium score."
  (with-temp-buffer
    (let* ((focus
            '(:kind cursor-row :text "Second row" :confidence medium :score 8
              :identity (cursor-row 0 1 "Second row")))
           submissions)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox-terminal--screen-quiesced
         (list :cursor-moved t :likely-focus focus)
         '(:generation 0)))
      (should (= (length submissions) 1))
      (should (equal (caar submissions) "Terminal row: Second row"))
      (should (eq (nth 2 (car submissions)) 'navigation))
      (should (eq (nth 4 (car submissions)) 'replaceable)))))

(ert-deftest emacsvox-eat-unclassified-change-invalidates-retained-focus ()
  "Any later unclassified visible change prevents stale focus review."
  (with-temp-buffer
    (let ((emacsvox-terminal--last-likely-focus
           '(:kind highlight :text "Old" :identity old))
          (emacsvox-terminal--last-focus-presentation-identity 'old))
      (emacsvox-terminal--retain-screen-change
       '(:cursor-moved t) '(:generation 0))
      (should-not emacsvox-terminal--last-likely-focus)
      (should-not emacsvox-terminal--last-focus-presentation-identity))))

(provide 'emacsvox-terminal-capture-tests)
;;; emacsvox-terminal-capture-tests.el ends here
