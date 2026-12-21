;;; emacsvox-consult-tests.el --- Consult advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(require 'package)
(package-initialize)
(require 'consult)
(require 'emacsvox-test-speech)
(require 'consult-compile)
(require 'consult-register)
(require 'consult-xref)
(require 'recentf)
(require 'bookmark)
(load (expand-file-name "../lisp/integrations/emacsvox-consult.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-consult-advice-is-current-and-direct ()
  "Current Consult targets use native advice directly."
  (dolist (target emacsvox-consult--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defun emacsvox-test--consult-command (command keys &optional prefix)
  "Run COMMAND with KEYS for its prompt and optional PREFIX."
  (let ((unread-command-events (append (kbd keys) '(7 7)))
        (completion-styles '(basic)) (consult-preview-key nil)
        (minibuffer-message-timeout 0) (emacsvox-speak-messages nil))
    (emacsvox-test--command-output command prefix)))

(defun emacsvox-test--consult-result (out)
  "Check OUT for a single Consult result after any prompt feedback."
  (let ((results
         (cl-remove-if-not
          (lambda (plan)
            (eq 'consult (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
          (cadr out))))
    (should (= 1 (length results)))
    (car results)))

(ert-deftest emacsvox-consult-graphical-open-reads-the-selected-buffer-once ()
  "Report the destination after Return, including commands that call consult-buffer."
  (skip-unless (display-graphic-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (let* ((default-directory (file-name-as-directory directory))
             (file (expand-file-name "BlueAlbum.txt" directory))
             (recentf-list (list file))
             (consult-buffer-sources '(consult-source-buffer))
             (consult-project-buffer-sources '(consult-source-project-buffer))
             (consult-project-function (lambda (&optional _prompt) default-directory))
             (source (current-buffer)))
        (with-temp-file file (insert "Unrelated line\n"))
        (let ((target (find-file-noselect file)))
          (unwind-protect
              (progn
                (with-current-buffer target (setq-local header-line-format "Garden notes"))
                (dolist (command '(consult-buffer consult-project-buffer
                                   consult-buffer-other-window consult-recent-file))
                  (switch-to-buffer source)
                  (let* ((keys (if (eq command 'consult-recent-file) "TAB RET"
                                 "B l u e A l b u m . t x t RET"))
                         (out (emacsvox-test--consult-command command keys))
                         (wire (car out))
                         (final (car (last (split-string wire "/close-object\\.")))))
                    (should (eq target (window-buffer)))
                    (should (= 2 (length (split-string final "/open-object\\."))))
                    (should (= 2 (length (split-string final "BlueAlbum\\.txt"))))
                    (should (string-search "Garden notes" final))
                    (should (< (string-search "BlueAlbum.txt" final)
                               (string-search "Garden notes" final)))
                    (should (eq 'consult
                                (plist-get (emacsvox-aural-concrete-plan-context
                                            (car (last (cadr out)))) :module))))))
            (kill-buffer target)))))))

(ert-deftest emacsvox-consult-graphical-buffer-choices-keep-title-masks ()
  "Tab completes the real buffer name and reads the public part of the choice."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((consult-buffer-sources '(consult-source-buffer))
          (consult-project-buffer-sources '(consult-source-project-buffer))
          (consult-project-function (lambda (&optional _prompt) default-directory))
          (source (current-buffer)))
      (dolist (command '(consult-buffer consult-project-buffer consult-buffer-other-window))
        (dolist (private '(nil t))
          (with-temp-buffer
            (rename-buffer "Report Oranges.md")
            (setq-local header-line-format
                        (concat (propertize "Oranges" 'secret private) " Notes"))
            (let ((target (current-buffer)))
              (switch-to-buffer source)
              (let* ((out (emacsvox-test--consult-command command "R e p TAB RET"))
                     (wire (car out)))
                (should (eq target (window-buffer)))
                (should (equal (buffer-name target) "Report Oranges.md"))
                (should (string-search "ort Oranges.md" wire))
                (when private
                  (dolist (text (cddr out))
                    (should-not (string-search "Oranges" text))))))))))))

(ert-deftest emacsvox-consult-graphical-bookmark-reports-the-operation ()
  "Distinguish setting a new or default bookmark from following an existing one."
  (skip-unless (display-graphic-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (let* ((file (expand-file-name "fruit.txt" directory))
             (bookmark-default-file (expand-file-name "bookmarks" directory))
             (bookmark-save-flag nil) (bookmark-use-annotations nil)
             (bookmark-alist nil) (bookmark-alist-modification-count 0))
        (with-temp-file file (insert "Red pear\nBlue plum\n"))
        (let ((source (find-file-noselect file)))
          (unwind-protect
              (progn
                (switch-to-buffer source)
                (goto-char (point-min))
                (forward-line 1)
                (bookmark-set "Fruit")
                (goto-char (point-min))
                (let* ((out (emacsvox-test--consult-command 'consult-bookmark "F r u i t RET"))
                       (wire (car out)))
                  (should (= (point) (bookmark-get-position "Fruit")))
                  (should (string-search "Blue plum" wire))
                  (should (= 2 (length (split-string wire "/select-object\\."))))
                  (should (equal '(focus-entered)
                                 (plist-get (emacsvox-aural-concrete-plan-facts
                                             (emacsvox-test--consult-result out)) :events))))
                (goto-char (point-min))
                (pcase-dolist (`(,keys ,name) '(("RET" "Fruit") ("G r e e n RET" "Green")))
                  (let* ((out (emacsvox-test--consult-command 'consult-bookmark keys))
                         (wire (car out)))
                    (should (= (point-min) (bookmark-get-position name)))
                    (should (string-search (concat "Set bookmark " name) wire))
                    (should (= 2 (length (split-string wire "/mark-object\\."))))
                    (should-not (string-search "/select-object." wire))
                    (should-not (string-search "Red pear" wire))
                    (should (equal '(object-changed)
                                   (plist-get (emacsvox-aural-concrete-plan-facts
                                               (emacsvox-test--consult-result out)) :events))))))
            (kill-buffer source)))))))

(ert-deftest emacsvox-consult-graphical-paste-reads-only-the-insertion ()
  "Confirm each kill ring choice once.  Never speak the surrounding text."
  (skip-unless (display-graphic-p))
  (dolist (command '(consult-yank-from-kill-ring consult-yank-pop consult-yank-replace))
    (dolist (kind '(short large private))
      (ert-info ((format "%s %s" command kind))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "WestEast")
            (goto-char 5)
            (let* ((last-command 'ignore)
                   (interprogram-paste-function nil)
                   (kill-ring (list "Yellow"
                                    (concat "Green " (if (eq kind 'private)
                                                         (propertize "Pear" 'secret t)
                                                       "Pear"))))
                   (kill-ring-yank-pointer kill-ring)
                   (ems--large-text-size (if (eq kind 'large) 10 11))
                   (out (emacsvox-test--consult-command command "G r e e n RET"))
                   (wire (car out)))
              (should (equal "WestGreen PearEast" (buffer-string)))
              (should (= 2 (length (split-string wire "/yank-object\\."))))
              (let ((result (emacsvox-test--consult-result out)))
                (should (eq 'edit (plist-get (emacsvox-aural-concrete-plan-context result)
                                              :occasion)))
                (should (equal '(object-changed)
                               (plist-get (emacsvox-aural-concrete-plan-facts result) :events))))
              (should (string-search (if (eq kind 'large)
                                         "Pasted 10 characters"
                                       "Green Pear")
                                     wire))
              (dolist (text (cons wire (cddr out)))
                (should-not (string-match-p "West\\|East\\|Yellow" text)))
              (unless (eq kind 'short)
                (dolist (text (if (eq kind 'large) (cons wire (cddr out)) (cddr out)))
                  (should-not (string-search "Pear" text)))))))))))

(ert-deftest emacsvox-consult-graphical-replacement-keeps-the-next-yank-in-bounds ()
  "After replacing a paste, another yank must leave adjacent text intact."
  (skip-unless (display-graphic-p))
  (dolist (prefix '(nil (4)))
    (dolist (command '(consult-yank-replace consult-yank-pop))
      (ert-info ((format "%s %S" command prefix))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "WestEastward")
            (goto-char 5)
            (let* ((interprogram-paste-function nil)
                   (kill-ring (list "Yellow" "Green" "Blue"))
                   (kill-ring-yank-pointer kill-ring)
                   (last-command 'ignore))
              (emacsvox-test--command-output 'yank prefix)
              (setq last-command 'yank)
              (let ((out (emacsvox-test--consult-command command "G r e e n RET")))
                (should (equal (buffer-string) "WestGreenEastward"))
                (should (= 5 (if prefix (point) (mark))))
                (should (= 10 (if prefix (mark) (point))))
                (should (string-search "Green" (car out)))
                (should-not (string-search "East" (car out)))
                (emacsvox-test--consult-result out))
              (setq last-command 'yank)
              (emacsvox-test--command-output 'yank-pop 2)
              (should (string-match-p "\\`West\\(Blue\\|Yellow\\)Eastward\\'" (buffer-string))))))))))

(ert-deftest emacsvox-consult-graphical-choice-keeps-its-preview-on-screen ()
  "Read an explicit preview, a typed line number and the real destination.
An automatic preview in a list still visits the line without interrupting
the choice, even when a timer runs during a later command."
  (skip-unless (display-graphic-p))
  (dolist (case '((consult-mark any "2 TAB <f8> RET" 1)
                  (consult-mark (:debounce 0.02 any) "2 TAB <f8> RET" 1)
                  (consult-mark "<f9>" "2 TAB <f9> <f8> RET" 2)
                  (consult-mark (:debounce 0.02 any "<f9>") "2 TAB <f9> <f8> RET" 2)
                  (consult-goto-line any "2 <f8> RET" 2)))
    (ert-info ((format "%S" case))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "Red\nBlue pear\nGreen\n")
          (goto-char 1)
          (let* ((mark-ring (list (copy-marker 5)))
                 (completion-styles '(basic)) (emacsvox-speak-messages t)
                 (consult-preview-key (nth 1 case))
                 (unread-command-events (append (kbd (nth 2 case)) '(7 7)))
                 (minibuffer-message-timeout 0)
                 preview
                 (consult-after-jump-hook
                  (cons (lambda ()
                          (when (active-minibuffer-window)
                            (setq preview (line-number-at-pos))))
                        consult-after-jump-hook)))
            (minibuffer-with-setup-hook
                (lambda ()
                  (use-local-map (copy-keymap (current-local-map)))
                  (local-set-key
                   (kbd "<f8>")
                   (lambda ()
                     (interactive)
                     (with-timeout (1 nil)
                       (while (not preview) (sleep-for 0.01)))
                     (emacsvox-aural-flush-pending-deliveries tts-speaker-process))))
              (let* ((out (emacsvox-test--command-output (car case)))
                     (plans (cl-count-if
                             (lambda (plan)
                               (eq 'consult
                                   (plist-get (emacsvox-aural-concrete-plan-context plan)
                                              :module)))
                             (cadr out))))
                (should (eq 2 preview))
                (should (= 2 (line-number-at-pos)))
                (should (= (nth 3 case) plans))
                (should (string-search "Blue pear" (car out)))))))))))

(ert-deftest emacsvox-consult-graphical-location-choices-keep-source-speech ()
  "Protect marked words in the choice as well as at the destination."
  (skip-unless (display-graphic-p))
  (dolist (command '(consult-register consult-mark consult-global-mark
                     consult-line consult-outline))
    (dolist (kind '(secret overlay mute visible))
      (ert-info ((format "%s %s" command kind))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "Red\n* Blue Oranges Plum\nMarket\n")
            (goto-char 1)
            (pcase kind
              ('secret (put-text-property 12 19 'secret t))
              ('overlay (overlay-put (make-overlay 12 19) 'secret t))
              ('mute (put-text-property 12 19 'personality 'inaudible))
              ('visible (overlay-put (make-overlay 12 19) 'invisible t)))
            (let* ((voice-lock-mode t)
                   (pos (copy-marker 5)) (outline-regexp "[*]+")
                   (mark-ring (list pos)) (global-mark-ring (list pos))
                   (register-alist (list (cons ?z pos)))
                   (consult-fontify-preserve (not (eq kind 'secret)))
                   (out (emacsvox-test--consult-command
                         command (if (eq command 'consult-line) "* TAB RET" "TAB RET"))))
              (should (= 2 (line-number-at-pos)))
              (let ((result (emacsvox-test--consult-result out)))
                (should (eq 'navigation
                            (plist-get (emacsvox-aural-concrete-plan-context result) :occasion)))
                (should (equal '(focus-entered)
                               (plist-get (emacsvox-aural-concrete-plan-facts result) :events))))
              (should (string-search "Plum" (car out)))
              (pcase kind
                ('visible (should (string-search "Oranges" (car out))))
                ('mute (should-not (string-search "Oranges" (car out))))
                (_ (emacsvox-test--check-live-only out "Oranges"))))))))))

(ert-deftest emacsvox-consult-graphical-multi-line-choices-stay-with-their-buffer ()
  "A protected line must not silence a public copy from another buffer."
  (skip-unless (display-graphic-p))
  (with-temp-buffer
    (insert "Blue Oranges Plum\n")
    (let ((plain (current-buffer)) batches)
      (with-temp-buffer
        (insert "Blue " (propertize "Oranges" 'secret t) " Plum\n")
        (consult--line-multi-candidates
         (list (current-buffer) plain) "Blue" (lambda (batch) (push batch batches)))
        (should (= 2 (length batches)))
        (dolist (batch batches)
          (let* ((public (eq batch (car batches)))
                 (unread-command-events '(9 13 7 7))
                 (completion-styles '(basic))
                 answer
                 (out (emacsvox-test--command-output
                       (lambda ()
                         (interactive)
                         (setq answer (completing-read "Line: " batch nil t "Bl"))))))
            (should (equal answer (car batch)))
            (should (string-search "Plum" (car out)))
            (if public
                (should (string-search "Oranges" (car out)))
              (emacsvox-test--check-live-only out "Oranges"))))))))

(ert-deftest emacsvox-consult-xref-choices-follow-open-source-lines ()
  "Retain the marks of one line split between hits, even outside a narrowing."
  (ert-with-temp-directory dir
    (with-temp-buffer
      (let* ((file (expand-file-name "Orchard.txt" dir))
             (other (expand-file-name "Missing.txt" dir))
             (buffer-file-name file)
             (items (list (xref-make-match "Apple Pear " (xref-make-file-location file 2 0) 5)
                          (xref-make-match "Apple Plum" (xref-make-file-location file 2 11) 5)
                          (xref-make "Berry" (xref-make-file-location other 1 0))))
             (consult-xref--fetcher (lambda () items)))
        (insert "Start\nApple Pear Apple Plum\n")
        (goto-char (point-min))
        (search-forward "Pear")
        (overlay-put (make-overlay (- (point) 4) (point)) 'secret t)
        (overlay-put (make-overlay 7 11) 'invisible t)
        (search-forward "Plum")
        (put-text-property (- (point) 4) (point) 'personality 'inaudible)
        (narrow-to-region 1 6)
        (goto-char 3)
        (set-buffer-modified-p nil)
        (with-temp-buffer
          (pcase-let ((`(,first ,second ,third) (consult-xref--candidates)))
            (should (eq (car items) (get-text-property 0 'consult-xref first)))
            (should (string-suffix-p "Apple Pear " first))
            (should (string-suffix-p "Apple Plum" second))
            (should (string-suffix-p "Berry" third))
            (should-not (get-file-buffer other))
            (insert first " " second)
            (goto-char 1)
            (let* ((voice-lock-mode t)
                   (out (emacsvox-test--command-output #'emacsvox-speak-line)))
              (emacsvox-test--check-live-only out "Pear")
              (should (string-search "Orchard" (car out)))
              (should (string-search "Apple" (car out)))
              (should-not (string-search "Plum" (car out))))))
        (should (= 3 (point)))
        (should (= 6 (point-max)))
        (should-not (buffer-modified-p))))))

(ert-deftest emacsvox-consult-xref-match-before-restoring-voices ()
  "Respect an existing mute, and skip stale or incomplete summaries."
  (with-temp-buffer
    (insert (propertize "Blue" 'personality 'voice-animate) " "
            (propertize "Jam" 'personality 'inaudible))
    (let* ((location (xref-make-buffer-location (current-buffer) 2))
           (items (mapcar (lambda (text) (xref-make text location))
                          (list "Blue Jam" (concat (propertize "Blue" 'personality 'inaudible) " Jam")
                                "Blue Red" "Blue")))
           (consult-xref--fetcher (lambda () items)))
      (pcase-let ((`(,ordinary ,muted ,stale ,short) (consult-xref--candidates)))
        (should (eq 'voice-animate (get-text-property (string-search "Blue" ordinary)
                                                      'personality ordinary)))
        (should (eq 'inaudible (get-text-property (string-search "Blue" muted)
                                                   'personality muted)))
        (dolist (choice (list stale short))
          (should-not (text-property-not-all 0 (length choice) 'personality nil choice)))))))

(ert-deftest emacsvox-consult-grep-choices-follow-verified-open-lines ()
  "Keep voices and redaction on matching rows, including truncated context."
  (ert-with-temp-directory directory
    (let* ((default-directory (file-name-as-directory directory))
           (file (expand-file-name "Garden.txt"))
           (format-rows (funcall (consult--grep-format (lambda (_) nil)) #'identity))
           (consult-grep-max-columns 12))
      (with-temp-file file (insert "Market\nBlue Oranges Pear\nBlue Mango\n"))
      (let ((source (find-file-noselect file)))
        (unwind-protect
            (progn
              (with-current-buffer source
                (goto-char (point-min))
                (search-forward "Oranges")
                (overlay-put (make-overlay (- (point) 7) (point)) 'secret t)
                (search-forward "Mango")
                (with-silent-modifications
                  (put-text-property (- (point) 5) (point) 'personality 'inaudible))
                (overlay-put (make-overlay 8 12) 'invisible t)
                (narrow-to-region 1 7)
                (goto-char 4))
              (with-temp-buffer
                ;; The asynchronous callback can run in another directory.
                (setq default-directory temporary-file-directory)
                (funcall format-rows "Blue")
                (pcase-let ((`(,hit ,context ,changed ,other)
                             (funcall format-rows
                                      '("./Garden.txt\0002:Blue Oranges Pear"
                                        "Garden.txt\0003-Blue Mango"
                                        "Garden.txt\0003:Blue Apple"
                                        "Other.txt\0003:Blue Mango"))))
                  (should (equal hit "Garden.txt:2:Blue Oranges"))
                  (should (equal context "Garden.txt-3-Blue Mango"))
                  (should (get-text-property (1- (length context)) 'personality context))
                  (dolist (row (list changed other))
                    (should-not (text-property-not-all 0 (length row) 'personality nil row)))
                  (should-not (get-file-buffer (expand-file-name "Other.txt" directory)))
                  (insert hit " " context)
                  (goto-char 1)
                  (let* ((voice-lock-mode t)
                         (out (emacsvox-test--command-output #'emacsvox-speak-line)))
                    (emacsvox-test--check-live-only out "Oranges")
                    (should (string-search "Blue" (car out)))
                    (should-not (string-search "Mango" (car out))))))
              (with-current-buffer source
                (should (= 4 (point)))
                (should (= 7 (point-max)))
                (should-not (buffer-modified-p))))
          (kill-buffer source))))))

(ert-deftest emacsvox-consult-graphical-register-operations-use-the-actual-result ()
  "Read a location, a paste or the empty result through either register chooser."
  (skip-unless (display-graphic-p))
  (require 'rect)
  (dolist (command '(consult-register-load consult-register))
    (dolist (kind '(jump string number rectangle empty))
      (ert-info ((format "%s %s" command kind))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "WestEast\nBlue sky\n")
            (goto-char 5)
            (let* ((register-preview-delay nil)
                   (value (pcase kind
                            ('jump (copy-marker 10)) ('string "Lime")
                            ('number 351) ('rectangle '("Red" "Green")) ('empty "")))
                   (register-alist (list (cons ?z value)))
                   (out (emacsvox-test--consult-command
                         command (if (eq command 'consult-register) "TAB RET" "z")))
                   (plan (emacsvox-test--consult-result out))
                   (context (emacsvox-aural-concrete-plan-context plan))
                   (wire (car out)))
              (should (eq value (get-register ?z)))
              (should (equal (buffer-string)
                             (pcase kind
                               ('string "WestLimeEast\nBlue sky\n")
                               ('rectangle "WestRedEast\nBlueGreen sky\n")
                               ('number "West351East\nBlue sky\n")
                               (_ "WestEast\nBlue sky\n"))))
              (should-not (string-match-p "West\\|East" wire))
              (pcase kind
                ('jump
                 (should (= (point) 10))
                 (should (eq (plist-get context :occasion) 'navigation))
                 (should (string-search "/large-movement." wire))
                 (should (string-search "sky" wire)))
                ('empty
                 (should (string-search "Nothing pasted" wire))
                 (should-not (string-search "/yank-object." wire)))
                (_
                 (should (eq (plist-get context :occasion) 'edit))
                 (should (= 2 (length (split-string wire "/yank-object\\."))))
                 (should (string-match-p (pcase kind
                                           ('rectangle "Red.*Green") ('number "351") (_ "Lime"))
                                         (string-replace "\n" " " wire))))))))))))

(ert-deftest emacsvox-consult-graphical-compiler-choices-protect-the-diagnostic ()
  "Follow an error to its source or the diagnostic, keeping the marked words private."
  (skip-unless (display-graphic-p))
  (ert-with-temp-directory directory
    (save-window-excursion
      (let* ((default-directory (file-name-as-directory directory))
             (file (expand-file-name "fruit.c" directory))
             (consult-project-function nil)
             (compilation-last-buffer nil))
        (with-temp-file file (insert "Garden\nplum pear\nApple\n"))
        (unwind-protect
            (with-temp-buffer
              (rename-buffer (generate-new-buffer-name "*Garden build*"))
              (compilation-mode)
              (let ((inhibit-read-only t))
                (insert "Compiling\nfruit.c:2:1: error: Blue Oranges\n")
                (compilation--ensure-parse (point-max))
                (goto-char 1)
                (search-forward "Oranges")
                (put-text-property (match-beginning 0) (match-end 0) 'secret t))
              (let ((log (current-buffer)))
                (dolist (prefix '(nil (4)))
                  (with-temp-buffer
                    (switch-to-buffer (current-buffer))
                    (let* ((out (emacsvox-test--consult-command
                                 'consult-compile-error "TAB RET" prefix))
                           (target (if prefix log (get-file-buffer file))))
                      (should (eq target (window-buffer)))
                      (should (= 2 (line-number-at-pos)))
                      (should (string-search "Oranges" (car out)))
                      (should (string-search (if prefix "Blue" "plum pear") (car out)))
                      ;; The second reading used to cancel the first before delivery.
                      (let ((events (mapcar #'read (split-string (nth 3 out) "\n" t))))
                        (should (= 1 (cl-count-if
                                      (lambda (event)
                                        (and (eq (plist-get event :event) 'submission-start)
                                             (equal (plist-get event :buffer) (buffer-name target))
                                             (plist-get event :content)))
                                      events))))
                      (should (= 2 (length (split-string (car out) "/select-object\\."))))
                      (should (equal '(focus-entered)
                                     (plist-get (emacsvox-aural-concrete-plan-facts
                                                 (emacsvox-test--consult-result out)) :events)))
                      (dolist (item (cdr out))
                        (should-not (string-search "Oranges" (format "%S" item)))))))))
          (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer)))))))

(ert-deftest emacsvox-consult-graphical-async-indicator-voices ()
  "Resolve the glyph that Consult actually displays in the minibuffer."
  (skip-unless (display-graphic-p))
  (let ((sink (funcall (consult--async-indicator) #'ignore))
        (unread-command-events (list ?\r))
        (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
        indicators)
    (minibuffer-with-setup-hook
        (lambda ()
          (funcall sink 'setup)
          (unwind-protect
              (dolist (state '(running finished failed))
                (funcall sink (vector 'indicator state))
                (push (get-char-property (- (minibuffer-prompt-end) 2) 'display)
                      indicators))
            (funcall sink 'destroy)))
      (read-from-minibuffer "Search: "))
    (let ((voice-lock-mode t))
      (should
       (equal
        (mapcar
         (lambda (glyph)
           (let* ((text (emacsvox-aural-prepare-text glyph))
                  (plan (get-text-property 0 emacsvox-aural-concrete-plan-property text)))
             (emacsvox-aural-concrete-content-voice-request
              (emacsvox-aural-concrete-plan-content plan))))
         (nreverse indicators))
        '(animate monotone lighten))))))

(provide 'emacsvox-consult-tests)
;;; emacsvox-consult-tests.el ends here
