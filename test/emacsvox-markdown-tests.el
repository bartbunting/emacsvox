;;; emacsvox-markdown-tests.el --- Markdown advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'markdown-mode)
(load (expand-file-name "../lisp/integrations/emacsvox-markdown.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(require 'emacsvox-test-speech)
(defalias 'emacsvox-markdown-test--command #'emacsvox-test--command-output)

(defun emacsvox-markdown-test--protect (word kind)
  "Mark WORD with a secret property or overlay of KIND."
  (save-excursion
    (goto-char (point-min))
    (search-forward word)
    (let ((start (- (point) (length word))))
      (if (eq kind 'overlay)
          (overlay-put (make-overlay start (point)) 'secret ?x)
        (put-text-property start (point) 'secret ?x)))))

(defun emacsvox-markdown-test--check-mask (output)
  "Read all three words.  Only the marked word is absent from records."
  (pcase-let ((`(,wire ,plans ,history ,diagnostics) output))
    (should plans)
    (emacsvox-test--check-live-only output "PrivateWord")
    (dolist (text (list wire history diagnostics))
      (should (string-search "Public" text))
      (should (string-search "After" text)))))

(defun emacsvox-markdown-test--presentation-snapshot ()
  "Return copied semantic state at the current output boundary."
  (list
   (copy-tree emacsvox-aural-submission-facts)
   emacsvox-aural-submission-module
   emacsvox-aural-submission-occasion
   (copy-tree emacsvox-aural-submission-context)))

(defun emacsvox-markdown-test--compatibility-cues (facts occasion)
  "Return compatibility cues resolved for FACTS and OCCASION."
  (let* ((context
          (list
           :module 'markdown
           :mode 'markdown-mode
           :mode-lineage '(markdown-mode text-mode)
           :occasion occasion))
         (plan (emacsvox-aural-resolve-active facts context)))
    (mapcar
     #'emacsvox-aural-action-cue
     (emacsvox-aural-render-plan-before plan))))

(ert-deftest emacsvox-markdown-current-advice-is-direct ()
  "Every registered Markdown target exists and uses direct advice."
  (dolist (entry emacsvox-markdown--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-markdown--removed-targets)
    (should-not (fboundp target))))

(defun emacsvox-markdown-test--mark-label ()
  "Mark a copied label with a voice, a secret and an explicit mute."
  (setq-local voice-lock-mode t)
  (goto-char (point-min))
  (search-forward "Public")
  (put-text-property (match-beginning 0) (point) 'personality 'voice-animate)
  (search-forward "PrivateWord")
  (overlay-put (make-overlay (match-beginning 0) (point)) 'secret ?*)
  (search-forward "Muted")
  (put-text-property (match-beginning 0) (point) 'personality 'inaudible))

(defun emacsvox-markdown-test--check-label (command-output)
  "Check COMMAND-OUTPUT and subsequent review of a generated label."
  (let ((case-fold-search t)
        (review (emacsvox-markdown-test--command 'emacsvox-speak-line)))
    (dolist (result (list command-output review))
      (let ((wire (car result)))
        (should (string-match-p "Public" wire))
        (should (string-match-p "PrivateWord" wire))
        (should (string-match-p "After" wire))
        (should-not (string-match-p "Muted" wire))
        (should-not (string-match-p "PrivateWord" (prin1-to-string (cdr result))))))
    (save-excursion
      (beginning-of-line)
      (search-forward "Public" (line-end-position))
      (should (eq (get-text-property (match-beginning 0) 'personality) 'voice-animate))
      (search-forward "Muted" (line-end-position))
      (should (eq (get-text-property (match-beginning 0) 'personality) 'inaudible))
      (search-forward "After" (line-end-position))
      (should-not (memq (get-text-property (match-beginning 0) 'personality)
                        '(inaudible voice-animate))))))

(ert-deftest emacsvox-markdown-reference-list-keeps-label-voices-and-targets ()
  "The link list copies the label without changing the button or its target."
  (dolist (image '("" "!"))
    (save-window-excursion
      (with-temp-buffer
        (markdown-mode)
        (switch-to-buffer (current-buffer))
        (insert "Try " image "[Public PrivateWord Muted After][x] [Two][x].\n\n[x]: pear\n")
        (emacsvox-markdown-test--mark-label)
        (search-forward "[x]:")
        (backward-char 2)
        (let* ((source (current-buffer))
               (output (emacsvox-markdown-test--command 'markdown-reference-goto-link))
               (list-buffer (current-buffer)))
          (should-not (eq source list-buffer))
          (unwind-protect
              (progn
                (should (equal (button-label (button-at (point)))
                               "Public PrivateWord Muted After"))
                (emacsvox-markdown-test--check-label output)
                (call-interactively #'push-button)
                (should (eq source (current-buffer)))
                (should (= (point) 5)))
            (when (buffer-live-p list-buffer) (kill-buffer list-buffer))))))))

(ert-deftest emacsvox-markdown-reference-definition-reports-creation ()
  "Identify the empty definition created by either command, once."
  (dolist (direct '(nil t))
    (dolist (reading '(nil t))
      (with-temp-buffer
        (markdown-mode)
        (insert "Try ![One][Fruit] here.\n\nOther text.\n")
        (goto-char 8)
        (let* ((markdown-reference-location (if reading 'immediately 'end))
               (emacsvox-markdown-reading-mode reading)
               (command (if direct 'markdown-reference-goto-definition (key-binding (kbd "C-c C-d"))))
               (out (emacsvox-markdown-test--command command))
               (wire (car out))
               (plan (car (cadr out))))
          (should (equal (buffer-substring-no-properties (line-beginning-position) (point))
                         "[fruit]: "))
          (should (and (eolp) (string-search "Definition created" wire)))
          (should (string-search "fruit" wire))
          (should-not (string-match-p "Other text\\|Try" wire))
          (should (= 2 (length (split-string wire "large-movement\\.ogg"))))
          (should (eq 'edit (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
          (should (eq 'markdown-link (plist-get (emacsvox-aural-concrete-plan-facts plan) :role)))
          (should (memq 'object-changed (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                   :events))))))))

(ert-deftest emacsvox-markdown-reference-definition-needs-a-reference ()
  "An ordinary line has no reference.  A repeat should give the same answer."
  (with-temp-buffer
    (markdown-mode)
    (insert "Ordinary text.\n")
    (goto-char 5)
    (dotimes (_ 2)
      (let ((out (emacsvox-markdown-test--command 'markdown-reference-goto-definition)))
        (should (= 5 (point)))
        (should (string-search "No reference link" (car out)))
        (should-not (string-match-p "\\.ogg\\|Ordinary" (car out)))
        (should (memq 'operation-failed
                      (plist-get (emacsvox-aural-concrete-plan-facts (caadr out)) :events)))))))

(ert-deftest emacsvox-markdown-reference-definition-keeps-the-copied-name ()
  "Keep speech properties on a lowercased name, leaving the URL editable."
  (dolist (reference '("[Link][Public PrivateWord Muted After]"
                       "[Public PrivateWord Muted After][]"))
    (with-temp-buffer
      (markdown-mode)
      (setq-local voice-lock-mode t)
      (insert "Try " reference ".\n")
      (emacsvox-markdown-test--mark-label)
      (goto-char 7)
      (let* ((markdown-reference-location 'end)
             (result (emacsvox-markdown-test--command 'markdown-reference-goto-definition)))
        (should (equal (buffer-substring-no-properties (line-beginning-position) (point))
                       "[public privateword muted after]: "))
        (emacsvox-markdown-test--check-label result)
        (insert "address")
        (should-not (get-text-property (1- (point)) 'emacsvox-aural--password-source))
        (should-not (get-text-property (1- (point)) 'personality))))))

(defun emacsvox-markdown-test--label-voice (command)
  "Return the prepared voice on Apples and the actual output of COMMAND."
  ;; The plan for the line number can have a different voice.
  (let ((speak (symbol-function 'tts-speak)) voice)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text &rest args)
                 (when-let* ((position (string-search "Apples" text))
                             (plan (emacsvox-aural-concrete-plan-at position text)))
                   (setq voice (emacsvox-aural-concrete-content-voice-request
                                (emacsvox-aural-concrete-plan-content plan))))
                 (apply speak text args))))
      (let ((output (emacsvox-markdown-test--command command)))
        (list voice (car output))))))

(ert-deftest emacsvox-markdown-reference-list-follows-document-voices ()
  "Use the source settings on first reading and review without sharing edits."
  (pcase-dolist (`(,enabled ,face ,expected)
                 '((t voice-animate animate) (t inaudible inaudible)
                   (nil voice-animate default)))
    (ert-info ((format "Voice Lock %S, bold %S" enabled face))
      (save-window-excursion
        (with-temp-buffer
          (markdown-mode)
          (switch-to-buffer (current-buffer))
          (insert "[Apples][fruit] or [Pears][fruit].\n\n[fruit]: plum\n")
          (search-backward "fruit")
          (setq-local voice-lock-mode enabled
                      voice-setup-local-map (make-hash-table :test #'eq))
          (puthash 'bold face voice-setup-local-map)
          (let* ((source (current-buffer))
                 (entry (emacsvox-markdown-test--label-voice (key-binding (kbd "C-c C-d"))))
                 (destination (current-buffer)))
            (should-not (eq source destination))
            (unwind-protect
                (progn
                  (pcase-dolist (`(,voice ,wire)
                                 (list entry (emacsvox-markdown-test--label-voice
                                              'emacsvox-speak-line)))
                    (should (eq voice expected))
                    (should (string-search "line 1" wire))
                    (if (eq expected 'inaudible)
                        (should-not (string-search "Apples" wire))
                      (should (string-search "Apples" wire))))
                  (should-not (eq voice-setup-local-map
                                  (buffer-local-value 'voice-setup-local-map source))))
              (kill-buffer destination))))))))

(ert-deftest emacsvox-markdown-jumps-read-the-reference-or-footnote-destination ()
  "Both the context key and the direct commands read the actual destination."
  (pcase-dolist
      (`(,label ,command ,line ,word)
       '(("Fruit" markdown-reference-goto-definition 3 "orange")
         ("code]:" markdown-reference-goto-link 1 "Try")
         ("note]" markdown-footnote-goto-text 7 "Pears")
         ("Pears" markdown-footnote-return 5 "Apples")))
    (dolist (reading '(nil t))
      (dolist (direct '(nil t))
        (ert-info ((format "%S, direct %s, reading %s" command direct reading))
          (with-temp-buffer
            (markdown-mode)
            (insert "Try [Fruit][code] here.\n\n[code]: orange\n\n"
                    "Apples[^note] here.\n\n[^note]: Pears.\n")
            (goto-char 1)
            (search-forward label)
            (goto-char (match-beginning 0))
            (let* ((emacsvox-markdown-reading-mode reading)
                   (target (if direct command (key-binding (kbd "C-c C-d"))))
                   (out (emacsvox-markdown-test--command target))
                   (wire (car out))
                   (plan (car (cadr out))))
              (should (= line (line-number-at-pos)))
              (should (string-search word wire))
              (should (= 1 (cl-count "large-movement"
                                     (split-string wire "[/.]" t) :test #'equal)))
              (should (eq 'markdown (plist-get (emacsvox-aural-concrete-plan-context plan)
                                               :module)))
              (should (memq 'markdown-structure-navigated
                            (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
              (when (and reading (= line 7))
                (should (string-search "Footnote note" wire))))))))))

(ert-deftest emacsvox-markdown-jumps-read-the-first-use-in-the-link-list ()
  "Read the first button once, without an extra button sound or View instructions."
  (dolist (direct '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (markdown-mode)
        (switch-to-buffer (current-buffer))
        (insert "Try [One][fruit] and [Two][fruit].\n\n[fruit]: pear\n")
        (search-backward "fruit")
        (let* ((source (current-buffer))
               (emacsvox-last-message nil) (emacsvox-speak-messages t)
               (command (if direct 'markdown-reference-goto-link (key-binding (kbd "C-c C-d"))))
               (out (emacsvox-markdown-test--command command))
               (wire (car out)) (plans (cadr out)) (destination (current-buffer)))
          (should-not (eq source destination))
          (unwind-protect
              (progn
                (should (equal "One" (button-label (button-at (point)))))
                ;; A voice change can separate the label from the line number.
                (should (equal "One (line 1)"
                               (mapconcat #'identity
                                          (cl-loop for line in (split-string wire "\n")
                                                   when (string-match "^q {\\(.*\\) }$" line)
                                                   collect (match-string 1 line)))))
                (should-not (string-match-p "button\\.ogg\\|View mode\\|Two" wire))
                (should (string-search "large-movement" wire))
                (should (= 1 (length plans)))
                (should (eq 'button (plist-get (emacsvox-aural-concrete-plan-facts
                                                (car plans)) :role))))
            (kill-buffer destination)))))))

(ert-deftest emacsvox-markdown-link-section-left-unfollowed ()
  "Distinguish opening a document from reaching the section in the link."
  (let* ((file (make-temp-file "LinkTarget" nil ".md" "Top\n\n## Reads\n"))
         (target (find-file-noselect file)))
    (unwind-protect
        (save-window-excursion
          (dolist (key '("C-c C-o" "C-c C-d"))
            (dolist (path (list "" file))
              (with-temp-buffer
                (markdown-mode)
                (insert (format "[Here](%s#reads)\n\n## Reads\n" path))
                (goto-char 3)
                (switch-to-buffer (current-buffer))
                (let* ((markdown-follow-link-functions nil)
                       (out (emacsvox-markdown-test--command (key-binding (kbd key))))
                       (wire (car out))
                       (plans (cadr out))
                       (facts (and plans (emacsvox-aural-concrete-plan-facts (car plans)))))
                  (should (= 1 (length plans)))
                  (should (string-search "Section link not followed" wire))
                  (should-not (string-search "large-movement" wire))
                  (should (memq 'operation-failed (plist-get facts :events)))
                  (if (string-empty-p path)
                      (progn
                        (should (= 3 (point)))
                        (should-not (memq 'focus-entered (plist-get facts :events))))
                    (should (eq target (window-buffer)))
                    (should (= (point-min) (point)))
                    (should (< (string-search (buffer-name target) wire)
                               (string-search "Section link not followed" wire)))
                    (should (memq 'focus-entered (plist-get facts :events)))))))))
      (kill-buffer target)
      (delete-file file))))

(ert-deftest emacsvox-markdown-link-handler-moves-in-this-document ()
  "Only an actual in-buffer move needs a destination line."
  (save-window-excursion
    (with-temp-buffer
      (markdown-mode)
      (insert "[Read](#reads)\n\n## Reads Public PrivateWord After\n")
      (switch-to-buffer (current-buffer))
      (emacsvox-markdown-test--protect "PrivateWord" 'overlay)
      (dolist (key '("C-c C-o" "C-c C-d"))
        (dolist (move '(nil t))
          (goto-char 3)
          (let* ((emacsvox-markdown-reading-mode t)
                 (markdown-follow-link-functions
                  (list (lambda (url)
                          (should (equal url "#reads"))
                          (when move (forward-line 2))
                          t)))
                 (out (emacsvox-markdown-test--command (key-binding (kbd key))))
                 (wire (car out)))
            (if (not move)
                (should-not (cadr out))
              (should (= (line-number-at-pos) 3))
              (emacsvox-markdown-test--check-mask out)
              (should (= 1 (cl-count "large-movement" (split-string wire "[/.]" t)
                                     :test #'equal)))
              (should-not (string-search "Section link not followed" wire))
              (let ((facts (emacsvox-aural-concrete-plan-facts (car (cadr out)))))
                (should (eq 'heading (plist-get facts :role)))
                (should (= 2 (plist-get facts :level)))
                (should (memq 'markdown-structure-navigated
                              (plist-get facts :events)))))))))))

(ert-deftest emacsvox-markdown-follow-link-announces-destination-once ()
  "Following a file link speaks its destination, including an existing buffer."
  (let ((file (make-temp-file "emacsvox-markdown-link-" nil ".md" "Target\n")))
    (unwind-protect
        (save-window-excursion
          (dolist (case '((markdown-follow-thing-at-point nil nil)
                          (markdown-do nil nil)
                          (markdown-do t nil)
                          (markdown-follow-link-at-point nil nil)
                          (markdown-follow-thing-at-point t nil)
                          (markdown-follow-wiki-link-at-point t (4))
                          (markdown-follow-thing-at-point t (4))))
            (with-temp-buffer
              (markdown-mode)
              (setq-local markdown-enable-wiki-links t
                          buffer-file-name (concat file "-source.md"))
              (insert (if (nth 1 case)
                          (format "[[%s]]" (file-name-sans-extension file))
                        (format "[Target](%s)" file)))
              (set-buffer-modified-p nil)
              (goto-char 3)
              (switch-to-buffer (current-buffer))
              (when (nth 2 case) (split-window-right))
              (let ((command (car case))
                    (current-prefix-arg (nth 2 case))
                    (last-command-event nil)
                    spoken)
                (cl-letf (((symbol-function 'tts-speak)
                           (lambda (text)
                             (push (substring-no-properties text) spoken))))
                  (call-interactively
                   (pcase command
                     ('markdown-follow-thing-at-point (key-binding (kbd "C-c C-o")))
                     ('markdown-do (key-binding (kbd "C-c C-d")))
                     (_ command))))
                (should (equal (buffer-file-name) file))
                (should (eq (window-buffer (selected-window)) (current-buffer)))
                (should (equal spoken (list (buffer-name)))))
              (delete-other-windows))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest emacsvox-markdown-follow-respects-the-destination-title ()
  "Follow a real file link, keeping a marked title off the wire and out of replay."
  (skip-unless (display-graphic-p))
  (let* ((file (make-temp-file "PrivateLinkTarget" nil ".txt" "Destination\n"))
         (target (find-file-noselect file)))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer target
            (setq-local header-line-format (propertize (buffer-name) 'secret t)))
          (dolist (key '("C-c C-o" "C-c C-d"))
            (with-temp-buffer
              (markdown-mode)
              (insert (format "[Read](%s)" file))
              (goto-char 3)
              (switch-to-buffer (current-buffer))
              (pcase-let* ((`(,wire ,plans ,history ,log)
                            (emacsvox-markdown-test--command (key-binding (kbd key))))
                           (plan (car plans)))
                (should (eq target (window-buffer)))
                (should (equal file (buffer-file-name target)))
                (emacsvox-test--check-live-only (list wire plans history log) "PrivateLinkTarget")
                (should (= 1 (length plans)))
                (should (eq 'markdown (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                 :module)))
                (should (equal '(focus-entered)
                               (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))))))
      (kill-buffer target)
      (delete-file file))))

(ert-deftest emacsvox-markdown-follow-reports-only-a-selected-destination ()
  "A handler working in another buffer need not display it."
  (let ((target (generate-new-buffer "Temporary link lookup")))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (markdown-mode)
            (insert "[Read](document)")
            (goto-char 3)
            (switch-to-buffer (current-buffer))
            (let* ((source (current-buffer))
                   (markdown-follow-link-functions
                    (list (lambda (_link) (set-buffer target))))
                   (result (emacsvox-markdown-test--command (key-binding (kbd "C-c C-o")))))
              (should (eq target (current-buffer)))
              (should (eq source (window-buffer)))
              (should-not (string-search (buffer-name target) (car result)))
              (should-not (cadr result)))))
      (kill-buffer target))))

(ert-deftest emacsvox-markdown-follow-link-programmatic-stays-silent ()
  "Opening a file programmatically does not announce the destination."
  (let ((file (make-temp-file "emacsvox-markdown-link-" nil ".txt" "Target\n")))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (markdown-mode)
            (insert (format "[Target](%s)" file))
            (goto-char 3)
            (let (spoken)
              (cl-letf (((symbol-function 'tts-speak)
                         (lambda (text) (push text spoken))))
                (markdown-follow-thing-at-point nil))
              (should (equal (buffer-file-name) file))
              (should-not spoken))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest emacsvox-markdown-follow-external-link-does-not-announce-source ()
  "An external browser handoff does not claim to enter the source buffer."
  (with-temp-buffer
    (markdown-mode)
    (insert "[Example](https://example.invalid/#reads)")
    (goto-char 3)
    (let (opened spoken)
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq opened url)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push text spoken))))
        (dolist (key '("C-c C-o" "C-c C-d"))
          (setq opened nil)
          (call-interactively (key-binding (kbd key)))
          (should (equal opened "https://example.invalid/#reads"))
          (should-not spoken))))))

(ert-deftest emacsvox-markdown-follow-missing-link-preserves-error ()
  "A failed link command retains its error without announcing a buffer."
  (with-temp-buffer
    (markdown-mode)
    (insert "Ordinary text")
    (let (spoken)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push text spoken))))
        (should-error (call-interactively #'markdown-follow-thing-at-point)
                      :type 'user-error))
      (should-not spoken))))

(ert-deftest emacsvox-markdown-speak-line-calls-original-once ()
  "Ordinary buffers delegate to the original speaker exactly once."
  (with-temp-buffer
    (let ((calls 0))
      (should
       (eq
        'spoken
        (emacsvox--advice-markdown-speak-line-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (should (equal arguments '(1)))
           'spoken)
         1)))
      (should (= calls 1)))))

(ert-deftest emacsvox-markdown-delete-calls-original-once ()
  "A successful Markdown deletion is one native edit transaction."
  (with-temp-buffer
    (insert "x")
    (let ((calls 0)
          (ems--interactive-fn-name 'markdown-outdent-or-delete)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-markdown--submit-text)
            (lambda (&rest arguments)
              (push (cons 'submission arguments) events))))
        (should
         (eq
          'deleted
          (emacsvox--advice-markdown-outdent-or-delete-around
           (lambda ()
             (cl-incf calls)
             (push 'original events)
             (delete-char -1)
             'deleted)))))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '(original
          (submission
           "x"
           (:role markdown-content :edit-operation deletion)
           edit)))))))

(ert-deftest emacsvox-markdown-delete-no-op-stays-silent ()
  "A command that changes no text does not announce a deletion."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'markdown-outdent-or-delete)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-markdown--submit-text)
            (lambda (&rest arguments)
              (push arguments submissions))))
        (should
         (eq
          'unchanged
          (emacsvox--advice-markdown-outdent-or-delete-around
           (lambda () 'unchanged)))))
      (should-not submissions))))

(defun emacsvox-markdown-test--backspace (count)
  "Press Markdown backspace COUNT times and capture native presentations."
  (let (presentations)
    (cl-letf
        (((symbol-function 'tts-speak)
          (lambda (text)
            (push
             (list :text (substring-no-properties text)
                   :cues (emacsvox-markdown-test--compatibility-cues
                          emacsvox-aural-submission-facts 'edit)
                   :operation (plist-get emacsvox-aural-submission-facts
                                         :edit-operation)
                   :delivery emacsvox-aural-submission-delivery-policy
                   :interruption emacsvox-aural-submission-interruption-policy
                   :lane emacsvox-aural-submission-lane
                   :key emacsvox-aural-submission-replacement-key)
             presentations))))
      (dotimes (_ count)
        (call-interactively (key-binding (kbd "DEL")))))
    (nreverse presentations)))

(ert-deftest emacsvox-markdown-backspace-follows-the-removed-range ()
  "DEL reports what changed for count, direction and region settings."
  (dolist (case '(("abcXYZ" 4 -1 "abcYZ" "X") ("abcXYZ" 4 -2 "abcZ" "XY")
                  ("abcXYZ" 4 2 "aXYZ" "bc") ("abcXYZ" 1 -1 "bcXYZ" "a")
                  ("abcXYZ" 4 nil "abc" "Deleted selection" on)
                  ("abcXYZ" 4 nil "abXYZ" "c" off)
                  ("abcXYZ" 4 2 "aXYZ" "bc" on)
                  ("abcXYZ" 4 0 "abcXYZ" nil)
                  ("ab?XYZ" 4 nil "abXYZ" "question mark")
                  ("a\tb" 3 nil "a  b" "tab")
                  ("Hi\nHello" 4 nil "HiHello" "newline")))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (markdown-mode)
        (setq-local tab-width 4 backward-delete-char-untabify-method 'untabify)
        (insert (nth 0 case))
        (goto-char (nth 1 case))
        (let ((tts-punctuation-mode 'none) (transient-mark-mode t)
              (delete-active-region (not (eq (nth 5 case) 'off)))
              (label (nth 4 case)))
          (when (nth 5 case) (push-mark (point-max) t t))
          (pcase-let ((`(,wire ,plans ,_ ,_)
                       (emacsvox-markdown-test--command (key-binding (kbd "DEL"))
                                                       (nth 2 case))))
            (should (equal (buffer-string) (nth 3 case)))
            (if (not label)
                (should-not plans)
              (should (string-search (concat "q {" label " ") wire))
              (should (= 1 (length plans)))
              (let* ((plan (car plans))
                     (context (emacsvox-aural-concrete-plan-context plan))
                     (facts (emacsvox-aural-concrete-plan-facts plan)))
                (should (eq 'markdown (plist-get context :module)))
                (should (eq 'edit (plist-get context :occasion)))
                (should (eq 'deletion (plist-get facts :edit-operation)))))))))))

(ert-deftest emacsvox-markdown-backspace-preserves-character-protection ()
  "Read visible deletions while keeping marked characters out of records."
  (dolist (case '((property nil "Q") (overlay nil "Q") (property 2 "bQ")
                  (property -1 "Q") (fold nil "Deleted hidden text") (mute nil nil)))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (markdown-mode)
        (insert "abQxyz")
        (setq-local voice-lock-mode t)
        (pcase (car case)
          ('property (put-text-property 3 4 'secret ?*))
          ('overlay (overlay-put (make-overlay 3 4) 'secret ?*))
          ('fold (overlay-put (make-overlay 3 4) 'invisible t))
          ('mute (put-text-property 3 4 'personality 'inaudible)))
        (goto-char (if (eq (cadr case) -1) 3 4))
        (pcase-let ((`(,wire ,plans ,history ,diagnostics)
                     (emacsvox-markdown-test--command (key-binding (kbd "DEL")) (cadr case))))
          (should (equal (buffer-string) (if (eq (cadr case) 2) "axyz" "abxyz")))
          (should (= 1 (length plans)))
          (should (string-match-p "^t [0-9]+" wire))
          (when (memq (car case) '(fold mute))
            (should-not (string-match-p "^[ql] {.*Q" wire)))
          (if (nth 2 case)
              (progn
                (should (string-search (nth 2 case) wire))
                (dolist (copy (list history diagnostics))
                  (should (string-search (if (eq (car case) 'fold) (nth 2 case) "hidden password") copy))
                  (should-not (string-match-p "\"b?Q\"" copy))))
            (should-not (string-match-p "^[ql] {" wire))))))))

(ert-deftest emacsvox-markdown-backspace-follows-voice-lock ()
  "Voice Lock controls the source voice on a single deleted letter."
  (dolist (enabled '(nil t))
    (with-temp-buffer
      (markdown-mode)
      (insert (propertize "q" 'personality 'inaudible))
      (setq-local voice-lock-mode enabled)
      (let ((wire (car (emacsvox-markdown-test--command (key-binding (kbd "DEL"))))))
        (should (bobp))
        (should (string-match-p "^t [0-9]+" wire))
        (should (eq (not enabled) (not (null (string-search "q {q " wire)))))))))

(ert-deftest emacsvox-markdown-backspace-ordinary-spaces ()
  "Internal and trailing spaces are deletions, not structural movement."
  (dolist (text '("Test test" "Test "))
    (with-temp-buffer
      (markdown-mode)
      (insert text)
      (goto-char 6)
      (let ((presentations (emacsvox-markdown-test--backspace 1)))
        (should (equal (buffer-string) (concat "Test" (substring text 5))))
        (should (= (length presentations) 1))
        (should (equal (plist-get (car presentations) :text) "space"))
        (should-not (memq 'large-movement (plist-get (car presentations) :cues)))
        (should (eq (plist-get (car presentations) :operation) 'deletion))))))

(ert-deftest emacsvox-markdown-backspace-inside-checkbox ()
  "Restoring a checkbox speaks the deleted character once."
  (dolist (text '("- [ ] Test" "- [x] Test"))
    (with-temp-buffer
      (markdown-mode)
      (insert text)
      (goto-char (point-min))
      (search-forward "[")
      (insert "q")
      (let ((presentations (emacsvox-markdown-test--backspace 1)))
        (should (equal (buffer-string) text))
        (should (equal (mapcar (lambda (item) (plist-get item :text)) presentations)
                       '("q")))
        (should (eq (plist-get (car presentations) :operation) 'deletion))))))

(ert-deftest emacsvox-markdown-backspace-real-outdent ()
  "Deleting a whole indentation level keeps structural outdent feedback."
  (with-temp-buffer
    (markdown-mode)
    (insert "    Test")
    (goto-char 5)
    (let ((presentations (emacsvox-markdown-test--backspace 1)))
      (should (equal (buffer-string) "Test"))
      (should (= (length presentations) 1))
      (should (equal (plist-get (car presentations) :text) "Outdented"))
      (should (memq 'large-movement (plist-get (car presentations) :cues))))))

(ert-deftest emacsvox-markdown-backspace-inside-indentation ()
  "Deleting within leading whitespace does not claim a whole outdent."
  (with-temp-buffer
    (markdown-mode)
    (insert "    Test")
    (goto-char 3)
    (let ((presentations (emacsvox-markdown-test--backspace 1)))
      (should (equal (buffer-string) "   Test"))
      (should (equal (plist-get (car presentations) :text) "space"))
      (should-not (memq 'large-movement (plist-get (car presentations) :cues))))))

(ert-deftest emacsvox-markdown-backspace-replaces-stale-feedback ()
  "Repeated backspaces interrupt old main speech and replace pending feedback."
  (with-temp-buffer
    (markdown-mode)
    (insert "Test test")
    (let ((presentations (emacsvox-markdown-test--backspace 5)))
      (should (equal (buffer-string) "Test"))
      (should (equal (mapcar (lambda (p) (plist-get p :text)) presentations)
                     '("t" "s" "e" "t" "space")))
      (dolist (presentation presentations)
        (should (eq (plist-get presentation :delivery) 'replaceable))
        (should (eq (plist-get presentation :interruption) 'lane))
        (should (eq (plist-get presentation :lane) 'main))
        (should (plist-get presentation :key))
        (should (equal (plist-get presentation :key)
                       (plist-get (car presentations) :key)))))))

(ert-deftest emacsvox-markdown-backspace-preserves-selection-deletion ()
  "An active selection is deleted once and described as a selection."
  (with-temp-buffer
    (markdown-mode)
    (insert "Test test")
    (goto-char 6)
    (push-mark (point-max) t t)
    (let* ((transient-mark-mode t)
           (delete-active-region t)
           (presentations (emacsvox-markdown-test--backspace 1)))
      (should (equal (buffer-string) "Test "))
      (should (= (length presentations) 1))
      (should (equal (plist-get (car presentations) :text) "Deleted selection")))))

(ert-deftest emacsvox-markdown-backspace-policy-does-not-leak ()
  "Backspace replacement does not change subsequent structural edits."
  (with-temp-buffer
    (markdown-mode)
    (insert "Test test")
    (emacsvox-markdown-test--backspace 1)
    (let (presentation)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (_text)
                   (setq presentation
                         (list emacsvox-aural-submission-delivery-policy
                               emacsvox-aural-submission-interruption-policy)))))
        (call-interactively #'markdown-insert-bold))
      (should (equal presentation '(ordered none))))))

(ert-deftest emacsvox-markdown-aural-vocabulary-is-registered ()
  "Markdown roles, attributes, states, and events are available at startup."
  (dolist
      (id
       '(markdown-content markdown-list-item markdown-task markdown-link
         markdown-code-block markdown-table-row markdown-table-cell markdown-footnote
         markdown-table-action markdown-table-presentation
         markdown-table-row-number markdown-table-column-number
         markdown-separator markdown-language markdown-code-part markdown-list-kind
         markdown-task-state markdown-navigation-kind
         markdown-reading-mode-state checked unchecked
         markdown-heading-navigated markdown-link-navigated
         markdown-structure-navigated markdown-operation-completed
         markdown-completion-completed markdown-code-edit-opened))
    (should (emacsvox-aural-semantic id)))
  (should
   (gethash
    'markdown-compatibility emacsvox-aural-module-fragment-registry)))

(ert-deftest emacsvox-markdown-headings-retain-secret-marks-during-reading-and-navigation ()
  "Heading descriptions keep both text and overlay protection, including underlines."
  (dolist (header '("## Public PrivateWord After ##" "Public PrivateWord After\n----------------------"))
    (dolist (kind '(text overlay))
      (with-temp-buffer
        (insert "Intro\n\n" header "\n\nBody\n")
        (markdown-mode)
        (font-lock-ensure)
        (emacsvox-markdown-test--protect "PrivateWord" kind)
        (dolist (step '((markdown-next-visible-heading "Intro")
                        (emacsvox-speak-line "Public")
                        (emacsvox-speak-line "Public" t)
                        (emacsvox-markdown-speak-heading "After")
                        (emacsvox-markdown-speak-heading "-----")))
          (goto-char (point-min))
          (when (search-forward (cadr step) nil t)
            (let* ((emacsvox-markdown-reading-mode (nth 2 step))
                   (output (emacsvox-markdown-test--command (car step)))
                   (plan (caadr output))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
              (emacsvox-markdown-test--check-mask output)
              (should (eq (plist-get facts :role) 'heading))
              (should (= (plist-get facts :level) 2))
              (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                          'markdown))
              (should (string-search "PrivateWord" (buffer-string))))))))))

(ert-deftest emacsvox-markdown-heading-level-preserves-muted-words ()
  "Keep the heading voice while skipping text marked inaudible."
  (with-temp-buffer
    (insert "## Before " (propertize "MutedWord" 'personality 'inaudible) " After\n")
    (markdown-mode)
    (font-lock-ensure)
    (goto-char (point-min))
    (let* ((output (emacsvox-markdown-test--command 'emacsvox-markdown-speak-heading))
           (wire (car output)))
      (should (string-search "Before" wire))
      (should (string-search "After" wire))
      (should-not (string-search "MutedWord" wire))
      (should (eq 'heading-2
                  (emacsvox-aural-concrete-content-voice-request
                   (emacsvox-aural-concrete-plan-content (caadr output))))))))

(ert-deftest emacsvox-markdown-divider-does-not-turn-a-task-or-blank-into-a-heading ()
  "Reading a task above a divider must not attach its checked state to a heading."
  (dolist (line '("- [x] Send" "* [x] Send" "+ [x] Send" "" "  "))
    (with-temp-buffer
      (insert "Before\n\n" line "\n---\n\nAfter\n")
      (markdown-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (forward-line 2)
      (dolist (emacsvox-markdown-reading-mode '(nil t))
        (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-markdown-test--command 'emacsvox-speak-line))
                     (facts (emacsvox-aural-concrete-plan-facts (car plans))))
          (should-not (string-search "heading level" wire))
          (should-not (string-search "/section." wire))
          (if (string-blank-p line)
              (should (eq (plist-get facts :role) 'markdown-content))
            (should (string-search "Send" wire))
            (should (eq (plist-get facts :role) 'markdown-task))
            (should (eq (plist-get facts :markdown-task-state) 'checked)))))
      (forward-line)
      (let* ((output (emacsvox-markdown-test--command 'emacsvox-speak-line))
             (facts (emacsvox-aural-concrete-plan-facts (caadr output))))
        (should (eq (plist-get facts :role) 'markdown-separator))))))

(ert-deftest emacsvox-markdown-outline-movement-uses-one-heading-cue ()
  "Let the Markdown line plan present a heading reached through Outline."
  (require 'emacsvox-outline)
  (dolist (reading '(nil t))
    (with-temp-buffer
      (insert "# Garden\nTrees\n## Market\nApples\n")
      (markdown-mode)
      (outline-minor-mode 1)
      (font-lock-ensure)
      (setq-local emacsvox-markdown-reading-mode reading)
      (goto-char (point-min))
      (dolist (step '((outline-next-visible-heading "Market" 2)
                      (outline-previous-visible-heading "Garden" 1)))
        (pcase-let* ((`(,cmd ,title ,level) step)
                     (`(,wire ,plans . ,_) (emacsvox-markdown-test--command cmd)))
          (should (string-search title (thing-at-point 'line t)))
          (should (string-search title wire))
          (should (= 1 (cl-count-if (lambda (line) (string-search "/section." line))
                                     (split-string wire "\n"))))
          (should (= 1 (length plans)))
          (let ((facts (emacsvox-aural-concrete-plan-facts (car plans)))
                (context (emacsvox-aural-concrete-plan-context (car plans))))
            (should (eq (plist-get context :module) 'markdown))
            (should (eq (plist-get context :occasion) 'navigation))
            (should (eq (plist-get facts :role) 'heading))
            (should (= level (plist-get facts :level)))))))))

(ert-deftest emacsvox-markdown-outline-cycle-keeps-just-the-view-cue ()
  "Outline supplies the view.  The Markdown rule for moving must not fire."
  (require 'emacsvox-outline)
  (dolist (command '(outline-cycle outline-cycle-buffer))
    (with-temp-buffer
      (insert "# Orchard\nApples\n## Market\nPears\n")
      (markdown-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "Apples")
      (let ((last-nonmenu-event ?t) (emacsvox-speak-messages t))
        (pcase-let ((`(,wire ,plans . ,_) (emacsvox-markdown-test--command command)))
          (should (string-search "close-object" wire))
          (should-not (string-match-p "large-movement\\|section\\|Apples" wire))
          (should (= (length plans) 1))
          (should (eq 'markdown
                      (plist-get (emacsvox-aural-concrete-plan-context (car plans)) :module)))
          (if (eq command 'outline-cycle)
              (progn
                (should (string-search "heading level 1" wire))
                (should (< (string-search "Orchard" wire) (string-search "Folded" wire))))
            (should-not (string-search "Orchard" wire))
            (should (string-search "Top level headings" wire))))))))

(ert-deftest emacsvox-markdown-heading-cycle-gives-the-result-in-one-plan ()
  "The local view follows the visible headings, even with messages off."
  (dolist (mode '(markdown-mode gfm-mode))
    (dolist (messages '(nil t))
      (with-temp-buffer
        (insert "# Orchard\n\nApples\n\n## Market\n\nPears\n\n# Garden\n")
        (funcall mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (let ((last-command nil) (emacsvox-speak-messages messages)
              (inhibit-message nil) (markdown-cycle-subtree-status nil)
              (emacsvox-last-message nil))
          (dolist (case '(("Folded" "close-object" t t)
                          ("Child headings" "open-object" nil t)
                          ("All text" "open-object" nil nil)))
            (pcase-let* ((`(,description ,icon ,child ,body) case)
                         (`(,wire ,plans . ,_) (emacsvox-markdown-test--command 'markdown-cycle))
                         (facts (emacsvox-aural-concrete-plan-facts (car plans))))
              (setq last-command 'markdown-cycle)
              (should (eq (and (invisible-p (save-excursion (search-forward "Mark"))) t) child))
              (should (eq (and (invisible-p (save-excursion (search-forward "Pear"))) t) body))
              (should (< (string-match "^s\n" wire) (string-search icon wire)
                         (string-search "Orchard" wire) (string-search description wire)))
              (should-not (string-match-p "large-movement\\|/key\\|Apples" wire))
              (should (= 1 (length plans)))
              (should (eq 'heading (plist-get facts :role)))
              (should (memq 'visibility-changed (plist-get facts :events)))
              (should (eq child (not (null (memq 'folded (plist-get facts :states))))))
              (should (= 1 (plist-get facts :level))))))))))

(ert-deftest emacsvox-markdown-global-cycle-describes-visible-levels ()
  "Shift Tab and a prefix select a view independently of the current line."
  (dolist (command '(markdown-shifttab markdown-cycle))
    (with-temp-buffer
      (insert "# Orchard\n\nApples\n\n## Market\n\nPears\n\n# Garden\n")
      (markdown-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "Appl")
      (let ((last-command nil) (emacsvox-speak-messages nil)
            (markdown-cycle-global-status 1)
            (prefix (and (eq command 'markdown-cycle) '(4))))
        (dolist (case '(("All headings" "close-object" nil t)
                        ("Top level headings" "close-object" t t)
                        ("All text" "open-object" nil nil)))
          (pcase-let* ((`(,view ,icon ,child ,body) case)
                       (`(,wire ,plans . ,_) (emacsvox-markdown-test--command command prefix))
                       (facts (emacsvox-aural-concrete-plan-facts (car plans))))
            (setq last-command command)
            (should (eq (and (invisible-p (point)) t) body))
            (should (eq (and (invisible-p (save-excursion (search-forward "Mark"))) t) child))
            (should (< (string-match "^s\n" wire) (string-search icon wire)
                       (string-search view wire)))
            (should-not (string-match-p "Orchard\\|Apples\\|Market\\|large-movement" wire))
            (should (= 1 (length plans)))
            (should (memq 'visibility-changed (plist-get facts :events)))
            (should-not (eq 'heading (plist-get facts :role)))))))))

(ert-deftest emacsvox-markdown-cycle-underline-folds-its-own-heading ()
  "Tab on a Setext underline must not collapse an earlier section."
  (dolist (mode '(markdown-mode gfm-mode))
    (dolist (prior '("" "# Orchard\n\nApples\n\n"))
      (with-temp-buffer
        (insert prior "Market\n------\n\nPears\n\n# Last\n")
        (funcall mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (search-forward "---")
        (let* ((title (1+ (length prior)))
               (body (save-excursion (search-forward "Pear")))
               (cmd (key-binding (kbd "TAB")))
               (out (emacsvox-markdown-test--command cmd)))
          (should (eq cmd 'markdown-cycle))
          (should (= title (point)))
          (should (invisible-p body))
          (should-not (invisible-p title))
          (unless (string-empty-p prior)
            (should-not (invisible-p (length prior))))
          (should (string-search "Market" (car out)))
          (should-not (string-search "Orchard" (car out)))
          (should (string-search "close-object" (car out)))
          (should (string-search "Folded" (car out)))
          (should (eq 'folded
                      (plist-get (emacsvox-aural-concrete-plan-facts (caadr out))
                                 :visibility))))))))

(ert-deftest emacsvox-markdown-views-identify-the-heading-at-point ()
  "The underline and title identify one heading, even when titles repeat."
  (dolist (first '("## Market" "Market\n------"))
    (with-temp-buffer
      (insert "# Orchard\n\n" first "\n\nApples\n\n### Tree\n\nPears\n\n## Market\n")
      (markdown-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (cl-labels ((inspect (command)
                    (let* ((out (emacsvox-markdown-test--command command))
                           (plan (caadr out)))
                      (should (eq 'heading
                                  (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                             :role)))
                      (emacsvox-aural-concrete-plan-object-id plan))))
        (let ((id (inspect 'markdown-next-visible-heading)))
          (should id)
          (should (equal id (inspect 'emacsvox-speak-line)))
          (should (equal id (inspect 'emacsvox-markdown-speak-heading)))
          (when (string-search "---" first)
            (forward-line 1)
            (should (equal id (inspect 'emacsvox-speak-line)))
            (should (equal id (inspect 'emacsvox-markdown-speak-heading)))
            (forward-line -1))
          (should (equal id (inspect 'markdown-cycle)))
          (should-not (equal id (inspect 'markdown-next-visible-heading)))
          (should (equal id (inspect 'markdown-previous-visible-heading))))))))

(ert-deftest emacsvox-markdown-cycle-keeps-nonheading-dividers-alone ()
  "A horizontal rule must not send Tab back to the preceding section."
  (dolist (mode '(markdown-mode gfm-mode))
    (with-temp-buffer
      (insert "# Orchard\n\nApples\n\n---\n\nPears\n")
      (funcall mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "--")
      (let ((out (emacsvox-markdown-test--command (key-binding (kbd "TAB")))))
        (should (= 5 (line-number-at-pos)))
        (should-not (invisible-p 12))
        (should-not (string-match-p "Folded\\|Orchard\\|/close-object" (car out)))))))

(ert-deftest emacsvox-markdown-heading-hash-can-be-part-of-the-title ()
  "Keep attached hash marks and remove a separate closing sequence."
  (dolist (title '("## C#" "## C# ###" "## C# ##   "))
    (with-temp-buffer
      (insert "Intro\n\n" title "\n")
      (markdown-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (let* ((tts-punctuation-mode 'all)
             (output (emacsvox-markdown-test--command 'markdown-next-visible-heading)))
        (should (= 3 (line-number-at-pos)))
        (should (equal (emacsvox-markdown--get-heading-info) "heading level 2: C#"))
        (should (string-search "C pound" (car output)))
        (should (string-search "C#" (nth 3 output)))
        (should-not (string-search "C# ##" (nth 3 output)))))))

(ert-deftest emacsvox-markdown-headings-cover-atx-and-setext ()
  "ATX and Setext headings expose the same heading-level contract."
  (with-temp-buffer
    (insert "### ATX title ###\n\nSetext title\n------------\n")
    (setq major-mode 'markdown-mode)
    (goto-char (point-min))
    (should
     (equal
      (emacsvox-markdown-facts-at-point 'focus-entered 'line)
      '(:role heading :events (focus-entered) :level 3
        :visibility expanded :markdown-navigation-kind line)))
    (forward-line 2)
    (should
     (equal
      (emacsvox-markdown-facts-at-point 'focus-entered 'line)
      '(:role heading :events (focus-entered) :level 2
        :visibility expanded :markdown-navigation-kind line)))))

(ert-deftest emacsvox-markdown-setext-underlines-survive-arrow-navigation ()
  "Arrow reading identifies underlines without repeating their heading title."
  (require 'emacsvox-advice)
  (dolist (underline '("==================" "------------------"))
    (dolist (reading-mode '(nil t))
      (with-temp-buffer
        (insert "SYNC IMPACT REPORT\n" underline "\nFollowing line\n")
        (markdown-mode)
        (font-lock-ensure)
        (let ((emacsvox-markdown-reading-mode reading-mode)
              (line-move-visual nil) (visual-line-mode nil)
              (tts-quiet nil) (tts-speaker-process 'speaker)
              (emacsvox-aural-presentation-history nil)
              (expected-level (if (string-prefix-p "=" underline) 1 2))
              speech facts)
          (cl-letf
              (((symbol-function 'process-live-p)
                (lambda (process) (eq process 'speaker)))
               ((symbol-function 'tts-initialize)
                (lambda () (ert-fail "Reinitialized a live speaker")))
               ((symbol-function 'tts-speak)
                (lambda (text)
                  (push (substring-no-properties text) speech)
                  (setq facts (copy-tree emacsvox-aural-submission-facts)))))
            (dolist (command '(next-line previous-line))
              (setq speech nil facts nil)
              (goto-char (point-min))
              (when (eq command 'previous-line) (forward-line 2))
              (call-interactively command)
              (should (looking-at (regexp-quote underline)))
              (should (eq t (markdown-heading-at-point)))
              (should (equal speech '("heading underline")))
              (should (eq 'heading (plist-get facts :role)))
              (should (= expected-level (plist-get facts :level)))
              ;; Explicit heading inspection still names the whole heading.
              (should (equal (emacsvox-markdown--get-heading-info)
                             (format "heading level %d: SYNC IMPACT REPORT" expected-level)))
              (setq speech nil)
              (call-interactively #'previous-line)
              (should (equal speech
                             (list (format "heading level %d: SYNC IMPACT REPORT" expected-level)))))))))))

(ert-deftest emacsvox-markdown-fence-language-keeps-secrets-out-of-facts ()
  "An explicitly protected language stays out of rules, replay and diagnostics."
  (dolist (kind '(property overlay))
    (with-temp-buffer
      (insert "```PrivateWord\nExample\n```\n")
      (markdown-mode)
      (font-lock-ensure)
      (emacsvox-markdown-test--protect "PrivateWord" kind)
      (goto-char (point-min))
      (dolist (reading '(nil t))
        (let ((emacsvox-markdown-reading-mode reading))
          (pcase-let ((`(,wire ,plans ,history ,diagnostics)
                       (emacsvox-markdown-test--command #'emacsvox-speak-line)))
            (should plans)
            (emacsvox-test--check-live-only (list wire plans history diagnostics) "PrivateWord")
            (dolist (plan plans)
              (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                (should (eq 'markdown-code-block (plist-get facts :role)))
                (should-not (plist-member facts :markdown-language)))))))
      (should (looking-at-p "```PrivateWord")))))

(ert-deftest emacsvox-markdown-code-preserves-source-lines ()
  "Examples are code, even where their contents look like document structure."
  (with-temp-buffer
    (insert "# Introduction\n\n````python info\n# Comment\n- [x] Task\n[Label](destination)\n"
            "|---|---|\n[ref]: value\n---\n```\n\n````\n\n# Conclusion\n")
    (markdown-mode)
    (font-lock-ensure)
    (let ((tts-punctuation-mode 'all))
      (dolist (reading '(nil t))
        (let ((emacsvox-markdown-reading-mode reading))
          (goto-char (point-min))
          (forward-line 3)
          (dolist (expected '("Comment" "Task" "destination" "pipe" "value" "-" "backquote"))
            (ert-info ((format "Reading %S at %d" reading (line-number-at-pos)))
              (pcase-let* ((`(,wire ,plans ,_ ,_)
                             (emacsvox-markdown-test--command #'emacsvox-speak-line))
                            (facts (emacsvox-aural-concrete-plan-facts (car plans))))
                (should (string-search expected wire))
                (should (eq 'markdown-code-block (plist-get facts :role)))
                (should (eq 'body (plist-get facts :markdown-code-part)))
                (should (equal "python" (plist-get facts :markdown-language)))
                (should-not (plist-get facts :states))
                (should-not (emacsvox-markdown--get-heading-info))
                (should-not (string-match-p "heading level\\|checked:\\|section separator" wire))
                (should-not (string-match-p
                             "/\\(open-object\\|close-object\\|section\\|mark-object\\|item\\)\\." wire))
                (when (equal expected "Task")
                  (should (= 1 (1- (length (split-string wire "/button\\."))))))))
            (forward-line 1))
          (let ((facts (emacsvox-markdown-facts-at-point)))
            (should (eq 'body (plist-get facts :markdown-code-part))))
          (forward-line 3)
          (should (equal "heading level 1: Conclusion" (emacsvox-markdown--get-heading-info))))))))

(ert-deftest emacsvox-markdown-code-fences-and-labels ()
  "Both kinds of fence carry the declared language and distinguish opening from closing."
  (dolist (pair '(("```sh" "```") ("~~~ sh" "~~~") ("````sh info" "````")))
    (with-temp-buffer
      (insert (car pair) "\n# Comment\n" (cadr pair))
      (markdown-mode)
      (font-lock-ensure)
      (let ((tts-punctuation-mode 'none))
        (dolist (reading '(nil t))
          (let ((emacsvox-markdown-reading-mode reading))
            (dolist (part '(opening closing))
              (goto-char (if (eq part 'opening) (point-min) (point-max)))
              (pcase-let* ((`(,wire ,plans ,history ,diagnostics)
                             (emacsvox-markdown-test--command #'emacsvox-speak-line))
                            (facts (emacsvox-aural-concrete-plan-facts (car plans))))
                (should (eq (plist-get facts :markdown-code-part) part))
                (should (equal (plist-get facts :markdown-language) "sh"))
                (should (string-search "markdown-code-part" history))
                (should (string-search ":write-status succeeded" diagnostics))
                (should (eq (if reading 'enabled 'disabled)
                            (plist-get facts :markdown-reading-mode-state)))
                (if (eq part 'opening)
                    (progn
                      (should (string-search "/open-object." wire))
                      (should-not (string-search "/close-object." wire))
                      (should (string-match-p "^q {[^}]*sh" wire))
                      (should (eq reading (not (null (string-search "Code block" wire))))))
                  (should (string-search "/close-object." wire))
                  (should-not (string-search "/open-object." wire))
                  (should (eq reading (not (null (string-search "End of code block" wire))))))))))))))

(ert-deftest emacsvox-markdown-code-plain-and-indented ()
  "Indented code has no language, and an unlabelled opening never invents one."
  (dolist (doc '("Start\n\n    # Comment\n    [Left](Right)\n\nEnd"
                 "```\n# Comment\n[Left](Right)\n```"))
    (with-temp-buffer
      (insert doc)
      (markdown-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (let ((emacsvox-markdown-reading-mode t))
        (when (looking-at-p "```")
          (let ((result (emacsvox-markdown-test--command #'emacsvox-speak-line)))
            (should (string-search "Code block" (car result)))
            (should-not (string-search "code block: code" (car result)))))
        (search-forward "Left")
        (let* ((result (emacsvox-markdown-test--command #'emacsvox-speak-line))
               (facts (emacsvox-aural-concrete-plan-facts (car (cadr result)))))
          (should (string-search "Right" (car result)))
          (should (eq (plist-get facts :role) 'markdown-code-block))
          (should (eq (plist-get facts :markdown-code-part) 'body))
          (should-not (plist-member facts :markdown-language)))))))

(ert-deftest emacsvox-markdown-partial-line-keeps-the-requested-range ()
  "A prefix reviews the chosen part of a line in either Markdown mode."
  (dolist (fixture '(("## Left Right" heading)
                     ("Left Right\n----" heading)
                     ("**Left Right**" markdown-content)
                     ("- [x] Left Right" markdown-task)
                     ("[^1]: Left Right" markdown-footnote)
                     ("[Docs]: Left Right" markdown-link)
                     ("| Left | Right |" markdown-table-row)))
    (with-temp-buffer
      (markdown-mode)
      (insert (car fixture) "\n")
      (goto-char (point-min))
      (search-forward "Right")
      (backward-char 5)
      (font-lock-ensure)
      (let ((origin (point)))
        (dolist (mode '(t nil))
          (dolist (arg '((4) 1 - -1 0))
            (ert-info ((format "%S, reading %s, prefix %S" fixture mode arg))
              (let* ((emacsvox-markdown-reading-mode mode)
                     (right (> (prefix-numeric-value arg) 0))
                     (output (emacsvox-markdown-test--command 'emacsvox-speak-line arg))
                     (wire (car output))
                     (plans (cadr output)))
                (should (= origin (point)))
                (should (string-search (if right "Right" "Left") wire))
                (dolist (extra (list (if right "Left" "Right") "heading level" "checked:"))
                  (should-not (string-search extra wire)))
                (should plans)
                (dolist (plan plans)
                  (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                    (should (eq (cadr fixture) (plist-get facts :role)))
                    (should-not (plist-get facts :markdown-navigation-kind))))))))))))

(ert-deftest emacsvox-markdown-code-reading-keeps-voice-and-prefix ()
  "Review part of a code line without losing the source voice or reading both sides."
  (with-temp-buffer
    (insert "```python\n# Before After\n```\n")
    (markdown-mode)
    (setq-local voice-lock-mode t)
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "Before ")
    (let ((emacsvox-markdown-reading-mode t))
      (dolist (prefix '(1 -1))
        (pcase-let* ((`(,wire ,plans ,_ ,_)
                      (emacsvox-markdown-test--command #'emacsvox-speak-line prefix))
                     (plan (car plans))
                     (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (string-search (if (> prefix 0) "After" "Before") wire))
          (should-not (string-search (if (> prefix 0) "Before" "After") wire))
          (should (eq 'body (plist-get facts :markdown-code-part)))
          (should (eq 'markdown-code-block (plist-get facts :role)))
          (should (eq 'monotone-extra
                      (emacsvox-aural-concrete-content-voice-request
                       (emacsvox-aural-concrete-plan-content plan)))))))))

(ert-deftest emacsvox-markdown-code-close-customization ()
  "A rule can replace both closing actions or silence them without changing the opener."
  (with-temp-buffer
    (insert "```sh\n# Body\n```\n")
    (markdown-mode)
    (font-lock-ensure)
    (let* ((emacsvox-markdown-reading-mode t)
           (tts-punctuation-mode 'none)
           (selector '(:role markdown-code-block :module markdown :markdown-code-part closing))
           (emacsvox-aural-session-rules
            `((:id test-fence :match ,selector
               :render (:before (:replace ((:id moved :kind cue :cue scroll)
                                           (:id prose :kind speech :text "Resume prose"))))))))
      (goto-char (point-min))
      (should (string-search "/open-object."
                             (car (emacsvox-markdown-test--command #'emacsvox-speak-line))))
      (forward-line 2)
      (let ((wire (car (emacsvox-markdown-test--command #'emacsvox-speak-line))))
        (should (string-search "/scroll." wire))
        (should (string-search "Resume prose" wire))
        (should-not (string-match-p "/close-object\\.\\|End of code block" wire)))
      (setq emacsvox-aural-session-rules
            `((:id test-quiet :match ,selector :render (:before (:suppress t)))))
      (let ((wire (car (emacsvox-markdown-test--command #'emacsvox-speak-line))))
        (should-not (string-match-p "^q {\\|/close-object\\.\\|/scroll\\." wire))))))

(ert-deftest emacsvox-markdown-structure-facts-are-specific ()
  "Tasks, code, tables, links, footnotes, and lists expose distinct intent."
  (dolist
      (entry
       '(("- [x] done" markdown-task
          (:states (checked) :markdown-list-kind unordered
           :markdown-task-state checked))
         ("```elisp" markdown-code-block
          (:markdown-language "elisp"))
         ("| one | two |" markdown-table-row nil)
         ("|---|---|" markdown-separator nil)
         ("[ref]: https://example.test" markdown-link nil)
         ("read [the guide](guide.md)" markdown-link nil)
         ("[^1]: detail" markdown-footnote nil)
         ("2. ordered" markdown-list-item
          (:markdown-list-kind ordered))
         ("---" markdown-separator nil)))
    (with-temp-buffer
      (insert (car entry))
      (setq major-mode 'markdown-mode)
      (let ((facts (emacsvox-markdown-facts-at-point)))
        (should (eq (plist-get facts :role) (cadr entry)))
        (let ((tail (caddr entry)))
          (while tail
            (should (equal (plist-get facts (car tail)) (cadr tail)))
            (setq tail (cddr tail))))))))

(ert-deftest emacsvox-markdown-line-and-command-share-heading-intent ()
  "Compare actual heading moves with explicit review at the destination."
  (with-temp-buffer
    (insert "# Orchard\n\n## Market\n\n## Depot\n")
    (markdown-mode)
    (font-lock-ensure)
    (goto-char (point-min))
    (let (object)
      (pcase-dolist
          (`(,key ,level ,title)
           '(("C-c C-n" 2 "Market") (emacsvox-speak-line 2 "Market")
             ("C-c C-f" 2 "Depot") ("C-c C-b" 2 "Market")
             ("C-c C-u" 1 "Orchard")))
        (pcase-let* ((line (eq key 'emacsvox-speak-line))
                     (command (if line key (key-binding (kbd key))))
                     (`(,wire (,plan) ,history ,_) (emacsvox-markdown-test--command command))
                     (facts (emacsvox-aural-concrete-plan-facts plan))
                     (context (emacsvox-aural-concrete-plan-context plan)))
          (should (string-search title (thing-at-point 'line t)))
          (should (string-search title wire))
          (should (string-search (format "heading level %d" level) wire))
          (should (string-search (if line "/section." "/large-movement.") wire))
          (should (string-search title history))
          (should (eq 'heading (plist-get facts :role)))
          (should (= level (plist-get facts :level)))
          (should (equal (plist-get facts :events)
                         (if line '(focus-entered) '(markdown-heading-navigated))))
          (should (eq (plist-get context :module) 'markdown))
          (should (eq (plist-get context :occasion) 'navigation))
          (if line
              (should (equal object (emacsvox-aural-concrete-plan-object-id plan)))
            (setq object (emacsvox-aural-concrete-plan-object-id plan))))))))

(ert-deftest emacsvox-markdown-step-boundaries-follow-the-destination ()
  "Keep Markdown's position and distinguish a failed step from a partial move."
  (dolist (mode '(markdown-mode gfm-mode))
    (with-temp-buffer
      (insert "# First\n\n# Last\n")
      (funcall mode)
      (font-lock-ensure)
      (goto-char 3)
      (pcase-dolist
          (`(,command ,count ,line ,expected)
           '((markdown-outline-previous nil 1 "No previous heading")
             (markdown-next-visible-heading -1 1 "No previous heading")
             (markdown-previous-visible-heading -1 3 "Last")
             (markdown-outline-next nil 4 "No next heading")
             (markdown-outline-next nil 4 "No next heading")
             (markdown-previous-visible-heading 9 1 "First")))
        (pcase-let* ((`(,wire (,plan) ,history ,_)
                      (emacsvox-markdown-test--command command count))
                     (failed (string-prefix-p "No " expected)))
          (should (= line (line-number-at-pos)))
          (should (string-search expected wire))
          (should (string-search expected history))
          (should (eq failed (not (string-match-p "^\\(?:a\\|p\\|t\\) " wire))))
          (should (equal (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)
                         (if failed '(operation-failed) '(markdown-heading-navigated)))))))))

(ert-deftest emacsvox-markdown-step-through-list-items ()
  "Read the item reached once, with the task state in reading mode."
  (dolist (reading '(nil t))
    (with-temp-buffer
      (insert "1. Fruit\n2. [x] Green\n    - Pear\n3. [ ] Yellow\n")
      (gfm-mode)
      (font-lock-ensure)
      (setq-local emacsvox-markdown-reading-mode reading)
      (goto-char 4)
      (pcase-dolist
          (`(,key ,title ,state)
           '(("C-c C-p" "No previous item" edge)
             ("C-c C-n" "Green" checked)
             ("C-c C-n" "Pear" nil)
             ("C-c C-u" "Green" checked)
             ("C-c C-b" "Fruit" nil)
             ("C-c C-f" "Green" checked)
             ("C-c C-f" "Yellow" unchecked)
             ("C-c C-n" "No next item" edge)))
        (ert-info ((format "%s to %s, reading %s" key title reading))
          (pcase-let* ((`(,wire (,plan) ,history ,_)
                        (emacsvox-markdown-test--command (key-binding (kbd key))))
                       (facts (emacsvox-aural-concrete-plan-facts plan))
                       (edge (eq state 'edge))
                       (cues (seq-filter (lambda (s) (string-match-p "^[ap] " s))
                                         (split-string wire "\n"))))
            (should (string-search title wire))
            (should (string-search title history))
            (should (equal (plist-get facts :events)
                           (if edge '(operation-failed) '(markdown-structure-navigated))))
            (if edge
                (should-not cues)
              (should (string-search title (thing-at-point 'line t)))
              (should (length= cues 1))
              (should (string-search (if state "/mark-object." "/large-movement.") (car cues)))
              (should (eq (plist-get facts :role) (if state 'markdown-task 'markdown-list-item)))
              (should (eq (plist-get facts :markdown-task-state) state))
              (when state
                (should (eq reading (not (null (string-search (symbol-name state) wire)))))))))))))

(ert-deftest emacsvox-markdown-step-zero-reviews-heading ()
  "A zero count can move to the margin but never changes sections."
  (with-temp-buffer
    (insert "# First\n\n## Market\n\n## Last\n")
    (markdown-mode)
    (font-lock-ensure)
    (dolist (command '(markdown-next-visible-heading markdown-previous-visible-heading
                       markdown-forward-same-level markdown-backward-same-level
                       markdown-up-heading))
      (goto-char (point-min))
      (search-forward "Mark")
      (pcase-let ((`(,wire (,plan) . ,_) (emacsvox-markdown-test--command command 0)))
        (should (= (line-number-at-pos) 3))
        (should (string-search "Market" wire))
        (should (string-search "heading level 2" wire))
        (should-not (string-match-p "^[ap] " wire))
        (should (eq 'inspection (plist-get (emacsvox-aural-concrete-plan-context plan)
                                            :occasion)))))))

(ert-deftest emacsvox-markdown-step-into-code-keeps-the-button ()
  "A working checkbox inside code is still part of the literal example."
  (with-temp-buffer
    (insert "```text\n- Fruit\n- [x] Green\n```\n")
    (markdown-mode)
    (font-lock-ensure)
    (setq-local emacsvox-markdown-reading-mode t)
    (goto-char (point-min))
    (search-forward "Fruit")
    (pcase-let ((`(,wire ,plans . ,_)
                 (emacsvox-markdown-test--command (key-binding (kbd "C-c C-f")))))
      (should (= (line-number-at-pos) 3))
      (should (button-at (+ (point) 2)))
      (should (string-search "Green" wire))
      (should-not (string-search "checked" wire))
      (should (string-search "/button." wire))
      (should (= 1 (cl-count-if (lambda (line) (string-match-p "^[ap] " line))
                                 (split-string wire "\n"))))
      (dolist (plan plans)
        (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (eq (plist-get facts :role) 'markdown-code-block))
          (should (eq (plist-get facts :markdown-code-part) 'body))
          (should (eq (plist-get facts :markdown-navigation-kind) 'structural))
          (should-not (plist-get facts :markdown-task-state)))))))

(ert-deftest emacsvox-markdown-step-keeps-individual-cues-and-voices ()
  "Keep a task's entry sound distinct from an inline sound and a link move."
  (dolist (reading '(nil t))
    (with-temp-buffer
      (insert "- Fruit\n- [x] Public PrivateWord Muted After\n- [Guide](book.md)\n")
      (markdown-mode)
      (font-lock-ensure)
      (setq-local emacsvox-markdown-reading-mode reading)
      (emacsvox-markdown-test--mark-label)
      (search-forward "After")
      (put-text-property (match-beginning 0) (point) 'auditory-icon 'help)
      (goto-char (point-min))
      (let* ((command (key-binding (kbd "C-c C-n")))
             (out (emacsvox-markdown-test--command command))
             (wire (car out)))
        (emacsvox-markdown-test--check-label out)
        (should (= 1 (1- (length (split-string wire "/mark-object\\.")))))
        (should (= 1 (1- (length (split-string wire "/help\\.")))))
        (should-not (string-match-p "/\\(button\\|large-movement\\)\\." wire))
        (should (equal (emacsvox-aural-concrete-plan-object-id (car (cadr out)))
                       (list 'markdown-list-item (line-beginning-position))))
        (pcase-let* ((`(,next (,plan) . ,_) (emacsvox-markdown-test--command command))
                     (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (string-search "Guide" next))
          (should (string-search "/large-movement." next))
          (should (eq 'markdown-list-item (plist-get facts :role)))
          (should (eq 'unordered (plist-get facts :markdown-list-kind))))))))

(ert-deftest emacsvox-markdown-list-links-survive-line-navigation ()
  "Links inside lists reach speech in both normal and clean reading modes."
  (require 'emacsvox-advice)
  (dolist (reading-mode '(nil t))
    (dolist (case '(("- [README.md](README.md)" "item README.md link")
                    ("1. [README.md](README.md)" "item README.md link")
                    ("- [guide][ref]" "item guide link")
                    ("- ![diagram](diagram.png)" "item image: diagram")
                    ("- plain item" "item plain item")
                    ("- [x] [guide](guide.md)" "checked: guide link")))
      (with-temp-buffer
        (insert "before\n" (car case) "\nafter\n")
        (markdown-mode)
        (let ((emacsvox-markdown-reading-mode reading-mode)
              (line-move-visual nil)
              (visual-line-mode nil)
              (tts-quiet nil)
              (tts-speaker-process 'speaker)
              (emacsvox-aural-presentation-history nil)
              speech)
          (cl-letf
              (((symbol-function 'process-live-p)
                (lambda (process) (eq process 'speaker)))
               ((symbol-function 'tts-initialize)
                (lambda () (ert-fail "Reinitialized a live speaker")))
               ((symbol-function 'tts-speak)
                (lambda (text) (push (substring-no-properties text) speech))))
            (dolist (command '(next-line previous-line))
              (setq speech nil)
              (goto-char (point-min))
              (when (eq command 'previous-line) (forward-line 2))
              (call-interactively command)
              (should (= (line-number-at-pos) 2))
              (should
               (equal speech
                      (list (if reading-mode (cadr case) (car case))))))))))))

(ert-deftest emacsvox-markdown-list-links-preserve-link-navigation-cues ()
  "Link commands within lists submit speech and retain their button cue."
  (dolist (line '("- [README.md](README.md)" "1. [README.md](README.md)"))
    (with-temp-buffer
      (insert "before\n" line "\nafter\n")
      (markdown-mode)
      (let ((tts-quiet nil)
            (tts-speaker-process 'speaker)
            (emacsvox-aural-presentation-history nil)
            speech facts)
        (cl-letf
            (((symbol-function 'process-live-p)
              (lambda (process) (eq process 'speaker)))
             ((symbol-function 'tts-initialize)
              (lambda () (ert-fail "Reinitialized a live speaker")))
             ((symbol-function 'tts-speak)
              (lambda (text)
                (push (substring-no-properties text) speech)
                (setq facts (copy-tree emacsvox-aural-submission-facts)))))
          (dolist (command '(markdown-next-link markdown-previous-link))
            (setq speech nil facts nil)
            (goto-char (if (eq command 'markdown-next-link)
                           (point-min) (point-max)))
            (call-interactively command)
            (should (= (line-number-at-pos) 2))
            (should (equal speech '("README.md")))
            (should
             (equal (emacsvox-markdown-test--compatibility-cues facts 'navigation)
                    '(button)))))))))

(ert-deftest emacsvox-markdown-link-navigation-speaks-only-selected-link ()
  "M-n and M-p identify individual links on a shared line in both reading modes."
  (require 'emacsvox-advice)
  (dolist (reading-mode '(nil t))
    (dolist (prefix '("Prose before " "# Heading before " "- [x] Task before "))
      (with-temp-buffer
        (markdown-mode)
        (setq-local emacsvox-markdown-reading-mode reading-mode)
        (insert prefix "[First guide](first.md) and [Second guide](second.md) after\n")
        (font-lock-ensure)
        (goto-char (point-min))
        (let ((source (buffer-string))
              speech facts)
          (cl-letf (((symbol-function 'tts-speak)
                     (lambda (text)
                       (push (substring-no-properties text) speech)
                       (setq facts (copy-tree emacsvox-aural-submission-facts)))))
            (dolist (step '(("M-n" "First guide") ("M-n" "Second guide")
                            ("M-p" "First guide")))
              (setq speech nil)
              (call-interactively (key-binding (kbd (car step))))
              (should (looking-at-p (regexp-quote (concat "[" (cadr step) "]"))))
              (should (equal speech (list (cadr step))))
              (should (eq (plist-get facts :role) 'markdown-link))
              (should (equal (emacsvox-markdown-test--compatibility-cues facts 'navigation)
                             '(button)))))
          (should (equal (buffer-string) source)))))))

(ert-deftest emacsvox-markdown-link-navigation-preserves-the-selected-label ()
  "Read the actual label span even when another part has identical text."
  (dolist (sample '(("[Public PrivateWord After](destination)" text)
                    ("![Public **PrivateWord** After](image)" overlay)
                    ("[Public _PrivateWord_ After][ref]" text)
                    ("[`Public PrivateWord After`](destination)" overlay)
                    ("[[Public PrivateWord After]]" overlay)
                    ("[[Public PrivateWord After|Target]]" text t)
                    ("[[Public PrivateWord After|Public PrivateWord After]]" overlay nil)))
    (with-temp-buffer
      (markdown-mode)
      (setq-local markdown-enable-wiki-links t
                  markdown-wiki-link-alias-first (nth 2 sample))
      (insert "before " (car sample) " after\n")
      (font-lock-ensure)
      (if (string-search "|Public" (car sample))
          (progn
            (search-backward "PrivateWord")
            (overlay-put (make-overlay (point) (+ (point) 11)) 'secret ?x))
        (emacsvox-markdown-test--protect "PrivateWord" (cadr sample)))
      (dolist (key '("M-n" "M-p"))
        (ert-info ((format "%s on %s" key (car sample)))
          (goto-char (if (equal key "M-n") (point-min) (point-max)))
          (let* ((output (emacsvox-markdown-test--command (key-binding (kbd key))))
                 (facts (emacsvox-aural-concrete-plan-facts (caadr output))))
            (emacsvox-markdown-test--check-mask output)
            (should (string-search "/button." (car output)))
            (should (eq (plist-get facts :role) 'markdown-link))
            (should (equal (plist-get facts :events) '(markdown-link-navigated)))
            (should (string-search (car sample) (buffer-string)))))))))

(ert-deftest emacsvox-markdown-link-navigation-preserves-muted-emphasis ()
  "Removing label markup must preserve the voice on the enclosed text."
  (with-temp-buffer
    (markdown-mode)
    (insert "before [Public **" (propertize "MutedWord" 'personality 'inaudible)
            "** After](destination)\n")
    (font-lock-ensure)
    (goto-char (point-min))
    (let ((wire (car (emacsvox-markdown-test--command 'markdown-next-link))))
      (should (string-search "Public" wire))
      (should (string-search "After" wire))
      (should-not (string-search "MutedWord" wire))
      (should-not (string-search "destination" wire)))))

(ert-deftest emacsvox-markdown-unlabeled-links-use-the-protected-target ()
  "Keep the mask on an inline URL, reference, definition or angle URI."
  (dolist (sample '(("[](https://example.invalid/PublicPrivateWordAfter)" text)
                    ("![](https://example.invalid/PublicPrivateWordAfter \"Title\")" overlay)
                    ("[](https://example.invalid/Public%20PrivateWord%20After)" text)
                    ("[](https://example.invalid/Public(PrivateWord)After)" overlay)
                    ("<https://example.invalid/PublicPrivateWordAfter>" text)
                    ("[][PublicPrivateWordAfter]" overlay)
                    ("[][ref]" text)
                    ("[][ref]" overlay)))
    (with-temp-buffer
      (markdown-mode)
      (insert "before " (car sample) " after\n\n"
              "[ref]: https://example.invalid/PublicPrivateWordAfter\n")
      (font-lock-ensure)
      (emacsvox-markdown-test--protect "PrivateWord" (cadr sample))
      (dolist (key '("M-n" "M-p"))
        (ert-info ((format "%s on %s" key (car sample)))
          (goto-char (if (equal key "M-n") (point-min) (point-max)))
          (let ((output (emacsvox-markdown-test--command (key-binding (kbd key)))))
            (emacsvox-markdown-test--check-mask output)
            (should (string-search "/button." (car output)))
            (should-not (string-search "Title" (car output)))
            (should (string-search (car sample) (buffer-string)))))))))

(ert-deftest emacsvox-markdown-link-navigation-label-forms ()
  "Use link labels, image descriptions, wiki aliases and unlabeled destinations."
  (dolist (case '(("[**Bold** and `code`](file.md)" "Bold and code")
                  ("[Reference][ref]" "Reference")
                  ("[Collapsed][]" "Collapsed")
                  ("![Diagram](image.png)" "Diagram")
                  ("[](https://example.test/empty)" "https://example.test/empty")
                  ("[][ref]" "https://example.test/reference")
                  ("<https://example.test/angle>" "https://example.test/angle")
                  ("[[Wiki page]]" "Wiki page")
                  ("[[Alias|Target]]" "Alias" t)
                  ("[[Target|Alias]]" "Alias" nil)))
    (with-temp-buffer
      (markdown-mode)
      (setq-local markdown-enable-wiki-links t
                  markdown-wiki-link-alias-first (nth 2 case))
      (insert "before " (car case) " after\n\n[ref]: https://example.test/reference\n")
      (font-lock-ensure)
      (dolist (key '("M-n" "M-p"))
        (goto-char (if (equal key "M-n") (point-min) (point-max)))
        (let (speech)
          (cl-letf (((symbol-function 'tts-speak)
                     (lambda (text) (push (substring-no-properties text) speech))))
            (call-interactively (key-binding (kbd key))))
          (ert-info ((format "%s on %s" key (car case)))
            (should (equal speech (list (cadr case))))))))))

(defun emacsvox-markdown-test--follow ()
  "Record what Markdown would open without visiting a file or a browser."
  (let* (destination
         (markdown-follow-link-functions
          (list (lambda (url) (setq destination url) t))))
    (cl-letf (((symbol-function 'markdown--browse-url)
               (lambda (&rest _) (ert-fail "Unexpected browser request")))
              ((symbol-function 'markdown-follow-wiki-link)
               (lambda (name &rest _) (setq destination name))))
      (markdown-follow-thing-at-point nil))
    destination))

(ert-deftest emacsvox-markdown-link-neighbors-open-the-announced-target ()
  "Follow each stop in both directions, including ambiguous brackets."
  (dolist (case '(("[One](a)[Two](b)" "a" "b")
                  ("[One](a)![Two](b)" "a" "b")
                  ("[One][a][Two][b]" "alpha" "bravo")
                  ("[One](a)[[b|Two]]" "a" "b")
                  ("[One](a) [[b|Two]]" "a" "b")
                  ("[[a|One]] [[b|Two]]" "a" "b")
                  ("[One](a)[Two]((b).md)" "a" "(b).md")
                  ("[One]((a).md)[Two]((b).md)" "(a).md" "(b).md")))
    (with-temp-buffer
      (insert "Try " (car case) " [Three](c) here\n\n[a]: alpha\n[b]: bravo\n")
      (markdown-mode)
      (setq-local markdown-enable-wiki-links t markdown-wiki-link-alias-first nil)
      (font-lock-ensure)
      (goto-char (point-min))
      (let ((text (buffer-string))
            (first (nth 1 case)) (second (nth 2 case)))
        (dolist (step `(("M-n" "One" ,first) ("M-n" "Two" ,second)
                        ("M-n" "Three" "c") ("M-p" "Two" ,second)
                        ("M-p" "One" ,first)))
          (ert-info ((format "%s in %s, expected %s" (car step) (car case) (cadr step)))
            (pcase-let* ((`(,wire ,plans . ,_)
                           (emacsvox-markdown-test--command (key-binding (kbd (car step)))))
                          (facts (emacsvox-aural-concrete-plan-facts (car plans))))
              (should (equal (emacsvox-markdown-test--follow) (nth 2 step)))
              (should (string-search (cadr step) wire))
              (should (memq 'markdown-link-navigated (plist-get facts :events)))
              (should (= 1 (1- (length (split-string wire "/button\\."))))))))
        (should (equal (buffer-string) text))))))

(ert-deftest emacsvox-markdown-link-neighbors-with-hidden-markup ()
  "After Emacs adjusts point, following still opens what speech named."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (links '("[One](a)[Two](b)" "[One][aa][Two][bb]"
                     "[One](a)[[b|Two]]" "[One](a)![Two](b)"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "x " links " [Three](c) after\n\n[aa]: a\n[bb]: b\n")
        (goto-char (point-min))
        (let ((markdown-enable-wiki-links t) (markdown-wiki-link-alias-first nil)
              spoken)
          (markdown-view-mode)
          (font-lock-ensure)
          (redisplay t)
          (should (invisible-p 3))
          (cl-letf (((symbol-function 'emacsvox-markdown--submit-text)
                     (lambda (text &rest _) (push (substring-no-properties text) spoken))))
            (dolist (step '(("M-n" "One" "a") ("M-n" "Two" "b") ("M-n" "Three" "c")
                            ("M-p" "Two" "b") ("M-p" "One" "a")))
              (ert-info ((format "%s on %s, expected %s" (car step) links (cadr step)))
                (setq spoken nil)
                (execute-kbd-macro (kbd (car step)))
                (should (equal spoken (list (cadr step))))
                (should (equal (emacsvox-markdown-test--follow) (nth 2 step)))))))))))

(ert-deftest emacsvox-markdown-link-neighbors-on-other-lines ()
  "Check both sides of a line break and skip link examples in fenced code."
  (dolist (doc '("Before\n[One](a)\n[[b|Two]] [Three](c)\n"
                 "Before\n[One](a)[Two](b)\n```\n[x](p)[y](q)\n```\n[Three](c)\n"))
    (with-temp-buffer
      (insert doc)
      (markdown-mode)
      (setq-local markdown-enable-wiki-links t markdown-wiki-link-alias-first nil)
      (font-lock-ensure)
      (goto-char (point-min))
      (dolist (step '(("M-n" "a") ("M-n" "b") ("M-n" "c") ("M-p" "b") ("M-p" "a")))
        (emacsvox-markdown-test--command (key-binding (kbd (car step))))
        (should (equal (emacsvox-markdown-test--follow) (cadr step)))))))

(ert-deftest emacsvox-markdown-link-neighbors-overlapping-references ()
  "Read the middle label even when an overlapping reference opens it."
  (with-temp-buffer
    (insert "Try [One][first][Two][][[third|Three]]\n\n[first]: alpha\n[two]: bravo\n")
    (markdown-mode)
    (setq-local markdown-enable-wiki-links t markdown-wiki-link-alias-first nil)
    (font-lock-ensure)
    (goto-char (point-min))
    (dolist (step '(("M-n" "One" "alpha") ("M-n" "Two" "bravo") ("M-n" "Three" "third")
                    ("M-p" "Two" "bravo") ("M-p" "One" "alpha")))
      (let ((wire (car (emacsvox-markdown-test--command (key-binding (kbd (car step)))))))
        (should (equal (emacsvox-markdown-test--follow) (nth 2 step)))
        (should (string-search (nth 1 step) wire))))))

(ert-deftest emacsvox-markdown-link-neighbors-at-the-buffer-edges ()
  "At the outermost characters, visit the inner targets and stop at the edges."
  (with-temp-buffer
    (insert "[One](a)[Two](b)[Three](c)")
    (markdown-mode)
    (font-lock-ensure)
    (goto-char (point-min))
    (dolist (step '(("M-n" "b") ("M-n" "c") ("M-n" nil) ("M-p" "b")
                    ("M-p" "a") ("M-p" nil)))
      (let* ((start (point)) (cmd (key-binding (kbd (car step))))
             (wire (car (emacsvox-markdown-test--command cmd))))
        (if (cadr step)
            (should (equal (emacsvox-markdown-test--follow) (cadr step)))
          (should (= (point) start))
          (should-not (string-search "/button." wire)))))
    (goto-char (point-max))
    (emacsvox-markdown-test--command #'markdown-previous-link)
    (should (equal "c" (emacsvox-markdown-test--follow)))))

(ert-deftest emacsvox-markdown-link-navigation-stays-at-the-last-label ()
  "A jump inside the final URL cannot reach a new link."
  (dolist (fixture '("[Last](https://example.org/path)."
                     "![Last](https://example.org/image)."
                     "[Last](https://example.org/a(b).md) text"
                     "`[Last](https://example.org/path)`"))
    (ert-info ((format "Final link %s" fixture))
      (with-temp-buffer
        (markdown-mode)
        (insert "See [First](https://example.org/path) " fixture)
        (goto-char (point-min))
        (font-lock-ensure)
        (dolist (label '("First" "Last"))
          (let ((wire (car (emacsvox-markdown-test--command (key-binding (kbd "M-n"))))))
            (should (equal label (nth 2 (markdown-link-at-pos (point)))))
            (should (string-search label wire))
            (should (string-search "/button." wire))))
        (let ((last (point)))
          (dotimes (_ 2)
            (pcase-let ((`(,wire ,plans ,history ,_)
                         (emacsvox-markdown-test--command (key-binding (kbd "M-n")))))
              (should (= last (point)))
              (should (string-search "No next link" wire))
              (should-not (string-search "/button." wire))
              (should-not (string-search "markdown-link-navigated" history))
              (should (memq 'operation-failed
                            (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                       :events))))))
        (let ((wire (car (emacsvox-markdown-test--command (key-binding (kbd "M-p"))))))
          (should (equal "First" (nth 2 (markdown-link-at-pos (point)))))
          (should (string-search "First" wire)))))))

(ert-deftest emacsvox-markdown-link-navigation-boundaries ()
  "An unsuccessful link jump keeps point and omits the activation cue."
  (dolist (source '("Plain prose" "x [Only](a)" "x [Only](a) y" ""))
    (with-temp-buffer
      (insert source)
      (markdown-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "[" nil t)
      (dolist (key '("M-n" "M-n" "M-p" "M-p"))
        (let* ((start (point))
               (command (key-binding (kbd key)))
               (boundary (if (equal key "M-n") "No next link" "No previous link")))
          (ert-info ((format "%s at %d in %S" key start source))
            (pcase-let* ((`(,wire ,plans ,history ,_)
                           (emacsvox-markdown-test--command command))
                          (facts (emacsvox-aural-concrete-plan-facts (car plans))))
              (should (= start (point)))
              (should (string-search boundary wire))
              (should-not (string-search "/button." wire))
              (should-not (string-search "Only" wire))
              (should (memq 'operation-failed (plist-get facts :events)))
              (should (eq (plist-get facts :markdown-navigation-kind) 'structural))
              (should-not (string-search "markdown-link-navigated" history)))))))))

(ert-deftest emacsvox-markdown-link-navigation-empty-link ()
  "An empty label and destination still identify a successful jump."
  (dolist (link '("[]()" "[][]" "[ ]()" "[]( )" "![ ]()"))
    (with-temp-buffer
      (insert "before " link " after")
      (markdown-mode)
      (font-lock-ensure)
      (dolist (key '("M-n" "M-p"))
        (goto-char (if (equal key "M-n") (point-min) (point-max)))
        (ert-info ((format "%s in %s" key link))
          (pcase-let* ((`(,wire ,plans ,history ,_)
                         (emacsvox-markdown-test--command (key-binding (kbd key))))
                        (facts (emacsvox-aural-concrete-plan-facts (car plans))))
            (should (eq (plist-get facts :role) 'markdown-link))
            (should (memq 'markdown-link-navigated (plist-get facts :events)))
            (should (= 1 (1- (length (split-string wire "/button\\.")))))
            (should (string-search "Empty link" history))
            (should (string-search "Empty link" wire))))))))

(ert-deftest emacsvox-markdown-link-navigation-programmatic ()
  "Programmatic movement and an unsuccessful programmatic search stay silent."
  (with-temp-buffer
    (markdown-mode)
    (insert "before [Guide](guide.md) after\n")
    (goto-char (point-min))
    (let (speech)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text speech))))
        (markdown-next-link)
        (should (looking-at-p "\\[Guide\\]"))
        (markdown-previous-link)
        (erase-buffer)
        (insert "Ordinary prose without links")
        (goto-char (point-min))
        (should-not (markdown-next-link))
        (should-not (markdown-previous-link)))
      (should-not speech))))

(ert-deftest emacsvox-markdown-compatibility-cues-remain-stable ()
  "Data-only Markdown defaults preserve established line and command cues."
  (should
   (equal
    (emacsvox-markdown-test--compatibility-cues
     '(:role heading :events (focus-entered) :level 2
       :visibility expanded :markdown-navigation-kind line)
     'navigation)
    '(section)))
  (should
   (equal
    (emacsvox-markdown-test--compatibility-cues
     '(:role heading :events (markdown-heading-navigated) :level 2
       :visibility expanded :markdown-navigation-kind structural)
     'navigation)
    '(large-movement)))
  (should
   (equal
    (emacsvox-markdown-test--compatibility-cues
     '(:role markdown-link :events (markdown-link-navigated)
       :markdown-navigation-kind structural)
     'navigation)
    '(button)))
  (should
   (equal
    (emacsvox-markdown-test--compatibility-cues
     '(:role markdown-content :events (markdown-operation-completed))
     'notification)
    '(task-done)))
  (should
   (equal
    (emacsvox-markdown-test--compatibility-cues
     '(:role markdown-code-block :events (markdown-code-edit-opened))
     'state-change)
    '(open-object))))

(ert-deftest emacsvox-markdown-task-line-identifies-the-box-once ()
  "A task has one mark sound even when its real checkbox button has focus."
  (dolist (case '(("- [x] Sample" checked unordered)
                  ("* [X] **Sample**" checked unordered)
                  ("  21. [X] Sample" checked ordered)
                  ("#. [ ] Sample" unchecked ordered)
                  ("1. [ ] Sample" unchecked ordered)))
    (with-temp-buffer
      (insert (car case) "\n")
      (markdown-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "[")
      (let* ((box (point)) (button (button-at box))
             (state (nth 1 case)) (tts-punctuation-mode 'none))
        (should (eq (button-type button) 'markdown-gfm-checkbox-button))
        (dolist (pos (list (point-min) box (line-end-position)))
          (goto-char pos)
          (dolist (emacsvox-markdown-reading-mode '(nil t))
            (ert-info ((format "%S at %d, reading %S" case pos emacsvox-markdown-reading-mode))
              (pcase-let* ((`(,wire ,plans ,history ,_)
                             (emacsvox-markdown-test--command #'emacsvox-speak-line))
                            (facts (emacsvox-aural-concrete-plan-facts (car plans))))
                (should (eq (plist-get facts :role) 'markdown-task))
                (should (eq (plist-get facts :markdown-task-state) state))
                (should (equal (plist-get facts :states) (list state)))
                (should (eq (plist-get facts :markdown-list-kind) (nth 2 case)))
                (should (string-search "markdown-task-state" history))
                (should (string-search "Sample" wire))
                (when emacsvox-markdown-reading-mode
                  (should (string-search (symbol-name state) wire))
                  (should-not (string-search "item " wire)))
                (should (= 1 (1- (length (split-string wire "/mark-object\\.")))))
                (should-not (string-search "/button." wire))
                (should (= (point) pos))))))
        (should (eq button (button-at box)))
        (button-activate button)
        (should (eq (emacsvox-markdown--at-task-list-p)
                    (if (eq state 'checked) 'unchecked 'checked)))))))

(ert-deftest emacsvox-markdown-task-line-keeps-independent-cues ()
  "A second control or unrelated sound does not start a second task."
  (dolist (case '(("- [x] Sample [ ] Other" . "button")
                  ("- [x] Sample Other" . "help")))
    (with-temp-buffer
      (insert (car case) "\n")
      (markdown-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (when (equal (cdr case) "help")
        (save-excursion
          (search-forward "Other")
          (put-text-property (- (point) 5) (point) 'auditory-icon 'help)))
      (dolist (emacsvox-markdown-reading-mode '(nil t))
        (pcase-let ((`(,wire ,plans . ,_)
                     (emacsvox-markdown-test--command #'emacsvox-speak-line)))
          (should (= 1 (1- (length (split-string wire "/mark-object\\.")))))
          (should (= 1 (1- (length (split-string wire (concat "/" (cdr case) "\\."))))))
          (should (string-search "Other" wire))
          (dolist (plan plans)
            (should (eq 'checked (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                           :markdown-task-state)))))))))

(ert-deftest emacsvox-markdown-task-line-without-title ()
  "Reading the checkbox alone still gives its state."
  (dolist (source '("- [x]" "1. [X]" "- [x]Sample"))
    (with-temp-buffer
      (insert source)
      (markdown-mode)
      (goto-char (point-min))
      (let* ((emacsvox-markdown-reading-mode t)
             (wire (car (emacsvox-markdown-test--command #'emacsvox-speak-line))))
        (should (string-search "checked" wire))
        (when (string-suffix-p "Sample" source)
          (should (string-search "Sample" wire)))))))

(ert-deftest emacsvox-markdown-task-insert-announces-the-new-checkbox ()
  "Read the item once for a new box, including one added from a continuation."
  (dolist (text '("Apples" "1. Apples" "- Apples\n  continuation" "```md\n- Apples\n```"))
    (dolist (direct '(nil t))
      (with-temp-buffer
        (insert text "\n")
        (markdown-mode)
        (font-lock-ensure)
        (search-backward (if (string-search "continuation" text) "continuation" "Apples"))
        (let* ((line (line-number-at-pos))
               (command (if direct 'markdown-insert-gfm-checkbox (key-binding (kbd "C-c C-d"))))
               (emacsvox-markdown-reading-mode (not direct))
               (out (emacsvox-markdown-test--command command))
               (wire (car out)))
          (should (string-search "[ ] Apples" (buffer-string)))
          (should (= line (line-number-at-pos)))
          (should (string-search "Checkbox added" wire))
          (should (= 2 (length (split-string wire "Apples"))))
          (should (= 2 (length (split-string wire "/button\\."))))
          (should-not (string-match-p "continuation\\|mark-object" wire))
          (let ((facts (emacsvox-aural-concrete-plan-facts (caadr out))))
            (should (eq 'markdown-task (plist-get facts :role)))
            (should (eq 'unchecked (plist-get facts :markdown-task-state)))
            (should (memq 'object-changed (plist-get facts :events)))))))))

(ert-deftest emacsvox-markdown-task-insert-keeps-item-voices-and-masks ()
  "Do not read a muted or protected word when adding a box."
  (with-temp-buffer
    (insert "- Public PrivateWord Muted After\n")
    (markdown-mode)
    (emacsvox-markdown-test--mark-label)
    (let ((out (emacsvox-markdown-test--command 'markdown-insert-gfm-checkbox)))
      (should (string-search "Checkbox added" (car out)))
      (should-not (string-search "Muted" (car out)))
      (emacsvox-markdown-test--check-mask out))))

(ert-deftest emacsvox-markdown-task-insert-keeps-the-confirmation-outside-the-mask ()
  "Inserting at the start of an overlay can extend it over the new box."
  (with-temp-buffer
    (insert "- PrivateWord\n")
    (markdown-mode)
    (font-lock-ensure)
    (emacsvox-markdown-test--protect "PrivateWord" 'overlay)
    (goto-char 3)
    (let* ((out (emacsvox-markdown-test--command (key-binding (kbd "C-c C-d"))))
           (wire (car out)))
      (should (string-search "Checkbox added" wire))
      (should (= 2 (length (split-string wire "PrivateWord"))))
      (emacsvox-test--check-live-only out "PrivateWord")
      (should (string-search "Checkbox added" (nth 2 out))))))

(ert-deftest emacsvox-markdown-task-insert-only-announces-a-change ()
  "No confirmation on an existing box or a heading, or from Lisp."
  (dolist (text '("- [ ] Pears" "# Pears"))
    (with-temp-buffer
      (insert text)
      (markdown-mode)
      (font-lock-ensure)
      (backward-char)
      (should (string-empty-p (car (emacsvox-markdown-test--command
                                    'markdown-insert-gfm-checkbox))))
      (should (equal (buffer-string) text))))
  (with-temp-buffer
    (insert "- Pears")
    (markdown-mode)
    (font-lock-ensure)
    (backward-char)
    (cl-letf (((symbol-function 'tts-speak) (lambda (&rest _) (ert-fail "Spoke from Lisp"))))
      (should (eq t (markdown-insert-gfm-checkbox)))
      (should-not (markdown-insert-gfm-checkbox)))))

(ert-deftest emacsvox-markdown-task-toggle-announces-the-edited-item ()
  "The button and both shortcuts report the actual change once."
  (dolist (case '(("- [x] Sample" unchecked)
                  ("1. [ ] Sample" checked)
                  ("```md\n- [ ] Sample\n```" checked)))
    (dolist (key '("C-c C-x C-x" "C-c C-d" push-button))
      (with-temp-buffer
        (insert (car case) "\n")
        (markdown-mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (search-forward "[")
        (let* ((box (1- (point)))
               (command (if (stringp key) (key-binding (kbd key)) key))
               (state (nth 1 case)) (tts-punctuation-mode 'none)
               (emacsvox-speak-messages nil))
          (ert-info ((format "%S with %S" (car case) command))
            (pcase-let* ((`(,wire ,plans ,history ,_)
                           (emacsvox-markdown-test--command command))
                          (plan (car plans)))
              (should (= (point) box))
              (should (eq (emacsvox-markdown--at-task-list-p) state))
              (should (string-match-p (if (eq state 'checked) "Checked" "Unchecked") wire))
              (should (= 1 (1- (length (split-string wire "Sample")))))
              (should (= 1 (1- (length (split-string wire "/button\\.")))))
              (should-not (string-search "/mark-object." wire))
              (let ((facts (emacsvox-aural-concrete-plan-facts plan))
                    (context (emacsvox-aural-concrete-plan-context plan)))
                (should (eq (plist-get context :module) 'markdown))
                (should (eq (plist-get context :occasion) 'state-change))
                (should (eq (plist-get facts :role) 'markdown-task))
                (should (memq 'state-changed (plist-get facts :events)))
                (should (eq (plist-get facts :markdown-task-state) state))
                (should (equal (plist-get facts :states) (list state)))
                (should (string-search "state-changed" history))))))))))

(ert-deftest emacsvox-markdown-task-toggle-from-continuation ()
  "Report the changed task at its first line without moving to it."
  (dolist (kind '(property overlay))
    (with-temp-buffer
      (insert "- [ ] Public PrivateWord After\n  continuation\n")
      (markdown-mode)
      (font-lock-ensure)
      (emacsvox-markdown-test--protect "PrivateWord" kind)
      (goto-char (point-min))
      (forward-line 1)
      (let* ((point (point))
             (output (emacsvox-markdown-test--command #'markdown-toggle-gfm-checkbox)))
        (should (= (point) point))
        (should (string-match-p "Checked" (car output)))
        (should-not (string-search "continuation" (car output)))
        (emacsvox-markdown-test--check-mask output)))))

(ert-deftest emacsvox-markdown-task-toggle-without-checkbox ()
  "Only a dedicated interactive request needs an explanation."
  (with-temp-buffer
    (insert "- Plain item\n")
    (markdown-mode)
    (font-lock-ensure)
    (goto-char (point-min))
    (pcase-let* ((`(,wire ,plans . ,_)
                   (emacsvox-markdown-test--command #'markdown-toggle-gfm-checkbox))
                  (facts (emacsvox-aural-concrete-plan-facts (car plans))))
      (should (string-search "No checkbox" wire))
      (should-not (string-search "/button." wire))
      (should (memq 'operation-failed (plist-get facts :events)))
      (should-not (memq 'state-changed (plist-get facts :events)))
      (should-not (plist-get facts :markdown-task-state)))
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (ert-fail "Programmatic toggle spoke"))))
      (should-not (markdown-toggle-gfm-checkbox))
      (erase-buffer)
      (insert "- [ ] Sample\n")
      (font-lock-ensure)
      (goto-char (point-min))
      (should (equal (markdown-toggle-gfm-checkbox) "[x]")))))

(ert-deftest emacsvox-markdown-reading-mode-carries-task-state ()
  "Clean task speech retains task identity and checked state."
  (with-temp-buffer
    (insert "- [x] ship it")
    (setq major-mode 'markdown-mode)
    (let (speech presentation)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (text)
              (setq speech text
                    presentation
                    (emacsvox-markdown-test--presentation-snapshot)))))
        (emacsvox-markdown--speak-line-clean))
      (should (equal speech "checked: ship it"))
      (should (eq (plist-get (car presentation) :role) 'markdown-task))
      (should
       (equal (plist-get (car presentation) :states) '(checked)))
      (should (eq (cadr presentation) 'markdown))
      (should (eq (caddr presentation) 'navigation)))))

(ert-deftest emacsvox-markdown-line-feedback-is-one-native-transaction ()
  "Line cues and content are consolidated without repeating a source icon."
  (with-temp-buffer
    (insert (propertize "item" 'auditory-icon 'item))
    (goto-char (point-min))
    (let (submission)
      (cl-letf
          (((symbol-function 'emacsvox-speak-line-with-speaker)
            (lambda (speaker &optional _)
              (emacsvox-icon 'item)
              (funcall
               speaker
               (buffer-substring (point-min) (point-max)))))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq submission (cons content arguments)))))
        (emacsvox-markdown--present-current-line
         '(:role markdown-list-item :events (focus-entered)
           :markdown-navigation-kind line)
         'navigation))
      (pcase-let* ((`(,content . ,arguments) submission)
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "item"))
        (should-not (get-text-property 0 'auditory-icon content))
        (should (= (length actions) 1))
        (should
         (eq
          (emacsvox-aural-compatibility-action-value (car actions))
          'item))
        (should (eq (plist-get arguments :module) 'markdown))
        (should (eq (plist-get arguments :occasion) 'navigation))))))

(ert-deftest emacsvox-markdown-empty-line-keeps-first-class-condition ()
  "A blank Markdown line submits its semantic object and line condition once."
  (with-temp-buffer
    (let (submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments)
              (setq submission arguments))))
        (emacsvox-markdown--present-current-line
         '(:role markdown-content :events (focus-entered)
           :markdown-navigation-kind line)
         'navigation))
      (should
       (equal
        (plist-get submission :facts)
        '(:role markdown-content :events (focus-entered)
          :markdown-navigation-kind line :line-condition empty)))
      (should (eq (plist-get submission :module) 'markdown))
      (should (eq (plist-get submission :occasion) 'navigation)))))

(ert-deftest emacsvox-markdown-navigation-preserves-blank-line-tones ()
  "Navigation's generic facts must not hide Markdown's blank-line tones."
  (require 'emacsvox-advice)
  (dolist (reading-mode '(nil t))
    (dolist (line '("" " \t"))
      (with-temp-buffer
        (insert "before\n" line "\nafter\n")
        (markdown-mode)
        (goto-char (point-min))
        (let ((emacsvox-markdown-reading-mode reading-mode)
              (line-move-visual nil)
              (visual-line-mode nil)
              (tts-quiet nil)
              (tts-speaker-process 'speaker)
              (emacsvox-aural-presentation-history nil)
              events)
          (cl-letf
              (((symbol-function 'process-live-p)
                (lambda (process) (eq process 'speaker)))
               ((symbol-function 'tts-initialize)
                (lambda () (ert-fail "Reinitialized a live speaker")))
               ((symbol-function 'tts-speak)
                (lambda (&rest _) (ert-fail "Spoke a blank line")))
               ((symbol-function 'emacsvox-aural--protocol-presentation-tone)
                (lambda (pitch duration mode &optional gain shape)
                  (should-not shape)
                  (should (= (or gain 1) 1))
                  (push (list 'tone pitch duration mode) events)))
               ((symbol-function 'tts--protocol-dispatch)
                (lambda () (push 'dispatch events))))
            (dolist (command '(next-line previous-line))
              (setq events nil)
              (goto-char (point-min))
              (when (eq command 'previous-line) (forward-line 2))
              (call-interactively command)
              (should (= (line-number-at-pos) 2))
              (should
               (equal
                (nreverse events)
                (list
                 (list 'tone (if (or reading-mode (string-empty-p line))
                                 130.8 261.6)
                       150 'overlay)
                 'dispatch))))))))))

(ert-deftest emacsvox-markdown-table-pipe-boundaries ()
  "A literal pipe in one value cannot change the next value's title."
  (dolist (case '(("a\\|b" nil 3) ("a\\\\|b" nil 3) ("`a|b`" nil 3)
                  ("[[Page|Label]]" t 3) ("[[Page|Label]]" nil 4)
                  ("a|b" t 4)))
    (pcase-let ((`(,value ,wiki ,column) case))
      (with-temp-buffer
        (insert "| Name | Link | Count |\n|---|---|---|\n| Pear | " value " | 72 |\n")
        (gfm-mode)
        (setq-local markdown-enable-wiki-links wiki)
        (font-lock-ensure)
        (goto-char (point-min))
        (search-forward "72")
        (let* ((emacsvox-table-reader-mode-preferences nil)
               (emacsvox-table-reader-titles '(column))
               (result (emacsvox-markdown-test--command #'emacsvox-table-reader-speak-cell))
               (wire (car result))
               (facts (emacsvox-aural-concrete-plan-facts (car (nth 1 result)))))
          (should (string-search "72" wire))
          (should (= column (plist-get facts :markdown-table-column-number)))
          (if (= column 3)
              (should (string-search "Count" wire))
            (should-not (string-search "Count" wire))))))))

(ert-deftest emacsvox-markdown-table-pipe-toggle ()
  "Reading follows later changes to the document's wiki link setting."
  (with-temp-buffer
    (insert "| Name | Link | Count |\n|---|---|---|\n| Pear | [[Page|Label]] | 72 |\n")
    (gfm-mode)
    (setq-local markdown-enable-wiki-links nil)
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "72")
    (dolist (enabled '(nil t nil))
      (markdown-toggle-wiki-links (if enabled 1 -1))
      (let* ((result (emacsvox-markdown-test--command #'emacsvox-table-reader-speak-cell))
             (facts (emacsvox-aural-concrete-plan-facts (car (nth 1 result)))))
        (should (= (if enabled 3 4) (plist-get facts :markdown-table-column-number)))))))

(ert-deftest emacsvox-markdown-table-pipe-alignment ()
  "Respect a local wiki link setting during Tab and later cell review."
  (with-temp-buffer
    (insert "| Name | Link | Count |\n|---|---|---|\n| Pear | [[Page|Label]] | 72 |\n")
    (gfm-mode)
    (setq-local markdown-enable-wiki-links t markdown-table-align-p t)
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "Pear")
    (let ((emacsvox-table-reader-mode-preferences nil)
          (emacsvox-table-reader-titles '(column)))
      (let ((wire (car (emacsvox-markdown-test--command (key-binding (kbd "TAB"))))))
        (should (looking-at-p (regexp-quote "[[Page|Label]]")))
        (should (string-search "Label" wire))
        (should (string-search "Link" wire)))
      (search-forward "72")
      (should (string-search "Count" (car (emacsvox-markdown-test--command
                                           #'emacsvox-table-reader-speak-cell)))))))

(ert-deftest emacsvox-markdown-transpose-keeps-table-values ()
  "Transpose the whole table, excluding separators and keeping ragged cells."
  (dolist (input '("| Fruit | Colour | Count |\n|---|---|---|\n| Pear | Green | 3\n| Apple | Red | 22 |"
                   "Fruit | Colour | Count\n---|---|---\nPear | Green | 3\nApple | Red | 22"
                   "| Fruit | Colour | Count |\n| --- | --- | --- |\n| Pear | Green | 3 |\n| Apple | Red | 22 |"
                   "| Fruit | Colour | Count |\n|---|---|---|\n| Pear | Green | 3 | Late |\n| Apple | Red | 22 |"))
    (dolist (align '(t nil))
      (with-temp-buffer
        (insert "Before\n\n" input "\n\nAfter\n")
        (gfm-mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (search-forward "Green")
        (buffer-enable-undo)
        (setq buffer-undo-list nil)
        (let ((markdown-table-align-p align)
              (before (buffer-substring-no-properties (point-min) (point-max))))
          (emacsvox-markdown-test--command #'markdown-table-transpose)
          (should (= (line-number-at-pos) 4))
          (should (looking-at-p "Green"))
          (should (equal
                   (mapcar (lambda (line) (replace-regexp-in-string " +" " " line))
                           (split-string (buffer-substring-no-properties
                                          (point-min) (point-max)) "\n"))
                   (append '("Before" "" "| Fruit | Pear | Apple |" "| Colour | Green | Red |"
                             "| Count | 3 | 22 |")
                           (when (string-search "Late" input) '("| | Late | |"))
                           '("" "After" ""))))
          (undo-boundary)
          (undo-only 1)
          (should (equal before (buffer-substring-no-properties (point-min) (point-max)))))))))

(ert-deftest emacsvox-markdown-transpose-keeps-voices-and-masks ()
  "The data changes places, including protected and explicitly voiced words."
  (dolist (mode '(markdown-mode gfm-mode))
    (with-temp-buffer
      (insert "| Fruit | Colour | Count |\n|---|---|---|\n"
              "| Pear | Public HiddenWord Muted | 3 |\n| Apple | HiddenWord | 22 |\n")
      (funcall mode)
      (font-lock-ensure)
      (setq-local voice-lock-mode t)
      (goto-char (point-min))
      (search-forward "Public")
      (put-text-property (match-beginning 0) (point) 'personality 'voice-animate)
      (search-forward "HiddenWord")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret ?*)
      (search-forward "Muted")
      (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
      (let ((result (emacsvox-markdown-test--command #'markdown-table-transpose)))
        (should (looking-at-p "Public"))
        (should (eq 'voice-animate (get-text-property (point) 'personality)))
        (emacsvox-test--check-live-only result "HiddenWord"))
      (let ((out (emacsvox-markdown-test--command #'emacsvox-table-reader-speak-cell)))
        (should (string-search "Public" (car out)))
        (emacsvox-test--check-live-only out "HiddenWord")
        (should-not (string-search "Muted" (car out))))
      (search-forward "Muted")
      (search-forward "HiddenWord")
      (should (string-search "HiddenWord"
                             (car (emacsvox-markdown-test--command
                                   #'emacsvox-table-reader-speak-cell)))))))

(ert-deftest emacsvox-markdown-transpose-literal-pipes ()
  "Keep code and wiki labels with their value, including protection."
  (dolist (value '("`start|finish`" "[[Page|finish]]" "start\\\\|finish"))
    (with-temp-buffer
      (insert "| Name | Link | Count |\n|---|---|---|\n| Pear | " value " | 72 |\n"
              "| Apple | Red | 22 |\n")
      (gfm-mode)
      (setq-local markdown-enable-wiki-links t)
      (font-lock-ensure)
      (emacsvox-markdown-test--protect "finish" 'overlay)
      (goto-char (point-min))
      (search-forward (if (string-prefix-p "[[" value) "Page" "start"))
      (emacsvox-markdown-test--command #'markdown-table-transpose)
      (goto-char (point-min))
      (forward-line 1)
      (should (search-forward value (line-end-position) t))
      (backward-char 3)
      (emacsvox-test--check-live-only
       (emacsvox-markdown-test--command #'emacsvox-table-reader-speak-cell) "finish")
      (forward-line 1)
      (should (looking-at-p "| Count +| +72 +| +22 +|$")))))

(ert-deftest emacsvox-markdown-transpose-rolls-back-on-failure ()
  "A failed transpose must not leave a normalised table behind."
  (with-temp-buffer
    (insert "Name | Colour\n---|---\nPear | Green | 3\n")
    (gfm-mode)
    (goto-char (point-min))
    (search-forward "Green")
    (emacsvox-markdown-test--protect "Green" 'overlay)
    (let ((before (buffer-string)) (origin (point)))
      (cl-letf (((symbol-function 'markdown-table-goto-dline)
                 (lambda (&rest _) (user-error "Interrupted transpose"))))
        (should-error (emacsvox-markdown-test--command #'markdown-table-transpose)
                      :type 'user-error))
      (should (equal before (buffer-string)))
      (should (= origin (point)))
      (emacsvox-test--check-live-only
       (emacsvox-markdown-test--command #'emacsvox-table-reader-speak-cell) "Green"))))

(ert-deftest emacsvox-markdown-table-short-last-cell ()
  "Alignment keeps each one-character last value without a closing pipe."
  (dolist (key '("TAB" markdown-table-align))
    (with-temp-buffer
      (insert "Fruit | Colour | Count\n---|---|---\nPear | Green | 3\n"
              "Apple | Red | 2\nLime | Green | ✓\nPlum | Blue | 10\n")
      (gfm-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "Pear")
      (let ((markdown-table-align-p t))
        (emacsvox-markdown-test--command
         (if (stringp key) (key-binding (kbd key)) key)))
      (goto-char (point-min))
      (forward-line 2)
      (dolist (value '("3" "2" "✓" "10"))
        (should (re-search-forward (concat "| +" value " +|$") (line-end-position) t))
        (forward-line 1)))))

(ert-deftest emacsvox-markdown-table-short-last-protected-cell ()
  "Keep a one-digit cell audible across Tab and omit it from feedback records."
  (with-temp-buffer
    (insert "| Fruit | Count\n|---|---|\n| Pear | 7\n| Apple | 8 |\n")
    (gfm-mode)
    (font-lock-ensure)
    (emacsvox-markdown-test--protect "7" 'text)
    (goto-char (point-min))
    (search-forward "Pear")
    (let ((markdown-table-align-p t))
      (dolist (command (list (key-binding (kbd "TAB")) #'emacsvox-table-reader-speak-cell))
        (pcase-let ((`(,wire ,_ ,history ,log) (emacsvox-markdown-test--command command)))
          (should (string-match-p "q {[^}]*7" wire))
          (dolist (record (list history log))
            (should (string-search "hidden password" record))
            (should-not (string-search "\"7\"" record)))))
      (should (looking-at-p "7 +|$"))
      (forward-line 1)
      (should (looking-at-p "| Apple +| +8 +|$")))))

(defun emacsvox-markdown-test--check-table-fold (command target align folded)
  "Check COMMAND at TARGET with alignment ALIGN and expected fold state FOLDED."
  (pcase-let* ((`(,wire ,plans ,history ,log)
                (emacsvox-markdown-test--command command))
               (facts (emacsvox-aural-concrete-plan-facts (car plans))))
    (should (looking-at "Pale Green"))
    (unless (equal target "Red")
      (save-excursion
        (goto-char (point-min))
        (search-forward target)
        (should (eq (not (invisible-p (1- (point)))) align))))
    (should (= 2 (plist-get facts :markdown-table-column-number)))
    (should (eq (eq (plist-get facts :visibility) 'folded) folded))
    (should (eq (and (memq 'folded (plist-get facts :states)) t) folded))
    (should (= (if folded 2 1) (length (split-string wire "/ellipses\\."))))
    (if folded
        (progn
          (when (equal target "Green") (should (string-search "Pale" wire)))
          (dolist (text (list wire history log))
            (should-not (string-search target text))))
      (should (string-search "Pale Green" wire))
      (should (string-search "Colour" wire)))
    (if (and folded (member target '("Colour" "Pale Green")))
        (should (string-search "Hidden text" wire))
      (should-not (string-search "Hidden text" wire)))))

(ert-deftest emacsvox-markdown-table-alignment-folds ()
  "Tab and immediate cell review use only the folds left after the edit."
  (dolist (mode '(markdown-mode gfm-mode))
    (dolist (align '(nil t))
      (dolist (kind '(text overlay))
        (dolist (target '("Pale Green" "Green" "Colour" "Red"))
          (ert-info ((format "%s align %s %s on %s" mode align kind target))
            (with-temp-buffer
              (insert "|Fruit|Colour|\n|---|---|\n| Pear | Pale Green |\n| Apple | Red |\n")
              (funcall mode)
              (font-lock-ensure)
              (goto-char (point-min))
              (search-forward target)
              (if (eq kind 'overlay)
                  (overlay-put (make-overlay (match-beginning 0) (point)) 'invisible t)
                (put-text-property (match-beginning 0) (point) 'invisible t))
              (should (invisible-p (1- (point))))
              (goto-char (point-min))
              (search-forward "Pear")
              (let ((markdown-table-align-p align)
                    (emacsvox-table-reader-mode-preferences nil)
                    (emacsvox-table-reader-titles '(column))
                    (emacsvox-folded-content-feedback 'automatic)
                    (folded (and (not align) (not (equal target "Red")))))
                (dolist (command (list (key-binding (kbd "TAB"))
                                       #'emacsvox-table-reader-speak-cell))
                  (emacsvox-markdown-test--check-table-fold command target align folded))))))))))

(ert-deftest emacsvox-markdown-table-keeps-values-across-alignment ()
  "Tab may replace a whole row, including cells away from the destination."
  (dolist (mode '(markdown-mode gfm-mode))
    (dolist (kind '(text overlay))
      (with-temp-buffer
        (insert "| Fruit | Label | Note |\n|---|---|---|\n"
                "| Pear | Public PrivateWord Muted | PrivateWord |\n")
        (funcall mode)
        (font-lock-ensure)
        (setq-local voice-lock-mode t markdown-table-align-p t)
        (let ((emacsvox-table-reader-titles nil)
              (emacsvox-table-reader-mode-preferences nil)
              (before (buffer-substring-no-properties (point-min) (point-max))))
          (goto-char (point-min))
          (search-forward "Public")
          (put-text-property (match-beginning 0) (point) 'personality 'voice-animate)
          (search-forward "PrivateWord")
          (if (eq kind 'overlay)
              (overlay-put (make-overlay (match-beginning 0) (point)) 'secret ?*)
            (put-text-property (match-beginning 0) (point) 'secret ?*))
          (search-forward "Muted")
          (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
          (goto-char (point-min))
          (search-forward "Pear")
          (buffer-enable-undo)
          (setq buffer-undo-list nil)
          (emacsvox-markdown-test--command (key-binding (kbd "TAB")))
          (should (looking-at "Public"))
          (should (eq 'voice-animate (get-text-property (point) 'personality)))
          (let ((out (emacsvox-markdown-test--command #'emacsvox-table-reader-speak-cell)))
            (should (string-search "Public" (car out)))
            (emacsvox-test--check-live-only out "PrivateWord")
            (should-not (string-search "Muted" (car out))))
          (search-forward "Muted")
          (search-forward "PrivateWord")
          (should (string-search "PrivateWord" (car (emacsvox-markdown-test--command
                                                   #'emacsvox-table-reader-speak-cell))))
          (undo-boundary)
          (undo-only 1)
          (should (equal before (buffer-substring-no-properties (point-min) (point-max)))))))))

(ert-deftest emacsvox-markdown-table-keeps-swapped-values ()
  "Distinguish two equal labels with different marks when they trade places."
  (dolist (align '(t nil))
    (with-temp-buffer
      (insert "| Name | Left | Right |\n|---|---|---|\n| Pear | Same | Same |\n")
      (markdown-mode)
      (setq-local markdown-table-align-p align)
      (goto-char (point-min))
      (search-forward "Same")
      (put-text-property (match-beginning 0) (point) 'secret ?*)
      (search-forward "Same")
      (put-text-property (match-beginning 0) (point) 'personality 'voice-animate)
      (backward-char)
      (dolist (key '("C-c <left>" "C-c <right>"))
        (emacsvox-markdown-test--command (key-binding (kbd key)))
        (should (eq (get-text-property (point) 'personality) 'voice-animate))
        (let ((out (emacsvox-markdown-test--command #'emacsvox-table-reader-speak-cell)))
          (should (string-search "Same" (car out)))
          (should (string-search "Same" (nth 2 out))))
        (save-excursion
          (beginning-of-line)
          (search-forward "Same" nil nil (if (equal key "C-c <left>") 2 1))
          (emacsvox-test--check-live-only
           (emacsvox-markdown-test--command #'emacsvox-table-reader-speak-cell) "Same"))))))

(ert-deftest emacsvox-markdown-table-keeps-unchanged-overlays-temporary ()
  "Rewriting another row must leave a removable overlay removable."
  (with-temp-buffer
    (insert "| Fruit | Colour |\n|---|---|\n| Pear | Green |\n| Fig | Red |\n")
    (markdown-mode)
    (goto-char (point-min))
    (search-forward "Pear")
    (markdown-table-align)
    (search-forward "Green")
    (let ((mask (make-overlay (match-beginning 0) (point))))
      (overlay-put mask 'secret ?*)
      (save-excursion
        (search-forward "Red")
        (insert " "))
      (markdown-table-align)
      (delete-overlay mask)
      (goto-char (point-min))
      (search-forward "Green")
      (should (string-search "Green" (car (emacsvox-markdown-test--command
                                          #'emacsvox-table-reader-speak-cell)))))))

(ert-deftest emacsvox-markdown-table-direct-edit-feedback ()
  "Direct alignment and transpose announce the result at the new position."
  (dolist (spec '((markdown-table-align align "Table aligned" 2 3)
                  (markdown-table-transpose transpose "Table transposed" 3 2)))
    (pcase-let ((`(,command ,action ,label ,row ,col) spec))
      (with-temp-buffer
        (insert "| Fruit | Colour | Note |\n|---|---|---|\n| Pear | Green | Ripe |\n"
                "| Apple | Red | Firm |\n")
        (markdown-mode)
        (goto-char (point-min))
        (search-forward "Ripe")
        (let* ((emacsvox-speak-messages nil)
               (result (emacsvox-markdown-test--command command))
               (wire (car result)) (plans (nth 1 result))
               (facts (emacsvox-aural-concrete-plan-facts (car plans))))
          (should (looking-at-p "Ripe"))
          (should (length= plans 1))
          (should (eq action (plist-get facts :markdown-table-action)))
          (should (= row (plist-get facts :markdown-table-row-number)))
          (should (= col (plist-get facts :markdown-table-column-number)))
          (should (string-search label wire))
          (should (< (string-search label wire) (string-search "Ripe" wire)))
          (should (= 2 (length (split-string wire "/button\\."))))
          (should-not (string-search "/large-movement." wire))
          (when (eq action 'align)
            (let ((again (emacsvox-markdown-test--command command)))
              (should-not (nth 1 again))
              (should-not (string-search label (car again))))))))))

(ert-deftest emacsvox-markdown-table-align-outside-a-table-preserves-text ()
  "A direct request on prose must leave the following line intact."
  (dolist (mode '(markdown-mode gfm-mode))
    (dolist (next '("Second paragraph" "| Fruit |\n|---|\n| Pear |"))
      (with-temp-buffer
        (insert "Before\n\nMore Green apples\n" next "\n\nAfter\n")
        (funcall mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (search-forward "Gr")
        (should-not (markdown-table-at-point-p))
        (when (string-prefix-p "|" next)
          (put-text-property (point) (+ (point) 3) 'secret ?*))
        (set-buffer-modified-p nil)
        (let* ((start (point)) (original (buffer-string))
               (err (should-error
                     (emacsvox-markdown-test--command #'markdown-table-align)
                     :type 'user-error)))
          (should (equal "Not at a table" (emacsvox-aural--feedback-error-text err)))
          (should (equal (buffer-string) original))
          (should (= (point) start))
          (should-not (buffer-modified-p)))))))

(ert-deftest emacsvox-markdown-table-direct-rule-and-nested-alignment ()
  "Customise the direct action without affecting Tab or nested alignment."
  (with-temp-buffer
    (insert "| Name | Link |\n|---|---|\n| Pear | Green |\n")
    (markdown-mode)
    (goto-char (point-min))
    (search-forward "Pear")
    (let ((emacsvox-aural-session-rules
           '((:id change-table-transpose
              :match (:module markdown :occasion edit :markdown-table-action transpose)
              :render (:before (:replace ((:id transposed :kind speech :text "Turned"))))))))
      (pcase-let ((`(,wire ,plans ,_ ,_)
                   (emacsvox-markdown-test--command (key-binding (kbd "TAB")))))
        (should (length= plans 1))
        (should (string-search "Green" wire))
        (should-not (string-match-p "Turned\\|Table aligned" wire)))
      (pcase-let ((`(,wire ,plans ,_ ,_)
                   (emacsvox-markdown-test--command #'markdown-table-transpose)))
        (should (length= plans 1))
        (should (string-search "Turned" wire))
        (should (string-search "Green" wire))
        (should-not (string-match-p "/button\\.\\|Table aligned\\|Table transposed" wire))))))

(ert-deftest emacsvox-markdown-native-table-cell-movement ()
  "Tab, Backtab and Return read the cell reached by the native editor."
  (dolist (mode '(markdown-mode gfm-mode))
    (with-temp-buffer
      (insert "| Fruit | Colour | Count |\n|---|---|---|\n"
              "| Pear | Green | 3 |\n| Apple | Red | |\n")
      (funcall mode)
      (goto-char (point-min))
      (search-forward "Pear")
      (let ((emacsvox-table-reader-mode-preferences nil)
            (emacsvox-table-reader-titles '(column))
            (emacsvox-table-reader-empty-cell-phrase "No value"))
        (dolist (step '(("TAB" "Green" "Colour" 2 2 "Pear")
                        ("<backtab>" "Pear" "Fruit" 2 1 "Green")
                        (markdown-table-forward-cell "Green" "Colour" 2 2 "Pear")
                        ("RET" "Red" "Colour" 3 2 "Apple")
                        ("TAB" "No value" "Count" 3 3 "Red")
                        (markdown-table-backward-cell "Red" "Colour" 3 2 "Apple")))
          (pcase-let* ((`(,key ,value ,title ,row ,column ,excluded) step)
                       (cmd (if (stringp key) (key-binding (kbd key)) key))
                       (`(,wire ,plans ,_ ,_) (emacsvox-markdown-test--command cmd))
                       (plan (car plans))
                       (facts (emacsvox-aural-concrete-plan-facts plan))
                       (context (emacsvox-aural-concrete-plan-context plan)))
            (should (= column (markdown-table-get-column)))
            (should (= (1+ row) (line-number-at-pos)))
            (should (string-search value wire))
            (should (string-search title wire))
            (should-not (string-search excluded wire))
            (should (string-search "/large-movement." wire))
            (should (length= plans 1))
            (should (eq 'markdown (plist-get context :module)))
            (should (eq 'navigation (plist-get context :occasion)))
            (should (eq 'markdown-table-cell (plist-get facts :role)))
            (should (eq 'cell (plist-get facts :markdown-table-presentation)))
            (should (= row (plist-get facts :markdown-table-row-number)))
            (should (= column (plist-get facts :markdown-table-column-number)))
            (should-not emacsvox-table-reader-mode)))))))

(ert-deftest emacsvox-markdown-native-table-edit-feedback ()
  "Match row and column edits to the actual destination, including a separator."
  (dolist (spec '(("Red" "C-c S-<up>" delete-row "Row deleted" "Yellow" delete-object 3 2)
                  ("Red" "C-c S-<down>" insert-row "Row inserted" "No value" open-object 3 1)
                  ("Red" "C-c S-<left>" delete-column "Column deleted" "Apple" delete-object 3 1)
                  ("Red" "C-c S-<right>" insert-column "Column inserted" "No value" open-object 3 2)
                  ("Apple" "C-c <up>" move-row nil "Apple" button 2 1)
                  ("Apple" markdown-table-move-row-down move-row nil "Apple" button 4 1)
                  ("Red" "C-c <left>" move-column nil "Red" button 3 1)
                  ("Red" markdown-table-move-column-right move-column nil "Red" button 3 3)
                  ("Yellow" "RET" insert-row "Row inserted" "No value" open-object 5 2)
                  ("One" "TAB" insert-row "Row inserted" "No value" open-object 5 1)
                  ("Fruit" "C-c S-<up>" delete-row "Row deleted" "Table separator" delete-object nil nil)))
    (with-temp-buffer
      (insert "| Fruit  | Colour | Count |\n|--------|--------|-------|\n"
              "| Pear   | Green  | 3     |\n| Apple  | Red    | 2     |\n"
              "| Banana | Yellow | One   |\n")
      (markdown-mode)
      (goto-char (point-min))
      (search-forward (car spec))
      (goto-char (match-beginning 0))
      (let ((emacsvox-table-reader-mode-preferences nil)
            (emacsvox-table-reader-titles '(column))
            (emacsvox-table-reader-empty-cell-phrase "No value")
            (kill-ring nil) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil))
        (pcase-let* ((`(,_ ,key ,action ,label ,word ,cue ,row ,col) spec)
                     (cmd (if (stringp key) (key-binding (kbd key)) key))
                     (`(,wire ,plans ,history ,_) (emacsvox-markdown-test--command cmd))
                     (plan (car plans)))
          (ert-info ((format "Command %s" key))
            (should (length= plans 1))
            (should (string-search (format "/%s." cue) wire))
            (should-not (string-search "/large-movement." wire))
            (should (string-search word wire))
            (when label
              (should (< (string-search label wire) (string-search word wire))))
            (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
              (should (eq 'edit (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
              (should (memq 'object-changed (plist-get facts :events)))
              (should (eq action (plist-get facts :markdown-table-action)))
              (should (string-search (format ":markdown-table-action %s" action) history))
              (should (eq row (plist-get facts :markdown-table-row-number)))
              (should (eq col (plist-get facts :markdown-table-column-number)))
              (if row
                  (progn
                    (should (eq 'markdown-table-cell (plist-get facts :role)))
                    (should (= (1+ row) (line-number-at-pos)))
                    (should (= col (markdown-table-get-column))))
                (should (eq 'markdown-separator (plist-get facts :role)))
                (should (markdown-table-hline-at-point-p))))))))))

(ert-deftest emacsvox-markdown-native-table-edit-rules ()
  "A rule can replace just the automatic row insertion cue and words."
  (with-temp-buffer
    (insert "| Place | Fruit |\n|---|---|\n| Here | Pear |\n")
    (markdown-mode)
    (goto-char (point-min))
    (search-forward "Here")
    (let ((emacsvox-table-reader-titles '(column))
          (emacsvox-table-reader-mode-preferences nil)
          (emacsvox-aural-session-rules
           '((:id change-table-row
              :match (:module markdown :occasion edit :markdown-table-action insert-row)
              :render (:before (:replace ((:id table-scroll :kind cue :cue scroll)
                                          (:id table-name :kind speech :text "Fresh row"))))))))
      (let ((wire (car (emacsvox-markdown-test--command 'markdown-cycle))))
        (should (string-search "Pear" wire))
        (should-not (string-search "Fresh row" wire)))
      (let ((wire (car (emacsvox-markdown-test--command 'markdown-cycle))))
        (should (string-search "/scroll." wire))
        (should (string-search "Fresh row" wire))
        (should (string-search "Place" wire))
        (should-not (string-match-p "Row inserted\\|/open-object\\." wire))))))

(ert-deftest emacsvox-markdown-native-table-quiet-and-refused-edits ()
  "A programmatic edit and a failed move cannot give a success confirmation."
  (with-temp-buffer
    (insert "| Fruit | Colour |\n|---|---|\n| Pear | Green |\n")
    (markdown-mode)
    (goto-char (point-min))
    (search-forward "Pear")
    (let (submissions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest args) (push args submissions)))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest args) (push args submissions))))
        (should-error (call-interactively (key-binding (kbd "C-c <left>"))) :type 'user-error)
        (markdown-table-forward-cell)
        (should (looking-at "Green"))
        (markdown-table-insert-row)
        (should (= 3 (line-number-at-pos)))
        (should-not submissions)))))

(ert-deftest emacsvox-markdown-native-table-at-line-edge ()
  "Return at the start of a table row is an ordinary newline edit."
  (with-temp-buffer
    (insert "| Fruit | Colour |\n|---|---|\n| Pear | Green |\n")
    (markdown-mode)
    (goto-char (point-min))
    (forward-line 2)
    (pcase-let* ((`(,wire ,plans ,_ ,_) (emacsvox-markdown-test--command 'markdown-enter-key))
                 (plan (car plans)))
      (should (looking-at "| Pear | Green |"))
      (should (eq 'edit (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
      (should-not (plist-get (emacsvox-aural-concrete-plan-facts plan) :markdown-table-action))
      (should-not (string-search "Row inserted" wire)))))

(ert-deftest emacsvox-markdown-table-row-starting-with-dash-is-still-data ()
  "Reading mode must not drop data after a missing first value."
  (with-temp-buffer
    (insert "| Name | City | Cost |\n|:-----|:----:|-----:|\n"
            "| - | London | 9 |\n| --- | Perth | 7 |\n")
    (markdown-mode)
    (font-lock-ensure)
    (dolist (emacsvox-markdown-reading-mode '(nil t))
      (dolist (word '("London" "Perth"))
        (goto-char (point-min))
        (search-forward word)
        (let* ((output (emacsvox-markdown-test--command 'emacsvox-speak-line))
               (facts (emacsvox-aural-concrete-plan-facts (caadr output))))
          (should (string-search word (car output)))
          (should (string-search word (nth 2 output)))
          (should (eq 'markdown-table-row (plist-get facts :role)))
          (should-not (plist-get facts :line-condition))
          (should-not (string-search "/item." (car output))))))
    (let ((emacsvox-markdown-reading-mode t))
      (goto-char (point-min))
      (forward-line 1)
      (let* ((output (emacsvox-markdown-test--command 'emacsvox-speak-line))
             (facts (emacsvox-aural-concrete-plan-facts (caadr output))))
        (should (eq 'markdown-separator (plist-get facts :role)))
        (should (eq 'separator (plist-get facts :line-condition)))))))

(ert-deftest emacsvox-markdown-literal-inline-code ()
  "Keep code punctuation when removing surrounding Markdown markup."
  (dolist (mode '(markdown-mode gfm-mode))
    (dolist (fixture '(("Set `server_ip_address` now" "server_ip_address")
                       ("Try `echo x | cat` here" "echo x" "pipe" "cat")
                       ("Try `C:\\Temp\\folder` here" "backslash Temp backslash folder")
                       ("Calculate `2 * 3 * 4` and **check**" "2 * 3 * 4" "check")
                       ("Try `x * y` and `x * z`" "x * y" "x * z")
                       ("Use ``a`b``" "a backquote b")
                       ("**Use `a_b_c` now.**" "a_b_c")
                       ("Choose [`a_b_c`](example)" "a_b_c" "link")
                       ("Try `[Docs](path)`" "left bracket" "Docs" "right bracket" "(path)")
                       ("Try `![Alt](file.jpg)`" "!" "left bracket" "Alt" "(file.jpg)")
                       ("Try `[^name]`" "left bracket" "^name" "right bracket")
                       ("Try `<a href>`" "less than" "a href" "greater than")
                       ("- [ ] Run `echo x | cat`" "unchecked" "echo x" "pipe" "cat")
                       ("[^one]: Run `echo x | cat`" "Footnote" "echo x" "pipe" "cat")))
      (ert-info ((format "%s, %s" mode (car fixture)))
        (with-temp-buffer
          (funcall mode)
          (insert (car fixture))
          (goto-char (point-min))
          (font-lock-ensure)
          (let* ((emacsvox-markdown-reading-mode t)
                 (tts-punctuation-mode 'all)
                 (output (emacsvox-markdown-test--command 'emacsvox-speak-line))
                 ;; Different voices can split the code across queue entries.
                 (words (mapconcat
                         (lambda (line)
                           (when (string-prefix-p "q {" line) (substring line 3 -2)))
                         (split-string (car output) "\n") "")))
            (dolist (word (cdr fixture))
              (should (string-search word words)))
            (should-not (string-search "**" words))
            (should-not (string-search (string #xfffc) words))
            (should (equal (buffer-string) (car fixture)))))))))

(ert-deftest emacsvox-markdown-literal-boundaries ()
  "Keep unmatched fences, literal object characters and neighbouring spans."
  (with-temp-buffer
    (markdown-mode)
    (let ((run (make-string 4096 ?`)))
      (should (equal (emacsvox-markdown--strip-markup (concat "Run " run))
                     (concat "Run " run))))
    (should (equal (emacsvox-markdown--strip-markup "A \ufffc, `x_y_z`,``a`b``.")
                   "A \ufffc, x_y_z,a`b."))
    (should (equal (emacsvox-markdown--strip-markup "``Start `a_b_c`")
                   "``Start a_b_c"))))

(ert-deftest emacsvox-markdown-literal-source-and-voice ()
  "Respect masks, muting and the source voice in a literal example."
  (with-temp-buffer
    (markdown-mode)
    (insert "Use `Public_a_PrivateWord_Muted_After` here")
    (goto-char (point-min))
    (font-lock-ensure)
    (setq-local voice-lock-mode t)
    (emacsvox-markdown-test--protect "PrivateWord" 'overlay)
    (search-forward "Muted")
    (put-text-property (- (point) 5) (point) 'personality 'inaudible)
    (let ((emacsvox-markdown-reading-mode t)
          (tts-punctuation-mode 'all)
          (finish (symbol-function 'emacsvox-aural--finish-concrete-plan))
          runs)
      (cl-letf (((symbol-function 'emacsvox-aural--finish-concrete-plan)
                 (lambda (plan text &rest arguments)
                   (push (cons text (emacsvox-aural-concrete-content-voice-request
                                     (emacsvox-aural-concrete-plan-content plan))) runs)
                   (apply finish plan text arguments))))
        (let ((output (emacsvox-markdown-test--command 'emacsvox-speak-line)))
          (emacsvox-markdown-test--check-mask output)
          (should (string-search "Public_a_" (car output)))
          (should-not (string-search "Muted" (car output)))
          (dolist (word '("Public_a_" "PrivateWord"))
            (should (cl-find-if (lambda (run)
                                  (and (eq 'monotone-extra (cdr run))
                                       (string-search word (car run))))
                                runs)))
          (should (eq 'inaudible (cdr (assoc "Muted" runs)))))))))

(ert-deftest emacsvox-markdown-literal-escape-outside-code ()
  "Keep escaped punctuation and backslashes in ordinary file names."
  (with-temp-buffer
    (markdown-mode)
    (insert "Use \\*stars\\* then C:\\Temp\\file")
    (let* ((emacsvox-markdown-reading-mode t)
           (tts-punctuation-mode 'all)
           (wire (car (emacsvox-markdown-test--command 'emacsvox-speak-line))))
      (should (string-search "*stars*" wire))
      (should (string-search "backslash Temp backslash file" wire)))))

(ert-deftest emacsvox-markdown-read-definitions-once ()
  "Read each definition once and reserve link arrival for actual jumps."
  (dolist (mode '(markdown-mode gfm-mode))
    (dolist (fixture '(("[^one]: My **note**" markdown-footnote "one" "note")
                       ("  [^two]: Second" markdown-footnote "two" "Second")
                       ("[^three]:" markdown-footnote "three" nil)
                       ("[Guide]: https://example.org/a_b_c" markdown-link "Guide" "a_b_c")
                       (" [Manual]: <path/to/book> \"Title\"" markdown-link "Manual" "path/to/book")))
      (ert-info ((format "%s, %S" mode fixture))
        (with-temp-buffer
          (funcall mode)
          (insert (car fixture) "\n")
          (goto-char (point-min))
          (font-lock-ensure)
          (let* ((emacsvox-markdown-reading-mode t)
                 (output (emacsvox-markdown-test--command 'emacsvox-speak-line))
                 (wire (car output))
                 (plans (cadr output)))
            (should plans)
            (should (= 1 (cl-count (nth 2 fixture)
                                   (split-string wire "[^[:alnum:]]+" t) :test #'equal)))
            (when (nth 3 fixture)
              (should (string-search (nth 3 fixture) wire)))
            (when (eq (cadr fixture) 'markdown-footnote)
              (should (= 1 (cl-count "footnote" (split-string (downcase wire) "[^a-z]+" t)
                                     :test #'equal))))
            (dolist (plan plans)
              (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                (should (eq (cadr fixture) (plist-get facts :role)))
                (should (equal '(focus-entered) (plist-get facts :events)))))))))))

(ert-deftest emacsvox-markdown-read-definition-preserves-source ()
  "Keep masks in labels and bodies through delivery, history and diagnostics."
  (dolist (fixture '("[^PrivateWord]: Public After"
                     "[^one]: Public **PrivateWord** After"
                     "[PrivateWord]: https://example.org/Public/After"
                     "[Public]: https://example.org/PrivateWord/After"))
    (dolist (kind '(property overlay))
      (ert-info ((format "%s, %s" fixture kind))
        (with-temp-buffer
          (markdown-mode)
          (insert fixture "\n")
          (goto-char (point-min))
          (font-lock-ensure)
          (emacsvox-markdown-test--protect "PrivateWord" kind)
          (let ((emacsvox-markdown-reading-mode t))
            (emacsvox-markdown-test--check-mask
             (emacsvox-markdown-test--command 'emacsvox-speak-line))))))))

(ert-deftest emacsvox-markdown-inline-footnote-starts-a-word ()
  "An inline footnote needs a word break even without punctuation."
  (with-temp-buffer
    (markdown-mode)
    (insert "Details[^1] and more [^two].")
    (let ((emacsvox-markdown-reading-mode t)
          (tts-punctuation-mode 'none))
      (let ((wire (car (emacsvox-markdown-test--command 'emacsvox-speak-line))))
        (should (string-search "Details footnote" wire))
        (should (string-search "more footnote" wire))))))

(ert-deftest emacsvox-markdown-structural-lines-submit-action-feedback ()
  "A Markdown table separator gives a tone without spelling the punctuation."
  (with-temp-buffer
    (markdown-mode)
    (insert "|---|---|")
    (let* ((emacsvox-markdown-reading-mode t)
           (output (emacsvox-markdown-test--command 'emacsvox-speak-line))
           (wire (car output))
           (plan (caadr output))
           (context (emacsvox-aural-concrete-plan-context plan))
           (facts (emacsvox-aural-concrete-plan-facts plan)))
      (should (string-match-p "^t [0-9]+" wire))
      (should-not (string-match-p "^q {" wire))
      (should (eq 'markdown (plist-get context :module)))
      (should (eq 'navigation (plist-get context :occasion)))
      (should (eq 'markdown-separator (plist-get facts :role)))
      (should (eq 'separator (plist-get facts :line-condition))))))

(ert-deftest emacsvox-markdown-structural-line-plans-are-audible ()
  "Table separators and link navigation have distinct cues."
  (dolist
      (case
       '(((:role markdown-separator :events (focus-entered)
           :markdown-navigation-kind line :line-condition separator)
          tone line-separator)
         ((:role markdown-link
           :events (markdown-link-navigated)
           :markdown-navigation-kind structural)
          cue button)))
    (pcase-let ((`(,facts ,kind ,value) case))
      (let* ((context
              '(:module markdown :mode markdown-mode
                :mode-lineage (markdown-mode text-mode)
                :occasion navigation :icons-enabled t))
             (plan (emacsvox-aural-resolve-active facts context))
             (action
              (cl-find
               kind (emacsvox-aural-render-plan-before plan)
               :key #'emacsvox-aural-action-kind)))
        (should action)
        (should
         (eq
          (if (eq kind 'tone)
              (emacsvox-aural-action-tone action)
            (emacsvox-aural-action-cue action))
          value))))))

(ert-deftest emacsvox-markdown-reading-mode-toggle-is-native ()
  "The user-facing reading-mode state is displayed and submitted once."
  (with-temp-buffer
    (let (submission)
      (cl-letf
          (((symbol-function 'emacsvox-markdown--submit-message)
            (lambda (&rest arguments)
              (setq submission arguments))))
        (emacsvox-markdown-reading-mode 1))
      (should emacsvox-markdown-reading-mode)
      (should
       (equal
        submission
        '("Markdown reading mode enabled"
          (:role markdown-content :events (state-changed)
           :markdown-reading-mode-state enabled)
          state-change))))))

(ert-deftest emacsvox-markdown-face-map-covers-current-interface ()
  "Every mapped Markdown face exists in the installed package."
  (dolist (entry emacsvox-markdown--face-voice-map)
    (should (facep (car entry)))))

(ert-deftest emacsvox-markdown-spoken-heading-uses-palette-level ()
  (with-temp-buffer
    (markdown-mode)
    (insert "###### Deep heading\n")
    (goto-char (point-min))
    (let* ((prepared (emacsvox-aural-prepare-text
                      (emacsvox-markdown--get-heading-info)
                      (emacsvox-markdown-facts-at-point 'markdown-heading-navigated 'structural)
                      '(:module markdown :occasion navigation)))
           (plan (emacsvox-aural-concrete-plan-at 0 prepared)))
      (should (eq 'heading-6 (emacsvox-aural-concrete-content-voice-request
                             (emacsvox-aural-concrete-plan-content plan)))))))

(ert-deftest emacsvox-markdown-link-label-uses-shared-link-voice ()
  (with-temp-buffer
    (markdown-mode)
    (insert "[Pump](https://example.org)")
    (font-lock-ensure)
    (goto-char 2)
    (dolist (prepared
             (list (emacsvox-aural-prepare-text
                    (emacsvox-aural-source-substring 2 6) nil '(:voice-lock-enabled t))
                   (emacsvox-aural-prepare-text
                    (emacsvox-markdown--link-text)
                    '(:role markdown-link :events (markdown-link-navigated))
                    '(:module markdown :occasion navigation))))
      (should (eq 'link (emacsvox-aural-concrete-content-voice-request
                         (emacsvox-aural-concrete-plan-content
                          (emacsvox-aural-concrete-plan-at 0 prepared))))))))

(ert-deftest emacsvox-markdown-command-classification-is-semantic ()
  "Navigation, editing, visibility, and code editing have distinct events."
  (should
   (equal
    (emacsvox-markdown--command-presentation 'markdown-forward-block)
    '(markdown-structure-navigated . navigation)))
  (should
   (equal
    (emacsvox-markdown--command-presentation 'markdown-insert-bold)
    '(object-changed . edit)))
  (should
   (equal
    (emacsvox-markdown--command-presentation 'markdown-indent-region)
    '(object-changed . edit)))
  (should
   (equal
    (emacsvox-markdown--command-presentation 'markdown-blockquote-region)
    '(object-changed . edit)))
  (should
   (equal
    (emacsvox-markdown--command-presentation 'markdown-edit-code-block)
    '(markdown-code-edit-opened . state-change))))

(ert-deftest emacsvox-markdown-cycle-classification-follows-context ()
  "Cycling reports table motion, heading visibility, or indentation accurately."
  (dolist
      (case
       '(("| a | b |" markdown-structure-navigated navigation)
         ("# heading" visibility-changed state-change)
         ("ordinary text" object-changed edit)))
    (with-temp-buffer
      (insert (car case))
      (should
       (equal
        (emacsvox-markdown--command-presentation 'markdown-cycle)
        (cons (cadr case) (caddr case))))))
  (with-temp-buffer
    (insert "ordinary text")
    (let ((current-prefix-arg '(4)))
      (should
       (equal
        (emacsvox-markdown--command-presentation 'markdown-cycle)
        '(visibility-changed . state-change))))))

(ert-deftest emacsvox-markdown-operation-feedback-names-the-result ()
  "Completed operations use a specific native message and lifecycle event."
  (with-temp-buffer
    (insert "content")
    (let ((ems--interactive-fn-name 'markdown-check-refs)
          submission)
      (cl-letf
          (((symbol-function 'emacsvox-markdown--submit-message)
            (lambda (&rest arguments)
              (setq submission arguments))))
        (emacsvox--advice-markdown-check-refs-after))
      (should
       (equal
        submission
        '("Markdown reference check complete"
          (:role markdown-content
           :events (markdown-operation-completed))
          notification))))))

(ert-deftest emacsvox-markdown-region-edits-are-not-task-completions ()
  "Indenting or blockquoting a region uses edit presentation."
  (dolist (target '(markdown-indent-region markdown-blockquote-region))
    (let ((ems--interactive-fn-name target)
          submission)
      (cl-letf
          (((symbol-function 'emacsvox-markdown--present-current-line)
            (lambda (&rest arguments)
              (setq submission arguments))))
        (funcall
         (intern (format "emacsvox--advice-%s-after" target))))
      (should
       (equal
        (plist-get (car submission) :events)
        '(object-changed)))
      (should (eq (cadr submission) 'edit)))))

(ert-deftest emacsvox-markdown-document-tree-delivers-indicators-and-labels ()
  "A tree and a code label can both have rules without sharing role fields."
  (dolist (mode '(markdown-mode gfm-mode))
    (dolist (reading '(nil t))
      (with-temp-buffer
        (funcall mode)
        (insert "```text\nMarket\n├── Fresh Pears\n└── Red Apples\n```\nAfter\n")
        (font-lock-ensure)
        (goto-char (point-min))
        (emacsvox-markdown-test--protect "Pears" 'overlay)
        (setq-local emacsvox-aural-buffer-rules
                    '((:id level :match (:role tree-indicator :event tree-level-changed
                                         :requires (tree-depth))
                       :render (:content (:speak nil)
                                :before (:replace ((:id level :kind speech
                                                    :text-template "Depth {tree-depth}")))))
                      (:id sample :match (:role markdown-code-block :markdown-language "text"
                                          :markdown-code-part body)
                       :render (:before ((:id sample :kind speech :text "Sample"))))))
        (let ((emacsvox-markdown-reading-mode reading) (tts-punctuation-mode 'none))
          (cl-flet ((step-line (direction)
                      (forward-line direction)
                      (emacsvox-markdown-test--command
                       (lambda ()
                         (interactive)
                         (let* ((this-command (if (> direction 0) 'next-line 'previous-line))
                                (last-command this-command))
                           (emacsvox-speak-line))))))
            (let ((wire (car (step-line 1))))
              (should (string-search "Tree" wire))
              (should (string-search "Market" wire)))
            (let* ((out (step-line 1))
                   (wire (car out))
                   (facts (mapcar #'emacsvox-aural-concrete-plan-facts (cadr out))))
              (should (< (string-search "Depth 1" wire) (string-search "Sample" wire)
                         (string-search "Fresh" wire)))
              (emacsvox-test--check-live-only out "Pears")
              (should (eq (plist-get (car facts) :role) 'tree-indicator))
              (should-not (plist-get (car facts) :markdown-code-part))
              (should (eq (plist-get (cadr facts) :markdown-code-part) 'body)))
            (let ((wire (car (step-line 1))))
              (should (string-search "Apples" wire))
              (should-not (string-search "Depth" wire)))
            (let ((wire (car (step-line 1))))
              (should (string-search "End of tree" wire))
              (should (string-search "/close-object." wire))
              (should (eq reading (not (null (string-search "End of code block" wire))))))
            (let ((wire (car (step-line 1))))
              (should (string-search "After" wire))
              (should-not (string-search "End of tree" wire)))
            (step-line -1)
            (let ((wire (car (step-line -1))))
              (should (string-search "Tree" wire))
              (should (string-search "Depth 1" wire)))
            (step-line -1)
            (step-line -1)
            (let ((wire (car (step-line -1))))
              (should (string-search "End of tree" wire))
              (should (string-search "/open-object." wire)))))))))

(ert-deftest emacsvox-markdown-document-tree-fences ()
  (dolist (reading '(nil t))
    (dolist (case '(("```text" "```" t) ("~~~plaintext" "~~~" t)
                    ("```" "```" t) ("```python" "```" nil) ("```text" "" nil)))
      (with-temp-buffer
        (markdown-mode)
        (insert (car case) "\nRoot\n|-- One\n`-- Two\n" (cadr case))
        (goto-char (point-min))
        (forward-line 1)
        (let ((emacsvox-markdown-reading-mode reading)
              (this-command 'next-line) (last-command 'next-line)
              spoken)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest _) (push content spoken))))
            (dotimes (_ 3) (emacsvox-speak-line) (forward-line 1)))
          (if (nth 2 case)
              (should (equal (nreverse spoken) '("Tree. Root" "Level 1. One" "Two")))
            (should-not (seq-some (lambda (s) (string-prefix-p "Tree." s)) spoken))))))))

(defun emacsvox-markdown-test--export (check)
  "Run CHECK on a private Markdown document and its HTML destination."
  (let* ((directory (make-temp-file "emacsvox-markdown-" t))
         (input (expand-file-name "story.md" directory))
         (output (expand-file-name "story.html" directory))
         (auto-save-default nil)
         (make-backup-files nil)
         (markdown-export-kill-buffer t)
         (markdown-before-export-hook nil)
         (markdown-after-export-hook nil)
         (markdown-command-needs-filename nil)
         (markdown-command (lambda (_beg _end buffer)
                             (with-current-buffer buffer (insert "<p>Fruit</p>")))))
    (unwind-protect
        (save-window-excursion
          (with-temp-file input (insert "# Fruit\n"))
          (with-temp-file output (insert "Original\n"))
          (switch-to-buffer (find-file-noselect input))
          (unless (derived-mode-p 'markdown-mode) (markdown-mode))
          (funcall check output (find-file-noselect output)))
      (dolist (file (list input output))
        (when-let* ((buffer (find-buffer-visiting file)))
          (with-current-buffer buffer
            (set-buffer-modified-p nil)
            (kill-buffer buffer))))
      (delete-directory directory t))))

(ert-deftest emacsvox-markdown-export-preserves-buffer-and-file ()
  "An export cannot overwrite edits before or during conversion."
  (dolist (case '(draft stale converter edit))
    (emacsvox-markdown-test--export
     (lambda (file target)
       (let ((mark (with-current-buffer target (make-overlay 1 5)))
             (invoked nil))
         (overlay-put mark 'secret t)
         (pcase case
           ('draft (with-current-buffer target (goto-char (point-max)) (insert "Draft")))
           ('stale
            (let ((time (file-attribute-modification-time (file-attributes file))))
              (with-temp-file file (insert "External\n"))
              (set-file-times file time))))
         (let ((markdown-command
                (lambda (_beg _end buffer)
                  (setq invoked t)
                  (with-current-buffer buffer (insert "Partial"))
                  (pcase case
                    ('converter (user-error "Conversion failed"))
                    ('edit (with-current-buffer target (goto-char (point-max)) (insert "Draft")))))))
           (should-error (call-interactively #'markdown-export) :type 'user-error))
         (should (eq invoked (and (memq case '(converter edit)) t)))
         (should (buffer-live-p target))
         (should (equal '(1 5) (list (overlay-start mark) (overlay-end mark))))
         (with-current-buffer target
           (if (memq case '(draft edit))
               (should (equal (buffer-string) "Original\nDraft"))
             (should-not (buffer-modified-p))
             (should (equal (buffer-string) "Original\n"))))
         (with-temp-buffer
           (insert-file-contents file)
           (should (equal (buffer-string)
                          (if (eq case 'stale) "External\n" "Original\n")))))))))

(ert-deftest emacsvox-markdown-export-announces-only-a-saved-file ()
  "Report a successful save once and stay quiet in a scratch buffer."
  (with-temp-buffer
    (markdown-mode)
    (should-not (cadr (emacsvox-markdown-test--command 'markdown-export))))
  (emacsvox-markdown-test--export
   (lambda (file target)
     (let ((output (emacsvox-markdown-test--command 'markdown-export)))
       (should (string-search "Markdown export complete" (car output)))
       (should (= 1 (length (cadr output)))))
     (should-not (buffer-live-p target))
     (with-temp-buffer
       (insert-file-contents file)
       (should (search-forward "<title>story.html</title>" nil t))
       (should (search-forward "<p>Fruit</p>" nil t))))))

(ert-deftest emacsvox-markdown-export-failed-preview-preserves-html ()
  "Closing a failed preview must not remove a pre-existing file."
  (emacsvox-markdown-test--export
   (lambda (file target)
     (let ((markdown-live-preview-delete-export 'delete-on-destroy)
           (markdown-command (lambda (&rest _) (user-error "Conversion failed"))))
       (should-error (markdown-live-preview-export) :type 'user-error)
       (markdown-live-preview-remove)
       (should-not (directory-files (file-name-directory file) nil
                                    "\\`\\.markdown-preview-"))
       (should (buffer-live-p target))
       (should-not (buffer-modified-p target))
       (with-temp-buffer
         (insert-file-contents file)
         (should (equal "Original\n" (buffer-string))))))))

(ert-deftest emacsvox-markdown-export-changed-preview-survives-refresh-and-close ()
  "A later edit of the preview file takes priority over automatic refresh."
  (emacsvox-markdown-test--export
   (lambda (_file _target)
     (let ((markdown-live-preview-delete-export 'delete-on-destroy)
           (markdown-live-preview-window-function
            (lambda (_file) (generate-new-buffer " *Preview*"))))
       (unwind-protect
           (progn
             (markdown-live-preview-export)
             (let ((preview (markdown-live-preview-get-filename)))
               (with-temp-file preview (insert "Another editor\n"))
               (should-error (markdown-live-preview-export) :type 'user-error)
               (markdown-live-preview-remove)
               (with-temp-buffer
                 (insert-file-contents preview)
                 (should (equal (buffer-string) "Another editor\n")))))
         (when (buffer-live-p markdown-live-preview-buffer)
           (kill-buffer markdown-live-preview-buffer)))))))

(ert-deftest emacsvox-markdown-copy-html-uses-the-converted-text ()
  "Speech marks survive conversion, copying, yanking and subsequent review."
  (dolist (case '(paragraph markup escaped))
    (save-window-excursion
      (with-temp-buffer
        (markdown-mode)
        (switch-to-buffer (current-buffer))
        (let* ((word (if (eq case 'escaped) "Pear&Apple" "PrivateWord"))
               (value (if (eq case 'escaped) "Pear&amp;Apple" word))
               (html (format "<p>Public %s Mute After</p>" value))
               (markdown-command-needs-filename nil)
               (markdown-command
                (lambda (_from _to buffer) (with-current-buffer buffer (insert html))))
               (markdown-output-buffer-name (generate-new-buffer-name " *HTML*"))
               (kill-ring nil) (kill-ring-yank-pointer nil)
               (interprogram-cut-function nil) (interprogram-paste-function nil))
          (unwind-protect
              (progn
                (insert (if (eq case 'markup) "**Public** " "Public ") word " "
                        (propertize "Mute" 'personality 'inaudible) " After\n")
                (emacsvox-markdown-test--protect word 'overlay)
                (let ((out (emacsvox-markdown-test--command (key-binding (kbd "C-c C-c w")))))
                  (should (= (length (cadr out)) 1))
                  (should (string-search (format "Copied %d characters" (length html)) (car out)))
                  (should-not (string-search word (car out))))
                (should (equal html (car kill-ring)))
                (with-temp-buffer
                  (switch-to-buffer (current-buffer))
                  (setq-local voice-lock-mode t)
                  (let ((yank (emacsvox-markdown-test--command 'yank)))
                    (should (equal html (buffer-string)))
                    (goto-char (point-min))
                    (dolist (out (list yank (emacsvox-markdown-test--command 'emacsvox-speak-line)))
                      (emacsvox-test--check-live-only out (if (eq case 'escaped) "Apple" word))
                      (should-not (string-search "Mute" (car out)))
                      (should (string-search "After" (nth 2 out)))))))
            (when (get-buffer markdown-output-buffer-name)
              (kill-buffer markdown-output-buffer-name))))))))

(ert-deftest emacsvox-markdown-copy-html-reports-the-accepted-count ()
  "Respect a copy filter that replaces or refuses the HTML."
  (dolist (accepted '(nil "x"))
    (with-temp-buffer
      (markdown-mode)
      (insert "Story\n")
      (let ((markdown-command-needs-filename nil)
            (markdown-command
             (lambda (_from _to buffer) (with-current-buffer buffer (insert "<p>Story</p>"))))
            (markdown-output-buffer-name (generate-new-buffer-name " *HTML*"))
            (kill-ring '("Older")) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (kill-transform-function (lambda (_text) accepted)))
        (unwind-protect
            (let ((out (emacsvox-markdown-test--command 'markdown-kill-ring-save)))
              (should (equal (car kill-ring) (or accepted "Older")))
              (should (= 1 (length (cadr out))))
              (should (string-search (if accepted "Copied 1 character" "Nothing copied")
                                     (car out))))
          (when (get-buffer markdown-output-buffer-name)
            (kill-buffer markdown-output-buffer-name)))))))

(ert-deftest emacsvox-markdown-complete-reads-the-edited-heading ()
  "Announce the changed title once, keeping Markdown's final point."
  (dolist (command '(markdown-complete-buffer markdown-complete-region
                     markdown-complete-at-point markdown-complete))
    (dolist (heading '("#   Public PrivateWord Mute After"
                       "Public  PrivateWord Mute After\n---"))
      (with-temp-buffer
        (markdown-mode)
        (setq-local voice-lock-mode t)
        (let ((markdown-asymmetric-header nil) (transient-mark-mode t)
              (region (memq command '(markdown-complete-region markdown-complete))))
          (insert heading "\n\nUnrelated")
          (emacsvox-markdown-test--protect "PrivateWord" 'overlay)
          (goto-char (point-min))
          (search-forward "Mute")
          (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
          (goto-char 3)
          (when region (goto-char 1) (push-mark (point-max) t t))
          (let ((out (emacsvox-markdown-test--command command)))
            (should (= 1 (length (cadr out))))
            (should (string-search "complete" (car out)))
            (emacsvox-test--check-live-only out "PrivateWord")
            (should-not (string-search "Mute" (car out)))
            (should-not (string-search "Unrelated" (car out)))
            (when (or region (eq command 'markdown-complete-buffer))
              (ert-info ((format "%s with %s" command heading))
                (should (= (point) (point-max)))))))))))

(ert-deftest emacsvox-markdown-complete-does-not-claim-unchanged-text ()
  "A rule can be completed once.  A second pass has no edit to announce."
  (with-temp-buffer
    (markdown-mode)
    (let ((markdown-hr-strings '("--------")))
      (insert "Title\n\n----\n\nUnrelated")
      (let ((out (emacsvox-markdown-test--command 'markdown-complete-buffer)))
        (should (string-search "--------" (buffer-string)))
        (should (= 1 (length (cadr out))))
        (should-not (string-search "Unrelated" (car out))))
      (should-not (cadr (emacsvox-markdown-test--command 'markdown-complete-buffer)))
      (goto-char (point-min))
      (should-error (call-interactively #'markdown-complete-at-point) :type 'user-error))))

(ert-deftest emacsvox-markdown-cut-announces-the-size-of-an-actual-cut ()
  "Count removed characters once even when the saved text excludes markup."
  (dolist (entry '((markdown-kill-thing-at-point "Public **PrivateWord** After\n")
                   (markdown-kill-block "\n\nPrivateWord\n\nNext\n")
                   (markdown-kill-outline "# Title\n\nPrivateWord\n\n# Next\n")
                   (markdown-footnote-kill "Title[^1]\n\n[^1]: PrivateWord\n\nAfter\n")
                   (markdown-kill-thing-at-point "Title[^1]\n\n[^1]: PrivateWord\n\nAfter\n")))
    (with-temp-buffer
      (markdown-mode)
      (insert (cadr entry))
      (let ((kill-ring '("Previous")) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (original (buffer-size)))
        (goto-char (point-min))
        (search-forward "PrivateWord")
        (backward-char 3)
        (let* ((out (emacsvox-markdown-test--command (car entry)))
               (count (- original (buffer-size)))
               (facts (emacsvox-aural-concrete-plan-facts (car (cadr out)))))
          (should (> count 0))
          (should (string-search "PrivateWord" (car kill-ring)))
          (should (= 1 (length (cadr out))))
          (should (eq 'cut (plist-get facts :kill-ring-result)))
          (should (string-search (format "Cut %d characters" count) (car out)))
          (should (string-search "delete-object" (car out)))
          (should-not (string-search "large-movement" (car out)))
          (should-not (string-search "PrivateWord" (car out))))))))

(ert-deftest emacsvox-markdown-cut-region-keeps-the-deletion-cue ()
  "The usual region cut has no Markdown movement cue."
  (dolist (decline '(nil t))
    (with-temp-buffer
      (markdown-mode)
      (insert "Public After")
      (let ((kill-ring nil) (kill-ring-yank-pointer nil) (transient-mark-mode t)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (kill-transform-function (and decline (lambda (_) nil))))
        (goto-char (point-min))
        (push-mark 8 t t)
        (let ((out (emacsvox-markdown-test--command 'kill-region)))
          (should (equal (buffer-string) "After"))
          (should (eq (null kill-ring) decline))
          (should (= 1 (length (cadr out))))
          (should (string-search "delete-object" (car out)))
          (should-not (string-search "large-movement" (car out))))))))

(ert-deftest emacsvox-markdown-cut-preserves-a-failed-footnote ()
  "A missing or locked definition must not cost the reference in the text."
  (dolist (command '(markdown-footnote-kill markdown-kill-thing-at-point))
    (dolist (locked '(nil t))
      (with-temp-buffer
        (markdown-mode)
        (buffer-enable-undo)
        (insert "Public[^1] After\n")
        (when locked
          (insert "\n[^1]: Locked\n")
          (put-text-property (- (point-max) 7) (1- (point-max)) 'read-only t))
        (let ((kill-ring '("Previous")) (kill-ring-yank-pointer nil)
              (interprogram-cut-function nil) (interprogram-paste-function nil)
              (marker (make-overlay 7 11)) (original (buffer-string)))
          (overlay-put marker 'secret t)
          (overlay-put marker 'evaporate t)
          (goto-char 9)
          (set-buffer-modified-p nil)
          (should-error (call-interactively command)
                        :type (if locked 'text-read-only 'error))
          (should (= (point) 9))
          (should (equal (buffer-string) original))
          (should-not (buffer-modified-p))
          (should (equal '("Previous") kill-ring))
          (should (equal '(7 11) (list (overlay-start marker) (overlay-end marker))))
          (should (emacsvox-aural--marked-at-p 9))
          (delete-overlay marker)
          (should-not (emacsvox-aural--marked-at-p 9)))))))

(ert-deftest emacsvox-markdown-refused-cut-keeps-text-and-protection ()
  "A refused Markdown cut preserves point, private text and the old kill."
  (dolist (entry '((markdown-kill-thing-at-point "Public **PrivateWord** After\n")
                   (markdown-kill-thing-at-point "- PrivateWord\n- Next\n")
                   (markdown-kill-block "\n\nPrivateWord\n\nNext\n")
                   (markdown-kill-outline "# Title\n\nPrivateWord\n\n# Next\n")
                   (markdown-footnote-kill "Title[^1]\n\n[^1]: PrivateWord\n\nAfter\n")
                   (markdown-kill-thing-at-point "Title[^1]\n\n[^1]: PrivateWord\n\nAfter\n")))
    (ert-info ((format "%S" entry))
      (with-temp-buffer
        (markdown-mode)
        (buffer-enable-undo)
        (insert (cadr entry))
        (goto-char (point-min))
        (search-forward "PrivateWord")
        (let* ((marker (make-overlay (match-beginning 0) (match-end 0)))
               (start (overlay-start marker)) (end (overlay-end marker))
               (original (buffer-string)) (origin (- (point) 3))
               (kill-ring (list "Previous")) (kill-ring-yank-pointer kill-ring)
               (interprogram-cut-function nil) (interprogram-paste-function nil)
               (kill-transform-function (lambda (_text) nil)))
          (overlay-put marker 'secret t)
          (overlay-put marker 'evaporate t)
          (goto-char origin)
          (set-buffer-modified-p nil)
          (should-error (call-interactively (car entry)) :type 'user-error)
          (should (= (point) origin))
          (should (equal original (buffer-string)))
          (should-not (buffer-modified-p))
          (should (equal kill-ring '("Previous")))
          (should (eq kill-ring kill-ring-yank-pointer))
          (should (= (overlay-start marker) start))
          (should (= (overlay-end marker) end))
          (should (emacsvox-aural--marked-at-p origin))
          (delete-overlay marker)
          (should-not (emacsvox-aural--marked-at-p origin)))))))

(ert-deftest emacsvox-markdown-disposable-preview-leaves-the-normal-export-alone ()
  "Refresh and close a disposable preview without touching a sibling HTML file."
  (dolist (policy '(delete-on-destroy delete-on-export))
    (emacsvox-markdown-test--export
     (lambda (file target)
       (let* ((markdown-live-preview-delete-export policy)
              (make-backup-files t) (backup-directory-alist nil)
              (files nil)
              (markdown-live-preview-window-function
               (lambda (name)
                 (push name files)
                 (should (file-exists-p name))
                 (or markdown-live-preview-buffer (generate-new-buffer " *Preview*")))))
         (with-current-buffer target (goto-char (point-max)) (insert "Draft\n"))
         (unwind-protect
             (progn
               (dotimes (_ 2)
                 (markdown-live-preview-export)
                 (should-not (equal file (car files)))
                 (should (equal (file-name-directory file) (file-name-directory (car files))))
                 (should (eq (file-exists-p (car files)) (eq policy 'delete-on-destroy))))
               (when (eq policy 'delete-on-destroy)
                 (should (equal (car files) (cadr files)))))
           (markdown-live-preview-remove))
         (should (buffer-live-p target))
         (with-current-buffer target
           (should (buffer-modified-p))
           (should (equal (buffer-string) "Original\nDraft\n")))
         (with-temp-buffer
           (insert-file-contents file)
           (should (equal "Original\n" (buffer-string))))
         (dolist (preview files)
           (should-not (file-exists-p preview))
           (should-not (file-exists-p (concat preview "~")))))))))

(ert-deftest emacsvox-markdown-disposable-preview-survives-explicit-export ()
  "Closing Live Preview cannot delete the separately saved export."
  (emacsvox-markdown-test--export
   (lambda (file _target)
     (let ((markdown-live-preview-delete-export 'delete-on-destroy)
           (markdown-live-preview-window-function
            (lambda (_file) (generate-new-buffer " *Preview*"))))
       (markdown-live-preview-export)
       (let ((preview (markdown-live-preview-get-filename)))
         (unwind-protect
             (progn
               (should-not (equal file preview))
               (should (equal file (markdown-export))))
           (markdown-live-preview-remove))
         (should (file-exists-p file))
         (should-not (file-exists-p preview)))))))

(ert-deftest emacsvox-markdown-preview-keeps-a-requested-export ()
  "A retained preview uses the normal filename and survives closing the view."
  (emacsvox-markdown-test--export
   (lambda (file _target)
     (let ((markdown-live-preview-delete-export nil)
           (markdown-live-preview-window-function
            (lambda (name)
              (should (equal name file))
              (generate-new-buffer " *Preview*"))))
       (unwind-protect (markdown-live-preview-export)
         (markdown-live-preview-remove))
       (with-temp-buffer
         (insert-file-contents file)
         (should (search-forward "<p>Fruit</p>" nil t)))))))

(ert-deftest emacsvox-markdown-preview-preserves-a-viewer-edit ()
  "Leave a later version of the temporary file alone after displaying it."
  (emacsvox-markdown-test--export
   (lambda (_file _target)
     (let* ((markdown-live-preview-delete-export 'delete-on-export)
            (preview nil)
            (markdown-live-preview-window-function
             (lambda (name)
               (setq preview name)
               (with-temp-file name (insert "Viewer edits\n"))
               (generate-new-buffer " *Preview*"))))
       (unwind-protect (markdown-live-preview-export)
         (markdown-live-preview-remove))
       (with-temp-buffer
         (insert-file-contents preview)
         (should (equal (buffer-string) "Viewer edits\n")))))))

(ert-deftest emacsvox-markdown-export-keeps-source-speech-marks-on-save ()
  "Automatic source saves retain secret and muted spans through reinsertion."
  (dolist (evaporate '(nil t))
    (emacsvox-markdown-test--export
     (lambda (_file _target)
       (goto-char (point-max))
       (insert "Public PrivateWord Mute After\n")
       (let* ((line (progn (forward-line -1) (point)))
              (secret (make-overlay (+ line 7) (+ line 18)))
              (mute (make-overlay (+ line 19) (+ line 23)))
              (voice-lock-mode t)
              (source buffer-file-name)
              (before (buffer-substring-no-properties (point-min) (point-max)))
              saved)
         (overlay-put secret 'secret t)
         (overlay-put mute 'personality 'inaudible)
         (when evaporate
           (overlay-put secret 'evaporate t)
           (overlay-put mute 'evaporate t))
         (add-hook 'before-save-hook
                   (lambda () (setq saved (overlay-end secret))) nil t)
         (markdown-export)
         (should-not (buffer-modified-p))
         (should (equal before (with-temp-buffer
                                 (insert-file-contents source)
                                 (buffer-string))))
         (should (equal saved (+ line 18)))
         (should (= (point) line))
         (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
           (emacsvox-markdown-test--check-mask out)
           (should-not (string-search "Mute" (car out))))
         (delete-overlay secret)
         (delete-overlay mute)
         (should-not (emacsvox-aural--word-protection (+ line 7) (+ line 18))))))))

(ert-deftest emacsvox-markdown-export-saves-the-complete-narrowed-source ()
  "Convert the visible part of a draft and save the complete document."
  (dolist (case '(buffer filename clean fail))
    (emacsvox-markdown-test--export
     (lambda (file _target)
       (erase-buffer)
       (insert "Before\nFruit\nAfter\n")
       (save-buffer)
       (let* ((source buffer-file-name)
              (mark (make-overlay 14 19))
              (markdown-command-needs-filename (memq case '(filename clean fail)))
              (seen nil)
              (markdown-before-export-hook
               (list (lambda () (setq seen (buffer-substring-no-properties
                                            (point-min) (point-max))))))
              (copy nil)
              (markdown-command
               (lambda (beg end output &optional input-file)
                 (let ((text (if input-file
                                 (with-temp-buffer
                                   (setq copy input-file)
                                   (insert-file-contents input-file)
                                   (buffer-string))
                               (buffer-substring-no-properties beg end))))
                   (with-current-buffer output (insert "<p>" text "</p>"))
                   (when (eq case 'fail) (user-error "No conversion"))))))
         (overlay-put mark 'secret t)
         (narrow-to-region 8 14)
         (goto-char 13)
         (unless (eq case 'clean) (insert " salad"))
         (let* ((here (point))
                (visible (buffer-substring-no-properties (point-min) (point-max)))
                (whole (concat "Before\n" visible "After\n")))
           (if (eq case 'fail)
               (should-error (markdown-export) :type 'user-error)
             (markdown-export))
           (should (equal seen visible))
           (should (equal (buffer-string) visible))
           (should (= (point) here))
           (should (eq (buffer-modified-p) (eq case 'fail)))
           (save-restriction
             (widen)
             (should (equal (buffer-string) whole))
             (should (equal (buffer-substring (overlay-start mark) (overlay-end mark)) "After")))
           (with-temp-buffer
             (insert-file-contents source)
             (should (equal (buffer-string)
                            (if (eq case 'fail) "Before\nFruit\nAfter\n" whole))))
           (with-temp-buffer
             (insert-file-contents file)
             (if (eq case 'fail)
                 (should (equal (buffer-string) "Original\n"))
               (should (string-search (concat "<p>" visible "</p>") (buffer-string)))
               (should-not (string-match-p "Before\\|After" (buffer-string)))))
           (when markdown-command-needs-filename
             (should copy)
             (should-not (file-exists-p copy)))))))))

(ert-deftest emacsvox-markdown-export-follows-source-save-hooks ()
  "Track a narrowed draft through changes and failures during the source save."
  (dolist (refuse '(nil t))
    (emacsvox-markdown-test--export
     (lambda (_file _target)
       (goto-char (point-max))
       (insert "Section\nAfter\n")
       (narrow-to-region 9 17)
       (goto-char 12)
       (if refuse
           (add-hook 'write-contents-functions (lambda () (user-error "No save")) nil t)
         (add-hook 'before-save-hook (lambda () (goto-char (point-min)) (insert "Title\n")) nil t))
       (if refuse
           (should-error (markdown-export) :type 'user-error)
         (markdown-export))
       (should (equal (buffer-string) "Section\n"))
       (should (= (- (point) (point-min)) 3))
       (should (eq (buffer-modified-p) refuse))
       (widen)
       (should (equal (buffer-string)
                      (concat (unless refuse "Title\n") "# Fruit\nSection\nAfter\n")))))))

(provide 'emacsvox-markdown-tests)
;;; emacsvox-markdown-tests.el ends here
