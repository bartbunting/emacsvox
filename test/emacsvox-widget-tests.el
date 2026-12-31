;;; emacsvox-widget-tests.el --- Widget advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Widget advice.

;;; Code:

(require 'ert)
(require 'wid-edit)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-widget.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-widget-voice-selector-offers-generic-voices ()
  "Offer generic voices without selecting DECtalk as the speech engine."
  (with-temp-buffer
    (let* ((engine tts-program)
           (selector (emacsvox-widget-create-voice-selector))
           (choices (widget-get selector :args)))
      (should (member '(personality :value paul) choices))
      (should (member '(personality :value betty) choices))
      (should (equal tts-program engine)))))

(defconst emacsvox-test--widget-target-arglists
  '((widget-echo-help (pos))
    (widget-beginning-of-line (&optional n))
    (widget-end-of-line nil)
    (widget-forward (arg &optional suppress-echo))
    (widget-backward (arg &optional suppress-echo))
    (widget-kill-line nil)
    (widget-button-press (pos &optional event))
    (widget-convert-text
     (type from to &optional button-from button-to &rest args))
    (widget-setup nil))
  "Current Emacs 31 Widget targets and their native arguments.")

(defconst emacsvox-test--widget-motion-advice
  '((widget-echo-help
     :around emacsvox--advice-widget-echo-help-around)
    (widget-beginning-of-line
     :after emacsvox--advice-widget-beginning-of-line-after)
    (widget-end-of-line
     :around emacsvox--advice-widget-end-of-line-around)
    (widget-forward :around emacsvox--advice-widget-forward-around)
    (widget-backward :around emacsvox--advice-widget-backward-around)
    (widget-kill-line :around emacsvox--advice-widget-kill-line-around)
    (widget-setup :after emacsvox--advice-widget-setup-after))
  "Directly migrated Widget motion and setup advice.")

(ert-deftest emacsvox-widget-supported-target-contracts ()
  "Every advised Widget target accepts its version-specific native arguments."
  (dolist (entry emacsvox-test--widget-target-arglists)
    (pcase-let ((`(,target ,arguments) entry))
      (should (fboundp target))
      (should-not (or (get target 'obsolete)
                      (get target 'byte-obsolete-info)))
      (when (and (version< emacs-version "31")
                 (memq target '(widget-forward widget-backward)))
        (setq arguments '(arg)))
      ;; Emacs 30 loses the arglist on some advice wrappers.
      (should (equal (help-function-arglist
                      (advice--cd*r (symbol-function target)) t)
                     arguments)))))

(ert-deftest emacsvox-widget-motion-advice-is-directly-registered ()
  "Widget motion and setup advice uses native advice directly."
  (dolist (entry emacsvox-test--widget-motion-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-widget-echo-help-calls-original-once ()
  "Help echo calls once, suppresses its message, and preserves its result."
  (let ((calls 0)
        (pos (point))
        observed)
    (should
     (eq
      'echo-result
      (emacsvox--advice-widget-echo-help-around
       (lambda (pos)
         (cl-incf calls)
         (setq observed (list pos inhibit-message))
         'echo-result)
       pos)))
    (should (= calls 1))
    (should (equal observed (list pos t)))))

(ert-deftest emacsvox-widget-line-feedback-is-target-aware ()
  "An internal widget movement should not announce a destination."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'ignore))
      (cl-letf (((symbol-function 'emacsvox-speak--present-physical-line)
                 (lambda (&rest _) (ert-fail "Unrequested line reading"))))
        (should (eq 'moved (emacsvox--advice-widget-end-of-line-around
                            (lambda () 'moved))))))))

(ert-deftest emacsvox-widget-navigation-feedback-is-target-aware ()
  "Only matching interactive Widget navigation summarizes the new item."
  (let ((ems--interactive-fn-name 'widget-forward)
        events)
    (cl-letf (((symbol-function 'widget-at)
               (lambda (_pos) 'next-widget))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-widget--present)
               (lambda (widget cue) (push (list 'summary widget cue) events))))
      (emacsvox--advice-widget-backward-around #'ignore)
      (emacsvox--advice-widget-forward-around #'ignore))
    (should
     (equal
      (nreverse events)
      '((summary next-widget item))))))

(ert-deftest emacsvox-widget-kill-line-reports-only-actual-deletions ()
  "Exercise both the field and delegated line kills, including an empty kill."
  (dolist (case '(("Story" 1 nil "S" "tory")
                  ("Story" 5 nil "Story" nil)
                  ("Story\nLine" 1 nil "S\nLine" "tory")
                  ("Story" 2 t "St" "dot")))
    (pcase-let ((`(,value ,offset ,masked ,remaining ,expected) case))
      (with-temp-buffer
        (let* ((field (widget-create 'editable-field :secret (and masked ?*)
                                     :value value))
               (kill-ring (list "unrelated")) (kill-ring-yank-pointer kill-ring)
               (last-command nil)
               (interprogram-cut-function nil) (interprogram-paste-function nil)
               speech)
          (widget-setup)
          (goto-char (+ (widget-field-start field) offset))
          (cl-letf (((symbol-function 'tts--speak)
                     (lambda (text)
                       (should (eq emacsvox-aural-submission-module 'widget))
                       (push (list (substring-no-properties text)
                                   (plist-get emacsvox-aural-submission-facts
                                              :edit-operation)
                                   emacsvox-aural-submission-interruption-policy)
                             speech))))
            (call-interactively 'widget-kill-line))
          (should (equal (widget-value field) remaining))
          (should (equal speech
                         (cond
                          (masked '(("dot" nil none)))
                          (expected (list (list expected 'deletion 'lane)))))))))))

(ert-deftest emacsvox-widget-kill-line-is-quiet-programmatically ()
  "Programmatic field editing must leave speech alone."
  (with-temp-buffer
    (let ((field (widget-create 'editable-field :value "Example"))
          (interprogram-cut-function nil) (kill-ring nil))
      (widget-setup)
      (goto-char (widget-field-start field))
      (cl-letf (((symbol-function 'tts--speak)
                 (lambda (&rest _) (ert-fail "Unexpected field announcement"))))
        (widget-kill-line))
      (should (equal (widget-value field) "")))))

(defvar custom-field-keymap)

(ert-deftest emacsvox-widget-setup-includes-the-custom-field-map ()
  "Customize can copy the field map before the first widget is set up."
  (require 'cus-edit)
  (let ((map (copy-keymap custom-field-keymap)))
    (define-key map (kbd "C-e") #'widget-end-of-line)
    (cl-progv '(custom-field-keymap) (list map)
      (with-temp-buffer
        (use-local-map widget-keymap)
        (let ((field (widget-create 'editable-field :keymap map :value "Blue")))
          (widget-setup)
          (goto-char (widget-field-start field))
          (should (eq (key-binding (kbd "C-e C-e")) 'widget-end-of-line))
          (should (eq (key-binding (kbd "C-e l")) 'emacsvox-speak-line))
          (should (eq (key-binding (kbd "C-c C-c")) 'Custom-set))
          (should (eq (key-binding (kbd "C-x C-s")) 'Custom-save)))))))

(ert-deftest emacsvox-widget-setup-preserves-emacsvox-bindings ()
  "Widget setup restores Emacsvox bindings in both field keymaps."
  (let ((field-map (make-sparse-keymap))
        (text-map (make-sparse-keymap)))
    (cl-progv
        '(widget-field-keymap widget-text-keymap custom-field-keymap)
        (list field-map text-map nil)
      (emacsvox--advice-widget-setup-after))
    (dolist (map (list field-map text-map))
      (should (eq (lookup-key map emacsvox-prefix) 'emacsvox-keymap))
      (should
       (eq
        (lookup-key map (concat emacsvox-prefix emacsvox-prefix))
        'widget-end-of-line))
      (should
       (eq (lookup-key map "\350") 'emacsvox-widget-help))
      (should
       (eq
        (lookup-key map "\215")
        'emacsvox-widget-update-from-minibuffer)))))

(ert-deftest emacsvox-widget-setup-supports-multi-event-prefixes ()
  "Widget recovery keeps speech commands and offers a working fallback."
  (dolist (prefix '("C-c e" "<f12> <f11>"))
    (let ((emacsvox-prefix (kbd prefix))
          (emacsvox-keymap (copy-keymap emacsvox-keymap))
          (widget-field-keymap (make-sparse-keymap))
          (widget-text-keymap (make-sparse-keymap))
          (custom-field-keymap (make-sparse-keymap)))
      (cl-letf (((symbol-function 'emacsvox-keymap) emacsvox-keymap))
        (dotimes (_ 2) (emacsvox--advice-widget-setup-after))
        (dolist (map (list widget-field-keymap widget-text-keymap custom-field-keymap))
          (should (eq (lookup-key map (vconcat emacsvox-prefix "e"))
                      'widget-end-of-line))
          (should (eq (lookup-key map (vconcat emacsvox-prefix (kbd "C-c")))
                      'emacsvox-selective-display))
          (should (eq (lookup-key map (vconcat emacsvox-prefix "l"))
                      'emacsvox-speak-line))
          (when (equal prefix "<f12> <f11>")
            (should (eq (lookup-key map (kbd "<f12> <f11> <f12> <f11>"))
                        'widget-end-of-line))))))))

(ert-deftest emacsvox-widget-button-advice-is-directly-registered ()
  "Widget button advice uses native advice directly."
  (should
   (advice-member-p
    #'emacsvox--advice-widget-button-press-around
    'widget-button-press)))

(ert-deftest emacsvox-widget-button-press-calls-original-once ()
  "Ordinary button activation calls once, preserves args, and summarizes."
  (let ((calls 0)
        (button-position (point))
        events)
    (cl-letf (((symbol-function 'widget-at)
               (lambda (pos)
                 (when (= pos button-position) 'pressed-widget)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-widget--present)
               (lambda (widget cue) (push (list 'summary widget cue) events))))
      (should
       (eq
        'button-result
        (emacsvox--advice-widget-button-press-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push (list 'call arguments) events)
           'button-result)
         button-position 'mouse-event))))
    (should (= calls 1))
    (should
     (equal
      (nreverse events)
      `((call (,button-position mouse-event))
        (summary pressed-widget button))))))

(ert-deftest emacsvox-widget-button-movement-speaks-destination ()
  "Move to plain text with a previous message still in the echo area."
  (with-temp-buffer
    (use-local-map widget-keymap)
    (let* ((calls 0)
           (w (widget-create
               'push-button :tag "Visit"
               :action (lambda (&rest _)
                         (cl-incf calls)
                         (goto-char (point-max))
                         (beginning-of-line)
                         'moved))))
      (widget-insert "\nDestination")
      (widget-setup)
      (goto-char (1+ (widget-get w :from)))
      (let ((emacsvox-speak-messages nil)) (message "Old notice"))
      (pcase-let ((`(,wire ,plans ,history ,log)
                   (emacsvox-test--command-output 'widget-button-press)))
        (should (= 1 calls))
        (should (looking-at "Destination"))
        (should-not (widget-at))
        (dolist (text (list wire history log))
          (should-not (string-search "Old notice" text))
          (should (string-search "Destination" text)))
        (should (= 1 (length plans)))
        (let ((context (emacsvox-aural-concrete-plan-context (car plans))))
          (should (eq 'widget (plist-get context :module)))
          (should (eq 'navigation (plist-get context :occasion))))
        (should (< (string-search "/large-movement." wire)
                   (string-search "Destination" wire)))))))

(ert-deftest emacsvox-widget-buffer-changing-button-defers-to-destination ()
  "A new buffer owns its feedback without a stale widget summary or nil line."
  (let ((source (generate-new-buffer " *emacsvox-widget-source*"))
        (destination
         (generate-new-buffer " *emacsvox-widget-destination*"))
        (calls 0)
        events)
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) source)
          (with-current-buffer source
            (cl-letf
                (((symbol-function 'widget-at)
                  (lambda (_pos)
                    (and (eq (current-buffer) source) 'source-widget)))
                 ((symbol-function 'emacsvox-icon)
                  (lambda (icon) (push (list 'icon icon) events)))
                 ((symbol-function 'emacsvox-widget--present)
                  (lambda (widget cue) (push (list 'summary widget cue) events)))
                 ((symbol-function 'emacsvox-speak-line)
                  (lambda (&rest _) (push 'line events))))
              (should
               (eq
                (emacsvox--advice-widget-button-press-around
                 (lambda (&rest _)
                   (cl-incf calls)
                   (switch-to-buffer destination)
                   'opened)
                 1)
                'opened)))))
      (when (buffer-live-p source) (kill-buffer source))
      (when (buffer-live-p destination) (kill-buffer destination)))
    (should (= calls 1))
    (should-not events)))

(ert-deftest emacsvox-widget-button-without-widget-runs-quietly-once ()
  "Activation without a widget calls the original once without feedback."
  (let ((calls 0)
        events)
    (cl-letf (((symbol-function 'widget-at)
               (lambda (_pos) nil))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (should
       (eq
        'plain-result
        (emacsvox--advice-widget-button-press-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (push (list 'call arguments) events)
           'plain-result)
         4))))
    (should (= calls 1))
    (should (equal events '((call (4)))))))

(ert-deftest emacsvox-widget-button-eww-executor-replaces-original ()
  "EWW custom URL execution skips the original Widget action."
  (let ((major-mode 'eww-mode)
        (calls 0)
        events)
    (cl-progv
        '(emacsvox-we-url-executor)
        (list (lambda (&rest _)))
      (cl-letf (((symbol-function 'widget-at)
                 (lambda (_pos) 'link-widget))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'call-interactively)
                 (lambda (command)
                   (push (list 'execute command) events)
                   'executor-result)))
        (should-not
         (emacsvox--advice-widget-button-press-around
          (lambda (&rest _)
            (cl-incf calls)
            'original-result)
          5))))
    (should (= calls 0))
    (should
     (equal
      (nreverse events)
      '((icon button)
        (execute emacsvox-we-url-expand-and-execute))))))

(ert-deftest emacsvox-widget-convert-text-advice-is-directly-registered ()
  "Widget text conversion advice uses native advice directly."
  (should
   (advice-member-p
    #'emacsvox--advice-widget-convert-text-around
    'widget-convert-text)))

(ert-deftest emacsvox-widget-convert-text-preserves-personality-and-result ()
  "Text conversion calls once, restores personality, and returns its widget."
  (with-temp-buffer
    (insert "abcdef")
    (put-text-property 2 5 'personality 'original-personality)
    (let ((calls 0)
          received)
      (should
       (eq
        'converted-widget
        (emacsvox--advice-widget-convert-text-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (setq received arguments)
           (put-text-property 2 5 'personality 'replacement-personality)
           'converted-widget)
         'item 2 5 2 4 :tag "Value")))
      (should (= calls 1))
      (should
       (equal received '(item 2 5 2 4 :tag "Value")))
      (should
       (eq
        (get-text-property 2 'personality)
        'original-personality)))))

(ert-deftest emacsvox-widget-button-conversion-preserves-distinct-voices ()
  "Turning text into a button must not change its words or dirty the buffer."
  (with-temp-buffer
    (setq-local voice-lock-mode t)
    (insert (propertize "Blue" 'personality 'voice-animate)
            " " (propertize "Oranges" 'personality 'inaudible)
            " " (propertize "Jam" 'personality 'voice-lighten))
    (goto-char (point-min))
    (set-buffer-modified-p nil)
    (let ((button (widget-convert-button 'push-button (point-min) (point-max)
                                         :tag "Choose")))
      (widget-setup)
      (should (eq button (widget-at)))
      (let ((wire (car (emacsvox-test--command-output 'emacsvox-speak-line))))
        (should (string-search "Blue" wire))
        (should (string-search "Jam" wire))
        (should-not (string-search "Oranges" wire)))
      (should (equal '(voice-animate inaudible voice-lighten)
                     (mapcar (lambda (pos) (get-text-property pos 'personality))
                             '(1 6 14))))
      (should (eq (tts-get-voice-for-face 'widget-button)
                  (get-text-property 5 'personality)))
      (should-not (buffer-modified-p)))))

(ert-deftest emacsvox-widget-masked-field-and-parent-hide-values ()
  "Keep masked values out of navigation, messages and aggregate summaries."
  (with-temp-buffer
    (use-local-map widget-keymap)
    (let* ((secret "SyntheticTestValue")
           (parent (widget-create
                    '(group :tag "Account"
                            (editable-field :tag "Alias")
                            (editable-field :tag "Key" :secret ?*))
                    :value (list "Example" secret)))
           (alias (car (widget-get parent :children)))
           (key (cadr (widget-get parent :children)))
           speech messages)
      (widget-setup)
      (goto-char (widget-field-start alias))
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push text speech)))
                ((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (when fmt (push (apply #'format fmt args) messages)))))
        (call-interactively #'widget-forward)
        (should (eq (widget-at (point)) key))
        (call-interactively #'emacsvox-widget-summarize-parent)
        (call-interactively #'widget-end-of-line)
        (call-interactively #'widget-beginning-of-line)
        (call-interactively #'widget-backward))
      (should (equal (widget-value key) secret))
      (should-not (string-match-p secret (prin1-to-string (list speech messages))))
      (should (string-match-p "Key.*hidden" (nth 4 speech)))
      (should (string-match-p "Account.*hidden" (nth 3 speech)))
      (should (string-match-p "hidden" (nth 2 speech)))
      (should (string-match-p "hidden" (nth 1 speech)))
      (should (string-match-p "Example" (car speech)))
      (should (seq-some (lambda (msg) (string-match-p "start.*hidden" msg)) messages))
      (should (seq-some (lambda (msg) (string-match-p "end.*hidden" msg)) messages)))))

(ert-deftest emacsvox-widget-update-masked-field-privately ()
  "Use a password prompt and report the updated field without its value."
  (with-temp-buffer
    (let* ((buffer (current-buffer))
           (global-map (copy-keymap global-map))
           (field (widget-create 'editable-field :tag "Key" :secret ?*
                                 :value "OldSample"))
           (minibuffer-history nil)
           observed speech)
      (widget-setup)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push text speech)))
                ((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'emacsvox-test--edit-field)
                 (lambda ()
                   (interactive)
                   (goto-char (widget-field-start field))
                   (minibuffer-with-setup-hook
                       (lambda ()
                         (setq observed
                               (list (bound-and-true-p read-passwd-mode)
                                     (minibuffer-contents-no-properties))))
                     (call-interactively #'emacsvox-widget-update-from-minibuffer)))))
        (define-key global-map (kbd "C-c i") #'emacsvox-test--edit-field)
        (save-window-excursion
          (switch-to-buffer buffer)
          (execute-kbd-macro (kbd "C-c i N e w S a m p l e RET"))))
      (should (equal observed '(t "")))
      (should (equal (widget-value field) "NewSample"))
      (should-not (string-match-p "Sample" (prin1-to-string
                                            (list minibuffer-history speech))))
      (should (string-match-p "Key.*hidden" (car speech))))))

(ert-deftest emacsvox-widget-protected-span-stays-in-place ()
  "Speak the marked field.  Keep the group, messages and prompts protected."
  (dolist (kind '(text overlay paste))
    (ert-info ((format "Protection by %s" kind))
      (with-temp-buffer
        (use-local-map widget-keymap)
        (let* ((value "Before PrivateSample After")
               (parent (widget-create
                        '(group :tag "Form"
                                (editable-field :tag "Name")
                                (editable-field :tag "Note"))
                        :value (list "Example" value)))
               (name (car (widget-get parent :children)))
               (note (cadr (widget-get parent :children)))
               (emacsvox-speak-messages nil) speech messages)
          (widget-setup)
          (goto-char (widget-field-start note))
          (search-forward "PrivateSample")
          (let ((beg (match-beginning 0)) (end (point)))
            (pcase kind
              ('text (put-text-property beg end 'secret ?*))
              ('overlay (overlay-put (make-overlay beg end) 'secret ?*))
              ('paste (emacsvox--protect-yanked-range beg end t)))
            (goto-char (widget-field-start name))
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text speech)))
                      ((symbol-function 'emacsvox-icon) #'ignore)
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (when fmt (push (apply #'format fmt args) messages)))))
              (call-interactively #'widget-forward)
              (should (eq note (widget-at (point))))
              (call-interactively #'emacsvox-widget-summarize-parent)
              (call-interactively #'widget-end-of-line)
              (call-interactively #'widget-beginning-of-line)
              (call-interactively #'widget-backward))
            (should-not (string-match-p "PrivateSample" (prin1-to-string messages)))
            (should (string-match-p "Note.*PrivateSample" (nth 4 speech)))
            (should (string-match-p "Form.*hidden" (nth 3 speech)))
            (should (string-match-p "Before.*PrivateSample.*After" (nth 2 speech)))
            (should (string-match-p "Before.*PrivateSample.*After" (nth 1 speech)))
            (should (string-match-p "Example" (car speech)))
            (goto-char (widget-field-start note))
            (cl-letf (((symbol-function 'read-from-minibuffer)
                       (lambda (&rest _) (ert-fail "Opened an unprotected prompt"))))
              (should-error
               (call-interactively #'emacsvox-widget-update-from-minibuffer)
               :type 'user-error))
            (should (equal value (widget-value note)))
            (should (or (get-char-property beg 'secret)
                        (emacsvox-aural--password-at-p beg)))))))))

(require 'emacsvox-test-speech)

(ert-deftest emacsvox-widget-field-review-reads-visible-parts ()
  "Inspect a field with a marked word, a fold or a temporary display change."
  (dolist (kind '(secret overlay paste folded visible))
    (ert-info ((format "Field with %s" kind))
      (with-temp-buffer
        (use-local-map widget-keymap)
        (let* ((name (widget-create 'editable-field :tag "Name" :value "Pear"))
               (note (widget-create 'editable-field :tag "Note" :value "Blue Oranges Jam"))
               (buffer-invisibility-spec '(fold)))
          (widget-setup)
          (goto-char (widget-field-start note))
          (search-forward "Oranges")
          (let ((start (match-beginning 0)) (end (point))
                (inhibit-modification-hooks t))
            (pcase kind
              ('secret (put-text-property start end 'secret ?*))
              ('overlay (overlay-put (make-overlay start end) 'secret ?*))
              ('paste (emacsvox--protect-yanked-range start end t))
              ('folded (overlay-put (make-overlay start end) 'invisible 'fold))
              ('visible (put-text-property start end 'invisible 'other))))
          (goto-char (widget-field-start name))
          (dolist (cmd '(widget-forward emacsvox-widget-summarize-widget-under-point))
            (let* ((out (emacsvox-test--command-output cmd))
                   (wire (car out)))
              (should (eq note (widget-at (point))))
              (should (string-search "Blue" wire))
              (should (string-search "Jam" wire))
              (pcase kind
                ('visible (should (string-search "Oranges" wire)))
                ('folded (should-not (string-search "Oranges" (prin1-to-string out))))
                (_ (emacsvox-test--check-live-only out "Oranges")))))
          (should (equal "Blue Oranges Jam" (widget-value note))))))))

(ert-deftest emacsvox-widget-field-review-preserves-explicit-voices ()
  "Review text with its own emphasis and mute, even in a padded field."
  (with-temp-buffer
    (use-local-map widget-keymap)
    (setq-local voice-lock-mode t)
    (let ((w (widget-create 'editable-field :tag "Note" :size 30 :value "Blue Oranges Jam")))
      (widget-setup)
      (goto-char (widget-field-start w))
      (let ((inhibit-modification-hooks t))
        (search-forward "Blue")
        (put-text-property (match-beginning 0) (point) 'personality 'voice-animate)
        (search-forward "Oranges")
        (put-text-property (match-beginning 0) (point) 'personality 'inaudible))
      (pcase-let ((`(,wire ,_ ,history . ,_)
                   (emacsvox-test--command-output 'emacsvox-widget-summarize-widget-under-point)))
        (should (string-search "Blue" wire))
        (should (string-search "Jam" wire))
        (should-not (string-search "Oranges" wire))
        (should (cl-loop for rec in (read history)
                         thereis
                         (cl-loop for (plan text) in (emacsvox-aural-presentation-record-runs rec)
                                  thereis (and (stringp text) (string-search "Blue" text)
                                               (eq 'animate
                                                   (emacsvox-aural-concrete-content-voice-request
                                                    (emacsvox-aural-concrete-plan-content
                                                     plan)))))))))))

(ert-deftest emacsvox-widget-field-ends-redact-only-the-recorded-word ()
  "Read the visible field live and keep its marked word out of generated notices."
  (skip-unless (display-graphic-p))
  (with-temp-buffer
    (use-local-map widget-keymap)
    (let ((w (widget-create 'editable-field :tag "Note" :value "Blue Oranges Jam"))
          (emacsvox-speak-messages t))
      (widget-setup)
      (goto-char (widget-field-start w))
      (search-forward "Oranges")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret ?*)
      (dolist (cmd '(widget-end-of-line widget-beginning-of-line))
        (pcase-let ((`(,wire ,_ ,history ,log)
                     (emacsvox-test--command-output cmd)))
          (when (eq cmd 'widget-end-of-line)
            (should (= 1 (cl-count-if
                          (lambda (line) (string-search "/right." line))
                          (split-string wire "\n")))))
          (should (string-search "Oranges" wire))
          (dolist (output (list history log (current-message)))
            (should (string-search "Blue" output))
            (should (string-search "Jam" output))
            (should-not (string-search "Oranges" output)))))
      (let ((kill-ring nil) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil))
        (dolist (prefix '(nil (4)))
          (let ((wire (car (emacsvox-test--command-output
                            'emacsvox-speak-message-again prefix))))
            (dolist (copy (list wire (car kill-ring)))
              (should (string-search "Blue" copy))
              (should (string-search "Jam" copy))
              (should-not (string-search "Oranges" copy)))))))))

(ert-deftest emacsvox-widget-computed-help-keeps-marked-values-out-of-replay ()
  "Moving to a field can ask its help function for the unmasked value."
  (skip-unless (display-graphic-p))
  (dolist (kind '(password overlay))
    (with-temp-buffer
      (use-local-map widget-keymap)
      (let* ((message-log-max t)
             (kill-ring nil) (kill-ring-yank-pointer nil)
             (interprogram-cut-function nil) (interprogram-paste-function nil)
             (name (widget-create 'editable-field :value "Pear"))
             (calls 0)
             (note (widget-create
                    'editable-field :tag "Note"
                    :secret (and (eq kind 'password) ?*)
                    :value "Blue Oranges Jam"
                    :help-echo (lambda (w)
                                 (cl-incf calls)
                                 (format "Current value %s" (widget-value w))))))
        (widget-setup)
        (when (eq kind 'overlay)
          (goto-char (widget-field-start note))
          (search-forward "Oranges")
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
        (goto-char (widget-field-start name))
        (message "Public notice")
        (pcase-let ((`(,wire ,_ ,history ,log)
                     (emacsvox-test--command-output 'widget-forward)))
          (should (eq note (widget-at (point))))
          (should (= 1 calls))
          (if (eq kind 'password)
              (progn
                (should (string-search "hidden value" wire))
                (should-not (string-search "Oranges" wire)))
            (should (string-search "Oranges" wire)))
          (dolist (output (list history log))
            (should-not (string-search "Oranges" output))))
        (let ((wire (car (emacsvox-test--command-output 'emacsvox-speak-message-again))))
          (dolist (output (list wire (car kill-ring)))
            (should-not (string-search "Oranges" output))
            (should (string-search "Public notice" output))))
        (let* ((emacsvox-speak-messages t)
               (out (emacsvox-test--command-output (key-binding (kbd "M-h")))))
          (should (= 1 calls))
          (if (eq kind 'password)
              (progn
                (should (string-search "hidden value" (car out)))
                (should-not (string-search "Oranges" (prin1-to-string out))))
            (emacsvox-test--check-live-only out "Oranges"))
          (should-not (string-search "Oranges" (current-message))))
        (should (equal "Blue Oranges Jam" (widget-value note)))))))

(ert-deftest emacsvox-widget-tab-redacts-the-help-log-and-message-copy ()
  "Tab reads marked Help live without exposing it in Messages or the kill ring."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (computed '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (use-local-map widget-keymap)
        (let* ((message-log-max t)
               (kill-ring nil) (kill-ring-yank-pointer nil)
               (interprogram-cut-function nil) (interprogram-paste-function nil)
               (hint (concat "Combine " (propertize "Oranges" 'secret t) " 50%"))
               (calls 0)
               (first (widget-create 'editable-field :tag "Name" :value "Pear"))
               (note (widget-create 'editable-field :tag "Note" :value "Jam"
                                    :help-echo (if computed
                                                   (lambda (_) (cl-incf calls) hint)
                                                 hint))))
          (widget-setup)
          (dolist (enabled '(nil t))
            (setq-local emacsvox-speak-messages enabled)
            (dolist (command '(widget-forward widget-backward))
              (goto-char (widget-field-start first))
              (message "Previous notice")
              (setq calls 0)
              (let ((start (with-current-buffer "*Messages*" (point-max))))
                (emacsvox-test--check-live-only (emacsvox-test--command-output command)
                                                "Oranges")
                (should (eq note (widget-at)))
                (should (= calls (if computed 1 0)))
                (let ((logged (with-current-buffer "*Messages*"
                                (buffer-substring-no-properties start (point-max))))
                      (wire (car (emacsvox-test--command-output 'emacsvox-speak-message-again))))
                  (dolist (text (list logged wire (car kill-ring)))
                    (should (string-search "Combine" text))
                    (should (string-search "50%" text))
                    (should-not (string-search "Oranges" text))))))))))))

(ert-deftest emacsvox-widget-only-target-and-explicit-help ()
  "Give a single explanation when there is nowhere else to go."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (use-local-map widget-keymap)
      (widget-insert "Fruit\n")
      (let ((w (widget-create 'editable-field :tag "Colour" :value "Red"
                              :help-echo (concat "Mix " (propertize "Oranges" 'secret t)))))
        (widget-setup)
        (goto-char (1+ (widget-field-start w)))
        (dolist (enabled '(nil t))
          (setq-local emacsvox-speak-messages enabled)
          (dolist (cmd '(widget-forward widget-backward))
            (let* ((out (emacsvox-test--command-output cmd))
                   (wire (car out)))
              (should (eq (widget-at) w))
              (should (string-search "Only one field or button" wire))
              (should (string-search "Red" wire))
              (should-not (string-match-p "/item\\.\\|Only one tabable" wire))
              (emacsvox-test--check-live-only out "Oranges")))
          (dolist (key '("M-h" "M-p"))
            (dotimes (_ 2)
              (let* ((out (emacsvox-test--command-output (key-binding (kbd key))))
                     (wire (car out)))
                (if (equal key "M-p")
                    (should (string-search "has no parent" wire))
                  (should (string-search "Mix" wire))
                  (emacsvox-test--check-live-only out "Oranges")
                  (should-not (string-search "Oranges" (or (current-message) ""))))
                (should (eq enabled emacsvox-speak-messages))))))))))

(defvar emacsvox-test--widget-hints 0)

(defun emacsvox-test--widget-hint (_)
  "Return a changing widget hint, including a muted word and a recording mark."
  (concat (if (= (cl-incf emacsvox-test--widget-hints) 1) "First " "Repeated ")
          (propertize "Oranges" 'secret t) " " (propertize "Lemons" 'personality 'inaudible)))

(ert-deftest emacsvox-widget-movement-uses-the-original-help-answer ()
  "Both directions use the hint that Emacs already computed, even for a closure."
  (dolist (hint (list #'emacsvox-test--widget-hint
                      (lambda (w) (emacsvox-test--widget-hint w))))
    (with-temp-buffer
      (use-local-map widget-keymap)
      (setq-local voice-lock-mode t)
      (let ((emacsvox-speak-messages nil)
            (first (widget-create 'editable-field :tag "Size" :value "Small"))
            (middle (widget-create 'editable-field :tag "Colour" :value "Red" :help-echo hint))
            (last (widget-create 'editable-field :tag "Shape" :value "Round")))
        (widget-setup)
        (dolist (command '(widget-forward widget-backward))
          (goto-char (widget-field-start (if (eq command 'widget-forward) first last)))
          (let* ((emacsvox-test--widget-hints 0)
                 (out (emacsvox-test--command-output command))
                 (wire (car out)))
            (should (eq (widget-at) middle))
            (should (= 1 emacsvox-test--widget-hints))
            (should (string-search "Colour" wire))
            (should (string-search "First" wire))
            (should (string-search "Red" wire))
            (should-not (string-match-p "Lemons\\|Repeated" wire))
            (emacsvox-test--check-live-only out "Oranges")))))))

(ert-deftest emacsvox-widget-help-reads-literal-and-computed-descriptions ()
  "Use the widget Help key, including descriptions computed on demand."
  (skip-unless (display-graphic-p))
  (with-temp-buffer
    (use-local-map widget-keymap)
    (let ((emacsvox-speak-messages t)
          (rate (widget-create 'editable-field :tag "Rate" :value "5"
                               :help-echo "Amount as % of total"))
          (name (widget-create 'editable-field :tag "Pear" :value "Juice"
                               :help-echo (lambda (w) (concat "Use " (widget-get w :tag))))))
      (widget-create '(editable-list (integer :tag "Number")) :value '(1 2))
      (widget-setup)
      (goto-char (widget-field-start rate))
      (should (eq 'emacsvox-widget-help (key-binding (kbd "M-h"))))
      (should (string-search "total" (car (emacsvox-test--command-output
                                         (key-binding (kbd "M-h"))))))
      (should (equal "Amount as % of total" (current-message)))
      (goto-char (widget-field-start name))
      (should (string-search "Use Pear" (car (emacsvox-test--command-output
                                             (key-binding (kbd "M-h"))))))
      (widget-forward 1)
      (should (eq 'insert-button (widget-type (widget-at))))
      (dotimes (_ 2)
        (let* ((out (emacsvox-test--command-output 'emacsvox-widget-help))
               (context (emacsvox-aural-concrete-plan-context (car (last (cadr out))))))
          (should (string-search "Insert a new item" (car out)))
          (should (eq 'widget (plist-get context :module)))
          (should (eq 'inspection (plist-get context :occasion))))))))

(ert-deftest emacsvox-widget-help-keeps-original-text-and-voices ()
  "The default label and Help styles must leave marked words alone."
  (with-temp-buffer
    (use-local-map widget-keymap)
    (setq-local voice-lock-mode t)
    (let* ((help (concat "Use " (propertize "Oranges" 'personality 'inaudible)
                         " " (propertize "Jam" 'personality 'voice-lighten)))
           (original (copy-sequence help))
           (tag (concat "Blue " (propertize "Pears" 'personality 'inaudible)))
           (field (widget-create 'editable-field :tag tag :help-echo help :value "Green")))
      (widget-setup)
      (goto-char (widget-field-start field))
      (let ((wire (car (emacsvox-test--command-output
                        'emacsvox-widget-summarize-widget-under-point))))
        (should (string-search "Blue" wire))
        (should (string-search "Use" wire))
        (should (string-search "Jam" wire))
        (should-not (string-search "Pears" wire))
        (should-not (string-search "Oranges" wire)))
      (should (equal-including-properties original help))
      (let ((spoken (emacsvox-widget-help-echo field)))
        (should (eq 'voice-animate (get-text-property 0 'personality spoken)))
        (should (eq 'voice-lighten (get-text-property 12 'personality spoken)))))))

(ert-deftest emacsvox-widget-review-interprets-raw-prefixes ()
  "Compare numerical and raw prefix forms on a nested field."
  (with-temp-buffer
    (use-local-map widget-keymap)
    (let* ((first (widget-create
                   '(group :tag "Market"
                           (group :tag "Produce"
                                  (group :tag "Basket"
                                         (group :tag "Fruit" (editable-field :tag "Name")))))
                   :value '(((("Pears"))))))
           (field first)
           (cmd 'emacsvox-widget-summarize-widget-under-point))
      (widget-setup)
      (dotimes (_ 4) (setq field (car (widget-get field :children))))
      (goto-char (widget-field-start field))
      (dolist (prefix '(nil - -1 0 1))
        (let ((wire (car (emacsvox-test--command-output cmd prefix))))
          (should (string-search (if (eq prefix 1) "Fruit" "Name") wire))
          (should (string-search "Pears" wire))))
      (dolist (prefix '(4 (4)))
        (should (string-search "Market" (car (emacsvox-test--command-output cmd prefix)))))
      (should (eq field (widget-at))))))

(ert-deftest emacsvox-widget-browser-stops-at-the-leaf-and-on-exit ()
  "Follow real browser keys without replaying a field over its boundary."
  (skip-unless (display-graphic-p))
  (with-temp-buffer
    (use-local-map widget-keymap)
    (let ((emacsvox-speak-messages t)
          (group (widget-create '(group :tag "Fruit" (editable-field :tag "Name"))
                                :value '("Pears"))))
      (widget-setup)
      (goto-char (widget-field-start (car (widget-get group :children))))
      (let* ((unread-command-events (append (kbd "d u d . q") '(7)))
             (wire (car (emacsvox-test--command-output
                         'emacsvox-widget-browse-widget-interactively))))
        (should (string-match-p "Name\\(?:.\\|\n\\)*Leaf widget\\(?:.\\|\n\\)*Fruit" wire))
        (should (= 3 (1- (length (split-string wire "Name")))))
        (should (string-search "exiting widget browser" wire))))))

(ert-deftest emacsvox-widget-navigation-keeps-one-cue-and-the-field-identity ()
  "Tab and backtab give one interruptible reading of the field reached."
  (with-temp-buffer
    (use-local-map widget-keymap)
    (let* ((name (widget-create 'editable-field :tag "Fruit" :value "Pears"))
           (note (widget-create 'editable-field :tag "Note" :value "")))
      (widget-setup)
      (goto-char (widget-field-start name))
      (dolist (cmd '(widget-forward emacsvox-widget-summarize-widget-under-point
                     widget-backward))
        (pcase-let* ((`(,wire ,plans ,history ,_)
                      (emacsvox-test--command-output cmd))
                     (plan (car plans))
                     (context (emacsvox-aural-concrete-plan-context plan))
                     (facts (emacsvox-aural-concrete-plan-facts plan))
                     (review (eq cmd 'emacsvox-widget-summarize-widget-under-point))
                     (empty (not (eq cmd 'widget-backward)))
                     (label (if empty "Note" "Fruit")))
          (should (= 1 (length plans)))
          (should (eq (widget-at) (if empty note name)))
          (should (eq 'widget (plist-get context :module)))
          (should (eq 'field (plist-get facts :role)))
          (should (eq empty (and (memq 'empty (plist-get facts :states)) t)))
          (should (equal (list 'widget 'editable-field (point))
                         (emacsvox-aural-concrete-plan-object-id plan)))
          (should (string-search label history))
          (should (string-search label wire))
          (if review
              (progn
                (should (eq 'inspection (plist-get context :occasion)))
                (should-not (string-search "/item." wire))
                (should-not (memq 'focus-entered (plist-get facts :events))))
            (should (eq 'navigation (plist-get context :occasion)))
            (should (memq 'focus-entered (plist-get facts :events)))
            (should (= 1 (1- (length (split-string wire "/item\\.")))))
            (should (< (string-search "s\n" wire) (string-search "/item." wire)
                       (string-search label wire)))))))))

(ert-deftest emacsvox-widget-visibility-keeps-both-cues-before-the-label ()
  "Navigate to a disclosure button, then open it with Return."
  (with-temp-buffer
    (use-local-map widget-keymap)
    (let ((name (widget-create 'editable-field :tag "Fruit" :value "Pears"))
          (button (widget-create 'visibility :tag "Details" :value nil)))
      (widget-setup)
      (goto-char (widget-field-start name))
      (dolist (key '("TAB" "RET"))
        (pcase-let* ((`(,wire ,plans . ,_)
                      (emacsvox-test--command-output (key-binding (kbd key))))
                     (plan (car plans))
                     (facts (emacsvox-aural-concrete-plan-facts plan))
                     (open (equal key "RET")))
          (should (eq (widget-at) button))
          (should (eq open (widget-value button)))
          (should (eq 'button (plist-get facts :role)))
          (should (eq (if open 'expanded 'folded) (plist-get facts :visibility)))
          (should (memq (if open 'operation-completed 'focus-entered)
                        (plist-get facts :events)))
          (should (= 1 (length plans)))
          (should (< (string-search "s\n" wire)
                     (string-search (if open "/button." "/item.") wire)
                     (string-search (if open "/open-object." "/close-object.") wire)
                     (string-search "Details" wire))))))))

(ert-deftest emacsvox-widget-rapid-navigation-keeps-the-final-field ()
  "A zero count on plain text finds nothing.  Two reverse steps reach the first."
  (with-temp-buffer
    (use-local-map widget-keymap)
    (widget-insert "Fruit\n")
    (widget-create 'editable-field :tag "First" :value "Lime")
    (widget-create 'editable-field :tag "Second" :value "Orange")
    (let ((end (widget-create 'editable-field :tag "Third" :value "Pear")))
      (widget-setup)
      (goto-char (point-min))
      (let ((out (emacsvox-test--command-output 'widget-forward 0)))
        (should-not (widget-at))
        (should-not (cadr out))
        (should-not (string-search "/item." (car out))))
      (goto-char (widget-field-start end))
      (pcase-let ((`(,wire ,plans ,history . ,_)
                   (emacsvox-test--command-output 'widget-backward nil 2)))
        (should (= 1 (length plans)))
        (should (= 1 (1- (length (split-string wire "/item\\.")))))
        (dolist (text (list wire history))
          (should (string-search "Lime" text))
          (should-not (string-search "Orange" text)))))))

(ert-deftest emacsvox-widget-adjacent-fields-read-only-the-destination ()
  "A filled field and the next field can share an endpoint."
  (with-temp-buffer
    (use-local-map widget-keymap)
    (let ((first (widget-create 'editable-field :size 8 :value "Bluebell"))
          (password (widget-create 'editable-field :size 8 :secret ?* :value "Foxglove"))
          (blank (widget-create 'editable-field :size 8 :value "")))
      (widget-setup)
      (should (= (widget-field-end first) (widget-field-start password)))
      (dolist (field (list first password blank))
        (goto-char (+ 2 (widget-field-start field)))
        (let* ((out (emacsvox-test--command-output 'widget-end-of-line))
               (wire (car out)))
          (should (<= (widget-field-text-end field) (point) (widget-field-end field)))
          (should (= 1 (length (cadr out))))
          (should (string-search "/right." wire))
          (should-not (string-search "Foxglove" (prin1-to-string out)))
          (if (eq field first)
              (should (string-search "Bluebell" wire))
            (should-not (string-search "Bluebell" wire)))
          (if (eq field password)
              (should (string-search "hidden" wire))
            (should-not (string-search "hidden" wire))))))))

(ert-deftest emacsvox-widget-line-start-reads-only-the-current-row ()
  "Read the same row at each end even with automatic message speech off."
  (dolist (enabled '(nil t))
    (with-temp-buffer
      (use-local-map widget-keymap)
      (setq-local emacsvox-speak-messages enabled)
      (widget-insert "Note ")
      (let ((field (widget-create 'text :value "Melon\nGreen Oranges\nGrape")))
        (widget-setup)
        (goto-char (widget-field-start field))
        (search-forward "Oranges")
        (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'secret t)
        (dotimes (_ 2)
          (let* ((out (emacsvox-test--command-output 'widget-beginning-of-line))
                 (wire (car out)))
            (should (looking-at "Green"))
            (should (= 1 (length (cadr out))))
            (should (string-search "/select-object." wire))
            (should-not (string-match-p "Melon\\|Grape\\|Moved to" wire))
            (emacsvox-test--check-live-only out "Oranges")))))))

(ert-deftest emacsvox-widget-field-end-repeats-the-current-line ()
  "Keep the right cue and the text together on every field end."
  (dolist (emacsvox-speak-messages '(nil t))
    (with-temp-buffer
      (use-local-map widget-keymap)
      (let ((multi (widget-create 'text :tag "Note" :value "Melon\nGrape\nPear"))
            (single (progn
                      (widget-insert "Fruit ")
                      (widget-create 'editable-field :size 12 :value "Lime"))))
        (widget-setup)
        (dolist (field (list multi single))
          (goto-char (widget-field-start field))
          (when (eq field multi) (search-forward "Gra"))
          (dotimes (_ 2)
            (let* ((key (key-binding (kbd "C-e C-e")))
                   (out (emacsvox-test--command-output key))
                   (wire (car out)))
              (should (eq key 'widget-end-of-line))
              (if (eq field multi)
                  (should (looking-back "Grape" (pos-bol)))
                (should (<= (widget-field-text-end field) (point) (widget-field-end field))))
              (should (= 1 (cl-count-if
                            (lambda (line) (string-search "/right." line))
                            (split-string wire "\n"))))
              (should-not (string-match-p "/select-object\\.\\|/key\\.\\|Moved to" wire))
              (should (string-search (if (eq field multi) "Grape" "Lime") wire))
              (should-not (string-match-p "Melon\\|Pear\\|Fruit" wire)))))))))

(ert-deftest emacsvox-widget-buttons-and-links-follow-the-visible-label ()
  "Tab uses the displayed words and preserves their markings and voice."
  (dolist (type '(push-button link url-link file-link))
    (dolist (tag '(nil "Blue Oranges Jam"))
      (ert-info ((format "Type %s and tag %s" type tag))
        (with-temp-buffer
          (use-local-map widget-keymap)
          (setq-local voice-lock-mode t)
          (let* ((inhibit-read-only t)
                 (field (widget-create 'editable-field :value "First"))
                 (button (widget-create type :tag tag "Blue Oranges Jam")))
            (widget-setup)
            (goto-char (point-min))
            (search-forward "Oranges")
            (let* ((beg (match-beginning 0)) (end (match-end 0))
                   (mark (make-overlay beg end)))
              (overlay-put mark 'secret t)
              (dolist (kind '(ordinary muted folded replacement))
                (overlay-put mark 'invisible (eq kind 'folded))
                (overlay-put mark 'display (and (eq kind 'replacement) "Apples"))
                (put-text-property beg end 'personality (and (eq kind 'muted) 'inaudible))
                (goto-char (widget-field-start field))
                (let* ((out (emacsvox-test--command-output 'widget-forward))
                       (wire (car out)))
                  (should (eq button (widget-at)))
                  (should (= 1 (length (cadr out))))
                  (should (= 1 (1- (length (split-string wire "Blue")))))
                  (should (string-search "Jam" wire))
                  (if (eq kind 'ordinary)
                      (emacsvox-test--check-live-only out "Oranges")
                    (should-not (string-search "Oranges" (prin1-to-string out))))
                  (when (eq kind 'replacement)
                    (emacsvox-test--check-live-only out "Apples")))))))))))

(ert-deftest emacsvox-widget-link-keeps-a-distinct-destination ()
  "Preserve the file or URL alongside the displayed caption."
  (dolist (entry '((url-link "https://example.org/guide")
                   (file-link "guide.org")))
    (with-temp-buffer
      (use-local-map widget-keymap)
      (let* ((field (widget-create 'editable-field :value "Name"))
             (target (cadr entry))
             (button (widget-create (car entry) :tag "Open Guide" target)))
        (widget-setup)
        (goto-char (point-min))
        (search-forward "Guide")
        (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'secret t)
        (goto-char (widget-field-start field))
        (let ((out (emacsvox-test--command-output 'widget-forward)))
          (should (eq button (widget-at)))
          (should (string-search "Open" (car out)))
          (emacsvox-test--check-live-only out "Guide")
          (should (string-search target (car out)))
          (should (equal (widget-value button) target)))))))

(ert-deftest emacsvox-widget-label-uses-the-local-button-voice ()
  "Use the button face for plain words without overriding deliberate styles."
  (with-temp-buffer
    (setq-local voice-lock-mode t
                voice-setup-local-map (make-hash-table :test #'eq))
    (let ((w (widget-create 'editable-field :value "Green" :tag
                            (concat "Note " (propertize "quiet" 'personality 'inaudible)
                                    (propertize " loud" 'personality 'voice-lighten)))))
      (widget-setup)
      (goto-char (widget-field-start w))
      (puthash 'widget-button 'voice-animate voice-setup-local-map)
      (let ((label (emacsvox-widget-label w)))
        (should (eq (get-text-property 1 'personality label) 'voice-animate))
        (should (eq (get-text-property 6 'personality label) 'inaudible))
        (should (eq (get-text-property 13 'personality label) 'voice-lighten)))
      (puthash 'widget-button 'inaudible voice-setup-local-map)
      (let ((wire (car (emacsvox-test--command-output
                        'emacsvox-widget-summarize-widget-under-point))))
        (should (string-search "Green" wire))
        (should (string-search "loud" wire))
        (should-not (string-match-p "Note\\|quiet" wire))))))

(provide 'emacsvox-widget-tests)
;;; emacsvox-widget-tests.el ends here
