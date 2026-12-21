;;; emacsvox-vertico-tests.el --- Vertico advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'vertico)
(load (expand-file-name "../lisp/integrations/emacsvox-vertico.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)
(require 'emacsvox-advice)

;; Flyspell supplies this binding while reading a correction.
(defvar emacsvox-flyspell--suggestion-count)

(ert-deftest emacsvox-vertico-advice-is-current-and-direct ()
  "Current Vertico targets use native advice directly."
  (dolist (entry emacsvox-vertico--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-vertico-face-map-covers-current-interface ()
  "Every mapped Vertico face exists in the installed package."
  (dolist (entry emacsvox-vertico--face-map)
    (should (facep (car entry)))))

(ert-deftest emacsvox-vertico-insert-updates-input-once ()
  "Direct insertion is an input edit, not completion acceptance."
  (with-temp-buffer
    (let ((vertico--index 2)
          (vertico--total 3)
          (ems--interactive-fn-name 'vertico-insert)
          (calls 0)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq captured (cons content arguments)))))
        (should
         (eq
          'inserted
          (emacsvox--advice-vertico-insert-around
           (lambda ()
             (cl-incf calls)
             (insert
              (propertize "candidate" 'personality 'voice-lighten))
             'inserted)))))
      (should (= calls 1))
      (pcase-let* ((`(,content . ,arguments) captured)
                   (facts (plist-get arguments :facts))
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "candidate"))
        (should
         (eq (get-text-property 0 'personality content) 'voice-lighten))
        (should
         (equal (plist-get facts :events)
                '(completion-input-updated)))
        (should (equal (plist-get facts :states) '(selected)))
        (should (= (plist-get facts :completion-index) 2))
        (should (eq (plist-get arguments :occasion) 'state-change))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value
           actions)
          '(item)))))))

(ert-deftest emacsvox-vertico-insert-is-quiet-when-nested ()
  "Nested insertion during `vertico-exit' does not duplicate feedback."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'vertico-exit)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _) (push 'content events)))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest _) (push 'actions events))))
        (emacsvox--advice-vertico-insert-around
         (lambda () (insert "candidate"))))
      (should-not events)
      (should (eq ems--interactive-fn-name 'vertico-exit)))))

(ert-deftest emacsvox-vertico-insert-suppresses-follow-up-exhibit ()
  "Direct insertion and its post-command display update speak only once."
  (with-temp-buffer
    (let ((vertico--index 2)
          (vertico--base "")
          (vertico--total 3)
          (ems--interactive-fn-name 'vertico-insert)
          events)
      (setq-local
       emacsvox-vertico--prev-candidate "old"
       emacsvox-vertico--prev-index 1)
      (cl-letf
          (((symbol-function 'vertico--candidate)
            (lambda (&optional _) "candidate"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _) (push 'submission events))))
        (emacsvox--advice-vertico-insert-around
         (lambda () (insert "candidate")))
        (emacsvox-vertico--present-display))
      (should (equal events '(submission)))
      (should-not emacsvox-vertico--suppress-next-exhibit-p)
      (should
       (equal emacsvox-vertico--prev-candidate "candidate")))))

(ert-deftest emacsvox-vertico-history-recall-suppresses-follow-up-exhibit ()
  "Generic history feedback owns the following Vertico display update."
  (with-temp-buffer
    (insert "magit")
    (let ((vertico--input t)
          (vertico--index 0)
          (vertico--base "")
          (ems--interactive-fn-name 'previous-history-element)
          events)
      (setq-local
       emacsvox-vertico--prev-candidate "old"
       emacsvox-vertico--prev-index 1)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (content) (push (list 'history content) events)))
           ((symbol-function 'emacsvox-icon) #'ignore)
           ((symbol-function 'vertico--candidate)
            (lambda (&optional _) "magit"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _)
              (ert-fail "Vertico repeated generic history feedback"))))
        (emacsvox--advice-previous-history-element-after)
        (should emacsvox-vertico--suppress-next-exhibit-p)
        (emacsvox-vertico--present-display))
      (should (equal (nreverse events) '((history "magit"))))
      (should-not emacsvox-vertico--suppress-next-exhibit-p)
      (should (equal emacsvox-vertico--prev-candidate "magit"))
      (should (= emacsvox-vertico--prev-index 0)))))

(ert-deftest emacsvox-vertico-free-form-history-remains-spoken ()
  "Unselected Vertico history still receives generic history feedback."
  (with-temp-buffer
    (insert "printf free-form")
    (let ((vertico--input t)
          (vertico--index -1)
          (vertico--base "")
          (ems--interactive-fn-name 'previous-history-element)
          spoken)
      (setq-local
       emacsvox-vertico--prev-candidate "old"
       emacsvox-vertico--prev-index -1)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (content) (setq spoken content)))
           ((symbol-function 'emacsvox-icon) #'ignore)
           ((symbol-function 'vertico--candidate)
            (lambda (&optional _) "printf free-form"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _)
              (ert-fail "Unselected input produced Vertico speech"))))
        (emacsvox--advice-previous-history-element-after)
        (emacsvox-vertico--present-display))
      (should (equal spoken "printf free-form"))
      (should-not emacsvox-vertico--suppress-next-exhibit-p))))

(ert-deftest emacsvox-vertico-inactive-does-not-suppress-history-refresh ()
  "Loading Vertico alone does not mark generic history as its feedback."
  (with-temp-buffer
    (insert "history")
    (let ((vertico--input nil)
          (ems--interactive-fn-name 'previous-history-element)
          spoken)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (content) (setq spoken content)))
           ((symbol-function 'emacsvox-icon) #'ignore))
        (emacsvox--advice-previous-history-element-after))
      (should (equal spoken "history"))
      (should-not emacsvox-vertico--suppress-next-exhibit-p))))

(ert-deftest emacsvox-vertico-empty-insert-is-action-only ()
  "An unchanged direct insertion creates one native action transaction."
  (with-temp-buffer
    (let ((vertico--index 2)
          (vertico--total 3)
          (ems--interactive-fn-name 'vertico-insert)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _)
              (ert-fail "Empty insertion submitted spoken content")))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments) (setq captured arguments))))
        (emacsvox--advice-vertico-insert-around
         (lambda () 'unchanged)))
      (should
       (equal
        (plist-get (plist-get captured :facts) :events)
        '(completion-input-updated)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (plist-get captured :compatibility-actions))
        '(item))))))

(ert-deftest emacsvox-vertico-large-insert-remains-native ()
  "Inserted content is not diverted to the legacy windowful reader."
  (with-temp-buffer
    (let ((vertico--index 2)
          (vertico--total 3)
          (ems--interactive-fn-name 'vertico-insert)
          (ems--large-text-size 3)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest _) (setq captured content)))
           ((symbol-function 'emacsvox-speak-windowful)
            (lambda () (ert-fail "Used legacy windowful fallback"))))
        (emacsvox--advice-vertico-insert-around
         (lambda () (insert "large"))))
      (should (equal captured "large")))))

(ert-deftest emacsvox-vertico-exit-defers-one-acknowledgement ()
  "Submit the actual selection or raw input facts once when the prompt closes."
  (dolist (raw '(nil t))
    (with-temp-buffer
      (let ((vertico--index 2)
            (emacsvox-pronounce-table (make-hash-table :test #'equal))
            (ems--interactive-fn-name (if raw 'vertico-exit-input 'vertico-exit))
            calls captured)
        (cl-letf (((symbol-function 'tts-stop) (lambda (&rest _) (push 'stop calls)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest _) (ert-fail "Repeated the accepted text")))
                  ((symbol-function 'emacsvox-aural-submit-actions)
                   (lambda (&rest arguments)
                     (push 'feedback calls)
                     (setq captured arguments))))
          (insert (if raw "typed input" "candidate"))
          (should (emacsvox--advice-vertico-exit-around
                   (lambda (_) (vertico--match-p (minibuffer-contents-no-properties))) raw))
          (should-not calls)
          (emacsvox-minibuffer-exit-hook))
        (should (equal (nreverse calls) '(stop feedback)))
        (should-not emacsvox--minibuffer-choice)
        (let ((facts (plist-get captured :facts)))
          (should (eq (plist-get captured :module) 'vertico))
          (should (equal (plist-get facts :events) '(accepted)))
          (should (equal (plist-get facts :states) (unless raw '(selected))))
          (should (= (plist-get facts :completion-index) (if raw -1 2)))
          (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                                 (plist-get captured :compatibility-actions))
                         '(complete))))))))

(ert-deftest emacsvox-vertico-refused-exit-keeps-the-rejection ()
  "Retain Vertico's rejection without reporting an accepted candidate."
  (with-temp-buffer
    (let ((vertico--index 2)
          (ems--interactive-fn-name 'vertico-exit)
          events)
      (cl-letf
          (((symbol-function 'minibuffer-message)
            (lambda (text &rest _) (push text events)))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _) (push 'feedback events))))
        (let ((minibuffer--require-match (lambda (_) nil)))
          (emacsvox--advice-vertico-exit-around
           (lambda (&rest _)
             (push 'original events)
             (should-not (vertico--match-p "candidate"))))))
      (should-not emacsvox--minibuffer-choice)
      (should (equal events '("Match required" original))))))

(ert-deftest emacsvox-vertico-candidate-navigation-submits-once ()
  "Candidate navigation folds its cue and trimmed text into one submission."
  (dolist
      (case
       '((vertico-next -1 select-object)
         (vertico-first 2 large-movement)
         (nil 1 nil)))
    (with-temp-buffer
      (let ((vertico--index 2)
            (vertico--base "pre")
            (vertico--total 3)
            (ems--interactive-fn-name (nth 0 case))
            captured)
        (setq-local
         emacsvox-vertico--prev-candidate "old"
         emacsvox-vertico--prev-index (nth 1 case))
        (cl-letf
            (((symbol-function 'vertico--candidate)
              (lambda (&optional _highlight) "precandidate"))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (content &rest arguments)
                (setq captured (cons content arguments))
                'submission)))
          (emacsvox-vertico--present-display))
        (pcase-let* ((`(,content . ,arguments) captured)
                     (facts (plist-get arguments :facts))
                     (actions
                      (plist-get arguments :compatibility-actions)))
          (should (equal content "candidate"))
          (should (eq (plist-get facts :role) 'candidate))
          (should (equal (plist-get facts :events) '(focus-entered)))
          (should (equal (plist-get facts :states) '(selected)))
          (should (= (plist-get facts :completion-index) 2))
          (should (eq (plist-get arguments :module) 'vertico))
          (should (eq (plist-get arguments :occasion) 'navigation))
          (should
           (equal
            (mapcar
             #'emacsvox-aural-compatibility-action-value
             actions)
            (when (nth 2 case) (list (nth 2 case))))))
        (should
         (equal emacsvox-vertico--prev-candidate "candidate"))
        (should (= emacsvox-vertico--prev-index 2))))))

(ert-deftest emacsvox-vertico-announces-when-selected-candidate-becomes-only-match ()
  "Narrowing to the same candidate speaks it once each time it becomes unique."
  (with-temp-buffer
    (let ((vertico--index 0)
          (vertico--base "")
          (vertico--total 3)
          (vertico--candidates '("emacs-version" "emacs-uptime" "emacs-init-time"))
          (vertico--input '("emacs-" . 6))
          spoken)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push text spoken))))
        (emacsvox-vertico--present-display)
        (dolist (step '((2 nil) (1 ("emacs-version")) (1 nil)
                        (2 nil) (1 ("emacs-version"))))
          (setq spoken nil
                vertico--total (car step)
                vertico--candidates (take vertico--total '("emacs-version" "emacs-uptime")))
          (emacsvox-vertico--present-display)
          (should (equal spoken (cadr step))))))))

(ert-deftest emacsvox-vertico-initial-candidate-includes-minibuffer-prompt ()
  "The first candidate follows its prompt in one spoken submission."
  (with-temp-buffer
    (let ((vertico--index 0)
          (vertico--base "")
          captured)
      (cl-letf
          (((symbol-function 'minibuffer-prompt)
            (lambda () "Voice for filesystem entry: "))
           ((symbol-function 'vertico--candidate)
            (lambda (&optional _highlight) "default"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq captured (cons content arguments)))))
        (emacsvox-vertico--present-display))
      (pcase-let ((`(,content . ,arguments) captured))
        (should
         (equal content "Voice for filesystem entry: default"))
        (should (eq (plist-get arguments :module) 'vertico))
        (should (eq (plist-get arguments :occasion) 'navigation)))
      (should (equal emacsvox-vertico--prev-candidate "default"))
      (should (= emacsvox-vertico--prev-index 0)))))

(ert-deftest emacsvox-vertico-flyspell-spells-numbered-suggestions ()
  "Entry and navigation speak the word, its quick key and its spelling."
  (with-temp-buffer
    (let ((vertico--index 0)
          (vertico--base "")
          (vertico--metadata '(metadata (category . flyspell)))
          (emacsvox-flyspell--suggestion-count 2)
          (candidate "test 1")
          spoken)
      (cl-letf (((symbol-function 'minibuffer-prompt)
                 (lambda () "Suggestions for \"tesst\": "))
                ((symbol-function 'vertico--candidate)
                 (lambda (&optional _) candidate))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest _) (push content spoken))))
        (emacsvox-vertico--present-display)
        (setq vertico--index 1 candidate "2 re-test")
        (emacsvox-vertico--present-display)
        (setq vertico--index 2 candidate "@s [Save]")
        (emacsvox-vertico--present-display)
        (should (equal (nreverse spoken)
                       '("Suggestions for \"tesst\": 2 suggestions test 1 t e s t"
                         "re-test 2 r e dash t e s t"
                         "@s [Save]")))))))

(ert-deftest emacsvox-vertico-flyspell-distinguishes-numbers-in-the-word ()
  "Only the quick key is excluded from the spelling of a numbered suggestion."
  (let ((vertico--index 0)
        (vertico--metadata '(metadata (category . flyspell)))
        (key (propertize "61" 'face '(minibuffer-prompt))))
    (dolist (candidate (list (concat key " 2 by 4") (concat "2 by 4 " key)))
      (should (equal (emacsvox-vertico--candidate-speech candidate)
                     "2 by 4 61 two space b y space four")))
    (let ((vertico--metadata '(metadata (category . command))))
      (should (equal (emacsvox-vertico--candidate-speech "test 1") "test 1")))))

(ert-deftest emacsvox-vertico-initial-unselected-input-speaks-prompt ()
  "An unrestricted prompt is spoken once before the user types."
  (with-temp-buffer
    (let ((vertico--index -1)
          (vertico--base "")
          captured)
      (cl-letf
          (((symbol-function 'minibuffer-prompt) (lambda () "Todo: "))
           ((symbol-function 'vertico--candidate) (lambda (&optional _) ""))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest _) (setq captured content))))
        (emacsvox-vertico--present-display))
      (should (equal captured "Todo:"))
      (should (equal emacsvox-vertico--prev-candidate ""))
      (should (= emacsvox-vertico--prev-index -1)))))

(ert-deftest emacsvox-vertico-unselected-input-update-is-quiet ()
  "Raw minibuffer input is left to normal typing echo."
  (with-temp-buffer
    (let ((vertico--index -1)
          (vertico--base ""))
      (setq-local
       emacsvox-vertico--prev-candidate "a"
       emacsvox-vertico--prev-index -1)
      (cl-letf
          (((symbol-function 'vertico--candidate)
            (lambda (&optional _) "ab"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _)
              (ert-fail "Raw input was submitted as candidate speech")))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest _)
              (ert-fail "Raw input update produced a candidate cue"))))
        (emacsvox-vertico--present-display))
      (should (equal emacsvox-vertico--prev-candidate "ab"))
      (should (= emacsvox-vertico--prev-index -1)))))

(ert-deftest emacsvox-vertico-owns-initial-minibuffer-content ()
  "Generic setup leaves initial content to an active Vertico session."
  (with-temp-buffer
    (let ((emacsvox-minibuffer-dictionary (make-hash-table :test #'equal))
          (emacsvox-pronounce-table nil)
          (default-directory "/mnt/c/Users/example/bin/")
          (minibuffer-default "/mnt/c/Users/example/bin/")
          (vertico--index 0)
          (vertico--base "")
          (minibuffer-setup-hook
           '(vertico--setup emacsvox-minibuffer-setup-hook))
          events)
      (cl-letf
          (((symbol-function 'tts-stop)
            (lambda (scope) (push (list 'stop scope) events)))
           ((symbol-function 'emacsvox-icon)
            (lambda (icon) (push (list 'icon icon) events)))
           ((symbol-function 'tts-speak)
            (lambda (&rest _)
              (ert-fail "Generic minibuffer setup duplicated Vertico speech")))
           ((symbol-function 'minibuffer-prompt)
            (lambda () "Find file: "))
           ((symbol-function 'vertico--candidate)
            (lambda (&optional _highlight) "/mnt/c/Users/example/bin/"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (let ((pronunciation-table emacsvox-pronounce-table)
                    processed)
                (with-temp-buffer
                  (insert content)
                  (tts-apply-pronunciations pronunciation-table)
                  (setq processed (buffer-string)))
                (push
                 (list 'aural processed (plist-get arguments :module))
                 events)))))
        (run-hooks 'minibuffer-setup-hook)
        (should (local-variable-p 'vertico--input))
        (should
         (eq
          (gethash default-directory emacsvox-pronounce-table 'missing)
          'missing))
        (emacsvox-vertico--present-display))
      (should
       (equal
        (nreverse events)
        '((stop all)
          (icon open-object)
          (icon help)
          (aural "Find file: /mnt/c/Users/example/bin/" vertico)))))))

(ert-deftest emacsvox-vertico-loaded-but-inactive-keeps-minibuffer-speech ()
  "Generic setup still speaks when Vertico is loaded but not active."
  (with-temp-buffer
    (insert "Shell command: ")
    (let ((emacsvox-minibuffer-dictionary (make-hash-table :test #'equal))
          (emacsvox-pronounce-table nil)
          (default-directory "/mnt/c/Users/example/bin/")
          (minibuffer-default nil)
          (tts-punctuation-mode 'all)
          (vertico--input nil)
          spoken)
      (cl-letf
          (((symbol-function 'tts-stop) #'ignore)
           ((symbol-function 'emacsvox-icon) #'ignore)
           ((symbol-function 'tts-speak)
            (lambda (content &rest _) (setq spoken content))))
        (emacsvox-minibuffer-setup-hook))
      (should
       (equal
        (gethash default-directory emacsvox-pronounce-table)
        ""))
      (should (equal spoken "Shell command: ")))))

(ert-deftest emacsvox-vertico-later-candidate-does-not-repeat-prompt ()
  "Candidate movement after entry speaks only the changed candidate."
  (with-temp-buffer
    (let ((vertico--index 1)
          (vertico--base "")
          captured)
      (setq-local
       emacsvox-vertico--prev-candidate "default"
       emacsvox-vertico--prev-index 0)
      (cl-letf
          (((symbol-function 'minibuffer-prompt)
            (lambda ()
              (ert-fail "Later candidate movement repeated the prompt")))
           ((symbol-function 'vertico--candidate)
            (lambda (&optional _highlight) "expressive"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest _arguments)
              (setq captured content))))
        (emacsvox-vertico--present-display))
      (should (equal captured "expressive")))))

(ert-deftest emacsvox-vertico-repeated-boundary-is-action-only ()
  "Repeated boundary navigation cues without repeating candidate content."
  (with-temp-buffer
    (let ((vertico--index 2)
          (vertico--base "pre")
          (vertico--total 3)
          (ems--interactive-fn-name 'vertico-next)
          captured)
      (setq-local
       emacsvox-vertico--prev-candidate "candidate"
       emacsvox-vertico--prev-index 2)
      (cl-letf
          (((symbol-function 'vertico--candidate)
            (lambda (&optional _highlight) "precandidate"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _)
              (ert-fail "Boundary navigation repeated content")))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments) (setq captured arguments))))
        (emacsvox-vertico--present-display))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (plist-get captured :compatibility-actions))
        '(select-object)))
      (should
       (equal
        (plist-get (plist-get captured :facts) :events)
        '(focus-entered)))
      (should
       (equal emacsvox-vertico--prev-candidate "candidate"))
      (should (= emacsvox-vertico--prev-index 2)))))

(ert-deftest emacsvox-vertico-empty-candidate-is-action-only ()
  "An empty trimmed candidate uses the native action-only path."
  (with-temp-buffer
    (let ((vertico--index 2)
          (vertico--base "pre")
          captured)
      (setq-local
       emacsvox-vertico--prev-candidate "old"
       emacsvox-vertico--prev-index -1)
      (cl-letf
          (((symbol-function 'vertico--candidate)
            (lambda (&optional _highlight) "pre"))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _)
              (ert-fail "Empty candidate submitted spoken content")))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments) (setq captured arguments))))
        (emacsvox-vertico--present-display))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (plist-get captured :compatibility-actions))
        '(select-object)))
      (should (equal emacsvox-vertico--prev-candidate ""))
      (should (= emacsvox-vertico--prev-index 2)))))

(ert-deftest emacsvox-vertico-native-candidate-presents-one-transaction ()
  "Candidate voice, cue order, and icon policy survive native submission."
  (dolist (icons-enabled '(t nil))
    (let ((vertico--index 2)
          (emacsvox-aural-active-scheme 'default)
          (emacsvox-aural-enabled-feature-fragments nil)
          (emacsvox-aural-user-rules nil)
          (emacsvox-aural-session-rules nil)
          (emacsvox-aural-buffer-rules nil)
          (emacsvox-aural-presentation-history nil)
          (emacsvox-aural-presentation-history-limit 20)
          (emacsvox-aural--presentation-sequence 0)
          (emacsvox-aural--submission-sequence 0)
          (emacsvox-aural-plan-presented-hook nil)
          (emacsvox-use-icons icons-enabled)
          (emacsvox-aural-face-presentation-enabled t)
          (voice-lock-mode t)
          events
          submission)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (prepared)
              (with-temp-buffer
                (insert prepared)
                (tts-audio-format (point-min) (point-max)))))
           ((symbol-function 'emacsvox-queue-resource)
            (lambda (_resource) (push 'cue events)))
           ((symbol-function 'tts-voice-reset-code)
            (lambda () "RESET"))
           ((symbol-function 'tts--protocol-queue-code) #'ignore)
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text) (push (list 'text text) events)))
           ((symbol-function 'tts--protocol-silence) #'ignore))
        (setq
         submission
         (emacsvox-vertico--submit-candidate-feedback
          (emacsvox-vertico-candidate-facts)
          'select-object
          (propertize "candidate" 'personality 'voice-lighten))))
      (should (emacsvox-aural-submission-p submission))
      (should
       (equal
        (nreverse events)
        (if icons-enabled
            '(cue (text "candidate"))
          '((text "candidate")))))
      (should (= (length emacsvox-aural-presentation-history) 1))
      (should
       (= (emacsvox-aural-presentation-record-transaction-id
           (emacsvox-aural-last-presentation))
          1))
      (let* ((plans (emacsvox-aural-submission-plans submission))
             (plan (car plans))
             (facts (emacsvox-aural-concrete-plan-facts plan))
             (content (emacsvox-aural-concrete-plan-content plan))
             (context (emacsvox-aural-concrete-plan-context plan)))
        (should (= (length plans) 1))
        (should (eq (plist-get facts :role) 'candidate))
        (should (equal (plist-get facts :events) '(focus-entered)))
        (should (= (plist-get facts :completion-index) 2))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-cue
           (emacsvox-aural-concrete-plan-before plan))
          (and icons-enabled '(select-object))))
        (should
         (eq
          (emacsvox-aural-concrete-content-voice-request content)
          'lighten))
        (should (eq (plist-get context :module) 'vertico))
        (should (eq (plist-get context :occasion) 'navigation))
        (should
         (eq (plist-get context :icons-enabled) icons-enabled))))))

(ert-deftest emacsvox-vertico-native-acceptance-presents-one-transaction ()
  "Record only the completion cue, respecting the icon setting."
  (dolist (icons-enabled '(t nil))
    (with-temp-buffer
      (let ((vertico--index 2)
            (ems--interactive-fn-name 'vertico-exit)
            (emacsvox-pronounce-table (make-hash-table :test #'equal))
            (emacsvox-aural-active-scheme 'default)
            (emacsvox-aural-enabled-feature-fragments nil)
            (emacsvox-aural-user-rules nil)
            (emacsvox-aural-session-rules nil)
            (emacsvox-aural-buffer-rules nil)
            (emacsvox-aural-presentation-history nil)
            (emacsvox-aural-presentation-history-limit 20)
            (emacsvox-use-icons icons-enabled)
            (tts-speaker-process (make-pipe-process :name "vertico-action" :noquery t))
            (tts-notify-process nil) (tts-quiet nil) (tts-program "log-null")
            events)
        (unwind-protect
            (cl-letf (((symbol-function 'process-send-string) #'ignore)
                      ((symbol-function 'emacsvox-queue-resource)
                       (lambda (_resource) (push 'cue events)))
                      ((symbol-function 'tts--protocol-queue-text)
                       (lambda (text) (push text events))))
              (emacsvox--advice-vertico-exit-around
               (lambda () (vertico--match-p "candidate")))
              (emacsvox-minibuffer-exit-hook)
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
              (should (equal events (and icons-enabled '(cue))))
              (should (= (length emacsvox-aural-presentation-history) (if icons-enabled 1 0)))
              (when icons-enabled
                (let* ((record (emacsvox-aural-last-presentation))
                       (plans (emacsvox-aural-presentation-record-effective-plans record))
                       (plan (car plans))
                       (facts (emacsvox-aural-concrete-plan-facts plan))
                       (context (emacsvox-aural-concrete-plan-context plan)))
                  (should (= (length plans) 1))
                  (should (eq (plist-get facts :role) 'candidate))
                  (should (equal (plist-get facts :events) '(accepted)))
                  (should (equal (plist-get facts :states) '(selected)))
                  (should (= (plist-get facts :completion-index) 2))
                  (should (equal (mapcar #'emacsvox-aural-concrete-action-cue
                                         (emacsvox-aural-concrete-plan-before plan))
                                 '(complete)))
                  (should (eq (plist-get context :module) 'vertico))
                  (should (eq (plist-get context :occasion) 'state-change)))))
          (delete-process tts-speaker-process))))))

(defun emacsvox-test--vertico-flush ()
  "Deliver the displayed candidate before the next scripted key interrupts it."
  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))

(ert-deftest emacsvox-vertico-graphical-protected-buffer-choice ()
  "Select, insert and review a buffer name with a protected title."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-keymap)
  (let* ((was-active vertico-mode)
         (book (generate-new-buffer "ZebraPrivate: Writer"))
         (source (generate-new-buffer "Overview"))
         (tts-speaker-process (make-pipe-process :name "vertico" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
         (emacsvox-aural-presentation-history-limit 50)
         (queue (symbol-function 'tts--protocol-queue-text))
         (read-buffer-function nil) (completing-read-function #'completing-read-default)
         (completion-styles '(basic)))
    (unwind-protect
        (save-window-excursion
          (vertico-mode 1)
          (with-current-buffer book
            (setq-local header-line-format '((:propertize "ZebraPrivate" secret t))))
          (switch-to-buffer source)
          (dolist (keys '(("RET") ("Z" "e" "b" "RET") ("Z" "TAB" "C-e l" "RET")
                          ("M-p" "RET")))
            (ert-info ((string-join keys " "))
              (let ((emacsvox-aural-presentation-history nil)
                    (unread-command-events nil) (commands keys)
                    (buffer-name-history (list (buffer-name book)))
                    (default (if (equal keys '("RET")) book source))
                    packets result)
                (cl-letf (((symbol-function 'process-send-string) #'ignore)
                          ((symbol-function 'tts--protocol-queue-text)
                           (lambda (text) (push text packets) (funcall queue text))))
                  ;; Vertico can skip a redraw when more input is waiting.
                  (setq result
                        (minibuffer-with-setup-hook
                            (lambda ()
                              (add-hook
                               'post-command-hook
                               (lambda ()
                                 (emacsvox-test--vertico-flush)
                                 (setq unread-command-events
                                       (append (kbd (or (pop commands) "C-g")) nil)))
                               90 t))
                          (read-buffer "Switch: " default nil)))
                  (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                (should (equal (buffer-name book) result))
                (let ((wire (apply #'concat (nreverse packets))))
                  (should (string-search "ZebraPrivate: Writer" wire)))
                (should (cl-some
                         (lambda (entry)
                           (let* ((plan (emacsvox-aural-presentation-record-plan entry))
                                  (context (emacsvox-aural-concrete-plan-context plan)))
                             (eq (plist-get context :module) 'vertico)))
                         emacsvox-aural-presentation-history))
                (should-not (string-search "ebraPrivate"
                                           (prin1-to-string emacsvox-aural-presentation-history)))))))
      (unless was-active (vertico-mode -1))
      (delete-process tts-speaker-process)
      (mapc #'kill-buffer (list book source)))))

(defun emacsvox-test--vertico-read (keys reader &optional setup stepwise)
  "Send KEYS to READER with real Vertico, optionally running SETUP first.
With STEPWISE, let Vertico refresh after each event before sending the next."
  (unless (display-graphic-p) (ert-skip "Needs a graphical minibuffer"))
  (require 'emacsvox-keymap)
  (let* ((was-active vertico-mode)
         (tts-speaker-process (make-pipe-process :name "vertico" :noquery t))
         (tts-notify-process nil) (tts-program "log-null") (tts-quiet nil)
         (emacsvox-use-icons nil) (emacsvox-speak-messages t)
         (emacsvox-aural-presentation-history-limit 50)
         (emacsvox-aural-presentation-history nil)
         (queue (symbol-function 'tts--protocol-queue-text))
         (minibuffer-history nil) (minibuffer-message-timeout 0.01)
         (unread-command-events nil) (completion-styles '(basic))
         (completing-read-function #'completing-read-default)
         (vertico-preselect 'first) packets result)
    (unwind-protect
        (progn
          (vertico-mode 1)
          (cl-letf (((symbol-function 'process-send-string) #'ignore)
                    ((symbol-function 'tts--protocol-queue-text)
                     (lambda (text) (push text packets) (funcall queue text))))
            (setq result
                  (condition-case nil
                      (minibuffer-with-setup-hook
                          (lambda ()
                            (add-hook 'post-command-hook #'emacsvox-test--vertico-flush 90 t)
                            (when setup (funcall setup (minibuffer-prompt-end)))
                            (let ((events (append (kbd keys) '(7 7))))
                              (if stepwise
                                  ;; Vertico can skip updates while more input is pending.
                                  (add-hook 'post-command-hook
                                            (lambda ()
                                              (setq unread-command-events
                                                    (list (or (pop events) 7))))
                                            95 t)
                                (setq unread-command-events events))))
                        (funcall reader))
                    (quit 'cancelled)))
            (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
          (list result (apply #'concat (nreverse packets))
                (apply #'append
                       (mapcar #'emacsvox-aural-presentation-record-effective-plans
                               (reverse emacsvox-aural-presentation-history)))))
      (unless was-active (vertico-mode -1))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-vertico-graphical-private-input ()
  "Keep field masks on initial input, other choices, Tab and both exits."
  (pcase-dolist
      (`(,style ,keys ,expected)
       '((plain "TAB C-e l RET" "StartSampleField")
         (secret "TAB C-e l RET" "StartSampleField")
         (secret "M-RET" "StartSample")
         (secret "C-n RET" "StartSampleFrost")
         (invisible "TAB RET" "StartSampleField")
         (fold "TAB RET" "StartSampleField")
         (property "TAB C-e l RET" "StartSampleField")
         (prefix "TAB C-e l RET" "StartSampleField")
         (default "RET" "StartSample")
         (prompt "TAB C-e l RET" "StartSample")))
    (ert-info ((format "%s %s" style keys))
      (pcase-let
          ((`(,value ,spoken ,plans)
            (emacsvox-test--vertico-read
             keys
             (lambda ()
               (if (memq style '(prompt default))
                   (let ((marked (propertize "StartSample" 'secret t)))
                     (completing-read
                      (format-prompt "Pick" (if (eq style 'prompt) marked "StartSample"))
                      '("StartSample" "AnotherChoice") nil nil nil nil
                      (if (eq style 'default) marked "StartSample")))
                 (completing-read "Pick: " '("StartSampleField" "StartSampleFrost")
                                  nil nil "StartSample" nil "DeltaSample")))
             (lambda (start)
               (pcase style
                 ((or 'secret 'invisible)
                  (overlay-put (make-overlay start (point-max) nil nil t) style t))
                 ('fold (put-text-property start (point-max) 'invisible t))
                 ('property
                  (put-text-property start (point-max) 'emacsvox-aural--password-source t))
                 ('prefix (overlay-put (make-overlay start (+ start 5)) 'secret t))))
             (memq style '(fold invisible)))))
        (should (equal expected value))
        (should (string-search "Pick" spoken))
        (should (cl-some
                 (lambda (plan)
                   (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                       'vertico))
                 plans))
        (if (memq style '(plain fold invisible))
            (progn
              (should (string-search expected spoken))
              ;; The list remains visible.  Only the advancing overlay
              ;; covers the suffix that Tab inserts.
              (when (memq style '(fold invisible))
                (let ((suffix (string-search "Field" spoken
                                             (+ (length expected)
                                                (string-search expected spoken)))))
                  (if (eq style 'invisible) (should-not suffix) (should suffix)))))
          (let ((case-fold-search nil))
            (should (string-search "StartSample" spoken))
            (should-not (string-match-p "Start\\|DeltaSample\\|Field\\|Frost"
                                        (prin1-to-string plans)))))))))

(ert-deftest emacsvox-vertico-graphical-confirm-once ()
  "Let Vertico validate the actual answer once and report only acceptance."
  (pcase-dolist
      (`(,require-match ,keys ,expected)
       '((confirm "RET RET C-g" "Unlisted")
         (confirm "RET x C-g" cancelled)
         (t "RET C-g" cancelled)
         (once "RET C-g" "Unlisted")
         (never "RET C-g" cancelled)))
    (ert-info ((format "%s %s" require-match keys))
      (let* ((calls 0)
             (match (if (memq require-match '(once never))
                        (lambda (answer)
                          (cl-incf calls)
                          (should (equal answer "Unlisted"))
                          (and (eq require-match 'once) (= calls 1)))
                      require-match)))
        (pcase-let
            ((`(,answer ,spoken ,plans)
              (emacsvox-test--vertico-read
               keys (lambda () (completing-read "Pick: " '("Known") nil match "Unlisted"))
               (lambda (_) (setq-local emacsvox-use-icons t)))))
          (should (equal answer expected))
          (when (eq require-match 'confirm)
            (should (= 1 (1- (length (split-string spoken "Confirm" nil))))))
          (when (functionp match) (should (= 1 calls)))
          (should
           (= (if (eq expected 'cancelled) 0 1)
              (cl-count-if
               (lambda (plan)
                 (and (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                          'vertico)
                      (memq 'accepted
                            (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))
               plans))))))))

(defun emacsvox-test--vertico-event-text (plans event)
  "Join the voice runs in PLANS for the specified Vertico EVENT."
  (mapconcat
   (lambda (plan)
     (when (and (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                    'vertico)
                (memq event (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))
       (when-let* ((content (emacsvox-aural-concrete-plan-content plan)))
         (emacsvox-aural-concrete-content-text content))))
   plans ""))

(ert-deftest emacsvox-vertico-graphical-file-default ()
  "Read the selected file in either order and redact the suggested name in records."
  (skip-unless (display-graphic-p))
  (let* ((folder (file-name-as-directory (make-temp-file "vertico-file" t)))
         (default-directory folder)
         (name "NovelFilename.txt")
         (path (concat default-directory name))
         (other (concat default-directory "Other.txt"))
         (file-name-history nil) (use-file-dialog nil))
    (unwind-protect
        (progn
          (write-region "first" nil path nil 'silent)
          (write-region "second" nil other nil 'silent)
          ;; Package startup can enable sorting by length.  Exercise both
          ;; positions without assuming a particular directory order.
          (pcase-dolist (`(,less ,keys ,private)
                         '((string< "C-n RET" t) (string< "C-n C-n RET" nil)
                           (string> "C-n RET" nil) (string> "C-n C-n RET" t)))
            (ert-info ((format "%s with %s" keys less))
              (pcase-let* ((expected (if private "hidden password" "Other.txt"))
                           (`(,value ,spoken ,plans)
                            (emacsvox-test--vertico-read
                             keys
                             (lambda ()
                               (let ((vertico-preselect 'directory)
                                     (vertico-sort-override-function
                                      (lambda (files) (sort files less))))
                                 (read-file-name
                                  (format-prompt "Save" (propertize name 'secret t))
                                  default-directory path)))
                             nil t)))
                (should (equal (expand-file-name value) (if private path other)))
                (should (string-search name spoken))
                (should (string-suffix-p (if private name expected) spoken))
                (should (string-suffix-p
                         expected (emacsvox-test--vertico-event-text plans 'focus-entered)))
                (should-not (string-search name (prin1-to-string plans)))))))
      (delete-file path)
      (delete-file other)
      (delete-directory folder))))

(ert-deftest emacsvox-vertico-graphical-prompt-defaults ()
  "Read a formatted default once and label a distinct fallback."
  (pcase-dolist
      (`(,style ,initial ,answer ,expected)
       '((formatted nil "New" "Pick (default New):")
         (custom nil "New" "Pick using New:")
         (formatted "Old" "Old" "Pick (default New): Old")
         (plain "Old" "Old" "Pick: Old, default New")
         (plain "New" "New" "Pick: New")
         (plain nil "New" "Pick: New")
         (secret "Old" "Old" "Pick: Old, default hidden password")))
    (ert-info ((format "%s %s" style initial))
      (let* ((minibuffer-default-prompt-format
              (if (eq style 'custom) " using %s" " (default %s)"))
             (default (if (eq style 'secret) (propertize "New" 'secret t) "New"))
             (prompt (if (memq style '(formatted custom))
                         (format-prompt "Pick" default)
                       "Pick: ")))
        (pcase-let ((`(,value ,spoken ,plans)
                     (emacsvox-test--vertico-read
                      "RET" (lambda ()
                              (completing-read prompt '("Old" "New") nil nil
                                               initial nil default)))))
          (should (equal value answer))
          (should (string-prefix-p (if (eq style 'secret) "Pick: Old, default New" expected)
                                   spoken))
          (should (equal (emacsvox-test--vertico-event-text plans 'focus-entered)
                         expected)))))))

(ert-deftest emacsvox-vertico-graphical-tab-replacement ()
  "Distinguish a simple suffix from replacement, unchanged text and a fallback choice."
  (pcase-dolist
      (`(,start ,style ,keys ,choices ,value ,update ,index)
       '(("Sta" basic "TAB RET" ("Start") "Start" "rt" 0)
         ("art" substring "TAB RET" ("Start") "Start" "Start" 0)
         ("sta" basic "TAB RET" ("Start") "Start" "Start" 0)
         (("Star" . 2) basic "TAB RET" ("Start") "Start" "Start" 0)
         (("Start" . 2) basic "TAB RET" ("Start") "Start" "" 0)
         ("Second" substring "C-n TAB RET" ("ASecond" "FirstSecond")
          "FirstSecond" "FirstSecond" 1)
         ("" basic "TAB RET" ("Ready" "Review") "Ready" "Ready" 0)))
    (ert-info ((format "%S %s" start style))
      (pcase-let
          ((`(,actual ,_ ,plans)
            (emacsvox-test--vertico-read
             keys (lambda ()
                    (let ((completion-styles (list style))
                          (completion-ignore-case t))
                      (completing-read "Pick: " choices nil nil start nil "Other"))))))
        (should (equal actual value))
        (should (equal (emacsvox-test--vertico-event-text plans 'completion-input-updated)
                       update))
        (unless (string-empty-p update)
          (let ((facts
                 (cl-some
                  (lambda (plan)
                    (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                      (and (memq 'completion-input-updated (plist-get facts :events)) facts)))
                  plans)))
            (should (equal (plist-get facts :states) '(selected)))
            (should (equal (plist-get facts :completion-index) index))))))))

(ert-deftest emacsvox-vertico-repeat-setting-is-available-after-loading ()
  "The loaded integrations picker opens Customize for the Vertico option."
  (require 'emacsvox-settings-integrations)
  (let (group)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _)
                 (should (assoc "Vertico completion" choices))
                 "Vertico completion"))
              ((symbol-function 'emacsvox-settings--custom)
               (lambda (target _return) (setq group target))))
      (emacsvox-settings-integrations--all))
    (should (assq 'emacsvox-vertico-repeat-sole-match (get group 'custom-group)))
    (should (custom-variable-p 'emacsvox-vertico-repeat-sole-match))
    (should (eq (default-value 'emacsvox-vertico-repeat-sole-match) t))))

(ert-deftest emacsvox-vertico-graphical-repeat-sole-match ()
  "Editing a unique prefix can repeat its selection.  Moving point alone stays quiet."
  (dolist (repeat '(t nil))
    (let ((emacsvox-vertico-repeat-sole-match repeat)
          (vertico-cycle nil) cues)
      (cl-letf (((symbol-function 'emacsvox-queue-resource)
                 (lambda (resource) (push (file-name-base resource) cues))))
        (pcase-let ((`(,value ,spoken ,plans)
                     (emacsvox-test--vertico-read
                      "a r <left> <right> DEL C-n RET"
                      (lambda () (completing-read "Pick: " '("Star" "Sun") nil t "St"))
                      (lambda (_) (setq-local emacsvox-use-icons t)) t)))
          (should (equal value "Star"))
          (should (= (if repeat 5 2) (1- (length (split-string spoken "Star" nil)))))
          (should (equal (emacsvox-test--vertico-event-text plans 'focus-entered)
                         (if repeat "Pick: StarStarStarStarStar" "Pick: StarStar")))
          ;; Keep the movement sound for C-n.  Edits just repeat the name.
          (should (= 1 (cl-count "select-object" cues :test #'equal))))))))

(ert-deftest emacsvox-vertico-graphical-repeat-protected-match ()
  "Repeat the selected value live and keep every recorded reading redacted."
  (pcase-let ((`(,value ,spoken ,plans)
               (emacsvox-test--vertico-read
                "a C-n RET"
                (lambda () (completing-read "Pick: " '("StarSecret") nil t "St"))
                (lambda (start)
                  (overlay-put (make-overlay start (point-max) nil nil t) 'secret t))
                t)))
    (should (equal value "StarSecret"))
    (should (= 3 (1- (length (split-string spoken "StarSecret" nil)))))
    (should-not (string-search "StarSecret" (prin1-to-string plans)))
    (let ((readings (emacsvox-test--vertico-event-text plans 'focus-entered)))
      (should (= 3 (1- (length (split-string readings "hidden password" nil))))))))

(ert-deftest emacsvox-vertico-graphical-repeat-respects-tab ()
  "Inserting the remaining letters speaks only that edit, with no full repeat."
  (pcase-let ((`(,value ,_ ,plans)
               (emacsvox-test--vertico-read
                "a TAB RET"
                (lambda () (completing-read "Pick: " '("Star" "Sun") nil t "St"))
                nil t)))
    (should (equal value "Star"))
    (should (equal (emacsvox-test--vertico-event-text plans 'focus-entered)
                   "Pick: StarStar"))
    (should (equal (emacsvox-test--vertico-event-text plans 'completion-input-updated)
                   "r"))))

(ert-deftest emacsvox-vertico-graphical-navigation-sole-match ()
  "Every deliberate step confirms the only choice, even with cycling."
  (dolist (vertico-cycle '(nil t))
    (pcase-let ((`(,value ,spoken ,plans)
                 (emacsvox-test--vertico-read
                  "<down> C-n C-p <up> RET"
                  (lambda () (completing-read "Pick: " '("Star" "Sun") nil t "St"))
                  nil t)))
      (should (equal value "Star"))
      (should (= 5 (1- (length (split-string spoken "Star" nil)))))
      (should (equal (emacsvox-test--vertico-event-text plans 'focus-entered)
                     "Pick: StarStarStarStarStar"))
      (dolist (plan plans)
        (let ((facts (emacsvox-aural-concrete-plan-facts plan))
              (context (emacsvox-aural-concrete-plan-context plan)))
          (when (and (eq (plist-get context :module) 'vertico)
                     (memq 'focus-entered (plist-get facts :events)))
            (should (eq (plist-get context :occasion) 'navigation))
            (should (equal (plist-get facts :states) '(selected)))
            (should (equal (plist-get facts :completion-index) 0))))))))

(ert-deftest emacsvox-vertico-graphical-navigation-input ()
  "A move to editable input must clear selection in speech."
  (let ((vertico-cycle nil))
    (pcase-let ((`(,value ,_ ,plans)
                 (emacsvox-test--vertico-read
                  "C-p C-n RET"
                  (lambda () (completing-read "Pick: " '("Star") nil nil "St"))
                  nil t)))
      (should (equal value "Star"))
      (should (equal (emacsvox-test--vertico-event-text plans 'focus-entered)
                     "Pick: StarStStar"))
      (let (choices)
        (dolist (plan plans)
          (let ((facts (emacsvox-aural-concrete-plan-facts plan))
                (context (emacsvox-aural-concrete-plan-context plan)))
            (when (and (eq (plist-get context :module) 'vertico)
                       (memq 'focus-entered (plist-get facts :events)))
              (push (cons (plist-get facts :completion-index)
                          (plist-get facts :states))
                    choices))))
        ;; The prompt and the choice can have separate voice runs.
        (should (equal (delete-consecutive-dups (nreverse choices))
                       '((0 selected) (-1) (0 selected))))))))

(ert-deftest emacsvox-vertico-graphical-navigation-boundary ()
  "At the end of a longer list, retain the cue without repeating the name."
  (let ((vertico-cycle nil) cues)
    (cl-letf (((symbol-function 'emacsvox-queue-resource)
               (lambda (resource) (push (file-name-base resource) cues))))
      (pcase-let ((`(,value ,_ ,plans)
                   (emacsvox-test--vertico-read
                    "C-n C-n RET"
                    (lambda () (completing-read "Pick: " '("Sun" "Star") nil t "S"))
                    (lambda (_) (setq-local emacsvox-use-icons t)) t)))
        (should (equal value "Star"))
        (should (equal (emacsvox-test--vertico-event-text plans 'focus-entered)
                       "Pick: SunStar"))
        (should (= 2 (cl-count "select-object" cues :test #'equal)))))))

(ert-deftest emacsvox-vertico-graphical-copy-choice ()
  "Keep the actual copied words, with their voices and redaction, or report refusal."
  (dolist (kind '(original transformed declined input))
    (ert-info ((format "%s" kind))
      (let* ((choice (concat "Red " (propertize "Pear" 'secret t) " "
                             (propertize "Jam" 'personality 'inaudible)))
             (kill-ring (list "Older")) (kill-ring-yank-pointer kill-ring)
             (interprogram-cut-function nil) (interprogram-paste-function nil)
             (transient-mark-mode t)
             copies
           (emacsvox-aural-plan-presented-hook
            (list (lambda (plan)
                    (when-let* ((facts (emacsvox-aural-concrete-plan-facts plan))
                                (result (plist-get facts :kill-ring-result)))
                      (push result copies)))))
           (kill-transform-function
              (lambda (text)
                (should-not (text-properties-at 4 text))
                (pcase kind ('declined nil) ('transformed "Plum") (_ text)))))
        (pcase-let ((`(,result ,spoken ,plans)
                     (emacsvox-test--vertico-read
                      "M-w C-g"
                      (lambda ()
                        (completing-read "Pick: " (list choice) nil t
                                         (when (eq kind 'input) "Apple")))
                      (lambda (_) (setq-local voice-lock-mode t)) t)))
          (should (eq result 'cancelled))
          (should (equal copies (if (eq kind 'declined) '(copy-declined) '(copy))))
          (should-not (string-search "Older" spoken))
          (pcase kind
            ('declined
             (should (equal kill-ring '("Older")))
             (should (string-search "Nothing copied" spoken)))
            ('transformed
             (should (equal (car kill-ring) "Plum"))
             (should (string-search "Plum" spoken)))
            ('input
             (should (equal (car kill-ring) "Apple"))
             (should (string-search "Apple" spoken)))
            (_
             (should (equal (car kill-ring) choice))
             (should (eq 'inaudible (get-text-property 9 'personality (car kill-ring))))
             (should (emacsvox-aural--marked-string-p (car kill-ring)))
             (should (string-search "Pear" spoken))
             (should-not (string-search "Pear" (prin1-to-string plans)))
             (should-not (string-search "Jam" spoken)))))))))

(ert-deftest emacsvox-vertico-graphical-exit-reads-each-refusal ()
  "Retain the prompt and read its displayed rejection even with messages off."
  (dolist (messages '(nil t))
    (pcase-let ((`(,result ,spoken ,plans)
                 (emacsvox-test--vertico-read
                  "RET RET M-RET C-g"
                  (lambda () (completing-read "Pick: " '("Star") nil t "Stx"))
                  (lambda (_) (setq-local emacsvox-speak-messages messages)) t)))
      (should (eq 'cancelled result))
      (should (= 3 (1- (length (split-string spoken "Match required" nil)))))
      (should (equal (emacsvox-test--vertico-event-text plans 'operation-failed)
                     "Match requiredMatch requiredMatch required")))))

(ert-deftest emacsvox-vertico-graphical-navigation-no-match ()
  "Navigation with no results explains the failure and preserves the input."
  (pcase-let ((`(,value ,spoken ,plans)
               (emacsvox-test--vertico-read
                "<down> C-n C-p <up> M-RET"
                (lambda () (completing-read "Pick: " '("Star") nil nil "Stx"))
                nil t)))
    (should (equal value "Stx"))
    (should (= 4 (1- (length (split-string spoken "No match" nil)))))
    (should (equal (emacsvox-test--vertico-event-text plans 'operation-failed)
                   "No matchNo matchNo matchNo match"))
    (dolist (plan plans)
      (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
        (when (memq 'operation-failed (plist-get facts :events))
          (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)
                      'navigation))
          (should-not (plist-get facts :states))
          (should (equal (plist-get facts :completion-index) -1)))))))

(ert-deftest emacsvox-vertico-graphical-no-match-interrupts-stale-feedback ()
  "Repeated navigation and Tab replace stale speech when no choice exists."
  (dolist (tts-stop-immediately '(t nil))
    (let ((interrupt (symbol-function 'tts--interrupt-process))
          (stops 0) results)
      (cl-letf (((symbol-function 'tts--interrupt-process)
                 (lambda (&rest args)
                   (cl-incf stops)
                   (apply interrupt args))))
        (pcase-let ((`(,value ,spoken ,_)
                     (emacsvox-test--vertico-read
                      "C-n C-p TAB TAB M-RET"
                      (lambda () (completing-read "Pick: " '("Moon") nil nil "Mars"))
                      (lambda (_)
                        (add-hook 'pre-command-hook (lambda () (setq stops 0)) -90 t)
                        (add-hook 'post-command-hook
                                  (lambda ()
                                    (when (memq this-command
                                                '(vertico-next vertico-previous vertico-insert))
                                      (push stops results)))
                                  92 t))
                      t)))
          (should (equal value "Mars"))
          (should (= 4 (1- (length (split-string spoken "No match" nil)))))
          (should (equal results (make-list 4 (if tts-stop-immediately 1 0)))))))))

(ert-deftest emacsvox-vertico-graphical-tab-no-match ()
  "A failed Tab keeps the input intact and permits the next edit."
  (dolist (retry '(nil t))
    (pcase-let ((`(,value ,spoken ,plans)
                 (emacsvox-test--vertico-read
                  (if retry "TAB DEL TAB RET" "TAB M-RET")
                  (lambda () (completing-read "Pick: " '("Star") nil nil "Stx")))))
      (should (equal value (if retry "Star" "Stx")))
      (should (= 1 (1- (length (split-string spoken "No match" nil)))))
      (should (equal (emacsvox-test--vertico-event-text plans 'operation-failed)
                     "No match"))
      (should (equal (emacsvox-test--vertico-event-text plans 'completion-input-updated)
                     (if retry "ar" ""))))))

(ert-deftest emacsvox-vertico-graphical-return-after-stop ()
  "An accepted choice has one completion sound after the prompt stops."
  (dolist (icons '(t nil))
    (let ((interrupt (symbol-function 'tts--interrupt-process)) events)
      (cl-letf (((symbol-function 'tts--interrupt-process)
                 (lambda (&rest args)
                   (push 'stop events)
                   (apply interrupt args)))
                ((symbol-function 'emacsvox-queue-resource)
                 (lambda (resource) (push (file-name-base resource) events))))
        (pcase-let ((`(,result ,spoken ,plans)
                     (emacsvox-test--vertico-read
                      "RET" (lambda () (completing-read "Pick: " '("Known") nil t "Known"))
                      (lambda (_) (setq-local emacsvox-use-icons icons)))))
          (should (equal result "Known"))
          (should (equal spoken "Pick: Known"))
          (should (memq 'stop events))
          (should (equal (seq-take-while #'stringp events) (and icons '("complete"))))
          (should (= (cl-count "complete" events :test #'equal) (if icons 1 0)))
          (should-not (member "close-object" events))
          (when icons
            (let* ((plan (car (last plans)))
                   (facts (emacsvox-aural-concrete-plan-facts plan))
                   (context (emacsvox-aural-concrete-plan-context plan)))
              (should (eq (plist-get context :module) 'vertico))
              (should (eq (plist-get context :occasion) 'state-change))
              (should (equal (plist-get facts :events) '(accepted)))
              (should (equal (plist-get facts :states) '(selected)))
              (should (equal (plist-get facts :completion-index) 0)))))))))

(provide 'emacsvox-vertico-tests)
;;; emacsvox-vertico-tests.el ends here
