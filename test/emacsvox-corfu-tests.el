;;; emacsvox-corfu-tests.el --- Corfu advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'corfu)
(require 'emacsvox-corfu-input-tests)
(require 'shell)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-corfu.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-corfu-advice-is-current-and-direct ()
  "Current Corfu targets use native advice directly."
  (dolist (entry emacsvox-corfu--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-corfu-face-map-covers-current-interface ()
  "Every mapped Corfu face exists in the installed package."
  (dolist (entry emacsvox-corfu--face-map)
    (should (facep (car entry)))))

(ert-deftest emacsvox-corfu-navigation-is-target-aware ()
  "Only the matching interactive Corfu navigation command speaks."
  (let ((ems--interactive-fn-name 'corfu-next)
        (calls 0))
    (cl-letf (((symbol-function 'emacsvox-corfu--speak-candidate)
               (lambda (&rest _) (cl-incf calls))))
      (emacsvox--advice-corfu-previous-after)
      (emacsvox--advice-corfu-next-after))
    (should (= calls 1))))

(ert-deftest emacsvox-corfu-opening-announces-first-candidate-and-count ()
  "Opening Corfu announces the first choice and total without selecting it."
  (with-temp-buffer
    (insert "ema")
    (let ((corfu-mode t)
          (completion-in-region--data (list (point-min-marker) (point-max-marker)))
          (corfu--candidates '("emacs/" "emacsvox/"))
          (corfu--index -1)
          (corfu--total 2)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq captured (cons content arguments)))))
        (emacsvox--advice-corfu--update-after))
      (pcase-let* ((`(,content . ,arguments) captured)
                   (facts (plist-get arguments :facts))
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "Input ema, 2 completions, emacs/"))
        (should (eq (get-text-property 0 'personality content) 'voice-annotate))
        (should (eq (get-text-property (string-search "ema" content) 'personality content)
                    'voice-bolden))
        (should (eq (get-text-property (string-search "emacs/" content) 'personality content)
                    'voice-bolden))
        (should
         (eq
          (get-text-property
           (string-match "2 completions" content)
           'personality content)
          'voice-annotate))
        (should (eq (plist-get facts :role) 'candidate))
        (should (equal (plist-get facts :events) '(focus-entered)))
        (should-not (plist-member facts :states))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value
           actions)
          '(open-object)))))))

(ert-deftest emacsvox-corfu-input-label-feedback ()
  "Only the input label changes, and disabled earcons retain the spoken label."
  (pcase-dolist
      (`(,style ,icons ,input ,expected ,cues)
       '((earcon t "ema" "ema, 2 completions, emacs/" (open-object corfu-input))
         (earcon t "" "2 completions, emacs/" (open-object corfu-input))
         (both t "ema" "Input ema, 2 completions, emacs/" (open-object corfu-input))
         (earcon nil "ema" "Input ema, 2 completions, emacs/" (open-object))))
    (with-temp-buffer
      (insert input)
      (setq-local emacsvox-corfu-input-feedback style
                  emacsvox-use-icons icons)
      (let ((corfu-mode t)
            (completion-in-region--data (list (point-min-marker) (point-max-marker)))
            (corfu--candidates '("emacs/" "emacsvox/"))
            (corfu--index -1)
            (corfu--total 2)
            presentations)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args)
                     (push (list text (mapcar #'emacsvox-aural-compatibility-action-value
                                              (plist-get args :compatibility-actions)))
                           presentations))))
          (emacsvox--advice-corfu--update-after)
          (emacsvox--advice-corfu--update-after))
        (should (equal presentations (list (list expected cues))))
        (unless (string-empty-p input)
          (let ((text (caar presentations)))
            (should (eq (get-text-property (string-search input text) 'personality text)
                        'voice-bolden))))))))

(ert-deftest emacsvox-corfu-update-formats-changed-candidate-once ()
  "Candidate change detection and speech share one formatted snapshot."
  (with-temp-buffer
    (setq-local emacsvox-corfu--prev-candidate "previous")
    (setq-local emacsvox-corfu--prev-index 0)
    (setq-local emacsvox-corfu--prev-total 2)
    (setq-local emacsvox-corfu--session-active-p t)
    (let ((corfu-mode t)
          (corfu--candidates '("first" "second"))
          (corfu--index 1)
          (corfu--total 2)
          (format-calls 0)
          spoken)
      (cl-letf
          (((symbol-function 'emacsvox-corfu--candidate-with-annotation)
            (lambda (&rest _arguments)
              (format "snapshot %d" (cl-incf format-calls))))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest _arguments)
              (setq spoken content))))
        (emacsvox--advice-corfu--update-after))
      (should (= format-calls 1))
      (should (equal spoken "snapshot 1"))
      (should (equal emacsvox-corfu--prev-candidate spoken)))))

(ert-deftest emacsvox-corfu-navigation-speaks-position-and-voices ()
  "Candidate navigation distinguishes selection, annotation, and position."
  (with-temp-buffer
    (let ((corfu--candidates '("emacs/" "emacsvox/"))
          (corfu--index 0)
          (corfu--total 2)
          (corfu--metadata nil)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq captured (cons content arguments)))))
        (emacsvox-corfu--speak-candidate nil t))
      (pcase-let* ((`(,content . ,arguments) captured)
                   (facts (plist-get arguments :facts))
                   (actions
                    (plist-get arguments :compatibility-actions))
                   (position (string-match "1 of 2" content)))
        (should (equal content "emacs/, 1 of 2"))
        (should
         (eq (get-text-property 0 'personality content) 'voice-bolden))
        (should
         (eq (get-text-property position 'personality content)
             'voice-annotate))
        (should (equal (plist-get facts :states) '(selected)))
        (should (= (plist-get facts :completion-index) 0))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value
           actions)
          '(large-movement)))))))

(ert-deftest emacsvox-corfu-candidate-voices-follow-palette-changes ()
  "Existing candidate text resolves named voices at presentation time."
  (let ((emacsvox-aural-voice-palette-registry
         (copy-hash-table emacsvox-aural-voice-palette-registry))
        (corfu--candidates '("example"))
        (corfu--index 0)
        (corfu--total 1)
        text)
    (cl-letf (((symbol-function 'emacsvox-corfu--candidate-affixes)
               (lambda (_) '(nil nil))))
      (setq text (emacsvox-corfu--candidate-with-annotation)))
    (dolist (definition '((first voice-animate voice-lighten)
                          (second voice-lighten voice-animate)))
      (pcase-let ((`(,palette ,candidate ,annotation) definition))
        (emacsvox-aural-register-voice-palette-data
         `(:schema-version 3 :id ,palette :summary "Completion test voices"
           :parent acss-default :routing owned
           :entries ((bolden :personality ,candidate :choices nil)
                     (annotate :personality ,annotation :choices nil))))
        (let ((emacsvox-aural-voice-palette-override palette))
          (dolist (enabled '(t nil))
            (let ((voice-lock-mode enabled))
              (cl-letf (((symbol-function 'tts-get-voice-command)
                         (lambda (voice) (format "%s" voice))))
                (let ((prepared (emacsvox-aural-prepare-text text)))
                  (dolist (entry `((0 bolden ,candidate)
                                   (,(string-match "1 of 1" text)
                                    annotate ,annotation)))
                    (pcase-let* ((`(,position ,name ,personality) entry)
                                 (content
                                  (emacsvox-aural-concrete-plan-content
                                   (emacsvox-aural-concrete-plan-at
                                    position prepared))))
                      (should
                       (eq (emacsvox-aural-concrete-content-voice-request content)
                           (if enabled name 'default)))
                      (should
                       (equal
                        (emacsvox-aural-concrete-content-voice-command content)
                        (and enabled
                             (format "%s" (symbol-value personality))))))))))))))))

(ert-deftest emacsvox-corfu-complete-announces-common-expansion ()
  "TAB on the prompt distinguishes common expansion from acceptance."
  (with-temp-buffer
    (insert "~/src/em")
    (let ((completion-in-region--data
           (list (point-min) (point-max) nil nil))
          (completion-in-region-mode t)
          (corfu--candidates '("emacs/" "emacsvox/"))
          (corfu--index -1)
          (corfu--total 2)
          (corfu--metadata nil)
          (ems--interactive-fn-name 'corfu-complete)
          (calls 0)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq captured (cons content arguments)))))
        (should
         (eq
          'expanded
          (emacsvox--advice-corfu-complete-around
           (lambda ()
             (cl-incf calls)
             (delete-region (point-min) (point-max))
             (insert "~/src/emacs")
             'expanded)))))
      (should (= calls 1))
      (pcase-let* ((`(,content . ,arguments) captured)
                   (facts (plist-get arguments :facts))
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content
                       "~/src/emacs, 2 completions"))
        (should
         (equal
          (plist-get facts :events)
          '(completion-input-updated)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value
           actions)
          '(item)))))))

(ert-deftest emacsvox-corfu-insert-submits-accepted-candidate ()
  "RET acceptance uses candidate semantics and a completion cue."
  (with-temp-buffer
    (let ((corfu--candidates '("emacs/" "emacsvox/"))
          (corfu--index 1)
          (corfu--total 2)
          (corfu--metadata nil)
          (ems--interactive-fn-name 'corfu-insert)
          (calls 0)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq captured (cons content arguments)))))
        (should
         (eq
          'inserted
          (emacsvox--advice-corfu-insert-around
           (lambda ()
             (cl-incf calls)
             'inserted)))))
      (should (= calls 1))
      (pcase-let* ((`(,content . ,arguments) captured)
                   (facts (plist-get arguments :facts))
                   (actions
                    (plist-get arguments :compatibility-actions)))
        (should (equal content "emacsvox/, 2 of 2"))
        (should (equal (plist-get facts :events) '(accepted)))
        (should (equal (plist-get facts :states) '(selected)))
        (should (= (plist-get facts :completion-index) 1))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value
           actions)
          '(complete)))))))

(ert-deftest emacsvox-corfu-complete-selected-candidate-can-continue ()
  "TAB insertion is not called accepted while completion remains active."
  (with-temp-buffer
    (insert "em")
    (let ((completion-in-region--data
           (list (point-min) (point-max) nil nil))
          (completion-in-region-mode t)
          (corfu--candidates '("emacs/" "emacsvox/"))
          (corfu--index 1)
          (corfu--total 2)
          (corfu--metadata nil)
          (ems--interactive-fn-name 'corfu-complete)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq captured (cons content arguments)))))
        (emacsvox--advice-corfu-complete-around
         (lambda ()
           (delete-region (point-min) (point-max))
           (insert "emacsvox/")
           (setq corfu--index -1)
           'continued)))
      (pcase-let* ((`(,content . ,arguments) captured)
                   (facts (plist-get arguments :facts)))
        (should (equal content "emacsvox/, 2 of 2"))
        (should
         (equal
          (plist-get facts :events)
          '(completion-input-updated)))
        (should (equal (plist-get facts :states) '(selected)))
        (should (= (plist-get facts :completion-index) 1))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value
           (plist-get arguments :compatibility-actions))
          '(item)))))))

(ert-deftest emacsvox-corfu-complete-selected-candidate-can-finish ()
  "TAB reports acceptance only when it actually closes completion."
  (with-temp-buffer
    (insert "em")
    (let ((completion-in-region--data
           (list (point-min) (point-max) nil nil))
          (completion-in-region-mode t)
          (corfu--candidates '("emacs/" "emacsvox/"))
          (corfu--index 1)
          (corfu--total 2)
          (corfu--metadata nil)
          (ems--interactive-fn-name 'corfu-complete)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest arguments)
              (setq captured (cons content arguments)))))
        (emacsvox--advice-corfu-complete-around
         (lambda ()
           (setq corfu--index -1)
           (setq completion-in-region-mode nil)
           'finished)))
      (pcase-let* ((`(,content . ,arguments) captured)
                   (facts (plist-get arguments :facts)))
        (should (equal content "emacsvox/, 2 of 2"))
        (should (equal (plist-get facts :events) '(accepted)))
        (should (equal (plist-get facts :states) '(selected)))
        (should (= (plist-get facts :completion-index) 1))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-compatibility-action-value
           (plist-get arguments :compatibility-actions))
          '(complete)))))))

(ert-deftest emacsvox-corfu-expand-is-target-aware ()
  "Direct `corfu-expand' owns feedback from its nested completion path."
  (with-temp-buffer
    (insert "em")
    (let ((completion-in-region--data
           (list (point-min) (point-max) nil nil))
          (completion-in-region-mode t)
          (corfu--candidates '("emacs/" "emacsvox/"))
          (corfu--index -1)
          (corfu--total 2)
          (corfu--metadata nil)
          (ems--interactive-fn-name 'corfu-expand)
          submissions)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest arguments) (push arguments submissions))))
        (emacsvox--advice-corfu-complete-around #'ignore)
        (should (eq ems--interactive-fn-name 'corfu-expand))
        (emacsvox--advice-corfu-expand-around
         (lambda ()
           (delete-region (point-min) (point-max))
           (insert "emacs/"))))
      (should (= (length submissions) 1))
      (should-not ems--interactive-fn-name))))

(ert-deftest emacsvox-corfu-empty-insert-closes-natively ()
  "RET without a selected candidate submits one native close action."
  (with-temp-buffer
    (let ((completion-in-region--data
           (with-temp-buffer (list (point-min-marker) (point-max-marker))))
          (corfu--candidates '("emacs/"))
          (corfu--index -1)
          (corfu--total 1)
          (corfu--metadata nil)
          (ems--interactive-fn-name 'corfu-insert)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (&rest _)
              (ert-fail "Empty insertion submitted spoken content")))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments) (setq captured arguments))))
        (emacsvox--advice-corfu-insert-around #'ignore))
      (should
       (equal
        (plist-get (plist-get captured :facts) :events)
        '(completion-session-closed)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (plist-get captured :compatibility-actions))
        '(close-object))))))

(ert-deftest emacsvox-corfu-quit-closes-natively-and-resets-state ()
  "Direct quit uses one native action and clears session bookkeeping."
  (with-temp-buffer
    (setq-local
     emacsvox-corfu--prev-candidate "candidate"
     emacsvox-corfu--prev-index 2
     emacsvox-corfu--prev-total 3
     emacsvox-corfu--session-active-p t)
    (let ((ems--interactive-fn-name 'corfu-quit)
          captured)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest arguments) (setq captured arguments))))
        (emacsvox--advice-corfu-quit-after))
      (should
       (equal
        (plist-get (plist-get captured :facts) :events)
        '(completion-session-closed)))
      (should-not emacsvox-corfu--prev-candidate)
      (should (= emacsvox-corfu--prev-index -1))
      (should (= emacsvox-corfu--prev-total 0))
      (should-not emacsvox-corfu--session-active-p))))

(ert-deftest emacsvox-corfu-nested-quit-is-quiet ()
  "A quit nested under another Corfu command only resets state."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'corfu-insert)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest _) (push 'submission events))))
        (emacsvox--advice-corfu-quit-after))
      (should-not events)
      (should (eq ems--interactive-fn-name 'corfu-insert)))))

(ert-deftest emacsvox-corfu-reset-distinguishes-prompt-from-close ()
  "Reset speaks the prompt while active and cues closure only when finished."
  (dolist (active-p '(t nil))
    (with-temp-buffer
      (let ((completion-in-region-mode t)
            (corfu--index 1)
            (corfu--preselect -1)
            (ems--interactive-fn-name 'corfu-reset)
            events)
        (cl-letf
            (((symbol-function 'emacsvox-corfu--speak-candidate)
              (lambda (&rest arguments)
                (push (cons 'candidate arguments) events)))
             ((symbol-function 'emacsvox-aural-submit-actions)
              (lambda (&rest arguments)
                (push (cons 'actions arguments) events))))
          (emacsvox--advice-corfu-reset-around
           (lambda ()
             (setq completion-in-region-mode active-p)
             'reset)))
        (if active-p
            (should
             (equal events '((candidate large-movement t))))
          (pcase-let ((`((actions . ,arguments)) events))
            (should
             (equal
              (plist-get (plist-get arguments :facts) :events)
              '(completion-session-closed)))
            (should
             (equal
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions))
              '(close-object)))))))))

(ert-deftest emacsvox-corfu-reset-defers-stale-input-feedback ()
  "Input restoration waits for Corfu to recompute candidate state."
  (with-temp-buffer
    (setq-local
     emacsvox-corfu--prev-candidate "stale"
     emacsvox-corfu--prev-index 0
     emacsvox-corfu--prev-total 2)
    (let ((completion-in-region-mode t)
          (corfu--index -1)
          (corfu--preselect -1)
          (ems--interactive-fn-name 'corfu-reset)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-corfu--speak-candidate)
            (lambda (&rest _) (push 'candidate events)))
           ((symbol-function 'emacsvox-aural-submit-actions)
            (lambda (&rest _) (push 'actions events))))
        (emacsvox--advice-corfu-reset-around #'ignore))
      (should-not events)
      (should-not emacsvox-corfu--prev-candidate)
      (should (= emacsvox-corfu--prev-index -1))
      (should (= emacsvox-corfu--prev-total 0)))))

(ert-deftest emacsvox-corfu-shell-directory-completion-preserves-input ()
  "Corfu completes a sole Shell directory without selecting a candidate."
  (let ((root (file-name-as-directory
               (make-temp-file "emacsvox-corfu-shell-" t))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "src" root))
          (with-temp-buffer
            (setq default-directory root)
            (shell-mode)
            (insert "cd sr")
            (let ((corfu-preselect 'prompt)
                  (corfu-preview-current nil))
              (corfu-mode 1)
              (cl-letf
                  (;; Exercise Corfu's popup route even on Emacs 30 batch/terminal frames.
                   ((symbol-function 'corfu--popup-support-p) (lambda () t))
                   ((symbol-function 'corfu--popup-show)
                    (lambda (&rest _)))
                   ((symbol-function 'corfu--popup-hide)
                    (lambda (&rest _)))
                   ((symbol-function 'emacsvox-aural-submit)
                    (lambda (&rest _))))
                (completion-at-point)
                (should (equal (buffer-string) "cd src/"))
                (should completion-in-region-mode)
                (should (= corfu--index -1))
                (should (equal default-directory root))
                (corfu-insert)
                (should-not completion-in-region-mode)
                (should (equal (buffer-string) "cd src/"))))))
      (delete-directory root t))))

(ert-deftest emacsvox-corfu-shell-initial-expansion-speaks-before-choices ()
  "Initial TAB and the following popup update announce the expanded path once."
  (let ((root (file-name-as-directory
               (make-temp-file "emacsvox-corfu-shell-" t))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "src/JAWS" root) t)
          (make-directory (expand-file-name "src/project" root))
          (save-window-excursion
            (with-temp-buffer
              (setq default-directory root)
              (shell-mode)
              (set-window-buffer (selected-window) (current-buffer))
              (insert "cd sr")
              (let ((corfu-preselect 'prompt)
                    (corfu-preview-current nil)
                    (corfu-on-exact-match nil)
                    (this-command 'completion-at-point)
                    speech)
                (corfu-mode 1)
                (cl-letf
                    (;; Exercise Corfu's popup route even on Emacs 30 batch/terminal frames.
                     ((symbol-function 'corfu--popup-support-p) (lambda () t))
                     ((symbol-function 'corfu--candidates-popup) #'ignore)
                     ((symbol-function 'corfu--popup-hide) #'ignore)
                     ((symbol-function 'emacsvox-icon) #'ignore)
                     ((symbol-function 'tts-speak)
                      (lambda (text) (push text speech)))
                     ((symbol-function 'emacsvox-aural-submit)
                      (lambda (text &rest _) (push text speech))))
                  (unwind-protect
                      (progn
                        (call-interactively #'completion-at-point)
                        (should (equal (buffer-string) "cd src/"))
                        (should completion-in-region-mode)
                        ;; Corfu computes the directory's children only after
                        ;; the initial completion command has returned.
                        (corfu--post-command)
                        (should (= corfu--total 2))
                        (should (= corfu--index -1))
                        (should
                         (equal speech '("Input src/, 2 completions, JAWS/")))
                        (corfu--post-command)
                        (should (= (length speech) 1))
                        (call-interactively #'corfu-next)
                        (should (equal (car speech) "JAWS/, 1 of 2")))
                    (corfu-quit)))))))
      (delete-directory root t))))

(ert-deftest emacsvox-corfu-shell-command-recheck-skips-windows-scans ()
  "The post-command continuation predicate also uses the WSL lookup policy."
  (require 'emacsvox-comint)
  (let* ((root (make-temp-file "emacsvox-corfu-command-" t))
         (windows (expand-file-name "windows" root))
         (exec-path (list root windows exec-directory))
         (system-type 'gnu/linux)
         (emacsvox-shell-complete-windows-commands nil)
         (enumerate (symbol-function 'file-name-all-completions))
         (scans 0))
    (unwind-protect
        (progn
          (make-directory windows)
          (dolist (name '("evxone" "evxtwo"))
            (let ((file (expand-file-name name root)))
              (write-region "#!/bin/sh\n" nil file nil 'silent)
              (set-file-modes file #o700)))
          (save-window-excursion
            (with-temp-buffer
              (setq default-directory (file-name-as-directory root))
              (shell-mode)
              (set-window-buffer (selected-window) (current-buffer))
              (insert "evx")
              (let ((corfu-preselect 'prompt)
                    (corfu-preview-current nil)
                    (corfu-quit-at-boundary t)
                    (this-command 'completion-at-point))
                (corfu-mode 1)
                (cl-letf
                    (((symbol-function 'emacsvox-shell--windows-mounts)
                      (lambda () (list (file-name-as-directory windows))))
                     ((symbol-function 'file-name-all-completions)
                      (lambda (prefix directory)
                        (should-not
                         (string-prefix-p (file-name-as-directory windows)
                                          directory))
                        (cl-incf scans)
                        (funcall enumerate prefix directory)))
                     ((symbol-function 'corfu--popup-support-p) (lambda () t))
                     ((symbol-function 'corfu--candidates-popup) #'ignore)
                     ((symbol-function 'corfu--popup-hide) #'ignore)
                     ((symbol-function 'emacsvox-icon) #'ignore)
                     ((symbol-function 'tts-speak) #'ignore)
                     ((symbol-function 'emacsvox-aural-submit) #'ignore))
                  (unwind-protect
                      (progn
                        (completion-at-point)
                        (should completion-in-region-mode)
                        (let ((initial-scans scans))
                          (corfu--post-command)
                          (should (> scans initial-scans)))
                        (should (equal corfu--candidates '("evxone" "evxtwo")))
                        (should (member windows exec-path)))
                    (corfu-quit)))))))
      (delete-directory root t))))

(ert-deftest emacsvox-corfu-initial-completion-handles-unchanged-and-finished ()
  "Initial completion announces unchanged choices or a finished word once."
  (dolist (initial '("t" "to"))
    (with-temp-buffer
      (insert initial)
      (let ((completion-at-point-functions
             (list (lambda ()
                     (list (point-min) (point-max) '("top" "tap")))))
            (corfu-preselect 'prompt)
            (corfu-preview-current nil)
            (corfu-on-exact-match nil)
            speech)
        (corfu-mode 1)
        (cl-letf
            (;; Exercise Corfu's popup route even on Emacs 30 batch/terminal frames.
             ((symbol-function 'corfu--popup-support-p) (lambda () t))
             ((symbol-function 'corfu--popup-hide) #'ignore)
             ((symbol-function 'emacsvox-icon) #'ignore)
             ((symbol-function 'tts-speak)
              (lambda (text) (push text speech)))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (text &rest _) (push text speech))))
          (unwind-protect
              (progn
                (call-interactively #'completion-at-point)
                (if (equal initial "t")
                    (progn
                      (should completion-in-region-mode)
                      (corfu--update)
                      (should (equal speech '("Input t, 2 completions, tap"))))
                  (should-not completion-in-region-mode)
                  (should (equal (buffer-string) "top"))
                  (should (equal speech '("top")))))
            (corfu-quit)))))))

(ert-deftest emacsvox-corfu-separator-policy-uses-named-tone ()
  "Separator insertion resolves its short confirmation tone by intent."
  (let ((emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (emacsvox-aural-enabled-feature-fragments nil)
        (emacsvox-aural--current-rules-cache
         (make-hash-table :test #'equal)))
    (let* ((plan
            (emacsvox-aural-resolve-active
             '(:events (completion-separator-inserted))
             '(:module corfu :mode text-mode :occasion edit)))
           (action (car (emacsvox-aural-render-plan-before plan))))
      (should
       (equal
        (emacsvox-aural-render-plan-matched-rules plan)
        '(corfu-separator-inserted-tone)))
      (should (eq (emacsvox-aural-action-kind action) 'tone))
      (should
       (eq
        (emacsvox-aural-action-tone action)
        'completion-separator)))))

(ert-deftest emacsvox-corfu-separator-preserves-cue-then-tone-order ()
  "Interactive separator insertion submits cue and tone together."
  (let ((ems--interactive-fn-name 'corfu-insert-separator)
        captured)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest arguments)
            (setq captured arguments))))
      (emacsvox--advice-corfu-insert-separator-after))
    (should
     (equal
      (plist-get captured :facts)
      '(:events (completion-separator-inserted))))
    (should (eq (plist-get captured :module) 'corfu))
    (should (eq (plist-get captured :occasion) 'edit))
    (should
     (equal
      (mapcar
       #'emacsvox-aural-compatibility-action-value
      (plist-get captured :compatibility-actions))
      '(select-object)))))

(ert-deftest emacsvox-corfu-separator-presents-one-native-transaction ()
  "Separator cue and first-class tone share one ordered presentation."
  (dolist (icons-enabled '(t nil))
    (let ((ems--interactive-fn-name 'corfu-insert-separator)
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
          events
          submission)
      (cl-letf
          (((symbol-function 'emacsvox-aural--ensure-speaker)
            (lambda () (push 'ensure events)))
           ((symbol-function 'emacsvox-queue-resource)
            (lambda (_) (push 'cue events)))
           ((symbol-function 'emacsvox-aural--protocol-presentation-tone)
            (lambda (pitch duration mode &optional gain shape)
              (should-not shape)
              (should (= (or gain 1) 1))
              (push (list 'tone pitch duration mode) events)))
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text)
              (ert-fail
               (format "Separator queued spoken content: %S" text))))
           ((symbol-function 'tts--protocol-dispatch)
            (lambda () (push 'dispatch events))))
        (setq
         submission
         (emacsvox--advice-corfu-insert-separator-after)))
      (should (emacsvox-aural-submission-p submission))
      (should
       (equal
        (nreverse events)
        (append
         '(ensure)
         (when icons-enabled '(cue))
         '((tone 500 50 overlay) dispatch))))
      (should (= (length emacsvox-aural-presentation-history) 1))
      (let ((plan (car (emacsvox-aural-submission-plans submission))))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-kind
           (emacsvox-aural-concrete-plan-before plan))
          (append (when icons-enabled '(cue)) '(tone))))))))

(ert-deftest emacsvox-corfu-separator-is-quiet-programmatically ()
  "Programmatic separator insertion produces no feedback."
  (let ((ems--interactive-fn-name nil)
        events)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest _) (push 'submit-actions events))))
      (emacsvox--advice-corfu-insert-separator-after))
    (should-not events)))

(ert-deftest emacsvox-corfu-hidden-prompt-keeps-the-completion-private ()
  "Forwarding a password completion through Corfu must preserve masking."
  (require 'emacsvox-input-tests)
  (let ((emacsvox-aural-presentation-history nil)
        (emacsvox-use-icons nil) spoken)
    (cl-letf (((symbol-function 'corfu--popup-support-p) (lambda () t))
              ((symbol-function 'corfu--popup-hide) #'ignore)
              ((symbol-function 'tts--speak)
               (lambda (text) (push text spoken))))
      (pcase-let
          ((`(,result ,events)
            (emacsvox-test--read-password
             "Mango <f7> RET" nil nil
             (lambda ()
               (define-key read-passwd-map [f7] #'completion-at-point)
               (setq-local completion-at-point-functions
                           (list (lambda ()
                                   (list (minibuffer-prompt-end) (point)
                                         '("MangoSample")))))
               (corfu-mode 1)))))
        (should (equal result "MangoSample"))
        (should-not (string-search "Mango" (prin1-to-string events)))
        (should-not (string-search "Mango" (prin1-to-string spoken)))
        (should-not
         (string-search "Mango" (prin1-to-string emacsvox-aural-presentation-history)))))))

(defun emacsvox-test--corfu-keys (keys input choices &optional preselect preview threshold)
  "Run KEYS for INPUT and CHOICES with PRESELECT, PREVIEW and cycle THRESHOLD.
Return a capture for each command.  Leave the final text for review."
  (unless (display-graphic-p) (ert-skip "Needs a graphical Corfu popup"))
  (let* ((completion-styles '(basic))
         (completion-category-overrides nil)
         (completion-cycle-threshold threshold)
         (completion-at-point-functions
          (list (lambda () (list (point-min) (point) choices))))
         (corfu-auto nil) (corfu-on-exact-match nil)
         (corfu-preselect (or preselect 'first))
         (corfu-cycle nil) (corfu-preview-current preview))
    (insert input)
    (use-local-map (make-sparse-keymap))
    (local-set-key [f9] #'completion-at-point)
    (local-set-key [f6] #'emacsvox-speak-line)
    (corfu-mode 1)
    (unwind-protect
        (mapcar
         (lambda (key)
           (emacsvox-test--command-output
            (lambda () (interactive) (execute-kbd-macro (kbd key)))))
         (cons "<f9>" keys))
      (when completion-in-region-mode (corfu-quit))
      (corfu-mode -1))))

(ert-deftest emacsvox-corfu-graphical-unselected-input ()
  "Distinguish an opening suggestion from the input retained on Return."
  (save-window-excursion
    (dolist (input '("a" "ap"))
      (dolist (preview '(nil insert))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let* ((steps (emacsvox-test--corfu-keys
                         '("<down>" "<up>" "RET") input '("apple" "apricot") 'prompt preview))
                 (opening (car steps)) (first (nth 1 steps)) (back (nth 2 steps))
                 (closed (nth 3 steps)))
            (should (equal (buffer-string) "ap"))
            (dolist (step (list opening back))
              (should (= 1 (length (nth 1 step))))
              (let ((facts (emacsvox-aural-concrete-plan-facts (car (nth 1 step)))))
                (should-not (plist-get facts :states))
                (should (equal -1 (plist-get facts :completion-index))))
              (should (string-search "Input" (car step)))
              (should (string-search "ap" (car step)))
              (should (string-search "2 completions" (car step))))
            (should (< (string-search "2 completions" (car opening))
                       (string-search "apple" (car opening))))
            (should (string-search "apple" (car first)))
            (should (string-search "1 of 2" (car first)))
            (should-not (string-search "apple" (car back)))
            (should (string-search "/close-object." (car closed)))
            (should (equal '(completion-session-closed)
                           (plist-get (emacsvox-aural-concrete-plan-facts (car (nth 1 closed)))
                                      :events)))))))))

(ert-deftest emacsvox-corfu-graphical-input-earcon ()
  "Opening and returning to input cue it once, including after expansion."
  (save-window-excursion
    (dolist (input '("a" "ap"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq-local emacsvox-corfu-input-feedback 'earcon)
        (pcase-let ((`(,opening ,first ,back ,closed)
                     (emacsvox-test--corfu-keys
                      '("<down>" "<up>" "RET") input '("apple" "apricot") 'prompt)))
          (should (equal (buffer-string) "ap"))
          (dolist (step (list opening back))
            (should (= (length (nth 1 step)) 1))
            (should-not (string-search "Input" (car step)))
            (should (string-search "ap" (car step)))
            (should (string-search "2 completions" (car step)))
            (let ((cue (string-search "/button." (car step))))
              (should cue)
              (should-not (string-search "/button." (car step) (1+ cue)))))
          (should (string-search "apple" (car opening)))
          (should-not (string-search "apple" (car back)))
          (should (string-search "1 of 2" (car first)))
          (should-not (string-search "/button." (car first)))
          (should-not (string-search "/button." (car closed))))))))

(ert-deftest emacsvox-corfu-graphical-cycle-announces-each-insertion ()
  "The original command and both transient repeats are steps in one cycle."
  (save-window-excursion
    (dolist (kind '(ordinary marked muted private))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq-local voice-lock-mode t)
        (let* ((input (if (eq kind 'private) (propertize "ap" 'secret t) "ap"))
               (other (pcase kind
                        ('marked (concat "ap" (propertize "ricot" 'secret t)))
                        ('muted (concat "ap" (propertize "ricot" 'personality 'inaudible)))
                        (_ "apricot")))
               (steps (emacsvox-test--corfu-keys
                       '("<f9>" "<f9>" "<f6>") input (list "apple" other) 'first nil 3)))
          (should (equal (buffer-string) "apple"))
          (cl-loop for step in steps for index in '(0 1 0) do
                   (should (= (length (nth 1 step)) 1))
                   (let* ((plan (car (nth 1 step)))
                          (facts (emacsvox-aural-concrete-plan-facts plan))
                          (wire (car step)))
                     (should (eq 'corfu (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                   :module)))
                     (should (equal '(completion-input-updated) (plist-get facts :events)))
                     (should (eq index (plist-get facts :completion-index)))
                     (should (string-search "/item." wire))
                     (should (string-search (format "%d of 2" (1+ index)) wire))
                     (cond
                      ((zerop index) (should (string-search "apple" wire)))
                      ((eq kind 'marked)
                       (should (string-search "apricot" wire))
                       (should-not (string-search "ricot" (prin1-to-string (cdr step)))))
                      ((eq kind 'muted) (should-not (string-search "ricot" wire)))
                      (t (should (string-search "apricot" wire))))))
          (when (eq kind 'private)
            (dolist (step steps)
              (should-not (string-match-p "apple\\|apricot" (prin1-to-string (cdr step))))))
          (should (string-search "apple" (caar (last steps)))))))))

(ert-deftest emacsvox-corfu-graphical-expansion-and-acceptance ()
  "Meta Tab can expand shared letters or accept a previewed choice."
  (save-window-excursion
    (dolist (preview '(nil insert))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((steps (emacsvox-test--corfu-keys
                       '("<down>" "M-TAB") "ap" '("apple" "apricot") 'first preview))
               (out (car (last steps)))
               (facts (emacsvox-aural-concrete-plan-facts (car (nth 1 out)))))
          (should (= 1 (length (nth 1 out))))
          (if preview
              (progn
                (should (equal (buffer-string) "apricot"))
                (should (string-search "apricot" (car out)))
                (should (equal '(accepted) (plist-get facts :events)))
                (should (eq 1 (plist-get facts :completion-index))))
            (should (equal (buffer-string) "ap"))
            (should (string-search "No common expansion" (car out)))
            (should (string-search "2 completions" (car out)))
            (should-not (string-search "apricot" (car out)))
            (should (equal '(operation-completed) (plist-get facts :events))))))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((steps (emacsvox-test--corfu-keys
                       '("DEL" "M-TAB" "M-TAB") "a" '("apple" "apply") 'first preview))
               (expanded (nth 2 steps)) (unchanged (nth 3 steps)))
          (should (equal (buffer-string) "appl"))
          (should (string-search "appl" (car expanded)))
          (should-not (string-search "apple" (car expanded)))
          (should (string-search "No common expansion" (car unchanged)))
          (cl-loop for out in (list expanded unchanged)
                   for event in '(completion-input-updated operation-completed)
                   do (should (= 1 (length (nth 1 out))))
                   (should (string-search "2 completions" (car out)))
                   (should (equal (list event)
                                  (plist-get (emacsvox-aural-concrete-plan-facts (car (nth 1 out)))
                                             :events)))))))))

(ert-deftest emacsvox-corfu-graphical-empty-popup ()
  "An empty popup gives the same warning on each explicit completion."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((corfu-quit-no-match nil)
             (steps (emacsvox-test--corfu-keys
                     '("z" "<down>" "TAB" "M-TAB" "TAB") "ap" '("apple" "apricot"))))
        (should (equal (buffer-string) "apz"))
        (dolist (out (cdr steps))
          (should (string-search "No completions" (car out)))
          (should (string-search "/warn-user." (car out)))
          (should (= 1 (length (nth 1 out))))
          (should (equal '(operation-failed)
                         (plist-get (emacsvox-aural-concrete-plan-facts (car (nth 1 out)))
                                    :events))))))))

(ert-deftest emacsvox-corfu-graphical-choice-voice ()
  "Keep the choice's own voice or mute when accepting it and on review."
  (save-window-excursion
    (dolist (keys '(nil ("<down>" "TAB") ("<down>" "RET")))
      (dolist (voice '(voice-animate inaudible))
        (ert-info ((format "%S %s" keys voice))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (let* ((voice-lock-mode t)
                   (word (concat "ap" (propertize "ricot" 'personality voice)))
                   (steps (emacsvox-test--corfu-keys
                           keys (if keys "ap" "apr") (if keys (list "apple" word) (list word))))
                   (review (emacsvox-test--command-output #'emacsvox-speak-line)))
              (should (equal (buffer-string) word))
              (should (eq (get-text-property 4 'personality) voice))
              (dolist (out (list (car (last steps)) review))
                (let* ((record (car (read (nth 2 out))))
                       (run (cl-find "ricot" (emacsvox-aural-presentation-record-runs record)
                                     :key #'cadr :test #'equal)))
                  (should run)
                  (should (eq (emacsvox-aural-concrete-content-voice-request
                               (emacsvox-aural-concrete-plan-content (car run)))
                              (if (eq voice 'inaudible) 'inaudible 'animate))))
                (should (string-search "ap" (car out)))
                (if (eq voice 'inaudible)
                    (should-not (string-search "ricot" (car out)))
                  (should (string-search "ricot" (car out))))))))))))

(ert-deftest emacsvox-corfu-graphical-accept-marked-choice ()
  "Read the public parts and mask on insertion, including a sole completion."
  (save-window-excursion
    (dolist (keys '(nil ("<down>" "TAB") ("<down>" "RET")))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((word (concat "ap" (propertize "ricot" 'secret t)))
               (steps (emacsvox-test--corfu-keys
                       keys (if keys "ap" "apr") (if keys (list "apple" word) (list word))))
               (last (car (last steps)))
               (plan (car (nth 1 last)))
               (review (emacsvox-test--command-output #'emacsvox-speak-line)))
          (should (equal word (buffer-string)))
          (dolist (step (cons review steps))
            (should-not (string-search "ricot" (prin1-to-string (cdr step)))))
          (dolist (wire (list (car last) (car review)))
            (should (string-search "apricot" wire)))
          (should (string-search "/complete." (car last)))
          (should (equal '(accepted)
                         (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))))))

(ert-deftest emacsvox-corfu-graphical-exact-acceptance-keeps-properties ()
  "Confirming text that already matches should also confirm the choice's marks."
  (save-window-excursion
    (dolist (keys '(nil ("RET") ("TAB")))
      (dolist (kind '(secret inaudible voice-animate))
        (ert-info ((format "Keys %S, property %s" keys kind))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (let* ((voice-lock-mode t)
                   (input (concat (propertize "red" 'personality 'voice-lighten) "Pear"))
                   (word (copy-sequence "redPear"))
                   (words (if keys (list word "redPearJam") (list word))))
              (if (eq kind 'secret) (put-text-property 3 7 'secret t word)
                (put-text-property 3 7 'personality kind word))
              (let* ((steps (emacsvox-test--corfu-keys keys input words))
                     (accepted (car (last steps)))
                     (review (emacsvox-test--command-output #'emacsvox-speak-line)))
                (should (equal (buffer-string) input))
                (should (eq (get-text-property 1 'personality) 'voice-lighten))
                (should (string-search "/complete." (car accepted)))
                (dolist (step (list accepted review))
                  (should (string-search "red" (car step)))
                  (pcase kind
                    ('secret
                     (should (string-search "Pear" (car step)))
                     (should-not (string-search "Pear" (prin1-to-string (cdr step)))))
                    ('inaudible (should-not (string-search "Pear" (car step))))
                    (_
                     (should (eq (get-text-property 4 'personality) kind))
                     (should (string-search "Pear" (car step))))))))))))))

(ert-deftest emacsvox-corfu-graphical-exact-acceptance-keeps-typed-masks ()
  "Keep a mark on the input as well as a second mark on an identical choice."
  (save-window-excursion
    (dolist (popup '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((input (concat (propertize "red" 'secret t) "PearJam"))
               (word (concat "redPear" (propertize "Jam" 'secret t)))
               (steps (emacsvox-test--corfu-keys
                       (when popup '("RET")) input (if popup (list word "redPearJams") (list word))))
               (review (emacsvox-test--command-output #'emacsvox-speak-line)))
          (should (equal input (buffer-string)))
          (should (get-text-property 1 'secret))
          (dolist (out (cons review steps))
            (should (string-search "redPearJam" (car out)))
            (should-not (string-search "redPear" (prin1-to-string (cdr out))))
            (should-not (string-search "PearJam" (prin1-to-string (cdr out))))
            (should (string-search "Pear" (nth 2 out)))))))))

(ert-deftest emacsvox-corfu-graphical-exact-preview-leaves-typed-text-alone ()
  "A highlighted match in a popup does not confirm a choice."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((voice-lock-mode t)
             (word (concat "red" (propertize "Pear" 'secret t 'personality 'inaudible)))
             (steps (emacsvox-test--corfu-keys '("<f6>") "redPear" (list word "redPearJam"))))
        (should (string-search "red" (caar steps)))
        (should-not (string-search "Pear" (caar steps)))
        (should (string-search "redPear" (car (nth 1 steps))))
        (should (string-search "redPear" (car (emacsvox-test--command-output
                                             #'emacsvox-speak-line))))))))

(ert-deftest emacsvox-corfu-graphical-shared-voices ()
  "Use the shared voices only until you accept a particular candidate."
  (save-window-excursion
    (pcase-dolist (`(,first ,second ,expected)
                   '((nil inaudible inaudible) (inaudible nil inaudible)
                     (voice-animate nil nil) (nil voice-animate nil)
                     (voice-animate voice-lighten nil)
                     (voice-animate voice-animate animate)))
      (ert-info ((format "First %s, second %s" first second))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let* ((voice-lock-mode t)
                 (words (list (copy-sequence "redPearJam") (copy-sequence "redPearPie")))
                 (pick (if (and first (not second)) 1 0))
                 (keys (if (zerop pick) '("<f6>" "RET") '("<f6>" "<down>" "RET")))
                 (table (if first words (lambda (s p a) (complete-with-action a words s p)))))
            (when first (put-text-property 3 7 'personality first (car words)))
            (when second (put-text-property 3 7 'personality second (cadr words)))
            (let* ((steps (emacsvox-test--corfu-keys keys "red" table))
                   (view (nth 1 steps))
                   (record (car (read (nth 2 view))))
                   (run (cl-find "Pear" (emacsvox-aural-presentation-record-runs record)
                                 :key #'cadr :test #'equal)))
              (should (equal (buffer-string) (nth pick words)))
              (should (eq (get-text-property 4 'personality)
                          (get-text-property 3 'personality (nth pick words))))
              (if expected
                  (progn
                    (should run)
                    (should (eq expected (emacsvox-aural-concrete-content-voice-request
                                          (emacsvox-aural-concrete-plan-content (car run))))))
                (should (string-search "redPear" (car view))))
              (if (eq expected 'inaudible)
                  (should-not (string-search "Pear" (car view)))
                (should (string-search "Pear" (car view))))
              (should (string-search "Pear" (car (car (last steps)))))
              (should (string-search "Pear" (car (emacsvox-test--command-output
                                                 #'emacsvox-speak-line)))))))))))

(ert-deftest emacsvox-corfu-graphical-cycle-voices ()
  "Replace the last choice's mute and restore the original typing voice."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((voice-lock-mode t)
             (input (propertize "red" 'personality 'voice-animate))
             (other (concat (propertize "redPear" 'personality 'inaudible) "Pie"))
             (steps (emacsvox-test--corfu-keys
                     '("<f9>" "<f9>" "<f6>") input (list "redPearJam" other) 'first nil 3)))
        (should (equal "redPearJam" (buffer-string)))
        (should (eq (get-text-property 1 'personality) 'voice-animate))
        (should-not (get-text-property 4 'personality))
        (dolist (step (list (car steps) (nth 2 steps) (nth 3 steps)))
          (should (string-search "red" (car step)))
          (should (string-search "Pear" (car step))))
        (should (string-search "Pie" (car (nth 1 steps))))
        (should-not (string-search "red" (car (nth 1 steps))))
        (should-not (string-search "Pear" (car (nth 1 steps))))))))

(ert-deftest emacsvox-corfu-graphical-shared-prefix-keeps-every-mask ()
  "Protect shared letters until Corfu inserts the specific choice."
  (save-window-excursion
    (dolist (dynamic '(nil t))
      (dolist (marked '(0 1))
        (dolist (pick '(0 1))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (let* ((words (list (copy-sequence "redPearJam") (copy-sequence "redPearPie")))
                   (table (if dynamic
                              (lambda (s p a) (complete-with-action a words s p))
                            words))
                   (keys (if (zerop pick) '("<f6>" "RET") '("<f6>" "<down>" "RET"))))
              (put-text-property 3 7 'secret t (nth marked words))
              (let* ((steps (emacsvox-test--corfu-keys keys "red" table))
                     (expansion (car steps)) (shared (cadr steps))
                     (accepted (car (last steps)))
                     (review (emacsvox-test--command-output #'emacsvox-speak-line)))
                (should (equal (buffer-string) (nth pick words)))
                (should (string-search "2 completions" (car expansion)))
                (dolist (output (list expansion shared))
                  (should (string-search "redPear" (car output)))
                  (should-not (string-search "Pear" (prin1-to-string (cdr output)))))
                (dolist (output (list accepted review))
                  (should (string-search (nth pick words) (car output)))
                  (if (= marked pick)
                      (should-not (string-search "Pear" (prin1-to-string (cdr output))))
                    (should (string-search (nth pick words) (nth 2 output)))))))))))))

(ert-deftest emacsvox-corfu-graphical-expands-masked-input-in-an-open-popup ()
  "Filtering and expanding the open list must also consider later choices."
  (save-window-excursion
    (dolist (key '("TAB" "M-TAB"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((words (list "redPearJam" (concat "redP" (propertize "ear" 'secret t) "Pie")
                            "redKiwi"))
               (steps (emacsvox-test--corfu-keys
                       (list "P" key "<f6>" "<down>" "RET") "red"
                       (lambda (s p a) (complete-with-action a words s p)) 'prompt)))
          (dolist (output (list (nth 2 steps) (nth 3 steps)))
            (should (string-search "redPear" (car output)))
            (should-not (string-search "Pear" (prin1-to-string (cdr output)))))
          (should (equal (buffer-string) "redPearJam"))
          (should (string-search "redPearJam" (car (car (last steps))))))))))

(ert-deftest emacsvox-corfu-graphical-choice-in-web-field ()
  "A public field can accept a masked choice.  Keep password fields quiet."
  (require 'eww)
  (save-window-excursion
    (dolist (type '("text" "password"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (eww-form-text `(input ((type . ,type) (value . "ap") (size . "16"))))
        (goto-char 3)
        ;; Let the test's completion key reach the field.
        (remove-text-properties (point-min) (point-max) '(local-map nil))
        (let* ((word (concat "ap" (propertize "ricot" 'secret t)))
               (steps (emacsvox-test--corfu-keys
                       '("<down>" "RET") "" (list "apple" word)))
               (last (car (last steps))))
          (should (equal word (buffer-substring-no-properties 1 (point))))
          (should-not (string-search "ricot" (prin1-to-string (mapcar #'cdr steps))))
          (if (equal type "text")
              (should (string-search "apricot" (car last)))
            (dolist (out steps) (should-not (nth 1 out)))))))))

(ert-deftest emacsvox-corfu-graphical-checks-the-whole-input ()
  "Follow Corfu's input through common expansion, navigation and acceptance."
  (skip-unless (display-graphic-p))
  (require 'org)
  (save-window-excursion
    (dolist (command '(corfu-insert corfu-complete))
      (dolist (kind '(heading secret prefix muted))
        (ert-info ((format "%s %s" command kind))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (org-mode)
            (insert "* Fruit Mango\nBody prose\n* Next\n")
            (goto-char 1)
            (when (eq kind 'heading) (org-fold-hide-subtree))
            (end-of-line)
            (let* ((start (- (point) 5))
                   (completion-at-point-functions
                    (list (lambda ()
                            (list start (point) '("MangoSample" "MangoSimple")
                                  :annotation-function (lambda (_word) "Garden")))))
                   (corfu-preselect 'prompt) (corfu-preview-current nil) (corfu-auto nil)
                   (corfu-on-exact-match nil) (corfu-cycle nil))
              (pcase kind
                ('prefix (overlay-put (make-overlay start (point)) 'invisible t))
                ('secret (overlay-put (make-overlay start (+ 3 start)) 'secret t))
                ('muted (put-text-property start (point) 'personality 'inaudible)))
              (corfu-mode 1)
              (unwind-protect
                  (let* ((begin (emacsvox-test--command-output #'completion-at-point))
                         (update (emacsvox-test--command-output
                                  (lambda () (interactive) (corfu--update))))
                         (preview (emacsvox-test--command-output #'corfu-next))
                         (accepted (emacsvox-test--command-output command))
                         (review (emacsvox-test--command-output #'emacsvox-speak-line)))
                    (should (equal (buffer-substring-no-properties start (point)) "MangoSample"))
                    (pcase kind
                      ('heading
                       (should (invisible-p (point)))
                       (should (string-search "MangoS" (car update)))
                       (should (string-search "MangoSample" (car accepted))))
                      ('secret
                       (dolist (out (list begin update preview accepted review))
                         (should-not (string-search "Mango" (format "%S" (cdr out)))))
                       (should (string-search "MangoSample" (car review))))
                      ((or 'prefix 'muted)
                       (dolist (out (list accepted review))
                         (should-not (string-search "Mango" (car out)))
                         (should (string-search "Sample" (car out))))))
                    (should (string-search "MangoSample" (car preview)))
                    (should (string-search "Garden" (car accepted)))
                    (should (string-search "1 of 2" (car accepted))))
                (when completion-in-region-mode (corfu-quit))
                (corfu-mode -1)))))))))

(ert-deftest emacsvox-corfu-suppresses-private-previews-and-acceptance ()
  "Read visible choices from a fold and protect passwords and secrets."
  (require 'eww)
  (dolist (kind '(password secret hidden plain))
    (with-temp-buffer
      (eww-form-text
       `(input ((type . ,(if (eq kind 'password) "password" "text"))
                (value . "Mango") (size . "20"))))
      (goto-char (+ (point-min) 5))
      (when (memq kind '(secret hidden))
        (overlay-put (make-overlay (point-min) (point-max))
                     (if (eq kind 'secret) 'secret 'invisible) t))
      (let ((completion-at-point-functions
             (list (lambda () (list (point-min) (point)
                                    '("MangoSample" "MangoSimple")))))
            (corfu-preselect 'prompt) (corfu-preview-current nil)
            (corfu-on-exact-match nil) presentations)
        (corfu-mode 1)
        (cl-letf (((symbol-function 'corfu--popup-support-p) (lambda () t))
                  ((symbol-function 'corfu--popup-hide) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text presentations))))
          (unwind-protect
              (progn
                (call-interactively #'completion-at-point)
                (should completion-in-region-mode)
                (corfu--update)
                (call-interactively #'corfu-next)
                (if (eq kind 'password)
                    (progn
                      (should-not presentations)
                      (should-not (string-search
                                   "Mango" (or emacsvox-corfu--prev-candidate ""))))
                  (should (string-search "MangoSample" (car presentations)))
                  (setq presentations nil))
                (call-interactively #'corfu-insert)
                (should (equal (buffer-substring-no-properties (point-min) (point))
                               "MangoSample"))
                (if (memq kind '(plain secret))
                    (should (string-search "MangoSample" (car presentations)))
                  (should-not presentations)))
            (corfu-quit)))))))

(provide 'emacsvox-corfu-tests)
;;; emacsvox-corfu-tests.el ends here
