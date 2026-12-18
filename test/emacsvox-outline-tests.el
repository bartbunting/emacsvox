;;; emacsvox-outline-tests.el --- Outline advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Outline advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'repeat)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-outline.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

;; Trigger the optional Foldout advice while exercising the same Emacs 31
;; library that users load.
(require 'foldout)

(defconst emacsvox-test--outline-navigation-targets
  '(outline-next-heading outline-previous-heading outline-next-preface
    outline-next-visible-heading outline-previous-visible-heading
    outline-back-to-heading outline-up-heading
    outline-backward-same-level outline-forward-same-level)
  "Movement commands that compare the starting line with the destination.")

(defconst emacsvox-test--outline-after-targets
  '(outline-insert-heading
    outline-show-only-headings outline-hide-entry outline-show-entry
    outline-hide-body outline-show-all outline-hide-subtree
    outline-hide-leaves outline-show-subtree outline-hide-sublevels
    outline-hide-other outline-show-branches outline-show-children)
  "Outline commands expected to use direct native after advice.")

(defconst emacsvox-test--foldout-after-targets
  '(foldout-zoom-subtree foldout-exit-fold)
  "Foldout commands expected to use direct native after advice.")

(ert-deftest emacsvox-outline-enables-only-for-emacsvox-source ()
  "Emacsvox Lisp sources automatically use Outline minor mode."
  (should
   (memq #'emacsvox-outline--enable-for-source emacs-lisp-mode-hook))
  (let ((emacs-lisp-mode-hook
         '(emacsvox-outline--enable-for-source)))
    (with-temp-buffer
      (setq buffer-file-name
            (expand-file-name "lisp/emacsvox-test-source.el"
                              emacsvox-directory))
      (emacs-lisp-mode)
      (should outline-minor-mode))
    (with-temp-buffer
      (setq buffer-file-name
            (expand-file-name "emacsvox-test-outside.el"
                              (file-name-directory
                               (directory-file-name emacsvox-directory))))
      (emacs-lisp-mode)
      (should-not outline-minor-mode))))

(ert-deftest emacsvox-outline-advice-is-directly-registered ()
  "Outline advice uses native advice directly."
  (dolist (target (append '(outline-cycle outline-cycle-buffer)
                          emacsvox-test--outline-navigation-targets))
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-test--outline-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should
   (advice-member-p
    #'emacsvox--advice-outline-flag-region-around
    'outline-flag-region)))

(ert-deftest emacsvox-outline-cycle-reads-the-heading-and-result-together ()
  "Cycling from body text should identify its heading and the resulting view."
  (dolist (messages '(nil t))
    (with-temp-buffer
      (outline-mode)
      (insert "Intro\n* Orchard\nApples\n** Market\nPears\n* Flowers\n")
      (goto-char (point-min))
      (search-forward "Apples")
      (let ((emacsvox-speak-messages messages)
            (emacsvox-last-message nil) (inhibit-message nil)
            (last-nonmenu-event ?t)
            (start (point)) id)
        (dolist (case '((hide-all "Folded" "close-object" folded)
                        (headings-only "Child headings" "open-object" expanded)
                        (show-all "All text" "open-object" expanded)))
          (pcase-let* ((`(,state ,description ,icon ,visibility) case)
                       (`(,wire ,plans . ,_) (emacsvox-test--command-output 'outline-cycle)))
            (should (= start (point)))
            (should (eq state (outline--cycle-state)))
            (should (< (string-match "^s\n" wire) (string-search icon wire)
                       (string-search "Orchard" wire) (string-search description wire)))
            (should-not (string-match-p "Apples\\|Market\\|Hide all\\|Only headings" wire))
            (should (= 1 (length plans)))
            (let* ((plan (car plans))
                   (context (emacsvox-aural-concrete-plan-context plan))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
              (should (eq 'outline (plist-get context :module)))
              (should (eq 'state-change (plist-get context :occasion)))
              (should (memq 'visibility-changed (plist-get facts :events)))
              (should (eq 'heading (plist-get facts :role)))
              (should (= 1 (plist-get facts :level)))
              (should (eq visibility (plist-get facts :visibility)))
              (unless id (setq id (emacsvox-aural-concrete-plan-object-id plan)))
              (should (equal id '(outline-heading 7)))
              (should (equal id (emacsvox-aural-concrete-plan-object-id plan))))))))))

(ert-deftest emacsvox-outline-cycle-keeps-protected-heading-text-out-of-feedback ()
  "Read the view without uncovering private heading text."
  (with-temp-buffer
    (outline-mode)
    (insert "* " (propertize "Orchard" 'secret t) "\nApples\n")
    (goto-char (point-max))
    (forward-line -1)
    (let* ((last-nonmenu-event ?t)
           (out (emacsvox-test--command-output 'outline-cycle)))
      (should (string-search "Folded" (car out)))
      (dolist (text (list (car out) (nth 2 out) (nth 3 out)))
        (should-not (string-search "Orchard" text))))))

(ert-deftest emacsvox-outline-cycle-buffer-reports-the-view-without-a-line ()
  "Read the whole view even when the current line has disappeared."
  (dolist (messages '(nil t))
    (with-temp-buffer
      (outline-mode)
      (insert "Intro\n* Orchard\nApples\n** Market\nPears\n* Flowers\n")
      (goto-char (point-min))
      (search-forward "Apples")
      (let ((emacsvox-speak-messages messages)
            (emacsvox-last-message nil) (inhibit-message nil)
            (start (point)))
        (dolist (case '((nil "Top level headings" "close-object" t t)
                        (nil "All headings" "open-object" t nil)
                        (nil "All text" "open-object" nil nil)
                        (2 "Showing headings through level 2" "close-object" t nil)
                        ((4) "Showing headings through level 4" "close-object" t nil)))
          (pcase-let* ((`(,prefix ,description ,icon ,body ,child) case)
                       (`(,wire ,plans . ,_)
                        (emacsvox-test--command-output 'outline-cycle-buffer prefix)))
            (should (= (point) start))
            (should (eq (and (invisible-p (1- (point))) t) body))
            (should (eq (and (invisible-p (save-excursion (1- (search-forward "Market")))) t)
                        child))
            (should (< (string-match "^s\n" wire) (string-search icon wire)
                       (string-search description wire)))
            (should-not (string-match-p "Apples\\|Orchard\\|Market\\|ellipses" wire))
            (should (= 1 (length plans)))
            (let ((context (emacsvox-aural-concrete-plan-context (car plans))))
              (should (eq (plist-get context :module) 'outline))
              (should (eq (plist-get context :occasion) 'state-change)))
            (should (memq 'visibility-changed
                          (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                     :events)))))))))

(ert-deftest emacsvox-outline-cycle-requires-a-heading ()
  "No heading means no success cue or reading of the surrounding prose."
  (dolist (command '(outline-cycle outline-cycle-buffer))
    (dolist (doc '("" "Intro\n" "Intro\n* Tree\nApples\n"))
      (unless (and (eq command 'outline-cycle-buffer) (string-search "Tree" doc))
        (with-temp-buffer
          (outline-mode)
          (insert doc)
          (goto-char (point-min))
          (let* ((emacsvox-speak-messages t)
                 (last-nonmenu-event ?t)
                 (out (emacsvox-test--command-output command)))
            (should (string-search "No heading here" (car out)))
            (should-not (string-match-p "Intro\\|object\\|headings" (car out)))
            (should (= 1 (length (cadr out))))
            (should (memq 'operation-failed
                          (plist-get (emacsvox-aural-concrete-plan-facts (caadr out))
                                     :events)))))))))

(ert-deftest emacsvox-outline-empty-heading-has-no-change-cue ()
  "A heading directly followed by its sibling has nothing to fold."
  (with-temp-buffer
    (outline-mode)
    (insert "* Only\n* Second\nApples\n")
    (goto-char (point-min))
    (let* ((last-nonmenu-event ?t)
           (out (emacsvox-test--command-output 'outline-cycle))
           (wire (car out)))
      (should-not (invisible-p (line-end-position)))
      (should (< (string-search "Only" wire) (string-search "No content" wire)))
      (should-not (string-match-p "open-object\\|close-object\\|Second" wire))
      (should-not (plist-get (emacsvox-aural-concrete-plan-facts (caadr out)) :events)))))

(ert-deftest emacsvox-outline-cycle-in-org-follows-the-visible-subtree ()
  "Some versions of Org keep the subtree folded on a second cycle."
  (require 'org)
  (require 'emacsvox)
  (require 'emacsvox-org)
  (with-temp-buffer
    (org-mode)
    (insert "* Orchard\nApples\n** Market\nPears\n")
    (goto-char (point-min))
    (let ((child (save-excursion (search-forward "Market") (1- (point))))
          (last-nonmenu-event ?t) (emacsvox-speak-messages nil))
      (emacsvox-test--command-output 'outline-cycle)
      (should (invisible-p child))
      (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-test--command-output 'outline-cycle))
                   (folded (invisible-p child))
                   (facts (emacsvox-aural-concrete-plan-facts (car plans))))
        (should (= 1 (length plans)))
        (should (string-search "Orchard" wire))
        (should (string-search (if folded "Folded" "Child headings") wire))
        (should (eq (plist-get facts :visibility) (if folded 'folded 'expanded)))
        (should (eq (not folded) (not (null (string-search "open-object" wire)))))
        (should (eq (not folded) (not (null (plist-get facts :events)))))))))

(ert-deftest emacsvox-outline-cycle-reads-the-clicked-heading ()
  "Clicking another heading leaves the cursor at its original location."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (outline-mode)
      (insert "* Orchard\nApples\n* Garden\nPears\n")
      (goto-char (point-min))
      (search-forward "Pears")
      (redisplay t)
      (let* ((start (point))
             (last-nonmenu-event (list 'mouse-2 (posn-at-point 5)))
             (wire (car (emacsvox-test--command-output 'outline-cycle))))
        (should (= start (point)))
        (should (invisible-p 12))
        (should (string-search "Orchard" wire))
        (should (string-search "Folded" wire))
        (should-not (string-match-p "Pears\\|Garden" wire))))))

(ert-deftest emacsvox-outline-hide-sublevels-uses-explicit-levels ()
  "Use the supplied depth and keep the fold cue when messages are off."
  (with-temp-buffer
    (outline-mode)
    (insert "* Tree\n** Pear\n*** Fruit\n**** Leaves\n")
    (goto-char (point-min))
    (let* ((emacsvox-speak-messages nil)
           (wire (car (emacsvox-test--command-output 'outline-hide-sublevels 3))))
      (should (string-search "close-object" wire))
      (should-not (string-search "Showing" wire))
      (should-not (invisible-p (1- (search-forward "Fruit"))))
      (should (invisible-p (1- (search-forward "Leaves")))))))

(ert-deftest emacsvox-outline-flag-region-calls-original-once ()
  "Flagging mirrors invisibility and preserves the original result."
  (with-temp-buffer
    (insert "heading\nbody\n")
    (let ((calls 0)
          observed)
      (should
       (eq
        (emacsvox--advice-outline-flag-region-around
         (lambda (&rest arguments)
           (cl-incf calls)
           (setq observed
                 (list arguments ems--voiceify-overlays
                       inhibit-read-only))
           (overlay-put (make-overlay 1 9) 'invisible 'outline)
           'flag-result)
         0 9 t)
        'flag-result))
      (should (= calls 1))
      (should (equal observed '((0 9 t) nil t)))
      (should (eq (get-text-property (point-min) 'invisible) 'outline))
      (should-not (get-text-property 9 'invisible)))))

(ert-deftest emacsvox-outline-flag-region-clears-invisibility ()
  "Unflagging removes the mirrored Outline invisibility property."
  (with-temp-buffer
    (insert "heading\n")
    (outline-flag-region (point-min) (point-max) t)
    (should (eq (get-text-property (point-min) 'invisible) 'outline))
    (outline-flag-region (point-min) (point-max) nil)
    (should-not (get-text-property (point-min) 'invisible))))

(ert-deftest emacsvox-outline-fold-in-org-preserves-descriptive-links ()
  "An Outline fold in Org leaves the link target hidden when reopened."
  (require 'org)
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (insert "* Heading\n[[*Heading][Label]]\n")
    (font-lock-ensure)
    (goto-char (point-min))
    (let ((start (line-end-position))
          (target (progn (search-forward "[[*") (1- (point)))))
      (should (invisible-p target))
      (outline-flag-region start (point-max) t)
      (outline-flag-region start (point-max) nil)
      (should (invisible-p target))
      (search-forward "Label")
      (should-not (invisible-p (1- (point)))))))

(ert-deftest emacsvox-foldout-advice-is-directly-registered ()
  "Optional Foldout advice uses native advice directly."
  (dolist (target emacsvox-test--foldout-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-foldout-zoom-feedback-preserves-content ()
  "Interactive Foldout zoom reports the heading and visible line count."
  (with-temp-buffer
    (insert "Heading\nBody\n")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'foldout-zoom-subtree)
          events)
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push (list 'icon icon) events)))
                ((symbol-function 'ems--this-line)
                 (lambda () "Heading"))
                ((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push (cons 'message
                               (cons format-string arguments))
                         events))))
        (emacsvox--advice-foldout-zoom-subtree-after))
      (should
       (equal
        (nreverse events)
        '((icon open-object)
          (message "Zoomed into outline %s containing %s lines"
                   "Heading" 2)))))))

(ert-deftest emacsvox-outline-spoken-sections-follow-native-heading-boundaries ()
  (with-temp-buffer
    (outline-mode)
    (insert "* Start\n* First\n** Child\nbody\n* Last\nend\n")
    (goto-char (point-min))
    (let (spoken)
      (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'emacsvox-speak-region)
                 (lambda (begin end) (setq spoken (string-trim-right
                                                  (buffer-substring begin end))))))
        (emacsvox-outline-speak-next-heading)
        (should (equal spoken "* First"))
        (emacsvox-outline-speak-forward-heading)
        (should (equal spoken "* Last\nend"))
        (emacsvox-outline-speak-backward-heading)
        (should (looking-at-p "\\* First"))
        (should (equal spoken "* First\n** Child\nbody"))
        (forward-char 2)
        (emacsvox-outline-speak-this-heading)
        (should (equal spoken "First"))))))

(ert-deftest emacsvox-outline-unfold-preserves-hidden-source-text ()
  "Opening an Outline subtree must keep independently hidden content private."
  (with-temp-buffer
    (outline-mode)
    (setq-local buffer-invisibility-spec '(secret outline))
    (insert "* Title\nBody " (propertize "private" 'invisible 'secret)
            " Last\n* Next")
    (goto-char (point-min))
    (outline-hide-subtree)
    (should (invisible-p 11))
    (should (equal (emacsvox-aural--feedback-copy (buffer-string))
                   "* Title\n* Next"))
    (outline-show-subtree)
    (should (eq (get-text-property 15 'invisible) 'secret))
    (should (equal (emacsvox-aural--feedback-copy
                    (emacsvox-aural-source-substring (point-min) (point-max)))
                   "* Title\nBody  Last\n* Next"))))

(ert-deftest emacsvox-outline-section-sound-follows-the-stop ()
  "The passage should carry its cue through interruption and bounded reading."
  (dolist (limit '(1 40000))
    (dolist (entry '((emacsvox-outline-speak-next-heading 0 "Flowers" "section")
                     (emacsvox-outline-speak-previous-heading 2 "Orchard" "section")
                     (emacsvox-outline-speak-forward-heading 0 "Flowers" "section")
                     (emacsvox-outline-speak-backward-heading 2 "Orchard" "section")
                     (emacsvox-outline-speak-this-heading 0 "Orchard" "select-object")))
      (ert-info ((format "%S, limit %d" (car entry) limit))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (outline-mode)
            (insert "* Orchard\nApples\n* Flowers\nPetals\n")
            (goto-char (point-min))
            (forward-line (nth 1 entry))
            (let* ((ems--large-text-size limit)
                   (out (emacsvox-test--command-output (car entry)))
                   (wire (car out))
                   (cue (string-search (nth 3 entry) wire)))
              (should (< (string-match "^s\n" wire) cue (string-search (nth 2 entry) wire)))
              (should-not (string-search (nth 3 entry) wire (1+ cue)))
              (should (eq (not (null (string-search "scroll" wire))) (= limit 1)))
              (should (looking-at-p (concat "\\* " (nth 2 entry)))))))))))

(ert-deftest emacsvox-outline-section-failed-or-declined ()
  "A failed move or declined reading must not play the successful section cue."
  (with-temp-buffer
    (outline-mode)
    (insert "* Orchard\nApples\n* Flowers\nPetals\n")
    (goto-char (point-min))
    (let ((out (emacsvox-test--command-output
                (lambda () (interactive)
                  (should-error (call-interactively #'emacsvox-outline-speak-backward-heading))))))
      (should-not (string-search "section" (car out))))
    (let ((emacsvox-outline-dont-query-before-speaking nil) asked)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (question) (setq asked question) nil)))
        (let ((wire (car (emacsvox-test--command-output 'emacsvox-outline-speak-next-heading))))
          (should (string-search "Flowers" asked))
          (should-not (string-search "section" wire))
          (should-not (string-search "Petals" wire))
          (should (looking-at-p "\\* Flowers")))))))

(ert-deftest emacsvox-outline-visibility-reports-the-affected-headings ()
  "Check the actual folds, queued sound and echo-area description."
  (skip-unless (display-graphic-p))
  (dolist (case '((outline-show-only-headings nil "Showing all headings" ("Market" "Flowers")
                                             ("Apples" "Lettuce" "Petals"))
                  (outline-hide-body nil "Body text hidden" ("Market" "Flowers")
                                     ("Apples" "Lettuce" "Petals"))
                  (outline-hide-other nil "top-level headings" ("Market" "Flowers" "Lettuce")
                                      ("Apples" "Petals"))
                  (outline-hide-sublevels 1 "through level 1" ("Orchard" "Flowers")
                                          ("Apples" "Market" "Lettuce" "Petals"))
                  (outline-hide-leaves nil "in this subtree" ("Market" "Petals")
                                       ("Apples" "Lettuce"))
                  (outline-show-branches nil "all subheadings" ("Market" "Lettuce") nil)))
    (ert-info ((format "%s" (car case)))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (outline-mode)
          (insert "Intro\n* Orchard\nApples\n** Market\nLettuce\n* Flowers\nPetals\n")
          (goto-char (point-min))
          (forward-line (if (eq (car case) 'outline-hide-other) 3 1))
          (when (eq (car case) 'outline-show-only-headings) (outline-hide-subtree))
          (let* ((emacsvox-speak-messages t)
                 (inhibit-message nil) (emacsvox-last-message nil)
                 (out (emacsvox-test--command-output (car case) (cadr case)))
                 (wire (car out))
                 (icon (if (eq (car case) 'outline-show-branches) "open-object" "close-object")))
            (dolist (word (cons "Intro" (nth 3 case)))
              (goto-char (point-min))
              (should-not (invisible-p (1- (search-forward word)))))
            (dolist (word (nth 4 case))
              (goto-char (point-min))
              (should (invisible-p (1- (search-forward word)))))
            (should (string-search (nth 2 case) wire))
            (should (< (string-match "^s\n" wire) (string-search icon wire)
                       (string-search (nth 2 case) wire)))
            (should (= 1 (length (cadr out))))
            (let ((context (emacsvox-aural-concrete-plan-context (caadr out))))
              (should (eq (plist-get context :module) 'outline))
              (should (eq (plist-get context :occasion) 'state-change)))))))))

(ert-deftest emacsvox-outline-navigation-reports-the-heading-reached ()
  "Movement to equal titles should keep their depths, states and identities."
  (dolist (minor '(nil t))
    (with-temp-buffer
      (if (not minor) (outline-mode)
        (text-mode)
        (outline-minor-mode 1)
        (setq-local outline-regexp "[*]+" outline-heading-alist '(("**" . 4))))
      (insert "* Trees\n** Market\nApples\n** Market\nPears\n")
      (goto-char (point-min))
      (forward-line 1)
      (outline-hide-subtree)
      (goto-char (point-min))
      (let (ids)
        (dolist (command '(outline-next-visible-heading outline-next-visible-heading
                           outline-previous-visible-heading))
          (let* ((out (emacsvox-test--command-output command))
                 (wire (car out))
                 (plan (car (cadr out)))
                 (context (emacsvox-aural-concrete-plan-context plan))
                 (facts (emacsvox-aural-concrete-plan-facts plan))
                 (closed (invisible-p (line-end-position))))
            (should (looking-at-p "\\*\\* Market"))
            (should (eq (plist-get context :module) 'outline))
            (should (eq (plist-get context :occasion) 'navigation))
            (should (eq (plist-get facts :role) 'heading))
            (should (memq 'focus-entered (plist-get facts :events)))
            (should (= (plist-get facts :level) (if minor 4 2)))
            (should (eq (plist-get facts :visibility) (if closed 'folded 'expanded)))
            (should (equal (and (memq 'folded (plist-get facts :states)) t)
                           (and closed t)))
            (should (< (string-match "^s\n" wire) (string-search "section" wire)
                       (string-search "Market" wire)))
            (should (= (length (cadr out)) 1))
            (push (emacsvox-aural-concrete-plan-object-id plan) ids)))
        (should (car ids))
        (should (equal (car ids) (nth 2 ids)))
        (should-not (equal (car ids) (nth 1 ids)))))))

(ert-deftest emacsvox-outline-org-heading-movement-in-both-directions ()
  "Use Org's heading and Outline's sound when Org handles the move."
  (require 'org)
  (require 'emacsvox)
  (require 'emacsvox-org)
  (with-temp-buffer
    (org-mode)
    (insert "* Orchard\nFruit\n** Market\nApples\n")
    (goto-char (point-min))
    (font-lock-ensure)
    (dolist (step '((outline-next-visible-heading "Market" 2)
                    (outline-previous-visible-heading "Orchard" 1)
                    (org-next-visible-heading "Market" 2)))
      (pcase-let* ((`(,command ,title ,level) step)
                   (`(,wire ,plans . ,_) (emacsvox-test--command-output command))
                   (native (eq command 'org-next-visible-heading)))
        (should (string-search title (thing-at-point 'line t)))
        (should (string-search title wire))
        (should (string-search (if native "/large-movement." "/section.") wire))
        (should-not (string-search (if native "/section." "/large-movement.") wire))
        (should (= 1 (length plans)))
        (let ((plan (car plans)))
          (should (eq 'org (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
          (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
            (should (eq 'heading (plist-get facts :role)))
            (should (memq 'focus-entered (plist-get facts :events)))
            (should (= level (plist-get facts :level)))))))))

(ert-deftest emacsvox-outline-report-the-heading-boundary-without-a-section-cue ()
  "Compare actual point with repeated steps, signed counts and an empty file."
  (require 'org)
  (require 'emacsvox)
  (require 'emacsvox-org)
  (dolist (mode '(outline-mode org-mode))
    (dolist (case '((outline-previous-visible-heading nil nil "No previous heading")
                    (outline-next-visible-heading -1 nil "No previous heading")
                    (outline-previous-heading nil nil "No previous heading")
                    (emacsvox-outline-speak-previous-heading nil nil "No previous heading")
                    (outline-next-visible-heading 7 nil "No next heading")
                    (outline-next-visible-heading nil t "No next heading")
                    (outline-previous-visible-heading -1 t "No next heading")
                    (outline-next-heading nil t "No next heading")
                    (emacsvox-outline-speak-next-heading nil t "No next heading")))
      (pcase-let ((`(,command ,prefix ,last ,expected) case))
        (dolist (text '("* Trees\nApples\n* Market\nPears\n" "Intro\n" ""))
          (with-temp-buffer
            (funcall mode)
            (insert text)
            (goto-char (point-min))
            (when last (forward-line 2))
            (let ((emacsvox-speak-messages nil))
              (dotimes (_ 2)
                (pcase-let ((`(,wire ,plans . ,_)
                             (emacsvox-test--command-output command prefix)))
                  (should (string-search expected wire))
                  (should-not (string-match-p "Trees\\|Market\\|Intro\\|/section[.]" wire))
                  (should (= 1 (length plans)))
                  (should (equal '(operation-failed)
                                 (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                            :events))))))))))
    (with-temp-buffer
      (funcall mode)
      (insert "* Trees\nApples\n* Market\nPears\n")
      (goto-char (point-max))
      (let ((wire (car (emacsvox-test--command-output 'outline-previous-visible-heading 9))))
        (should (bobp))
        (should (string-search "Trees" wire))
        (should (string-search "/section." wire))
        (should-not (string-search "No previous" wire))))))

(ert-deftest emacsvox-outline-repeat-previous-section-does-not-insert-text ()
  "Press p twice after the Outline prefix and reach the first section."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (outline-mode)
      (insert "* First\nApples\n* Second\nGrapes\n* Third\nPears\n")
      (goto-char (point-min))
      (forward-line 4)
      (let ((source (buffer-string))
            (repeat-mode t)
            (repeat-echo-function #'ignore)
            (repeat-exit-timeout nil)
            (repeat-in-progress nil))
        (add-hook 'post-command-hook #'repeat-post-hook nil t)
        (unwind-protect
            (let ((output (emacsvox-test--command-output
                           (lambda () (interactive)
                             (execute-kbd-macro (kbd "C-c p p"))))))
              (should (equal (buffer-string) source))
              (should (bobp))
              (should (string-search "Apples" (car output))))
          (repeat-exit))))))

(ert-deftest emacsvox-outline-navigation-respects-programmatic-movement ()
  "A movement used by another command must not start reading a heading."
  (with-temp-buffer
    (outline-mode)
    (insert "* Trees\n** Market\n")
    (goto-char (point-min))
    (let ((out (emacsvox-test--command-output
                (lambda () (interactive) (outline-next-visible-heading 1)))))
      (should (looking-at-p "\\*\\* Market"))
      (should-not (cadr out)))))

(provide 'emacsvox-outline-tests)
;;; emacsvox-outline-tests.el ends here
