;;; emacsvox-org-srs-tests.el --- Org-srs speech tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Unit coverage for the optional Org-srs integration.  These tests stub the
;; package API so the core Emacsvox suite does not require Org-srs to be
;; installed.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'org)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-org-srs.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  (load module nil nil))

(defmacro emacsvox-test--capture-org-srs-submissions (&rest body)
  "Evaluate BODY and return Org-srs submissions in call order."
  (declare (indent 0) (debug t))
  `(let (captured)
     (cl-letf (((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push (cons content arguments) captured))))
       ,@body)
     (nreverse captured)))

(defun emacsvox-test--activate-org-srs-mode ()
  "Activate Org mode without unrelated full-startup speech setup."
  (let ((org-mode-hook
         (remove #'emacsvox-org-mode-setup (copy-sequence org-mode-hook))))
    (org-mode)))

(ert-deftest emacsvox-org-srs-provider-registers-review-semantics ()
  "Org-srs semantic vocabulary and compatibility fragment are registered."
  (dolist (semantic
           '(learning-session learning-item learning-phase learning-item-kind
             learning-rating learning-next-interval learning-pending-count
             learning-session-started learning-question-presented
             learning-answer-revealed learning-item-rated
             learning-session-finished learning-session-stopped))
    (should (emacsvox-aural-semantic semantic)))
  (should (gethash 'org-srs-review-feedback
                   emacsvox-aural-module-fragment-registry)))

(ert-deftest emacsvox-org-srs-card-selects-front-and-back-correctly ()
  "Normal and reversed cards speak the visible side, then the hidden side."
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (insert "* Front\nWhat is the capital?\n* Back\nCanberra\n")
    (let ((front (cons (point-min)
                       (save-excursion
                         (goto-char (point-min))
                         (search-forward "* Back")
                         (line-beginning-position))))
          (back (cons (save-excursion
                        (goto-char (point-min))
                        (search-forward "* Back")
                        (line-beginning-position))
                      (point-max))))
      (cl-letf (((symbol-function 'org-srs-item-card-regions)
                 (lambda () (cl-values front back))))
        (should (equal (emacsvox-org-srs--card-content 'back nil)
                       "What is the capital?"))
        (should (equal (emacsvox-org-srs--card-content 'back t)
                       "Canberra"))
        (should (equal (emacsvox-org-srs--card-content 'front nil)
                       "Canberra"))
        (should (equal (emacsvox-org-srs--card-content 'front t)
                       "What is the capital?"))))))

(ert-deftest emacsvox-org-srs-cloze-question-hides-answer-and-metadata ()
  "Cloze questions expose the hint but neither answer nor SRS log drawer."
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (insert "* Capitals\nThe capital is {{1}{Canberra}{city}}.\n"
            ":SRSITEMS:\nsecret scheduling data\n:END:\n")
    (let* ((start (save-excursion
                    (goto-char (point-min))
                    (search-forward "{{")
                    (- (point) 2)))
           (end (save-excursion
                  (goto-char start)
                  (search-forward "}}")
                  (point))))
      (cl-letf (((symbol-function 'org-srs-item-cloze-collect)
                 (lambda (&rest _)
                   (list (list 1 start end "Canberra" "city"))))
                ((symbol-function 'org-srs-item-cloze-visibility)
                 (lambda () nil)))
        (let ((question (emacsvox-org-srs--cloze-question '(1))))
          (should (string-match-p "\\[blank, hint: city\\]" question))
          (should-not (string-match-p "Canberra" question))
          (should-not (string-match-p "secret scheduling" question)))
        (should (equal (emacsvox-org-srs--cloze-answer '(1))
                       "Canberra"))))))

(ert-deftest emacsvox-org-srs-annotated-titles-keep-the-card-role ()
  "An Org heading can be a question or an answer without changing its source."
  (require 'emacsvox-test-speech)
  (require 'emacsvox-org)
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (insert "* Capital of Australia?\nCanberra\n")
    (goto-char (point-min))
    (emacsvox-org-refresh-aural-heading)
    (let* ((title (cons (point-min) (line-end-position)))
           (body (cons (line-beginning-position 2) (point-max)))
           (heading (get-text-property (point) emacsvox-aural-facts-property))
           (emacsvox-org-srs--session-active-p nil)
           (emacsvox-org-srs--pending-result nil))
      (should (eq (plist-get heading :role) 'heading))
      (cl-letf (((symbol-function 'org-srs-item-card-regions)
                 (lambda () (cl-values title body)))
                ((symbol-function 'org-srs-review-upcoming-items) #'ignore)
                ((symbol-function 'org-srs-review-add-hook-once) #'ignore))
        (dolist (side '(back front))
          (dolist (phase '(question answer))
            (let ((expected (if (eq side 'back)
                                (if (eq phase 'question) "Australia" "Canberra")
                              (if (eq phase 'question) "Canberra" "Australia"))))
              (dolist (command
                       (list (lambda ()
                               (interactive)
                               (if (eq phase 'question)
                                   (emacsvox-org-srs--before-confirm 'card side)
                                 (emacsvox-org-srs--after-review 'card side)))
                             #'emacsvox-org-srs-speak-current))
                (pcase-let* ((`(,wire (,plan) ,history ,log)
                              (emacsvox-test--command-output command))
                             (facts (emacsvox-aural-concrete-plan-facts plan)))
                  (should (string-search expected wire))
                  (should (string-search expected history))
                  (when (eq phase 'question)
                    (should-not (string-search
                                 (if (eq side 'back) "Canberra" "Australia")
                                 (concat wire history log))))
                  (should (eq (plist-get facts :role) 'learning-item))
                  (should (memq (if (eq phase 'question)
                                    'learning-question-presented
                                  'learning-answer-revealed)
                                (plist-get facts :events)))
                  (should (eq (plist-get facts :learning-phase) phase))
                  (should (eq (plist-get facts :learning-item-kind) 'card))
                  (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan)
                                         :module)
                              'org-srs)))))))
        (should (equal heading (get-text-property (point) emacsvox-aural-facts-property)))
        (should (eq (get-text-property (point) emacsvox-aural-module-property) 'org))))))

(ert-deftest emacsvox-org-srs-question-starts-accessible-review ()
  "The first question combines session state and semantic item facts."
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (let ((emacsvox-org-srs--session-active-p nil)
          (emacsvox-org-srs--pending-result nil))
      (cl-letf (((symbol-function 'emacsvox-org-srs--item-content)
                 (lambda (&rest _) "Capital of Australia?"))
                ((symbol-function 'org-srs-review-upcoming-items)
                 (lambda (&rest _) '(one two)))
                ((symbol-function 'org-srs-review-add-hook-once)
                 (lambda (&rest _) nil)))
        (pcase-let* ((submissions
                      (emacsvox-test--capture-org-srs-submissions
                        (emacsvox-org-srs--before-confirm 'card 'back)))
                     (`((,content . ,arguments)) submissions)
                     (facts (plist-get arguments :facts)))
          (should
           (equal content
                  "Review started. 2 items pending. Question: Capital of Australia?"))
          (should (eq (plist-get facts :role) 'learning-item))
          (should (equal (plist-get facts :events)
                         '(learning-question-presented
                           learning-session-started)))
          (should (eq (plist-get facts :learning-phase) 'question))
          (should (= (plist-get facts :learning-pending-count) 2))
          (should emacsvox-org-srs-review-mode)
          (should (eq org-srs-item-confirm
                      #'org-srs-item-confirm-command)))))))

(ert-deftest emacsvox-org-srs-reveal-reads-the-unfolded-answer-once ()
  "Run Org SRS confirmation with its own Front and Back subheadings."
  (skip-unless (locate-library "org-srs-item-card"))
  (require 'org-srs-item-card)
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (insert "* Australia\n** Front\nCapital city?\n** Back\nCanberra\n")
    (goto-char (point-min))
    (let ((emacsvox-org-srs--session-active-p nil)
          (emacsvox-org-srs--pending-result nil)
          (emacsvox-org-srs-announce-pending-count nil)
          (org-srs-item-confirm #'org-srs-item-confirm-command)
          (answer (save-excursion (search-forward "Canberra") (1- (point)))))
      (setq-local org-srs-review-item '((card back)))
      (setq-local org-srs-review-continue-hook '(t))
      (let ((question (emacsvox-test--command-output
                       (lambda () (interactive) (org-srs-item-review 'card 'back)))))
        (should (string-search "Capital city" (car question)))
        (should-not (string-search "Canberra" (car question))))
      (should (invisible-p answer))
      (pcase-let* ((`(,wire (,plan) ,history . ,_)
                    (emacsvox-test--command-output (key-binding (kbd "C-c C-c"))))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
        (should-not (invisible-p answer))
        (should (string-search "Canberra" wire))
        (should (string-search "Canberra" history))
        (should-not (string-search "Capital city" wire))
        (should (equal (plist-get facts :events) '(learning-answer-revealed)))))))

(ert-deftest emacsvox-org-srs-repeat-stays-with-the-reviewed-entry ()
  "Moving to a subheading or widening must not substitute another card."
  (skip-unless (and (locate-library "org-srs-item-card")
                    (locate-library "org-srs-item-cloze")))
  (require 'org-srs-item-card)
  (require 'org-srs-item-cloze)
  (require 'emacsvox-test-speech)
  (dolist (item '((card back) (cloze 1)))
    (with-temp-buffer
      (emacsvox-test--activate-org-srs-mode)
      (insert "* Earlier\nUnrelated question\n"
              (if (eq (car item) 'card)
                  "* Australia\n** Front\nCapital city?\n** Back\nCanberra\n"
                "* Australia\nCapital city? {{1}{Canberra}}\n")
              "* Later\n{{1}{Unrelated answer}}\n")
      (goto-char (point-min))
      (forward-line 2)
      (let ((emacsvox-org-srs--session-active-p nil)
            (emacsvox-org-srs--pending-result nil)
            (emacsvox-org-srs-announce-pending-count nil)
            (org-srs-item-confirm #'org-srs-item-confirm-command)
            (org-srs-item-cloze-centered-in-review-p nil))
        (setq-local org-srs-review-item (list item))
        (setq-local org-srs-review-continue-hook '(t))
        (emacsvox-test--command-output
         (lambda () (interactive) (apply #'org-srs-item-review item)))
        (should (buffer-narrowed-p))
        (goto-char (point-min))
        (search-forward "Capital")
        (let* ((here (point))
               (question (emacsvox-test--command-output (key-binding (kbd "C-c C-l")))))
          (should (string-search "Capital city" (car question)))
          (should-not (string-search "Canberra" (car question)))
          (should (= (point) here))
          (should (buffer-narrowed-p))
          ;; Reveal from inside the question, without returning to the title.
          (let ((answer (emacsvox-test--command-output (key-binding (kbd "C-c C-c")))))
            (should (string-search "Canberra" (car answer)))
            (should-not (string-search "Capital city" (car answer)))
            (should (= (point) here))
            (should (buffer-narrowed-p))
            (save-excursion
              (search-forward "Canberra")
              (should-not (invisible-p (1- (point)))))))
        (widen)
        (goto-char (point-max))
        (forward-line -1)
        (dolist (key '("C-c C-c" "C-c C-l"))
          (let* ((here (point))
                 (output (emacsvox-test--command-output (key-binding (kbd key)))))
            (should (string-search "Canberra" (car output)))
            (should (length= (cadr output) 1))
            (dolist (text (cons (car output) (cddr output)))
              (should-not (string-search "Unrelated" text)))
            (should (= (point) here))
            (should-not (buffer-narrowed-p))))))))

(ert-deftest emacsvox-org-srs-reveal-speaks-only-the-answer ()
  "Answer reveal produces one ordered semantic answer submission."
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (cl-letf (((symbol-function 'emacsvox-org-srs--item-content)
               (lambda (_type _args answer-p)
                 (if answer-p "Canberra" "Capital of Australia?"))))
      (pcase-let* ((submissions
                    (emacsvox-test--capture-org-srs-submissions
                      (emacsvox-org-srs--after-review 'card 'back)))
                   (`((,content . ,arguments)) submissions)
                   (facts (plist-get arguments :facts)))
        (should (equal content "Answer: Canberra"))
        (should (equal (plist-get facts :events)
                       '(learning-answer-revealed)))
        (should (eq (plist-get facts :learning-phase) 'answer))
        (should (eq (plist-get arguments :delivery-policy) 'ordered))))))

(ert-deftest emacsvox-org-srs-rating-is-combined-with-next-question ()
  "Rating and due interval wait for, and prefix, the next question."
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (cl-progv '(org-srs-review-rating org-srs-review-item)
        '(:good ((card back) "id"))
      (let ((emacsvox-org-srs--session-active-p t)
            (emacsvox-org-srs--pending-result nil))
        (cl-letf (((symbol-function 'org-srs-item-due-time)
                   (lambda (&rest _) '(172800 0 0 0)))
                  ((symbol-function 'org-srs-time-now)
                   (lambda () '(0 0 0 0)))
                  ((symbol-function 'org-srs-time-difference)
                   (lambda (&rest _) 172800))
                  ((symbol-function 'emacsvox-org-srs--item-content)
                   (lambda (&rest _) "Next question"))
                  ((symbol-function 'org-srs-review-add-hook-once)
                   (lambda (&rest _) nil)))
          (emacsvox-org-srs--after-rate)
          (should (equal (plist-get emacsvox-org-srs--pending-result :text)
                         "Good. Next review in 2 days."))
          (pcase-let* ((submissions
                        (emacsvox-test--capture-org-srs-submissions
                          (emacsvox-org-srs--before-confirm 'card 'back)))
                       (`((,content . ,arguments)) submissions)
                       (facts (plist-get arguments :facts)))
            (should
             (equal content
                    "Good. Next review in 2 days. Question: Next question"))
            (should (equal (plist-get facts :events)
                           '(learning-question-presented learning-item-rated)))
            (should (eq (plist-get facts :learning-rating) 'good))
            (should (= (plist-get facts :learning-next-interval) 172800))
            (should-not emacsvox-org-srs--pending-result)))))))

(ert-deftest emacsvox-org-srs-finish-includes-final-rating ()
  "The last rating and completion are spoken in one transaction."
  (let ((emacsvox-org-srs--session-active-p t)
        (emacsvox-org-srs--pending-result
         '(:event learning-item-rated :rating easy :interval 86400
           :text "Easy. Next review in 1 day.")))
    (pcase-let* ((submissions
                  (emacsvox-test--capture-org-srs-submissions
                    (emacsvox-org-srs--finish)))
                 (`((,content . ,arguments)) submissions)
                 (facts (plist-get arguments :facts)))
      (should (equal content
                     "Easy. Next review in 1 day. Review complete."))
      (should (eq (plist-get facts :role) 'learning-session))
      (should (equal (plist-get facts :events)
                     '(learning-session-finished learning-item-rated)))
      (should-not emacsvox-org-srs--session-active-p)
      (should-not emacsvox-org-srs--pending-result))))

(ert-deftest emacsvox-org-srs-annotated-question-failure-keeps-rating-blocked ()
  "A failed question can leave the review keys active before confirmation starts."
  (with-temp-buffer
    (let ((emacsvox-org-srs--session-active-p nil)
          (emacsvox-org-srs--pending-result nil)
          (emacsvox-org-srs-announce-pending-count nil))
      (cl-letf (((symbol-function 'org-srs-review-add-hook-once) #'ignore)
                ((symbol-function 'org-srs-item-confirm-pending-p) #'ignore)
                ((symbol-function 'emacsvox-org-srs--item-content)
                 (lambda (&rest _) "Capital of Australia?"))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (error "Unavailable speaker")))
                ((symbol-function 'org-srs-review-rate-good)
                 (lambda () (interactive) (ert-fail "Rated a hidden answer"))))
        (should-error (emacsvox-org-srs--before-confirm 'card 'back))
        (should emacsvox-org-srs-review-mode)
        (should-error (call-interactively (key-binding "3")) :type 'user-error)))))

(ert-deftest emacsvox-org-srs-rating-requires-answer-reveal ()
  "Numeric rating commands reject a still-hidden answer."
  (cl-letf (((symbol-function 'org-srs-item-confirm-pending-p)
             (lambda (&rest _) t)))
    (should-error (emacsvox-org-srs-rate-good) :type 'user-error)))

(ert-deftest emacsvox-org-srs-quit-does-not-speak-hidden-answer ()
  "Confirmation cleanup during quit cannot expose the hidden answer."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'org-srs-review-quit)
          (emacsvox-org-srs--session-active-p t))
      (pcase-let* ((submissions
                    (emacsvox-test--capture-org-srs-submissions
                      (emacsvox-org-srs--around-quit
                       (lambda ()
                         (emacsvox-org-srs--after-review 'card 'back)))))
                   (`((,content . ,arguments)) submissions)
                   (facts (plist-get arguments :facts)))
        (should (equal content "Review stopped."))
        (should (equal (plist-get facts :events)
                       '(learning-session-stopped)))
        (should-not emacsvox-org-srs--session-active-p)))))

(ert-deftest emacsvox-org-srs-leaving-review-retires-the-item ()
  "A repeat after leaving review must not read an unrelated Org entry."
  (dolist (module '(org inherited))
    (with-temp-buffer
      (emacsvox-test--activate-org-srs-mode)
      (insert "* Capital?\nCanberra\n* New topic\nBread\n")
      (goto-char (point-min))
      (if (eq module 'inherited)
          (kill-local-variable 'emacsvox-aural-module)
        (setq-local emacsvox-aural-module module))
      (let ((previous emacsvox-aural-module)
            (emacsvox-org-srs--session-active-p nil)
            (emacsvox-org-srs--pending-result nil)
            (emacsvox-org-srs-announce-pending-count nil)
            (ems--interactive-fn-name 'org-srs-review-quit)
            leave)
        (cl-letf (((symbol-function 'org-srs-review-add-hook-once)
                   (lambda (_hook function &rest _) (setq leave function)))
                  ((symbol-function 'org-srs-item-card-regions)
                   (lambda () (list '(1 . 11) '(12 . 20)))))
          (emacsvox-test--capture-org-srs-submissions
            (emacsvox-org-srs--before-confirm 'card 'back)
            (should (eq emacsvox-aural-module 'org-srs))
            (emacsvox-org-srs-review-mode 1)
            (emacsvox-org-srs--after-review 'card 'back)
            (emacsvox-org-srs--around-quit leave))
          (forward-line 2)
          (should-not emacsvox-org-srs-review-mode)
          (should-error (emacsvox-org-srs-speak-current) :type 'user-error)
          (should-not emacsvox-org-srs--phase)
          (should (eq previous emacsvox-aural-module))
          (should (eq (local-variable-p 'emacsvox-aural-module)
                      (eq module 'org))))))))

(ert-deftest emacsvox-org-srs-log-movement-is-not-table-navigation ()
  "Advancing the review log is silent.  A later field move still speaks."
  (skip-unless (locate-library "org-srs-table"))
  (require 'org-srs-table)
  (require 'emacsvox-org)
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (insert "| * | Old |\n|   | New |\n")
    (goto-char (point-min))
    (let* ((emacsvox-org-table-after-movement-function
            #'emacsvox-org-table-speak-current-element)
           (output (emacsvox-test--command-output
                    (lambda () (interactive) (org-srs-table-forward-star)))))
      (should (equal (org-table-get 2 1) "*"))
      (should-not (cadr output))
      (should-not (string-match-p "^[qaps] " (car output)))
      (goto-char (point-min))
      (search-forward "Old")
      (let ((navigation (emacsvox-test--command-output 'org-table-next-row)))
        (should (string-search "New" (car navigation)))
        (should (= 1 (length (cadr navigation))))))))

(ert-deftest emacsvox-org-srs-creation-announces-only-the-result ()
  "Word echo should skip the generated drawer and the scheduling table."
  (skip-unless (and (display-graphic-p) (locate-library "org-srs")))
  (require 'org-srs)
  (require 'emacsvox-org)
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (insert "* Capital?\n:PROPERTIES:\n:ID: card-test\n:END:\nCanberra\n")
    (goto-char (point-min))
    (let ((org-id-track-globally nil)
          (emacsvox-word-echo t)
          (post-self-insert-hook '(emacsvox-post-self-insert-hook)))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "card")))
        (pcase-let* ((`(,wire ,plans ,history . ,_)
                      (emacsvox-test--command-output 'org-srs-item-create)))
          (should (string-search ":SRSITEMS:" (buffer-string)))
          (should (string-search "item created" wire))
          (should-not (string-match-p "\\_<\\(SRSITEMS\\|back\\|space\\)\\_>"
                                      (concat wire history)))
          (should (= (length plans) 1))
          (should (equal (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                    :events)
                         '(learning-item-created))))))))

(ert-deftest emacsvox-org-srs-postpone-advances-the-review ()
  "Postponing interactively should change the date and continue the review."
  (skip-unless (locate-library "org-srs-review"))
  (require 'org-srs-review)
  (with-temp-buffer
    (emacsvox-test--activate-org-srs-mode)
    (insert "| ! | timestamp            | rating |\n"
            "|---+----------------------+--------|\n"
            "|   | 2020-01-01T00:00:00Z |        |\n"
            "| * | 2020-01-01T00:01:00Z |        |\n")
    (goto-char (point-min))
    (setq-local org-srs-review-continue-hook '(t))
    (let ((emacsvox-org-srs--session-active-p t)
          (emacsvox-org-srs--pending-result nil)
          (later (time-add (current-time) (days-to-time 3))))
      (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) later))
                ((symbol-function 'org-srs-review-next) #'emacsvox-org-srs--finish))
        (require 'emacsvox-test-speech)
        (pcase-let* ((`(,wire (,plan) ,history ,_)
                      (emacsvox-test--command-output 'org-srs-review-postpone))
                     (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (equal (org-srs-item-due-timestamp) (org-srs-timestamp later)))
          (should (string-search "Item postponed." wire))
          (should (string-search "Review complete." wire))
          (should (string-search "/task-done." wire))
          (should (eq 'learning-session (plist-get facts :role)))
          (should (equal (plist-get facts :events)
                         '(learning-session-finished learning-item-postponed)))
          (should (string-search "learning-item-postponed" history))
          (should-not emacsvox-org-srs--pending-result))))))

(ert-deftest emacsvox-org-srs-failed-actions-do-not-reach-the-next-review ()
  "A rejected operation must not be reported by a later review."
  (dolist (command '(org-srs-review-undo org-srs-review-undo-redo
                     org-srs-review-suspend org-srs-review-postpone))
    (let ((emacsvox-org-srs--pending-result nil)
          (emacsvox-org-srs--session-active-p nil)
          (wrapper (pcase command
                     ('org-srs-review-undo #'emacsvox-org-srs--around-undo)
                     ('org-srs-review-undo-redo #'emacsvox-org-srs--around-redo)
                     ('org-srs-review-suspend #'emacsvox-org-srs--around-suspend)
                     ('org-srs-review-postpone #'emacsvox-org-srs--around-postpone))))
      (let ((ems--interactive-fn-name command))
        (should-error (funcall wrapper (lambda () (user-error "Unavailable")))
                      :type 'user-error))
      (let ((results (emacsvox-test--capture-org-srs-submissions
                       (emacsvox-org-srs--finish))))
        (should (equal (mapcar #'car results) '("Review complete.")))))))

(ert-deftest emacsvox-org-srs-secondary-feedback-is-target-aware ()
  "Nested calls cannot substitute their own success for the direct command."
  (let ((ems--interactive-fn-name 'org-srs-review-postpone)
        (emacsvox-org-srs--pending-result nil)
        (emacsvox-org-srs--session-active-p t))
    (let ((results
           (emacsvox-test--capture-org-srs-submissions
             (emacsvox-org-srs--around-postpone
              (lambda ()
                (emacsvox-org-srs--around-suspend #'emacsvox-org-srs--finish))))))
      (should (equal (mapcar #'car results) '("Item postponed. Review complete.")))
      (should-not emacsvox-org-srs--pending-result))))

(ert-deftest emacsvox-org-srs-command-hint-follows-the-first-question ()
  "Keep the echo visible and the actual key in the first question only."
  (skip-unless (locate-library "org-srs-item-card"))
  (require 'org-srs-item-card)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (dolist (state '(first later quiet))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-test--activate-org-srs-mode)
        (insert "* Capital city?\nCanberra\n")
        (goto-char (point-min))
        (let* ((emacsvox-org-srs--session-active-p (eq state 'later))
               (emacsvox-org-srs--pending-result nil)
               (emacsvox-org-srs-announce-pending-count nil)
               (org-srs-item-confirm #'org-srs-item-confirm-command)
               (emacsvox-speak-messages (not (eq state 'quiet)))
               (emacsvox-last-message nil)
               (inhibit-message nil)
               (map (copy-keymap emacsvox-org-srs-review-mode-map))
               (minor-mode-overriding-map-alist
                (cons (cons 'emacsvox-org-srs-review-mode map)
                      minor-mode-overriding-map-alist)))
          (keymap-unset map "C-c C-c")
          (keymap-set map "C-c v" #'org-srs-item-confirm-command)
          (setq-local org-srs-review-item '((card back))
                      org-srs-review-continue-hook '(t))
          (let* ((out (emacsvox-test--command-output
                       (lambda () (interactive) (org-srs-item-review 'card 'back))))
                 (wire (car out)))
            (should (string-search "Capital city" wire))
            (should (length= (cadr out) 1))
            (when (display-graphic-p)
              (should (equal (current-message) "Continue with C-c v")))
            (if (eq state 'first)
                (should (string-search "Continue with C-c v" wire
                                       (string-search "Capital city" wire)))
              (should-not (string-search "Continue with" wire)))))))))

(ert-deftest emacsvox-org-srs-review-reads-the-displayed-blank-until-reveal ()
  "Review a partial field, a line and a table without giving away the answer."
  (skip-unless (locate-library "org-srs-item-cloze"))
  (require 'org-srs-item-cloze)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (dolist (table '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-test--activate-org-srs-mode)
        (insert "* Cities\n"
                (if table "| Capital | " "Capital ")
                "{{1}{Canberra}{city}}"
                (if table " | " " and ")
                "{{2}{Kiwi}}" (if table " |\n" ".\n"))
        (let ((emacsvox-org-srs--session-active-p nil)
              (emacsvox-org-srs--pending-result nil)
              (emacsvox-org-srs-announce-pending-count nil)
              (org-srs-item-confirm #'org-srs-item-confirm-command)
              (org-srs-item-cloze-centered-in-review-p nil)
              (org-srs-item-cloze-visibility nil)
              (emacsvox-speak-messages nil)
              (source (buffer-substring-no-properties (point-min) (point-max)))
              (reader emacsvox-speak--reading-transform-function))
          (setq-local org-srs-review-item '((cloze 1))
                      org-srs-review-continue-hook '(t))
          (goto-char (point-min))
          (dolist (name '("Canberra" "city"))
            (search-forward name)
            (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
          (goto-char (point-min))
          (let ((out (emacsvox-test--command-output
                      (lambda () (interactive) (org-srs-item-review 'cloze 1)))))
            (emacsvox-test--check-live-only out "city")
            (should-not (string-search "Canberra" (prin1-to-string out))))
          (goto-char (point-min))
          (search-forward "Can")
          (let* ((here (point))
                 (readers
                  (append
                   (list #'emacsvox-speak-line #'emacsvox-speak-word
                         #'emacsvox-speak-char #'emacsvox-speak-preceding-char
                         #'emacsvox-speak-char-name
                         (lambda () (interactive) (emacsvox-speak-region (point-max) (point-min)))
                         (lambda () (interactive) (emacsvox-speak-region here (1+ here))))
                   (when (and table (fboundp 'emacsvox-org-table-speak-current-element))
                     (list #'emacsvox-org-table-speak-current-element
                           #'emacsvox-org-table-speak-column-header)))))
            (dolist (command (cons #'emacsvox-speak-spell-current-word readers))
              (let ((out (emacsvox-test--command-output command)))
                (should (= here (point)))
                (should (string-search "blank" (car out)))
                (emacsvox-test--check-live-only out "city")
                (should-not (string-match-p "Canberra\\|Kiwi" (prin1-to-string out)))))
            (dolist (command (cons (key-binding (kbd "C-c C-c")) readers))
              (let ((out (emacsvox-test--command-output command)))
                (should (= here (point)))
                (emacsvox-test--check-live-only out "Canberra")
                (should-not (string-match-p "city\\|Kiwi" (prin1-to-string out)))))
            (emacsvox-org-srs-review-mode -1)
            (should (eq reader emacsvox-speak--reading-transform-function))
            (should (equal source (buffer-substring-no-properties (point-min) (point-max))))
            (should (string-search "Kiwi" (car (emacsvox-test--command-output
                                               #'emacsvox-speak-line))))))))))

(ert-deftest emacsvox-org-srs-card-ellipsis-hides-either-side-in-ordinary-review ()
  "Review a simple heading and body card with either side hidden."
  (skip-unless (locate-library "org-srs-item-card"))
  (require 'org-srs-item-card)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (dolist (side '(back front))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-test--activate-org-srs-mode)
        (insert (if (eq side 'back) "* Capital?\nCanberra\n" "* Canberra\nCapital?\n"))
        (goto-char (point-min))
        (let ((emacsvox-org-srs--session-active-p nil)
              (emacsvox-org-srs--pending-result nil)
              (emacsvox-org-srs-announce-pending-count nil)
              (org-srs-item-confirm #'org-srs-item-confirm-command)
              (emacsvox-speak-messages nil))
          (setq-local org-srs-review-item (list (list 'card side))
                      org-srs-review-continue-hook '(t))
          (emacsvox-test--command-output
           (lambda () (interactive) (org-srs-item-review 'card side)))
          (goto-char (point-min))
          (search-forward "Can")
          (dolist (command (list #'emacsvox-speak-line #'emacsvox-speak-word
                                 #'emacsvox-speak-char #'emacsvox-speak-spell-current-word
                                 (lambda () (interactive)
                                   (emacsvox-speak-region (point-min) (point-max)))))
            (let ((out (emacsvox-test--command-output command)))
              (should (string-search "Hidden text" (car out)))
              (should-not (string-search "Canberra" (prin1-to-string out)))))
          (emacsvox-test--command-output (key-binding (kbd "C-c C-c")))
          (should (string-search "Canberra" (car (emacsvox-test--command-output
                                                   #'emacsvox-speak-line)))))))))

(ert-deftest emacsvox-org-srs-blank-edits-count-changed-fields-once ()
  "Count completed edits without reading answers or intermediate table cells."
  (skip-unless (locate-library "org-srs-item-cloze"))
  (require 'org-srs-item-cloze)
  (require 'emacsvox-org)
  (require 'emacsvox-test-speech)
  (dolist (table '(nil t))
    (with-temp-buffer
      (emacsvox-test--activate-org-srs-mode)
      (insert "* Test\n" (if table
                            "| Place | City | Fruit |\n|---+---+---|\n| One | Canberra | Pears |\n| Two | London | |\n"
                          "Pears and apples\n"))
      (goto-char (point-min))
      (forward-line)
      (when table (org-table-align) (beginning-of-line))
      (let ((emacsvox-speak-messages t)
            (emacsvox-org-table-after-movement-function
             (lambda () (ert-fail "Announced an internal table move"))))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "@<<$<<..@>$>")))
          (dolist (action '(create remove repeat))
            (goto-char (point-min))
            (forward-line)
            (unless table (search-forward "Pe"))
            (let* ((new (eq 'create action))
                   (out (emacsvox-test--command-output
                         (if new #'org-srs-item-cloze-dwim #'org-srs-item-uncloze-dwim)))
                   (wire (car out)))
              (should (= (length (org-srs-item-cloze-collect))
                         (if new (if table 3 1) 0)))
              (should-not (string-match-p "Canberra\\|Pears\\|London" (prin1-to-string out)))
              (if (eq 'repeat action)
                  (should-not (cadr out))
                (should (length= (cadr out) 1))
                (should (string-search "modified-object" wire))
                (should (string-search (concat (if table "3 blanks " "1 blank ")
                                               (if new "created" "removed"))
                                       wire)))))
          (goto-char (point-min))
          (forward-line)
          (unless table (search-forward "Pe"))
          (let ((org-srs-item-cloze-function #'ignore))
            (should-not (cadr (emacsvox-test--command-output #'org-srs-item-cloze-dwim))))
          (let ((out (emacsvox-test--command-output
                      (lambda () (interactive) (org-srs-item-cloze-dwim)))))
            (should (org-srs-item-cloze-collect))
            (should-not (cadr out))))))))

(provide 'emacsvox-org-srs-tests)
;;; emacsvox-org-srs-tests.el ends here
