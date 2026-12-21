;;; emacsvox-popup-tests.el --- Popup advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'popup)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-popup.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-popup-advice-is-current-and-direct ()
  "Current Popup targets use native advice directly."
  (dolist (entry emacsvox-popup--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-popup-event-loop-preserves-result ()
  "Popup event-loop advice calls its original once and returns its value."
  (let ((calls 0))
    (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'emacsvox-popup--present) #'ignore))
      (should
       (eq 'selected
           (emacsvox--advice-popup-menu-event-loop-around
            (lambda (&rest _)
              (cl-incf calls)
              'selected)
            'popup 'keymap 'fallback)))
      (should (= calls 1)))))


(defvar emacsvox-test--popup-items nil)
(defvar emacsvox-test--popup-options nil)
(defvar emacsvox-test--popup-result nil)

(defun emacsvox-test--popup-command ()
  "Choose from a short Popup menu in the current buffer."
  (interactive)
  (setq emacsvox-test--popup-result
        (condition-case nil
            (apply #'popup-menu* emacsvox-test--popup-items
                   :height 3 :width 24 emacsvox-test--popup-options)
          (quit 'quit))))

(defun emacsvox-test--popup (items keys &rest options)
  "Run Popup with ITEMS, KEYS and OPTIONS.  Return the result and speech."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local voice-lock-mode t)
      (insert "Question\n")
      (let* ((emacsvox-test--popup-items items)
             (emacsvox-test--popup-options options)
             (emacsvox-test--popup-result nil)
             (unread-command-events (append (kbd keys) '(7 7)))
             (out (emacsvox-test--command-output 'emacsvox-test--popup-command)))
        (cons emacsvox-test--popup-result out)))))

(defun emacsvox-test--popup-cues (plans)
  "Return the sounds attached to PLANS in delivery order."
  (cl-loop for plan in plans
           append (mapcar #'emacsvox-aural-concrete-action-cue
                          (emacsvox-aural-concrete-plan-before plan))))

(ert-deftest emacsvox-popup-graphical-prompt-and-moves ()
  "Read the opening prompt once and deliver each choice before closing."
  (skip-unless (display-graphic-p))
  (dolist (emacsvox-speak-messages '(t nil))
    (pcase-let ((`(,item ,wire ,plans . ,_)
                 (emacsvox-test--popup
                  '("Apple" "Pear" "Lemon") "<down> <up> RET" :prompt "Choose fruit")))
      (should (equal item "Apple"))
      (should (equal (emacsvox-test--popup-cues plans)
                     '(open-object select-object select-object close-object)))
      (should (= 2 (length (split-string wire "Choose fruit"))))
      (should (= 3 (length (split-string wire "Apple"))))
      (should (= 2 (length (split-string wire "Pear"))))
      (should-not (string-search "key " wire))
      (should (< (string-search "Choose fruit" wire) (string-search "Apple" wire)
                 (string-search "Pear" wire))))
    (pcase-let ((`(,item ,wire ,plans . ,_)
                 (emacsvox-test--popup '("Apple") "C-p RET")))
      (should (equal item "Apple"))
      (should (= 3 (length (split-string wire "Apple"))))
      (should (equal (emacsvox-test--popup-cues plans)
                     '(open-object select-object close-object))))))

(ert-deftest emacsvox-popup-graphical-page-reads-only-the-destination ()
  "Skip intermediate rows during opening and both page turns."
  (skip-unless (display-graphic-p))
  (dolist (emacsvox-speak-messages '(nil t))
    (pcase-let ((`(,item ,wire ,plans . ,_)
                 (emacsvox-test--popup
                  '("Apple" "Pear" "Lemon" "Plum" "Peach")
                  "<next> <prior> RET" :initial-index 2)))
      (should (equal item "Lemon"))
      (should (equal (emacsvox-test--popup-cues plans)
                     '(open-object scroll scroll close-object)))
      (should (equal (mapcar (lambda (plan)
                               (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                          :completion-index))
                             plans)
                     '(2 4 2 nil)))
      (should-not (string-match-p "Apple\\|Pear\\|Plum" wire))
      (should (= 3 (length (split-string wire "Lemon"))))
      (should (= 2 (length (split-string wire "Peach")))))))

(defun emacsvox-test--popup-words (result)
  "Join queued words in RESULT across the highlighted part of a match."
  (replace-regexp-in-string
   "[[:space:]]+" ""
   (mapconcat (lambda (line)
                (when (string-match "^q {\\(.*\\)}$" line) (match-string 1 line)))
              (split-string (cadr result) "\n") "")))

(ert-deftest emacsvox-popup-graphical-filter-reads-pattern-choice-and-count ()
  "Read each redraw once, even with automatic messages off."
  (skip-unless (display-graphic-p))
  (dolist (emacsvox-speak-messages '(t nil))
    (dolist (search '(nil t))
      (let* ((fruit (mapcar #'copy-sequence '("Apple" "Pear" "Lemon" "Plum")))
             (result (emacsvox-test--popup
                      fruit (if search "m o RET" "C-s m o RET")
                      :prompt "Choose fruit" :isearch search)))
        (should (equal "Lemon" (car result)))
        (should (equal (emacsvox-test--popup-words result)
                       "ChoosefruitApplemLemon2matchesmoLemon1match"))
        (should (equal (emacsvox-test--popup-cues (nth 2 result))
                       '(open-object close-object)))))
    (let* ((fruit (mapcar #'copy-sequence '("Apple" "Pear")))
           (result (emacsvox-test--popup fruit "C-s z <down> RET")))
      (should-not (car result))
      (should (equal (emacsvox-test--popup-words result) "AppleNomatchNomatch"))
      (should (equal (emacsvox-test--popup-cues (nth 2 result))
                     '(open-object close-object))))))

(ert-deftest emacsvox-popup-graphical-filter-reset-and-quit ()
  "Distinguish deleting the last letter, cancelling a filter and quitting."
  (skip-unless (display-graphic-p))
  (pcase-dolist
      (`(,keys ,auto ,choice ,words ,cues)
       '(("C-s z DEL RET" nil "Apple" "AppleNomatchApple2matches"
          (open-object close-object))
         ("C-s m C-g RET" nil "Apple" "ApplemLemon1matchApple"
          (open-object select-object close-object))
         ("C-s m C-b RET" nil "Apple" "ApplemLemon1matchApple"
          (open-object select-object close-object))
         ("m C-g" t quit "ApplemLemon1match" (open-object close-object))))
    (let ((result (emacsvox-test--popup (mapcar #'copy-sequence '("Apple" "Lemon"))
                                        keys :isearch auto)))
      (should (equal (car result) choice))
      (should (equal (emacsvox-test--popup-words result) words))
      (should (equal (emacsvox-test--popup-cues (nth 2 result)) cues)))))

(ert-deftest emacsvox-popup-graphical-yanked-filter-stays-out-of-records ()
  "Carry the pattern's marks onto the initial and subsequent choices."
  (skip-unless (display-graphic-p))
  (let* ((fruit (mapcar #'copy-sequence '("Apple" "Blue Oranges" "Red Oranges")))
         (kill-ring (list (propertize "Oranges" 'secret t)))
         (result (emacsvox-test--popup fruit "C-s C-y <down> RET")))
    (should (equal "Red Oranges" (car result)))
    (should (equal (emacsvox-test--popup-words result)
                   "AppleOrangesBlueOranges2matchesRedOranges"))
    (emacsvox-test--check-live-only (cdr result) "Oranges")
    (should (string-search "Red" (nth 3 result)))
    (should-not (emacsvox-aural--marked-string-p (car result)))))

(ert-deftest emacsvox-popup-graphical-choice-keeps-visible-marks ()
  "Read the displayed name with its mute, keeping the action value separate."
  (skip-unless (display-graphic-p))
  (let* ((emacsvox-speak-messages nil)
         (item (popup-make-item
                (concat "Blue " (propertize "Oranges" 'secret t)
                        " " (propertize "Peach" 'personality 'inaudible))
                :value 'chosen))
         (result (emacsvox-test--popup (list "Apple" item) "C-n RET")))
    (should (eq 'chosen (car result)))
    (emacsvox-test--check-live-only (cdr result) "Oranges")
    (should (string-search "Blue" (cadr result)))
    (should-not (string-match-p "Peach\\|chosen" (cadr result)))))

(ert-deftest emacsvox-popup-graphical-literal-labels-preserve-the-selection ()
  "Choose items with percent signs and non-string values from a real menu."
  (skip-unless (display-graphic-p))
  (dolist (emacsvox-speak-messages '(t nil))
    (pcase-dolist (`(,items ,choice ,word)
                   '((("50% Red" "100%") "100%" "100")
                     (("Apple" "Save %s now") "Save %s now" "Save")
                     ((blue green) green "green")
                     ((14 23) 23 "23")))
      (ert-info ((format "%S, messages %S" items emacsvox-speak-messages))
        (pcase-let ((`(,result ,wire . ,_) (emacsvox-test--popup items "C-n RET")))
          (should (equal result choice))
          (should (string-search word wire)))))))

(ert-deftest emacsvox-popup-graphical-help-reads-the-displayed-document-once ()
  "Read dynamic documentation before the next key while it is on screen."
  (skip-unless (display-graphic-p))
  (dolist (emacsvox-speak-messages '(t nil))
    (let* ((requests 0)
           (reader (symbol-function 'read-key-sequence-vector))
           (doc (concat "Red apple " (propertize "Oranges" 'secret t)
                        " " (propertize "Mousse" 'personality 'inaudible)))
           (item (popup-make-item
                  "Fruit" :value 'fruit
                  :document (lambda (_value)
                              (if (= 1 (cl-incf requests)) doc "Mango"))))
           visible heard)
      (cl-letf (((symbol-function 'read-key-sequence-vector)
                 (lambda (&rest args)
                   (when-let* ((window (get-buffer-window " *Popup Help*")))
                     (setq visible (with-current-buffer (window-buffer window)
                                     (buffer-string))
                           heard (prin1-to-string emacsvox-aural-presentation-history)))
                   (apply reader args))))
        (pcase-let ((`(,result ,wire ,plans ,history ,log)
                     (emacsvox-test--popup (list item) "<f1> RET")))
          (should (eq result 'fruit))
          (should (equal visible doc))
          (should (= requests 1))
          (should (string-search "Red apple" heard))
          (should (string-search "Red apple" wire))
          (should (string-search "Oranges" wire))
          (should-not (string-search "Mango" wire))
          (should-not (string-search "Mousse" wire))
          (should (= 1 (cl-count-if
                        (lambda (plan)
                          (and (eq (plist-get (emacsvox-aural-concrete-plan-context plan)
                                              :module) 'popup)
                               (eq (plist-get (emacsvox-aural-concrete-plan-context plan)
                                              :occasion) 'inspection)
                               (equal 0 (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                   :completion-index))))
                        plans)))
          (dolist (part (list (prin1-to-string plans) history log))
            (should-not (string-search "Oranges" part))))))))

(provide 'emacsvox-popup-tests)
;;; emacsvox-popup-tests.el ends here
