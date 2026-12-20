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
              ((symbol-function 'emacsvox-popup-speak-item) #'ignore))
      (should
       (eq 'selected
           (emacsvox--advice-popup-menu-event-loop-around
            (lambda (&rest _)
              (cl-incf calls)
              'selected)
            'popup 'keymap 'fallback)))
      (should (= calls 1)))))

(ert-deftest emacsvox-popup-prompt-uses-native-argument ()
  "Popup prompt advice speaks its explicit PROMPT argument."
  (let (spoken)
    (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t))
              ((symbol-function 'tts-speak)
               (lambda (text) (setq spoken text))))
      (emacsvox--advice-popup-menu-read-key-sequence-before
       'keymap "Choose: " 2))
    (should (equal spoken "Choose: "))))

(defvar emacsvox-test--popup-items nil)
(defvar emacsvox-test--popup-options nil)
(defvar emacsvox-test--popup-result nil)

(defun emacsvox-test--popup-command ()
  "Choose from a short Popup menu in the current buffer."
  (interactive)
  (setq emacsvox-test--popup-result
        (apply #'popup-menu* emacsvox-test--popup-items
               :height 3 :width 24 emacsvox-test--popup-options)))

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
          (when emacsvox-speak-messages
            (should (string-search word wire))))))))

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
          (should (string-search "hidden password" wire))
          (should-not (string-search "Mango" wire))
          (should-not (string-search "Mousse" wire))
          (should (= 1 (cl-count-if
                        (lambda (plan)
                          (and (eq (plist-get (emacsvox-aural-concrete-plan-context plan)
                                              :module) 'popup)
                               (equal 0 (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                   :completion-index))))
                        plans)))
          (dolist (part (list wire (prin1-to-string plans) history log))
            (should-not (string-search "Oranges" part))))))))

(provide 'emacsvox-popup-tests)
;;; emacsvox-popup-tests.el ends here
