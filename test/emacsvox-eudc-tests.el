;;; emacsvox-eudc-tests.el --- EUDC advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'eudc)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-eudc.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-eudc-advice-is-directly-registered ()
  (dolist
      (entry
       '((eudc-move-to-next-record
          :after emacsvox--advice-eudc-move-to-next-record-after)
         (eudc-move-to-previous-record
          :after emacsvox--advice-eudc-move-to-previous-record-after)
         (eudc-query-form :after emacsvox--advice-eudc-query-form-after)
         (eudc-print-attribute-value
          :around emacsvox--advice-eudc-print-attribute-value-around)))
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-eudc-navigation-feedback-is-target-aware ()
  "Moving to a record keeps the selection sound and preserves its data voices."
  (with-temp-buffer
    (rename-buffer "*Directory Query Results*")
    (let ((temp-buffer-show-function #'ignore)
          (eudc-attribute-display-method-alist nil)
          (emacsvox-speak-messages nil)
          (value (concat "Pears " (propertize "Sugar" 'secret t) " "
                         (propertize "Fresh" 'personality 'voice-bolden) " "
                         (propertize "Quiet" 'personality 'inaudible))))
      (eudc-display-records
       (list '((name . "Apple")) (list (cons 'name value))) t)
      (setq-local voice-lock-mode t)
      (goto-char (point-min))
      (search-forward "Apple")
      (let* ((out (emacsvox-test--command-output #'eudc-move-to-next-record))
             (wire (car out)))
        (should (get-char-property (point) 'eudc-record))
        (should (= 1 (length (cadr out))))
        (should (< (string-search "s\n" wire) (string-search "/select-object." wire)
                   (string-search "Pears" wire)))
        (should (string-search "Fresh" wire))
        (should-not (string-search "Quiet" wire))
        (emacsvox-test--check-live-only out "Sugar"))
      (search-forward "Fresh")
      (should (eq 'voice-bolden (get-text-property (1- (point)) 'personality)))
      (let ((ems--interactive-fn-name 'eudc-move-to-previous-record))
        (should-not (emacsvox--advice-eudc-move-to-next-record-after)))
      (let ((out (emacsvox-test--command-output #'eudc-move-to-previous-record)))
        (unless (get-char-property (point) 'eudc-record)
          (should-not (string-search "/select-object." (car out))))))))

(ert-deftest emacsvox-eudc-form-identifies-each-displayed-field ()
  "Directory labels sit outside their fields, including on marked input."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "*Directory Query Form*")
      (let ((eudc-protocol 'ldap) (eudc-server "directory.example.invalid")
            (eudc-query-form-attributes '(name mail))
            (eudc-user-attribute-names-alist '((name . "Surname") (mail . "Address")))
            (eudc-use-raw-directory-names nil)
            (emacsvox-speak-messages nil))
        (let* ((out (emacsvox-test--command-output #'eudc-query-form))
               (wire (car out)))
          (should (= 1 (length (cadr out))))
          (should (< (string-search "/open-object." wire)
                     (string-search eudc-server wire)
                     (string-search "Surname" wire))))
        (setq-local voice-lock-mode t)
        (insert (propertize "Spice" 'secret t) " "
                (propertize "Silent" 'personality 'inaudible))
        (let ((wire (car (emacsvox-test--command-output #'widget-forward))))
          (should (string-search "Address" wire)))
        (let ((out (emacsvox-test--command-output #'widget-backward)))
          (should (string-search "Surname" (car out)))
          (should-not (string-search "Silent" (car out)))
          (emacsvox-test--check-live-only out "Spice"))))))

(ert-deftest emacsvox-eudc-attribute-value-runs-once ()
  (with-temp-buffer
    (let ((emacsvox-eudc-attribute-value-personality 'voice-animate)
          (calls 0))
      (should
       (eq 'result
           (emacsvox--advice-eudc-print-attribute-value-around
            (lambda (field)
              (setq calls (1+ calls))
              (should (eq field 'mail))
              (insert "value")
              'result)
            'mail)))
      (should (= calls 1))
      (should
       (eq (get-text-property 2 'personality) 'voice-animate)))))

(ert-deftest emacsvox-eudc-disabled-personality-runs-once ()
  (with-temp-buffer
    (let ((emacsvox-eudc-attribute-value-personality nil)
          (calls 0))
      (should
       (eq 'result
           (emacsvox--advice-eudc-print-attribute-value-around
            (lambda (&rest _)
              (setq calls (1+ calls))
              (insert "value")
              'result))))
      (should (= calls 1))
      (should-not (get-text-property 2 'personality)))))

(provide 'emacsvox-eudc-tests)
