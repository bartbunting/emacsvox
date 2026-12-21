;;; emacsvox-elfeed-tests.el --- Elfeed advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(dolist (feature '(elfeed elfeed-db elfeed-search elfeed-show))
  (require feature))
(load (expand-file-name "../lisp/integrations/emacsvox-elfeed.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-elfeed-advice-is-current-and-direct ()
  "Current Elfeed targets use native advice directly."
  (dolist (entry emacsvox-elfeed--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-elfeed--removed-targets)
    (should-not (fboundp target))))

(ert-deftest emacsvox-elfeed-feedback-is-target-aware ()
  "Only the matching interactive Elfeed command provides feedback."
  (let ((ems--interactive-fn-name 'elfeed-show-tag)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-elfeed-show-untag-after)
      (emacsvox--advice-elfeed-show-tag-after))
    (should (equal (nreverse events) '(select-object line)))))

(ert-deftest emacsvox-elfeed-silencing-advice-preserves-result ()
  "The Elfeed around advice calls its original exactly once."
  (let ((calls 0))
    (should
     (eq 'result
         (emacsvox--advice-elfeed-update-around
          (lambda (&rest _)
            (cl-incf calls)
            'result))))
    (should (= calls 1))))

(ert-deftest emacsvox-elfeed-entry-at-point-ignores-region ()
  "Return the entry on the current line even when multiple lines are selected."
  (let ((first (elfeed-entry--create :title "First"))
        (second (elfeed-entry--create :title "Second")))
    (with-temp-buffer
      (setq-local elfeed-search-entries (list first second))
      (dolist (entry elfeed-search-entries)
        (insert (propertize (elfeed-entry-title entry) 'elfeed-entry entry) "\n"))
      (forward-line -1)
      (forward-char 2)
      (let ((transient-mark-mode t))
        (push-mark (point-min) t t)
        (should (use-region-p))
        (should (eq second (emacsvox-elfeed-entry-at-point))))
      (goto-char (point-max))
      (should-not (emacsvox-elfeed-entry-at-point)))))

(ert-deftest emacsvox-elfeed-link-commands-on-empty-line ()
  "Both article commands report when the search line has no entry."
  (with-temp-buffer
    (should (equal (emacsvox-elfeed-filter-entry-at-point) "No link under point."))
    (should (equal (emacsvox-elfeed-eww-entry-at-point) "No link under point."))))

(ert-deftest emacsvox-elfeed-search-reads-the-displayed-title ()
  "Read the renamed entry with row overlays and the unabridged ending."
  (let* ((elfeed-db t)
         (elfeed-db-feeds (make-hash-table :test #'equal))
         (elfeed-tag-hook nil)
         (elfeed-search-title-min-width 32)
         (elfeed-search-title-max-width 32)
         (title (concat "Red"
                        " " (propertize "Pears" 'secret t)
                        " Jelly " (propertize "Limes" 'personality 'inaudible)
                        " Honey orchard "
                        (propertize "harvest" 'personality 'voice-animate)))
         (entry (elfeed-entry--create
                 :title "Stale" :meta (list :title title) :date 1000.0
                 :feed-id "Orchard" :tags '(unread))))
    (with-temp-buffer
      (setq-local voice-lock-mode t)
      (insert "First\n")
      (elfeed-search--print-entry entry)
      (goto-char (point-min))
      (should-not (search-forward "harvest" nil t))
      (dolist (pair '(("Jelly" . secret) ("Honey" . invisible)))
        (search-forward (car pair))
        (overlay-put (make-overlay (match-beginning 0) (point)) (cdr pair) t))
      (goto-char (point-min))
      (let* ((out (emacsvox-test--command-output #'emacsvox-elfeed-next-entry))
             (wire (car out)))
        (should (eq (emacsvox-elfeed-entry-at-point) entry))
        (should (memq 'seen (elfeed-entry-tags entry)))
        (should (string-search "harvest" wire))
        (should-not (string-match-p (rx (or "Stale" "Limes" "Honey")) wire))
        (should
         (cl-some
          (lambda (plan)
            (let ((content (emacsvox-aural-concrete-plan-content plan)))
              (and (eq 'animate (emacsvox-aural-concrete-content-voice-request content))
                   (string-search "harvest"
                                  (emacsvox-aural-concrete-content-text content)))))
          (cadr out)))
        (emacsvox-test--check-live-only out "Pears")
        (emacsvox-test--check-live-only out "Jelly")
        (should (equal (elfeed-entry-title entry) "Stale"))
        (should-not (get-text-property 4 'personality title))))))

(ert-deftest emacsvox-elfeed-custom-row-keeps-entry-and-row-marks ()
  "A plain formatter can lose the original marks and add its own."
  (let* ((elfeed-tag-hook nil)
         (title (concat (propertize "Pears" 'secret t)
                        " Jelly " (propertize "Mint" 'personality 'inaudible)))
         (elfeed-search-print-entry-function
          (lambda (entry)
            (insert "Fruit " (substring-no-properties (elfeed-entry-title entry))))))
    (with-temp-buffer
      (setq-local voice-lock-mode t)
      (elfeed-search--print-entry (elfeed-entry--create :title title))
      (goto-char (point-min))
      (search-forward "Jelly")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (let ((out (emacsvox-test--command-output #'emacsvox-elfeed-speak-entry-at-point)))
        (emacsvox-test--check-live-only out "Pears")
        (emacsvox-test--check-live-only out "Jelly")
        (should-not (string-match-p (rx (or "Mint" "Fruit")) (car out)))))))

(ert-deftest emacsvox-elfeed-search-reads-a-link-for-a-missing-title ()
  "The default listing uses the link for an empty or absent title."
  (let ((elfeed-db t)
        (elfeed-db-feeds (make-hash-table :test #'equal))
        (elfeed-tag-hook nil))
    (dolist (title '(nil ""))
      (with-temp-buffer
        (elfeed-search--print-entry
         (elfeed-entry--create
          :title title :link "https://example.invalid/Plums"
          :date 1000.0 :feed-id "Orchard"))
        (goto-char (point-min))
        (should (string-search
                 "Plums" (car (emacsvox-test--command-output
                               #'emacsvox-elfeed-speak-entry-at-point))))))))

(provide 'emacsvox-elfeed-tests)
;;; emacsvox-elfeed-tests.el ends here
