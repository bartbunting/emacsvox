;;; emacsvox-calibredb-tests.el --- Calibredb advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'calibredb)
(load (expand-file-name "../lisp/integrations/emacsvox-calibredb.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-calibredb-advice-is-current-and-direct ()
  "Current Calibredb targets use native advice directly."
  (dolist (entry emacsvox-calibredb--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-calibredb-movement-feedback-is-target-aware ()
  "Only the matching interactive movement command speaks."
  (let ((ems--interactive-fn-name 'calibredb-next-entry)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-calibredb-previous-entry-after)
      (emacsvox--advice-calibredb-next-entry-after))
    (should (equal (nreverse events) '(select-object line)))))

(ert-deftest emacsvox-calibredb-favorite-keeps-named-voice ()
  "Follow a real favourite marker from Calibre to a routed speech span."
  (let* ((calibredb-favorite-icon "Fav")
         (calibredb-detailed-view nil) (calibredb-format-nerd-icons nil)
         (voice-lock-mode t)
         (entry (calibredb-format-item
                 (list '(:id "1") '(:book-title "Title") '(:book-format "EPUB")
                       '(:author-sort "Author") (list :tag calibredb-favorite-keyword)
                       '(:comment "Demo") '(:ids "Demo") '(:size 4)
                       '(:last_modified "2026-01-01 12:00:00"))))
         (text (emacsvox-aural-prepare-text entry))
         (index (text-property-any 0 (length text) 'face 'calibredb-favorite-face text))
         (plan (get-text-property index emacsvox-aural-concrete-plan-property text))
         (request (car (emacsvox-aural--build-structured-timeline
                        1 2 (list (list plan (substring text index (+ index 3)) nil))))))
    (should (equal (plist-get (aref (plist-get request :spans) 0) :logical_voice_id)
                   "bolden"))))

(provide 'emacsvox-calibredb-tests)
;;; emacsvox-calibredb-tests.el ends here
