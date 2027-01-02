;;; emacsvox-mail-quote-settings-tests.el --- Mail quote settings tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Check shared choices, mode overrides and actual speech for quoted mail.

;;; Code:

(require 'emacsvox-capitalization-tests)
(require 'emacsvox-mail-quote-settings)
(require 'message)

(defun emacsvox-test--quote-feedback (module depth)
  "Return the voice and each sound for one quotation in MODULE at DEPTH."
  (let ((text (copy-sequence "Earlier reply"))
        (emacsvox-use-icons t))
    (emacsvox-mail-quotes--annotate text 0 (length text) module depth 'quotation)
    (let* ((prepared (emacsvox-aural-prepare-text
                      text nil (emacsvox-aural-capture-context nil 'navigation)))
           (plan (emacsvox-aural-concrete-plan-at 0 prepared)))
      (should (eq module (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
      (should (= depth (plist-get (emacsvox-aural-concrete-plan-facts plan) :level)))
      (cons (emacsvox-aural-concrete-content-voice-request
             (emacsvox-aural-concrete-plan-content plan))
            (mapcar (lambda (action)
                      (pcase (emacsvox-aural-concrete-action-kind action)
                        ('tone (emacsvox-aural-concrete-action-pitch action))
                        ('cue (emacsvox-aural-concrete-action-cue action))))
                    (emacsvox-aural-concrete-plan-before plan))))))

(ert-deftest emacsvox-mail-quote-settings-inheritance-and-reload ()
  "Apply one level, save, reload and return one mode to the shared sound."
  (emacsvox-test--with-capitalization
    (emacsvox-aural-register-workflow-provider)
    (let* ((external '(:id other-rule :match (:module shell)
                       :render (:content (:voice animate))))
           (emacsvox-aural-user-rules (list external))
           (other (emacsvox-mail-quote--draft 1))
           (draft (emacsvox-mail-quote--draft 4)))
      (emacsvox-mail-quote--stage other '(:voice lighten))
      (emacsvox-mail-quote--commit other t)
      (emacsvox-mail-quote--stage draft '(:kind cue :cue item))
      (setf (plist-get draft :target) 'message)
      (emacsvox-mail-quote--stage draft '(:voice animate))
      (setf (plist-get draft :target) 'gnus)
      (emacsvox-mail-quote--stage draft '(:kind tone :pitch 520 :duration 40
                                         :volume 1.0 :shape (:waveform sine)))
      (should (equal (emacsvox-test--quote-feedback 'gnus 5) '(smoothen)))
      (dolist (save '(nil t))
        (emacsvox-mail-quote--commit draft save)
        (when save
          (should-not emacsvox-aural-session-rules)
          (setq emacsvox-aural-user-rules nil)
          (emacsvox-aural-load-user-data))
        (should (member external emacsvox-aural-user-rules))
        (should (equal (emacsvox-test--quote-feedback 'message 4) '(animate)))
        (should (equal (emacsvox-test--quote-feedback 'notmuch 6) '(default item)))
        (should (equal (emacsvox-test--quote-feedback 'gnus 7) '(default 520)))
        (should (equal (emacsvox-test--quote-feedback 'gnus 1) '(lighten)))
        (setq draft (emacsvox-mail-quote--draft 4)))
      (setf (plist-get draft :target) 'gnus)
      (emacsvox-mail-quote--stage draft nil)
      (emacsvox-mail-quote--commit draft nil)
      (should (equal (emacsvox-test--quote-feedback 'gnus 4) '(default item)))
      (setf (plist-get draft :target) 'shared)
      (emacsvox-mail-quote--stage draft nil)
      (emacsvox-mail-quote--commit draft t)
      (should (equal (emacsvox-test--quote-feedback 'gnus 4) '(smoothen)))
      (should (equal (emacsvox-test--quote-feedback 'message 4) '(animate)))
      (should (equal (emacsvox-test--quote-feedback 'gnus 1) '(lighten))))))

(ert-deftest emacsvox-mail-quote-settings-preserve-other-edits ()
  "An outdated draft or an altered rule must never silently replace edits."
  (emacsvox-test--with-capitalization
    (let ((draft (emacsvox-mail-quote--draft 2))
          (second (emacsvox-mail-quote--draft 2)))
      (emacsvox-mail-quote--stage draft '(:voice animate))
      (emacsvox-mail-quote--commit draft nil)
      (should-error (emacsvox-mail-quote--commit second t) :type 'user-error)
      (should-not (file-exists-p emacsvox-aural-schemes-file))
      (setf (plist-get (car emacsvox-aural-session-rules) :match) '(:module shell))
      (should-error (emacsvox-mail-quote--draft 2) :type 'user-error)
      (should-error (emacsvox-mail-quote--commit draft t) :type 'user-error)
      (should-not (file-exists-p emacsvox-aural-schemes-file)))))

(ert-deftest emacsvox-mail-quote-settings-tone-once-per-passage ()
  "Changes of face inside a quoted passage must not restart its tone."
  (with-temp-buffer
    (message-mode)
    (insert "Subject: A question\n" mail-header-separator "\n")
    (let ((start (point))
          (voice-lock-mode t)
          (emacsvox-aural-session-rules
           (emacsvox-mail-quote--rules
            1 '((shared :kind tone :pitch 660 :duration 50 :volume 1.0
                        :shape (:waveform sine))) t))
          (emacsvox-aural--current-rules-cache (make-hash-table :test #'equal))
          (emacsvox-use-icons nil)
          (tts-quiet nil)
          (tts-program "log-null")
          (tts-speaker-process (make-pipe-process :name "quoted" :noquery t))
          (emacsvox-aural-presentation-history nil)
          (emacsvox-aural-presentation-history-limit 12)
          packets)
      (unwind-protect
          (progn
            (insert "> First Strong example\n> Continuation\n>> Earlier\n> Later\nMy reply")
            (goto-char start)
            (font-lock-ensure)
            (search-forward "Strong")
            (put-text-property (match-beginning 0) (point) 'personality 'voice-animate)
            (set-buffer-modified-p nil)
            (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                      ((symbol-function 'tts--protocol-tone)
                       (lambda (pitch duration &rest _) (push (list pitch duration) packets)))
                      ((symbol-function 'tts--protocol-queue-text)
                       (lambda (text) (push text packets))))
              (emacsvox-speak-region start (point-max))
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
            (should (equal (cl-remove-if #'stringp packets) '((660 50) (660 50))))
            (should (length= emacsvox-aural-presentation-history 1))
            (let ((text (mapconcat (lambda (p) (if (stringp p) p "*"))
                                   (nreverse packets) "")))
              (should (string-match-p
                       (rx "*" (* space) "First Strong example" (+ space) "Continuation"
                           (+ space) "Earlier" (* space) "*" (* space) "Later" (+ space)
                           "My reply") text)))
            (let* ((runs (mapcan (lambda (record)
                                   (copy-sequence (emacsvox-aural-presentation-record-runs record)))
                                 emacsvox-aural-presentation-history))
                   (run (cl-find "Strong" runs :key #'cadr :test #'equal)))
              (should (eq (emacsvox-aural-concrete-content-voice-request
                           (emacsvox-aural-concrete-plan-content (car run)))
                          'animate))))
        (delete-process tts-speaker-process)))))

(ert-deftest emacsvox-mail-quote-settings-graphical ()
  "Enter real quotation menus, preview and save a session choice."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (emacsvox-test--with-capitalization
      (emacsvox-aural-register-workflow-provider)
      (let ((transient--prefix nil) (transient--stack nil) (transient-show-menu t))
        (switch-to-buffer source)
        (local-set-key (kbd "<f8>") #'emacsvox-aural-menu)
        (unwind-protect
            (progn
              (execute-kbd-macro (kbd "<f8> o m"))
              (should (eq (oref transient--prefix command) 'emacsvox-mail-quote-settings))
              (execute-kbd-macro (kbd "<down> <down> RET"))
              (should (= 2 (plist-get (emacsvox-mail-quote--current) :level)))
              (execute-kbd-macro (kbd "e i t e m RET"))
              (should (equal '(default item)
                             (let* ((plan (car (emacsvox-mail-quote--sample
                                               (emacsvox-mail-quote--current)))))
                               (list (emacsvox-aural-concrete-content-voice-request
                                      (emacsvox-aural-concrete-plan-content plan))
                                     (emacsvox-aural-concrete-action-cue
                                      (car (emacsvox-aural-concrete-plan-before plan)))))))
              (execute-kbd-macro (kbd "n v a n i m a t e RET"))
              (should-not (file-exists-p emacsvox-aural-schemes-file))
              (should (equal (emacsvox-test--quote-feedback 'notmuch 2) '(lighten)))
              (execute-kbd-macro (kbd "g t"))
              (should (eq (oref transient--prefix command) 'emacsvox-tone-editor))
              (execute-kbd-macro (kbd "A q"))
              (should-not emacsvox-aural-session-rules)
              (execute-kbd-macro (kbd "A"))
              (should-not (file-exists-p emacsvox-aural-schemes-file))
              (should (equal (emacsvox-test--quote-feedback 'message 2) '(default item)))
              (should (equal (emacsvox-test--quote-feedback 'notmuch 2) '(animate)))
              (should (equal (emacsvox-test--quote-feedback 'gnus 2) '(default 660)))
              (execute-kbd-macro (kbd "S q"))
              (should (file-exists-p emacsvox-aural-schemes-file))
              (should-not emacsvox-aural-session-rules)
              (execute-kbd-macro (kbd "2 n r q q q q"))
              (should (equal (emacsvox-test--quote-feedback 'notmuch 2) '(animate)))
              (should-not transient--prefix)
              (should (eq (current-buffer) source))
              (should (= (point) 3)))
          (when transient--prefix (execute-kbd-macro (kbd "C-q"))))))))

(ert-deftest emacsvox-mail-quote-settings-preview-queues-sample-and-tone ()
  "Preview sends the sentence and the requested sound, leaving live rules alone."
  (emacsvox-test--with-capitalization
    (let* ((draft (emacsvox-mail-quote--draft 1))
           (tts-speaker-process (make-pipe-process :name "quote preview" :noquery t))
           (tts-notify-process tts-speaker-process)
           (tts-quiet nil)
           (tts-program "log-null")
           (emacsvox-use-icons nil)
           (emacsvox-aural-presentation-history nil)
           (emacsvox-aural-presentation-history-limit 10)
           (emacsvox-aural-history-record-interface-presentations nil)
           packets)
      (oset transient--prefix scope (plist-put context :mail-quote draft))
      (unwind-protect
          (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                    ((symbol-function 'tts--protocol-tone)
                     (lambda (pitch duration &rest _) (push (list pitch duration) packets)))
                    ((symbol-function 'tts--protocol-queue-text)
                     (lambda (text) (push text packets)))
                    ((symbol-function 'emacsvox-queue-resource)
                     (lambda (_resource) (push 'icon packets))))
            (emacsvox-mail-quote--stage draft '(:kind cue :cue item))
            (emacsvox-mail-quote--preview)
            (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
            (should (equal (reverse packets) '(icon "Can we meet on Tuesday?")))
            (let ((data (emacsvox-tone-editor--data 440 30 100 '(:waveform sine))))
              (dolist (sample '(nil t))
                (setq packets nil)
                (emacsvox-mail-quote--tone-preview data sample)
                (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                (should (equal (reverse packets)
                               (if sample '((440 30) "Can we meet on Tuesday?") '((440 30)))))))
            (should (equal (emacsvox-mail-quote--value draft) '(:kind cue :cue item)))
            (should-not emacsvox-aural-presentation-history)
            (let ((emacsvox-aural-history-record-interface-presentations t))
              (emacsvox-mail-quote--preview)
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
              (should (= 1 (length emacsvox-aural-presentation-history))))
            (should-not emacsvox-use-icons)
            (should-not emacsvox-aural-user-rules)
            (should-not emacsvox-aural-session-rules)
            (should-not (file-exists-p emacsvox-aural-schemes-file)))
        (delete-process tts-speaker-process)))))

(ert-deftest emacsvox-mail-quote-settings-introduce-links-once ()
  "Keep both button cues without repeating the quotation sound on each link."
  (with-temp-buffer
    (let ((message-auto-save-directory nil)) (message-mode))
    (setq-local buffer-file-name nil message-kill-buffer-query nil)
    (insert "Subject: Test\n" mail-header-separator "\n>>> See ")
    (let ((first (point))
          (emacsvox-use-icons t)
          (emacsvox-aural--current-rules-cache (make-hash-table :test #'equal)))
      (insert-text-button "First")
      (insert " and ")
      (insert-text-button "Second")
      (dolist (sound '((:kind tone :pitch 660 :duration 50 :volume 1.0 :shape (:waveform sine))
                       (:kind cue :cue item)))
        (let* ((emacsvox-aural-session-rules
                (emacsvox-mail-quote--rules 3 (list (cons 'shared sound)) t))
               (sample (or (plist-get sound :cue) 660)))
          (dolist (alone '(nil t))
            (let* ((start (if alone first (line-beginning-position)))
                   (end (if alone (+ first 5) (point-max)))
                   (text (emacsvox-aural-prepare-text
                          (emacsvox-aural-source-substring start end)))
                   (runs (cl-loop for i = 0 then next while (< i (length text))
                                  for next = (next-single-property-change
                                              i emacsvox-aural-concrete-plan-property
                                              text (length text))
                                  collect (list (emacsvox-aural-concrete-plan-at i text)
                                                (substring-no-properties text i next) nil))))
              (dolist (plans (list runs (emacsvox-aural-replan-runs runs)))
                (let ((actions
                       (cl-loop for (plan) in plans append
                                (cl-loop for action in (emacsvox-aural-concrete-plan-before plan)
                                         collect (or (emacsvox-aural-concrete-action-cue action)
                                                     (emacsvox-aural-concrete-action-pitch action))))))
                  (should (equal actions (if alone (list 'button sample)
                                           (list sample 'button 'button)))))))))))))

(provide 'emacsvox-mail-quote-settings-tests)
;;; emacsvox-mail-quote-settings-tests.el ends here
