;;; emacsvox-character-voice-tests.el --- Character palette regressions -*- lexical-binding: t; -*-
;;; Commentary:
;; Exercise actual character commands, frozen registrations and transport.
;;; Code:
(require 'omnivox-choice-playback-tests)
(require 'emacsvox-aural-voice-runtime-tests)
(require 'emacsvox-speak)

(defmacro emacsvox-character-test--with-runtime (&rest body)
  (declare (indent 0) (debug t))
  `(omnivox-choice-playback-test--with-runtime
    (let ((tts-program "omnivox") (tts-quiet nil)
          (tts-unicode-untouched-charsets '(ascii unicode))
          (emacsvox-delayed-phonetic-mode nil)
          (emacsvox-aural-presentation-history nil)
          (emacsvox-aural-session-rules nil)
          (emacsvox-aural-history-record-interface-presentations t))
      (emacsvox-test--set-palette-default 'reading "espeak:gmw/en+max" 2)
      (setq requests nil)
      (cl-letf (((symbol-function 'omnivox--logical-voice-ids)
                 (lambda () '("default" "bolden" "voice-bolden" "unrelated"))))
        (omnivox-register-logical-voices))
      (dolist (write requests)
        (omnivox--dispatch-control-response (car write) (omnivox-test--choice-registration-ack write)))
      (dolist (process (list speaker notification))
        (process-put process omnivox--control-capabilities-property
                     (list :features (cons "palette_letter_v1" omnivox-test--choice-features))))
      (cl-letf (((symbol-function 'voice-from-acss) (lambda (_) 'character-test-style))
                ((symbol-function 'tts-get-voice-command) (lambda (_) ""))
                ((symbol-function 'tts-voice-reset-code) (lambda () "")))
        ,@body))))

(ert-deftest emacsvox-character-voice-scale-follows-buffer-and-lane ()
  "Each letter uses its buffer's scale, including after another buffer spoke."
  (emacsvox-character-test--with-runtime
   (with-temp-buffer
     (setq-local tts-character-scale 0.7)
     (let ((first (current-buffer)))
       (with-temp-buffer
         (setq-local tts-character-scale 1.4)
         (let ((second (current-buffer))
               (supported (symbol-function 'omnivox--choice-tuning-supported-p)))
           (dolist (native '(nil t))
             (cl-letf (((symbol-function 'omnivox--choice-tuning-supported-p)
                        (lambda (process) (and native (funcall supported process)))))
               (dolist (process (list speaker notification))
                 (dolist (buffer (list first second first))
                   (with-current-buffer buffer
                     (let ((tts-speaker-process process) writes)
                       (cl-letf (((symbol-function 'process-send-string)
                                  (lambda (target command)
                                    (should (eq target process))
                                    (push command writes))))
                         (tts-letter "a"))
                       (let* ((wire (apply #'concat (reverse writes)))
                              (scale (string-search
                                      (format "tts_set_character_scale %s\n" tts-character-scale) wire))
                              (letter (string-search (if native "emacsvox_letter " "l {a}") wire)))
                         (ert-info ((format "Native %S, wire %S" native wire))
                           (should scale)
                           (should letter)
                           (should (< scale letter))))))))))))))))

(defun emacsvox-character-test--capture (function)
  "Call FUNCTION and decode its actual character or ordinary timeline."
  (let (writes)
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (_ command) (push command writes))))
      (funcall function))
    (let ((line (cl-find-if (lambda (line) (string-match-p "\\`emacsvox_\\(?:letter\\|timeline\\) " line))
                            (split-string (apply #'concat (reverse writes)) "\n" t))))
      (ert-info ((format "Captured writes: %S" writes)) (should line))
      (should (string-match "\\`\\([^ ]+\\) {\\([^}]+\\)}" line))
      (list (match-string 1 line)
            (json-parse-string
             (decode-coding-string (base64-decode-string (match-string 2 line)) 'utf-8 t)
             :object-type 'plist :array-type 'list)
            writes))))

(ert-deftest emacsvox-character-voice-org-link-cue-survives-navigation ()
  "Entering a link sends its button sound after the navigation interrupt."
  (require 'emacsvox-advice)
  (require 'emacsvox-org)
  (emacsvox-character-test--with-runtime
   (with-temp-buffer
     (let ((org-mode-hook nil) (after-change-major-mode-hook nil)) (org-mode))
     (insert "Go [[#asset][DAB JET]] home")
     (font-lock-ensure)
     (let ((emacsvox-use-icons t)
           (emacsvox-play-program nil)
           (emacsvox-aural-submission-delivery-policy nil)
           (tts-stop-immediately t))
       (dolist (case '((forward-char "emacsvox_letter") (forward-word "emacsvox_timeline")))
         (goto-char (point-min))
         (when (eq (car case) 'forward-char) (search-forward "Go"))
         (let (writes)
           (cl-letf (((symbol-function 'process-send-string)
                      (lambda (process bytes)
                        (should (eq speaker process))
                        (push bytes writes))))
             (funcall-interactively (car case) 1))
           (let* ((wire (apply #'concat (nreverse writes)))
                  (speech (string-search (cadr case) wire))
                  (sound (string-match "^p .*button\\.ogg" wire)))
             (should (looking-at "DAB"))
             (should speech)
             (should sound)
             (should (< speech sound))
             (should-not (string-match "^s$" wire sound)))))))))

(ert-deftest emacsvox-character-voice-letters-use-palette-on-each-lane ()
  (emacsvox-character-test--with-runtime
   (dolist (process (list speaker notification))
     (let ((tts-speaker-process process))
       (dolist (char '(?q ?Q ?é ?İ ?7))
         (pcase-let* ((`(,command ,envelope ,_)
                       (emacsvox-character-test--capture (lambda () (emacsvox-speak-this-char char))))
                      (span (car (plist-get envelope :spans)))
                      (snapshot (process-get process omnivox--choice-registration-property))
                      (voice (omnivox--choice-provenance snapshot "default")))
           (should (equal command "emacsvox_letter"))
           (should (equal (plist-get envelope :delivery_policy) "ordered"))
           (should (equal (plist-get span :mode) "layered"))
           (should (equal (plist-get (plist-get span :span) :logical_voice_id) "default"))
           (should (equal (plist-get (plist-get span :span) :text) (char-to-string char)))
           (should (equal (plist-get (plist-get (car (plist-get voice :choices)) :selector) :voice-id)
                          "espeak:gmw/en+max"))))))))

(ert-deftest emacsvox-character-voice-transient-review-keeps-capitalization-policy ()
  "Menu review sends a native capital letter with the selected cue policy."
  (require 'emacsvox-transient)
  (emacsvox-character-test--with-runtime
   (process-put speaker tts--capitalization-presentation-property t)
   (save-window-excursion
     (with-temp-buffer
       (set-window-buffer (selected-window) (current-buffer))
       (insert-text-button
        "x Name" 'button-data
        (make-instance 'transient-suffix :key "x" :description "Name" :command #'ignore))
       (goto-char (point-min))
       (let ((transient--window (selected-window))
             (transient--prefix (make-instance 'transient-prefix :command #'ignore))
             (emacsvox-transient-verbose-descriptions nil)
             (tts-caps t))
         (dolist (emacsvox-capitalization-presentation '(custom tone spoken none))
           (pcase-let ((`(,command ,envelope ,writes)
                        (emacsvox-character-test--capture
                         #'emacsvox-transient--review-character)))
             (should (equal command "emacsvox_letter"))
             (should (equal (plist-get (plist-get (car (plist-get envelope :spans)) :span) :text)
                            "N"))
             (should (string-match-p
                      (format "tts_set_capitalization_presentation %s"
                              emacsvox-capitalization-presentation)
                      (apply #'concat writes)))
             (should (= (point) (point-min))))))))))

(ert-deftest emacsvox-character-voice-phonetics-and-punctuation-use-default ()
  (emacsvox-character-test--with-runtime
   (dolist (case '(("q" "quebec") ("'" "apostrophe") ("?" "question")))
     (with-temp-buffer
       (insert (car case)) (goto-char (point-min))
       (pcase-let* ((`(,command ,envelope ,_)
                     (emacsvox-character-test--capture #'emacsvox-speak-char))
                    (span (plist-get (car (plist-get envelope :spans)) :span)))
         (should (equal command "emacsvox_timeline"))
         (should (equal (plist-get span :logical_voice_id) "default"))
         (should (string-match-p (cadr case) (plist-get span :text))))))))

(defun emacsvox-character-test--enable-reading-language (process)
  "Advertise reading language support on the test PROCESS."
  (process-put process omnivox--control-capabilities-property
               (list :features (append '("presentation_timeline_v8" "palette_letter_v1")
                                       omnivox-test--choice-features))))

(ert-deftest emacsvox-character-voice-east-asian-navigation-and-inspection ()
  "Arrows send the character for speech.  Explicit review spells out its identity."
  (require 'emacsvox-advice)
  (emacsvox-character-test--with-runtime
   (emacsvox-character-test--enable-reading-language speaker)
   (with-temp-buffer
     (setq-local tts-unicode-untouched-charsets '(ascii latin-iso8859-1))
     (let ((tts-handle-unicode nil) (emacsvox-pronounce-table nil))
       (insert "a中あ한b")
       (dolist (command '(forward-char backward-char))
         (goto-char (if (eq command 'forward-char) 1 5))
         (dotimes (_ 3)
           (pcase-let* ((`(,wire ,envelope ,_)
                         (emacsvox-character-test--capture
                          (lambda () (call-interactively command))))
                        (span (plist-get (car (plist-get envelope :spans)) :span)))
             (should (equal wire "emacsvox_letter"))
             (should (equal (plist-get span :text) (char-to-string (following-char)))))))
       (goto-char 2)
       (pcase-let* ((`(,wire ,envelope ,_)
                     (emacsvox-character-test--capture #'emacsvox-speak-char))
                    (text (plist-get (plist-get (car (plist-get envelope :spans)) :span) :text)))
         (should (equal wire "emacsvox_timeline"))
         (should (string-match-p "cjk.*4e2d" text)))))))

(ert-deftest emacsvox-character-voice-east-asian-pronunciation-overrides ()
  "Use ordinary pronunciation rules for single letters and complete phrases."
  (emacsvox-character-test--with-runtime
   (emacsvox-character-test--enable-reading-language speaker)
   (with-temp-buffer
     (let ((tts-unicode-untouched-charsets '(ascii)) (tts-handle-unicode nil)
           (emacsvox-pronounce-personality nil)
           (emacsvox-pronounce-table (make-hash-table :test #'equal)))
       (insert "中文")
       (goto-char (point-min))
       (dolist (case '(("中" "middle") ("中文" "Chinese")))
         (clrhash emacsvox-pronounce-table)
         (puthash (car case) (cadr case) emacsvox-pronounce-table)
         (pcase-let* ((`(,wire ,envelope ,_)
                       (emacsvox-character-test--capture
                        (lambda ()
                          (if (= 1 (length (car case)))
                              (emacsvox-speak-char t)
                            (tts-speak (buffer-string))))))
                      (span (plist-get (car (plist-get envelope :spans)) :span)))
           (should (equal wire "emacsvox_timeline"))
           (should (equal (string-trim (plist-get span :text)) (cadr case)))))))))

(ert-deftest emacsvox-character-voice-han-respects-server-language-and-masking ()
  (emacsvox-character-test--with-runtime
   (with-temp-buffer
     (let ((tts-unicode-untouched-charsets '(ascii)) (tts-handle-unicode nil)
           (emacsvox-pronounce-table nil)
           (tts-voice-capabilities-function
            (lambda () '(:adapter omnivox :language-selection logical-voices)))
           (read (lambda () (emacsvox-speak-char t))))
       (insert "日")
       (goto-char (point-min))
       (pcase-let* ((`(,wire ,envelope ,_) (emacsvox-character-test--capture read))
                    (span (plist-get (car (plist-get envelope :spans)) :span)))
         (should (equal wire "emacsvox_timeline"))
         (should (string-match-p "cjk.*65e5" (plist-get span :text))))
       (emacsvox-character-test--enable-reading-language speaker)
       (let ((emacsvox-reading-language "ja"))
         (pcase-let ((`(,wire ,envelope ,_) (emacsvox-character-test--capture read)))
           (should (equal wire "emacsvox_letter"))
           (should (equal (plist-get (plist-get envelope :language) :requested) "ja"))))
       (put-text-property 1 2 'eww-form '(:type "password"))
       (pcase-let* ((`(,wire ,envelope ,_) (emacsvox-character-test--capture read))
                    (span (plist-get (car (plist-get envelope :spans)) :span)))
         (should (equal wire "emacsvox_timeline"))
         (should (equal (string-trim (plist-get span :text)) "dot")))))))

(ert-deftest emacsvox-character-voice-navigation-speaks-clean-symbol-names ()
  "Character navigation must not speak punctuation from generated names."
  (require 'emacsvox-advice)
  (emacsvox-character-test--with-runtime
   (dolist (process (list speaker notification))
     (let ((tts-speaker-process process))
       (dolist (mode '(none some all))
         (dolist (case '((28 . "control backslash")
                         (29 . "control right bracket")
                         (30 . "control caret")
                         (31 . "control underscore")
                         (?\( . "left paren") (?\) . "right paren")
                         (?< . "less than") (?> . "greater than")
                         (?? . "question mark")
                         (?\[ . "left bracket") (?\] . "right bracket")
                         (?{ . "left brace") (?} . "right brace")
                         (?* . "star")))
           (with-temp-buffer
             (insert "x" (char-to-string (car case)) "x")
             (let ((tts-punctuation-mode mode))
               (dolist (command '(forward-char backward-char))
                 (goto-char (if (eq command 'forward-char) 1 3))
                 (pcase-let* ((`(,wire-command ,envelope ,_)
                               (emacsvox-character-test--capture
                                (lambda ()
                                  ;; Exclude the delayed matching-delimiter cue.
                                  (cl-letf (((symbol-function 'sit-for) #'ignore))
                                    (call-interactively command)))))
                              (text (mapconcat
                                     (lambda (span)
                                       (plist-get (plist-get span :span) :text))
                                     (plist-get envelope :spans) "")))
                   (ert-info ((format "character=%S mode=%S command=%S"
                                      (car case) mode command))
                     (should (equal wire-command "emacsvox_timeline"))
                     (should (equal (string-trim text) (cdr case))))))))))))))

(ert-deftest emacsvox-character-voice-typing-and-arrow-navigation-use-default ()
  (require 'emacsvox-advice)
  (emacsvox-character-test--with-runtime
   (with-temp-buffer
     (let ((emacsvox-character-echo t) (emacsvox-word-echo nil)
           (post-self-insert-hook '(emacsvox-post-self-insert-hook)))
       (cl-letf (((symbol-function 'emacsvox-icon) #'ignore))
         (dolist (action (list
                         (lambda ()
                           (let ((noninteractive nil) (executing-kbd-macro nil)
                                 (last-command-event ?q))
                             (call-interactively #'self-insert-command)))
                         (lambda () (call-interactively #'backward-char))
                         (lambda () (emacsvox-speak-char t))))
           (pcase-let* ((`(,command ,envelope ,_)
                         (emacsvox-character-test--capture action))
                        (span (plist-get (car (plist-get envelope :spans)) :span)))
             (should (equal command "emacsvox_letter"))
             (should (equal (plist-get span :logical_voice_id) "default"))
             (should (equal (plist-get span :text) "q")))))))))

(ert-deftest emacsvox-character-voice-old-server-keeps-legacy-letter ()
  (emacsvox-character-test--with-runtime
   (process-put speaker omnivox--control-capabilities-property
                (list :features omnivox-test--choice-features))
   (let (writes)
     (cl-letf (((symbol-function 'process-send-string)
                (lambda (_ command) (push command writes))))
       (tts-letter "Q"))
     (should (member "l {Q}\n" writes))
     (should-not (cl-some (lambda (s) (string-prefix-p "emacsvox_letter" s)) writes)))))

(ert-deftest emacsvox-character-voice-negotiation-is-per-process ()
  (emacsvox-character-test--with-runtime
   (process-put notification omnivox--control-capabilities-property
                (list :features omnivox-test--choice-features))
   (let ((tts-speaker-process notification) writes)
     (cl-letf (((symbol-function 'process-send-string)
                (lambda (_ command) (push command writes))))
       (tts-letter "q"))
     (should (member "l {q}\n" writes)))
   (should (equal (car (emacsvox-character-test--capture (lambda () (tts-letter "q"))))
                  "emacsvox_letter"))))

(ert-deftest emacsvox-character-voice-legacy-inputs-retain-old-contract ()
  (emacsvox-character-test--with-runtime
   (dolist (text '(" " "\t" "two letters"))
     (let (writes)
       (cl-letf (((symbol-function 'process-send-string)
                  (lambda (_ command) (push command writes))))
         (tts-letter text))
       (should (member (format "l {%s}\n" text) writes))))))

(provide 'emacsvox-character-voice-tests)
;;; emacsvox-character-voice-tests.el ends here
