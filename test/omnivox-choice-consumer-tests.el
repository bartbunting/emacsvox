;;; omnivox-choice-consumer-tests.el --- Ordinary speech coverage -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Follow public producers through preparation, compilation and final wire.
;; Characterize remaining legacy entry points without claiming tuning support.
;;; Code:
(require 'omnivox-choice-playback-tests)
(require 'emacsvox-aural-transport-tests)
(require 'emacsvox-speak)

(defmacro omnivox-choice-consumer-test--with-speech (&rest body)
  "Run BODY with real speech preparation and captured WRITES on both lanes."
  (declare (indent 0) (debug t))
  `(emacsvox-test--with-transport-scheme
    (omnivox-choice-playback-test--with-runtime
     (let ((tts-program "omnivox") (tts-quiet nil) (tts-stop-immediately nil)
           (voice-lock-mode t) (emacsvox-use-icons nil) writes)
       (cl-letf (((symbol-function 'process-send-string)
                  (lambda (process command) (push (cons process command) writes)))
                 ((symbol-function 'tts-voice-reset-code) (lambda () ""))
                 ((symbol-function 'emacsvox-aural-active-voice-capabilities)
                  (lambda () '(:adapter omnivox :dimensions
                               (average-pitch pitch-range stress richness rate-offset echo))))
                 ((symbol-function 'voice-from-acss) (lambda (_) 'generated))
                 ((symbol-function 'tts-get-voice-command)
                  (lambda (_) "[[logical_voice generated]]")))
         (tts-queue--install)
         (dolist (lane (list speaker notification))
           (set-process-coding-system lane 'utf-8-unix 'utf-8-unix)
           (process-put lane 'tts-queue--state
                        (tts-queue--make-state
                         :generation (process-get lane 'tts--speech-process-generation)
                         :queue 0 :framing 0)))
         ,@body)))))

(defun omnivox-choice-consumer-test--timeline (write)
  "Decode the one structured timeline in captured WRITE."
  (let ((command (cdr write)))
    (should (string-match "emacsvox_timeline {\\([^}]+\\)}" command))
    (json-parse-string
     (decode-coding-string (base64-decode-string (match-string 1 command)) 'utf-8 t)
     :object-type 'plist :array-type 'list :null-object nil :false-object nil)))

(ert-deftest omnivox-choice-consumer-named-speech-and-notification-retain-owned-identity ()
  (omnivox-choice-consumer-test--with-speech
   (dolist (voice '(bolden voice-bolden))
     (tts-speak (propertize "ordinary" 'personality voice))
     (tts-notify (propertize "notification" 'personality voice) t))
   (should (= (length writes) 4))
   (cl-loop for write in (reverse writes) for index from 0 do
            (let* ((document (omnivox-choice-consumer-test--timeline write))
                   (wrapper (car (plist-get document :spans)))
                   (span (plist-get wrapper :span)))
              (should (eq (car write) (if (cl-evenp index) speaker notification)))
              (should (= (plist-get document :protocol_version) 4))
              (should (= (plist-get document :registry_generation) 1))
              (should (equal (plist-get wrapper :mode) "layered"))
              (should (equal (plist-get span :logical_voice_id) "bolden"))
              (should-not (plist-get span :context))
              (should-not (plist-member span :acss))
              (should-not (plist-member span :effects))))))

(ert-deftest omnivox-choice-consumer-context-and-speech-action-remain-sparse ()
  (omnivox-choice-consumer-test--with-speech
   (emacsvox-test--transport-scheme
    '((:id consumer :match (:role heading)
       :render (:before ((:id label :kind speech :text "Heading"
                          :voice (:preset bolden :stress 0)))
                :content (:voice (:preset bolden :richness 0 :echo nil))))))
   (let ((emacsvox-aural-submission-facts '(:role heading)))
     (tts-speak "body"))
   (let* ((document (omnivox-choice-consumer-test--timeline (car writes)))
          (spans (plist-get document :spans)))
     (should (= (length spans) 2))
     (should (equal (mapcar (lambda (row) (plist-get row :mode)) spans)
                    '("layered" "layered")))
     (should (equal (plist-get (plist-get (car spans) :span) :context)
                    '(:stress (:op "set" :value 0.0))))
     (should (equal (plist-get (plist-get (cadr spans) :span) :context)
                    '(:richness (:op "set" :value 0.0) :echo (:op "default")))))))

(ert-deftest omnivox-choice-consumer-word-spelling-keeps-contextual-voice ()
  (omnivox-choice-consumer-test--with-speech
   (emacsvox-test--transport-scheme
    '((:id consumer :match (:role heading)
       :render (:content (:voice (:preset bolden :rate-offset 0))))))
   (let ((emacsvox-aural-submission-facts '(:role heading)))
     (emacsvox-speak-spell-word "aB"))
   (let* ((document (omnivox-choice-consumer-test--timeline (car writes)))
          (spans (plist-get document :spans)))
     (should (equal (mapconcat (lambda (row) (plist-get (plist-get row :span) :text)) spans "")
                    "a B "))
     (dolist (row spans)
       (should (equal (plist-get row :mode) "layered"))
       (should (equal (plist-get (plist-get row :span) :logical_voice_id) "bolden"))
       (should (equal (plist-get (plist-get row :span) :context)
                      '(:rate_offset (:op "set" :value 0))))))))

(ert-deftest omnivox-choice-consumer-old-notification-lane-uses-shared-style ()
  (omnivox-choice-consumer-test--with-speech
   (process-put notification omnivox--choice-registration-property nil)
   (process-put notification omnivox--control-capabilities-property
                '(:features ("logical_voice_registration")))
   (process-put notification emacsvox-aural--structured-timeline-process-property 3)
   (process-put notification emacsvox-aural--relative-rate-process-property t)
   (tts-notify (propertize "old lane" 'personality 'voice-bolden) t)
   (let* ((document (omnivox-choice-consumer-test--timeline (car writes)))
          (span (car (plist-get document :spans))))
     (should (eq (caar writes) notification))
     (should (= (plist-get document :protocol_version) 3))
     (should-not (plist-member document :registry_generation))
     (should (= (plist-get (plist-get span :acss) :richness) (/ 5.0 9.0)))
     (should (= (plist-get span :rate_offset) 2))
     (should-not (plist-member span :context)))))

(ert-deftest omnivox-choice-consumer-word-spelling-retains-owned-capital-voice ()
  (omnivox-choice-consumer-test--with-speech
   ;; Give the spelling producer's existing animate cue the same tuned chain.
   ;; Re-register through the real service after changing storage.
   (let ((emacsvox-aural-voice-palette-registry
          (emacsvox-test--voice-data-registry
           (list (emacsvox-test--choice-fixture :unchanged-parent)
                 (cl-subst 'animate 'bolden (emacsvox-test--choice-fixture :expected-palette)))))
         (emacsvox-aural-routing--choice-sets
          (cl-subst 'animate 'bolden emacsvox-aural-routing--choice-sets)))
     (setq requests nil)
     (cl-letf (((symbol-function 'omnivox--logical-voice-ids)
                (lambda () '("animate" "voice-animate")))
               ((symbol-function 'process-send-string)
                (lambda (process command)
                  (push (cons process (omnivox-test--choice-decode-command command)) requests))))
       (omnivox-register-logical-voices)
       (dolist (write requests)
         (omnivox--dispatch-control-response (car write) (omnivox-test--choice-registration-ack write))))
     (emacsvox-speak-spell-word "aB")
     (let* ((document (omnivox-choice-consumer-test--timeline (car writes)))
            (spans (plist-get document :spans))
            (capital (cl-find "B" spans :test #'equal
                              :key (lambda (row) (plist-get (plist-get row :span) :text)))))
       (should (= (plist-get document :registry_generation) 2))
       (should (equal (plist-get capital :mode) "layered"))
       (should (equal (plist-get (plist-get capital :span) :logical_voice_id) "animate"))
       (should-not (plist-get (plist-get capital :span) :context))
       (should (equal (plist-get (car spans) :mode) "legacy"))))))

(ert-deftest omnivox-choice-consumer-compound-personality-is-explicit-legacy ()
  (omnivox-choice-consumer-test--with-speech
   (tts-speak (propertize "compound" 'personality '(voice-bolden voice-smoothen)))
   (let* ((document (omnivox-choice-consumer-test--timeline (car writes)))
          (wrapper (car (plist-get document :spans))))
     (should (= (plist-get document :protocol_version) 4))
     (should (equal (plist-get wrapper :mode) "legacy"))
     (should-not (plist-member (plist-get wrapper :span) :context)))))

(ert-deftest omnivox-choice-consumer-complete-named-queue-uses-layered-transaction ()
  "A named queue prefix and ordinary speech retain their owned identities."
  (omnivox-choice-consumer-test--with-speech
   (emacsvox-aural-call-with-delivery-transaction
    speaker
    (lambda ()
      (tts-speak-using-voice 'voice-bolden "raw")
      (tts-speak (propertize "prepared" 'personality 'voice-bolden))))
   (should (= 1 (length writes)))
   (let* ((document (omnivox-choice-consumer-test--timeline (car writes)))
          (spans (plist-get document :spans)))
     (should (equal "rawprepared"
                    (mapconcat (lambda (row) (plist-get (plist-get row :span) :text)) spans "")))
     (dolist (row spans)
       (should (equal "layered" (plist-get row :mode)))
       (should (equal "bolden" (plist-get (plist-get row :span) :logical_voice_id)))
       (should-not (plist-get (plist-get row :span) :context))))
   (should (gethash 1 tts--marker-dispatches))))

(ert-deftest omnivox-choice-consumer-isolated-letter-retains-legacy-protocol ()
  "Character review still uses the server's special rate/capital/interrupt path."
  (omnivox-choice-consumer-test--with-speech
   (emacsvox-speak-this-char ?B)
   (should (equal (cdar writes) "l {B}\n"))
   (should-not (cl-some (lambda (write) (string-match-p "emacsvox_timeline" (cdr write))) writes))
   (should-not (gethash 1 tts--marker-dispatches))))

(ert-deftest omnivox-reading-language-is-frozen-at-source-and-scoped-to-foreground ()
  (omnivox-choice-consumer-test--with-speech
   (let ((tts-voice-capabilities-function (lambda () '(:adapter omnivox :language-selection logical-voices)))
         (emacsvox-language-voice-preferences
          '(("fr-CA" pause ((exact "fr-CA" (("espeak" "ca"))) (range "fr" nil))))))
     (dolist (worker (list speaker notification))
       (process-put worker omnivox--control-capabilities-property
                    (list :features (cons "presentation_timeline_v8"
                                          (plist-get (process-get worker omnivox--control-capabilities-property)
                                                     :features)))))
     (with-temp-buffer
       (tts-set-language "FR-ca")
       (let ((context (emacsvox-aural-capture-context)))
         (emacsvox-set-reading-language "de")
         (let ((emacsvox-aural-submission-context context))
           (tts-speak "Bonjour")
           (tts-notify "Notice" t)))
       (emacsvox-set-reading-language "")
       (tts-speak "Ordinary"))
     (let* ((docs (mapcar #'omnivox-choice-consumer-test--timeline (reverse writes)))
            (request (plist-get (car docs) :language)))
       (should (equal (mapcar (lambda (d) (plist-get d :protocol_version)) docs) '(8 4 4)))
       (should (equal (plist-get request :requested) "FR-ca"))
       (should (equal (plist-get request :on_missing) "pause"))
       (should (equal (mapcar (lambda (tier) (plist-get tier :tag)) (plist-get request :tiers))
                      '("fr-CA" "fr")))
       (should (equal (plist-get (car (plist-get request :tiers)) :voices)
                      '((:engine_id "espeak" :voice_id "ca"))))
       (should-not (cl-some (lambda (d) (plist-member d :language)) (cdr docs)))))))

(ert-deftest omnivox-reading-language-older-workers-honor-exhaustion-mode ()
  (omnivox-choice-consumer-test--with-speech
   (let ((tts-voice-capabilities-function (lambda () '(:adapter omnivox :language-selection logical-voices)))
         (emacsvox-language-voice-preferences '(("fr" pause ((range "fr" nil))))) notices)
     (with-temp-buffer
       (emacsvox-set-reading-language "fr")
       (should-error (tts-speak "Strict") :type 'user-error)
       (should-not writes)
       (setq emacsvox-language-voice-preferences nil)
       (cl-letf (((symbol-function 'tts-notify) (lambda (msg &rest _) (push msg notices))))
         (tts-speak "First")
         (tts-speak "Second"))
       (should (= 1 (length notices)))
       (should (string-search "usual voice" (car notices)))
       (should (= 2 (length writes)))))))

(ert-deftest omnivox-reading-language-completions-use-whole-subtags-and-host-voice-ids ()
  (cl-letf (((symbol-function 'tts-voice-inventory)
             (lambda () '(:engines ((:engine-id "test"
                                     :voices ((:voice-id "ca" :display-name "One" :language "fr-CA")
                                              (:voice-id "odd" :display-name "Two" :language "frr"))))))))
    (should-not (omnivox-language--voice-choices "fr" 'exact))
    (should (equal (mapcar #'cdr (omnivox-language--voice-choices "FR" 'range)) '(("test" "ca"))))
    (should-error (omnivox-language--request "fr-*") :type 'user-error)
    (should (equal (mapcar (lambda (tier) (plist-get tier :matching))
                           (plist-get (omnivox-language--request "fr") :tiers)) '("exact" "range")))))

(ert-deftest omnivox-reading-language-editor-saves-the-picked-order ()
  (let ((emacsvox-language-voice-preferences '(("de" usual ((exact "de" nil)))))
        (tags '("fr" "")) (answers '("Exact tag" "Second" "First" "Include regional and script variants"
                                      "Announce and pause")) saved)
    (cl-letf (((symbol-function 'omnivox-language--read) (lambda (&rest _) (pop tags)))
              ((symbol-function 'omnivox-language--voice-choices)
               (lambda (tag _) (when (equal tag "fr-CA") '(("First" "a" "1") ("Second" "b" "2")))))
              ((symbol-function 'completing-read) (lambda (&rest _) (pop answers)))
              ((symbol-function 'custom-file) (lambda (&optional _) nil))
              ((symbol-function 'customize-save-variable)
               (lambda (symbol value &rest _) (setq saved (cons symbol value)))))
      (emacsvox-edit-language-voices "fr-CA")
      (should (equal saved
                     '(emacsvox-language-voice-preferences
                       ("fr-CA" pause ((exact "fr-CA" (("b" "2") ("a" "1"))) (range "fr" nil)))
                       ("de" usual ((exact "de" nil)))))))))

(provide 'omnivox-choice-consumer-tests)
;;; omnivox-choice-consumer-tests.el ends here
